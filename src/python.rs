use std::borrow::Cow;
use std::path::Path;
use std::str::FromStr;

use lasso::Spur;
use ropey::Rope;
use tower_lsp_server::ls_types::*;
use tracing::{debug, instrument, trace, warn};
use tree_sitter::{Node, Parser, QueryCapture, QueryMatch};
use ts_macros::query;

use crate::prelude::*;

use crate::analyze::{
	Binding, Declaration, SourceNames, StubSignature, Type, TypeId, declaration_of, method_signatures, type_cache,
};
use crate::index::{_G, _I, _R, PathSymbol, index_models_with_config_parameters};
use crate::model::{ModelName, ModelType};
use crate::xml::determine_csv_xmlid_subgroup;
use crate::{backend::Backend, backend::Text};

mod completions;
mod diagnostics;
mod imports;
mod site;

use site::{CursorSite, site_at_offset};

#[cfg(test)]
mod tests;

#[rustfmt::skip]
query! {
	#[derive(Debug, PartialEq)]
	PyCompletions(Request, XmlId, Mapped, MappedTarget, Depends, ReadFn, Model, Prop, ForXmlId, Scope, FieldDescriptor, FieldType, HasGroups, ConfigParameter);

(call [
  (attribute [
    (identifier) @_env
    (attribute (_) (identifier) @_env)] (identifier) @_ref)
  (attribute
    (identifier) @REQUEST (identifier) @_render)
  (attribute
    (_) (identifier) @FOR_XML_ID)
  (attribute
    (_) (identifier) @HAS_GROUPS) ]
  (argument_list . (string) @XML_ID)
  (#eq? @_env "env")
  (#eq? @_ref "ref")
  (#eq? @REQUEST "request")
  (#eq? @_render "render")
  (#eq? @FOR_XML_ID "_for_xml_id")
  (#match? @HAS_GROUPS "^(user_has_groups|has_group)$"))

(subscript [
  (identifier) @_env
  (attribute (_) (identifier) @_env)]
  (string) @MODEL
  (#eq? @_env "env"))

((class_definition
  (block
    (expression_statement
      (assignment
        (identifier) @PROP [
        (string) @MODEL
        (list ((string) @MODEL ","?)*)
        (call
          (attribute
            (identifier) @_fields (identifier) @FIELD_TYPE (#eq? @_fields "fields"))
          (argument_list
            . [
              ((comment)+ (string) @MODEL)
              (string) @MODEL ]?
            // handles `related` `compute` `search` and `inverse`
            ((keyword_argument (identifier) @FIELD_DESCRIPTOR (_)) ","?)*)) ])))))

(call [
  (attribute
    (_) @MAPPED_TARGET (identifier) @_mapper)
  (attribute
    (identifier) @_api (identifier) @DEPENDS)]
  (argument_list (string) @MAPPED)
  (#match? @_mapper "^(mapp|filter|sort|group)ed$")
  (#eq? @_api "api")
  (#match? @DEPENDS "^(depends|constrains|onchange)$"))

((call
  (attribute
    (_) @MAPPED_TARGET (identifier) @_search)
  (argument_list [
    (list [
      (tuple . (string) @MAPPED)
      (parenthesized_expression (string) @MAPPED)])
    (keyword_argument
      (identifier) @_domain
      (list [
        (tuple . (string) @MAPPED)
        (parenthesized_expression (string) @MAPPED)]))]))
  (#eq? @_domain "domain")
  (#match? @_search "^(search(_(read|count))?|_?read_group|filtered_domain|_where_calc)$"))

((call
  (attribute
    (_) @MAPPED_TARGET (identifier) @READ_FN)
  (argument_list [
    (list (string) @MAPPED)
    (keyword_argument
      (identifier) @_domain
      (list (string) @MAPPED)) ]))
  (#match? @_domain "^(groupby|aggregates)$")
  (#match? @READ_FN "^(_?read(_group)?|flush_model)$"))

((call
  (attribute
    (_) @MAPPED_TARGET (identifier) @DEPENDS)
  (argument_list . [
    (set (string) @MAPPED)
    (dictionary [
      (pair key: (string) @MAPPED)
      (ERROR (string) @MAPPED)
      (ERROR) @MAPPED ])
    (_ [
      (set (string) @MAPPED)
      (dictionary [
        (pair key: (string) @MAPPED)
        (ERROR (string) @MAPPED) ]) ]) ]))
  (#match? @DEPENDS "^(create|write|copy)$"))

((class_definition
  (block [
    (function_definition) @SCOPE
    (decorated_definition
      (decorator
        (call
          (attribute (identifier) @_api (identifier) @_depends)
          (argument_list ((string) @MAPPED ","?)*)))
      (function_definition) @SCOPE) ]))
  (#eq? @_api "api")
  (#eq? @_depends "depends"))

(class_definition
  (block
    (decorated_definition
      (decorator (_) @_)
      (function_definition) @SCOPE)*)
  (#not-match? @_ "^api.depends"))

// any *.get_param(..)/*.set_param(..) call is assumed to target ir.config_parameter,
// like has_group/user_has_groups above; receivers are not type-checked
((call
  (attribute (_) (identifier) @_param_fn)
  (argument_list . (string) @CONFIG_PARAMETER))
  (#match? @_param_fn "^(get|set)_param$"))
(dictionary
  (pair (string) @_view_ref (string) @XML_ID)
  (#match? @_view_ref "_view_ref$"))
}

#[rustfmt::skip]
query! {
	PyImports(ImportModule, ImportName, ImportAlias);

(import_from_statement
  module_name: (dotted_name) @IMPORT_MODULE
  name: (dotted_name) @IMPORT_NAME)

(import_from_statement
  module_name: (dotted_name) @IMPORT_MODULE
  name: (aliased_import
    name: (dotted_name) @IMPORT_NAME
    alias: (identifier) @IMPORT_ALIAS))

(import_statement
  name: (dotted_name) @IMPORT_NAME)

(import_statement
  name: (aliased_import
    name: (dotted_name) @IMPORT_NAME
    alias: (identifier) @IMPORT_ALIAS))
}

/// Where a name is spelled out, which decides what it can resolve to.
enum SpelledName<'out> {
	/// `import os.pa^th`, `from odoo import mod^els`
	Imported { dotted: Node<'out>, name: Node<'out> },
	/// `os.path.jo^in`
	Member { receiver: Node<'out>, name: Node<'out> },
	/// `cha^in`
	Bare(Node<'out>),
}

fn spelled_name<'out>(needle: Node<'out>) -> Option<SpelledName<'out>> {
	let name = match needle.kind() {
		"identifier" => needle,
		"attribute" => needle.child_by_field_name("attribute")?,
		// TODO: sign a call or a subscript by what its callee resolves to
		_ => return None,
	};
	let Some(parent) = name.parent() else {
		return Some(SpelledName::Bare(name));
	};
	match parent.kind() {
		"dotted_name" => Some(SpelledName::Imported { dotted: parent, name }),
		"attribute" if parent.child_by_field_name("attribute") == Some(name) => Some(SpelledName::Member {
			receiver: parent.child_by_field_name("object")?,
			name,
		}),
		// TODO: a parameter or a keyword argument names nothing that can be declared elsewhere
		_ => Some(SpelledName::Bare(name)),
	}
}

fn imported_path(dotted: Node, name: Node, contents: &str) -> Option<String> {
	let spelled = &contents[dotted.start_byte()..name.end_byte()];
	let statement = match dotted.parent()? {
		aliased if aliased.kind() == "aliased_import" => aliased.parent()?,
		statement => statement,
	};
	let origin = (statement.kind() == "import_from_statement")
		.then(|| statement.child_by_field_name("module_name"))
		.flatten()
		.filter(|module_name| *module_name != dotted);
	Some(match origin {
		Some(origin) => format!("{}.{spelled}", &contents[origin.byte_range()]),
		None => spelled.to_string(),
	})
}

// TODO: a typed local could offer the attributes of its stub
enum Receiver<'a> {
	Model(&'a str),
	Module {
		module: Cow<'a, str>,
		import: Option<&'a str>,
	},
	/// Anything else the stubs describe, e.g. `"text".` or `str.`
	Value(TypeId),
}

impl Backend {
	fn declared_name<'a>(
		&self,
		needle: Node,
		root: Node,
		contents: &'a str,
		names: &'a SourceNames,
	) -> Option<Cow<'a, str>> {
		match spelled_name(needle)? {
			SpelledName::Imported { dotted, name } => Some(Cow::Owned(imported_path(dotted, name, contents)?)),
			SpelledName::Member { receiver, name } => {
				let path = dotted_name(receiver, contents);
				match self.receiver_of(receiver, path, root, contents, names)? {
					Receiver::Module { module, import: None } => {
						Some(Cow::Owned(format!("{module}.{}", &contents[name.byte_range()])))
					}
					// TODO: name a member of a value by the class that declares it
					Receiver::Module { import: Some(_), .. } | Receiver::Model(_) | Receiver::Value(_) => None,
				}
			}
			SpelledName::Bare(name) => names.qualified_declaration(&contents[name.byte_range()]),
		}
	}
	fn receiver_of<'a>(
		&self,
		receiver: Node,
		path: Option<&'a str>,
		root: Node,
		contents: &str,
		names: &'a SourceNames,
	) -> Option<Receiver<'a>> {
		let typed = (self.index).type_of_range(root, receiver.byte_range().map_unit(ByteOffset), contents);
		if let Some((type_, scope)) = &typed
			&& let Some(model) = (self.index).try_resolve_model(type_cache().resolve(*type_), scope)
		{
			return Some(Receiver::Model(_R(model)));
		}
		if let Some(module) = path.and_then(|path| self.module_receiver(path, names)) {
			return Some(module);
		}
		Some(Receiver::Value(typed?.0))
	}
	fn module_receiver<'a>(&self, path: &'a str, names: &'a SourceNames) -> Option<Receiver<'a>> {
		match names.binding_of_head(path) {
			Binding::Imported(module) => Some(Receiver::Module { module, import: None }),
			Binding::Declared => None,
			Binding::Free => (self.index.stubs.get())
				.and_then(|stubs| stubs.exported_names())
				.is_some_and(|exports| exports.has_module(path))
				.then_some(Receiver::Module {
					module: Cow::Borrowed(path),
					import: Some(path),
				}),
		}
	}
}

fn enclosing_dotted_name(member: Node, dot: usize) -> Node {
	let mut name = member;
	while let Some(outer) = (name.parent()).filter(|parent| parent.kind() == "attribute" && parent.end_byte() <= dot) {
		name = outer;
	}
	name
}

fn dotted_name<'text>(node: Node, contents: &'text str) -> Option<&'text str> {
	match node.kind() {
		"identifier" => Some(&contents[node.byte_range()]),
		"attribute" => {
			dotted_name(node.child_by_field_name("object")?, contents)?;
			let member = node.child_by_field_name("attribute")?;
			(member.kind() == "identifier").then(|| &contents[node.byte_range()])
		}
		_ => None,
	}
}

/// Field descriptors that we are interested in providing support.
#[derive(derive_more::FromStr, Clone, Copy)]
#[from_str(rename_all = "snake_case")]
enum FieldDescriptors {
	ComodelName,
	Domain,
	Compute,
	Inverse,
	Search,
	InverseName,
	Related,
	Groups,
	ConfigParameter,
}

/// (module (_)*)
pub(crate) fn top_level_stmt(module: Node, offset: usize) -> Option<Node> {
	module
		.named_children(&mut module.walk())
		.find(|child| child.byte_range().contains_end(offset))
}

/// Recursively searches for a class definition with the given name in the AST.
fn find_class_definition<'a>(
	node: tree_sitter::Node<'a>,
	contents: &str,
	class_name: &str,
) -> Option<tree_sitter::Node<'a>> {
	use crate::utils::PreTravel;

	PreTravel::new(node)
		.find(|node| {
			node.kind() == "class_definition"
				&& node
					.child_by_field_name("name")
					.map(|name_node| class_name == &contents[name_node.byte_range()])
					.unwrap_or(false)
		})
		.and_then(|node| node.child_by_field_name("name"))
}

#[derive(Debug)]
struct Mapped<'text> {
	needle: &'text str,
	model: &'text str,
	single_field: bool,
	range: ByteRange,
}

/// Python extensions.
impl Backend {
	/// Helper function to resolve import-based jump-to-definition requests.
	/// Returns the location if successful, None if not found, or an error if resolution fails.
	fn resolve_import_location(&self, names: &SourceNames, identifier: &str) -> anyhow::Result<Option<Location>> {
		let Some(import_info) = names.import_of(identifier) else {
			return Ok(None);
		};
		let module_path = match (&import_info.name, &import_info.alias) {
			(None, None) => import_info.bound_name(),
			_ => &import_info.module,
		};
		let imported_name = import_info.name.as_deref().unwrap_or(module_path);

		// Enhanced debugging with alias information
		if let Some(alias) = &import_info.alias {
			debug!(
				"Found aliased import '{}' -> '{}' from module '{}'",
				alias, imported_name, module_path
			);
		} else {
			debug!("Found direct import '{}' from module '{}'", imported_name, module_path);
		}

		let Some(file_path) = self.index.resolve_py_module(module_path) else {
			debug!("Failed to resolve module path: {module_path}");
			return Ok(None);
		};

		debug!("Resolved file path: {}", file_path.display());

		let target_contents = ok!(
			test_utils::fs::read_to_string(&file_path),
			"Failed to read target file {}",
			file_path.display(),
		);

		let class_name = imported_name;
		if let Some(alias) = &import_info.alias {
			debug!(
				"Looking for original class '{}' (aliased as '{}') in target file",
				class_name, alias
			);
		} else {
			debug!("Looking for class '{}' in target file", class_name);
		}

		let mut target_parser = Parser::new();
		target_parser
			.set_language(&tree_sitter_python::LANGUAGE.into())
			.map_err(|e| anyhow::anyhow!("Failed to set parser language: {}", e))?;

		let Some(target_ast) = target_parser.parse(&target_contents, None) else {
			debug!("Failed to parse target file with tree-sitter");
			return Ok(Some(Location {
				uri: Uri::from_file_path(file_path).unwrap(),
				range: Range::new(Position::new(0, 0), Position::new(0, 0)),
			}));
		};

		if let Some(class_node) = find_class_definition(target_ast.root_node(), &target_contents, class_name) {
			let range = class_node.range();
			if let Some(alias) = &import_info.alias {
				debug!(
					"Found class '{}' (aliased as '{}') at line {}, col {}",
					class_name, alias, range.start_point.row, range.start_point.column
				);
			} else {
				debug!(
					"Found class '{}' at line {}, col {}",
					class_name, range.start_point.row, range.start_point.column
				);
			}
			return Ok(Some(Location {
				uri: Uri::from_file_path(file_path).unwrap(),
				range: span_conv(range),
			}));
		}

		if let Some(alias) = &import_info.alias {
			debug!(
				"Class '{}' (aliased as '{}') not found in target file using tree-sitter",
				class_name, alias
			);
		} else {
			debug!("Class '{}' not found in target file using tree-sitter", class_name);
		}
		Ok(Some(Location {
			uri: Uri::from_file_path(file_path).unwrap(),
			range: Range::new(Position::new(0, 0), Position::new(0, 0)),
		}))
	}

	#[tracing::instrument(skip_all, ret, fields(uri))]
	pub fn on_change_python(
		&self,
		text: &Text,
		uri: &Uri,
		rope: RopeSlice<'_>,
		old_rope: Option<Rope>,
	) -> anyhow::Result<()> {
		let mut parser = Parser::new();
		parser
			.set_language(&tree_sitter_python::LANGUAGE.into())
			.expect("bug: failed to init python parser");
		self.update_ast(text, uri, rope, old_rope, parser)
	}

	pub fn update_models(&self, text: Text, path: &Path, root: Spur, rope: Rope) -> anyhow::Result<()> {
		let text = match text {
			Text::Full(text) => Cow::from(text),
			// TODO: Limit range of possible updates based on delta
			Text::Delta(_) => Cow::from(rope.slice(..)),
		};
		let (models, config_parameters) = index_models_with_config_parameters(&text)?;
		let path = PathSymbol::strip_root(root, path);
		self.index.models.append(path, true, &models);
		self.index.remove_config_parameters_of_path(path);
		self.index.insert_config_parameters(
			config_parameters
				.into_iter()
				.map(|(key, range)| (key, MinLoc { path, range })),
		);
		for model in models {
			match model.type_ {
				ModelType::Base { name, ancestors } => {
					let model_key = _G(&name).unwrap();
					let mut entry = self.index.models.get_mut_blocking(&model_key, loc!()).unwrap();
					entry
						.ancestors
						.extend(ancestors.into_iter().map(|sym| ModelName::from(_I(&sym))));
					drop(entry);
					self.index.models.populate_properties(model_key.into(), &[path]);
				}
				ModelType::Inherit(inherits) => {
					let Some(model) = inherits.first() else { continue };
					let model_key = _G(model).unwrap();
					self.index.models.populate_properties(model_key.into(), &[path]);
				}
			}
		}
		Ok(())
	}
	pub async fn did_save_python(&self, uri: Uri, root: Spur) -> anyhow::Result<()> {
		let path = uri.to_file_path().unwrap();
		let zone;
		_ = {
			let mut document = self
				.documents
				.get_mut(uri.path().as_str())
				.ok_or_else(|| errloc!("(did_save) did not build document"))?;
			zone = document.damage_zone.take();
			let rope = document.rope.clone();
			let text = Cow::from(&document.rope).into_owned();
			self.update_models(Text::Full(text), &path, root, rope)
		}
		.inspect_err(|err| warn!("{err:?}"));
		if zone.is_some() {
			debug!("diagnostics");
			{
				let mut document = self.documents.get_mut(uri.path().as_str()).unwrap();
				let rope = document.rope.clone();
				let file_path = uri.to_file_path().unwrap();
				self.diagnose_python(
					file_path.to_str().unwrap(),
					rope.slice(..),
					zone,
					&mut document.diagnostics_cache,
				);
				let diags = document.diagnostics_cache.clone();
				self.client.publish_diagnostics(uri, diags, None)
			}
			.await;
		}

		Ok(())
	}
	/// Gathers common information regarding a mapped access aka dot access.
	/// Only makes sense in [`PyCompletions`] queries.
	///
	/// `single_field_override` should be set in special cases where this function may not have the necessary context to
	/// determine whether the needle should be processed in mapped mode or single field mode.
	///
	/// Replacing:
	///
	/// ```text
	///     "foo.bar.baz"
	///           ^cursor
	///      -----------range
	///      ------needle
	/// ```
	///
	/// Not replacing:
	///
	/// ```text
	///     "foo.bar.baz"
	///           ^cursor
	///      -------range
	///      -------needle
	/// ```
	#[instrument(level = "debug", skip_all, ret, fields(range_content = &contents[range.clone()]))]
	fn gather_mapped<'text>(
		&self,
		root: Node,
		match_: &tree_sitter::QueryMatch,
		offset: Option<usize>,
		mut range: core::ops::Range<usize>,
		this_model: Option<&'text str>,
		contents: &'text str,
		for_replacing: bool,
		single_field_override: Option<bool>,
	) -> Option<Mapped<'text>> {
		let mut needle = if for_replacing {
			range = range.shrink(1);
			let offset = offset.unwrap_or(range.end);
			&contents[range.start..offset]
		} else {
			let slice = &contents[range.clone().shrink(1)];
			let relative_start = range.start + 1;
			let offset = offset
				.unwrap_or((range.end - 1).max(relative_start + 1))
				.max(relative_start)
				.min(relative_start + slice.len());
			// assert!(
			// 	offset >= relative_start,
			// 	"offset={} cannot be less than relative_start={}",
			// 	offset,
			// 	relative_start
			// );
			let start = offset - relative_start;
			let slice_till_end = slice.get(start..).unwrap_or("");
			// How many characters until the next period or end-of-string?
			let limit = slice_till_end.find('.').unwrap_or(slice_till_end.len());
			range = relative_start..offset + limit;
			// Cow::from(rope.try_slice(range.clone())?)
			&contents[range.clone()]
		};
		if needle == "|" || needle == "&" {
			return None;
		}

		trace!("{}", &contents[range.clone()]);

		let model;
		if let Some(local_model) = match_.nodes_for_capture_index(PyCompletions::MappedTarget as _).next() {
			let model_ = (self.index).model_of_range(root, local_model.byte_range().map_unit(ByteOffset), contents)?;
			model = _R(model_);
		} else if let Some(this_model) = &this_model {
			model = this_model
		} else {
			return None;
		}

		let mut single_field = false;
		if let Some(depends) = match_.nodes_for_capture_index(PyCompletions::Depends as _).next() {
			single_field = matches!(
				&contents[depends.byte_range()],
				"write" | "create" | "constrains" | "onchange"
			);
		} else if let Some(read_fn) = match_.nodes_for_capture_index(PyCompletions::ReadFn as _).next() {
			// read or read_group, fields only
			single_field = true;
			if contents[read_fn.byte_range()].ends_with("read_group") {
				// split off aggregate functions
				needle = match needle.split_once(":") {
					None => needle,
					Some((field, _)) => {
						range = range.start..range.start + field.len();
						field
					}
				}
			}
		} else if let Some(override_) = single_field_override {
			single_field = override_;
		}

		Some(Mapped {
			needle,
			model,
			single_field,
			range: range.map_unit(ByteOffset),
		})
	}
	#[instrument(skip_all)]
	pub fn python_jump_def(
		&self,
		params: GotoDefinitionParams,
		rope: RopeSlice<'_>,
	) -> anyhow::Result<Option<Location>> {
		let uri = &params.text_document_position_params.text_document.uri;
		let file_path = uri.to_file_path().unwrap();
		let file_path_str = file_path.to_str().unwrap();
		let ast = self
			.ast_map
			.get(file_path_str)
			.ok_or_else(|| errloc!("Did not build AST for {}", file_path_str))?;
		let ByteOffset(offset) = rope_conv(params.text_document_position_params.position, rope);
		let contents = Cow::from(rope);
		let root_node = ast.root_node();

		let names = SourceNames::of(&contents);

		// Check if cursor is on an imported identifier
		if let Some(cursor_node) = ast.root_node().descendant_for_byte_range(offset, offset)
			&& cursor_node.kind() == "identifier"
		{
			let identifier = &contents[cursor_node.byte_range()];
			trace!("Checking identifier '{}' at offset {}", identifier, offset);

			// Try to resolve import location
			if let Some(location) = self.resolve_import_location(&names, identifier)? {
				return Ok(Some(location));
			}
		}

		let query = PyCompletions::query();
		let mut cursor = tree_sitter::QueryCursor::new();
		let mut this_model = ThisModel::default();

		let mut matches = cursor.matches(query, ast.root_node(), contents.as_bytes());
		while let Some(match_) = matches.next() {
			for capture in match_.captures {
				let range = capture.node.byte_range();
				match PyCompletions::from(capture.index) {
					Some(PyCompletions::XmlId) if range.contains(&offset) => {
						let range = range.shrink(1);
						let slice = Cow::from(ok!(rope.try_slice(range.clone())));
						let mut slice = slice.as_ref();
						if match_
							.nodes_for_capture_index(PyCompletions::HasGroups as _)
							.next()
							.is_some()
						{
							let mut ref_ = None;
							determine_csv_xmlid_subgroup(&mut ref_, (slice, range.clone()), offset);
							(slice, _) = some!(ref_);
						}
						return self
							.index
							.jump_def_xml_id(slice, &params.text_document_position_params.text_document.uri);
					}
					Some(PyCompletions::Model) => {
						let range = capture.node.byte_range();
						let is_prop = match_
							.nodes_for_capture_index(PyCompletions::Prop as _)
							.next()
							.is_some_and(|prop| matches!(&contents[prop.byte_range()], "_name" | "_inherit"));
						if range.contains(&offset) {
							let range = range.shrink(1);
							let slice = ok!(rope.try_slice(range.clone()));
							let slice = Cow::from(slice);
							return self.index.jump_def_model(&slice);
						} else if range.end < offset && is_prop {
							let root = some!(top_level_stmt(root_node, range.end));
							debug!(this_model = &contents[range]);
							this_model.tag_model(capture.node, match_, root.byte_range(), &contents);
						}
					}
					Some(PyCompletions::Mapped) => {
						if range.contains_end(offset) {
							let root = some!(top_level_stmt(root_node, range.end));
							if let Some(mapped) = self.gather_mapped(
								root,
								match_,
								Some(offset),
								range.clone(),
								this_model.inner,
								&contents,
								false,
								None,
							) {
								let mut needle = mapped.needle;
								let mut model = _I(mapped.model);
								if !mapped.single_field {
									some!(self.index.models.resolve_mapped(&mut model, &mut needle, None).ok());
								}
								let model = _R(model);
								return self.index.jump_def_property_name(needle, model);
							}
						} else if let Some(cmdlist) = capture.node.python_next_named_sibling()
							&& Backend::is_commandlist(cmdlist, offset)
						{
							let root = some!(top_level_stmt(root_node, range.end));
							let (needle, _, model) = some!(self.gather_commandlist(
								cmdlist,
								root,
								match_,
								offset,
								range,
								this_model.inner,
								&contents,
								false,
							));
							return self.index.jump_def_property_name(needle, _R(model));
						}
					}
					Some(PyCompletions::FieldDescriptor) => {
						use FieldDescriptors as FD;
						let Some(desc_value) = capture.node.python_next_named_sibling() else {
							continue;
						};
						if !desc_value.byte_range().contains_end(offset) {
							continue;
						}

						match FD::from_str(&contents[range.clone()]) {
							Ok(FD::ComodelName) => {
								let range = desc_value.byte_range().shrink(1);
								let slice = ok!(rope.try_slice(range.clone()));
								let slice = Cow::from(slice);
								return self.index.jump_def_model(&slice);
							}
							Ok(
								descriptor @ (FD::Compute | FD::Search | FD::Inverse | FD::Related | FD::InverseName),
							) => {
								let single_field = !matches!(descriptor, FD::Related);
								let mapped_model = if matches!(descriptor, FD::InverseName) {
									extract_comodel_name(match_.captures, &contents)
										.map(|comodel_name| &contents[comodel_name.byte_range().shrink(1)])
								} else {
									this_model.inner
								};
								let root = some!(top_level_stmt(root_node, range.end));
								// same as PyCompletions::Mapped
								let Some(mapped) = self.gather_mapped(
									root,
									match_,
									Some(offset),
									desc_value.byte_range(),
									mapped_model,
									&contents,
									false,
									Some(single_field),
								) else {
									break;
								};
								let mut needle = mapped.needle;
								let mut model = _I(mapped.model);
								if !mapped.single_field {
									some!(self.index.models.resolve_mapped(&mut model, &mut needle, None).ok());
								}
								let model = _R(model);
								return self.index.jump_def_property_name(needle, model);
							}
							Ok(FD::Groups) => {
								let range = desc_value.byte_range().shrink(1);
								let value = Cow::from(ok!(rope.try_slice(range.clone())));
								let mut ref_ = None;
								determine_csv_xmlid_subgroup(&mut ref_, (&value, range), offset);
								let (needle, _) = some!(ref_);
								return self.index.jump_def_xml_id(needle, uri);
							}
							Ok(FD::ConfigParameter) => {
								let range = desc_value.byte_range().shrink(1);
								let slice = Cow::from(ok!(rope.try_slice(range)));
								return self.index.jump_def_config_parameter(&slice);
							}
							Ok(FD::Domain) => {
								let comodel_name = extract_comodel_name(match_.captures, &contents)
									.map(|comodel| &contents[comodel.byte_range().shrink(1)]);
								let mut domain_node = desc_value;
								if domain_node.kind() == "lambda" {
									domain_node = some!(domain_node.child_by_field_name("body"));
								}
								if domain_node.kind() != "list" {
									return Ok(None);
								}
								// find the domain leaf whose field name contains the cursor
								// [("age", ">", 42)]
								//    ^ this one
								let field = domain_node.named_children(&mut domain_node.walk()).find_map(|leaf| {
									if leaf.kind() != "tuple" {
										return None;
									}
									let field = leaf.python_nth_named_child::<0>()?;
									field.byte_range().contains(&offset).then_some(field)
								});
								let field = some!(field);
								let root = some!(top_level_stmt(root_node, range.end));
								// same as PyCompletions::Mapped, but resolved against the comodel
								let Some(mapped) = self.gather_mapped(
									root,
									match_,
									Some(offset),
									field.byte_range(),
									comodel_name,
									&contents,
									false,
									None,
								) else {
									break;
								};
								let mut needle = mapped.needle;
								let mut model = _I(mapped.model);
								if !mapped.single_field {
									some!(self.index.models.resolve_mapped(&mut model, &mut needle, None).ok());
								}
								return self.index.jump_def_property_name(needle, _R(model));
							}
							Err(_) => {}
						}

						return Ok(None);
					}
					Some(PyCompletions::ConfigParameter) if range.contains(&offset) => {
						let range = range.shrink(1);
						let slice = Cow::from(ok!(rope.try_slice(range)));
						return self.index.jump_def_config_parameter(&slice);
					}
					Some(PyCompletions::Request)
					| Some(PyCompletions::ForXmlId)
					| Some(PyCompletions::HasGroups)
					| Some(PyCompletions::XmlId)
					| Some(PyCompletions::MappedTarget)
					| Some(PyCompletions::Depends)
					| Some(PyCompletions::Prop)
					| Some(PyCompletions::ReadFn)
					| Some(PyCompletions::Scope)
					| Some(PyCompletions::FieldType)
					| Some(PyCompletions::ConfigParameter)
					| None => {}
				}
			}
		}

		let root = some!(top_level_stmt(root_node, offset));
		let names = SourceNames::of(&contents);
		match some!(site_at_offset(offset, root_node, &contents)) {
			CursorSite::Attribute {
				receiver, path, member, ..
			} => match self.receiver_of(receiver, path, root, &contents, &names) {
				Some(Receiver::Model(model)) => self.index.jump_def_property_name(member, model),
				// TODO: jump to the stub that declares a value's member
				Some(Receiver::Module { .. } | Receiver::Value(_)) | None => Ok(None),
			},
			CursorSite::Import { .. } | CursorSite::Name { .. } => Ok(None),
		}
	}
	/// Resolves the attribute at the cursor offset.
	/// Returns `(object, field, range)`
	#[instrument(level = "trace", skip_all, ret)]
	pub fn attribute_node_at_offset<'out>(
		mut offset: usize,
		root: Node<'out>,
		contents: &'out str,
	) -> Option<(Node<'out>, &'out str, core::ops::Range<usize>)> {
		if contents.is_empty() {
			return None;
		}
		offset = offset.clamp(0, contents.len() - 1);
		let mut cursor_node = root.descendant_for_byte_range(offset, offset)?;
		let mut real_offset = None;
		if cursor_node.is_named() && !matches!(cursor_node.kind(), "attribute" | "identifier") {
			// We got our cursor left in the middle of nowhere.
			real_offset = Some(offset);
			offset = offset.saturating_sub(1);
			cursor_node = root.descendant_for_byte_range(offset, offset)?;
		}
		trace!(
			"(attribute_node_to_offset) {} cursor={}\n  sexp={}",
			&contents[cursor_node.byte_range()],
			contents.as_bytes()[offset] as char,
			cursor_node.to_sexp(),
		);
		let lhs;
		let rhs;
		if !cursor_node.is_named() {
			// We landed on one of the punctuations inside the attribute.
			// Need to determine which one it is.
			// We cannot depend on prev_named_sibling because the AST may be all messed up
			let idx = contents[..=offset].bytes().rposition(|c| c == b'.')?;
			let ident = contents[..=idx].bytes().rposition(|c| c.is_ascii_alphanumeric())?;
			lhs = enclosing_dotted_name(root.descendant_for_byte_range(ident, ident)?, idx);
			rhs = lhs.python_next_named_sibling().and_then(|attr| match attr.kind() {
				"identifier" => Some(attr),
				"attribute" => attr.child_by_field_name("attribute"),
				_ => None,
			});
		} else if cursor_node.kind() == "attribute" {
			lhs = cursor_node.child_by_field_name("object")?;
			rhs = cursor_node.child_by_field_name("attribute");
		} else {
			match cursor_node.parent() {
				Some(parent) if parent.kind() == "attribute" => {
					lhs = parent.child_by_field_name("object")?;
					rhs = Some(cursor_node);
				}
				_ => return None,
			}
		}
		trace!(
			"(attribute_node_to_offset) lhs={} rhs={:?}",
			&contents[lhs.byte_range()],
			rhs.as_ref().map(|rhs| &contents[rhs.byte_range()]),
		);
		if lhs == cursor_node {
			// We shouldn't recurse into cursor_node itself.
			return None;
		}
		let Some(rhs) = rhs else {
			// In single-expression mode, rhs could be empty in which case
			// we return an empty needle/range.
			let offset = real_offset.unwrap_or(offset);
			return Some((lhs, "", offset..offset));
		};
		let (field, range) = if rhs.range().start_point.row != lhs.range().end_point.row {
			// tree-sitter has an issue with attributes spanning multiple lines
			// which is NOT valid Python, but allows it anyways because tree-sitter's
			// use cases don't require strict syntax trees.
			let offset = real_offset.unwrap_or(offset);
			("", offset..offset)
		} else {
			let range = rhs.byte_range();
			(&contents[range.clone()], range)
		};

		Some((lhs, field, range))
	}
	pub fn python_references(
		&self,
		params: ReferenceParams,
		rope: RopeSlice<'_>,
	) -> anyhow::Result<Option<Vec<Location>>> {
		let ByteOffset(offset) = rope_conv(params.text_document_position.position, rope);
		let uri = &params.text_document_position.text_document.uri;
		let file_path = uri.to_file_path().unwrap();
		let file_path_str = file_path.to_str().unwrap();
		let ast = self
			.ast_map
			.get(file_path_str)
			.ok_or_else(|| errloc!("Did not build AST for {}", file_path_str))?;
		let root_node = ast.root_node();
		let query = PyCompletions::query();
		let contents = Cow::from(rope);
		let mut cursor = tree_sitter::QueryCursor::new();
		let path = some!(params.text_document_position.text_document.uri.to_file_path());
		let current_module = self.index.find_module_of(&path);
		let mut this_model = ThisModel::default();

		let mut matches = cursor.matches(query, ast.root_node(), contents.as_bytes());
		while let Some(match_) = matches.next() {
			for capture in match_.captures {
				let range = capture.node.byte_range();
				match PyCompletions::from(capture.index) {
					Some(PyCompletions::XmlId) if range.contains(&offset) => {
						let range = range.shrink(1);
						let slice = Cow::from(ok!(rope.try_slice(range.clone())));
						let mut slice = slice.as_ref();
						if match_
							.nodes_for_capture_index(PyCompletions::HasGroups as _)
							.next()
							.is_some()
						{
							let mut ref_ = None;
							determine_csv_xmlid_subgroup(&mut ref_, (slice, range.clone()), offset);
							(slice, _) = some!(ref_);
						}
						return self.record_references(&path, slice, current_module);
					}
					Some(PyCompletions::Model) => {
						let range = capture.node.byte_range();
						let is_meta = match_
							.nodes_for_capture_index(PyCompletions::Prop as _)
							.next()
							.map(|prop| matches!(&contents[prop.byte_range()], "_name" | "_inherit"))
							.unwrap_or(true);
						if is_meta && range.contains(&offset) {
							let range = range.shrink(1);
							let slice = ok!(rope.try_slice(range.clone()));
							let slice = Cow::from(slice);
							let slice = some!(_G(slice));
							return self.model_references(&path, &slice.into());
						} else if range.end < offset
							&& match_
								.nodes_for_capture_index(PyCompletions::FieldType as _)
								.next()
								.is_none()
						{
							let root = some!(top_level_stmt(root_node, range.end));
							this_model.tag_model(capture.node, match_, root.byte_range(), &contents);
						}
					}
					Some(PyCompletions::FieldDescriptor) => {
						use FieldDescriptors as FD;
						let Some(desc_value) = capture.node.python_next_named_sibling() else {
							continue;
						};
						if !desc_value.byte_range().contains_end(offset) {
							continue;
						};

						match FD::from_str(&contents[range]) {
							Ok(FD::ComodelName) => {
								let range = desc_value.byte_range().shrink(1);
								let slice = ok!(rope.try_slice(range.clone()));
								let slice = Cow::from(slice);
								let slice = some!(_G(slice));
								return self.model_references(&path, &slice.into());
							}
							Ok(FD::Compute | FD::Search | FD::Inverse) => {
								let range = desc_value.byte_range().shrink(1);
								let model = some!(this_model.inner.as_ref());
								let prop = &contents[range];
								return self.index.method_references(prop, model);
							}
							Ok(FD::InverseName) => return Ok(None),
							Ok(FD::ConfigParameter) => {
								let range = desc_value.byte_range().shrink(1);
								let slice = Cow::from(ok!(rope.try_slice(range)));
								return self.index.config_parameter_references(&slice);
							}
							Ok(FD::Domain | FD::Related | FD::Groups) | Err(_) => {}
						}

						return Ok(None);
					}
					Some(PyCompletions::ConfigParameter) if range.contains(&offset) => {
						let range = range.shrink(1);
						let slice = Cow::from(ok!(rope.try_slice(range)));
						return self.index.config_parameter_references(&slice);
					}
					Some(PyCompletions::Request)
					| Some(PyCompletions::XmlId)
					| Some(PyCompletions::ForXmlId)
					| Some(PyCompletions::HasGroups)
					| Some(PyCompletions::Mapped)
					| Some(PyCompletions::MappedTarget)
					| Some(PyCompletions::Depends)
					| Some(PyCompletions::Prop)
					| Some(PyCompletions::ReadFn)
					| Some(PyCompletions::Scope)
					| Some(PyCompletions::FieldType)
					| Some(PyCompletions::ConfigParameter)
					| None => {}
				}
			}
		}

		let root = some!(top_level_stmt(root_node, offset));
		let names = SourceNames::of(&contents);
		match some!(site_at_offset(offset, root_node, &contents)) {
			CursorSite::Attribute {
				receiver, path, member, ..
			} => match self.receiver_of(receiver, path, root, &contents, &names) {
				Some(Receiver::Model(model)) => self.index.method_references(member, model),
				Some(Receiver::Module { .. } | Receiver::Value(_)) | None => Ok(None),
			},
			CursorSite::Import { .. } | CursorSite::Name { .. } => Ok(None),
		}
	}

	pub fn python_hover(&self, params: HoverParams, rope: RopeSlice<'_>) -> anyhow::Result<Option<Hover>> {
		let uri = &params.text_document_position_params.text_document.uri;
		let file_path = uri.to_file_path().unwrap();
		let file_path_str = file_path.to_str().unwrap();
		let ast = self
			.ast_map
			.get(file_path_str)
			.ok_or_else(|| errloc!("Did not build AST for {}", file_path_str))?;
		let ByteOffset(offset) = rope_conv(params.text_document_position_params.position, rope);

		let contents = Cow::from(rope);
		let root = some!(top_level_stmt(ast.root_node(), offset));
		let query = PyCompletions::query();
		let mut cursor = tree_sitter::QueryCursor::new();
		let mut this_model = ThisModel::default();

		let mut matches = cursor.matches(query, ast.root_node(), contents.as_bytes());
		while let Some(match_) = matches.next() {
			for capture in match_.captures {
				let range = capture.node.byte_range();
				match PyCompletions::from(capture.index) {
					Some(PyCompletions::Model) => {
						if range.contains_end(offset) {
							let range = range.shrink(1);
							let lsp_range = span_conv(capture.node.range());
							let slice = ok!(rope.try_slice(range.clone()));
							let slice = Cow::from(slice);
							return self.index.hover_model(&slice, Some(lsp_range), false, None);
						}
						if range.end < offset
							&& match_
								.nodes_for_capture_index(PyCompletions::Prop as _)
								.next()
								.is_some()
						{
							this_model.tag_model(capture.node, match_, root.byte_range(), &contents);
						}
					}
					Some(PyCompletions::Mapped) => {
						if range.contains(&offset) {
							let mapped = some!(self.gather_mapped(
								root,
								match_,
								Some(offset),
								range.clone(),
								this_model.inner,
								&contents,
								false,
								None,
							));
							let mut needle = mapped.needle;
							let mut model = _I(mapped.model);
							let mut range = mapped.range;
							if !mapped.single_field {
								some!(
									self.index
										.models
										.resolve_mapped(&mut model, &mut needle, Some(&mut range))
										.ok()
								);
							}
							let model = _R(model);
							return (self.index).hover_property_name(needle, model, Some(rope_conv(range, rope)));
						} else if let Some(cmdlist) = capture.node.python_next_named_sibling()
							&& Backend::is_commandlist(cmdlist, offset)
						{
							let (needle, range, model) = some!(self.gather_commandlist(
								cmdlist,
								root,
								match_,
								offset,
								range,
								this_model.inner,
								&contents,
								false,
							));
							let range = Some(rope_conv(range, rope));
							return self.index.hover_property_name(needle, _R(model), range);
						}
					}
					Some(PyCompletions::XmlId) if range.contains_end(offset) => {
						let range = range.shrink(1);
						let slice = Cow::from(ok!(rope.try_slice(range.clone())));
						let mut slice = slice.as_ref();
						if match_
							.nodes_for_capture_index(PyCompletions::HasGroups as _)
							.next()
							.is_some()
						{
							let mut ref_ = None;
							determine_csv_xmlid_subgroup(&mut ref_, (slice, range.clone()), offset);
							if let Some((needle, _)) = ref_ {
								slice = needle;
							}
						}
						return (self.index).hover_record(slice, Some(rope_conv(range.map_unit(ByteOffset), rope)));
					}
					Some(PyCompletions::Prop) if range.contains(&offset) => {
						let model = some!(this_model.inner);
						let name = &contents[range];
						let range = span_conv(capture.node.range());
						return self.index.hover_property_name(name, model, Some(range));
					}
					Some(PyCompletions::FieldDescriptor) => {
						use FieldDescriptors as FD;
						let Some(desc_value) = capture.node.python_next_named_sibling() else {
							continue;
						};
						if !desc_value.byte_range().contains_end(offset) {
							continue;
						}

						match FD::from_str(&contents[range]) {
							Ok(FD::ComodelName) => {
								let range = desc_value.byte_range().shrink(1);
								let lsp_range = span_conv(desc_value.range());
								let slice = ok!(rope.try_slice(range.clone()));
								let slice = Cow::from(slice);
								return self.index.hover_model(&slice, Some(lsp_range), false, None);
							}
							Ok(
								descriptor @ (FD::Compute | FD::Search | FD::Inverse | FD::Related | FD::InverseName),
							) => {
								let single_field = !matches!(descriptor, FD::Related);
								let mapped_model = if matches!(descriptor, FD::InverseName) {
									extract_comodel_name(match_.captures, &contents)
										.map(|comodel_name| &contents[comodel_name.byte_range().shrink(1)])
								} else {
									this_model.inner
								};
								let mapped = some!(self.gather_mapped(
									root,
									match_,
									Some(offset),
									desc_value.byte_range(),
									mapped_model,
									&contents,
									false,
									Some(single_field)
								));
								let mut needle = mapped.needle;
								let mut model = _I(mapped.model);
								let mut range = mapped.range;
								if !mapped.single_field {
									some!(
										self.index
											.models
											.resolve_mapped(&mut model, &mut needle, Some(&mut range))
											.ok()
									);
								}
								let model = _R(model);
								return (self.index).hover_property_name(needle, model, Some(rope_conv(range, rope)));
							}
							Ok(FD::Groups) => {
								let range = desc_value.byte_range().shrink(1);
								let value = Cow::from(ok!(rope.try_slice(range.clone())));
								let mut ref_ = None;
								determine_csv_xmlid_subgroup(&mut ref_, (&value, range), offset);
								let (needle, byte_range) = some!(ref_);
								return self
									.index
									.hover_record(needle, Some(rope_conv(byte_range.map_unit(ByteOffset), rope)));
							}
							Ok(FD::ConfigParameter) => {
								let range = desc_value.byte_range().shrink(1);
								let lsp_range = span_conv(desc_value.range());
								let slice = Cow::from(ok!(rope.try_slice(range)));
								return self.index.hover_config_parameter(&slice, Some(lsp_range));
							}
							Ok(FD::Domain) | Err(_) => {}
						}

						return Ok(None);
					}
					Some(PyCompletions::ConfigParameter) if range.contains_end(offset) => {
						let lsp_range = span_conv(capture.node.range());
						let range = range.shrink(1);
						let slice = Cow::from(ok!(rope.try_slice(range)));
						return self.index.hover_config_parameter(&slice, Some(lsp_range));
					}
					Some(PyCompletions::Request)
					| Some(PyCompletions::XmlId)
					| Some(PyCompletions::ForXmlId)
					| Some(PyCompletions::HasGroups)
					| Some(PyCompletions::MappedTarget)
					| Some(PyCompletions::Depends)
					| Some(PyCompletions::ReadFn)
					| Some(PyCompletions::Scope)
					| Some(PyCompletions::Prop)
					| Some(PyCompletions::FieldType)
					| Some(PyCompletions::ConfigParameter)
					| None => {}
				}
			}
		}
		let names = SourceNames::of(&contents);
		match site_at_offset(offset, ast.root_node(), &contents) {
			Some(CursorSite::Attribute {
				receiver,
				path,
				member,
				replaced,
			}) => match self.receiver_of(receiver, path, root, &contents, &names) {
				Some(Receiver::Model(model)) => {
					let lsp_range = Some(rope_conv(replaced.map_unit(ByteOffset), rope));
					return self.index.hover_property_name(member, model, lsp_range);
				}
				Some(Receiver::Module { .. } | Receiver::Value(_)) | None => {}
			},
			Some(CursorSite::Import { .. } | CursorSite::Name { .. }) | None => {}
		}

		// No matches, assume arbitrary expression.
		let root = some!(top_level_stmt(ast.root_node(), offset));
		let needle = some!(root.named_descendant_for_byte_range(offset, offset));
		let lsp_range = span_conv(needle.range());
		let Some((type_, scope)) =
			(self.index).type_of_range(root, needle.byte_range().map_unit(ByteOffset), &contents)
		else {
			return Ok(self.declared_hover(needle, root, &contents, lsp_range));
		};
		if let Some(model) = self.index.try_resolve_model(type_cache().resolve(type_), &scope) {
			let model = _R(model);
			let identifier = (needle.kind() == "identifier").then(|| &contents[needle.byte_range()]);
			return self.index.hover_model(model, Some(lsp_range), true, identifier);
		}

		self.index.hover_variable(
			(needle.kind() == "identifier").then(|| &contents[needle.byte_range()]),
			type_,
			Some(lsp_range),
		)
	}

	pub(crate) fn python_signature_help(&self, params: SignatureHelpParams) -> anyhow::Result<Option<SignatureHelp>> {
		use std::fmt::Write;

		let uri = &params.text_document_position_params.text_document.uri;
		let document = some!((self.documents).get(uri.path().as_str()));
		let file_path = uri.to_file_path().unwrap();
		let ast = some!((self.ast_map).get(file_path.to_str().unwrap()));
		let contents = Cow::from(&document.rope);

		let point = tree_sitter::Point::new(
			params.text_document_position_params.position.line as _,
			params.text_document_position_params.position.character as _,
		);
		let node = some!(ast.root_node().descendant_for_point_range(point, point));
		let mut args = node;
		while let Some(parent) = args.parent() {
			if args.kind() == "argument_list" {
				break;
			}
			args = parent;
		}

		if args.kind() != "argument_list" {
			return Ok(None);
		}

		let active_parameter = 'find_param: {
			let ByteOffset(offset) = rope_conv(params.text_document_position_params.position, document.rope.slice(..));
			if let Some(contents) = contents.get(..=offset)
				&& let Some(idx) = contents.bytes().rposition(|c| c == b',' || c == b'(')
			{
				if contents.as_bytes()[idx] == b'(' {
					break 'find_param Some(0);
				}
				let prev_param = args.descendant_for_byte_range(idx, idx).unwrap().prev_named_sibling();
				for (idx, arg) in args.named_children(&mut args.walk()).enumerate() {
					if Some(arg) == prev_param {
						// the index might be intentionally out of bounds w.r.t the actual number of arguments
						// but this is better than leaving it as None because clients infer it as the first argument
						break 'find_param Some((idx + 1) as u32);
					}
				}
			}

			None
		};

		let callee = some!(args.prev_named_sibling());
		let arity = args.named_children(&mut args.walk()).count();
		let Some((tid, _)) =
			(self.index).type_of_range(ast.root_node(), callee.byte_range().map_unit(ByteOffset), &contents)
		else {
				let overloads = some!(self.declared_at(callee, ast.root_node(), &contents));
			return Ok(Some(help_of(overloads, arity, active_parameter)));
		};
		let Type::Method(model_key, method) = type_cache().resolve(tid) else {
			return Ok(self.stub_signature_help(tid, arity, active_parameter));
		};
		let method_key = some!(_G(method));
		let rtype = (self.index).eval_method_rtype(method_key.into(), **model_key, None);
		let model = some!((self.index).models.get(model_key));
		let method_obj = some!(some!(model.methods.as_ref()).get(&method_key));

		let mut label = format!("{method}(");
		let mut parameters = vec![];

		for (idx, param) in method_obj.arguments.as_deref().unwrap_or(&[]).iter().enumerate() {
			let begin;
			if idx == 0 {
				begin = label.len();
				_ = write!(&mut label, "{param}");
			} else {
				begin = label.len() + 2;
				_ = write!(&mut label, ", {param}");
			}
			let end = label.len();
			parameters.push(ParameterInformation {
				label: ParameterLabel::LabelOffsets([begin as _, end as _]),
				documentation: None,
			});
		}

		let rtype = rtype.and_then(|rtype| self.index.type_display(rtype));
		match rtype {
			Some(rtype) => drop(write!(&mut label, ") -> {rtype}")),
			None => label.push_str(") -> ..."),
		};

		let sig = SignatureInformation {
			label,
			active_parameter,
			parameters: Some(parameters),
			documentation: method_obj.docstring.as_ref().map(|doc| {
				Documentation::MarkupContent(MarkupContent {
					kind: MarkupKind::Markdown,
					value: doc.to_string(),
				})
			}),
		};

		Ok(Some(SignatureHelp {
			signatures: vec![sig],
			active_signature: Some(0),
			active_parameter: None,
		}))
	}
	fn stub_signature_help(
		&self,
		callee: TypeId,
		arity: usize,
		active_parameter: Option<u32>,
	) -> Option<SignatureHelp> {
		let stubs = self.index.stubs.get()?;
		let overloads = match type_cache().resolve(callee) {
			Type::PythonMethod(receiver, method) => {
				let (class, access) = type_cache().resolve(receiver).accessed_class()?;
				method_signatures(stubs, class, method, access)?
			}
			Type::ClassObject(class) => match declaration_of(stubs, class.0.qualified_name())? {
				Declaration::Class(overloads) | Declaration::Function(overloads) => overloads,
				Declaration::Module(_) | Declaration::Variable(_) => return None,
			},
			// TODO: sign an instance by its `__call__`, and a callable binding by what it was annotated with
			Type::Class(..)
			| Type::Callable(_)
			| Type::Env
			| Type::RefFn
			| Type::ModelFn(_)
			| Type::Model(_)
			| Type::Super
			| Type::Method(..)
			| Type::HttpRequest
			| Type::DictBag(_)
			| Type::Tuple(_)
			| Type::Value => return None,
		};
		Some(help_of(overloads, arity, active_parameter))
	}
	fn declared_at(&self, needle: Node, root: Node, contents: &str) -> Option<Vec<StubSignature>> {
		let names = SourceNames::of(contents);
		let qualified_name = self.declared_name(needle, root, contents, &names)?;
		match declaration_of(self.index.stubs.get()?, &qualified_name)? {
			Declaration::Class(overloads) | Declaration::Function(overloads) => Some(overloads),
			Declaration::Module(_) | Declaration::Variable(_) => None,
		}
	}
	fn declared_hover(&self, needle: Node, root: Node, contents: &str, range: Range) -> Option<Hover> {
		let names = SourceNames::of(contents);
		let qualified_name = self.declared_name(needle, root, contents, &names)?;
		Some(Hover {
			range: Some(range),
			contents: HoverContents::Markup(MarkupContent {
				kind: MarkupKind::Markdown,
				value: self.index.declared_docstring(&qualified_name)?,
			}),
		})
	}
	pub(crate) fn python_code_action(
		&self,
		params: CodeActionParams,
		rope: RopeSlice<'_>,
	) -> anyhow::Result<Option<CodeActionResponse>> {
		let uri = &params.text_document.uri;
		let file_path = uri.to_file_path().unwrap();
		let file_path_str = file_path.to_str().unwrap();
		let ast = self
			.ast_map
			.get(file_path_str)
			.ok_or_else(|| errloc!("Did not build AST for {}", file_path_str))?;
		let ByteOffset(offset) = rope_conv(params.range.end, rope);
		let contents = Cow::from(rope);

		let query = PyCompletions::query();
		let mut cursor = tree_sitter::QueryCursor::new();
		// let mut this_model = ThisModel::default();

		let mut matches = cursor.matches(query, ast.root_node(), contents.as_bytes());
		while let Some(match_) = matches.next() {
			for capture in match_.captures {
				let range = capture.node.byte_range();
				match PyCompletions::from(capture.index) {
					Some(PyCompletions::Model) if range.contains_end(offset) => {
						let range = range.shrink(1);
						let slice = ok!(rope.try_slice(range.clone()));
						let slice = Cow::from(slice);
						return self.index.code_action_for_model(&slice, &file_path);
					}
					_ => {}
				}
			}
		}

		Ok(None)
	}

	fn is_commandlist(cmdlist: Node, offset: usize) -> bool {
		matches!(cmdlist.kind(), "list" | "list_comprehension")
			&& cmdlist.byte_range().contains_end(offset)
			&& cmdlist.parent().is_some_and(|parent| parent.kind() == "pair")
	}
	/// `cmdlist` must have been checked by [is_commandlist][Backend::is_commandlist] first
	///
	/// Returns `(needle, range, model)` for a field
	#[instrument(skip_all, fields(offset))]
	fn gather_commandlist<'text>(
		&self,
		cmdlist: Node,
		root: Node,
		match_: &tree_sitter::QueryMatch,
		offset: usize,
		range: std::ops::Range<usize>,
		this_model: Option<&'text str>,
		contents: &'text str,
		for_replacing: bool,
	) -> Option<(&'text str, ByteRange, Spur)> {
		let mut access = contents[range.shrink(1)].to_string();
		let mut dest = cmdlist.descendant_for_byte_range(offset, offset);
		trace!(dest = ?dest.map(|n| (n.kind(), n.byte_range())));
		debug!("cmdlist=\n{:?}", cmdlist.to_sexp());

		// If we can't find a node at the exact offset, try to find the last string node
		// This handles the case where cursor is after a string without a colon
		if dest.is_none()
			&& offset > cmdlist.start_byte()
			&& let Some(node) = cmdlist.descendant_for_byte_range(offset - 1, offset - 1)
		{
			debug!(cmdlist_node = node.kind(), "{}", &contents[node.byte_range()]);
			if matches!(node.kind(), "string" | "string_start" | "string_end") {
				// Check if this string is not part of a key-value pair (no colon after it)
				let string_node = if node.kind() == "string" { node } else { node.parent()? };
				if let Some(next_sibling) = string_node.next_sibling() {
					trace!("String has next sibling: {}", next_sibling.kind());
					if next_sibling.kind() != ":" {
						// This is an incomplete field name, provide completions
						dest = Some(string_node);
					}
				} else {
					trace!("String has no next sibling, treating as incomplete");
					// No next sibling means it's the last element, likely incomplete
					dest = Some(string_node);
				}
			}
		}

		let mut dest = dest?;

		// If we're inside a string_content node, get the parent string node
		if dest.kind() == "string_content" {
			dest = dest.parent()?;
		}

		if dest.kind() != "string" {
			dest = dest.parent()?;
		}
		if dest.kind() != "string" {
			return None;
		}

		// First check if this string is in a broken syntax situation
		// (i.e., it's a key in a dictionary without a following colon)
		let mut is_broken_syntax = false;
		if let Some(parent) = dest.parent() {
			debug!(dest_parent = parent.kind());
			if parent.kind() == "dictionary" {
				// Check if this string has a colon after it
				if let Some(next_sibling) = dest.next_sibling() {
					trace!("String next sibling kind: {}", next_sibling.kind());
					if next_sibling.kind() != ":" {
						is_broken_syntax = true;
					}
				} else {
					trace!("String has no next sibling");
					// No next sibling means it's the last element, likely incomplete
					is_broken_syntax = true;
				}
			} else if parent.kind() == "ERROR" {
				// When there's broken syntax, tree-sitter creates ERROR nodes
				// Check if any sibling of ERROR is a dictionary
				if let Some(error_parent) = parent.parent() {
					debug!(parent_of_ERROR = error_parent.kind());
					if error_parent.kind() == "dictionary" {
						// This is likely a string in a dictionary with broken syntax
						is_broken_syntax = true;
					}
				}
			}
		}

		let (needle, model_str, range) = if is_broken_syntax {
			let range = ByteRange {
				start: ByteOffset(offset),
				end: ByteOffset(offset),
			};
			// Use the this_model if available, otherwise we'll need to determine it from context
			// For command lists without explicit model, we need to continue processing
			// to determine the model from the field context
			let model = this_model.unwrap_or("");
			// the needle doesn't involve the offset here, because for jumpdef it would be more useful
			// to get a valid field we can jump to
			(&contents[dest.byte_range().shrink(1)], model, range)
		} else {
			// Normal case - complete the field name
			let Mapped {
				needle, model, range, ..
			} = self.gather_mapped(
				root,
				match_,
				Some(offset),
				dest.byte_range(),
				this_model,
				contents,
				for_replacing,
				None,
			)?;
			(needle, model, range)
		};

		debug!(needle, is_broken_syntax, model_str);

		// recursive descent to collect the chain of fields
		let mut cursor = cmdlist;
		let mut count = 0;
		while count < 30 {
			count += 1;
			let Some(candidate) = cursor.child_with_descendant(dest) else {
				debug!(count, "child_containing_descendant returned None");
				return None;
			};
			let obj;
			trace!(candidate = candidate.kind());
			if candidate.kind() == "tuple" {
				// (0, 0, {})
				obj = candidate.child_with_descendant(dest)?;
			} else if candidate.kind() == "call" {
				// Command.create({}), but we don't really care if the actual function is called.
				let args = dig!(candidate, argument_list[1])?;
				obj = args.child_with_descendant(dest)?;
			} else {
				return None;
			}
			debug!(obj = obj.kind());
			if obj.kind() == "dictionary" {
				let pair = obj.child_with_descendant(dest)?;
				trace!(pair = pair.kind());
				if pair.kind() != "pair" {
					// Check if this is a broken syntax case (string without colon)
					if pair.kind() == "string" && pair.byte_range().contains(&offset) {
						// This is a string in a dictionary without a colon
						// We're completing field names for this dictionary
						debug!("Breaking due to broken syntax string in dictionary");
						// Break out of the loop to resolve the model
						break;
					} else if pair.kind() == "ERROR" {
						// When there's broken syntax, tree-sitter might create an ERROR node
						// Check if the ERROR contains our string
						if pair.byte_range().contains(&offset) {
							debug!("Breaking due to ERROR node containing offset");
							break;
						}
					}
					trace!("Returning None: pair kind {} is not 'pair'", pair.kind());
					return None;
				}

				let key = dig!(pair, string)?;
				if key.byte_range().contains_end(offset) {
					break;
				}

				cursor = pair.child_with_descendant(dest)?;
				access.push('.');
				access.push_str(&contents[key.byte_range().shrink(1)]);
			} else if obj.kind() == "set" {
				break;
			} else {
				// TODO: (ERROR) case
				return None;
			}
		}

		if count == 30 {
			warn!("recursion limit hit");
		}

		access.push('.'); // to force resolution of the last field
		debug!(access, model_str);
		let access = &mut access.as_str();
		let mut model = _I(model_str);
		if self.index.models.resolve_mapped(&mut model, access, None).is_err() {
			debug!(access, ?model, "resolve_mapped failed");
			return None;
		}
		// debug!("Resolved model: {}", _R(model));
		debug!(needle, model = _R(model));

		Some((needle, range, model))
	}
}

#[derive(Default, Clone)]
struct ThisModel<'a> {
	inner: Option<&'a str>,
	source: ThisModelKind,
	top_level_range: core::ops::Range<usize>,
}

#[derive(Default, Clone, Copy)]
enum ThisModelKind {
	Primary,
	#[default]
	Inherited,
}

impl<'this> ThisModel<'this> {
	/// Call this on captures of index [`PyCompletions::Model`].
	#[instrument(skip_all, fields(model = &contents[model.byte_range()]))]
	fn tag_model(
		&mut self,
		model: Node,
		match_: &QueryMatch,
		top_level_range: core::ops::Range<usize>,
		contents: &'this str,
	) {
		if match_
			.nodes_for_capture_index(PyCompletions::FieldType as _)
			.next()
			.is_some()
		{
			// debug_assert!(false, "tag_model called on a class model; handle this manually");
			return;
		}

		debug_assert_eq!(model.kind(), "string");
		let (is_name, mut is_inherit) = match_
			.nodes_for_capture_index(PyCompletions::Prop as _)
			.next()
			.map(|prop| {
				let prop = &contents[prop.byte_range()];
				(prop == "_name", prop == "_inherit")
			})
			.unwrap_or((false, false));
		debug!(?top_level_range, ?self.top_level_range);
		let top_level_changed = top_level_range != self.top_level_range;
		// If still in same class AND _name already declared, skip.
		is_inherit = is_inherit && (top_level_changed || matches!(self.source, ThisModelKind::Inherited));
		if is_inherit {
			let parent = model.parent().expect(format_loc!("(tag_model) parent"));
			// _inherit = '..' OR _inherit = ['..']
			is_inherit = parent.kind() == "assignment" || parent.kind() == "list" && parent.named_child_count() == 1;
		}
		if is_inherit || is_name && top_level_changed {
			self.inner = Some(&contents[model.byte_range().shrink(1)]);
			self.top_level_range = top_level_range;
			if is_name {
				self.source = ThisModelKind::Primary;
			} else if is_inherit {
				self.source = ThisModelKind::Inherited;
			}
		}
	}
}

pub(crate) fn extract_string_needle_at_offset<'a>(
	rope: RopeSlice<'a>,
	range: core::ops::Range<usize>,
	offset: usize,
) -> anyhow::Result<(Cow<'a, str>, core::ops::Range<ByteOffset>)> {
	let slice = rope.try_slice(range.clone())?;
	let relative_offset = range.start;
	let needle = Cow::from(slice.try_slice(1..offset - relative_offset)?);
	let byte_range = range.shrink(1).map_unit(ByteOffset);
	Ok((needle, byte_range))
}

fn extract_comodel_name<'tree>(captures: &[QueryCapture<'tree>], contents: &str) -> Option<Node<'tree>> {
	for cap in captures {
		match PyCompletions::from(cap.index) {
			Some(PyCompletions::Model) => {
				if let Some(parent) = cap.node.parent()
					&& parent.kind() == "argument_list"
				{
					return Some(cap.node);
				}
			}
			Some(PyCompletions::FieldDescriptor) => {
				let Ok(FieldDescriptors::ComodelName) = FieldDescriptors::from_str(&contents[cap.node.byte_range()])
				else {
					continue;
				};
				return cap.node.python_next_named_sibling();
			}
			_ => {}
		}
	}

	None
}

fn help_of(overloads: Vec<StubSignature>, arity: usize, active_parameter: Option<u32>) -> SignatureHelp {
	let active_signature = overloads
		.iter()
		.position(|overload| overload.parameters.len() == arity)
		.unwrap_or_default();
	SignatureHelp {
		signatures: overloads
			.into_iter()
			.map(|overload| signature_of(overload, active_parameter))
			.collect(),
		active_signature: Some(active_signature as _),
		active_parameter: None,
	}
}

fn signature_of(overload: StubSignature, active_parameter: Option<u32>) -> SignatureInformation {
	SignatureInformation {
		parameters: Some(
			overload
				.parameters
				.iter()
				.map(|span| ParameterInformation {
					label: ParameterLabel::LabelOffsets([span.start, span.end]),
					documentation: None,
				})
				.collect(),
		),
		documentation: overload.docstring.map(|help| {
			Documentation::MarkupContent(MarkupContent {
				kind: MarkupKind::Markdown,
				value: help.to_string(),
			})
		}),
		label: overload.label,
		active_parameter,
	}
}
