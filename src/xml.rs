use std::borrow::Cow;
use std::cmp::Ordering;
use std::path::Path;
use std::sync::Arc;
use std::sync::atomic::Ordering::Relaxed;

use fomat_macros::fomat;
use lasso::Spur;
use tower_lsp_server::ls_types::*;
use tracing::{debug, instrument, warn};
use tree_sitter::Parser;
use xmlparser::{ElementEnd, Error, StrSpan, StreamError, Token, Tokenizer};

use crate::prelude::*;

use crate::analyze::{Scope, Type, normalize, type_cache};
use crate::component::{ComponentTemplate, PropType};
use crate::index::Index;
use crate::model::{Field, FieldKind, ModelName, PropertyKind};
use crate::python::PyCompletions;
use crate::record::{Record, RecordMetadata};
use crate::template::gather_templates;
use crate::{ImStr, errloc, format_loc, some, utils::*};
use crate::{backend::Backend, backend::Text};

#[cfg(test)]
mod tests;

pub(crate) mod schema;

/// Turn RNG schema completions for the record-relative `slice` into an LSP
/// response, mapping ranges back to document coordinates via `relative_offset`.
fn schema_completions(
	slice: &str,
	offset_at_cursor: usize,
	relative_offset: usize,
	rope: RopeSlice<'_>,
	limit: usize,
) -> Option<CompletionResponse> {
	let items = schema::completions(slice, offset_at_cursor);
	if items.is_empty() {
		return None;
	}
	let mut out = MaxVec::new(limit);
	out.extend(items.into_iter().map(|item| {
		let range = rope_conv(item.range.map_unit(|unit| ByteOffset(unit + relative_offset)), rope);
		let kind = match item.kind {
			schema::SchemaKind::Element => CompletionItemKind::CONSTRUCTOR,
			schema::SchemaKind::Attribute => CompletionItemKind::FIELD,
			schema::SchemaKind::Value => CompletionItemKind::ENUM_MEMBER,
		};
		CompletionItem {
			text_edit: Some(CompletionTextEdit::Edit(TextEdit {
				range,
				new_text: item.insert,
			})),
			insert_text_format: item.snippet.then_some(InsertTextFormat::SNIPPET),
			label: item.label,
			kind: Some(kind),
			documentation: item.doc.map(|value| {
				Documentation::MarkupContent(MarkupContent {
					kind: MarkupKind::Markdown,
					value,
				})
			}),
			..Default::default()
		}
	}));
	Some(CompletionResponse::List(CompletionList {
		is_incomplete: !out.has_space(),
		items: out.into_inner(),
	}))
}

/// Hover documentation for the schema element/attribute name under the cursor.
fn schema_hover(slice: &str, offset_at_cursor: usize, relative_offset: usize, rope: RopeSlice<'_>) -> Option<Hover> {
	let (doc, range) = schema::hover(slice, offset_at_cursor)?;
	let range = rope_conv(range.map_unit(|unit| ByteOffset(unit + relative_offset)), rope);
	Some(Hover {
		range: Some(range),
		contents: HoverContents::Markup(MarkupContent {
			kind: MarkupKind::Markdown,
			value: doc,
		}),
	})
}

/// All Odoo action model types that can be referenced in menuitem action attributes
const ACTION_MODELS: &[&str] = &[
	"ir.actions.act_window",
	"ir.actions.report",
	"ir.actions.server",
	"ir.actions.client",
	"ir.actions.act_url",
];

const VIEW_INHERIT_SNIPPET: &str = r#"<record id="" model="ir.ui.view">
    <field name="name"></field>
    <field name="model">$1</field>
    <field name="inherit_id" ref="$2"/>
    <field name="arch" type="xml">
        <${3:form}>
        	$0
        </$3>
    </field>
</record>"#;

#[derive(Debug)]
enum RefKind<'a> {
	/// `<field name=bar ref=".."/>`
	Ref(&'a str),
	Model,
	Id,
	/// A list of `(start_byte, field)` which came before this property, or empty if a top-level field.
	PropertyName(Vec<(usize, &'a str)>),
	MethodName(Vec<(usize, &'a str)>),
	TName,
	TInherit,
	TCall,
	/// ref'd value is a prop of this component.
	PropOf(&'a str),
	/// An arbitrary Python expression.
	/// Includes the relative offset of where the cursor is.
	PyExpr(usize),
	/// `<Component />`
	Component,
	/// `<field widget=".."/>`
	Widget,
	/// `<field name="tag">..</field>`
	ActionTag,
	/// `<record model="ir.config_parameter"><field name="key">..</field></record>`
	ConfigParameterKey,
}

enum Tag<'a> {
	Field,
	Button,
	Template,
	Record,
	Menuitem,
	TComponent(&'a str),
}

/// XML extensions.
impl Backend {
	pub fn update_xml(
		&self,
		root: Spur,
		text: &Text,
		uri: &Uri,
		rope: RopeSlice<'_>,
		did_save: bool,
	) -> anyhow::Result<()> {
		let text = match text {
			Text::Full(full) => Cow::Borrowed(full.as_str()),
			// Assume rope is up to date
			Text::Delta(_) => Cow::from(rope),
		};
		let mut reader = Tokenizer::from(text.as_ref());
		let mut record_ranges = vec![];
		let path = uri.to_file_path().ok_or_else(|| errloc!("uri.to_file_path failed"))?;
		let current_module = self
			.index
			.find_module_of(&path)
			.ok_or_else(|| errloc!("module_of_path for {} failed", uri.path().as_str()))?;
		let mut record_prefix = if did_save {
			Some(
				self.index
					.records
					.by_prefix
					.write()
					.expect(format_loc!("cannot acquire write lock now")),
			)
		} else {
			None
		};
		let path = uri.to_file_path().unwrap();
		let path_uri = PathSymbol::strip_root(root, &path);
		let mut config_parameters = vec![];
		loop {
			match reader.next() {
				Some(Ok(Token::ElementStart { local, span, .. })) => {
					let offset = ByteOffset(span.start());
					if matches!(local.as_str(), "record" | "template" | "menuitem") {
						let record = match local.as_str() {
							"record" => Record::from_reader(offset, current_module, path_uri, &mut reader, rope),
							"template" => Record::template(offset, current_module, path_uri, &mut reader, rope),
							"menuitem" => Record::menuitem(offset, current_module, path_uri, &mut reader, rope),
							_ => unreachable!(),
						};
						let (record, metadata) = match record {
							Ok(Some(rec)) => rec,
							Ok(None) => {
								if local.as_str() != "template" {
									continue;
								}
								// legacy <templates /> container without id=
								let mut entries = vec![];
								if let Err(err) = gather_templates(path_uri, &mut reader, rope, &mut entries, true) {
									warn!("{err}");
									continue;
								}
								record_ranges.extend(
									entries
										.into_iter()
										.map(|entry| rope_conv(entry.template.location.unwrap().range, rope)),
								);
								continue;
							}
							Err(err) => {
								warn!(
									target: "on_change_xml",
									"{local} could not be completely parsed: {}\n{err}",
									uri.path().as_str()
								);
								continue;
							}
						};
						let range = rope_conv(record.location.range, rope);
						record_ranges.push(range);
						if let Some(RecordMetadata::ConfigParameterKey { key, location }) = &metadata {
							config_parameters.push((key.clone(), location.clone()));
						}
						self.index.records.insert(
							_I(record.qualified_id()).into(),
							record,
							metadata,
							record_prefix.as_deref_mut(),
						);
					} else if local.as_str() == "templates" {
						let mut entries = vec![];
						if let Err(err) = gather_templates(path_uri, &mut reader, rope, &mut entries, false) {
							warn!("gather_templates failed: {err}");
							continue;
						}
						record_ranges.extend(
							entries
								.into_iter()
								.map(|entry| rope_conv(entry.template.location.unwrap().range, rope)),
						);
					} else if local.as_str() == "function" {
						for (record, metadata) in
							Record::from_update_xmlids(current_module, path_uri, &mut reader, rope)
						{
							self.index.records.insert(
								_I(record.qualified_id()).into(),
								record,
								metadata,
								record_prefix.as_deref_mut(),
							);
						}
					}
				}
				None => break,
				Some(Err(err)) => {
					debug!("error parsing xml:\n{err}");
					break;
				}
				_ => {}
			}
		}
		if did_save {
			self.index.remove_config_parameters_of_path(path_uri);
			self.index.insert_config_parameters(config_parameters);
		}
		self.record_ranges
			.insert(uri.path().as_str().to_string(), record_ranges.into_boxed_slice());
		Ok(())
	}
	/// Returns `(slice, offset_at_cursor, relative_offset)`.
	/// - `slice` spans the record range that contains the cursor.
	/// - `offset_at_cursor` is `position` relative to the start of the slice.
	/// - `relative_offset` is the offset of the entire slice relative to the start of the rope.
	#[instrument(skip_all)]
	pub(crate) fn record_slice<'rope>(
		&self,
		rope: RopeSlice<'rope>,
		uri: &Uri,
		position: Position,
	) -> anyhow::Result<(RopeSlice<'rope>, ByteOffset, usize)> {
		let ranges = self
			.record_ranges
			.get(uri.path().as_str())
			.ok_or_else(|| errloc!("Did not build record ranges for {}", uri.path().as_str()))?;
		let mut offset_at_cursor = rope_conv(position, rope);
		let Ok(record) = ranges.value().binary_search_by(|range| {
			if offset_at_cursor < range.start {
				Ordering::Greater
			} else if offset_at_cursor > range.end {
				Ordering::Less
			} else {
				Ordering::Equal
			}
		}) else {
			debug!("fall back to full slice");
			// let slice = Cow::from(rope.slice(..));
			return Ok((rope.slice(..), offset_at_cursor, 0));
		};
		let record_range = &ranges.value()[record];
		trace!("found {:?}, cursor={:?}", record_range.erase(), offset_at_cursor);
		let relative_offset = record_range.start.0;
		offset_at_cursor.0 = offset_at_cursor.0.saturating_sub(relative_offset);

		let slice = rope.try_slice(record_range.erase())?;

		Ok((slice, offset_at_cursor, relative_offset))
	}
	pub fn did_save_xml(&self, uri: Uri, root: Spur) -> anyhow::Result<()> {
		let rope = {
			let document = self
				.documents
				.get(uri.path().as_str())
				.ok_or_else(|| errloc!("(did_save) did not build document"))?;
			document.rope.clone()
		};
		self.update_xml(root, &Text::Delta(vec![]), &uri, rope.slice(..), true)?;
		Ok(())
	}
	/// Schema (RNG) validation: flag elements missing a mandatory attribute,
	/// child elements the grammar disallows under their parent, and attribute
	/// values outside a closed enumeration. Best-effort — bails on the first XML
	/// parse error, and is a no-op when the built-in schema is disabled for
	/// `path`. All findings are conservative: anything the grammar leaves open
	/// (wildcard children, free-form values) is never flagged.
	pub fn diagnose_xml(&self, path: &Path, rope: RopeSlice<'_>, diagnostics: &mut Vec<Diagnostic>) {
		self.index.diagnose_xml_dependencies(path, rope, diagnostics);
		if !self.xml_schema_enabled(path) {
			return;
		}
		let text = Cow::from(rope);
		let mut reader = Tokenizer::from(text.as_ref());
		let warn = |diagnostics: &mut Vec<Diagnostic>, span: core::ops::Range<usize>, message: String| {
			diagnostics.push(Diagnostic {
				range: rope_conv(span.map_unit(ByteOffset), rope),
				message,
				severity: Some(DiagnosticSeverity::WARNING),
				..Default::default()
			});
		};
		/// The start tag currently being read, pending validation at its close.
		struct Open<'a> {
			name: &'a str,
			/// Byte span of the `<name` token.
			span: core::ops::Range<usize>,
			/// Seen attributes: `(name, value, value byte span)`.
			attrs: Vec<(&'a str, &'a str, core::ops::Range<usize>)>,
		}
		// Names of the ancestor elements currently open.
		let mut stack: Vec<&str> = vec![];
		let mut current: Option<Open> = None;
		loop {
			match reader.next() {
				Some(Ok(Token::ElementStart { local, span, .. })) => {
					let name = local.as_str();
					// A child the enclosing element's content model forbids. Only
					// flag elements the grammar doesn't define at all (typos): a
					// known element in an unexpected spot is left alone, since the
					// flattened schema can't reliably judge placement.
					if let Some(&parent) = stack.last()
						&& schema::is_allowed_child(parent, name) == Some(false)
						&& schema::is_unknown_element(name)
					{
						warn(
							diagnostics,
							span.range(),
							format!("`<{name}>` is not allowed in `<{parent}>`"),
						);
					}
					current = Some(Open {
						name,
						span: span.range(),
						attrs: vec![],
					});
				}
				Some(Ok(Token::Attribute { local, value, .. })) => {
					if let Some(open) = &mut current {
						open.attrs.push((local.as_str(), value.as_str(), value.range()));
					}
				}
				// `ElementEnd::Open` (`>`) and `Empty` (`/>`) both close the start
				// tag: every attribute has been seen, so validate now.
				Some(Ok(Token::ElementEnd { end, .. })) => match end {
					ElementEnd::Open | ElementEnd::Empty => {
						let opened = matches!(end, ElementEnd::Open);
						if let Some(Open {
							name,
							span: name_span,
							attrs,
						}) = current.take()
						{
							for required in schema::required_attributes(name) {
								if !attrs.iter().any(|(attr, ..)| *attr == required) {
									warn(
										diagnostics,
										name_span.clone(),
										format!("Missing required attribute `{required}` on `<{name}>`"),
									);
								}
							}
							for (attr, value, value_span) in &attrs {
								if value.is_empty() {
									continue;
								}
								// Skip values still consistent with a valid one — an
								// exact match, or a prefix the user may be mid-typing —
								// so only definitively wrong values are flagged.
								if let Some(allowed) = schema::enum_values(name, attr)
									&& !allowed.iter().any(|v| v.starts_with(*value))
								{
									warn(
										diagnostics,
										value_span.clone(),
										format!("`{value}` is not a valid value for `{attr}` on `<{name}>`"),
									);
								}
							}
							if opened {
								stack.push(name);
							}
						}
					}
					ElementEnd::Close(..) => {
						stack.pop();
					}
				},
				None => break,
				Some(Err(_)) => break,
				_ => {}
			}
		}
	}
	pub fn xml_completions(
		&self,
		params: &CompletionParams,
		rope: RopeSlice<'_>,
	) -> anyhow::Result<Option<CompletionResponse>> {
		let position = params.text_document_position.position;
		let uri = &params.text_document_position.text_document.uri;
		let (slice, offset_at_cursor, relative_offset) = self.record_slice(rope, uri, position)?;
		let slice_str = Cow::from(slice);
		let mut reader = Tokenizer::from(slice_str.as_ref());
		let path = some!(uri.to_file_path());
		let completions_limit = self
			.workspaces
			.find_workspace_of(&path, |_, ws| ws.completions.limit)
			.unwrap_or_else(|| self.project_config.completions_limit.load(Relaxed));

		if let Some(response) = self.index.xml_completions(
			&path,
			completions_limit,
			rope,
			offset_at_cursor,
			relative_offset,
			&mut reader,
		)? {
			return Ok(Some(response));
		}
		if !self.xml_schema_enabled(&path) {
			return Ok(None);
		}
		// Fall back to schema (RNG) based element/attribute completions where the
		// semantic analyzer had nothing to offer.
		Ok(schema_completions(
			slice_str.as_ref(),
			offset_at_cursor.0,
			relative_offset,
			rope,
			completions_limit,
		))
	}
	/// Whether the built-in RELAX NG schema assistance is enabled for `path`,
	/// preferring the innermost workspace setting and falling back to the global
	/// default.
	fn xml_schema_enabled(&self, path: &Path) -> bool {
		self.workspaces
			.find_workspace_of(path, |_, ws| ws.xml.schema_completions)
			.unwrap_or_else(|| self.project_config.xml_schema_completions.load(Relaxed))
	}
	pub fn xml_is_cursor_in_text(&self, uri: &Uri, position: Position, rope: RopeSlice<'_>) -> anyhow::Result<bool> {
		let (slice, ByteOffset(offset_at_cursor), _) = self.record_slice(rope, uri, position)?;
		let slice_str = Cow::from(slice);
		let reader = Tokenizer::from(slice_str.as_ref());
		for token in reader {
			match token? {
				Token::Text { text, .. } if text.range().contains(&offset_at_cursor) => return Ok(true),
				other if token_span(&other).range().contains_end(offset_at_cursor) => return Ok(false),
				_ => {}
			}
		}
		Ok(false)
	}
	pub fn xml_jump_def(&self, params: GotoDefinitionParams, rope: RopeSlice<'_>) -> anyhow::Result<Option<Location>> {
		let position = params.text_document_position_params.position;
		let uri = &params.text_document_position_params.text_document.uri;
		let (slice, cursor_by_char, _) = self.record_slice(rope, uri, position)?;
		let slice_str = Cow::from(slice);
		let mut reader = Tokenizer::from(slice_str.as_ref());
		let XmlRefs {
			ref_at_cursor,
			ref_kind,
			model_filter,
			scope,
			arch_model: _,
		} = self.index.gather_refs(cursor_by_char, &mut reader, slice)?;

		let Some((mut needle, _)) = ref_at_cursor else {
			return Ok(None);
		};
		match ref_kind {
			Some(RefKind::Ref(_)) => self.index.jump_def_xml_id(needle, uri),
			Some(RefKind::Model) => self.index.jump_def_model(needle),
			Some(RefKind::PropertyName(access)) | Some(RefKind::MethodName(access)) => {
				let model_filters = some!(model_filter);
				// For property/method access, we expect a single model
				let mut model_filter = some!(model_filters.first()).clone();
				let mapped = format!(
					"{}.{needle}",
					access.iter().map(|(_, prop)| *prop).collect::<Vec<_>>().join(".")
				);
				if !access.is_empty() {
					needle = mapped.as_str();
					let mut model = _I(&model_filter);
					some!(self.index.models.resolve_mapped(&mut model, &mut needle, None).ok());
					model_filter = ImStr::from(_R(model));
				}
				self.index.jump_def_property_name(needle, &model_filter)
			}
			Some(RefKind::TInherit) | Some(RefKind::TName) | Some(RefKind::TCall) => {
				self.index.jump_def_template_name(needle)
			}
			Some(RefKind::PropOf(component)) => {
				if let Some((handler, _)) = needle.split_once('.') {
					needle = handler;
				}
				self.index.jump_def_component_prop(component, needle)
			}
			Some(RefKind::Id) => self.index.jump_def_xml_id(needle, uri),
			Some(RefKind::PyExpr(py_offset)) => {
				// TODO: More general Python jumpdefs like mapped properties
				let mut parser = Parser::new();
				parser.set_language(&tree_sitter_python::LANGUAGE.into()).unwrap();
				let ast = some!(parser.parse(needle, None));
				let root = ast.root_node();
				let (orig_scope, scope) = Index::walk_scope(root, Some(scope), |scope, node| {
					self.index.build_scope(scope, node, py_offset, needle)
				});
				let scope = scope.unwrap_or(orig_scope);

				let mut cursor = QueryCursor::new();
				let mut matches = cursor.matches(PyCompletions::query(), root, needle.as_bytes());
				while let Some(match_) = matches.next() {
					for capture in match_.captures {
						let range = capture.node.byte_range();
						match PyCompletions::from(capture.index) {
							Some(PyCompletions::XmlId) if range.contains(&py_offset) => {
								return self.index.jump_def_xml_id(&needle[range.shrink(1)], uri);
							}
							Some(PyCompletions::Model) if range.contains(&py_offset) => {
								return self.index.jump_def_model(&needle[range.shrink(1)]);
							}
							_ => {}
						}
					}
				}
				let (object, field, _) = some!(Self::attribute_node_at_offset(py_offset, ast.root_node(), needle));
				let model = some!(self.index.type_of(object, &scope, needle));
				let model = type_cache().resolve(model);
				let model = some!(self.index.try_resolve_model(model, &Scope::default()));
				self.index.jump_def_property_name(field, _R(model))
			}
			Some(RefKind::Component) => {
				let component = some!(_G(needle));
				let component = some!(self.index.components.get(&component));
				let Some(ComponentTemplate::Name(template)) = component.template.as_ref() else {
					return Ok(None);
				};
				self.index.jump_def_template_name(_R(*template))
			}
			Some(RefKind::Widget) => self.index.jump_def_widget(needle),
			Some(RefKind::ActionTag) => self.index.jump_def_action_tag(needle),
			Some(RefKind::ConfigParameterKey) => self.index.jump_def_config_parameter(needle),
			None => Ok(None),
		}
	}
	pub fn xml_references(
		&self,
		params: ReferenceParams,
		rope: RopeSlice<'_>,
	) -> anyhow::Result<Option<Vec<Location>>> {
		let position = params.text_document_position.position;
		let uri = &params.text_document_position.text_document.uri;
		let path = some!(uri.to_file_path());
		let (slice, cursor_by_char, _) = self.record_slice(rope, uri, position)?;
		let slice_str = Cow::from(slice);
		let mut reader = Tokenizer::from(slice_str.as_ref());
		let XmlRefs {
			ref_at_cursor: cursor_value,
			ref_kind,
			..
		} = self.index.gather_refs(cursor_by_char, &mut reader, slice)?;

		let (cursor_value, _) = some!(cursor_value);
		let current_module = self.index.find_module_of(&path);
		match ref_kind {
			Some(RefKind::Model) => {
				let model = some!(_G(cursor_value));
				self.model_references(&path, &model.into())
			}
			Some(RefKind::Ref(_)) | Some(RefKind::Id) => self.record_references(&path, cursor_value, current_module),
			Some(RefKind::TInherit) | Some(RefKind::TCall) => self.index.template_references(cursor_value, true),
			Some(RefKind::TName) => self.index.template_references(cursor_value, false),
			Some(RefKind::ConfigParameterKey) => self.index.config_parameter_references(cursor_value),
			Some(RefKind::PyExpr(_))
			| Some(RefKind::PropertyName(_))
			| Some(RefKind::MethodName(_))
			| Some(RefKind::PropOf(..))
			| Some(RefKind::Component)
			| Some(RefKind::Widget)
			| Some(RefKind::ActionTag)
			| None => Ok(None),
		}
	}
	pub fn xml_hover(&self, params: HoverParams, rope: RopeSlice<'_>) -> anyhow::Result<Option<Hover>> {
		let position = params.text_document_position_params.position;
		let uri = &params.text_document_position_params.text_document.uri;
		let path = some!(uri.to_file_path());
		let (slice, offset_at_cursor, relative_offset) = self.record_slice(rope, uri, position)?;
		let slice_str = Cow::from(slice);
		let mut reader = Tokenizer::from(slice_str.as_ref());
		let XmlRefs {
			ref_at_cursor,
			ref_kind,
			model_filter,
			scope,
			arch_model: _,
		} = self.index.gather_refs(offset_at_cursor, &mut reader, slice)?;

		let Some((mut needle, ref_range)) = ref_at_cursor else {
			// No semantic ref at the cursor — try schema (RNG) documentation for
			// the element/attribute name under it, unless the user disabled it.
			if !self.xml_schema_enabled(&path) {
				return Ok(None);
			}
			return Ok(schema_hover(
				slice_str.as_ref(),
				offset_at_cursor.0,
				relative_offset,
				rope,
			));
		};

		let mut lsp_range = Some(rope_conv(
			ref_range.clone().map_unit(|unit| ByteOffset(unit + relative_offset)),
			rope,
		));
		let current_module = self.index.find_module_of(&path);
		match ref_kind {
			Some(RefKind::Model) => self.index.hover_model(needle, lsp_range, false, None),
			Some(RefKind::Ref(_)) => {
				if needle.contains('.') {
					self.index.hover_record(needle, lsp_range)
				} else {
					let current_module = some!(current_module);
					let xml_id = format!("{}.{}", _R(current_module), needle);
					self.index.hover_record(&xml_id, lsp_range)
				}
			}
			Some(RefKind::PropertyName(access)) | Some(RefKind::MethodName(access)) => {
				// let model = some!(model_filter);
				let model_filters = some!(model_filter);
				// For property/method access, we expect a single model
				let mut model_filter = some!(model_filters.first()).clone();
				let mapped = format!(
					"{}.{needle}",
					access.iter().map(|(_, field)| *field).collect::<Vec<_>>().join(".")
				);
				if !access.is_empty() {
					needle = mapped.as_str();
					let mut model = _I(&model_filter);
					some!(self.index.models.resolve_mapped(&mut model, &mut needle, None).ok());
					model_filter = ImStr::from(_R(model));
				}
				self.index.hover_property_name(needle, &model_filter, lsp_range)
			}
			Some(RefKind::Id) => {
				let current_module = some!(current_module);
				let xml_id = if needle.contains('.') {
					Cow::from(needle)
				} else {
					format!("{}.{}", _R(current_module), needle).into()
				};
				self.index.hover_record(&xml_id, lsp_range)
			}
			Some(RefKind::TInherit) | Some(RefKind::TCall) => Ok(self.index.hover_template(needle, lsp_range)),
			Some(RefKind::PyExpr(py_offset)) => {
				let mut parser = Parser::new();
				parser.set_language(&tree_sitter_python::LANGUAGE.into()).unwrap();
				let ast = some!(parser.parse(needle, None));
				let root = ast.root_node();
				let (tid, scope) = some!(self.index.type_of_node(
					Some(scope),
					root,
					ByteOffset(py_offset)..ByteOffset(py_offset),
					needle
				));
				let mut display = needle;
				if let Some(ident) = root.descendant_for_byte_range(py_offset, py_offset)
					&& ident.kind() == "identifier"
				{
					display = &slice_str[ident.byte_range().map_unit(|it| it + ref_range.start)];
				}
				if let Some(model) = (self.index).try_resolve_model(type_cache().resolve(tid), &scope) {
					return self.index.hover_model(_R(model), lsp_range, true, Some(display));
				} else if let Some((object, field, _range)) = Self::attribute_node_at_offset(py_offset, root, needle) {
					let model = some!(self.index.type_of(object, &scope, needle));
					let model = type_cache().resolve(model);
					let model = some!(self.index.try_resolve_model(model, &scope));
					return self.index.hover_property_name(field, _R(model), None);
				}

				let type_ = self.index.type_display(tid);
				let type_ = type_.as_deref().unwrap_or("Any");
				Ok(Some(Hover {
					range: lsp_range,
					contents: HoverContents::Scalar(MarkedString::from_language_code(
						"python".to_string(),
						format!("(local) {display}: {type_}"),
					)),
				}))
			}
			Some(RefKind::Component) => Ok(self.index.hover_component(needle, lsp_range)),
			Some(RefKind::ConfigParameterKey) => self.index.hover_config_parameter(needle, lsp_range),
			Some(RefKind::PropOf(component_key)) => {
				if let Some((handler, _)) = needle.split_once('.') {
					// accept handler.bind syntax as well
					if let Some(lsp_range) = lsp_range.as_mut() {
						lsp_range.end.character = lsp_range.start.character + handler.len() as u32;
					}
					needle = handler;
				}
				let prop = some!(_G(needle));
				let component = some!(_G(component_key));
				let component = some!(self.index.components.get(&component));
				let field = some!(component.props.get(&prop.into()));
				let type_descriptor = field.type_ & !(PropType::Optional | PropType::Array);
				let needs_paren = field.type_.contains(PropType::Array) && type_descriptor.iter().count() > 1;
				let contents = fomat! {
					"(property) " (component_key) "." (needle)
					if field.type_.contains(PropType::Optional) { "?" } ": "
					if needs_paren { "(" }
					for type_ in type_descriptor.iter() {
						match type_ {
							PropType::String => { "string" }
							PropType::Number => { "number" }
							PropType::Boolean => { "boolean" }
							PropType::Object => { "object" }
							PropType::Function => { "Function" }
							_ => { "unknown" }
						}
					}
					separated { " | " }
					if needs_paren { ")" }
					if field.type_.contains(PropType::Array) { "[]" }
				};
				Ok(Some(Hover {
					range: lsp_range,
					contents: HoverContents::Scalar(MarkedString::LanguageString(LanguageString {
						language: "ts".to_string(),
						value: contents,
					})),
				}))
			}
			Some(RefKind::TName) | Some(RefKind::Widget) | Some(RefKind::ActionTag) | None => {
				#[cfg(not(debug_assertions))]
				return Ok(None);

				#[cfg(debug_assertions)]
				{
					let contents = format!("{:#?}", (needle, ref_kind, model_filter));
					Ok(Some(Hover {
						contents: HoverContents::Scalar(MarkedString::LanguageString(LanguageString {
							language: "rust".to_string(),
							value: contents,
						})),
						range: lsp_range,
					}))
				}
			}
		}
	}
	pub fn xml_code_actions(
		&self,
		params: CodeActionParams,
		rope: RopeSlice<'_>,
	) -> anyhow::Result<Option<CodeActionResponse>> {
		let uri = &params.text_document.uri;
		let position = params.range.start;
		let (slice, offset_at_cursor, _) = self.record_slice(rope, uri, position)?;
		let slice_str = Cow::from(slice);
		let mut reader = Tokenizer::from(slice_str.as_ref());

		let XmlRefs {
			ref_at_cursor,
			ref_kind,
			..
		} = self.index.gather_refs(offset_at_cursor, &mut reader, slice)?;
		let (Some((value, _)), Some(RefKind::Component)) = (ref_at_cursor, ref_kind) else {
			return Ok(None);
		};

		Ok(Some(vec![CodeActionOrCommand::Command(Command {
			title: "Go to Owl component".to_string(),
			command: "goto_owl".to_string(),
			arguments: Some(vec![String::new().into(), value.into()]),
		})]))
	}
	pub(crate) fn xml_debug_inspect_type(
		&self,
		params: TextDocumentPositionParams,
		rope: RopeSlice<'_>,
	) -> anyhow::Result<Option<String>> {
		let position = params.position;
		let uri = &params.text_document.uri;
		let (slice, offset_at_cursor, _) = some!(self.record_slice(rope.slice(..), uri, position).ok());
		let slice_str = Cow::from(slice);
		let mut reader = Tokenizer::from(slice_str.as_ref());
		let XmlRefs {
			ref_at_cursor,
			ref_kind,
			scope,
			..
		} = self.index.gather_refs(offset_at_cursor, &mut reader, slice)?;
		let (Some((needle, _)), Some(RefKind::PyExpr(py_offset))) = (ref_at_cursor, ref_kind) else {
			return Ok(None);
		};
		let mut parser = Parser::new();
		parser.set_language(&tree_sitter_python::LANGUAGE.into()).unwrap();
		let ast = some!(parser.parse(needle, None));
		let root = ast.root_node();
		let (type_, _) =
			some!((self.index).type_of_node(Some(scope), root, ByteOffset(py_offset)..ByteOffset(py_offset), needle));
		Ok(Some(format!("{type_:?}").replacen("Text::", "", 1)))
	}
}

impl Index {
	pub fn diagnose_xml_dependencies(&self, path: &Path, rope: RopeSlice<'_>, diagnostics: &mut Vec<Diagnostic>) {
		let Some(module) = self.find_module_of(path) else {
			return;
		};
		let text = Cow::from(rope);
		let mut reader = Tokenizer::from(text.as_ref());
		while let Some(Ok(token)) = reader.next() {
			let Token::Attribute { local, value, .. } = token else {
				continue;
			};
			let attribute = local.as_str();
			let references = match attribute {
				"groups" => csv_entries(value.as_str(), value.range().start).collect::<Vec<_>>(),
				"ref" | "parent" | "action" | "inherit_id" | "t-call" | "t-inherit" => {
					vec![(value.as_str(), value.range())]
				}
				_ => continue,
			};
			let owner_of = |needle: &str| match attribute {
				"t-call" | "t-inherit" => self.module_of_template(needle),
				_ => self.module_of_record(needle),
			};
			for (needle, span) in references {
				let Some(owner) = owner_of(needle) else {
					continue;
				};
				if !self.lacks_dependency(module, owner) {
					continue;
				}
				diagnostics.push(Diagnostic {
					range: rope_conv(span.map_unit(ByteOffset), rope),
					message: format!("`{}` is not a dependency of `{}`", _R(owner), _R(module)),
					severity: Some(DiagnosticSeverity::WARNING),
					..Default::default()
				});
			}
		}
	}
	fn xml_completions<'read>(
		&self,
		path: &Path,
		completions_limit: usize,
		rope: RopeSlice<'read>,
		offset_at_cursor: ByteOffset,
		relative_offset: usize,
		reader: &mut Tokenizer<'read>,
	) -> Result<Option<CompletionResponse>, anyhow::Error> {
		let current_module = self.find_module_of(path).expect("must be in a module");

		let mut items = MaxVec::new(completions_limit);
		let XmlRefs {
			ref_at_cursor,
			ref_kind,
			model_filter,
			scope,
			arch_model,
		} = self.gather_refs(offset_at_cursor, reader, rope)?;
		let (Some((value, value_range)), Some(record_field)) = (ref_at_cursor, ref_kind) else {
			return Ok(None);
		};
		let mut needle = if offset_at_cursor.0 >= value_range.end {
			// Cursor is at or after the end of the value, use the full value as needle
			value
		} else if offset_at_cursor.0 >= value_range.start {
			// Cursor is within the value, use substring up to cursor
			&value[..offset_at_cursor.0 - value_range.start]
		} else {
			// Cursor is before the value, use empty needle
			""
		};
		let replace_range = value_range.clone().map_unit(|unit| ByteOffset(unit + relative_offset));
		match record_field {
			RefKind::Ref(relation) => {
				let model_filters = some!(model_filter);
				// For Ref relation, we expect a single model
				let model_key = some!(model_filters.first());
				let model = some!(_G(model_key));
				let relation = {
					let fields = some!(self.models.populate_properties(model.into(), &[])).downgrade();
					let fields = some!(fields.fields.as_ref());
					let relation = some!(_G(relation));
					let Some(Field {
						kind: FieldKind::Relational(relation),
						..
					}) = fields.get(&relation).map(Arc::as_ref)
					else {
						return Ok(None);
					};
					*relation
				};
				self.complete_xml_id(
					needle,
					replace_range,
					rope,
					Some(&[ImStr::from(_R(relation))]),
					current_module,
					arch_model.map(|model| _I(&model).into()),
					&mut items,
				)?
			}
			RefKind::Model => {
				let range = rope_conv(replace_range, rope);
				self.complete_model(needle, range, &mut items)?
			}
			ref ref_kind @ RefKind::PropertyName(ref access) | ref ref_kind @ RefKind::MethodName(ref access) => {
				let model_filters = some!(model_filter);
				// For property/method access, we expect a single model
				let mut model_filter = some!(model_filters.first()).clone();
				let mapped = format!(
					"{}.{needle}",
					access.iter().map(|(_, field)| *field).collect::<Vec<_>>().join(".")
				);
				if !access.is_empty() {
					needle = mapped.as_str();
					let mut model = _I(&model_filter);
					some!(self.models.resolve_mapped(&mut model, &mut needle, None).ok());
					model_filter = ImStr::from(_R(model));
				}
				let for_only_prop = Some(if matches!(ref_kind, RefKind::MethodName(_)) {
					PropertyKind::Method
				} else {
					PropertyKind::Field
				});
				self.complete_property_name(
					needle,
					replace_range,
					model_filter,
					rope,
					for_only_prop,
					None,
					true,
					false,
					&mut items,
				)?;
			}
			RefKind::TInherit | RefKind::TCall => {
				let range = rope_conv(replace_range, rope);
				self.complete_template_name(needle, range, &mut items)?;
			}
			RefKind::PropOf(component) => {
				self.complete_component_prop(/*needle,*/ replace_range, rope, component, &mut items)?;
			}
			RefKind::Id => {
				self.complete_xml_id(
					needle,
					replace_range,
					rope,
					model_filter.as_deref(),
					current_module,
					None,
					&mut items,
				)?;
			}
			RefKind::PyExpr(py_offset) => 'expr: {
				let mut parser = Parser::new();
				parser.set_language(&tree_sitter_python::LANGUAGE.into()).unwrap();
				let ast = some!(parser.parse(value, None));
				let Some((object, field, range)) = Backend::attribute_node_at_offset(py_offset, ast.root_node(), value)
				else {
					// Suggest items in the current scope
					items.extend(scope.iter().map(|(ident, tid)| {
						let Some(model) = self.try_resolve_model(type_cache().resolve(tid), &scope) else {
							return CompletionItem {
								label: ident.to_string(),
								kind: Some(CompletionItemKind::VARIABLE),
								..Default::default()
							};
						};
						let model_name = _R(model);
						let documentation = self.models.get(&model).map(|model| {
							Documentation::MarkupContent(MarkupContent {
								kind: MarkupKind::Markdown,
								value: self.model_docstring(&model, Some(model_name), Some(ident)),
							})
						});
						CompletionItem {
							label: ident.to_string(),
							kind: Some(CompletionItemKind::VARIABLE),
							detail: Some(model_name.to_string()),
							documentation,
							..Default::default()
						}
					}));
					break 'expr;
				};
				// in this case walk_scope eventually ends so just retrieve the scope under its control
				let (default_scope, scope) = Index::walk_scope(ast.root_node(), Some(scope.clone()), |scope, node| {
					self.build_scope(scope, node, range.end, value)
				});
				let scope = scope.unwrap_or(default_scope);
				let model = some!(self.type_of(object, &scope, value));
				let model = type_cache().resolve(model);
				let model = some!(self.try_resolve_model(model, &scope));
				let needle_end = py_offset.saturating_sub(range.start);
				let mut needle = field;
				if !needle.is_empty() && needle_end < needle.len() {
					needle = &needle[..needle_end];
				}
				let anchor = value_range.start + relative_offset;
				self.complete_property_name(
					needle,
					range.map_unit(|rel_unit| ByteOffset(rel_unit + anchor)),
					ImStr::from(_R(model)),
					rope,
					None, // Field would be better, but leave this here at least until @property is implemented
					None,
					false,
					false,
					&mut items,
				)?;
			}
			RefKind::Widget => {
				self.complete_widget(/*needle/, */ replace_range, rope, &mut items)?;
			}
			RefKind::ActionTag => {
				self.complete_action_tag(/*needle/, */ replace_range, rope, &mut items)?;
			}
			RefKind::TName | RefKind::Component | RefKind::ConfigParameterKey => return Ok(None),
		}

		Ok(Some(CompletionResponse::List(CompletionList {
			is_incomplete: !items.has_space(),
			items: items.into_inner(),
		})))
	}
	/// The main function that determines all the information needed
	/// to resolve the symbol at the cursor.
	#[instrument(level = "trace", skip_all, ret)]
	fn gather_refs<'read>(
		&self,
		offset_at_cursor: ByteOffset,
		reader: &mut Tokenizer<'read>,
		slice: RopeSlice<'read>,
	) -> anyhow::Result<XmlRefs<'read>> {
		let mut tag = None;
		let mut ref_at_cursor = None::<(&str, core::ops::Range<usize>)>;
		let mut ref_kind = None;
		let mut model_filter = None;
		let mut template_mode = false;
		let offset_at_cursor = offset_at_cursor.0;

		let mut arch_model = None;
		// <field name="arch">..</field>
		let mut arch_mode = false;
		let mut arch_depth = 0;
		let mut depth = 0;
		let mut expect_model_string = false;
		let mut expect_template_string = false;
		let mut expect_action_tag = false;
		let mut expect_config_parameter_key = false;
		// <record model="ir.config_parameter">
		let mut config_parameter_record = false;
		// <record model="ir.actions.server">
		let mut server_action = false;
		let mut server_action_model = None::<StrSpan>;
		let mut expect_model_id_ref = false;
		let mut expect_code_string = false;
		let mut button_type: Option<&str> = None;
		let mut scope = Scope::default();
		let mut parser = Parser::new();
		parser.set_language(&tree_sitter_python::LANGUAGE.into()).unwrap();

		let mut foreach_as = attr_pair("t-foreach", "t-as");
		let mut set_value = attr_pair("t-set", "t-value");

		struct FieldAccess<'a> {
			field: StrSpan<'a>,
			depth: u32,
		}
		let mut accesses: Vec<FieldAccess> = vec![];
		let mut field_has_position = false;

		for token in reader {
			match token {
				Ok(Token::ElementStart { local, prefix, .. }) => {
					expect_model_string = false;
					expect_model_id_ref = false;
					expect_code_string = false;
					field_has_position = false;
					depth += 1;
					match local.as_str() {
						"field" => tag = Some(Tag::Field),
						"button" => {
							tag = Some(Tag::Button);
							button_type = None;
						}
						"template" => {
							tag = Some(Tag::Template);
							model_filter = Some(vec![ImStr::from("ir.ui.view")]);
						}
						"record" => tag = Some(Tag::Record),
						"menuitem" => tag = Some(Tag::Menuitem),
						"templates" => {
							template_mode = true;
						}
						component if template_mode && component.starts_with(|c| char::is_ascii_uppercase(&c)) => {
							tag = Some(Tag::TComponent(component));
							if prefix.is_empty() && local.range().contains_end(offset_at_cursor) {
								ref_at_cursor = Some((local.as_str(), local.range()));
								ref_kind = Some(RefKind::Component);
							}
						}
						_ if arch_mode => tag = None,
						_ => {}
					}
				}
				// <field name=.. ref=.. />
				Ok(Token::Attribute { local, value, .. }) if matches!(tag, Some(Tag::Field)) => {
					let value_in_range = value.range().contains_end(offset_at_cursor);
					match local.as_str() {
						"ref" if value_in_range => {
							ref_at_cursor = Some((value.as_str(), value.range()));
						}
						"ref" if expect_model_id_ref => {
							expect_model_id_ref = false;
							server_action_model = Some(value);
						}
						"name" if value_in_range => {
							ref_at_cursor = Some((value.as_str(), value.range()));
							ref_kind = Some(RefKind::PropertyName(
								accesses
									.iter()
									.map(|access| (access.field.start(), access.field.as_str()))
									.collect(),
							));
						}
						"name" if matches!(value.as_str(), "model" | "res_model") => {
							// contents should be a model string like res.partner
							// `res_model` is on ir.actions.act_window
							expect_model_string = true;
						}
						"name" if value.as_str() == "report_name" => {
							// string reference to a template (ir.ui.view)
							expect_template_string = true;
						}
						"name" if value.as_str() == "tag" => {
							// ir.actions tag for a client action (on the `actions` registry)
							expect_action_tag = true;
						}
						"name" if config_parameter_record && value.as_str() == "key" => {
							// contents are an ir.config_parameter key
							expect_config_parameter_key = true;
						}
						"name" if server_action && value.as_str() == "model_id" => {
							// determines the evaluation model of the server action's code
							ref_kind = Some(RefKind::Ref(value.as_str()));
							expect_model_id_ref = true;
						}
						"name" if server_action && value.as_str() == "code" => {
							// contents are Python code evaluated on the server action's model
							expect_code_string = true;
						}
						"name" if value.as_str() == "arch" => {
							arch_mode = true;
							arch_depth = depth
						}
						"name" => {
							// <field ref=.. name=.. />
							ref_kind = Some(RefKind::Ref(value.as_str()));
							if arch_mode && !field_has_position {
								accesses.push(FieldAccess { field: value, depth });
							}
						}
						"position" => {
							field_has_position = true;
							match accesses.last() {
								Some(access) if depth == access.depth => {
									accesses.pop();
								}
								_ => {}
							}
						}
						"groups" if value_in_range => {
							ref_kind = Some(RefKind::Id);
							model_filter = Some(vec![ImStr::from("res.groups")]);
							arch_model = None;
							determine_csv_xmlid_subgroup_of_xmlspan(&mut ref_at_cursor, value, offset_at_cursor);
						}
						"widget" if value_in_range && arch_depth > 0 => {
							ref_kind = Some(RefKind::Widget);
							ref_at_cursor = Some((value.as_str(), value.range()));
						}
						_ => {}
					}
				}
				// <button name=.. />
				Ok(Token::Attribute { local, value, .. }) if matches!(tag, Some(Tag::Button)) => match local.as_str() {
					"type" => {
						button_type = Some(value.as_str());
					}
					"name" if value.range().contains_end(offset_at_cursor) => {
						if value.as_str().starts_with("%(") {
							if value.as_str().ends_with(")d") {
								let inner = &value.as_str()[2..value.as_str().len() - 2];
								let start_offset = value.range().start + 2;
								let end_offset = value.range().end - 2;
								ref_at_cursor = Some((inner, start_offset..end_offset));
							} else {
								let inner = &value.as_str()[2..];
								let start_offset = value.range().start + 2;
								let end_offset = value.range().end;
								ref_at_cursor = Some((inner, start_offset..end_offset));
							}
							ref_kind = Some(RefKind::Id);
							model_filter = Some(ACTION_MODELS.iter().map(|&s| s.into()).collect());
						} else if button_type == Some("action") {
							ref_at_cursor = Some((value.as_str(), value.range()));
							ref_kind = Some(RefKind::Id);
							model_filter = Some(ACTION_MODELS.iter().map(|&s| s.into()).collect());
						} else {
							ref_at_cursor = Some((value.as_str(), value.range()));
							ref_kind = Some(RefKind::MethodName(vec![]));
						}
					}
					_ => {}
				},
				// <template inherit_id=.. />
				Ok(Token::Attribute { local, value, .. })
					if matches!(tag, Some(Tag::Template))
						&& value.range().contains_end(offset_at_cursor)
						&& matches!(local.as_str(), "inherit_id" | "t-call") =>
				{
					ref_at_cursor = Some((value.as_str(), value.range()));
					ref_kind = Some(RefKind::Ref("inherit_id"));
				}
				// <record model=.. />
				Ok(Token::Attribute { local, value, .. })
					if matches!(tag, Some(Tag::Record)) && local.as_str() == "model" =>
				{
					if value.range().contains_end(offset_at_cursor) {
						ref_at_cursor = Some((value.as_str(), value.range()));
						ref_kind = Some(RefKind::Model);
					} else {
						server_action = value.as_str() == "ir.actions.server";
						config_parameter_record = value.as_str() == "ir.config_parameter";
						model_filter = Some(vec![ImStr::from(value.as_str())]);
					}
				}
				Ok(Token::Attribute { local, value, .. })
					if matches!(tag, Some(Tag::Record | Tag::Template | Tag::Menuitem))
						&& local == "id" && value.range().contains_end(offset_at_cursor) =>
				{
					ref_at_cursor = Some((value.as_str(), value.range()));
					ref_kind = Some(RefKind::Id);
					arch_model = None;
					match tag {
						Some(Tag::Template) => {
							model_filter = Some(vec![ImStr::from("ir.ui.view")]);
						}
						Some(Tag::Menuitem) => {
							model_filter = Some(vec![ImStr::from("ir.ui.menu")]);
						}
						_ => {}
					}
				}
				// <menuitem parent=.. action=.. />
				Ok(Token::Attribute { local, value, .. })
					if matches!(tag, Some(Tag::Menuitem)) && value.range().contains_end(offset_at_cursor) =>
				{
					match local.as_str() {
						"parent" => {
							ref_at_cursor = Some((value.as_str(), value.range()));
							ref_kind = Some(RefKind::Ref("parent_id"));
							model_filter = Some(vec![ImStr::from("ir.ui.menu")]);
						}
						"action" => {
							ref_at_cursor = Some((value.as_str(), value.range()));
							ref_kind = Some(RefKind::Id);
							model_filter = Some(ACTION_MODELS.iter().map(|&s| s.into()).collect());
						}
						"groups" => {
							ref_kind = Some(RefKind::Id);
							arch_model = None;
							model_filter = Some(vec!["res.groups".into()]);
							determine_csv_xmlid_subgroup_of_xmlspan(&mut ref_at_cursor, value, offset_at_cursor);
						}
						_ => {}
					}
				}
				// <Component prop=.. />
				Ok(Token::Attribute { local, .. })
					if matches!(tag, Some(Tag::TComponent(..))) && local.range().contains_end(offset_at_cursor) =>
				{
					let Some(Tag::TComponent(component)) = tag else {
						unreachable!()
					};
					ref_at_cursor = Some((local.as_str(), local.range()));
					ref_kind = Some(RefKind::PropOf(component));
				}
				// catchall cases
				Ok(Token::Attribute { local, value, .. }) if value.range().contains_end(offset_at_cursor) => {
					match local.as_str() {
						"t-name" => {
							ref_at_cursor = Some((value.as_str(), value.range()));
							ref_kind = Some(RefKind::TName);
						}
						"t-inherit" => {
							ref_at_cursor = Some((value.as_str(), value.range()));
							ref_kind = Some(RefKind::TInherit);
						}
						"t-call" => {
							ref_at_cursor = Some((value.as_str(), value.range()));
							ref_kind = Some(RefKind::TCall);
						}
						t_attr if !template_mode && is_python_expression_attribute(t_attr) => {
							ref_at_cursor = Some((value.as_str(), value.range()));
							let py_offset = offset_at_cursor.saturating_sub(value.start());
							ref_kind = Some(RefKind::PyExpr(py_offset));
						}
						"groups" => {
							ref_kind = Some(RefKind::Id);
							model_filter = Some(vec![ImStr::from("res.groups")]);
							arch_model = None;
							determine_csv_xmlid_subgroup_of_xmlspan(&mut ref_at_cursor, value, offset_at_cursor);
						}
						_ => {}
					}
				}
				// general bookkeeping
				Ok(Token::Attribute { local, value, .. }) => {
					(foreach_as.accept(local.as_str(), value)).and_then(|((foreach, _), (as_, _))| {
						let ast = parser.parse(&*foreach, None)?;
						self.insert_in_scope(&mut scope, &as_, ast.root_node(), &foreach, true)
							.inspect_err(|err| {
								debug!("(gather_refs) foreach_as failed: {err}");
							})
							.ok()
					});
					(set_value.accept(local.as_str(), value)).and_then(|((set, _), (value, _))| {
						let ast = parser.parse(&*value, None)?;
						_ = self
							.insert_in_scope(&mut scope, &set, ast.root_node(), &value, false)
							.inspect_err(|err| {
								debug!("(gather_refs) set_value failed: {err}");
							});
						Some(())
					});
					if local.as_str() == "t-name" && !template_mode {
						template_mode = true;
					}
				}
				Ok(Token::Text { text }) if expect_model_string => {
					expect_model_string = false;
					if text.range().contains_end(offset_at_cursor) {
						ref_at_cursor = Some((text.as_str(), text.range()));
						ref_kind = Some(RefKind::Model);
					} else {
						arch_model = Some(text);
					}
				}
				Ok(Token::Text { text }) if expect_template_string => {
					expect_template_string = false;
					if text.range().contains_end(offset_at_cursor) {
						ref_at_cursor = Some((text.as_str(), text.range()));
						ref_kind = Some(RefKind::Ref("inherit_id"));
						model_filter = Some(vec![ImStr::from("ir.ui.view")]);
					}
				}
				Ok(Token::Text { text }) if expect_action_tag => {
					expect_action_tag = false;
					if text.range().contains_end(offset_at_cursor) {
						ref_at_cursor = Some((text.as_str(), text.range()));
						ref_kind = Some(RefKind::ActionTag);
					}
				}
				Ok(Token::Text { text }) if expect_config_parameter_key => {
					expect_config_parameter_key = false;
					if text.range().contains_end(offset_at_cursor) {
						ref_at_cursor = Some((text.as_str(), text.range()));
						ref_kind = Some(RefKind::ConfigParameterKey);
					}
				}
				Ok(Token::Text { text }) if expect_code_string => {
					// keep the flag on: comments inside the field split the code into multiple text chunks
					if text.range().contains_end(offset_at_cursor) {
						ref_at_cursor = Some((text.as_str(), text.range()));
						let py_offset = offset_at_cursor.saturating_sub(text.range().start);
						ref_kind = Some(RefKind::PyExpr(py_offset));
						scope.insert("env".to_string(), type_cache().get_or_intern(Type::Env));
						if let Some(model) = (server_action_model.as_ref())
							.and_then(|xmlid| self.model_of_ir_model_xmlid(xmlid.as_str()))
						{
							let tid = type_cache().get_or_intern(Type::Model(_R(model).into()));
							scope.insert("model".to_string(), tid);
							scope.insert("record".to_string(), tid);
							scope.insert("records".to_string(), tid);
						}
					}
				}
				Ok(Token::ElementEnd { end, span }) => {
					foreach_as.reset();
					set_value.reset();
					if let ElementEnd::Close(..) | ElementEnd::Empty = end {
						expect_code_string = false;
						if depth == arch_depth {
							arch_mode = false;
						}
						match accesses.last() {
							Some(access) if access.depth == depth => {
								accesses.pop();
							}
							_ => {}
						}
						if matches!(tag, Some(Tag::Button)) {
							button_type = None;
							tag = None;
						}
						depth -= 1;
					}
					if template_mode
						&& matches!(end, ElementEnd::Open | ElementEnd::Empty)
						&& span.start() > offset_at_cursor
						&& let Some(c) = slice.get_byte(offset_at_cursor)
						&& c.is_ascii_whitespace()
						&& let Some(Tag::TComponent(component)) = tag
					{
						// edge case: completion trigger in the middle of tag start
						ref_at_cursor = Some(("", offset_at_cursor..offset_at_cursor));
						ref_kind = Some(RefKind::PropOf(component));
					}
					if ref_at_cursor.is_some() {
						break;
					}
					if let Some(Tag::TComponent(..)) = &tag {
						_ = tag.take();
					}
					// no need to turn off template mode yet
					// match end {
					// 	ElementEnd::Open => depth += 1,
					// 	ElementEnd::Close(..) => {
					// 		depth = depth.saturating_sub(1);
					// 		if depth <= 1 {
					// 			template_mode = false;
					// 		}
					// 	}
					// 	_ => {}
					// }
				}
				Ok(Token::Comment { text, .. }) if text.trim_start().starts_with("@type") => {
					let annotation = text.trim().strip_prefix("@type").unwrap();
					let Some((identifier, model)) = annotation.trim().split_once(|c: char| c.is_ascii_whitespace())
					else {
						continue;
					};
					scope.insert(
						identifier.trim().to_string(),
						type_cache().get_or_intern(Type::Model(model.trim().into())),
					);
				}
				// HACK: The lexer can't deal with naked attributes, so we try to parse them manually.
				Err(Error::InvalidAttribute(StreamError::InvalidChar(_, b'=', mut expected_eq_pos), start_pos)) => {
					let Some(Tag::TComponent(component)) = tag else {
						break;
					};

					// <Component prop />
					// move one place back to get the attribute name
					expected_eq_pos.col = expected_eq_pos.col.saturating_sub(1);
					let start_pos: ByteOffset = rope_conv(span_conv(start_pos), slice);
					let expected_eq_pos: ByteOffset = rope_conv(span_conv(expected_eq_pos), slice);

					// may be an invalid attribute, but no point in checking
					let mut range = (start_pos..expected_eq_pos).erase();
					if !range.contains_end(offset_at_cursor) {
						break;
					}
					let Ok(slice) = slice.try_slice(range.clone()) else {
						break;
					};
					let Cow::Borrowed(mut attr) = Cow::from(slice) else {
						panic!("(gather_refs) doesn't support cross-chunked boundaries");
					};
					let trimmed = attr.trim_end_matches(|c: char| !c.is_ascii_alphanumeric());
					if trimmed != attr {
						attr = trimmed;
						range = range.start..range.start + trimmed.len();
					}
					let trimmed = attr.trim_start_matches(|c: char| !c.is_ascii_alphanumeric());
					if trimmed != attr {
						range = range.start + (attr.len() - trimmed.len())..range.end;
						attr = trimmed;
					}

					ref_at_cursor = Some((attr, range));
					ref_kind = Some(RefKind::PropOf(component));
					break;
				}
				Err(_) => break,
				Ok(token) => {
					if token_span(&token).start() > offset_at_cursor {
						break;
					}
				}
			}
		}
		let model_filter = if arch_mode {
			// For action references (%(...)d patterns), keep the specific model_filter
			// Don't override with arch_model for action references
			if matches!(ref_kind, Some(RefKind::Id))
				&& model_filter
					.as_ref()
					.map(|v| v.iter().any(|m| m.as_str() == "ir.actions.act_window"))
					.unwrap_or(false)
			{
				model_filter
			} else {
				arch_model.map(|span| vec![ImStr::from(span.as_str())]).or(model_filter)
			}
		} else {
			model_filter
		};
		Ok(XmlRefs {
			ref_at_cursor,
			ref_kind,
			model_filter,
			scope,
			arch_model: arch_model.map(|arch_model| ImStr::from(arch_model.as_str())),
		})
	}
	/// [Type::Value] may be inserted by this method.
	fn insert_in_scope(
		&self,
		scope: &mut Scope,
		identifier: &str,
		mut root: tree_sitter::Node,
		contents: &str,
		as_iteratee: bool,
	) -> anyhow::Result<()> {
		normalize(&mut root);
		let (type_, tid) = match self.type_of(root, scope, contents) {
			Some(tid) => (type_cache().resolve(tid), tid),
			None => (&Type::Value, type_cache().get_or_intern(Type::Value)),
		};
		let mut tid = self
			.try_resolve_model(type_, scope)
			.map(|model| type_cache().get_or_intern(Type::Model(_R(model).into())))
			.unwrap_or(tid);
		if as_iteratee && let Some(iter_tid) = self.type_of_iterable(tid) {
			tid = iter_tid;
		}
		scope.insert(identifier.to_string(), tid);
		Ok(())
	}
	/// Resolves an `ir.model` xmlid, e.g. `base.model_res_partner`, to the model it refers to.
	/// These records are generated by the ORM and cannot be found in the records index,
	/// so the model's name is recovered from the `model_` prefixed part of the xmlid.
	fn model_of_ir_model_xmlid(&self, xmlid: &str) -> Option<ModelName> {
		let id = xmlid.split_once('.').map(|(_, id)| id).unwrap_or(xmlid);
		let mangled = id.strip_prefix("model_")?;
		self.models.iter().find_map(|entry| {
			let model = _R(*entry.key());
			(model.len() == mangled.len()
				&& (model.bytes().zip(mangled.bytes())).all(|(m, c)| m == c || (m == b'.' && c == b'_')))
			.then_some(*entry.key())
		})
	}
}

pub fn add_xml_snippets(res: Option<CompletionResponse>) -> CompletionResponse {
	let mut res = res.unwrap_or_else(|| CompletionResponse::List(Default::default()));
	let list = match &mut res {
		CompletionResponse::List(CompletionList { items, .. }) => items,
		CompletionResponse::Array(items) => items,
	};
	list.extend([
		CompletionItem {
			kind: Some(CompletionItemKind::SNIPPET),
			label: "view-inherit".to_string(),
			insert_text: Some(VIEW_INHERIT_SNIPPET.to_string()),
			insert_text_format: Some(InsertTextFormat::SNIPPET),
			..Default::default()
		},
		CompletionItem {
			kind: Some(CompletionItemKind::SNIPPET),
			label: "field".to_string(),
			insert_text: Some(r#"<field name="$1"></field>"#.to_string()),
			insert_text_format: Some(InsertTextFormat::SNIPPET),
			..Default::default()
		},
		CompletionItem {
			kind: Some(CompletionItemKind::SNIPPET),
			label: "xpath".to_string(),
			insert_text: Some(
				r#"<xpath expr="${1://div[hasclass('sample')]}" position="${2:inside}">$0</xpath>"#.to_string(),
			),
			insert_text_format: Some(InsertTextFormat::SNIPPET),
			..Default::default()
		},
		CompletionItem {
			kind: Some(CompletionItemKind::SNIPPET),
			label: "groupby".to_string(),
			insert_text: Some(
				r#"<filter name="group_by_$1" string="$2" domain="[]" context="{'group_by': '$1'}"/>"#.to_string(),
			),
			insert_text_format: Some(InsertTextFormat::SNIPPET),
			..Default::default()
		},
		CompletionItem {
			kind: Some(CompletionItemKind::SNIPPET),
			label: "res.groups".to_string(),
			insert_text_format: Some(InsertTextFormat::SNIPPET),
			insert_text: Some(
				r#"
<record id="group_$1" model="res.groups">
	<field name="name">$1</field>
	<field name="privilege_id" ref="$2"/>
	<field name="implied_ids" eval="[$3]"/>
	<field name="comment">$4</field>
</record>"#
					.to_string(),
			),
			..Default::default()
		},
		CompletionItem {
			kind: Some(CompletionItemKind::SNIPPET),
			label: "res.groups".to_string(),
			insert_text_format: Some(InsertTextFormat::SNIPPET),
			insert_text: Some(
				r#"
<div class="oe_button_box" name="button_box">
    <button class="oe_stat_button" type="object" name="action_${1:items}">
        <field string="${2:# Items}" name="count_$1" widget="statinfo"/>
        $0
    </button>
</div>"#
					.to_string(),
			),
			..Default::default()
		},
		CompletionItem {
			kind: Some(CompletionItemKind::SNIPPET),
			label: "form-view".to_string(),
			insert_text_format: Some(InsertTextFormat::SNIPPET),
			insert_text: Some(
				r#"
<record id="view_${1:model}_form" model="ir.ui.view">
	<field name="name">$1.form</field>
	<field name="model">$1</field>
	<field name="arch" type="xml">
		<form>
			<header>
				<!-- Add your Confirm, Cancel, etc. buttons here -->
			</header>
			<div class="alert alert-warning" role="alert" invisible="True">
				<!-- Focus your users' attention to something actionable about this record -->
			</div>
			<sheet>
				<div class="oe_button_box" name="button_box">
					<!-- Add your smart buttons here (button.oe_stat_button) -->
				</div>
				<group name="main">
					<group name="left_side">
					</group>
					<group name="right_side">
					</group>
				</group>
				<notebook>
					<page string="Lines" name="$1_lines">
						<!-- Add your fields here, customarily the only field in the first tab is a list view of model lines -->
					</page>
				</notebook>
			</sheet>
			<chatter/>
		</form>
	</field>
</record>"#
					.to_string(),
			),
			..Default::default()
		},
		CompletionItem {
			kind: Some(CompletionItemKind::SNIPPET),
			label: "search-view".to_string(),
			insert_text_format: Some(InsertTextFormat::SNIPPET),
			insert_text: Some(
				r#"
<record id="view_${1:model}_search" model="ir.ui.view">
	<field name="name">$1.form</field>
	<field name="model">$1</field>
	<field name="arch" type="xml">
		<search>
			<field name="$2"/>
			<separator/>
			<filter name="filter_$2" domain="[]"/>
			<group>
				<filter name="group_by_$2" string="$2" context="{'group_by': '$2'}"/>
			</group>
		</search>
	</field>
</record>"#
					.to_string(),
			),
			..Default::default()
		},
	]);
	res
}

#[derive(Debug)]
struct XmlRefs<'a> {
	ref_at_cursor: Option<(&'a str, core::ops::Range<usize>)>,
	ref_kind: Option<RefKind<'a>>,
	model_filter: Option<Vec<ImStr>>,
	/// used for Python inline expressions
	scope: Scope,
	/// in the context of an ir.ui.view record, this is the target model
	arch_model: Option<ImStr>,
}

#[inline]
fn determine_csv_xmlid_subgroup_of_xmlspan<'text>(
	ref_at_cursor: &mut Option<(&'text str, core::ops::Range<usize>)>,
	value: StrSpan<'text>,
	offset_at_cursor: usize,
) {
	determine_csv_xmlid_subgroup(ref_at_cursor, (value.as_str(), value.range()), offset_at_cursor);
}

/// - `ref_at_cursor`: out-reference for the subgroup in cursor alongside its absolute range
/// - `value`: a pair of (text, byterange) of the groups CSV string
pub(crate) fn determine_csv_xmlid_subgroup<'text>(
	ref_at_cursor: &mut Option<(&'text str, core::ops::Range<usize>)>,
	value: (&'text str, core::ops::Range<usize>),
	offset_at_cursor: usize,
) {
	let (value, range) = value;
	let mut start = range.start;
	let mut csv_groups = value;
	if !csv_groups.contains(',') {
		*ref_at_cursor = Some((csv_groups, range));
		return;
	}
	loop {
		let mut last_subgroup = false;
		let subgroup = match csv_groups.split_once(',') {
			Some((subgroup, rest)) => {
				csv_groups = rest;
				subgroup
			}
			None => {
				last_subgroup = true;
				csv_groups
			}
		};
		let range = start..start + subgroup.len();
		if range.contains_end(offset_at_cursor) {
			*ref_at_cursor = Some((subgroup, range));
			break;
		}
		start += subgroup.len() + 1;
		if last_subgroup {
			break;
		}
	}
}

struct AttrPair<'a> {
	lhs: &'a str,
	rhs: &'a str,
	lhs_val: Option<(ImStr, usize)>,
	rhs_val: Option<(ImStr, usize)>,
}
fn is_python_expression_attribute(attribute: &str) -> bool {
	const EXPRESSION_ATTRIBUTES: &[&str] = &[
		"t-if",
		"t-elif",
		"t-else-if",
		"t-foreach",
		"t-value",
		"t-esc",
		"t-out",
		"t-raw",
		"t-field",
		"t-options",
		"t-lang",
		"t-key",
		"t-att",
	];
	EXPRESSION_ATTRIBUTES.contains(&attribute) || attribute.starts_with("t-att-") || attribute.starts_with("t-options-")
}

fn csv_entries(value: &str, start: usize) -> impl Iterator<Item = (&str, core::ops::Range<usize>)> {
	let mut offset = start;
	value.split(',').map(move |entry| {
		let begin = offset;
		offset += entry.len() + 1;
		let needle = entry.trim_matches(|c: char| c == '!' || c.is_whitespace());
		let begin = begin + (entry.find(needle).unwrap_or(0));
		(needle, begin..begin + needle.len())
	})
}

fn attr_pair<'a>(lhs: &'a str, rhs: &'a str) -> AttrPair<'a> {
	AttrPair {
		lhs,
		rhs,
		lhs_val: None,
		rhs_val: None,
	}
}

impl AttrPair<'_> {
	#[must_use]
	fn accept(&mut self, local: &str, value: StrSpan) -> Option<((ImStr, usize), (ImStr, usize))> {
		if local == self.lhs {
			self.lhs_val = Some((value.as_str().into(), value.start()));
		} else if local == self.rhs {
			self.rhs_val = Some((value.as_str().into(), value.start()));
		}
		if let Some((lhs, lhs_start)) = &self.lhs_val
			&& let Some((rhs, rhs_start)) = &self.rhs_val
		{
			let res = Some(((lhs.clone(), *lhs_start), (rhs.clone(), *rhs_start)));
			self.reset();
			return res;
		}
		None
	}
	fn reset(&mut self) {
		self.lhs_val = None;
		self.rhs_val = None;
	}
}
