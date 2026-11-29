use std::str::FromStr;
use std::{borrow::Cow, cmp::Ordering, path::Path};

use tower_lsp_server::ls_types::{Diagnostic, DiagnosticRelatedInformation, Location, Uri};
use tracing::{debug, warn};
use tree_sitter::{Node, QueryCursor, QueryMatch};

use crate::index::{_G, _R};
use crate::prelude::*;

use crate::{
	analyze::{MethodMembers, ModelCall, UnknownMember},
	backend::{BackendInner, Damage},
	lint::{Rule, Strictness},
	model::{ModelName, ResolveMappedError},
};

use super::{FieldDescriptors, Mapped, MappedSite, PropertyKind, PyCompletions, PyImports, ThisModel, top_level_stmt};

/// Python extensions.
impl BackendInner {
	pub fn refresh_python_diagnostics(&self, uri: &Uri) -> Vec<Diagnostic> {
		let key = uri.path().as_str();
		let Some(file_path) = uri.to_file_path() else {
			return vec![];
		};
		let Some((damage, rope, mut diagnostics, revision)) = self.documents.get(key).map(|document| {
			(
				document.damage.clone(),
				document.rope.clone(),
				document.diagnostics_cache.clone(),
				document.revision,
			)
		}) else {
			return vec![];
		};
		let strictness = self.editor_strictness(&file_path);
		self.diagnose_python(
			&file_path.to_string_lossy(),
			rope.slice(..),
			damage,
			&mut diagnostics,
			strictness,
		);
		diagnostics.sort_by_key(|diagnostic| diagnostic.range.start);
		with_entry_mut(&self.documents, key, |document| {
			document.store_diagnostics(revision, &diagnostics)
		});
		diagnostics
	}
	pub fn diagnose_python(
		&self,
		path: &str,
		rope: RopeSlice<'_>,
		damage: Damage,
		diagnostics: &mut Vec<Diagnostic>,
		strictness: Strictness,
	) {
		let Some(ast) = self.ast_map.get(path).map(|ast| ast.clone()) else {
			warn!("Did not build AST for {path}");
			return;
		};
		let contents = Cow::from(rope);
		let query = PyCompletions::query();
		let root = ast.root_node();
		let region = match damage {
			Damage::Zone(zone) => {
				let region = damaged_region(root, zone.start.0..zone.end.0);
				diagnostics.retain(|diag| {
					let ByteOffset(start_byte) = rope_conv(diag.range.start, rope);
					!(region.start..=region.end).contains(&start_byte)
				});
				region
			}
			Damage::Clean | Damage::Whole => {
				diagnostics.clear();
				root.byte_range()
			}
		};
		if region.is_empty() {
			return;
		}
		let module = self.index.find_module_of(Path::new(path));

		self.diagnose_python_imports(diagnostics, &contents, root, region.clone());
		if path.ends_with("__manifest__.py") {
			self.diagnose_manifest_dependencies(diagnostics, &contents, root, region.clone());
		}
		let top_level_ranges = root
			.named_children(&mut root.walk())
			.map(|node| node.byte_range())
			.collect::<Vec<_>>();
		let mut this_model = ThisModel::default();
		let declarations =
			top_level_stmt(root, region.start).map_or(region.start, |stmt| stmt.start_byte())..region.start;
		if !declarations.is_empty() {
			let mut cursor = QueryCursor::new();
			cursor.set_byte_range(declarations.clone());
			let mut matches = cursor.matches(query, root, contents.as_bytes());
			while let Some(match_) = matches.next() {
				for capture in match_.captures {
					let Some(PyCompletions::Model) = PyCompletions::from(capture.index) else {
						continue;
					};
					if !declarations.contains(&capture.node.start_byte()) {
						continue;
					}
					match model_mention(capture.node, match_) {
						ModelMention::Declaration => {
							let Some(class) = top_level_range_of(&top_level_ranges, capture.node.end_byte()) else {
								continue;
							};
							this_model.tag_model(capture.node, match_, class, &contents);
						}
						ModelMention::EnvSubscript | ModelMention::Comodel(_) => {}
					}
				}
			}
		}
		let mut cursor = QueryCursor::new();
		cursor.set_byte_range(region.clone());
		let mut matches = cursor.matches(query, root, contents.as_bytes());
		while let Some(match_) = matches.next() {
			let match_start = match_.captures.iter().map(|capture| capture.node.start_byte()).min();
			if !match_start.is_some_and(|start| region.contains(&start)) {
				continue;
			}
			let mut field_descriptors = vec![];
			let mut field_model = None;

			for capture in match_.captures {
				match PyCompletions::from(capture.index) {
					Some(PyCompletions::XmlId) => {
						let range = capture.node.byte_range().shrink(1);
						let mut slice = &contents[range.clone()];

						let mut xmlids = vec![];

						if match_
							.nodes_for_capture_index(PyCompletions::HasGroups as _)
							.next()
							.is_some()
						{
							let mut start = range.start;
							while let Some((xmlid, rest)) = slice.split_once(',') {
								let range = start..start + xmlid.len();
								start = range.end + 1;
								xmlids.push((xmlid, range));
								slice = rest;
							}
						} else {
							xmlids.push((slice, range));
						}
						for (xmlid, range) in xmlids {
							let mut id_found = false;
							if let Some(id) = _G(xmlid) {
								id_found = self.index.records.contains_key(&id);
							}

							let rule = if !id_found {
								Rule::MissingXmlId(xmlid)
							} else if let Some(owner) = self.index.module_of_record(xmlid)
								&& let Some(module) = module
								&& self.index.lacks_dependency(module, owner)
							{
								Rule::MissingDependency {
									owner: _R(owner),
									module: _R(module),
								}
							} else {
								continue;
							};
							diagnostics.push(rule.diagnostic_at(rope_conv(range.map_unit(ByteOffset), rope)))
						}
					}
					Some(PyCompletions::Model) => match model_mention(capture.node, match_) {
						ModelMention::EnvSubscript => {
							let range = capture.node.byte_range().shrink(1);
							let model = &contents[range.clone()];
							let has_model = _G(model).is_some_and(|model| self.index.models.contains_key(&model));
							if !has_model {
								let rule = Rule::UnknownModel(model);
								diagnostics.push(rule.diagnostic_at(rope_conv(range.map_unit(ByteOffset), rope)));
							}
						}
						ModelMention::Comodel(field_type) => {
							if !matches!(
								&contents[field_type.byte_range()],
								"One2many" | "Many2one" | "Many2many"
							) {
								continue;
							}
							let range = capture.node.byte_range().shrink(1);
							let model = &contents[range.clone()];
							let has_model = _G(model).is_some_and(|model| self.index.models.contains_key(&model));
							if !has_model {
								let rule = Rule::UnknownModel(model);
								diagnostics.push(rule.diagnostic_at(rope_conv(range.map_unit(ByteOffset), rope)));
							} else if field_model.is_none() {
								field_model = Some(&contents[range]);
							}
						}
						ModelMention::Declaration => {
							let Some(class) = top_level_range_of(&top_level_ranges, capture.node.end_byte()) else {
								debug!("binary search for top-level range failed");
								continue;
							};
							this_model.tag_model(capture.node, match_, class, &contents);
						}
					},
					Some(PyCompletions::FieldDescriptor) => {
						// fields.Many2one(field_descriptor=...)
						let Some(desc_value) = capture.node.python_next_named_sibling() else {
							continue;
						};

						let descriptor = &contents[capture.node.byte_range()];
						if matches!(
							descriptor,
							"comodel_name" | "domain" | "compute" | "search" | "inverse" | "related"
						) {
							field_descriptors.push((descriptor, desc_value));
						}
					}
					Some(PyCompletions::Mapped) => {
						if let Some(span) = mapped_ids_span(capture.node, &contents) {
							diagnostics.push(Rule::MappedIds.diagnostic_at(span_conv(span)));
						}
						self.diagnose_mapped(
							rope,
							diagnostics,
							&contents,
							root,
							this_model.inner,
							capture.node.byte_range(),
							MappedSite::Argument,
						)
					}
					Some(PyCompletions::Scope) => {
						self.diagnose_python_scope(root, capture.node, &contents, diagnostics, path);
					}
					Some(PyCompletions::Request)
					| Some(PyCompletions::ForXmlId)
					| Some(PyCompletions::HasGroups)
					| Some(PyCompletions::MappedTarget)
					| Some(PyCompletions::Prop)
					| Some(PyCompletions::FieldType)
					| Some(PyCompletions::ConfigParameter)
					| None => {}
				}
			}

			// post-process for field_descriptors
			for &(descriptor, node) in &field_descriptors {
				match descriptor {
					"compute" | "search" | "inverse" | "related" | "comodel_name" if node.kind() != "string" => {}
					"compute" | "search" | "inverse" | "related" => self.diagnose_mapped(
						rope,
						diagnostics,
						&contents,
						root,
						this_model.inner,
						node.byte_range(),
						match FieldDescriptors::from_str(descriptor)
							.ok()
							.and_then(|it| it.mapped_site())
						{
							Some(site) => site,
							None => continue,
						},
					),
					"comodel_name" => {
						let range = node.byte_range().shrink(1);
						let model = &contents[range.clone()];
						let model_key = _G(model);
						let has_model = model_key.map(|model| self.index.models.contains_key(&model));
						if !has_model.unwrap_or(false) {
							let rule = Rule::UnknownModel(model);
							diagnostics.push(rule.diagnostic_at(rope_conv(range.map_unit(ByteOffset), rope)));
						}
					}
					"domain" => {
						let mut domain_node = node;
						if domain_node.kind() == "lambda" {
							let Some(body) = domain_node.child_by_field_name("body") else {
								continue;
							};
							domain_node = body;
						}
						if domain_node.kind() != "list" {
							continue;
						}

						let Some(comodel_name) = field_model.or_else(|| {
							field_descriptors.iter().find_map(|&(desc, node)| {
								(desc == "comodel_name").then(|| &contents[node.byte_range().shrink(1)])
							})
						}) else {
							continue;
						};

						// TODO: walk subdomains (`any` and `not any`)
						for domain in domain_node.named_children(&mut domain_node.walk()) {
							if domain.kind() != "tuple" {
								continue;
							}

							let Some(mapped) = domain.python_nth_named_child::<0>() else {
								continue;
							};
							if mapped.kind() != "string" {
								continue;
							}

							self.diagnose_mapped(
								rope,
								diagnostics,
								&contents,
								root,
								Some(comodel_name),
								mapped.byte_range(),
								MappedSite::FieldPath,
							);
						}
					}
					_ => {}
				}
			}
		}
		strictness.retain_reported_diagnostics(diagnostics, rope);
	}
	fn diagnose_python_scope(
		&self,
		root: Node,
		node: Node,
		contents: &str,
		diagnostics: &mut Vec<Diagnostic>,
		path: &str,
	) {
		let members = self.index.unknown_members(root, node, contents, None);
		let Some(MethodMembers { owner, unknown, calls }) = members else {
			return;
		};
		let deferred = _G(owner)
			.map(ModelName::from)
			.filter(|owner| self.relies_on_inheritors(*owner));
		for UnknownMember { model, member, range } in unknown {
			if deferred == Some(model) {
				continue;
			}
			let related_information = (self.index.stranded_bridge_extending(_R(model)))
				.and_then(|bridge| self.stranded_bridge_hints(bridge, model, member, path));
			let rule = Rule::UnknownMember {
				model: _R(model),
				kind: PropertyKind::Property,
				member,
			};
			diagnostics.push(Diagnostic {
				related_information,
				..rule.diagnostic_at(span_conv(range))
			});
		}
		for ModelCall { model, method, range } in calls {
			if self.relies_on_inheritors(model) {
				continue;
			}
			for gap in self.index.mixin_gaps(model, method).iter() {
				let rule = Rule::MixinMember {
					model: _R(model),
					mixin: _R(gap.mixin),
					method: &gap.method,
					member: &gap.member,
				};
				diagnostics.push(Diagnostic {
					related_information: Some(vec![DiagnosticRelatedInformation {
						location: gap.location.clone().into(),
						message: format!("`{}` is used here", gap.member),
					}]),
					..rule.diagnostic_at(span_conv(range))
				});
			}
		}
	}

	fn relies_on_inheritors(&self, model: ModelName) -> bool {
		(self.index.models.get(&model)).is_some_and(|entry| entry.storage.relies_on_inheritors())
	}

	fn diagnose_python_imports(
		&self,
		diagnostics: &mut Vec<Diagnostic>,
		contents: &str,
		root: Node,
		region: core::ops::Range<usize>,
	) {
		let query = PyImports::query();
		let mut cursor = tree_sitter::QueryCursor::new();
		cursor.set_byte_range(region);

		let mut matches = cursor.matches(query, root, contents.as_bytes());
		while let Some(match_) = matches.next() {
			let mut module_path = None;
			let mut import_name = None;
			let mut import_node = None;

			for capture in match_.captures {
				match PyImports::from(capture.index) {
					Some(PyImports::ImportModule) => {
						let capture_text = &contents[capture.node.byte_range()];
						module_path = Some(capture_text.to_string());
					}
					Some(PyImports::ImportName) => {
						let capture_text = &contents[capture.node.byte_range()];
						import_name = Some(capture_text.to_string());
						import_node = Some(capture.node);
					}
					Some(PyImports::ImportAlias) => {
						// We still want to check the original import name, not the alias
					}
					_ => {}
				}
			}

			if let (Some(name), Some(node)) = (import_name, import_node) {
				let full_module_path = if let Some(module) = module_path {
					module // For "from module import name", the module path is just the module
				} else {
					name.clone() // For "import name", the module path is the name itself
				};

				// Only check imports from odoo.addons.module_name pattern
				if !full_module_path.starts_with("odoo.addons.") {
					continue;
				}

				// Try to resolve the module path
				if self.index.resolve_py_module(&full_module_path).is_none() {
					diagnostics.push(Rule::UnresolvedImport(&name).diagnostic_at(span_conv(node.range())));
				}
			}
		}
	}
	pub(crate) fn diagnose_mapped(
		&self,
		rope: RopeSlice<'_>,
		diagnostics: &mut Vec<Diagnostic>,
		contents: &str,
		root: Node<'_>,
		model: Option<&str>,
		mapped_range: std::ops::Range<usize>,
		site: MappedSite,
	) {
		let Some(Mapped {
			mut needle,
			model,
			single_field,
			mut range,
		}) = self.gather_mapped(root, None, mapped_range, model, contents, false, site)
		else {
			return;
		};
		let mut model = _I(model);
		if single_field {
			if let Some(dot) = needle.find('.') {
				let message_range = range.start.0 + dot..range.end.0;
				diagnostics.push(Rule::DottedAccess.diagnostic_at(rope_conv(message_range.map_unit(ByteOffset), rope)));
				needle = &needle[..dot];
				range = (range.start.0..range.start.0 + dot).map_unit(ByteOffset);
			}
		} else {
			match (self.index.models).resolve_mapped(&mut model, &mut needle, Some(&mut range)) {
				Ok(()) => {}
				Err(ResolveMappedError::NonRelational) => {
					diagnostics.push(Rule::NonRelational(needle).diagnostic_at(rope_conv(range, rope)));
					return;
				}
			}
		}
		if needle.is_empty() {
			// Nothing to compare yet, keep going.
			return;
		}
		let mut has_property = false;
		if self.index.models.contains_key(&model) {
			let Some(entry) = self.index.models.populate_properties(model.into(), None) else {
				return;
			};
			static MAPPED_BUILTINS: phf::Set<&str> = phf::phf_set!(
				"id",
				"display_name",
				"create_date",
				"write_date",
				"create_uid",
				"write_uid"
			);
			if MAPPED_BUILTINS.contains(needle) {
				return;
			}
			if let Some(key) = _G(needle) {
				match site.expected_property_kind() {
					PropertyKind::Field => {
						let Some(fields) = entry.fields.as_ref() else { return };
						has_property = fields.contains_key(&key)
					}
					PropertyKind::Method | PropertyKind::Property | PropertyKind::ClassAttribute => {
						let Some(methods) = entry.methods.as_ref() else { return };
						has_property = methods.contains_key(&key);
					}
				}
			}
		}
		if !has_property {
			let rule = Rule::UnknownMember {
				model: _R(model),
				kind: site.expected_property_kind(),
				member: needle,
			};
			diagnostics.push(rule.diagnostic_at(rope_conv(range, rope)));
		}
	}

	fn diagnose_manifest_dependencies(
		&self,
		diagnostics: &mut Vec<Diagnostic>,
		contents: &str,
		root: Node,
		region: core::ops::Range<usize>,
	) {
		use ts_macros::query;

		query! {
			ManifestDepsQuery(Dependency);

			((dictionary
				(pair
					(string (string_content) @_depends)
					(list
						(string) @DEPENDENCY
					)
				)
			) (#eq? @_depends "depends"))
		}

		// Get all available modules
		let all_available_modules = self.index.get_all_available_modules();

		let mut cursor = QueryCursor::new();
		cursor.set_byte_range(region);
		let mut captures = cursor.captures(ManifestDepsQuery::query(), root, contents.as_bytes());

		while let Some((match_, idx)) = captures.next() {
			let capture = match_.captures[*idx];
			match ManifestDepsQuery::from(capture.index) {
				Some(ManifestDepsQuery::Dependency) => {
					let dep_node = capture.node;
					// Get the string content without quotes
					let dep_range = dep_node.byte_range();
					let dep_with_quotes = &contents[dep_range.clone()];

					// Skip if not a proper string
					if !dep_with_quotes.starts_with('"') && !dep_with_quotes.starts_with('\'') {
						continue;
					}

					// Extract the dependency name without quotes
					let dep_name = &contents[dep_range.shrink(1)];
					let dep_symbol = _I(dep_name);

					// Check if the dependency is available
					if !all_available_modules.contains(&dep_symbol) {
						// Adjust the range to start after the opening quote
						let mut range = dep_node.range();
						range.start_point.column += 2; // Skip quote and following space
						range.end_point.column -= 1;

						diagnostics.push(Rule::UnavailableModule(dep_name).diagnostic_at(span_conv(range)));
					}
				}
				None => {}
			}
		}
	}

	fn stranded_bridge_hints(
		&self,
		module_name: crate::index::ModuleName,
		model_name: ModelName,
		attr_name: &str,
		current_path: &str,
	) -> Option<Vec<DiagnosticRelatedInformation>> {
		let mut related_info = Vec::new();

		// Try to find where the property is defined
		// First check if property is already in the index (for loaded modules)
		let mut property_found = false;
		if let Some(model_entry) = self.index.models.get(&model_name) {
			// Check fields
			if let Some(fields) = model_entry.fields.as_ref()
				&& let Some(field) = fields.get(&_I(attr_name))
				&& let Some(field_module) = self.index.find_module_of(&field.location.path.to_path())
				&& field_module == module_name
				&& let Some(uri) = Uri::from_file_path(field.location.path.to_path())
			{
				related_info.push(DiagnosticRelatedInformation {
					location: Location {
						uri,
						range: field.location.range,
					},
					message: format!("This field is defined in `{}`", _R(module_name)),
				});
				property_found = true;
			}

			// Check methods if field not found
			if !property_found
				&& let Some(methods) = model_entry.methods.as_ref()
				&& let Some(method) = methods.get(&_I(attr_name))
				&& let Some(loc) = method.locations.first()
				&& let Some(method_module) = self.index.find_module_of(&loc.path.to_path())
				&& method_module == module_name
				&& let Some(uri) = Uri::from_file_path(loc.path.to_path())
			{
				related_info.push(DiagnosticRelatedInformation {
					location: Location { uri, range: loc.range },
					message: format!("This method is defined in `{}`", _R(module_name)),
				});
				property_found = true;
			}
		}

		// If property not found in index, point to the module's models directory
		if !property_found && let Some(location) = self.get_module_models_location(module_name) {
			related_info.push(DiagnosticRelatedInformation {
				location,
				message: format!("This property is defined in `{}`", _R(module_name)),
			});
		}

		// Find current module's manifest to suggest adding dependency
		if let Some(location) = self.find_manifest_depends_location(current_path) {
			related_info.push(DiagnosticRelatedInformation {
				location,
				message: format!(
					"To expose this property, depend directly on `{}` or all of its reverse dependencies",
					_R(module_name)
				),
			});
		}

		// Find where auto_install is defined
		if let Some(location) = self.find_auto_install_location(module_name) {
			related_info.push(DiagnosticRelatedInformation {
				location,
				message: format!(
					"`{}` is defined as a bridge module here, alongside its reverse dependencies",
					_R(module_name)
				),
			});
		}

		(!related_info.is_empty()).then_some(related_info)
	}

	/// Get the location of a module's models directory or main file
	fn get_module_models_location(&self, module_name: crate::index::ModuleName) -> Option<Location> {
		// Find the module in the index
		for root_entry in self.index.roots.iter() {
			let (root_path, modules) = root_entry.pair();
			if let Some(module_entry) = modules.get(&module_name) {
				let module_path = root_path.join(module_entry.path.as_str());

				// Try models/__init__.py first
				let models_init = module_path.join("models").join("__init__.py");
				if models_init.exists()
					&& let Some(uri) = Uri::from_file_path(&models_init)
				{
					return Some(Location {
						uri,
						range: Default::default(), // Point to start of file
					});
				}

				// Fallback to module directory
				if let Some(uri) = Uri::from_file_path(&module_path) {
					return Some(Location {
						uri,
						range: Default::default(),
					});
				}
			}
		}
		None
	}

	/// Find the depends location in the current module's manifest
	fn find_manifest_depends_location(&self, current_path: &str) -> Option<Location> {
		use tree_sitter::Parser;
		use ts_macros::query;

		// Define a simple query for finding the depends list
		query! {
			DependsListQuery(DependsList);

			((dictionary
				(pair
					(string (string_content) @_depends)
					(list) @DEPENDS_LIST
				)
			) (#eq? @_depends "depends"))
		}

		let path_buf = std::path::PathBuf::from(current_path);
		if let Some(current_module) = self.index.find_module_of(&path_buf) {
			// Find the module's manifest
			for root_entry in self.index.roots.iter() {
				let (root_path, modules) = root_entry.pair();
				if let Some(module_entry) = modules.get(&current_module) {
					let mut manifest_path = root_path.clone();
					manifest_path.push(module_entry.path.as_str());
					manifest_path.push("__manifest__.py");

					if let Ok(contents) = crate::test_utils::fs::read_to_string(&manifest_path) {
						let uri = Uri::from_file_path(&manifest_path).unwrap();
						// Try to parse and find depends
						let mut parser = Parser::new();
						if parser.set_language(&tree_sitter_python::LANGUAGE.into()).is_ok()
							&& let Some(ast) = parser.parse(&contents, None)
						{
							let mut cursor = QueryCursor::new();
							let mut captures =
								cursor.captures(DependsListQuery::query(), ast.root_node(), contents.as_bytes());

							if let Some((match_, idx)) = captures.next() {
								let capture = match_.captures[*idx];
								if let Some(DependsListQuery::DependsList) = DependsListQuery::from(capture.index) {
									return Some(Location {
										uri,
										range: span_conv(capture.node.range()),
									});
								}
							}
						}

						// If no depends found or parsing failed, just point to beginning of manifest
						return Some(Location {
							uri,
							range: Default::default(), // Points to start of file
						});
					}
					break;
				}
			}
		}
		None
	}

	/// Find where auto_install is defined in a module's manifest
	fn find_auto_install_location(&self, module_name: crate::index::ModuleName) -> Option<Location> {
		use tree_sitter::Parser;
		use ts_macros::query;

		// Define a query that handles Python's True (capital T) which is parsed as identifier
		query! {
			AutoInstallQuery(AutoInstallValue);

			((dictionary
				(pair
					(string (string_content) @_auto_install)
					[(true) (identifier)] @AUTO_INSTALL_VALUE
				)
			) (#eq? @_auto_install "auto_install"))
		}

		// Find the module's manifest
		for root_entry in self.index.roots.iter() {
			let (root_path, modules) = root_entry.pair();
			if let Some(module_entry) = modules.get(&module_name) {
				let mut manifest_path = root_path.clone();
				manifest_path.push(module_entry.path.as_str());
				manifest_path.push("__manifest__.py");

				if let Ok(contents) = crate::test_utils::fs::read_to_string(&manifest_path) {
					let uri = Uri::from_file_path(&manifest_path).unwrap();
					let mut parser = Parser::new();
					if parser.set_language(&tree_sitter_python::LANGUAGE.into()).is_ok()
						&& let Some(ast) = parser.parse(&contents, None)
					{
						let mut cursor = QueryCursor::new();
						let mut captures =
							cursor.captures(AutoInstallQuery::query(), ast.root_node(), contents.as_bytes());

						if let Some((match_, _)) = captures.next() {
							// Find the value capture
							for capture in match_.captures {
								if let Some(AutoInstallQuery::AutoInstallValue) = AutoInstallQuery::from(capture.index)
								{
									// Return the location of the value (True/true/1/"true"/etc)
									return Some(Location {
										uri,
										range: span_conv(capture.node.range()),
									});
								}
							}
						}
					}
				}
				break;
			}
		}
		None
	}
}

fn mapped_ids_span(argument: Node, contents: &str) -> Option<tree_sitter::Range> {
	let arguments = argument
		.parent()
		.filter(|arguments| arguments.named_child_count() == 1)?;
	let method = (arguments.parent()?.child_by_field_name("function")?).child_by_field_name("attribute")?;
	if &contents[method.byte_range()] != "mapped" || &contents[argument.byte_range().shrink(1)] != "id" {
		return None;
	}
	Some(tree_sitter::Range {
		start_byte: method.start_byte(),
		end_byte: arguments.end_byte(),
		start_point: method.start_position(),
		end_point: arguments.end_position(),
	})
}

enum ModelMention<'tree> {
	EnvSubscript,
	Comodel(Node<'tree>),
	Declaration,
}

fn model_mention<'tree>(model: Node<'tree>, match_: &QueryMatch<'_, 'tree>) -> ModelMention<'tree> {
	if model.parent().is_some_and(|parent| parent.kind() == "subscript") {
		return ModelMention::EnvSubscript;
	}
	match match_.nodes_for_capture_index(PyCompletions::FieldType as _).next() {
		Some(field_type) => ModelMention::Comodel(field_type),
		None => ModelMention::Declaration,
	}
}

fn top_level_range_of(top_level_ranges: &[core::ops::Range<usize>], offset: usize) -> Option<core::ops::Range<usize>> {
	let index = top_level_ranges
		.binary_search_by(|range| {
			if offset < range.start {
				Ordering::Greater
			} else if offset > range.end {
				Ordering::Less
			} else {
				Ordering::Equal
			}
		})
		.ok()?;
	Some(top_level_ranges[index].clone())
}

fn damaged_region(root: Node, zone: core::ops::Range<usize>) -> core::ops::Range<usize> {
	let first = top_level_stmt(root, zone.start);
	let last = top_level_stmt(root, zone.end);
	if let (Some(first), Some(last)) = (first, last)
		&& first.id() == last.id()
		&& let Some(body) = class_body(first)
		&& let Some(first_member) = top_level_stmt(body, zone.start)
		&& let Some(last_member) = top_level_stmt(body, zone.end)
	{
		return first_member.start_byte()..last_member.end_byte();
	}
	let start = first.map_or(zone.start, |stmt| stmt.start_byte());
	let end = last.map_or(zone.end, |stmt| stmt.end_byte());
	start..end
}

fn class_body(statement: Node) -> Option<Node> {
	let class = match statement.kind() {
		"decorated_definition" => statement.child_by_field_name("definition")?,
		_ => statement,
	};
	match class.kind() {
		"class_definition" => class.child_by_field_name("body"),
		_ => None,
	}
}
