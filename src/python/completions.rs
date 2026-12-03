use tree_sitter::Node;

use std::borrow::Cow;
use std::sync::atomic::Ordering::Relaxed;

use tree_sitter::Tree;

use std::sync::Arc;

use crate::analyze::{DictKey, FunctionParam, Type, type_cache};
use crate::backend::BackendInner;
use crate::index::{_G, _I, _R, symbol::Symbol};
use crate::model::{FieldKind, ModelEntry, ModelName, PropertyKind};
use crate::some;
use crate::utils::MaxVec;
use crate::utils::*;
use crate::xml::determine_csv_xmlid_subgroup;

use super::imports::{ParsedSource, completion_list};
use super::*;

/// Python extensions for item completions.
impl BackendInner {
	pub(crate) fn python_completions(
		&self,
		params: CompletionParams,
		ast: Tree,
		rope: RopeSlice<'_>,
	) -> anyhow::Result<Option<CompletionResponse>> {
		let ByteOffset(offset) = rope_conv(params.text_document_position.position, rope);
		let path = some!(params.text_document_position.text_document.uri.to_file_path());
		let current_module = self.index.find_module_of(&path);
		let contents = Cow::from(rope);
		let query = PyCompletions::query();
		let completions_limit = self
			.workspaces
			.find_workspace_of(&path, |_, ws| ws.completions.limit)
			.unwrap_or_else(|| self.project_config.completions_limit.load(Relaxed));
		let mut cursor = tree_sitter::QueryCursor::new();
		let mut this_model = ThisModel::default();

		let trimmed_offset = contents[..offset].trim_end_matches([' ', '\t']).len();
		let root = some!(top_level_stmt(ast.root_node(), trimmed_offset));
		let mut matches = cursor.matches(query, root, contents.as_bytes());
		while let Some(match_) = matches.next() {
			let mut model_filter = None;
			let mut field_descriptors = vec![];
			let mut field_descriptor_in_offset = None;
			let mut field_model = None;

			for capture in match_.captures {
				let range = capture.node.byte_range();
				match PyCompletions::from(capture.index) {
					Some(PyCompletions::Request) => model_filter = Some("ir.ui.view"),
					Some(PyCompletions::HasGroups) => model_filter = Some("res.groups"),
					Some(PyCompletions::ForXmlId) => {
						let model = || {
							let model = capture.node.prev_named_sibling()?;
							let model =
								self.index
									.model_of_range(root, model.byte_range().map_unit(ByteOffset), &contents)?;
							Some(_R(model))
						};
						model_filter = model()
					}
					Some(PyCompletions::XmlId) if range.contains_end(offset) => {
						let mut range = range.shrink(1);
						let mut needle = &contents[range.clone()];
						if match_
							.nodes_for_capture_index(PyCompletions::HasGroups as _)
							.next()
							.is_some()
						{
							let mut ref_ = None;
							determine_csv_xmlid_subgroup(&mut ref_, (needle, range), offset);
							(needle, range) = some!(ref_);
						}
						let needle = needle[..offset - range.start].to_string();
						let mut items = MaxVec::new(completions_limit);
						self.index.complete_xml_id(
							&needle,
							range.map_unit(ByteOffset),
							rope,
							model_filter.map(|m| vec![m.into()]).as_deref(),
							current_module,
							None,
							&mut items,
						)?;
						return Ok(Some(CompletionResponse::List(CompletionList {
							is_incomplete: !items.has_space(),
							items: items.into_inner(),
						})));
					}
					Some(PyCompletions::Model) => {
						if range.contains_end(offset) {
							let (needle, byte_range) = extract_string_needle_at_offset(rope, range, offset)?;
							let range = rope_conv(byte_range, rope);
							let mut items = MaxVec::new(completions_limit);
							self.index.complete_model(&needle, range, &mut items)?;
							return Ok(Some(CompletionResponse::List(CompletionList {
								is_incomplete: !items.has_space(),
								items: items.into_inner(),
							})));
						}

						// capture a model for later use
						if match_
							.nodes_for_capture_index(PyCompletions::Prop as _)
							.next()
							.is_none()
						{
							continue;
						}

						if range.end < offset
							&& let Some(field) = match_.nodes_for_capture_index(PyCompletions::FieldType as _).next()
						{
							if field_model.is_none()
								&& matches!(&contents[field.byte_range()], "Many2one" | "One2many" | "Many2many")
							{
								field_model = Some(&contents[capture.node.byte_range().shrink(1)]);
							}
						} else {
							this_model.tag_model(capture.node, match_, root.byte_range(), &contents);
						}
					}
					Some(PyCompletions::Mapped) => {
						if range.contains_end(offset) {
							// Check if this is an ERROR node with broken syntax
							tracing::debug!(
								"Mapped capture node kind: {}, range: {:?}, offset: {}",
								capture.node.kind(),
								range,
								offset
							);
							if capture.node.kind() == "ERROR" {
								// This might be a string without a colon in a dictionary
								let error_text = &contents[capture.node.byte_range()];
								if error_text.starts_with("'") || error_text.starts_with("\"") {
									// Extract the partial text
									let quote_char = error_text.as_bytes()[0];
									let end_quote = error_text.bytes().rposition(|b| b == quote_char);
									let needle = if let Some(end) = end_quote {
										&error_text[1..end]
									} else if offset > capture.node.start_byte() + 1 {
										&error_text[1..offset - capture.node.start_byte()]
									} else {
										""
									};

									// Try to determine the model from context
									// First check if we have a MappedTarget in the match
									let mut field_model: Option<Symbol<ModelEntry>> = None;
									// Try to get the model from MappedTarget
									if let Some(target_node) =
										match_.nodes_for_capture_index(PyCompletions::MappedTarget as _).next()
										&& let Some(model_) = self.index.model_of_range(
											root,
											target_node.byte_range().map_unit(ByteOffset),
											&contents,
										) {
										field_model = Some(model_);
									}

									// If we didn't find it from MappedTarget, look for the commandlist pattern in the parent nodes
									if field_model.is_none() {
										let mut current = capture.node;
										while let Some(parent) = current.parent() {
											// Check if we're in a list that's part of a mapped/commandlist
											if parent.kind() == "list" {
												// Try to find the full expression this list is part of
												if let Some(expr_parent) = parent.parent()
													&& (expr_parent.kind() == "call"
														|| expr_parent.kind() == "attribute")
												{
													break;
												}
											}

											if parent.kind() == "dictionary" {
												// Found the dictionary, now look for the field assignment
												if let Some(list_parent) = parent.parent()
													&& list_parent.kind() == "list"
													&& let Some(pair_parent) = list_parent.parent()
													&& pair_parent.kind() == "pair"
													&& let Some(key) = pair_parent.child_by_field_name("key")
													&& key.kind() == "string"
												{
													let field_name = &contents[key.byte_range().shrink(1)];

													if let Some(model_str) = this_model.inner {
														let model_key = ModelName::from(_I(model_str));

														if let Some(props) =
															self.index.models.populate_properties(model_key, None)
															&& let Some(fields) = &props.fields
															&& let Some(field_key) = _G(field_name)
															&& let Some(field_info) = fields.get(&field_key)
														{
															// Check if this field has a relational type
															if let FieldKind::Relational(relation) = &field_info.kind {
																field_model = Some((*relation).into());
															}
														}
													}
												}
												break;
											}
											current = parent;
										}
									}

									if let Some(model) = field_model {
										let range = if let Some(end) = end_quote {
											ByteRange {
												start: ByteOffset(capture.node.start_byte() + 1),
												end: ByteOffset(capture.node.start_byte() + end),
											}
										} else {
											ByteRange {
												start: ByteOffset(capture.node.start_byte() + 1),
												end: ByteOffset(offset),
											}
										};

										let mut items = MaxVec::new(completions_limit);
										self.index.complete_property_name(
											needle,
											range,
											_R(model).into(),
											rope,
											Some(PropertyKind::Field),
											None,
											true,
											false,
											&mut items,
										)?;
										return Ok(Some(CompletionResponse::List(CompletionList {
											is_incomplete: !items.has_space(),
											items: items.into_inner(),
										})));
									}
								}
							}

							// Normal case - not an ERROR node
							if let Some(completions) = self.python_completions_for_prop(
								root,
								offset,
								capture.node,
								this_model.inner,
								&contents,
								completions_limit,
								Some(PropertyKind::Field),
								None,
								rope,
								MappedSite::Argument,
							)? {
								return Ok(Some(completions));
							}
							continue;
						} else if let Some(cmdlist) = capture.node.python_next_named_sibling()
							&& BackendInner::is_commandlist(cmdlist, offset)
							&& let Some((needle, range, model)) =
								self.gather_commandlist(cmdlist, root, offset, range, this_model.inner, &contents, true)
						{
							let mut items = MaxVec::new(completions_limit);
							self.index.complete_property_name(
								needle,
								range,
								ImStr::from(_R(model)),
								rope,
								Some(PropertyKind::Field),
								None,
								true,
								false,
								&mut items,
							)?;
							return Ok(Some(CompletionResponse::List(CompletionList {
								is_incomplete: !items.has_space(),
								items: items.into_inner(),
							})));
							// If gather_commandlist returns None, continue to next match
						}
					}
					Some(PyCompletions::FieldDescriptor) => {
						use FieldDescriptors as FD;
						let Some(desc_value) = capture.node.python_next_named_sibling() else {
							continue;
						};

						let descriptor = FD::from_str(&contents[range]);
						if desc_value.byte_range().contains_end(offset) {
							match descriptor {
								Ok(
									descriptor @ (FD::Compute
									| FD::Search
									| FD::Inverse
									| FD::Related
									| FD::InverseName),
								) => {
									let prop_kind = if matches!(descriptor, FD::Related | FD::InverseName) {
										PropertyKind::Field
									} else {
										PropertyKind::Method
									};
									let (mapped_model, field_model_filter) = if matches!(descriptor, FD::InverseName) {
										(
											extract_comodel_name(match_.captures, &contents)
												.map(|comodel_name| &contents[comodel_name.byte_range().shrink(1)]),
											this_model.inner,
										)
									} else {
										(this_model.inner, None)
									};
									return self.python_completions_for_prop(
										root,
										offset,
										desc_value,
										mapped_model,
										&contents,
										completions_limit,
										Some(prop_kind),
										field_model_filter,
										rope,
										some!(descriptor.mapped_site()),
									);
								}
								Ok(FD::ComodelName) => {
									// same as model
									let range = desc_value.byte_range();
									let (needle, byte_range) = extract_string_needle_at_offset(rope, range, offset)?;
									let range = rope_conv(byte_range, rope);
									let mut items = MaxVec::new(completions_limit);
									self.index.complete_model(&needle, range, &mut items)?;
									return Ok(Some(CompletionResponse::List(CompletionList {
										is_incomplete: !items.has_space(),
										items: items.into_inner(),
									})));
								}
								Ok(FD::Groups) => {
									// complete res.groups records
									let range = desc_value.byte_range().shrink(1);
									let value = Cow::from(ok!(rope.try_slice(range.clone())));
									let mut ref_ = None;
									determine_csv_xmlid_subgroup(&mut ref_, (&value, range), offset);
									let (needle, range) = some!(ref_);
									let needle = needle[..offset - range.start - 1].to_string();
									let mut items = MaxVec::new(completions_limit);
									self.index.complete_xml_id(
										&needle,
										range.map_unit(ByteOffset),
										rope,
										Some(&["res.groups".into()]),
										current_module,
										None,
										&mut items,
									)?;
									return Ok(Some(CompletionResponse::List(CompletionList {
										is_incomplete: !items.has_space(),
										items: items.into_inner(),
									})));
								}
								Ok(FD::ConfigParameter) => {
									if desc_value.kind() != "string" {
										continue;
									}
									let range = desc_value.byte_range().shrink(1);
									let needle = &contents[range.clone()][..offset - range.start];
									let mut items = MaxVec::new(completions_limit);
									self.index.complete_config_parameter(
										needle,
										range.map_unit(ByteOffset),
										rope,
										&mut items,
									)?;
									return Ok(Some(CompletionResponse::List(CompletionList {
										is_incomplete: !items.has_space(),
										items: items.into_inner(),
									})));
								}
								Ok(FD::Domain) | Err(_) => {}
							}
						}

						if let Ok(descriptor) = descriptor {
							field_descriptors.push((descriptor, desc_value));
							if desc_value.byte_range().contains_end(offset) {
								field_descriptor_in_offset = Some((descriptor, desc_value));
							}
						}
					}
					Some(PyCompletions::ConfigParameter) if range.contains_end(offset) => {
						let range = range.shrink(1);
						let needle = &contents[range.clone()][..offset - range.start];
						let mut items = MaxVec::new(completions_limit);
						self.index
							.complete_config_parameter(needle, range.map_unit(ByteOffset), rope, &mut items)?;
						return Ok(Some(CompletionResponse::List(CompletionList {
							is_incomplete: !items.has_space(),
							items: items.into_inner(),
						})));
					}
					Some(PyCompletions::MappedTarget)
					| Some(PyCompletions::XmlId)
					| Some(PyCompletions::Prop)
					| Some(PyCompletions::Scope)
					| Some(PyCompletions::FieldType)
					| Some(PyCompletions::ConfigParameter)
					| None => {}
				}
			}
			if let Some((FieldDescriptors::Domain, value)) = field_descriptor_in_offset {
				let mut domain_node = value;
				if domain_node.kind() == "lambda" {
					let Some(body) = domain_node.child_by_field_name("body") else {
						continue;
					};
					domain_node = body;
				}
				if domain_node.kind() != "list" {
					continue;
				}
				let comodel_name = field_descriptors
					.iter()
					.find_map(|&(desc, node)| {
						matches!(desc, FieldDescriptors::ComodelName).then(|| &contents[node.byte_range().shrink(1)])
					})
					.or(field_model);

				let Some(mapped) = domain_node.named_children(&mut domain_node.walk()).find_map(|domain| {
					// find the mapped domain element that contains the offset
					// [("id", "=", 123)]
					//    ^ this one
					if domain.kind() != "tuple" {
						return None;
					}
					let mapped = domain.python_nth_named_child::<0>()?;
					mapped.byte_range().contains(&offset).then_some(mapped)
				}) else {
					continue;
				};

				return self.python_completions_for_prop(
					root,
					offset,
					mapped,
					comodel_name,
					&contents,
					completions_limit,
					Some(PropertyKind::Field),
					None,
					rope,
					MappedSite::FieldPath,
				);
			}
		}
		let cursor_node = root.descendant_for_byte_range(offset, offset);
		if let Some(node) = cursor_node {
			let mut current = node;
			while let Some(parent) = current.parent() {
				// (dictionary (ERROR ^cursor))
				if parent.kind() == "ERROR" {
					if let Some(grandparent) = parent.parent()
						&& grandparent.kind() == "dictionary"
					{
						// For broken syntax (string without colon), we want to show all fields
						// So we use an empty needle
						let needle = Cow::Borrowed("");

						// Try to determine the model from the context
						// Look for the field assignment this dictionary belongs to
						let mut field_model: Option<Symbol<ModelEntry>> = None;
						let mut dict_parent = grandparent;

						while let Some(parent) = dict_parent.parent() {
							if parent.kind() == "list"
								&& let Some(list_parent) = parent.parent()
								&& list_parent.kind() == "pair"
							{
								if let Some(key) = list_parent.child_by_field_name("key")
									&& key.kind() == "string"
									&& let Some(model_str) = &this_model.inner
								{
									let field_name = &contents[key.byte_range().shrink(1)];

									let model_key = ModelName::from(_I(model_str));

									// Check if this field has a relational type
									if let Some(props) = self.index.models.populate_properties(model_key, None)
										&& let Some(fields) = &props.fields
										&& let Some(field_key) = _G(field_name)
										&& let Some(field_info) = fields.get(&field_key)
										&& let FieldKind::Relational(relation) = field_info.kind
									{
										field_model = Some(relation.into());
									}
								}
								break;
							}
							dict_parent = parent;
						}

						if let Some(model) = field_model {
							// For broken syntax, we want to replace the whole string
							let range = if node.kind() == "string_content" {
								// Find the parent string node to get the full range
								if let Some(string_parent) = node.parent() {
									if string_parent.kind() == "string" {
										string_parent.byte_range().shrink(1).map_unit(ByteOffset)
									} else {
										node.byte_range().map_unit(ByteOffset)
									}
								} else {
									node.byte_range().map_unit(ByteOffset)
								}
							} else {
								node.byte_range().shrink(1).map_unit(ByteOffset)
							};
							let mut items = MaxVec::new(completions_limit);
							self.index.complete_property_name(
								&needle,
								range,
								_R(model).into(),
								rope,
								Some(PropertyKind::Field),
								None,
								true,
								false,
								&mut items,
							)?;
							return Ok(Some(CompletionResponse::List(CompletionList {
								is_incomplete: !items.has_space(),
								items: items.into_inner(),
							})));
						}
					}
				} else if current.kind() == "string"
					&& parent.kind() == "subscript"
					&& let Some(lhs) = parent.python_nth_named_child::<0>()
					&& let Some((tid, _)) =
						self.index
							.type_of_range(root, lhs.byte_range().map_unit(ByteOffset), &contents)
					&& let Type::DictBag(dict) = type_cache().resolve(tid)
				{
					let mut items = MaxVec::new(completions_limit);
					let dict = dict.splay().iter().flat_map(|(key, _)| match key {
						DictKey::String(str) => Some(str.to_string()),
						_ => None,
					});
					let range = current.byte_range().shrink(1).map_unit(ByteOffset);
					let range = rope_conv(range, rope);
					let to_item = |label: String| {
						let new_text = label.clone();
						CompletionItem {
							label,
							kind: Some(CompletionItemKind::CONSTANT),
							text_edit: Some(CompletionTextEdit::Edit(TextEdit { range, new_text })),
							..Default::default()
						}
					};
					if offset <= current.start_byte() + 1 {
						items.extend(dict.map(to_item));
					} else {
						let needle = &contents[current.start_byte() + 1..offset];
						items.extend(dict.filter(|label| label.starts_with(needle)).map(to_item));
					}
					return Ok(Some(CompletionResponse::List(CompletionList {
						is_incomplete: !items.has_space(),
						items: items.into_inner(),
					})));
				}
				current = parent;
			}
		}

		// fallback to general parsing

		let file = ast.root_node();
		let source = ParsedSource {
			file,
			contents: &contents,
			rope,
		};
		let names = SourceNames::parse(&contents);
		match some!(self.resolved_site_at(offset, file, root, &contents, &names)) {
			ResolvedSite::ImportedName { alias: Some(_), .. } => Ok(None),
			ResolvedSite::ImportedName {
				site,
				needle,
				replaced,
				alias: None,
			} => Ok(self.complete_imported_name(&site, needle, replaced, rope, completions_limit)),
			ResolvedSite::ModelMember {
				model,
				member,
				replaced,
			} => {
				let mut items = MaxVec::new(completions_limit);
				self.index.complete_property_name(
					member,
					replaced.map_unit(ByteOffset),
					ImStr::from(model),
					rope,
					None,
					None,
					false,
					false,
					&mut items,
				)?;
				Ok(Some(completion_list(items)))
			}
			ResolvedSite::ModuleMember {
				module,
				import,
				member,
				replaced,
			} => Ok(self.complete_module_member(&module, import, member, replaced, source, completions_limit)),
			ResolvedSite::ValueMember {
				value,
				member,
				replaced,
			} => match type_cache().resolve(value).accessed_class() {
				Some((class, _)) => Ok(self.complete_class_member(class, member, replaced, rope, completions_limit)),
				// TODO: complete a dict bag by its keys, and a tuple by its members
				None => Ok(None),
			},
			ResolvedSite::NamedArgument {
				callee,
				needle,
				replaced,
			} => {
				let mut items = MaxVec::new(completions_limit);
				self.complete_keyword_argument(callee, needle, replaced.clone(), root, source, &mut items);
				self.push_importable_completions(needle, replaced, source, &mut items);
				Ok(Some(completion_list(items)))
			}
			ResolvedSite::Identifier { needle, replaced } => {
				Ok(self.complete_importable_name(needle, replaced, source, completions_limit))
			}
		}
	}
	fn complete_keyword_argument(
		&self,
		callee: Node,
		needle: &str,
		replaced: core::ops::Range<usize>,
		root: Node,
		source: ParsedSource,
		items: &mut MaxVec<CompletionItem>,
	) {
		let ParsedSource { contents, rope, .. } = source;
		let already_named = named_arguments(callee, contents);
		let range = rope_conv(replaced.map_unit(ByteOffset), rope);
		let mut offered = self.keyword_parameter_names(callee, root, contents);
		offered.sort_unstable();
		offered.dedup();
		items.extend(
			(offered.into_iter())
				.filter(|name| name.starts_with(needle) && !already_named.contains(&&**name))
				.map(|name| keyword_argument_completion(&name, range)),
		);
	}
	fn keyword_parameter_names(&self, callee: Node, root: Node, contents: &str) -> Vec<Arc<str>> {
		let typed = (self.index).type_of_range(root, callee.byte_range().map_unit(ByteOffset), contents);
		if let Some((callee_type, _)) = typed
			&& let Some((.., method)) = self.index.called_method(callee_type)
		{
			let parameters = method.arguments.as_deref().unwrap_or_default();
			return (FunctionParam::keyword_names(parameters).into_iter())
				.map(|name| Arc::from(&**name))
				.collect();
		}
		let overloads = (typed.and_then(|(callee_type, _)| self.callee_overloads(callee_type)))
			.or_else(|| self.declared_signatures_at(callee, root, contents))
			.unwrap_or_default();
		(overloads.into_iter())
			.flat_map(|overload| overload.keyword_parameters.into_vec())
			.collect()
	}
	/// `range` is the entire range of the mapped **string**, quotes included.
	///
	/// For other arguments see [`complete_property_name`][crate::index::Index::complete_property_name].
	fn python_completions_for_prop(
		&self,
		root: Node,
		offset: usize,
		node: Node,
		this_model: Option<&str>,
		contents: &str,
		completions_limit: usize,
		prop_type: Option<PropertyKind>,
		field_model_filter: Option<&str>,
		rope: RopeSlice<'_>,
		site: MappedSite,
	) -> anyhow::Result<Option<CompletionResponse>> {
		let Mapped {
			mut needle,
			model,
			single_field,
			range,
		} = some!(self.gather_mapped(root, Some(offset), node.byte_range(), this_model, contents, true, site));

		// range:  foo.bar.baz
		// needle: foo.ba
		let mut range = range;
		let mut items = MaxVec::new(completions_limit);
		let mut model = some!(_G(model));

		if !single_field {
			some!(
				(self.index.models)
					.resolve_mapped(&mut model, &mut needle, Some(&mut range))
					.ok()
			);
		}
		let model_name = _R(model);
		self.index.complete_property_name(
			needle,
			range,
			ImStr::from(model_name),
			rope,
			prop_type,
			field_model_filter,
			node.kind() == "string",
			false,
			&mut items,
		)?;
		Ok(Some(CompletionResponse::List(CompletionList {
			is_incomplete: !items.has_space(),
			items: items.into_inner(),
		})))
	}
}

fn named_arguments<'out>(callee: Node, contents: &'out str) -> Vec<&'out str> {
	let Some(arguments) = callee.python_next_named_sibling() else {
		return vec![];
	};
	let mut cursor = arguments.walk();
	(arguments.named_children(&mut cursor))
		.filter(|argument| argument.kind() == "keyword_argument")
		.filter_map(|argument| Some(&contents[argument.child_by_field_name("name")?.byte_range()]))
		.collect()
}

fn keyword_argument_completion(name: &str, range: Range) -> CompletionItem {
	CompletionItem {
		label: format!("{name}="),
		kind: Some(CompletionItemKind::VARIABLE),
		text_edit: Some(CompletionTextEdit::Edit(TextEdit {
			range,
			new_text: format!("{name}="),
		})),
		..Default::default()
	}
}
