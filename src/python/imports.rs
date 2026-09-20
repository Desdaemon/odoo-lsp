use std::sync::Arc;

use python_stubs::{ExportKind, ExportedName, ExportedNames};
use ropey::RopeSlice;
use tower_lsp_server::ls_types::*;
use tree_sitter::Node;

use crate::analyze::SourceNames;
use crate::backend::Backend;
use crate::utils::{ByteOffset, MaxVec, NodeExt, RangeExt, rope_conv};

impl Backend {
	pub(super) fn python_importable_completions(
		&self,
		offset: usize,
		file: Node,
		contents: &str,
		rope: RopeSlice<'_>,
		limit: usize,
	) -> Option<CompletionResponse> {
		let exports = self.index.stubs.get()?.exported_names();
		let bound = SourceNames::of(contents);
		let prologue = import_prologue(file);
		let mut items = MaxVec::new(limit);

		if let Some((module, needle, range)) = module_member_at_offset(offset, file, contents, exports) {
			let import = match bound.import_of(module) {
				Some(_) => None,
				None if bound.binds(module) => return None,
				None => Some(vec![import_module_edit(&prologue, rope, module)]),
			};
			let detail = match &import {
				Some(_) => format!("import {module}"),
				None => module.to_string(),
			};
			let range = rope_conv(range.map_unit(ByteOffset), rope);
			items.extend(
				(exports.members_of(module, needle).iter())
					.map(|export| export_item(export, range, detail.clone(), import.clone())),
			);
		} else {
			let typed = importable_name_at_offset(offset, file)?;
			let needle = contents
				.get(typed.start_byte()..offset)
				.filter(|needle| !needle.is_empty())?;
			let range = rope_conv(typed.byte_range().map_unit(ByteOffset), rope);
			items.extend(
				(exports.modules_starting_with(needle).iter())
					.filter(|module| !bound.binds(module))
					.map(|module| module_item(module, range, &prologue, rope)),
			);
			items.extend(
				(exports.starting_with(needle).iter())
					.filter(|export| !bound.binds(&export.name))
					.map(|export| {
						let (import, detail) = match &*export.module {
							"builtins" => (None, export.module.to_string()),
							module => (
								Some(vec![import_name_edit(&prologue, contents, rope, module, &export.name)]),
								format!("from {module} import {}", export.name),
							),
						};
						export_item(export, range, detail, import)
					}),
			);
		}

		Some(CompletionResponse::List(CompletionList {
			is_incomplete: !items.has_space(),
			items: items.into_inner(),
		}))
	}
}

fn export_item(export: &ExportedName, range: Range, detail: String, import: Option<Vec<TextEdit>>) -> CompletionItem {
	let called = matches!(export.kind, ExportKind::Class | ExportKind::Function);
	CompletionItem {
		label: export.name.to_string(),
		detail: Some(detail),
		kind: Some(match export.kind {
			ExportKind::Class => CompletionItemKind::CLASS,
			ExportKind::Function => CompletionItemKind::FUNCTION,
			ExportKind::Variable => CompletionItemKind::VARIABLE,
		}),
		insert_text_format: called.then_some(InsertTextFormat::SNIPPET),
		label_details: Some(CompletionItemLabelDetails {
			detail: None,
			description: Some(export.module.to_string()),
		}),
		text_edit: Some(CompletionTextEdit::Edit(TextEdit {
			range,
			new_text: match called {
				true => format!("{}($0)", export.name),
				false => export.name.to_string(),
			},
		})),
		additional_text_edits: import,
		..Default::default()
	}
}

fn module_item(module: &Arc<str>, range: Range, prologue: &[Node], rope: RopeSlice<'_>) -> CompletionItem {
	CompletionItem {
		label: module.to_string(),
		detail: Some(format!("import {module}")),
		kind: Some(CompletionItemKind::MODULE),
		text_edit: Some(CompletionTextEdit::Edit(TextEdit {
			range,
			new_text: module.to_string(),
		})),
		additional_text_edits: Some(vec![import_module_edit(prologue, rope, module)]),
		..Default::default()
	}
}

fn module_member_at_offset<'out>(
	offset: usize,
	file: Node<'out>,
	contents: &'out str,
	exports: &ExportedNames,
) -> Option<(&'out str, &'out str, core::ops::Range<usize>)> {
	let (object, needle, range) = Backend::attribute_node_at_offset(offset, file, contents)?;
	if object.kind() != "identifier" {
		return None;
	}
	let module = &contents[object.byte_range()];
	exports.has_module(module).then_some((module, needle, range))
}

fn importable_name_at_offset(offset: usize, file: Node<'_>) -> Option<Node<'_>> {
	let mut typed = file.descendant_for_byte_range(offset, offset)?;
	if typed.kind() != "identifier" {
		typed = file.descendant_for_byte_range(offset.checked_sub(1)?, offset - 1)?;
	}
	if typed.kind() != "identifier" || typed.start_byte() >= offset || typed.end_byte() < offset {
		return None;
	}
	let parent = typed.parent()?;
	let standalone = match parent.kind() {
		"attribute" => parent.child_by_field_name("attribute") != Some(typed),
		"keyword_argument"
		| "function_definition"
		| "class_definition"
		| "default_parameter"
		| "typed_default_parameter" => parent.child_by_field_name("name") != Some(typed),
		"dotted_name"
		| "aliased_import"
		| "import_statement"
		| "import_from_statement"
		| "parameters"
		| "typed_parameter" => false,
		_ => true,
	};
	standalone.then_some(typed)
}

fn import_name_edit(prologue: &[Node], contents: &str, rope: RopeSlice<'_>, module: &str, name: &str) -> TextEdit {
	if let Some(extended) = (prologue.iter().rev()).find_map(|import| last_imported_name(*import, contents, module)) {
		let end = extended.end_byte();
		return TextEdit {
			range: rope_conv((end..end).map_unit(ByteOffset), rope),
			new_text: format!(", {name}"),
		};
	}
	TextEdit {
		range: after_prologue(prologue, rope),
		new_text: format!("from {module} import {name}\n"),
	}
}

fn import_module_edit(prologue: &[Node], rope: RopeSlice<'_>, module: &str) -> TextEdit {
	TextEdit {
		range: after_prologue(prologue, rope),
		new_text: format!("import {module}\n"),
	}
}

fn after_prologue(prologue: &[Node], rope: RopeSlice<'_>) -> Range {
	let line = match prologue.last() {
		Some(last) => rope_conv::<_, Position>(ByteOffset(last.end_byte()), rope).line + 1,
		None => 0,
	};
	let at = Position { line, character: 0 };
	Range { start: at, end: at }
}

fn import_prologue(file: Node<'_>) -> Vec<Node<'_>> {
	let mut prologue = vec![];
	for statement in file.named_children(&mut file.walk()) {
		match statement.kind() {
			"import_statement" | "import_from_statement" => prologue.push(statement),
			"comment" => {}
			"expression_statement" if prologue.is_empty() && is_docstring(statement) => prologue.push(statement),
			_ => break,
		}
	}
	prologue
}

fn is_docstring(statement: Node) -> bool {
	statement
		.python_nth_named_child::<0>()
		.is_some_and(|value| value.kind() == "string")
}

fn last_imported_name<'a>(import: Node<'a>, contents: &str, module: &str) -> Option<Node<'a>> {
	if import.kind() != "import_from_statement" {
		return None;
	}
	let declared = import.child_by_field_name("module_name")?;
	if &contents[declared.byte_range()] != module {
		return None;
	}
	(import.children_by_field_name("name", &mut import.walk())).last()
}
