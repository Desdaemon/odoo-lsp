use std::borrow::Cow;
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
		if let Some((site, needle, range)) = import_site_at_offset(offset, file, contents) {
			let range = rope_conv(range.map_unit(ByteOffset), rope);
			return Some(imported_completions(exports, site, needle, range, limit));
		}

		let bound = SourceNames::of(contents);
		let prologue = import_prologue(file);
		let mut items = MaxVec::new(limit);
		if let Some((receiver, needle, range)) = module_member_at_offset(offset, file, contents) {
			let (module, import) = match bound.qualified_import(receiver) {
				Some(module) => (module, None),
				None if bound.binds(receiver) || !exports.has_module(receiver) => return None,
				None => (
					Cow::Borrowed(receiver),
					Some(vec![import_module_edit(&prologue, rope, receiver)]),
				),
			};
			let detail = match &import {
				Some(_) => format!("import {module}"),
				None => module.to_string(),
			};
			let range = rope_conv(range.map_unit(ByteOffset), rope);
			items.extend(
				(exports.members_of(&module, needle).iter())
					.map(|export| export_item(export, range, detail.clone(), import.clone())),
			);
		} else {
			let typed = importable_name_at_offset(offset, file)?;
			let needle = contents
				.get(typed.start_byte()..offset)
				.filter(|needle| !needle.is_empty())?;
			let range = rope_conv(typed.byte_range().map_unit(ByteOffset), rope);
			items.extend(
				(exports.modules_starting_with(needle))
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
		kind: Some(item_kind(export.kind)),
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

fn imported_completions(
	exports: &ExportedNames,
	site: ImportSite,
	needle: &str,
	range: Range,
	limit: usize,
) -> CompletionResponse {
	let mut items = MaxVec::new(limit);
	match site {
		ImportSite::Module => items.extend(
			(exports.modules_starting_with(needle))
				.map(|module| imported_item(module.to_string(), CompletionItemKind::MODULE, range)),
		),
		ImportSite::Member(module) => {
			let submodules = exports.submodules_of(module, needle);
			items.extend(
				(submodules.iter()).map(|name| imported_item(name.to_string(), CompletionItemKind::MODULE, range)),
			);
			items.extend(
				(exports.members_of(module, needle).iter())
					.filter(|export| !submodules.contains(&&*export.name))
					.map(|export| imported_item(export.name.to_string(), item_kind(export.kind), range)),
			);
		}
	}
	CompletionResponse::List(CompletionList {
		is_incomplete: !items.has_space(),
		items: items.into_inner(),
	})
}

fn item_kind(kind: ExportKind) -> CompletionItemKind {
	match kind {
		ExportKind::Class => CompletionItemKind::CLASS,
		ExportKind::Function => CompletionItemKind::FUNCTION,
		ExportKind::Variable => CompletionItemKind::VARIABLE,
	}
}

fn imported_item(label: String, kind: CompletionItemKind, range: Range) -> CompletionItem {
	CompletionItem {
		kind: Some(kind),
		text_edit: Some(CompletionTextEdit::Edit(TextEdit {
			range,
			new_text: label.clone(),
		})),
		label,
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

enum ImportSite<'a> {
	Module,
	Member(&'a str),
}

fn import_site_at_offset<'out>(
	offset: usize,
	file: Node<'out>,
	contents: &'out str,
) -> Option<(ImportSite<'out>, &'out str, core::ops::Range<usize>)> {
	let statement = import_statement_at_offset(offset, file, contents)?;
	let range = typed_word_range(contents, offset);
	let typed = contents.get(statement.start_byte()..range.start)?;
	let (site, head) = match typed.strip_prefix("import ") {
		Some(head) => (ImportSite::Module, head),
		None => {
			let named = typed.strip_prefix("from ")?;
			match named.split_once(" import ") {
				Some((module, head)) => (ImportSite::Member(module.trim()), head),
				None => (ImportSite::Module, named),
			}
		}
	};
	let head = head.trim_end();
	if !head.is_empty() && !head.ends_with([',', '(']) {
		return None;
	}
	Some((site, &contents[range.start..offset], range))
}

fn import_statement_at_offset<'out>(offset: usize, file: Node<'out>, contents: &str) -> Option<Node<'out>> {
	let anchor = contents.get(..offset)?.trim_end().len().checked_sub(1)?;
	let mut statement = file.descendant_for_byte_range(anchor, anchor)?;
	loop {
		match statement.kind() {
			"import_statement" | "import_from_statement" => return Some(statement),
			"ERROR" if matches!(statement.child(0).map(|word| word.kind()), Some("from" | "import")) => {
				return Some(statement);
			}
			_ => statement = statement.parent()?,
		}
	}
}

fn typed_word_range(contents: &str, offset: usize) -> core::ops::Range<usize> {
	let is_word = |byte: u8| byte.is_ascii_alphanumeric() || matches!(byte, b'_' | b'.') || !byte.is_ascii();
	let bytes = contents.as_bytes();
	let start = (bytes[..offset].iter().rposition(|&byte| !is_word(byte))).map_or(0, |at| at + 1);
	let end = (bytes[offset..].iter().position(|&byte| !is_word(byte))).map_or(contents.len(), |at| offset + at);
	start..end
}

fn module_member_at_offset<'out>(
	offset: usize,
	file: Node<'out>,
	contents: &'out str,
) -> Option<(&'out str, &'out str, core::ops::Range<usize>)> {
	let (object, needle, range) = Backend::attribute_node_at_offset(offset, file, contents)?;
	(object.kind() == "identifier").then(|| (&contents[object.byte_range()], needle, range))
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

#[cfg(test)]
mod tests {
	use super::*;
	use pretty_assertions::assert_eq;
	use tree_sitter::Parser;

	fn site_of(source: &str) -> Option<(Option<String>, String, String)> {
		let offset = source.find('^').expect("the cursor is written as ^");
		let source = format!("{}{}", &source[..offset], &source[offset + 1..]);
		let mut parser = Parser::new();
		parser.set_language(&tree_sitter_python::LANGUAGE.into()).unwrap();
		let ast = parser.parse(source.as_bytes(), None).unwrap();
		let (site, needle, range) = import_site_at_offset(offset, ast.root_node(), &source)?;
		let module = match site {
			ImportSite::Module => None,
			ImportSite::Member(module) => Some(module.to_string()),
		};
		Some((module, needle.to_string(), source[range].to_string()))
	}

	fn site(module: Option<&str>, needle: &str, replaced: &str) -> Option<(Option<String>, String, String)> {
		Some((module.map(str::to_string), needle.to_string(), replaced.to_string()))
	}

	#[test]
	fn reads_the_module_being_imported() {
		assert_eq!(site_of("import ^"), site(None, "", ""));
		assert_eq!(site_of("import iter^"), site(None, "iter", "iter"));
		assert_eq!(site_of("import os.^"), site(None, "os.", "os."));
		assert_eq!(site_of("import os, sy^"), site(None, "sy", "sy"));
		assert_eq!(site_of("from ^"), site(None, "", ""));
		assert_eq!(site_of("from os.pa^"), site(None, "os.pa", "os.pa"));
		assert_eq!(site_of("import os.pa^th"), site(None, "os.pa", "os.path"));
	}

	#[test]
	fn reads_the_member_being_imported() {
		assert_eq!(site_of("from itertools import ^"), site(Some("itertools"), "", ""));
		assert_eq!(
			site_of("from itertools import ch^"),
			site(Some("itertools"), "ch", "ch")
		);
		assert_eq!(
			site_of("from itertools import chain, ^"),
			site(Some("itertools"), "", "")
		);
		assert_eq!(
			site_of("from itertools import (\n    chain,\n    ^\n)"),
			site(Some("itertools"), "", "")
		);
		assert_eq!(site_of("from . import ^"), site(Some("."), "", ""));
	}

	#[test]
	fn holds_its_peace_outside_an_import() {
		assert_eq!(site_of("chain^"), None);
		assert_eq!(site_of("x = \"from itertools import ^\""), None);
		assert_eq!(site_of("# from itertools import ^"), None);
		assert_eq!(site_of("import os\nch^"), None);
		assert_eq!(site_of("from itertools import chain\nch^"), None);
		assert_eq!(site_of("from itertools imp^"), None);
		assert_eq!(site_of("from itertools import chain as ^"), None);
		assert_eq!(site_of("import os as ^"), None);
	}

	#[test]
	fn reads_an_import_followed_by_another_statement() {
		assert_eq!(
			site_of("import typing\nfrom itertools import ^\nx = 1\n"),
			site(Some("itertools"), "", "")
		);
		assert_eq!(
			site_of("def brew():\n    from itertools import ch^\n    pass\n"),
			site(Some("itertools"), "ch", "ch")
		);
	}
}
