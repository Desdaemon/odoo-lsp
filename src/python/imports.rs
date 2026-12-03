use std::collections::HashMap;
use std::sync::Arc;

use python_stubs::{ExportKind, ExportedName, ExportedNames, Import};
use ropey::RopeSlice;
use tower_lsp_server::ls_types::*;
use tree_sitter::Node;

use crate::analyze::{ModuleBinding, ReifiedClass, SourceNames, TypeId};
use crate::backend::BackendInner;
use crate::index::Index;
use crate::utils::{ByteOffset, MaxVec, NodeExt, RangeExt, rope_conv};

#[derive(Clone, Copy)]
pub(super) struct ParsedSource<'a> {
	pub file: Node<'a>,
	pub contents: &'a str,
	pub rope: RopeSlice<'a>,
}

impl BackendInner {
	pub(super) fn complete_imported_name(
		&self,
		site: &ImportSite,
		needle: &str,
		replaced: core::ops::Range<usize>,
		rope: RopeSlice<'_>,
		limit: usize,
	) -> Option<CompletionResponse> {
		let stubs = self.index.stubs.get()?;
		let range = rope_conv(replaced.map_unit(ByteOffset), rope);
		let mut items = MaxVec::new(limit);
		match site {
			ImportSite::Module => items.extend(
				(stubs.modules_starting_with(needle).into_iter())
					.map(|module| imported_completion(module.to_string(), CompletionItemKind::MODULE, range)),
			),
			ImportSite::Member(module) => {
				let submodules = stubs.submodules_of(module, needle);
				items.extend(
					(submodules.iter())
						.map(|name| imported_completion(name.to_string(), CompletionItemKind::MODULE, range)),
				);
				items.extend(
					(stubs.members_of_module(module, needle).into_iter())
						.filter(|export| !submodules.contains(&export.name))
						.map(|export| {
							imported_completion(export.name.to_string(), completion_item_kind(export.kind), range)
						}),
				);
			}
		}
		Some(completion_list(items))
	}
	pub(super) fn complete_module_member(
		&self,
		module: &str,
		import: Option<&str>,
		needle: &str,
		replaced: core::ops::Range<usize>,
		source: ParsedSource,
		limit: usize,
	) -> Option<CompletionResponse> {
		let ParsedSource { file, contents, rope } = source;
		let stubs = self.index.stubs.get()?;
		let names = SourceNames::parse(contents);
		let prologue = import_prologue(file);
		let range = rope_conv(replaced.map_unit(ByteOffset), rope);
		let import = import.map(|module| vec![import_module_edit(&prologue, rope, module)]);
		let detail = match &import {
			Some(_) => format!("import {module}"),
			None => module.to_string(),
		};
		let mut items = MaxVec::new(limit);
		let submodules = stubs.submodules_of(module, needle);
		items
			.extend((submodules.iter()).map(|name| submodule_completion(module, name, range, &prologue, rope, &names)));
		items.extend(
			(stubs.members_of_module(module, needle).iter())
				.filter(|export| !submodules.contains(&export.name))
				.map(|export| export_completion(export, range, detail.clone(), import.clone())),
		);
		Some(completion_list(items))
	}
	pub(super) fn complete_class_member(
		&self,
		class: &ReifiedClass,
		needle: &str,
		replaced: core::ops::Range<usize>,
		rope: RopeSlice<'_>,
		limit: usize,
	) -> Option<CompletionResponse> {
		let stubs = self.index.stubs.get()?;
		let qualified_name = class.0.qualified_name();
		let (module, class) = qualified_name.rsplit_once('.')?;
		let range = rope_conv(replaced.map_unit(ByteOffset), rope);
		let mut items = MaxVec::new(limit);
		items.extend(
			(stubs.members_of_class(module, class, needle).iter())
				.map(|member| export_completion(member, range, qualified_name.to_string(), None)),
		);
		Some(completion_list(items))
	}
	pub(super) fn complete_importable_name(
		&self,
		needle: &str,
		replaced: core::ops::Range<usize>,
		source: ParsedSource,
		limit: usize,
	) -> Option<CompletionResponse> {
		let mut items = MaxVec::new(limit);
		self.push_importable_completions(needle, replaced, source, &mut items)?;
		Some(completion_list(items))
	}
	pub(super) fn push_importable_completions(
		&self,
		needle: &str,
		replaced: core::ops::Range<usize>,
		source: ParsedSource,
		items: &mut MaxVec<CompletionItem>,
	) -> Option<()> {
		if needle.is_empty() {
			return None;
		}
		let ParsedSource { file, contents, rope } = source;
		let stubs = self.index.stubs.get()?;
		let exports = stubs.exported_names()?;
		let names = SourceNames::parse(contents);
		let prologue = import_prologue(file);
		let cutoff = module_names_cutoff(file, replaced.start, contents.len());
		let name_start = replaced.start;
		let range = rope_conv(replaced.map_unit(ByteOffset), rope);
		let locals = (self.index.scope_at(file, name_start, contents))
			.map(|scope| {
				(scope.iter())
					.filter(|(name, _)| name.starts_with(needle))
					.map(|(name, type_)| (name.to_string(), type_))
					.collect::<HashMap<_, _>>()
			})
			.unwrap_or_default();
		items.extend((locals.iter()).map(|(name, type_)| local_completion(name, *type_, range, &self.index)));
		items.extend(
			(names.names_bound_before(cutoff))
				.filter(|(name, _)| name.starts_with(needle) && !locals.contains_key(*name))
				.map(|(name, binding)| binding_completion(name, binding, range, contents, &exports)),
		);
		items.extend(
			(stubs.modules_starting_with(needle).into_iter())
				.filter(|module| !names.binds_name(module) && !locals.contains_key(&**module))
				.map(|module| module_completion(&module, range, &prologue, rope)),
		);
		items.extend(
			(exports.names_starting_with(needle).iter())
				.filter(|export| !names.binds_name(&export.name) && !locals.contains_key(&*export.name))
				.map(|export| {
					let (import, detail) = match &*export.module {
						"builtins" => (None, export.module.to_string()),
						module => (
							Some(vec![import_name_edit(&prologue, contents, rope, module, &export.name)]),
							format!("from {module} import {}", export.name),
						),
					};
					export_completion(export, range, detail, import)
				}),
		);
		Some(())
	}
}

fn module_names_cutoff(file: Node, offset: usize, length: usize) -> usize {
	let mut node = file.named_descendant_for_byte_range(offset, offset);
	while let Some(current) = node {
		if current.kind() == "function_definition" {
			return length;
		}
		node = current.parent();
	}
	offset
}

fn binding_completion(
	name: &str,
	binding: ModuleBinding,
	range: Range,
	contents: &str,
	exports: &ExportedNames,
) -> CompletionItem {
	let (kind, detail) = match binding {
		ModuleBinding::Declared(symbol) => (
			symbol
				.export_kind()
				.map_or(CompletionItemKind::TYPE_PARAMETER, completion_item_kind),
			None,
		),
		ModuleBinding::Imported(import) => (
			completion_item_kind(imported_kind(import, exports)),
			Some(import_line(import, contents)),
		),
	};
	CompletionItem {
		label: name.to_string(),
		detail,
		kind: Some(kind),
		text_edit: Some(CompletionTextEdit::Edit(TextEdit {
			range,
			new_text: name.to_string(),
		})),
		..Default::default()
	}
}

fn local_completion(name: &str, type_: TypeId, range: Range, index: &Index) -> CompletionItem {
	CompletionItem {
		label: name.to_string(),
		detail: index.type_display(type_),
		kind: Some(CompletionItemKind::VARIABLE),
		text_edit: Some(CompletionTextEdit::Edit(TextEdit {
			range,
			new_text: name.to_string(),
		})),
		..Default::default()
	}
}

fn imported_kind(import: &Import, exports: &ExportedNames) -> ExportKind {
	let Some(name) = import.name.as_deref() else {
		return ExportKind::Variable;
	};
	(exports.members_of(&import.module, name).iter())
		.find(|export| &*export.name == name)
		.map_or(ExportKind::Variable, |export| export.kind)
}

fn import_line(import: &Import, contents: &str) -> String {
	let statement = contents.get(import.range.clone()).unwrap_or_default();
	statement.lines().next().unwrap_or_default().trim().to_string()
}

pub(super) fn completion_list(items: MaxVec<CompletionItem>) -> CompletionResponse {
	CompletionResponse::List(CompletionList {
		is_incomplete: !items.has_space(),
		items: items.into_inner(),
	})
}

pub(super) fn export_completion(
	export: &ExportedName,
	range: Range,
	detail: String,
	import: Option<Vec<TextEdit>>,
) -> CompletionItem {
	let called = export.kind.is_callable();
	CompletionItem {
		label: export.name.to_string(),
		detail: Some(detail),
		kind: Some(completion_item_kind(export.kind)),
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

fn submodule_completion(
	package: &str,
	name: &str,
	range: Range,
	prologue: &[Node],
	rope: RopeSlice<'_>,
	names: &SourceNames,
) -> CompletionItem {
	let path = format!("{package}.{name}");
	let import = (!names.imports_module(&path)).then(|| vec![import_module_edit(prologue, rope, &path)]);
	CompletionItem {
		label: name.to_string(),
		detail: Some(match &import {
			Some(_) => format!("import {path}"),
			None => path,
		}),
		kind: Some(CompletionItemKind::MODULE),
		text_edit: Some(CompletionTextEdit::Edit(TextEdit {
			range,
			new_text: name.to_string(),
		})),
		additional_text_edits: import,
		..Default::default()
	}
}

fn completion_item_kind(kind: ExportKind) -> CompletionItemKind {
	match kind {
		ExportKind::Class => CompletionItemKind::CLASS,
		ExportKind::Function => CompletionItemKind::FUNCTION,
		ExportKind::Variable => CompletionItemKind::VARIABLE,
	}
}

fn imported_completion(label: String, kind: CompletionItemKind, range: Range) -> CompletionItem {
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

fn module_completion(module: &Arc<str>, range: Range, prologue: &[Node], rope: RopeSlice<'_>) -> CompletionItem {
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

pub(super) enum ImportSite<'a> {
	Module,
	Member(&'a str),
}

pub(super) fn import_site_at_offset<'out>(
	offset: usize,
	file: Node<'out>,
	contents: &'out str,
) -> Option<(ImportSite<'out>, &'out str, core::ops::Range<usize>, Option<Node<'out>>)> {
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
	let needle = &contents[range.start..offset];
	if head.ends_with(" as") || head == "as" {
		return Some((site, needle, range.clone(), Some(alias_identifier(file, range)?)));
	}
	if !head.is_empty() && !head.ends_with([',', '(']) {
		return None;
	}
	Some((site, needle, range, None))
}

fn alias_identifier(file: Node<'_>, range: core::ops::Range<usize>) -> Option<Node<'_>> {
	let alias = file.named_descendant_for_byte_range(range.start, range.end.checked_sub(1)?)?;
	(alias.kind() == "identifier" && alias.byte_range() == range).then_some(alias)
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

pub(super) fn importable_name_at_offset(offset: usize, file: Node<'_>) -> Option<Node<'_>> {
	let mut typed = file.descendant_for_byte_range(offset, offset)?;
	if typed.kind() != "identifier" {
		typed = file.descendant_for_byte_range(offset.checked_sub(1)?, offset - 1)?;
	}
	if typed.kind() != "identifier" || typed.byte_range().is_empty() {
		return None;
	}
	if typed.start_byte() > offset || typed.end_byte() < offset {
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
		range: insertion_after_prologue(prologue, rope),
		new_text: format!("from {module} import {name}\n"),
	}
}

fn import_module_edit(prologue: &[Node], rope: RopeSlice<'_>, module: &str) -> TextEdit {
	TextEdit {
		range: insertion_after_prologue(prologue, rope),
		new_text: format!("import {module}\n"),
	}
}

fn insertion_after_prologue(prologue: &[Node], rope: RopeSlice<'_>) -> Range {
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

	fn import_site_at_caret(source: &str) -> Option<(Option<String>, String, String)> {
		let offset = source.find('^').expect("the cursor is written as ^");
		let source = format!("{}{}", &source[..offset], &source[offset + 1..]);
		let mut parser = Parser::new();
		parser.set_language(&tree_sitter_python::LANGUAGE.into()).unwrap();
		let ast = parser.parse(source.as_bytes(), None).unwrap();
		let (site, needle, range, _) = import_site_at_offset(offset, ast.root_node(), &source)?;
		let module = match site {
			ImportSite::Module => None,
			ImportSite::Member(module) => Some(module.to_string()),
		};
		Some((module, needle.to_string(), source[range].to_string()))
	}

	fn expected_import_site(
		module: Option<&str>,
		needle: &str,
		replaced: &str,
	) -> Option<(Option<String>, String, String)> {
		Some((module.map(str::to_string), needle.to_string(), replaced.to_string()))
	}

	#[test]
	fn reads_the_module_being_imported() {
		assert_eq!(import_site_at_caret("import ^"), expected_import_site(None, "", ""));
		assert_eq!(
			import_site_at_caret("import iter^"),
			expected_import_site(None, "iter", "iter")
		);
		assert_eq!(
			import_site_at_caret("import os.^"),
			expected_import_site(None, "os.", "os.")
		);
		assert_eq!(
			import_site_at_caret("import os, sy^"),
			expected_import_site(None, "sy", "sy")
		);
		assert_eq!(import_site_at_caret("from ^"), expected_import_site(None, "", ""));
		assert_eq!(
			import_site_at_caret("from os.pa^"),
			expected_import_site(None, "os.pa", "os.pa")
		);
		assert_eq!(
			import_site_at_caret("import os.pa^th"),
			expected_import_site(None, "os.pa", "os.path")
		);
	}

	#[test]
	fn reads_the_member_being_imported() {
		assert_eq!(
			import_site_at_caret("from itertools import ^"),
			expected_import_site(Some("itertools"), "", "")
		);
		assert_eq!(
			import_site_at_caret("from itertools import ch^"),
			expected_import_site(Some("itertools"), "ch", "ch")
		);
		assert_eq!(
			import_site_at_caret("from itertools import chain, ^"),
			expected_import_site(Some("itertools"), "", "")
		);
		assert_eq!(
			import_site_at_caret("from itertools import (\n    chain,\n    ^\n)"),
			expected_import_site(Some("itertools"), "", "")
		);
		assert_eq!(
			import_site_at_caret("from . import ^"),
			expected_import_site(Some("."), "", "")
		);
	}

	#[test]
	fn holds_its_peace_outside_an_import() {
		assert_eq!(import_site_at_caret("chain^"), None);
		assert_eq!(import_site_at_caret("x = \"from itertools import ^\""), None);
		assert_eq!(import_site_at_caret("# from itertools import ^"), None);
		assert_eq!(import_site_at_caret("import os\nch^"), None);
		assert_eq!(import_site_at_caret("from itertools import chain\nch^"), None);
		assert_eq!(import_site_at_caret("from itertools imp^"), None);
		assert_eq!(import_site_at_caret("from itertools import chain as ^"), None);
		assert_eq!(import_site_at_caret("import os as ^"), None);
	}

	#[test]
	fn reads_an_import_followed_by_another_statement() {
		assert_eq!(
			import_site_at_caret("import typing\nfrom itertools import ^\nx = 1\n"),
			expected_import_site(Some("itertools"), "", "")
		);
		assert_eq!(
			import_site_at_caret("def brew():\n    from itertools import ch^\n    pass\n"),
			expected_import_site(Some("itertools"), "ch", "ch")
		);
	}
}
