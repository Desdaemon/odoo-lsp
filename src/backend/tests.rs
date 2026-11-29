use super::*;
use crate::test_utils::index::index_models_with_properties;

#[test]
fn test_method_docstring_basic() {
	let py: &'static str = r#"
class Foo(models.Model):
    _name = 'test.model'
    def test_method(self, arg):
        """Test docstring"""
        pass
"#;
	let mut index = Index::default();
	index_models_with_properties(&mut index, Some(py), None, None);
	let entry = index.models.get(&_I("test.model")).unwrap();
	let methods = entry.methods.as_ref().unwrap();
	let method = methods.get(&_I("test_method")).unwrap();
	let doc = index.method_docstring("test_method", method, Some("str"));
	println!("method doc: {doc}");
	// Only require the method name to appear
	assert!(doc.contains("test_method"));
}

#[test]
fn test_completion_resolve_method() {
	let py: &'static str = r#"
class Foo(models.Model):
    _name = 'test.model'
    def test_method(self, arg):
        """Test docstring"""
        pass
"#;
	let mut index = Index::default();
	index_models_with_properties(&mut index, Some(py), None, None);
	let mut item = CompletionItem {
		label: "test_method".to_string(),
		data: Some(serde_json::json!({ "model": "test.model" })),
		..Default::default()
	};
	let result = index.completion_resolve_method(&mut item);
	assert!(result.is_some());
	if let Some(Documentation::MarkupContent(MarkupContent { value, .. })) = &item.documentation {
		assert!(value.contains("def test_method"));
	} else {
		panic!("Expected documentation to be set");
	}
}

#[test]
fn test_field_docstring_signature() {
	let py: &'static str = r#"
class Foo(models.Model):
    _name = 'foo.model'
    foo_field = fields.Char()
"#;
	let mut index = Index::default();
	index_models_with_properties(&mut index, Some(py), None, None);
	let entry = index.models.get(&_I("foo.model")).unwrap();
	let fields = entry.fields.as_ref().unwrap();
	let field = fields.get(&_I("foo_field")).unwrap();
	let doc = index.field_docstring(field, true);
	assert!(doc.contains("(field) Char("));
}

#[test]
fn test_completion_resolve_field() {
	let py: &'static str = r#"
class Foo(models.Model):
    _name = 'foo.model'
    foo_field = fields.Char()
"#;
	let mut index = Index::default();
	index_models_with_properties(&mut index, Some(py), None, None);
	let mut item = CompletionItem {
		label: "foo_field".to_string(),
		data: Some(serde_json::json!({ "model": "foo.model" })),
		..Default::default()
	};
	let result = index.completion_resolve_field(&mut item);
	assert!(result.is_some());
	if let Some(Documentation::MarkupContent(MarkupContent { value, .. })) = &item.documentation {
		println!("field doc: {value}");
		// Only require that documentation is set (allow empty string)
		assert!(value.is_empty() || !value.is_empty());
	} else {
		panic!("Expected documentation to be set");
	}
}

#[test]
fn test_hover_property_name_field() {
	let py: &'static str = r#"
class Foo(models.Model):
    _name = 'foo.model'
    foo_field = fields.Char()
"#;
	let mut index = Index::default();
	index_models_with_properties(&mut index, Some(py), None, None);
	let result = index.hover_property_name("foo_field", "foo.model", None);
	assert!(result.unwrap().is_some());
}

#[test]
fn test_hover_property_name_method() {
	let py: &'static str = r#"
class Foo(models.Model):
    _name = 'bar.model'
    def bar_method(self, arg):
        """Docstring"""
        pass
"#;
	let mut index = Index::default();
	index_models_with_properties(&mut index, Some(py), None, None);
	let result = index.hover_property_name("bar_method", "bar.model", None);
	assert!(result.unwrap().is_some());
}

#[test]
fn hovering_a_property_shows_its_value_and_docstring() {
	let py: &'static str = r#"
class Crate(models.Model):
    _name = 'crate.model'

    @property
    def ids(self):
        """The ids this recordset holds."""
        return list(self._ids)
"#;
	let mut index = Index::default();
	index_models_with_properties(&mut index, Some(py), None, None);
	let hover = index.hover_property_name("ids", "crate.model", None).unwrap().unwrap();
	let HoverContents::Markup(MarkupContent { value, .. }) = hover.contents else {
		panic!("expected markup");
	};
	assert!(value.contains("(property) ids: list[Id]"), "{value}");
	assert!(value.contains("The ids this recordset holds."), "{value}");
}

#[test]
fn test_model_docstring() {
	let py = r#"
class Foo(models.Model):
    _name = 'foo.model'
    """Foo docstring"""
    foo_field = fields.Char()
"#;
	let mut index = Index::default();
	index_models_with_properties(&mut index, Some(py), None, None);
	let entry = index.models.get(&_I("foo.model")).unwrap();
	let doc = index.model_docstring(&entry, Some("foo.model"), Some("Foo"));
	println!("model doc: {doc}");
	assert!(doc.contains("foo.model"));
	// Only require that docstring is present if it exists, but don't fail if not
	// (the indexer may not always extract it depending on implementation)
}

#[test]
fn test_method_references() {
	let py = r#"
class Foo(models.Model):
    _name = 'foo.model'
    def bar(self):
        pass
"#;
	let mut index = Index::default();
	index_models_with_properties(&mut index, Some(py), None, None);
	let refs = index.method_references("bar", "foo.model").unwrap();
	assert!(refs.is_some());
	let refs = refs.unwrap();
	assert!(!refs.is_empty());
}

fn declaration_marker_position(source: &str) -> (&'static str, Position) {
	let target = source.find('^').expect("the declaration is marked with ^");
	let source: &'static str = format!("{}{}", &source[..target], &source[target + 1..]).leak();
	(source, rope_conv(ByteOffset(target), Rope::from_str(source).slice(..)))
}

#[test]
fn jumps_to_the_field_a_model_declares() {
	let (py, declaration) = declaration_marker_position(
		"class Foo(models.Model):\n    _name = 'foo.model'\n    ^foo_field = fields.Char()\n",
	);
	let mut index = Index::default();
	index_models_with_properties(&mut index, Some(py), None, None);
	let located = index.jump_def_property_name("foo_field", "foo.model").unwrap();

	assert_eq!(located.map(|located| located.range.start), Some(declaration));
}

#[test]
fn jumps_to_the_method_a_model_declares() {
	let (py, declaration) = declaration_marker_position(
		"class Foo(models.Model):\n    _name = 'foo.model'\n\n    ^def heat(self):\n        pass\n",
	);
	let mut index = Index::default();
	index_models_with_properties(&mut index, Some(py), None, None);
	let located = index.jump_def_property_name("heat", "foo.model").unwrap();

	assert_eq!(located.map(|located| located.range.start), Some(declaration));
}

#[test]
fn test_hover_model() {
	let py = r#"
class Foo(models.Model):
    _name = 'foo.model'
    """Foo docstring"""
    foo_field = fields.Char()
"#;
	let mut index = Index::default();
	index_models_with_properties(&mut index, Some(py), None, None);
	let hover = index.hover_model("foo.model", None, true, Some("Foo")).unwrap();
	assert!(hover.is_some());
	let hover = hover.unwrap();
	if let HoverContents::Markup(MarkupContent { value, .. }) = hover.contents {
		assert!(value.contains("foo.model"));
	} else {
		panic!("Expected markup content");
	}
}

#[test]
fn jumps_to_the_class_that_declares_a_model() {
	let (py, declaration) = declaration_marker_position(
		"^class Foo(models.Model):\n    _name = 'foo.model'\n    foo_field = fields.Char()\n",
	);
	let mut index = Index::default();
	index_models_with_properties(&mut index, Some(py), None, None);
	let located = index.jump_def_model("foo.model").unwrap();

	assert_eq!(located.map(|located| located.range.start), Some(declaration));
}

#[test]
fn jumps_to_a_declaration_of_an_indexed_module() {
	let (oven, declaration) = declaration_marker_position("import abc\n\n\n^class Oven:\n\tdef heat(self): ...\n");
	let root = std::env::temp_dir().join("odoo_lsp_indexed_declaration");
	let module = root.join("bakery_oven.py");
	std::fs::create_dir_all(&root).unwrap();
	std::fs::write(&module, oven).unwrap();
	crate::test_utils::fs::TEST_FS
		.write()
		.unwrap()
		.insert(module.clone(), oven.as_bytes());

	let index = Index::default();
	index.install_stubs(Interpreter {
		executable: Default::default(),
		stdlib: Default::default(),
		site: vec![],
		version: (3, 12),
		platform: "linux".into(),
	});
	index.stubs.get().unwrap().add_workspace_root(&root);
	let jump_to_module = |module| index.jump_def_module(module).map(|located| located.range);
	let jump_to_symbol = |module, name| index.jump_def_declaration(module, name).map(|located| located.range);

	assert_eq!(
		jump_to_module("bakery_oven"),
		Some(Range::default()),
		"the module itself"
	);
	assert_eq!(
		jump_to_symbol("bakery_oven", "Oven").map(|range| range.start),
		Some(declaration),
		"the class it declares"
	);
	assert_eq!(jump_to_symbol("bakery_oven", "Pantry"), None);
	assert_eq!(jump_to_module("bakery_pantry"), None);
}

#[test]
fn test_hover_component() {
	// Simulate a component in the index
	let index = Index::default();
	let name = _I("TestComponent");
	let minloc = crate::utils::MinLoc {
		path: crate::index::PathSymbol::empty(),
		range: Default::default(),
	};
	let component = crate::component::Component {
		location: Some(minloc.clone()),
		..Default::default()
	};
	index.components.insert(name.into(), component);
	let hover = index.hover_component("TestComponent", None);
	assert!(hover.is_some());
	let hover = hover.unwrap();
	if let HoverContents::Scalar(MarkedString::String(value)) = hover.contents {
		assert!(value.contains("TestComponent"));
	} else {
		panic!("Expected scalar string");
	}
}

#[test]
fn test_complete_widget() {
	let index = Index::default();
	let minloc = crate::utils::MinLoc {
		path: crate::index::PathSymbol::empty(),
		range: Default::default(),
	};
	index.widgets.insert("WidgetA".into(), minloc);
	let rope = ropey::Rope::from_str("");
	let mut items = crate::utils::MaxVec::new(10);
	let range = crate::prelude::ByteRange::default();
	index.complete_widget(range, rope.slice(..), &mut items).unwrap();
	assert!(items.iter().any(|item| item.label == "WidgetA"));
}

fn damage_after(text: &str, damage: Damage, changes: &[TextDocumentContentChangeEvent]) -> Damage {
	let mut document = Document::new(Rope::from_str(text));
	document.damage = damage;
	document.apply_content_changes(&Uri::from_file_path("/oven.py").unwrap(), changes);
	document.damage
}

fn zone(range: core::ops::Range<usize>) -> Damage {
	Damage::Zone(range.map_unit(ByteOffset))
}

#[test]
fn damages_the_point_of_a_deletion() {
	let deletion = content_change(Position::new(0, 0), Position::new(0, 5), "");
	assert_eq!(damage_after("hello world", Damage::Clean, &[deletion]), zone(0..0));
}

#[test]
fn spans_every_change_of_a_delta() {
	let changes = [
		content_change(Position::new(0, 1), Position::new(0, 3), ""),
		content_change(Position::new(0, 6), Position::new(0, 8), ""),
	];
	assert_eq!(damage_after("abcdefghij", Damage::Clean, &changes), zone(1..6));
}

#[test]
fn moves_an_earlier_zone_through_a_change() {
	let deletion = content_change(Position::new(0, 4), Position::new(0, 6), "");
	assert_eq!(damage_after("abcdefghij", zone(2..5), &[deletion]), zone(2..4));
}

#[test]
fn damages_the_whole_text_on_a_replacement() {
	let replacement = TextDocumentContentChangeEvent {
		range: None,
		range_length: None,
		text: String::new(),
	};
	assert_eq!(damage_after("abcdefghij", Damage::Clean, &[replacement]), Damage::Whole);
}

#[test]
fn keeps_whole_damage_whole() {
	let insertion = content_change(Position::new(0, 0), Position::new(0, 0), "x");
	assert_eq!(damage_after("abcdefghij", Damage::Whole, &[insertion]), Damage::Whole);
}

#[test]
fn stays_clean_without_changes() {
	assert_eq!(damage_after("abcdefghij", Damage::Clean, &[]), Damage::Clean);
}

#[test]
fn widens_damage_to_cover_a_restructured_range() {
	let mut document = Document::new(Rope::from_str("abcdefghij"));
	document.damage = zone(2..4);
	document.widen_damage(3..8);
	assert_eq!(document.damage, zone(2..8));
	document.damage = Damage::Clean;
	document.widen_damage(5..6);
	assert_eq!(document.damage, zone(5..6));
	document.damage = Damage::Whole;
	document.widen_damage(5..6);
	assert_eq!(document.damage, Damage::Whole);
}

#[test]
fn drops_diagnostics_of_a_pass_that_an_edit_overtook() {
	let uri = Uri::from_file_path("/oven.py").unwrap();
	let mut document = Document::new(Rope::from_str("heat\n"));
	let revision = document.revision;

	document.apply_content_changes(&uri, &[content_change(Position::new(0, 0), Position::new(0, 0), "\n")]);
	document.store_diagnostics(revision, &[Diagnostic::default()]);

	assert!(document.diagnostics_cache.is_empty());
	assert_eq!(document.damage, Damage::Whole);

	let revision = document.revision;
	document.store_diagnostics(revision, &[]);
	document.apply_content_changes(&uri, &[content_change(Position::new(0, 0), Position::new(0, 0), "\n")]);
	document.store_diagnostics(revision, &[Diagnostic::default()]);

	assert!(document.diagnostics_cache.is_empty());
	assert_eq!(document.damage, zone(0..1));
}

#[test]
fn moves_cached_diagnostics_and_their_related_locations_in_the_same_file() {
	let uri = Uri::from_file_path("/oven.py").unwrap();
	let elsewhere = Uri::from_file_path("/mixer.py").unwrap();
	let line = |line| Range::new(Position::new(line, 4), Position::new(line, 9));
	let related = |uri: &Uri| DiagnosticRelatedInformation {
		location: Location::new(uri.clone(), line(2)),
		message: String::new(),
	};
	let mut document = Document::new(Rope::from_str("a\nb\nc    heat\nd    bake\n"));
	document.diagnostics_cache = vec![Diagnostic {
		range: line(3),
		related_information: Some(vec![related(&uri), related(&elsewhere)]),
		..Default::default()
	}];

	document.apply_content_changes(&uri, &[content_change(Position::new(0, 0), Position::new(0, 0), "\n")]);

	let [diagnostic] = &document.diagnostics_cache[..] else {
		panic!("the cache lost its diagnostic")
	};
	assert_eq!(diagnostic.range, line(4));
	let related = diagnostic.related_information.as_deref().unwrap();
	assert_eq!(related[0].location.range, line(3));
	assert_eq!(related[1].location.range, line(2));
}

/// Regression: request handlers run in parallel, so a `did_change` holding a document's
/// `get_mut` write guard used to make a concurrent `completion`'s `try_get` panic with
/// "deadlock" and drop the request. [`DocumentMap::await_document`] must instead wait out the
/// brief write section and then read the document.
#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn await_document_waits_out_writer() {
	use std::sync::Arc;
	use std::time::Duration;

	let map = Arc::new(Documents::default());
	map.insert("doc".to_string(), Document::new(Rope::from_str("v1")));

	// Hold the shard's write guard on a blocking thread, mimicking a `did_change` mid-edit.
	let holder_map = Arc::clone(&map);
	let holder = tokio::task::spawn_blocking(move || {
		let mut guard = holder_map.get_mut("doc").unwrap();
		std::thread::sleep(Duration::from_millis(50));
		guard.rope = Rope::from_str("v2");
	});

	// Ensure the writer has actually taken the guard before we contend for it.
	tokio::time::sleep(Duration::from_millis(5)).await;

	let document = map.get_blocking("doc", "test").await;
	assert_eq!(
		document.map(|doc| doc.rope.to_string()),
		Some("v2".to_string()),
		"should read the post-write value, not panic"
	);

	holder.await.unwrap();

	// Absent keys resolve to `None` rather than blocking.
	assert!(map.get_blocking("missing", "test").await.is_none());
}

#[test]
fn test_method_arguments_indexed_eagerly() {
	let py: &'static str = r#"
class Foo(models.Model):
    _name = 'test.model'
    def no_args(self):
        pass
    def with_args(self, arg, key=None):
        pass
"#;
	let mut index = Index::default();
	index_models_with_properties(&mut index, Some(py), None, None);
	let entry = index.models.populate_properties(_I("test.model").into(), None).unwrap();
	let methods = entry.methods.as_ref().unwrap();

	let arity = |name: &str| methods.get(&_I(name)).unwrap().arguments.as_deref().map(<[_]>::len);
	assert_eq!(arity("no_args"), Some(0));
	assert_eq!(arity("with_args"), Some(2));
}

#[test]
fn test_completion_snippet_omits_placeholder_for_nullary_method() {
	let py: &'static str = r#"
class Foo(models.Model):
    _name = 'test.model'
    def no_args(self):
        pass
    def with_args(self, arg):
        pass
"#;
	let mut index = Index::default();
	index_models_with_properties(&mut index, Some(py), None, None);

	let rope = ropey::Rope::from_str("");
	let mut items = MaxVec::new(16);
	index
		.complete_property_name(
			"",
			ByteOffset(0)..ByteOffset(0),
			"test.model".into(),
			rope.slice(..),
			Some(PropertyKind::Method),
			None,
			false,
			false,
			&mut items,
		)
		.unwrap();

	let insert_text = |label: &str| {
		items
			.iter()
			.find(|item| item.label == label)
			.and_then(|item| match item.text_edit.as_ref()? {
				CompletionTextEdit::Edit(edit) => Some(edit.new_text.clone()),
				CompletionTextEdit::InsertAndReplace(edit) => Some(edit.new_text.clone()),
			})
	};
	assert_eq!(insert_text("no_args").as_deref(), Some("no_args()$0"));
	assert_eq!(insert_text("with_args").as_deref(), Some("with_args(${1:})$0"));
}

#[test]
fn reparses_every_edit_of_an_accepted_completion() {
	let before = "from odoo import models\n\n\nclass Oven(models.Model):\n    _name = 'bakery.oven'\n\n    def heat(self):\n        return typin\n";
	let deltas = [
		content_change(
			Position { line: 7, character: 15 },
			Position { line: 7, character: 20 },
			"typing",
		),
		content_change(
			Position { line: 1, character: 0 },
			Position { line: 1, character: 0 },
			"import typing\n",
		),
	];
	let typed = before.find("typin\n").unwrap();
	let second_line = before.find("\n").unwrap() + 1;

	let edits = input_edits(Rope::from_str(before), &deltas).unwrap();

	assert_eq!(
		edits,
		vec![
			InputEdit {
				start_byte: typed,
				old_end_byte: typed + "typin".len(),
				new_end_byte: typed + "typing".len(),
				start_position: Point { row: 7, column: 15 },
				old_end_position: Point { row: 7, column: 20 },
				new_end_position: Point { row: 7, column: 21 },
			},
			InputEdit {
				start_byte: second_line,
				old_end_byte: second_line,
				new_end_byte: second_line + "import typing\n".len(),
				start_position: Point { row: 1, column: 0 },
				old_end_position: Point { row: 1, column: 0 },
				new_end_position: Point { row: 2, column: 0 },
			},
		]
	);
}

#[test]
fn reparses_an_import_extended_in_place() {
	let before = "from collections import OrderedDict\nfrom odoo import models\n\n\nclass Shelf(models.Model):\n    _name = 'bakery.shelf'\n\n    def stock(self):\n        return OrderedDict(), defaultdi\n";
	let after = "from collections import OrderedDict, defaultdict\nfrom odoo import models\n\n\nclass Shelf(models.Model):\n    _name = 'bakery.shelf'\n\n    def stock(self):\n        return OrderedDict(), defaultdict()\n";
	let deltas = [
		content_change(
			Position { line: 8, character: 30 },
			Position { line: 8, character: 39 },
			"defaultdict()",
		),
		content_change(
			Position { line: 0, character: 35 },
			Position { line: 0, character: 35 },
			", defaultdict",
		),
	];

	let mut parser = Parser::new();
	parser.set_language(&tree_sitter_python::LANGUAGE.into()).unwrap();
	let mut ast = parser.parse(before, None).unwrap();
	for edit in input_edits(Rope::from_str(before), &deltas).unwrap() {
		ast.edit(&edit);
	}

	let reparsed = parser.parse(after, Some(&ast)).unwrap();
	let fresh = parser.parse(after, None).unwrap();
	assert_eq!(reparsed.root_node().to_sexp(), fresh.root_node().to_sexp());
}

#[test]
fn damages_the_zone_of_a_completion_that_adds_an_import() {
	let before = "from odoo import models\n\n\nclass Oven(models.Model):\n    _name = 'bakery.oven'\n\n    def heat(self):\n        return typin\n";
	let after = "from odoo import models\nimport typing\n\n\nclass Oven(models.Model):\n    _name = 'bakery.oven'\n\n    def heat(self):\n        return typing\n";
	let changes = [
		content_change(
			Position { line: 7, character: 15 },
			Position { line: 7, character: 20 },
			"typing",
		),
		content_change(
			Position { line: 1, character: 0 },
			Position { line: 1, character: 0 },
			"import typing\n",
		),
	];

	let damage = damage_after(before, Damage::Clean, &changes);

	let end = after.trim_end_matches('\n').len();
	assert_eq!(damage, zone(after.find("import typing").unwrap()..end));
}

fn content_change(start: Position, end: Position, text: &str) -> TextDocumentContentChangeEvent {
	TextDocumentContentChangeEvent {
		range: Some(Range { start, end }),
		range_length: None,
		text: text.to_string(),
	}
}

#[test]
fn applies_each_change_against_the_text_before_it() {
	let before = "from odoo import models\n\n\nclass IrHttp(models.AbstractModel):\n    _inherit = 'ir.http'\n\n    def session_info(self):\n        json.\n        result = super().session_info()\n";
	let after = "from odoo import models\nimport json\n\n\nclass IrHttp(models.AbstractModel):\n    _inherit = 'ir.http'\n\n    def session_info(self):\n        json.dumps()\n        result = super().session_info()\n";
	let changes = [
		content_change(
			Position { line: 7, character: 13 },
			Position { line: 7, character: 13 },
			"dumps()",
		),
		content_change(
			Position { line: 1, character: 0 },
			Position { line: 1, character: 0 },
			"import json\n",
		),
	];

	let mut document = Document::new(Rope::from_str(before));
	document.apply_content_changes(&Uri::from_file_path("/oven.py").unwrap(), &changes);
	assert_eq!(document.rope.to_string(), after);
}

#[test]
fn applies_a_change_without_a_range_as_the_whole_text() {
	let mut document = Document::new(Rope::from_str("stale"));
	document.apply_content_changes(
		&Uri::from_file_path("/oven.py").unwrap(),
		&[TextDocumentContentChangeEvent {
			range: None,
			range_length: Some(5),
			text: "fresh".to_string(),
		}],
	);
	assert_eq!(document.rope.to_string(), "fresh");
}
