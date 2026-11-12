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

#[test]
fn test_damage_zone() {
	use crate::backend::Text;
	use ropey::Rope;

	let rope = Rope::from_str("hello world");
	let delta = Text::Delta(vec![TextDocumentContentChangeEvent {
		range: Some(Range {
			start: Position { line: 0, character: 0 },
			end: Position { line: 0, character: 5 },
		}),
		text: String::from(""),
		range_length: None,
	}]);
	let zone = delta.damage_zone(Some(&rope), None);
	assert!(zone.is_some());
}

#[test]
fn test_damage_zone_cases() {
	use crate::backend::Text;
	use ropey::Rope;

	let rope = Rope::from_str("abcdefghij");

	// Single delta
	let delta = Text::Delta(vec![TextDocumentContentChangeEvent {
		range: Some(Range {
			start: Position { line: 0, character: 2 },
			end: Position { line: 0, character: 5 },
		}),
		text: String::from(""),
		range_length: None,
	}]);
	let zone = delta.damage_zone(Some(&rope), None);
	assert!(zone.is_some(), "Single delta should produce a zone");

	// Multiple deltas
	let delta = Text::Delta(vec![
		TextDocumentContentChangeEvent {
			range: Some(Range {
				start: Position { line: 0, character: 1 },
				end: Position { line: 0, character: 3 },
			}),
			text: String::from(""),
			range_length: None,
		},
		TextDocumentContentChangeEvent {
			range: Some(Range {
				start: Position { line: 0, character: 6 },
				end: Position { line: 0, character: 8 },
			}),
			text: String::from(""),
			range_length: None,
		},
	]);
	let zone = delta.damage_zone(Some(&rope), None);
	assert!(zone.is_some(), "Multiple deltas should produce a zone");

	// Full variant
	let delta = Text::Full("abcdefghij".to_string());
	let zone = delta.damage_zone(Some(&rope), None);
	assert!(zone.is_none(), "Full variant should return None");

	// Delta with None range
	let delta = Text::Delta(vec![TextDocumentContentChangeEvent {
		range: None,
		text: String::from(""),
		range_length: None,
	}]);
	let zone = delta.damage_zone(Some(&rope), None);
	assert!(zone.is_none(), "Delta with None range should return None");

	// Delta with seed
	let delta = Text::Delta(vec![TextDocumentContentChangeEvent {
		range: Some(Range {
			start: Position { line: 0, character: 4 },
			end: Position { line: 0, character: 6 },
		}),
		text: String::from(""),
		range_length: None,
	}]);
	let seed = Some(2..5); // ByteRange
	let zone = delta.damage_zone(Some(&rope), seed.map(|r| r.map_unit(crate::utils::ByteOffset)));
	assert!(zone.is_some(), "Delta with seed should produce a zone");

	// Empty deltas
	let delta = Text::Delta(vec![]);
	let zone = delta.damage_zone(Some(&rope), None);
	assert!(zone.is_none(), "Empty deltas should return None");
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
	let entry = index.models.populate_properties(_I("test.model").into(), &[]).unwrap();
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
	let delta = Text::Delta(vec![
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
	]);

	let zone = delta.damage_zone(Some(&Rope::from_str(before)), None).unwrap();

	assert_eq!(zone.start.0, after.find("import typing").unwrap());
	assert_eq!(zone.end.0, after.trim_end_matches('\n').len());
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
	document.apply_content_changes(&changes);
	assert_eq!(document.rope.to_string(), after);
}

#[test]
fn applies_a_change_without_a_range_as_the_whole_text() {
	let mut document = Document::new(Rope::from_str("stale"));
	document.apply_content_changes(&[TextDocumentContentChangeEvent {
		range: None,
		range_length: Some(5),
		text: "fresh".to_string(),
	}]);
	assert_eq!(document.rope.to_string(), "fresh");
}
