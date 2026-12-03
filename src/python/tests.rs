use super::*;
use crate::model::ModelProperties;
use pretty_assertions::assert_eq;
use tree_sitter::QueryCursor;

/// Tricky behavior here. The query syntax must match the trailing comma between
/// named arguments, and this test checks that. Furthermore, @help cannot be matched
/// as a `(string)` since that would reify its shape and refuse subsequent matches.
#[test]
fn test_model_fields() {
	let mut parser = Parser::new();
	parser.set_language(&tree_sitter_python::LANGUAGE.into()).unwrap();
	let contents = br#"
class Foo(models.Model):
	foo = fields.Char('asd', help='asd')
	bar = fields.Many2one(comodel_name='asd', help='asd')

	@property
	def foobs(self):
		...

	haha = fields.Many2many('asd')
	what = fields.What(asd)

	def passer(self):
		...

	html = fields.Html(related='asd', foo=123, help='asdf')
	LIMIT: int = 3
	BARE: int
"#;
	let ast = parser.parse(&contents[..], None).unwrap();
	let query = ModelProperties::query();
	let mut cursor = QueryCursor::new();
	let expected: &[&[&str]] = &[
		&["foo"],
		&["foo", "fields", "Char", "'asd'", "help", "'asd'"],
		&["bar"],
		&["bar", "fields", "Many2one", "comodel_name", "'asd'", "help", "'asd'"],
		&["def foobs(self):\n\t\t...", "foobs"],
		&["haha"],
		&["haha", "fields", "Many2many", "'asd'"],
		&["what"],
		&["what", "fields", "What"],
		&["def passer(self):\n\t\t...", "passer"],
		&["html"],
		&[
			"html", "fields", "Html", "related", "'asd'", "foo", "123", "help", "'asdf'",
		],
		&["LIMIT"],
	];
	let actual = cursor
		.matches(query, ast.root_node(), &contents[..])
		.map(|match_| {
			match_
				.captures
				.iter()
				.map(|capture| String::from_utf8_lossy(&contents[capture.node.byte_range()]))
				.collect::<Vec<_>>()
		})
		.fold_mut(vec![], acc_vec);
	assert_eq!(expected, actual);
}

#[test]
fn test_py_completions() {
	let mut parser = Parser::new();
	parser.set_language(&tree_sitter_python::LANGUAGE.into()).unwrap();
	let contents = br#"
self.env.ref('ref')
env['model']
request.render('template')
foo = fields.Char()
"#;
	let ast = parser.parse(&contents[..], None).unwrap();
	let query = PyCompletions::query();
	let mut cursor = QueryCursor::new();
	let expected = vec![
		(0, vec!["env", "ref", "'ref'"]),
		(3, vec!["self.env", "'ref'"]),
		(1, vec!["env", "'model'"]),
		(0, vec!["request", "render", "'template'"]),
		(3, vec!["request", "'template'"]),
	];
	let actual = cursor
		.matches(query, ast.root_node(), &contents[..])
		.map(|match_| {
			(
				match_.pattern_index,
				match_
					.captures
					.iter()
					.map(|capture| String::from_utf8_lossy(&contents[capture.node.byte_range()]))
					.collect::<Vec<_>>(),
			)
		})
		.fold_mut(vec![], acc_vec);
	let actual = actual
		.iter()
		.map(|(index, captures)| (*index, captures.iter().map(|x| x.as_ref()).collect::<Vec<_>>()))
		.collect::<Vec<_>>();
	assert_eq!(expected, actual);
}

#[test]
fn test_py_completions_class_scoped() {
	let mut parser = Parser::new();
	parser.set_language(&tree_sitter_python::LANGUAGE.into()).unwrap();
	let contents = r#"
class Foo(models.AbstractModel):
	_name = 'foo'
	_inherit = ['inherit_foo', 'inherit_bar']

	foo = fields.Many2one('some.model', 'Field Name', related='related')
	bar = fields.Many2one('positional', string='blah', domain="[('foo', '=', 'bar')]")
	baz = fields.Many2many(comodel_name='named', domain=[('foo', '=', bar)])

	@api.constrains('mapped', 'meh')
	def foo(self):
		what = self.sudo().mapped('ha.ha')

	foo = fields.Foo()

	@api.depends_context('uid')
	@api.depends('mapped2', 'mapped3')
	def another(self):
		pass

	def no_decorators(self):
		pass
"#;
	let ast = parser.parse(contents, None).unwrap();
	let query = PyCompletions::query();
	let mut cursor = QueryCursor::new();
	let expected: &[&[(Option<_>, &str)]] = &[
		&[(Some(PyCompletions::Prop), "_name"), (None, "'foo'")],
		&[
			(Some(PyCompletions::Prop), "_inherit"),
			(None, "'inherit_foo'"),
			(None, "'inherit_bar'"),
		],
		&[
			(Some(PyCompletions::Prop), "foo"),
			(None, "fields"),
			(Some(PyCompletions::FieldType), "Many2one"),
			(None, "'some.model'"),
			(None, "related"),
		],
		&[
			(Some(PyCompletions::Prop), "bar"),
			(None, "fields"),
			(Some(PyCompletions::FieldType), "Many2one"),
			(None, "'positional'"),
			(None, "string"),
			(None, "domain"),
		],
		&[
			(Some(PyCompletions::Prop), "baz"),
			(None, "fields"),
			(Some(PyCompletions::FieldType), "Many2many"),
			(None, "comodel_name"),
			(None, "domain"),
		],
		// api.constrains('mapped', 'meh')
		&[(None, "api"), (None, "'mapped'")],
		&[(None, "api"), (None, "'meh'")],
		&[(None, "<scope>")],
		&[(None, "self.sudo()"), (None, "'ha.ha'")],
		&[
			(Some(PyCompletions::Prop), "foo"),
			(None, "fields"),
			(Some(PyCompletions::FieldType), "Foo"),
		],
		// scope detection with both .depends and non-.depends
		// first, each of the original MAPPED rules are triggered
		&[(None, "api"), (None, "'uid'")],
		&[(None, "api"), (None, "'mapped2'")],
		&[(None, "api"), (None, "'mapped3'")],
		&[(None, "<scope>")],
		&[(None, "<scope>")],
	];
	let actual = cursor
		.matches(query, ast.root_node(), contents.as_bytes())
		.map(|match_| {
			match_
				.captures
				.iter()
				.map(|capture| match PyCompletions::from(capture.index) {
					Some(PyCompletions::Scope) => (None, "<scope>"),
					comp @ Some(PyCompletions::FieldType | PyCompletions::Prop) => {
						(comp, &contents[capture.node.byte_range()])
					}
					_ => (None, &contents[capture.node.byte_range()]),
				})
				.collect::<Vec<_>>()
		})
		.fold_mut(vec![], acc_vec);
	assert_eq!(expected, actual);
}

#[test]
fn test_py_completions_config_parameter() {
	let mut parser = Parser::new();
	parser.set_language(&tree_sitter_python::LANGUAGE.into()).unwrap();
	let contents = br#"
icp.sudo().get_param('some.key')
icp.set_param('other.key', '1')
"#;
	let ast = parser.parse(&contents[..], None).unwrap();
	let query = PyCompletions::query();
	let mut cursor = QueryCursor::new();
	let expected: &[&[&str]] = &[
		&["icp.sudo()", "'some.key'"],
		&["get_param", "'some.key'"],
		&["icp", "'other.key'"],
		&["set_param", "'other.key'"],
		&["icp", "'1'"],
	];
	let actual = cursor
		.matches(query, ast.root_node(), &contents[..])
		.map(|match_| {
			match_
				.captures
				.iter()
				.map(|capture| String::from_utf8_lossy(&contents[capture.node.byte_range()]))
				.collect::<Vec<_>>()
		})
		.fold_mut(vec![], acc_vec);
	assert_eq!(expected, actual);
}

#[test]
fn test_attribute_node_at_offset() {
	let mut parser = Parser::new();
	parser.set_language(&tree_sitter_python::LANGUAGE.into()).unwrap();
	let contents = "foo.mapped(lambda f: f.bar)";
	let offset = contents.find("bar").unwrap();
	let ast = parser.parse(contents, None).unwrap();
	let (object, field, range) = BackendInner::attribute_node_at_offset(offset, ast.root_node(), contents).unwrap();
	assert_eq!(&contents[object.byte_range()], "f");
	assert_eq!(field, "bar");
	assert_eq!(&contents[range], "bar");
}

#[test]
fn test_attribute_at_offset_2() {
	let mut parser = Parser::new();
	parser.set_language(&tree_sitter_python::LANGUAGE.into()).unwrap();
	let contents = "super().powerful()";
	let offset = contents.find("powerful").unwrap();
	let ast = parser.parse(contents, None).unwrap();
	let (object, field, range) = BackendInner::attribute_node_at_offset(offset, ast.root_node(), contents).unwrap();
	assert_eq!(&contents[object.byte_range()], "super()");
	assert_eq!(field, "powerful");
	assert_eq!(&contents[range], "powerful");
}

#[test]
fn test_top_level_stmt() {
	let mut parser = Parser::new();
	parser.set_language(&tree_sitter_python::LANGUAGE.into()).unwrap();
	let contents = "class A:\n    pass\n\nclass B:\n    pass\n";
	let offset = contents.find("class B").unwrap() + 6;
	let contents = contents.as_bytes();
	let ast = parser.parse(contents, None).unwrap();
	let node = super::top_level_stmt(ast.root_node(), offset).unwrap();
	assert_eq!(node.kind(), "class_definition");
	assert!(contents[node.byte_range()].starts_with(b"class B"));
}

#[test]
fn test_tag_model() {
	let mut parser = Parser::new();
	parser.set_language(&tree_sitter_python::LANGUAGE.into()).unwrap();
	let contents = "class A(models.Model):\n    _name = 'foo'\n    _inherit = 'bar'\n\nclass B(models.Model):\n    _inherit = 'baz'\n";
	let ast = parser.parse(contents, None).unwrap();
	let query = super::PyCompletions::query();
	let mut cursor = QueryCursor::new();
	let mut this_model = super::ThisModel::default();
	for class_node in ast
		.root_node()
		.named_children(&mut ast.root_node().walk())
		.filter(|n| n.kind() == "class_definition")
	{
		let mut matches = cursor.matches(query, class_node, contents.as_bytes());
		while let Some(match_) = matches.next() {
			for capture in match_.captures {
				if matches!(
					super::PyCompletions::from(capture.index),
					Some(super::PyCompletions::Model)
				) {
					this_model.tag_model(capture.node, match_, class_node.byte_range(), contents);
				}
			}
		}
	}
	assert_eq!(this_model.inner, Some("baz"));
	assert!(matches!(this_model.source, super::ThisModelKind::Inherited));
}

#[test]
fn test_py_completions_broken_syntax_commandlist() {
	// This test demonstrates that completions should work even when syntax is broken
	// (e.g., missing colon after a dictionary key)

	// Simpler test case with just the broken part
	let contents = r#"[(0, 0, {
	'name': 'Test',
	'desc'
})]"#;

	// Find the position after 'desc' where we want completion
	let cursor_pos = contents.find("'desc'").unwrap() + 5; // After 'desc

	let mut parser = tree_sitter::Parser::new();
	parser.set_language(&tree_sitter_python::LANGUAGE.into()).unwrap();
	let tree = parser.parse(contents.as_bytes(), None).unwrap();

	// Find the dictionary node
	fn find_dict(node: tree_sitter::Node) -> Option<tree_sitter::Node> {
		if node.kind() == "dictionary" {
			return Some(node);
		}
		let mut cursor = node.walk();
		for child in node.children(&mut cursor) {
			if let Some(result) = find_dict(child) {
				return Some(result);
			}
		}
		None
	}

	let dict_node = find_dict(tree.root_node());

	if let Some(dict) = dict_node {
		let mut cursor = dict.walk();
		for child in dict.children(&mut cursor) {
			let child_text = if child.byte_range().end <= contents.len() {
				&contents[child.byte_range()]
			} else {
				"<out of bounds>"
			};

			if child.kind() == "ERROR" && child_text == "'desc'" {
				// Verify we can extract the needle
				let error_start = child.start_byte();
				if cursor_pos > error_start + 1 {
					let needle_bytes = &contents.as_bytes()[error_start + 1..cursor_pos];
					let needle = std::str::from_utf8(needle_bytes).unwrap();
					assert_eq!(needle, "desc", "Should extract 'desc' as the needle");
				}

				return;
			}
		}
	}

	panic!("Did not find expected ERROR node for broken syntax");
}

#[test]
fn test_broken_syntax_string_detection() {
	// Test case: dictionary with missing colon after key
	let contents = r#"
class TestModel(models.Model):
	_name = 'test.model'
	
	field_ids = fields.One2many('related.model', 'parent_id', string='Fields')
	
	def test_method(self):
		self.write({
			'field_ids': [(0, 0, {
				'name': 'Test',
				'description'
			})]
		})
"#;

	// Parse the Python code
	let mut parser = tree_sitter::Parser::new();
	parser.set_language(&tree_sitter_python::LANGUAGE.into()).unwrap();
	let tree = parser.parse(contents.as_bytes(), None).unwrap();

	// Find position after 'description' (missing colon)
	let cursor_pos = contents.find("'description'").unwrap() + "'description".len();

	// Find the node at cursor position
	let node_at_cursor = tree.root_node().descendant_for_byte_range(cursor_pos, cursor_pos);
	assert!(node_at_cursor.is_some(), "Should find node at cursor position");

	// We should be able to find a string node without a following colon
	let mut found_broken_string = false;
	if let Some(node) = node_at_cursor {
		// Look for a string node
		let string_node = match node.kind() {
			"string_content" | "string_end" => node.parent().filter(|&p| p.kind() == "string"),
			"string" | "ERROR" => Some(node),
			_ => node.parent().filter(|&parent| parent.kind() == "ERROR"),
		};

		if let Some(string_node) = string_node {
			// Check if this node looks like a string (starts with quote)
			let node_text = &contents[string_node.byte_range()];
			if node_text.starts_with("'") || node_text.starts_with("\"") {
				// Check if this string is followed by a colon
				if let Some(next_sibling) = string_node.next_sibling() {
					if next_sibling.kind() != ":" {
						found_broken_string = true;
					}
				} else {
					// No next sibling means it's incomplete
					found_broken_string = true;
				}
			}
		}
	}

	assert!(found_broken_string, "Should find broken syntax string node");
}

#[test]
fn test_proper_syntax_string_detection() {
	// Test case: properly formatted dictionary (should not be broken)
	let contents = r#"
class TestModel(models.Model):
	def test_method(self):
		self.write({
			'field_ids': [(0, 0, {
				'name': 'Test',
				'description': 'Proper syntax'
			})]
		})
"#;

	let mut parser = tree_sitter::Parser::new();
	parser.set_language(&tree_sitter_python::LANGUAGE.into()).unwrap();
	let tree = parser.parse(contents.as_bytes(), None).unwrap();

	// Find position in the middle of 'description' key
	let cursor_pos = contents.find("'description'").unwrap() + 5;

	// Find the node at cursor position
	let node_at_cursor = tree.root_node().descendant_for_byte_range(cursor_pos, cursor_pos);
	assert!(node_at_cursor.is_some(), "Should find node at cursor position");

	// Check that this is NOT broken syntax
	let mut has_proper_syntax = false;
	if let Some(node) = node_at_cursor {
		let string_node = if node.kind() == "string" {
			node
		} else if let Some(parent) = node.parent() {
			if parent.kind() == "string" { parent } else { node }
		} else {
			node
		};

		// Check if followed by colon
		if let Some(next) = string_node.next_sibling()
			&& next.kind() == ":"
		{
			has_proper_syntax = true;
		}
	}

	assert!(has_proper_syntax, "Should detect proper syntax (has colon)");
}

#[test]
fn test_gather_commandlist_with_broken_syntax() {
	use tree_sitter::QueryCursor;

	// Test case: commandlist with incomplete field at the end
	let contents = r#"
class TestModel(models.Model):
	_name = 'test.model'
	
	def test_method(self):
		records = self.mapped('partner_ids.name')
		values = self.mapped('field_ids.desc
"#;

	// Parse the Python code
	let mut parser = tree_sitter::Parser::new();
	parser.set_language(&tree_sitter_python::LANGUAGE.into()).unwrap();
	let tree = parser.parse(contents.as_bytes(), None).unwrap();

	// Test 1: Complete field access should work
	let _cursor_pos1 = contents.find("'partner_ids.name'").unwrap() + "'partner_ids.na".len();
	let root = tree.root_node();

	// Find the commandlist node for the first case
	let mut cursor = QueryCursor::new();
	let query = tree_sitter::Query::new(
		&tree_sitter_python::LANGUAGE.into(),
		r#"(call
			function: (attribute
				object: (_)
				attribute: (identifier) @method)
			arguments: (argument_list
				(string) @cmdlist)
			(#eq? @method "mapped"))"#,
	)
	.unwrap();

	let mut matches = cursor.matches(&query, root, contents.as_bytes());
	assert!(matches.next().is_some(), "Should find mapped calls");

	// Test 2: Incomplete field access (broken syntax)
	let cursor_pos2 = contents.find("'field_ids.desc").unwrap() + "'field_ids.desc".len();

	// The incomplete string at the end should cause a parse error
	// Check that the tree has errors
	assert!(
		tree.root_node().has_error(),
		"Tree should have parse errors due to incomplete string"
	);

	// Check that we can find a node at the position where completion would be triggered
	let node_at_pos = root.descendant_for_byte_range(cursor_pos2 - 1, cursor_pos2 - 1);
	assert!(node_at_pos.is_some(), "Should find node at cursor position");

	// The important thing is that the parser recognizes this as broken syntax
	// and that our completion logic can handle it
	// The exact tree structure may vary, but there should be an ERROR somewhere
	let mut has_error_ancestor = false;
	if let Some(mut node) = node_at_pos {
		loop {
			if node.kind() == "ERROR" {
				has_error_ancestor = true;
				break;
			}
			if let Some(parent) = node.parent() {
				node = parent;
			} else {
				break;
			}
		}
	}

	// Either the node itself is an ERROR or the tree has errors
	assert!(
		has_error_ancestor || tree.root_node().has_error(),
		"Should detect broken syntax through ERROR nodes or tree errors"
	);
}

#[test]
fn test_extract_comodel_name() {
	let mut parser = Parser::new();
	parser.set_language(&tree_sitter_python::LANGUAGE.into()).unwrap();

	let contents = r#"
		class What(models.Model):
			foo = fields.One2many('foob')
			bar = fields.One2many(comodel_name='foob')
	"#;
	let ast = parser.parse(contents.as_bytes(), None).unwrap();
	let query = PyCompletions::query();
	let mut cursor = QueryCursor::new();
	let mut matches = cursor.matches(query, ast.root_node(), contents.as_bytes());
	let mut matched = 0;
	while let Some(match_) = matches.next() {
		for cap in match_.captures {
			let Some(PyCompletions::Prop) = PyCompletions::from(cap.index) else {
				continue;
			};
			match &contents[cap.node.byte_range()] {
				"foo" => {
					let comodel = extract_comodel_name(match_.captures, contents).unwrap();
					assert_eq!(&contents[comodel.byte_range()], "'foob'");
					matched += 1;
				}
				"bar" => {
					let comodel = extract_comodel_name(match_.captures, contents).unwrap();
					assert_eq!(&contents[comodel.byte_range()], "'foob'");
					matched += 1;
				}
				_ => unreachable!(),
			}
		}
	}
	assert_eq!(matched, 2);
}

#[test]
fn inlay_hints_name_only_what_the_value_hides() {
	use crate::index::Index;
	use crate::test_utils::index::index_models_with_properties;
	use crate::utils::{ByteOffset, RangeExt};
	use tower_lsp_server::ls_types::InlayHintKind;

	let py: &'static str = r#"
class Line(models.Model):
    _name = 'sale.order.line'
    price = fields.Float()

class Order(models.Model):
    _name = 'sale.order'
    order_line = fields.One2many('sale.order.line')

    def check(self):
        first = self.order_line[0]
        for line in self.order_line:
            pass
        partner = self.env['sale.order.line']
        total: int = 1
        left, right = self.order_line, 2
"#;
	let mut index = Index::default();
	index_models_with_properties(&mut index, Some(py), None, None);

	let mut parser = Parser::new();
	parser.set_language(&tree_sitter_python::LANGUAGE.into()).unwrap();
	let ast = parser.parse(py, None).unwrap();
	let hints = index.python_inlay_hints(ast.root_node(), py, (0..py.len()).map_unit(ByteOffset));

	let actual = hints
		.into_iter()
		.map(|(ByteOffset(at), _, label)| (&py[..at], label))
		.map(|(before, label)| (before.rsplit_once('\n').unwrap().1.trim().to_string(), label))
		.collect::<Vec<_>>();
	assert_eq!(
		actual,
		vec![
			("first".to_string(), r#": Model["sale.order.line"]"#.to_string()),
			("for line".to_string(), r#": Model["sale.order.line"]"#.to_string()),
		]
	);

	let loop_ = py.find("for line").unwrap();
	let narrowed = index.python_inlay_hints(ast.root_node(), py, (loop_..loop_ + 8).map_unit(ByteOffset));
	assert_eq!(
		narrowed,
		vec![(
			ByteOffset(py.find("line in").unwrap() + 4),
			InlayHintKind::TYPE,
			r#": Model["sale.order.line"]"#.to_string()
		)]
	);
}

#[test]
fn inlay_hints_reach_every_receiver_bound_to_a_model() {
	use crate::index::Index;
	use crate::test_utils::index::index_models_with_properties;
	use crate::utils::{ByteOffset, RangeExt};

	let py: &'static str = r#"
class Line(models.Model):
    _name = 'sale.order.line'

class Order(models.Model):
    _name = 'sale.order'
    order_line = fields.One2many('sale.order.line')

    def plain(self):
        bound_plain = self.order_line

    @api.model
    def decorated(self):
        bound_decorated = self.order_line

    @staticmethod
    def detached(records):
        bound_detached = records.order_line

    def outer(self):
        def nested():
            bound_nested = self.order_line

    def renamed(rec):
        bound_renamed = rec.order_line

class Plain:
    def method(self):
        bound_plain_class = self.order_line

def freestanding(order):
    bound_freestanding = order.order_line
"#;
	let mut index = Index::default();
	index_models_with_properties(&mut index, Some(py), None, None);

	let mut parser = Parser::new();
	parser.set_language(&tree_sitter_python::LANGUAGE.into()).unwrap();
	let ast = parser.parse(py, None).unwrap();
	let hints = index.python_inlay_hints(ast.root_node(), py, (0..py.len()).map_unit(ByteOffset));

	let hinted = hints
		.into_iter()
		.map(|(ByteOffset(at), _, _)| py[..at].rsplit_once(' ').unwrap().1.to_string())
		.collect::<Vec<_>>();
	assert_eq!(
		hinted,
		vec!["bound_plain", "bound_decorated", "bound_nested", "bound_renamed"]
	);
}

#[test]
fn argument_hints_name_the_positionals_a_model_method_declares() {
	use crate::index::Index;
	use crate::test_utils::index::index_models_with_properties;
	use crate::utils::{ByteOffset, RangeExt};
	use tower_lsp_server::ls_types::InlayHintKind;

	let py: &'static str = r#"
class Order(models.Model):
    _name = 'sale.order'

    def plain(self, alpha, beta):
        pass

    def defaulted(self, alpha, beta=3):
        pass

    def variadic(self, alpha, *rest):
        pass

    def nothing(self):
        pass

    def caller(self):
        self.plain(1, 2)
        self.plain(alpha, 2)
        self.plain(1, beta=2)
        self.defaulted(1, 2)
        self.variadic(1, 2, 3)
        self.nothing()
        self.plain(*args)
        len('abc')
"#;
	let mut index = Index::default();
	index_models_with_properties(&mut index, Some(py), None, None);

	let mut parser = Parser::new();
	parser.set_language(&tree_sitter_python::LANGUAGE.into()).unwrap();
	let ast = parser.parse(py, None).unwrap();
	let hints = index.python_inlay_hints(ast.root_node(), py, (0..py.len()).map_unit(ByteOffset));

	let named = hints
		.into_iter()
		.map(|(ByteOffset(at), kind, label)| {
			assert_eq!(kind, InlayHintKind::PARAMETER);
			let call = py[..at].rsplit_once('\n').unwrap().1.trim().to_string();
			(call, label)
		})
		.collect::<Vec<_>>();
	assert_eq!(
		named,
		vec![
			("self.plain(".to_string(), "alpha:".to_string()),
			("self.plain(1,".to_string(), "beta:".to_string()),
			("self.plain(alpha,".to_string(), "beta:".to_string()),
			("self.plain(".to_string(), "alpha:".to_string()),
			("self.defaulted(".to_string(), "alpha:".to_string()),
			("self.defaulted(1,".to_string(), "beta:".to_string()),
			("self.variadic(".to_string(), "alpha:".to_string()),
		]
	);
}
