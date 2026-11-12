use core::ops::Range;

use tree_sitter::Node;

use super::imports::{ImportSite, import_site_at_offset, importable_name_at_offset};
use crate::backend::BackendInner;

/// What the cursor asks for, decided from the tree and the text alone.
pub(crate) enum CursorSite<'out> {
	/// `import os.pa^`, `from itertools import ch^`
	Import {
		site: ImportSite<'out>,
		needle: &'out str,
		replaced: Range<usize>,
		alias: Option<Node<'out>>,
	},
	/// `os.path.jo^`, `collections.abc.^`, `super().powerful^`
	Attribute {
		receiver: Node<'out>,
		member: &'out str,
		replaced: Range<usize>,
	},
	/// `sorted(^)`, `sorted(rev^)`
	Call {
		callee: Node<'out>,
		needle: &'out str,
		replaced: Range<usize>,
	},
	/// `cha^in`
	Name {
		name: Node<'out>,
		needle: Option<&'out str>,
	},
}

impl CursorSite<'_> {
	pub(crate) fn is_unaliased_import(&self) -> bool {
		matches!(self, CursorSite::Import { alias: None, .. })
	}
}

pub(crate) fn cursor_site_at_offset<'out>(
	offset: usize,
	root: Node<'out>,
	contents: &'out str,
) -> Option<CursorSite<'out>> {
	if let Some((site, needle, replaced, alias)) = import_site_at_offset(offset, root, contents) {
		return Some(CursorSite::Import {
			site,
			needle,
			replaced,
			alias,
		});
	}
	if let Some((callee, needle, replaced)) = call_site_at_offset(offset, root, contents) {
		return Some(CursorSite::Call {
			callee,
			needle,
			replaced,
		});
	}
	if let Some((receiver, member, replaced)) = BackendInner::attribute_node_at_offset(offset, root, contents) {
		return Some(CursorSite::Attribute {
			receiver,
			member,
			replaced,
		});
	}
	let name = importable_name_at_offset(offset, root)?;
	Some(CursorSite::Name {
		name,
		needle: contents
			.get(name.start_byte()..offset)
			.filter(|typed| !typed.is_empty()),
	})
}

fn opens_an_argument(offset: usize, contents: &str) -> bool {
	matches!(
		contents[..offset].trim_end_matches([' ', '\t', '\n']).as_bytes().last(),
		Some(b'(' | b',')
	)
}

fn argument_name_at<'out>(offset: usize, root: Node<'out>, contents: &str) -> Option<Node<'out>> {
	let name = root.named_descendant_for_byte_range(offset.checked_sub(1)?, offset - 1)?;
	let inside_name = name.kind() == "identifier" && name.start_byte() < offset && name.end_byte() >= offset;
	(inside_name && !contents[name.end_byte()..].starts_with('.')).then_some(name)
}

fn call_site_at_offset<'out>(
	offset: usize,
	root: Node<'out>,
	contents: &'out str,
) -> Option<(Node<'out>, &'out str, Range<usize>)> {
	let (arguments, name_range) = match argument_name_at(offset, root, contents) {
		Some(name) => (name.parent()?, name.byte_range()),
		None if opens_an_argument(offset, contents) => {
			(root.named_descendant_for_byte_range(offset, offset)?, offset..offset)
		}
		None => return None,
	};
	if arguments.kind() != "argument_list" {
		return None;
	}
	let callee = arguments
		.parent()
		.filter(|call| call.kind() == "call")?
		.child_by_field_name("function")?;
	Some((callee, contents.get(name_range.start..offset)?, name_range))
}

#[cfg(test)]
mod tests {
	use super::super::dotted_name;
	use super::*;
	use pretty_assertions::assert_eq;
	use tree_sitter::Parser;

	type Shape = (&'static str, String, String, String);

	fn site_at_caret(source: &str) -> Option<Shape> {
		let offset = source.find('^').expect("the cursor is written as ^");
		let source = format!("{}{}", &source[..offset], &source[offset + 1..]);
		let mut parser = Parser::new();
		parser.set_language(&tree_sitter_python::LANGUAGE.into()).unwrap();
		let ast = parser.parse(source.as_bytes(), None).unwrap();
		let replaced = |range: Range<usize>| source[range].to_string();
		Some(match cursor_site_at_offset(offset, ast.root_node(), &source)? {
			CursorSite::Import {
				site,
				needle,
				replaced: at,
				alias,
			} => {
				let module = match site {
					ImportSite::Module => String::new(),
					ImportSite::Member(module) => module.to_string(),
				};
				let kind = if alias.is_some() { "alias" } else { "import" };
				(kind, module, needle.to_string(), replaced(at))
			}
			CursorSite::Attribute {
				receiver,
				member,
				replaced: at,
			} => (
				"attribute",
				dotted_name(receiver, &source).unwrap_or_default().to_string(),
				member.to_string(),
				replaced(at),
			),
			CursorSite::Call {
				callee,
				needle,
				replaced: at,
			} => (
				"call",
				source[callee.byte_range()].to_string(),
				needle.to_string(),
				replaced(at),
			),
			CursorSite::Name { name, needle } => (
				if needle.is_some() { "name" } else { "before" },
				String::new(),
				needle.unwrap_or_default().to_string(),
				replaced(name.byte_range()),
			),
		})
	}

	fn receiver_of(source: &str) -> Option<String> {
		let offset = source.find('^').expect("the cursor is written as ^");
		let source = format!("{}{}", &source[..offset], &source[offset + 1..]);
		let mut parser = Parser::new();
		parser.set_language(&tree_sitter_python::LANGUAGE.into()).unwrap();
		let ast = parser.parse(source.as_bytes(), None).unwrap();
		match cursor_site_at_offset(offset, ast.root_node(), &source)? {
			CursorSite::Attribute { receiver, .. } => Some(source[receiver.byte_range()].to_string()),
			CursorSite::Call { .. } | CursorSite::Import { .. } | CursorSite::Name { .. } => None,
		}
	}

	fn expected_import_site(module: &str, needle: &str, replaced: &str) -> Option<Shape> {
		Some(("import", module.to_string(), needle.to_string(), replaced.to_string()))
	}

	fn expected_alias_site(module: &str, needle: &str, replaced: &str) -> Option<Shape> {
		Some(("alias", module.to_string(), needle.to_string(), replaced.to_string()))
	}

	fn expected_attribute_site(path: &str, member: &str, replaced: &str) -> Option<Shape> {
		Some(("attribute", path.to_string(), member.to_string(), replaced.to_string()))
	}

	fn expected_call_site(callee: &str, needle: &str, replaced: &str) -> Option<Shape> {
		Some(("call", callee.to_string(), needle.to_string(), replaced.to_string()))
	}

	fn expected_name_site(needle: &str, replaced: &str) -> Option<Shape> {
		Some(("name", String::new(), needle.to_string(), replaced.to_string()))
	}

	fn expected_before_name_site(replaced: &str) -> Option<Shape> {
		Some(("before", String::new(), String::new(), replaced.to_string()))
	}

	#[test]
	fn reads_an_import_statement() {
		assert_eq!(site_at_caret("import ^"), expected_import_site("", "", ""));
		assert_eq!(
			site_at_caret("import os.pa^"),
			expected_import_site("", "os.pa", "os.pa")
		);
		assert_eq!(
			site_at_caret("import os.pa^th"),
			expected_import_site("", "os.pa", "os.path")
		);
		assert_eq!(
			site_at_caret("from itertools import ch^"),
			expected_import_site("itertools", "ch", "ch")
		);
		assert_eq!(site_at_caret("from . import ^"), expected_import_site(".", "", ""));
		assert_eq!(site_at_caret("from itertools imp^"), expected_name_site("imp", "imp"));
	}

	#[test]
	fn reads_the_name_an_import_binds() {
		assert_eq!(
			site_at_caret("import datetime as clo^ck"),
			expected_alias_site("", "clo", "clock")
		);
		assert_eq!(
			site_at_caret("import datetime as clock^"),
			expected_alias_site("", "clock", "clock")
		);
		assert_eq!(
			site_at_caret("from os.path import join as her^e"),
			expected_alias_site("os.path", "her", "here")
		);
		assert_eq!(site_at_caret("import datetime as ^"), None);
		assert_eq!(
			site_at_caret("import datetime^ as clock"),
			expected_import_site("", "datetime", "datetime")
		);
	}

	#[test]
	fn reads_a_member_after_a_trailing_comma() {
		assert_eq!(
			site_at_caret("from os.path import sep, ^"),
			expected_import_site("os.path", "", "")
		);
		assert_eq!(
			site_at_caret("from os.path import sep, j^"),
			expected_import_site("os.path", "j", "j")
		);
		assert_eq!(
			site_at_caret("from os.path import sep, ^\nimport abc\n"),
			expected_import_site("os.path", "", "")
		);
		assert_eq!(
			site_at_caret("from os.path import sep, join as here, ^\nfrom os import sep\n"),
			expected_import_site("os.path", "", "")
		);
	}

	#[test]
	fn reads_a_bare_name() {
		assert_eq!(site_at_caret("x = \"import cha^\""), None);
		assert_eq!(site_at_caret("# import cha^"), None);
		assert_eq!(site_at_caret("cha^"), expected_name_site("cha", "cha"));
		assert_eq!(site_at_caret("cha^in"), expected_name_site("cha", "chain"));
		assert_eq!(site_at_caret("^chain"), expected_before_name_site("chain"));
	}

	#[test]
	fn reads_a_dotted_receiver() {
		assert_eq!(
			site_at_caret("os.path.jo^"),
			expected_attribute_site("os.path", "jo", "jo")
		);
		assert_eq!(
			site_at_caret("collections.abc.Iter^"),
			expected_attribute_site("collections.abc", "Iter", "Iter")
		);
		assert_eq!(
			site_at_caret("a.b.c.d.e^"),
			expected_attribute_site("a.b.c.d", "e", "e")
		);
	}

	#[test]
	fn reads_a_trailing_dot() {
		assert_eq!(site_at_caret("os.^"), expected_attribute_site("os", "", ""));
		assert_eq!(
			site_at_caret("collections.abc.^"),
			expected_attribute_site("collections.abc", "", "")
		);
		assert_eq!(site_at_caret("self.env.^"), expected_attribute_site("self.env", "", ""));
		assert_eq!(site_at_caret("os.^\nx = 1\n"), expected_attribute_site("os", "", ""));
	}

	#[test]
	fn reads_a_member_the_cursor_sits_inside() {
		assert_eq!(site_at_caret("os.pa^th"), expected_attribute_site("os", "path", "path"));
		assert_eq!(site_at_caret("os.path^"), expected_attribute_site("os", "path", "path"));
		assert_eq!(site_at_caret("o^s.path"), expected_name_site("o", "os"));
	}

	#[test]
	fn holds_its_peace_when_the_receiver_is_not_a_name() {
		assert_eq!(
			site_at_caret("super().powerful^"),
			expected_attribute_site("", "powerful", "powerful")
		);
		assert_eq!(
			site_at_caret("foo.mapped(lambda f: f.b^ar)"),
			expected_attribute_site("f", "bar", "bar")
		);
		assert_eq!(site_at_caret("f(x).y^"), expected_attribute_site("", "y", "y"));
	}

	#[test]
	fn reads_a_receiver_the_file_shadows_or_never_imported() {
		assert_eq!(
			site_at_caret("import numpy as np\nnp.arr^\n"),
			expected_attribute_site("np", "arr", "arr")
		);
		assert_eq!(
			site_at_caret("os = 1\nos.pa^\n"),
			expected_attribute_site("os", "pa", "pa")
		);
		assert_eq!(
			site_at_caret("itertools.ch^"),
			expected_attribute_site("itertools", "ch", "ch")
		);
	}

	#[test]
	fn reads_a_name_inside_a_broken_statement() {
		assert_eq!(site_at_caret("x = (os^"), expected_name_site("os", "os"));
		assert_eq!(site_at_caret("class Oven(^"), None);
		assert_eq!(site_at_caret("def heat(self, ^"), None);
		assert_eq!(site_at_caret("x = (os.^"), expected_attribute_site("os", "", ""));
	}

	#[test]
	fn reads_a_receiver_without_a_name() {
		let in_a_method = |receiver| receiver_of(&format!("class Oven:\n    def heat(self):\n        {receiver}\n"));

		assert_eq!(in_a_method("''.^").as_deref(), Some("''"));
		assert_eq!(in_a_method("[].^").as_deref(), Some("[]"));
		assert_eq!(in_a_method("{}.^").as_deref(), Some("{}"));
		assert_eq!(in_a_method("().^").as_deref(), Some("()"));
		assert_eq!(in_a_method("'ab'.^").as_deref(), Some("'ab'"));
		assert_eq!(in_a_method("self.sudo().^").as_deref(), Some("self.sudo()"));
		assert_eq!(
			in_a_method("self.env['bakery.bread'].^").as_deref(),
			Some("self.env['bakery.bread']"),
			"the string it subscripts is not the receiver"
		);
		assert_eq!(in_a_method("self.^").as_deref(), Some("self"));
		assert_eq!(
			receiver_of(
				"class Oven:\n    def heat(self):\n        self.env[\n            'bakery.bread'\n        ].^\n"
			),
			None,
			"a receiver tree-sitter reads across lines is no receiver"
		);
	}

	#[test]
	fn reads_the_same_site_from_any_ancestor() {
		assert_eq!(
			site_at_caret("def brew():\n    os.pa^\n"),
			expected_attribute_site("os", "pa", "pa")
		);
		assert_eq!(
			site_at_caret("class Oven:\n    def heat(self):\n        return os.pa^\n"),
			expected_attribute_site("os", "pa", "pa")
		);
	}

	#[test]
	fn reads_a_named_argument() {
		assert_eq!(site_at_caret("sorted(^)"), expected_call_site("sorted", "", ""));
		assert_eq!(
			site_at_caret("class A:\n    def f(self):\n        ordered = sorted(^)\n"),
			expected_call_site("sorted", "", "")
		);
		assert_eq!(site_at_caret("sorted(items, ^)"), expected_call_site("sorted", "", ""));
		assert_eq!(
			site_at_caret("sorted(rev^)"),
			expected_call_site("sorted", "rev", "rev")
		);
		assert_eq!(
			site_at_caret("sorted(rev^erse)"),
			expected_call_site("sorted", "rev", "reverse")
		);
		assert_eq!(site_at_caret("sorted(items[^])"), None);
		assert_eq!(site_at_caret("class Foo(^): pass"), None);
		assert_eq!(
			site_at_caret("class Foo(Ba^se): pass"),
			expected_name_site("Ba", "Base")
		);
	}
}
