use core::ops::Range;

use tree_sitter::Node;

use super::dotted_name;
use super::imports::{ImportSite, import_site_at_offset, importable_name_at_offset};
use crate::backend::Backend;

/// What the cursor asks for, decided from the tree and the text alone.
pub(crate) enum CursorSite<'out> {
	/// `import os.pa^`, `from itertools import ch^`
	Import {
		site: ImportSite<'out>,
		needle: &'out str,
		replaced: Range<usize>,
	},
	/// `os.path.jo^`, `collections.abc.^`, `super().powerful^`
	Attribute {
		receiver: Node<'out>,
		/// The receiver when it spells out a name, e.g. `collections.abc`.
		path: Option<&'out str>,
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
	Name { needle: &'out str, replaced: Range<usize> },
}

pub(crate) fn site_at_offset<'out>(offset: usize, root: Node<'out>, contents: &'out str) -> Option<CursorSite<'out>> {
	if let Some((site, needle, replaced)) = import_site_at_offset(offset, root, contents) {
		return Some(CursorSite::Import { site, needle, replaced });
	}
	if let Some((callee, needle, replaced)) = call_site_at_offset(offset, root, contents) {
		return Some(CursorSite::Call {
			callee,
			needle,
			replaced,
		});
	}
	if let Some((receiver, member, replaced)) = Backend::attribute_node_at_offset(offset, root, contents) {
		return Some(CursorSite::Attribute {
			receiver,
			path: dotted_name(receiver, contents),
			member,
			replaced,
		});
	}
	let node = importable_name_at_offset(offset, root)?;
	Some(CursorSite::Name {
		needle: contents.get(node.start_byte()..offset)?,
		replaced: node.byte_range(),
	})
}

fn opens_an_argument(offset: usize, contents: &str) -> bool {
	matches!(
		contents[..offset].trim_end_matches([' ', '\t', '\n']).as_bytes().last(),
		Some(b'(' | b',')
	)
}

fn spelled_argument<'out>(offset: usize, root: Node<'out>, contents: &str) -> Option<Node<'out>> {
	let name = root.named_descendant_for_byte_range(offset.checked_sub(1)?, offset - 1)?;
	let spelled = name.kind() == "identifier" && name.start_byte() < offset && name.end_byte() >= offset;
	(spelled && !contents[name.end_byte()..].starts_with('.')).then_some(name)
}

fn call_site_at_offset<'out>(
	offset: usize,
	root: Node<'out>,
	contents: &'out str,
) -> Option<(Node<'out>, &'out str, Range<usize>)> {
	let (arguments, spelled) = match spelled_argument(offset, root, contents) {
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
	Some((callee, contents.get(spelled.start..offset)?, spelled))
}

#[cfg(test)]
mod tests {
	use super::*;
	use pretty_assertions::assert_eq;
	use tree_sitter::Parser;

	type Shape = (&'static str, String, String, String);

	fn site_of(source: &str) -> Option<Shape> {
		let offset = source.find('^').expect("the cursor is written as ^");
		let source = format!("{}{}", &source[..offset], &source[offset + 1..]);
		let mut parser = Parser::new();
		parser.set_language(&tree_sitter_python::LANGUAGE.into()).unwrap();
		let ast = parser.parse(source.as_bytes(), None).unwrap();
		let replaced = |range: Range<usize>| source[range].to_string();
		Some(match site_at_offset(offset, ast.root_node(), &source)? {
			CursorSite::Import {
				site,
				needle,
				replaced: at,
			} => {
				let module = match site {
					ImportSite::Module => String::new(),
					ImportSite::Member(module) => module.to_string(),
				};
				("import", module, needle.to_string(), replaced(at))
			}
			CursorSite::Attribute {
				path,
				member,
				replaced: at,
				..
			} => (
				"attribute",
				path.unwrap_or_default().to_string(),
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
			CursorSite::Name { needle, replaced: at } => ("name", String::new(), needle.to_string(), replaced(at)),
		})
	}

	fn receiver_of(source: &str) -> Option<String> {
		let offset = source.find('^').expect("the cursor is written as ^");
		let source = format!("{}{}", &source[..offset], &source[offset + 1..]);
		let mut parser = Parser::new();
		parser.set_language(&tree_sitter_python::LANGUAGE.into()).unwrap();
		let ast = parser.parse(source.as_bytes(), None).unwrap();
		match site_at_offset(offset, ast.root_node(), &source)? {
			CursorSite::Attribute { receiver, .. } => Some(source[receiver.byte_range()].to_string()),
			CursorSite::Call { .. } | CursorSite::Import { .. } | CursorSite::Name { .. } => None,
		}
	}

	fn import(module: &str, needle: &str, replaced: &str) -> Option<Shape> {
		Some(("import", module.to_string(), needle.to_string(), replaced.to_string()))
	}

	fn attribute(path: &str, member: &str, replaced: &str) -> Option<Shape> {
		Some(("attribute", path.to_string(), member.to_string(), replaced.to_string()))
	}

	fn call(callee: &str, needle: &str, replaced: &str) -> Option<Shape> {
		Some(("call", callee.to_string(), needle.to_string(), replaced.to_string()))
	}

	fn name(needle: &str, replaced: &str) -> Option<Shape> {
		Some(("name", String::new(), needle.to_string(), replaced.to_string()))
	}

	#[test]
	fn reads_an_import_statement() {
		assert_eq!(site_of("import ^"), import("", "", ""));
		assert_eq!(site_of("import os.pa^"), import("", "os.pa", "os.pa"));
		assert_eq!(site_of("import os.pa^th"), import("", "os.pa", "os.path"));
		assert_eq!(site_of("from itertools import ch^"), import("itertools", "ch", "ch"));
		assert_eq!(site_of("from . import ^"), import(".", "", ""));
		assert_eq!(site_of("from itertools imp^"), name("imp", "imp"));
	}

	#[test]
	fn reads_a_member_after_a_trailing_comma() {
		assert_eq!(site_of("from os.path import sep, ^"), import("os.path", "", ""));
		assert_eq!(site_of("from os.path import sep, j^"), import("os.path", "j", "j"));
		assert_eq!(
			site_of("from os.path import sep, ^\nimport abc\n"),
			import("os.path", "", "")
		);
		assert_eq!(
			site_of("from os.path import sep, join as here, ^\nfrom os import sep\n"),
			import("os.path", "", "")
		);
	}

	#[test]
	fn reads_a_bare_name() {
		assert_eq!(site_of("x = \"import cha^\""), None);
		assert_eq!(site_of("# import cha^"), None);
		assert_eq!(site_of("cha^"), name("cha", "cha"));
		assert_eq!(site_of("cha^in"), name("cha", "chain"));
		assert_eq!(site_of("^chain"), None);
	}

	#[test]
	fn reads_a_dotted_receiver() {
		assert_eq!(site_of("os.path.jo^"), attribute("os.path", "jo", "jo"));
		assert_eq!(
			site_of("collections.abc.Iter^"),
			attribute("collections.abc", "Iter", "Iter")
		);
		assert_eq!(site_of("a.b.c.d.e^"), attribute("a.b.c.d", "e", "e"));
	}

	#[test]
	fn reads_a_trailing_dot() {
		assert_eq!(site_of("os.^"), attribute("os", "", ""));
		assert_eq!(site_of("collections.abc.^"), attribute("collections.abc", "", ""));
		assert_eq!(site_of("self.env.^"), attribute("self.env", "", ""));
		assert_eq!(site_of("os.^\nx = 1\n"), attribute("os", "", ""));
	}

	#[test]
	fn reads_a_member_the_cursor_sits_inside() {
		assert_eq!(site_of("os.pa^th"), attribute("os", "path", "path"));
		assert_eq!(site_of("os.path^"), attribute("os", "path", "path"));
		assert_eq!(site_of("o^s.path"), name("o", "os"));
	}

	#[test]
	fn holds_its_peace_when_the_receiver_is_not_a_name() {
		assert_eq!(site_of("super().powerful^"), attribute("", "powerful", "powerful"));
		assert_eq!(site_of("foo.mapped(lambda f: f.b^ar)"), attribute("f", "bar", "bar"));
		assert_eq!(site_of("f(x).y^"), attribute("", "y", "y"));
	}

	#[test]
	fn reads_a_receiver_the_source_shadows_or_never_imported() {
		assert_eq!(site_of("import numpy as np\nnp.arr^\n"), attribute("np", "arr", "arr"));
		assert_eq!(site_of("os = 1\nos.pa^\n"), attribute("os", "pa", "pa"));
		assert_eq!(site_of("itertools.ch^"), attribute("itertools", "ch", "ch"));
	}

	#[test]
	fn reads_a_name_inside_a_broken_statement() {
		assert_eq!(site_of("x = (os^"), name("os", "os"));
		assert_eq!(site_of("class Oven(^"), None);
		assert_eq!(site_of("def heat(self, ^"), None);
		assert_eq!(site_of("x = (os.^"), attribute("os", "", ""));
	}

	#[test]
	fn reads_a_receiver_that_spells_no_name() {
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
		assert_eq!(site_of("def brew():\n    os.pa^\n"), attribute("os", "pa", "pa"));
		assert_eq!(
			site_of("class Oven:\n    def heat(self):\n        return os.pa^\n"),
			attribute("os", "pa", "pa")
		);
	}

	#[test]
	fn reads_a_named_argument() {
		assert_eq!(site_of("sorted(^)"), call("sorted", "", ""));
		assert_eq!(
			site_of("class A:\n    def f(self):\n        ordered = sorted(^)\n"),
			call("sorted", "", "")
		);
		assert_eq!(site_of("sorted(items, ^)"), call("sorted", "", ""));
		assert_eq!(site_of("sorted(rev^)"), call("sorted", "rev", "rev"));
		assert_eq!(site_of("sorted(rev^erse)"), call("sorted", "rev", "reverse"));
		assert_eq!(site_of("sorted(items[^])"), None);
		assert_eq!(site_of("class Foo(^): pass"), None);
		assert_eq!(site_of("class Foo(Ba^se): pass"), name("Ba", "Base"));
	}
}
