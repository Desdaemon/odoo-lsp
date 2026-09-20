use std::cmp::Ordering;

use tree_sitter::Node;

use crate::Version;

pub struct Guards<'a> {
	pub source: &'a str,
	pub version: Option<Version>,
	pub platform: Option<&'a str>,
}

impl<'a> Guards<'a> {
	pub fn evaluate(&self, condition: Node) -> Option<bool> {
		match condition.kind() {
			"parenthesized_expression" => self.evaluate(operand(condition, 0)?),
			"not_operator" => Some(!self.evaluate(condition.child_by_field_name("argument")?)?),
			"boolean_operator" => {
				let left = self.evaluate(condition.child_by_field_name("left")?)?;
				let right = self.evaluate(condition.child_by_field_name("right")?)?;
				match condition.child_by_field_name("operator")?.kind() {
					"and" => Some(left && right),
					"or" => Some(left || right),
					_ => None,
				}
			}
			"comparison_operator" => self.compare(condition),
			"identifier" => (self.text(condition) == "TYPE_CHECKING").then_some(true),
			_ => None,
		}
	}
	fn compare(&self, comparison: Node) -> Option<bool> {
		let left = operand(comparison, 0)?;
		let right = operand(comparison, 1)?;
		let operator = comparison.child(1)?.kind();
		if self.is_sys_constant(left, "version_info") {
			return comparison_holds(operator, self.version?.cmp(&version_tuple(right, self.source)?));
		}
		if self.is_sys_constant(left, "platform") {
			let platform = self.platform?;
			let literal = string_literal(right, self.source)?;
			return match operator {
				"==" => Some(platform == literal),
				"!=" => Some(platform != literal),
				_ => None,
			};
		}
		None
	}
	fn is_sys_constant(&self, node: Node, name: &str) -> bool {
		node.kind() == "attribute"
			&& node
				.child_by_field_name("object")
				.is_some_and(|object| self.text(object) == "sys")
			&& node
				.child_by_field_name("attribute")
				.is_some_and(|attribute| self.text(attribute) == name)
	}
	pub fn text(&self, node: Node) -> &'a str {
		&self.source[node.byte_range()]
	}
}

fn comparison_holds(operator: &str, ordering: Ordering) -> Option<bool> {
	Some(match operator {
		">=" => ordering.is_ge(),
		">" => ordering.is_gt(),
		"<" => ordering.is_lt(),
		"<=" => ordering.is_le(),
		"==" => ordering.is_eq(),
		"!=" => ordering.is_ne(),
		_ => return None,
	})
}

pub(crate) fn operand(node: Node, nth: usize) -> Option<Node> {
	let mut cursor = node.walk();
	node.named_children(&mut cursor)
		.filter(|child| !child.is_extra())
		.nth(nth)
}

fn version_tuple(node: Node, source: &str) -> Option<Version> {
	if node.kind() != "tuple" {
		return None;
	}
	let mut cursor = node.walk();
	let mut components = node.named_children(&mut cursor).filter(|child| !child.is_extra());
	let major = source[components.next()?.byte_range()].parse().ok()?;
	let minor = source[components.next()?.byte_range()].parse().ok()?;
	components.next().is_none().then_some((major, minor))
}

fn string_literal<'a>(node: Node, source: &'a str) -> Option<&'a str> {
	if node.kind() != "string" {
		return None;
	}
	let mut cursor = node.walk();
	let content = node
		.named_children(&mut cursor)
		.find(|child| child.kind() == "string_content")?;
	Some(&source[content.byte_range()])
}

#[cfg(test)]
mod tests {
	use tree_sitter::Parser;

	use super::*;
	use crate::typeshed;

	fn parser() -> Parser {
		let mut parser = Parser::new();
		parser.set_language(&tree_sitter_python::LANGUAGE.into()).unwrap();
		parser
	}

	fn evaluate(condition: &str, version: Version, platform: &str) -> Option<bool> {
		let source = format!("if {condition}:\n    pass\n");
		let mut parser = parser();
		let tree = parser.parse(&source, None).unwrap();
		let statement = operand(tree.root_node(), 0).unwrap();
		let condition = statement.child_by_field_name("condition").unwrap();
		Guards {
			source: &source,
			version: Some(version),
			platform: Some(platform),
		}
		.evaluate(condition)
	}

	#[test]
	fn compares_the_version_as_a_tuple() {
		assert_eq!(evaluate("sys.version_info >= (3, 11)", (3, 12), "linux"), Some(true));
		assert_eq!(evaluate("sys.version_info >= (3, 11)", (3, 11), "linux"), Some(true));
		assert_eq!(evaluate("sys.version_info >= (3, 11)", (3, 9), "linux"), Some(false));
		assert_eq!(evaluate("sys.version_info < (3, 11)", (3, 9), "linux"), Some(true));
		assert_eq!(evaluate("sys.version_info < (3, 9)", (3, 10), "linux"), Some(false));
	}

	#[test]
	fn compares_the_platform_as_a_string() {
		assert_eq!(evaluate(r#"sys.platform == "win32""#, (3, 12), "linux"), Some(false));
		assert_eq!(evaluate(r#"sys.platform != "win32""#, (3, 12), "linux"), Some(true));
		assert_eq!(evaluate(r#"sys.platform == "linux""#, (3, 12), "linux"), Some(true));
	}

	#[test]
	fn combines_and_negates_known_operands() {
		assert_eq!(
			evaluate(
				r#"sys.platform != "win32" and sys.version_info >= (3, 11)"#,
				(3, 12),
				"linux"
			),
			Some(true)
		);
		assert_eq!(
			evaluate(
				r#"sys.platform == "win32" or sys.version_info < (3, 11)"#,
				(3, 12),
				"linux"
			),
			Some(false)
		);
		assert_eq!(evaluate(r#"not sys.platform == "win32""#, (3, 12), "linux"), Some(true));
		assert_eq!(evaluate("TYPE_CHECKING", (3, 12), "linux"), Some(true));
	}

	#[test]
	fn keeps_the_branch_it_cannot_decide() {
		assert_eq!(evaluate("sys.maxsize > 2**32", (3, 12), "linux"), None);
		assert_eq!(evaluate("sys.version_info[:2] >= (3, 11)", (3, 12), "linux"), None);
		assert_eq!(evaluate("some_flag", (3, 12), "linux"), None);
		assert_eq!(
			evaluate(r#"sys.platform == "linux" and some_flag"#, (3, 12), "linux"),
			None
		);
	}

	#[test]
	fn every_stdlib_guard_evaluates() {
		let mut parser = parser();
		let mut total = 0;
		let mut unresolved = vec![];
		for (module, source) in typeshed().all_sources() {
			let tree = parser.parse(source, None).unwrap();
			let guards = Guards {
				source,
				version: Some((3, 12)),
				platform: Some("linux"),
			};
			let mut pending = vec![tree.root_node()];
			while let Some(node) = pending.pop() {
				if matches!(node.kind(), "if_statement" | "elif_clause")
					&& let Some(condition) = node.child_by_field_name("condition")
				{
					total += 1;
					if guards.evaluate(condition).is_none() {
						unresolved.push(format!("{module}: {}", &source[condition.byte_range()]));
					}
				}
				let mut cursor = node.walk();
				pending.extend(node.named_children(&mut cursor));
			}
		}
		unresolved.sort();
		unresolved.dedup();
		println!("total guards: {total}, unresolved: {}", unresolved.len());
		for guard in unresolved.iter().take(15) {
			println!("  {guard}");
		}
		assert!(unresolved.is_empty(), "{} guards did not evaluate", unresolved.len());
		assert!(
			total > 2000,
			"only {total} guards were found; the walk is not reaching them"
		);
	}
}
