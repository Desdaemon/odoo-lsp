use tree_sitter::Node;

use super::{Availability, Index, Series};
use crate::model::ModelName;
use crate::prelude::*;

pub enum FieldArgument {
	Path,
	Name,
	Aggregate,
}

pub enum FieldSite {
	OnModel(ModelName, &'static FieldArgument),
	OnSelf(&'static FieldArgument),
}

static DECORATOR_ARGUMENTS: phf::Map<&str, FieldArgument> = phf::phf_map! {
	"depends" => FieldArgument::Path,
	"constrains" => FieldArgument::Name,
	"onchange" => FieldArgument::Name,
};

type ArgumentRoles = &'static [(usize, &'static str, FieldArgument)];

#[rustfmt::skip]
static FIELD_ARGUMENTS: phf::Map<&str, (Availability, ArgumentRoles)> = phf::phf_map! {
	"mapped" => (Availability::Always, &[(0, "func", FieldArgument::Path)]),
	"filtered" => (Availability::Always, &[(0, "func", FieldArgument::Path)]),
	"sorted" => (Availability::Always, &[(0, "key", FieldArgument::Path)]),
	"grouped" => (Availability::Always, &[(0, "key", FieldArgument::Path)]),
	"filtered_domain" => (Availability::Always, &[(0, "domain", FieldArgument::Path)]),
	"_where_calc" => (Availability::Removed(Series(19, 0), "_search"), &[(0, "domain", FieldArgument::Path)]),
	"search" => (Availability::Always, &[(0, "domain", FieldArgument::Path)]),
	"search_count" => (Availability::Always, &[(0, "domain", FieldArgument::Path)]),
	"search_fetch" => (Availability::Always, &[(0, "domain", FieldArgument::Path)]),
	"search_read" => (Availability::Always, &[(0, "domain", FieldArgument::Path), (1, "fields", FieldArgument::Name)]),
	"read" => (Availability::Always, &[(0, "fields", FieldArgument::Name)]),
	"flush_model" => (Availability::Always, &[(0, "fnames", FieldArgument::Name)]),
	"_read" => (Availability::Removed(Series(17, 0), "fetch"), &[(0, "fields", FieldArgument::Name)]),
	"read_group" => (Availability::Always, &[
		(0, "domain", FieldArgument::Path),
		(1, "fields", FieldArgument::Aggregate),
		(2, "groupby", FieldArgument::Name),
	]),
	"_read_group" => (Availability::Always, &[
		(0, "domain", FieldArgument::Path),
		(1, "groupby", FieldArgument::Name),
		(2, "aggregates", FieldArgument::Aggregate),
	]),
	"write" => (Availability::Always, &[(0, "vals", FieldArgument::Name)]),
	"create" => (Availability::Always, &[(0, "vals", FieldArgument::Name)]),
	"copy" => (Availability::Always, &[(0, "default", FieldArgument::Name)]),
};

enum CallArgument<'out> {
	At(usize),
	Named(Node<'out>),
}

fn field_argument(arguments: ArgumentRoles, argument: &CallArgument, contents: &str) -> Option<&'static FieldArgument> {
	arguments.iter().find_map(|(at, keyword, role)| match argument {
		CallArgument::At(position) => (at == position).then_some(role),
		CallArgument::Named(name) => (&contents[name.byte_range()] == *keyword).then_some(role),
	})
}

fn decorates_a_method(callee: Node<'_>) -> bool {
	callee
		.parent()
		.and_then(|call| call.parent())
		.is_some_and(|parent| parent.kind() == "decorator")
}

fn enclosing_call_argument(needle: Node<'_>) -> Option<(Node<'_>, CallArgument<'_>)> {
	let mut argument = needle;
	let mut parent = needle.parent()?;
	while parent.kind() != "argument_list" {
		argument = parent;
		parent = parent.parent()?;
	}
	let callee = parent.parent()?.python_nth_named_child::<0>()?;
	if let Some((keyword, _)) = argument.as_keyword_argument() {
		return Some((callee, CallArgument::Named(keyword)));
	}
	let mut cursor = parent.walk();
	let position = parent
		.named_children(&mut cursor)
		.filter(|sibling| !sibling.is_extra() && sibling.as_keyword_argument().is_none())
		.position(|sibling| sibling == argument)?;
	Some((callee, CallArgument::At(position)))
}

impl Index {
	pub fn field_site(&self, root: Node<'_>, start: usize, contents: &str) -> Option<FieldSite> {
		let needle = root.descendant_for_byte_range(start, start)?;
		let (callee, argument) = enclosing_call_argument(needle)?;
		let spelled = callee.child_by_field_name("attribute").unwrap_or(callee);
		let spelled = &contents[spelled.byte_range()];
		if decorates_a_method(callee) {
			return DECORATOR_ARGUMENTS.get(spelled).map(FieldSite::OnSelf);
		}
		let (availability, arguments) = FIELD_ARGUMENTS.get(spelled)?;
		let (called, scope) = self.type_of_range(root, callee.byte_range().map_unit(ByteOffset), contents)?;
		if !availability.allows(scope.series) {
			return None;
		}
		let role = field_argument(arguments, &argument, contents)?;
		let (model, _) = _TR!(called).model_method()?;
		Some(FieldSite::OnModel(model, role))
	}
}
