use tree_sitter::Node;

use super::{Availability, Binding, Index, Series, SourceNames};
use crate::model::ModelName;
use crate::prelude::*;

pub enum FieldArgument {
	Path,
	Name,
	Aggregate,
	GroupBy,
}

pub const DOTTED_GROUPBY: Availability = Availability::Added(Series(19, 0));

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
static FIELD_ARGUMENTS: phf::Map<&str, ArgumentRoles> = phf::phf_map! {
	"mapped" => &[(0, "func", FieldArgument::Path)],
	"filtered" => &[(0, "func", FieldArgument::Path)],
	"sorted" => &[(0, "key", FieldArgument::Path)],
	"grouped" => &[(0, "key", FieldArgument::Path)],
	"filtered_domain" => &[(0, "domain", FieldArgument::Path)],
	"_where_calc" => &[(0, "domain", FieldArgument::Path)],
	"search" => &[(0, "domain", FieldArgument::Path)],
	"search_count" => &[(0, "domain", FieldArgument::Path)],
	"search_fetch" => &[(0, "domain", FieldArgument::Path)],
	"search_read" => &[(0, "domain", FieldArgument::Path), (1, "fields", FieldArgument::Name)],
	"read" => &[(0, "fields", FieldArgument::Name)],
	"flush_model" => &[(0, "fnames", FieldArgument::Name)],
	"_read" => &[(0, "fields", FieldArgument::Name)],
	"read_group" => &[
		(0, "domain", FieldArgument::Path),
		(1, "fields", FieldArgument::Aggregate),
		(2, "groupby", FieldArgument::GroupBy),
	],
	"_read_group" => &[
		(0, "domain", FieldArgument::Path),
		(1, "groupby", FieldArgument::GroupBy),
		(2, "aggregates", FieldArgument::Aggregate),
	],
	"write" => &[(0, "vals", FieldArgument::Name)],
	"create" => &[(0, "vals", FieldArgument::Name)],
	"copy" => &[(0, "default", FieldArgument::Name)],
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
		let callee_name = callee.child_by_field_name("attribute").unwrap_or(callee);
		let callee_name = &contents[callee_name.byte_range()];
		if decorates_a_method(callee) {
			let role = DECORATOR_ARGUMENTS.get(callee_name)?;
			let dotted = &contents[callee.byte_range()];
			let names = SourceNames::parse(contents);
			let path = match names.binding_of_head(dotted) {
				Binding::Imported(path) => path,
				Binding::Declared | Binding::Free => return None,
			};
			return path.starts_with("odoo.api.").then_some(FieldSite::OnSelf(role));
		}
		let role = field_argument(FIELD_ARGUMENTS.get(callee_name)?, &argument, contents)?;
		let (called, _) = self.type_of_range(root, callee.byte_range().map_unit(ByteOffset), contents)?;
		let (model, _) = _TR!(called).model_method()?;
		Some(FieldSite::OnModel(model, role))
	}
}
