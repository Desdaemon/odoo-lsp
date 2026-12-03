use std::cell::RefCell;
use std::collections::HashMap;
use std::fmt::{self, Display, Formatter};
use std::ops::Range;
use std::sync::Arc;

use tree_sitter::{Node, Parser};

use crate::Guards;
use crate::exports::ExportKind;
use crate::guards::{python_nth_named_child, string_literal};

#[derive(Debug, Clone, PartialEq)]
/// A type annotation, read from stub source.
pub enum TypeExpr {
	/// A bare or dotted name, such as `int` or `os.PathLike`.
	Name(Arc<str>),
	/// A subscripted name, such as `list[int]`.
	Generic(Arc<str>, Box<[TypeExpr]>),
	/// A flattened union, such as `int | str`.
	Union(Box<[TypeExpr]>),
	/// A bracketed type list, such as the parameters of `Callable[[int], str]`.
	Group(Box<[TypeExpr]>),
	/// A forward reference, with its quotes removed.
	Forward(Arc<str>),
	/// A number or boolean literal, such as the argument of `Literal[3]`.
	Literal(Arc<str>),
	/// `None`.
	NoneType,
	/// `...`.
	Ellipsis,
}

impl TypeExpr {
	/// Whether the type is `None`.
	pub fn is_none_type(&self) -> bool {
		matches!(self, TypeExpr::NoneType)
	}
}

impl Display for TypeExpr {
	fn fmt(&self, f: &mut Formatter<'_>) -> fmt::Result {
		match self {
			TypeExpr::Name(name) | TypeExpr::Forward(name) | TypeExpr::Literal(name) => f.write_str(name),
			TypeExpr::Generic(head, arguments) => write!(f, "{head}[{}]", Joined(arguments, ", ")),
			TypeExpr::Union(members) => write!(f, "{}", Joined(members, " | ")),
			TypeExpr::Group(members) => write!(f, "[{}]", Joined(members, ", ")),
			TypeExpr::NoneType => f.write_str("None"),
			TypeExpr::Ellipsis => f.write_str("..."),
		}
	}
}

struct Joined<'a>(&'a [TypeExpr], &'a str);

impl Display for Joined<'_> {
	fn fmt(&self, f: &mut Formatter<'_>) -> fmt::Result {
		for (index, member) in self.0.iter().enumerate() {
			if index > 0 {
				f.write_str(self.1)?;
			}
			write!(f, "{member}")?;
		}
		Ok(())
	}
}

#[derive(Debug, PartialEq, Eq, Clone, Copy)]
/// How a parameter is bound to arguments.
pub enum ParameterKind {
	/// A positional-or-keyword parameter without a default.
	Required,
	/// A positional-or-keyword parameter with a default.
	Defaulted,
	/// A positional-only parameter without a default.
	Positional,
	/// A positional-only parameter with a default.
	PositionalDefaulted,
	/// A `*args` parameter.
	Star,
	/// A `**kwargs` parameter.
	DoubleStar,
}

impl ParameterKind {
	/// Whether the parameter is bound by name.
	pub fn accepts_keyword(self) -> bool {
		match self {
			Self::Required | Self::Defaulted => true,
			Self::Positional | Self::PositionalDefaulted | Self::Star | Self::DoubleStar => false,
		}
	}
	fn has_default(self) -> bool {
		match self {
			Self::Defaulted | Self::PositionalDefaulted => true,
			Self::Required | Self::Positional | Self::Star | Self::DoubleStar => false,
		}
	}
	/// Whether the parameter collects `*args` or `**kwargs`.
	pub fn is_variadic(self) -> bool {
		match self {
			Self::Star | Self::DoubleStar => true,
			Self::Required | Self::Defaulted | Self::Positional | Self::PositionalDefaulted => false,
		}
	}
	/// Whether a call must pass an argument for the parameter.
	pub fn requires_argument(self) -> bool {
		match self {
			Self::Required | Self::Positional => true,
			Self::Defaulted | Self::PositionalDefaulted | Self::Star | Self::DoubleStar => false,
		}
	}
	fn as_positional_only(self) -> Self {
		match self {
			Self::Required | Self::Positional => Self::Positional,
			Self::Defaulted | Self::PositionalDefaulted => Self::PositionalDefaulted,
			Self::Star => Self::Star,
			Self::DoubleStar => Self::DoubleStar,
		}
	}
}

#[derive(Debug)]
/// A function parameter.
pub struct Parameter {
	/// The parameter name, without `*` or `**`.
	pub name: Arc<str>,
	/// The annotated type.
	pub annotation: Option<TypeExpr>,
	/// How the parameter is bound.
	pub kind: ParameterKind,
}

impl Display for Parameter {
	fn fmt(&self, f: &mut Formatter<'_>) -> fmt::Result {
		match self.kind {
			ParameterKind::Star => f.write_str("*")?,
			ParameterKind::DoubleStar => f.write_str("**")?,
			_ => {}
		}
		f.write_str(&self.name)?;
		if let Some(annotation) = &self.annotation {
			write!(f, ": {annotation}")?;
		}
		if self.kind.has_default() {
			f.write_str(" = ...")?;
		}
		Ok(())
	}
}

#[derive(Debug)]
/// One overload of a function or method.
pub struct Function {
	/// The parameters, `self` and `cls` included.
	pub parameters: Box<[Parameter]>,
	/// The annotated return type.
	pub returns: Option<TypeExpr>,
	/// The decorator names, such as `overload` or `property`.
	pub decorators: Box<[Arc<str>]>,
	/// The docstring.
	pub docstring: Option<Arc<str>>,
	/// The byte range of the definition.
	pub range: Range<usize>,
}

#[derive(Debug)]
/// A module or class variable, alias or type variable.
pub struct Declaration {
	/// The annotated type, or the assigned type of an alias.
	pub type_expr: Option<TypeExpr>,
	/// The byte range of the assignment.
	pub range: Range<usize>,
}

#[derive(Debug)]
/// A class definition.
pub struct Class {
	/// The base classes, in declaration order.
	pub bases: Box<[TypeExpr]>,
	/// The members declared in the class body.
	pub members: HashMap<Arc<str>, Symbol>,
	/// The docstring.
	pub docstring: Option<Arc<str>>,
	/// The byte range of the definition.
	pub range: Range<usize>,
}

#[derive(Debug)]
/// A name declared in a module or class body.
pub enum Symbol {
	/// A class definition.
	Class(Class),
	/// A function, with one entry per overload.
	Functions(Vec<Function>),
	/// An annotated variable.
	Variable(Declaration),
	/// An unannotated assignment or a `TypeAlias`.
	Alias(Declaration),
	/// A `TypeVar`, `ParamSpec` or `TypeVarTuple`.
	TypeVar(Declaration),
}

impl Function {
	/// Whether the function is decorated with `@property`.
	pub fn is_property(&self) -> bool {
		self.decorators.iter().any(|decorator| &**decorator == "property")
	}
}

impl Symbol {
	/// The class definition, for a class.
	pub fn class(&self) -> Option<&Class> {
		match self {
			Symbol::Class(class) => Some(class),
			Symbol::Functions(_) | Symbol::Variable(_) | Symbol::Alias(_) | Symbol::TypeVar(_) => None,
		}
	}
	/// The overloads, for a function.
	pub fn overloads(&self) -> Option<&[Function]> {
		match self {
			Symbol::Functions(overloads) => Some(overloads),
			Symbol::Class(_) | Symbol::Variable(_) | Symbol::Alias(_) | Symbol::TypeVar(_) => None,
		}
	}
	pub(crate) fn is_type_variable(&self) -> bool {
		matches!(self, Symbol::TypeVar(_))
	}
	/// The byte range of the declaration; the first overload's for a function.
	pub fn range(&self) -> Range<usize> {
		match self {
			Symbol::Class(class) => class.range.clone(),
			Symbol::Functions(overloads) => match overloads.as_slice() {
				[] => 0..0,
				[first, ..] => first.range.clone(),
			},
			Symbol::Variable(declaration) | Symbol::Alias(declaration) | Symbol::TypeVar(declaration) => {
				declaration.range.clone()
			}
		}
	}
	/// The kind of the symbol as an export; `None` for a type variable.
	pub fn export_kind(&self) -> Option<ExportKind> {
		match self {
			Symbol::Class(_) => Some(ExportKind::Class),
			Symbol::Functions(overloads) if overloads.iter().any(|function| function.is_property()) => {
				Some(ExportKind::Variable)
			}
			Symbol::Functions(_) => Some(ExportKind::Function),
			Symbol::Variable(_) | Symbol::Alias(_) => Some(ExportKind::Variable),
			Symbol::TypeVar(_) => None,
		}
	}
	/// The type of a variable or alias, or the return type of a property.
	pub fn declared_type(&self) -> Option<&TypeExpr> {
		match self {
			Symbol::Variable(declaration) | Symbol::Alias(declaration) => declaration.type_expr.as_ref(),
			Symbol::Functions(overloads) => overloads
				.iter()
				.find(|function| function.is_property())?
				.returns
				.as_ref(),
			Symbol::Class(_) | Symbol::TypeVar(_) => None,
		}
	}
}

#[derive(Debug)]
/// An import statement, one per imported name.
pub struct Import {
	/// The dotted path of the imported module, resolved from a relative import.
	pub module: Arc<str>,
	/// The imported name of a `from` import.
	pub name: Option<Arc<str>>,
	/// The `as` alias.
	pub alias: Option<Arc<str>>,
	/// The byte range of the import statement.
	pub range: Range<usize>,
}

impl Import {
	/// The name bound in the importing module: the alias, the imported name, or the top-level package.
	pub fn bound_name(&self) -> &str {
		(self.alias.as_deref())
			.or(self.name.as_deref())
			.unwrap_or_else(|| self.module.split('.').next().unwrap_or(&self.module))
	}
}

#[derive(Debug, Default)]
/// A parsed module, with branches under version and platform checks resolved.
pub struct StubModule {
	/// The names declared at module level.
	pub symbols: HashMap<Arc<str>, Symbol>,
	/// The imports at module level.
	pub imports: Vec<Import>,
	/// The modules imported with `from module import *`.
	pub star_imports: Vec<Arc<str>>,
	/// The names listed in `__all__`.
	pub all: Option<Vec<Arc<str>>>,
}

impl StubModule {
	/// Parses the source of `guards`; `None` without a Python parser.
	pub fn parse(guards: &Guards) -> Option<Self> {
		Self::parse_in_package(guards, None)
	}
	pub(crate) fn parse_in_package(guards: &Guards, package: Option<&str>) -> Option<Self> {
		let mut parser = Parser::new();
		parser.set_language(&tree_sitter_python::LANGUAGE.into()).ok()?;
		let tree = parser.parse(guards.source, None)?;
		Some(
			Reader {
				guards,
				package,
				pool: RefCell::default(),
			}
			.read_block(tree.root_node()),
		)
	}
	/// Reads the single declaration at node `declaration` of the source of `guards`.
	pub fn declaration_at(guards: &Guards, declaration: Node) -> Option<(Arc<str>, Symbol)> {
		let mut read = StubModule::default();
		Reader {
			guards,
			package: None,
			pool: RefCell::default(),
		}
		.read_statement(declaration, &mut read);
		read.symbols.into_iter().next()
	}
	fn merge_branch(&mut self, branch: Self) {
		for (name, symbol) in branch.symbols {
			match (self.symbols.get_mut(&name), symbol) {
				(Some(Symbol::Functions(overloads)), Symbol::Functions(incoming)) => overloads.extend(incoming),
				(_, symbol) => {
					self.symbols.insert(name, symbol);
				}
			}
		}
		self.imports.extend(branch.imports);
		self.star_imports.extend(branch.star_imports);
		if branch.all.is_some() {
			self.all = branch.all;
		}
	}
}

struct Reader<'a> {
	guards: &'a Guards<'a>,
	package: Option<&'a str>,
	pool: RefCell<HashMap<&'a str, Arc<str>>>,
}

impl<'a> Reader<'a> {
	fn intern_node_text(&self, node: Node) -> Arc<str> {
		self.intern_text(self.guards.node_text(node))
	}
	fn intern_text(&self, text: &'a str) -> Arc<str> {
		self.pool
			.borrow_mut()
			.entry(text)
			.or_insert_with(|| text.into())
			.clone()
	}
	fn read_block(&self, block: Node) -> StubModule {
		let mut module = StubModule::default();
		let mut cursor = block.walk();
		for statement in block.named_children(&mut cursor).filter(|node| !node.is_extra()) {
			self.read_statement(statement, &mut module);
		}
		module
	}
	fn read_statement(&self, statement: Node, module: &mut StubModule) {
		match statement.kind() {
			"if_statement" => self.read_conditional(statement, module),
			"class_definition" => self.declare_class(statement, &[], module),
			"function_definition" => self.declare_function(statement, &[], module),
			"decorated_definition" => self.read_decorated_definition(statement, module),
			"expression_statement" => self.read_assignment(statement, module),
			"import_statement" => self.read_import(statement, module),
			"import_from_statement" => self.read_import_from(statement, module),
			_ => {}
		}
	}
	fn read_conditional(&self, statement: Node, module: &mut StubModule) {
		let mut cursor = statement.walk();
		let mut branches = vec![(
			self.evaluate_branch_condition(statement),
			statement.child_by_field_name("consequence"),
		)];
		for alternative in statement.children_by_field_name("alternative", &mut cursor) {
			branches.push(match alternative.kind() {
				"elif_clause" => (
					self.evaluate_branch_condition(alternative),
					alternative.child_by_field_name("consequence"),
				),
				_ => (Some(true), alternative.child_by_field_name("body")),
			});
		}
		for (decided, body) in branches {
			let Some(body) = body else { continue };
			match decided {
				Some(true) => {
					module.merge_branch(self.read_block(body));
					break;
				}
				Some(false) => continue,
				None => module.merge_branch(self.read_block(body)),
			}
		}
	}
	fn evaluate_branch_condition(&self, branch: Node) -> Option<bool> {
		self.guards.evaluate_guard(branch.child_by_field_name("condition")?)
	}
	fn read_decorated_definition(&self, decorated: Node, module: &mut StubModule) {
		let mut cursor = decorated.walk();
		let decorators = decorated
			.named_children(&mut cursor)
			.filter(|child| child.kind() == "decorator")
			.filter_map(|decorator| Some(self.intern_node_text(python_nth_named_child(decorator, 0)?)))
			.collect::<Vec<_>>();
		let Some(definition) = decorated.child_by_field_name("definition") else {
			return;
		};
		match definition.kind() {
			"class_definition" => self.declare_class(definition, &decorators, module),
			"function_definition" => self.declare_function(definition, &decorators, module),
			_ => {}
		}
	}
	fn declare_class(&self, class: Node, _decorators: &[Arc<str>], module: &mut StubModule) {
		let Some(name) = class.child_by_field_name("name") else {
			return;
		};
		let bases = class
			.child_by_field_name("superclasses")
			.map(|superclasses| {
				let mut cursor = superclasses.walk();
				superclasses
					.named_children(&mut cursor)
					.filter(|node| !node.is_extra())
					.filter_map(|base| self.read_type(base))
					.collect()
			})
			.unwrap_or_default();
		let members = class
			.child_by_field_name("body")
			.map(|body| self.read_block(body).symbols)
			.unwrap_or_default();
		module.symbols.insert(
			self.intern_node_text(name),
			Symbol::Class(Class {
				bases,
				members,
				docstring: self.read_docstring(class),
				range: class.byte_range(),
			}),
		);
	}
	fn declare_function(&self, function: Node, decorators: &[Arc<str>], module: &mut StubModule) {
		let Some(name) = function.child_by_field_name("name") else {
			return;
		};
		let overload = Function {
			parameters: self.read_parameters(function),
			returns: function
				.child_by_field_name("return_type")
				.and_then(|node| self.read_type(node)),
			decorators: decorators.into(),
			docstring: self.read_docstring(function),
			range: function.byte_range(),
		};
		let name = self.guards.node_text(name);
		match module.symbols.get_mut(name) {
			Some(Symbol::Functions(overloads)) => overloads.push(overload),
			_ => {
				module
					.symbols
					.insert(self.intern_text(name), Symbol::Functions(vec![overload]));
			}
		}
	}
	fn read_docstring(&self, definition: Node) -> Option<Arc<str>> {
		let body = definition.child_by_field_name("body")?;
		let statement = body.named_children(&mut body.walk()).find(|node| !node.is_extra())?;
		if statement.kind() != "expression_statement" {
			return None;
		}
		self.string_literal(python_nth_named_child(statement, 0)?)
	}
	fn read_parameters(&self, function: Node) -> Box<[Parameter]> {
		let Some(parameters) = function.child_by_field_name("parameters") else {
			return Box::default();
		};
		let mut cursor = parameters.walk();
		let mut read = Vec::new();
		for parameter in parameters.named_children(&mut cursor).filter(|node| !node.is_extra()) {
			if parameter.kind() == "positional_separator" {
				for earlier in &mut read {
					let earlier: &mut Parameter = earlier;
					earlier.kind = earlier.kind.as_positional_only();
				}
				continue;
			}
			read.extend(self.read_parameter(parameter));
		}
		read.into()
	}
	fn read_parameter(&self, parameter: Node) -> Option<Parameter> {
		let (target, annotation, kind) = match parameter.kind() {
			"identifier" => (parameter, None, ParameterKind::Required),
			"default_parameter" => (parameter.child_by_field_name("name")?, None, ParameterKind::Defaulted),
			"typed_default_parameter" => (
				parameter.child_by_field_name("name")?,
				parameter.child_by_field_name("type"),
				ParameterKind::Defaulted,
			),
			"list_splat_pattern" => (python_nth_named_child(parameter, 0)?, None, ParameterKind::Star),
			"dictionary_splat_pattern" => (python_nth_named_child(parameter, 0)?, None, ParameterKind::DoubleStar),
			"typed_parameter" => {
				let target = python_nth_named_child(parameter, 0)?;
				let annotation = parameter.child_by_field_name("type");
				match target.kind() {
					"list_splat_pattern" => (python_nth_named_child(target, 0)?, annotation, ParameterKind::Star),
					"dictionary_splat_pattern" => (
						python_nth_named_child(target, 0)?,
						annotation,
						ParameterKind::DoubleStar,
					),
					_ => (target, annotation, ParameterKind::Required),
				}
			}
			_ => return None,
		};
		Some(Parameter {
			name: self.intern_node_text(target),
			annotation: annotation.and_then(|node| self.read_type(node)),
			kind,
		})
	}
	fn read_assignment(&self, statement: Node, module: &mut StubModule) {
		let Some(assignment) = python_nth_named_child(statement, 0) else {
			return;
		};
		let extending = match assignment.kind() {
			"assignment" => false,
			"augmented_assignment" => true,
			_ => return,
		};
		let Some(target) = assignment.child_by_field_name("left") else {
			return;
		};
		if target.kind() != "identifier" {
			return;
		}
		let name = self.guards.node_text(target);
		if name == "__all__" {
			self.read_exported_names(assignment, extending, module);
			return;
		}
		if extending {
			return;
		}
		let name = name.into();
		let range = assignment.byte_range();
		let value = assignment.child_by_field_name("right");

		if value.is_some_and(|value| self.is_type_variable(value)) {
			module
				.symbols
				.insert(name, Symbol::TypeVar(Declaration { type_expr: None, range }));
			return;
		}
		let Some(annotation) = assignment.child_by_field_name("type") else {
			let type_expr = value.and_then(|value| self.read_type(value));
			module
				.symbols
				.insert(name, Symbol::Alias(Declaration { type_expr, range }));
			return;
		};
		let declared = self.read_type(annotation);
		if declared == Some(TypeExpr::Name("TypeAlias".into())) {
			let type_expr = value.and_then(|value| self.read_type(value));
			module
				.symbols
				.insert(name, Symbol::Alias(Declaration { type_expr, range }));
			return;
		}
		module.symbols.insert(
			name,
			Symbol::Variable(Declaration {
				type_expr: declared,
				range,
			}),
		);
	}
	fn is_type_variable(&self, value: Node) -> bool {
		value.kind() == "call"
			&& value.child_by_field_name("function").is_some_and(|function| {
				matches!(
					self.guards.node_text(function),
					"TypeVar" | "ParamSpec" | "TypeVarTuple"
				)
			})
	}
	fn read_import(&self, statement: Node, module: &mut StubModule) {
		let mut cursor = statement.walk();
		for imported in statement.children_by_field_name("name", &mut cursor) {
			let (target, alias) = self.split_alias(imported);
			module.imports.push(Import {
				module: self.intern_node_text(target),
				name: None,
				alias,
				range: statement.byte_range(),
			});
		}
	}
	fn read_import_from(&self, statement: Node, module: &mut StubModule) {
		let Some(origin) = statement.child_by_field_name("module_name") else {
			return;
		};
		let Some(origin) = self.absolute_import_module(self.guards.node_text(origin)) else {
			return;
		};
		let mut cursor = statement.walk();
		if statement
			.named_children(&mut cursor)
			.any(|node| node.kind() == "wildcard_import")
		{
			module.star_imports.push(origin);
			return;
		}
		let mut cursor = statement.walk();
		for imported in statement.children_by_field_name("name", &mut cursor) {
			let (target, alias) = self.split_alias(imported);
			module.imports.push(Import {
				module: origin.clone(),
				name: Some(self.intern_node_text(target)),
				alias,
				range: statement.byte_range(),
			});
		}
	}
	fn absolute_import_module(&self, origin: &'a str) -> Option<Arc<str>> {
		let levels = origin.bytes().take_while(|byte| *byte == b'.').count();
		if levels == 0 {
			return Some(self.intern_text(origin));
		}
		let mut ancestor = self.package?;
		for _ in 1..levels {
			ancestor = ancestor.rsplit_once('.')?.0;
		}
		Some(match &origin[levels..] {
			"" => ancestor.into(),
			relative => format!("{ancestor}.{relative}").into(),
		})
	}
	fn split_alias<'tree>(&self, imported: Node<'tree>) -> (Node<'tree>, Option<Arc<str>>) {
		if imported.kind() != "aliased_import" {
			return (imported, None);
		}
		let target = imported.child_by_field_name("name").unwrap_or(imported);
		let alias = imported
			.child_by_field_name("alias")
			.map(|alias| self.intern_node_text(alias));
		(target, alias)
	}
	fn read_type(&self, node: Node) -> Option<TypeExpr> {
		match node.kind() {
			"type" | "constrained_type" | "splat_type" => self.read_type(python_nth_named_child(node, 0)?),
			"identifier" | "attribute" | "dotted_name" => Some(TypeExpr::Name(self.intern_node_text(node))),
			"none" => Some(TypeExpr::NoneType),
			"ellipsis" => Some(TypeExpr::Ellipsis),
			"string" => Some(TypeExpr::Forward(self.string_literal(node).unwrap_or_default())),
			"integer" | "float" | "true" | "false" | "unary_operator" => {
				Some(TypeExpr::Literal(self.intern_node_text(node)))
			}
			"parenthesized_expression" => self.read_type(python_nth_named_child(node, 0)?),
			"generic_type" => {
				let head = self.intern_node_text(python_nth_named_child(node, 0)?);
				Some(TypeExpr::Generic(
					head,
					self.read_type_arguments(python_nth_named_child(node, 1)?),
				))
			}
			"subscript" => {
				let head = self.intern_node_text(node.child_by_field_name("value")?);
				let mut cursor = node.walk();
				let arguments = node
					.children_by_field_name("subscript", &mut cursor)
					.filter_map(|argument| self.read_type(argument))
					.collect();
				Some(TypeExpr::Generic(head, arguments))
			}
			"union_type" => Some(TypeExpr::Union(self.read_type_arguments(node))),
			"binary_operator" if node.child(1).is_some_and(|operator| operator.kind() == "|") => {
				let left = self.read_type(node.child_by_field_name("left")?)?;
				let right = self.read_type(node.child_by_field_name("right")?)?;
				Some(flatten_union(left, right))
			}
			"list" | "tuple" | "type_parameter" => Some(TypeExpr::Group(self.read_type_arguments(node))),
			_ => None,
		}
	}
	fn read_type_arguments(&self, node: Node) -> Box<[TypeExpr]> {
		let mut cursor = node.walk();
		node.named_children(&mut cursor)
			.filter(|child| !child.is_extra())
			.filter_map(|child| self.read_type(child))
			.collect()
	}
	fn read_exported_names(&self, assignment: Node, extending: bool, module: &mut StubModule) {
		let Some(value) = assignment.child_by_field_name("right") else {
			return;
		};
		if !matches!(value.kind(), "list" | "tuple") {
			return;
		}
		let mut cursor = value.walk();
		let listed = (value.named_children(&mut cursor)).filter_map(|node| self.string_literal(node));
		match &mut module.all {
			Some(all) if extending => all.extend(listed),
			all => *all = Some(listed.collect()),
		}
	}
	fn string_literal(&self, node: Node) -> Option<Arc<str>> {
		Some(self.intern_text(string_literal(node, self.guards.source)?))
	}
}

fn flatten_union(left: TypeExpr, right: TypeExpr) -> TypeExpr {
	let mut members = match left {
		TypeExpr::Union(members) => members.into_vec(),
		single => vec![single],
	};
	match right {
		TypeExpr::Union(nested) => members.extend(nested),
		single => members.push(single),
	}
	TypeExpr::Union(members.into())
}

#[cfg(test)]
mod tests {
	use super::*;
	use crate::embedded_typeshed;

	fn parse(module: &str, version: crate::Version, platform: &str) -> StubModule {
		let source = embedded_typeshed().stub_text(module).unwrap();
		StubModule::parse(&Guards {
			source,
			version: Some(version),
			platform: Some(platform),
		})
		.unwrap()
	}

	#[test]
	fn parses_every_embedded_stub() {
		let mut classes = 0;
		let mut functions = 0;
		for (module, source) in embedded_typeshed().all_stub_texts() {
			let guards = Guards {
				source,
				version: Some((3, 12)),
				platform: Some("linux"),
			};
			let parsed = StubModule::parse(&guards).unwrap_or_else(|| panic!("{module} did not parse"));
			let mut pending = parsed.symbols.values().collect::<Vec<_>>();
			while let Some(symbol) = pending.pop() {
				match symbol {
					Symbol::Class(class) => {
						classes += 1;
						pending.extend(class.members.values());
					}
					Symbol::Functions(_) => functions += 1,
					_ => {}
				}
			}
		}
		assert!(classes > 2500, "only {classes} classes");
		assert!(functions > 12000, "only {functions} functions");
	}

	#[test]
	fn reads_the_docstring_of_a_definition() {
		let guards = Guards {
			source: "def one():\n    'the first'\n    return 1\n\nclass Two:\n    \"the second\"\n    def three(self): ...\n",
			version: Some((3, 12)),
			platform: Some("linux"),
		};
		let module = StubModule::parse(&guards).unwrap();
		let Some(Symbol::Functions(one)) = module.symbols.get("one") else {
			panic!("one is not a function")
		};
		assert_eq!(one[0].docstring.as_deref(), Some("the first"));
		let Some(Symbol::Class(two)) = module.symbols.get("Two") else {
			panic!("Two is not a class")
		};
		assert_eq!(two.docstring.as_deref(), Some("the second"));
		let Some(Symbol::Functions(three)) = two.members.get("three") else {
			panic!("three is not a function")
		};
		assert_eq!(three[0].docstring, None, "a stub body declares nothing");
	}

	#[test]
	fn resolves_a_relative_import_against_its_package() {
		let source = "from . import misc\nfrom .misc import formatLang\nfrom ..tools import config\nfrom ...nowhere import lost\nfrom odoo import fields\nfrom .translate import *\n";
		let guards = Guards {
			source,
			version: Some((3, 12)),
			platform: Some("linux"),
		};
		let module = StubModule::parse_in_package(&guards, Some("odoo.tools")).unwrap();
		let origins = module.imports.iter().map(|import| &*import.module).collect::<Vec<_>>();
		assert_eq!(origins, ["odoo.tools", "odoo.tools.misc", "odoo.tools", "odoo"]);
		assert_eq!(&*module.star_imports, ["odoo.tools.translate".into()]);

		let outside = StubModule::parse(&guards).unwrap();
		let origins = outside.imports.iter().map(|import| &*import.module).collect::<Vec<_>>();
		assert_eq!(
			origins,
			["odoo"],
			"a source with no package drops what it cannot resolve"
		);
		assert!(outside.star_imports.is_empty());
	}

	#[test]
	fn platform_guards_choose_what_the_module_declares() {
		assert!(parse("winreg", (3, 12), "linux").symbols.is_empty());
		assert!(parse("winreg", (3, 12), "win32").symbols.contains_key("OpenKey"));
	}

	#[test]
	fn version_guards_choose_what_the_module_declares() {
		assert!(
			!parse("builtins", (3, 10), "linux")
				.symbols
				.contains_key("BaseExceptionGroup")
		);
		assert!(
			parse("builtins", (3, 11), "linux")
				.symbols
				.contains_key("BaseExceptionGroup")
		);

		let first_parameter = |version| {
			let builtins = parse("builtins", version, "linux");
			let Some(Symbol::Functions(bin)) = builtins.symbols.get("bin") else {
				panic!("bin is not a function")
			};
			bin[0].parameters[0].name.clone()
		};
		assert_eq!(&*first_parameter((3, 15)), "integer");
		assert_eq!(&*first_parameter((3, 14)), "number");
	}

	#[test]
	fn overloads_survive_a_guard_between_them() {
		let guards = Guards {
			source: "@overload\ndef f(x: int) -> int: ...\nif sys.version_info >= (3, 11):\n    @overload\n    def f(x: str) -> str: ...\n",
			version: Some((3, 12)),
			platform: Some("linux"),
		};
		let Some(Symbol::Functions(overloads)) = StubModule::parse(&guards).unwrap().symbols.remove("f") else {
			panic!("f is not a function")
		};
		assert_eq!(overloads.len(), 2);
	}

	#[test]
	fn keeps_literal_arguments_distinguishable() {
		let guards = Guards {
			source: "x: Literal[True]\ny: Literal[False]\nz: Literal[3]\nw: Literal[\"\"]\n",
			version: Some((3, 12)),
			platform: Some("linux"),
		};
		let module = StubModule::parse(&guards).unwrap();
		let argument = |name| {
			let Some(Symbol::Variable(declared)) = module.symbols.get(name) else {
				panic!("{name} is not a variable")
			};
			let Some(TypeExpr::Generic(_, arguments)) = &declared.type_expr else {
				panic!("{name} is {:?}", declared.type_expr)
			};
			arguments[0].clone()
		};
		assert_eq!(argument("x"), TypeExpr::Literal("True".into()));
		assert_eq!(argument("y"), TypeExpr::Literal("False".into()));
		assert_eq!(argument("z"), TypeExpr::Literal("3".into()));
		assert_eq!(argument("w"), TypeExpr::Forward("".into()));
	}

	#[test]
	fn ignores_dunder_all() {
		let codecs = parse("codecs", (3, 12), "linux");
		assert!(!codecs.symbols.contains_key("__all__"));
	}

	#[test]
	fn reads_datetime_the_way_the_stub_declares_it() {
		let datetime = parse("datetime", (3, 12), "linux");
		let Some(Symbol::Class(class)) = datetime.symbols.get("datetime") else {
			panic!("datetime is not a class")
		};
		assert_eq!(&*class.bases, &[TypeExpr::Name("date".into())]);

		let Some(Symbol::Variable(min)) = class.members.get("min") else {
			panic!("min is not a variable")
		};
		assert_eq!(
			min.type_expr,
			Some(TypeExpr::Generic(
				"ClassVar".into(),
				[TypeExpr::Name("datetime".into())].into()
			))
		);

		let Some(Symbol::Functions(subtract)) = class.members.get("__sub__") else {
			panic!("__sub__ is not a function")
		};
		assert!(subtract.len() > 1, "{} overloads of __sub__", subtract.len());
		assert!(
			subtract
				.iter()
				.all(|overload| overload.decorators.contains(&"overload".into()))
		);
		assert!(
			subtract
				.iter()
				.any(|overload| overload.returns == Some(TypeExpr::Name("timedelta".into())))
		);

		assert!(!class.members.contains_key("year"), "year belongs to the base class");
		let Some(Symbol::Functions(hour)) = class.members.get("hour") else {
			panic!("hour is {:?}", class.members.get("hour"))
		};
		assert_eq!(&*hour[0].decorators, &["property".into()]);
		assert_eq!(hour[0].returns, Some(TypeExpr::Name("int".into())));

		let Some(Symbol::Class(date)) = datetime.symbols.get("date") else {
			panic!("date is not a class")
		};
		assert!(matches!(date.members.get("year"), Some(Symbol::Functions(_))));

		assert!(datetime.imports.iter().any(|import| &*import.module == "typing"));
	}

	#[test]
	fn records_star_imports_as_their_own_edge() {
		let abc = parse("collections.abc", (3, 12), "linux");
		assert_eq!(&*abc.star_imports, &["_collections_abc".into()]);
		assert!(abc.symbols.is_empty());

		let path = parse("os.path", (3, 12), "linux");
		assert_eq!(&*path.star_imports, &["posixpath".into()]);
		assert!(path.symbols.is_empty());
	}

	#[test]
	fn spans_the_declaration_of_every_symbol() {
		let source = "x: int = 1\n\ndef bake(dough): ...\n\nclass Oven:\n\tdef heat(self): ...\n\nAlias = Oven\n";
		let parsed = StubModule::parse(&Guards {
			source,
			version: None,
			platform: None,
		})
		.unwrap();
		let spanned = |name: &str| Some(&source[parsed.symbols.get(name)?.range()]);

		assert_eq!(spanned("x"), Some("x: int = 1"));
		assert_eq!(spanned("bake"), Some("def bake(dough): ..."));
		assert_eq!(spanned("Oven"), Some("class Oven:\n\tdef heat(self): ..."));
		assert_eq!(spanned("Alias"), Some("Alias = Oven"));
		assert_eq!(spanned("absent"), None);
	}

	#[test]
	fn separates_variables_aliases_and_type_variables() {
		let posixpath = parse("posixpath", (3, 12), "linux");
		assert!(matches!(posixpath.symbols.get("sep"), Some(Symbol::Variable(_))));

		let builtins = parse("builtins", (3, 12), "linux");
		assert!(matches!(builtins.symbols.get("_T"), Some(Symbol::TypeVar(_))));

		let typeshed_internals = parse("_typeshed", (3, 12), "linux");
		let Some(Symbol::Alias(alias)) = typeshed_internals.symbols.get("StrPath") else {
			panic!("StrPath is {:?}", typeshed_internals.symbols.get("StrPath"))
		};
		assert!(
			matches!(alias.type_expr, Some(TypeExpr::Union(_))),
			"{:?}",
			alias.type_expr
		);
	}
}
