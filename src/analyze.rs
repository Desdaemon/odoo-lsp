//! Methods related to type analysis. The two most important methods are
//! [`Index::model_of_range`] and [`Index::type_of`].

use std::{borrow::Cow, ops::ControlFlow, path::PathBuf, sync::Arc};

use fomat_macros::fomat;
use lasso::Spur;
use ropey::Rope;
use scopeguard::defer;
use tracing::instrument;
use tree_sitter::{Node, Parser, QueryCursor, StreamingIterator};

use crate::index::{_G, _R, Index, Symbol};
use crate::model::{Evaluated, Method, ModelName, PropertyInfo};
use crate::prelude::*;
use crate::python::PyImports;
use crate::test_utils;
use crate::{ImStr, dig, format_loc};
use ts_macros::query;

mod scope;
pub use scope::Scope;
pub(crate) use stub_types::{
	Access, Binding, Declaration, ModuleBinding, SourceNames, StubSignature, declaration_at, declaration_of,
	declared_type, declaring_member, member_declaration, method_signatures, resolved_declaration,
};

macro_rules! _C {
	($name:expr) => {
		$crate::analyze::Type::Class($crate::analyze::ReifiedClass(
			$crate::analyze::ClassId::new($name),
			Default::default(),
		))
	};
	($name:expr, $($arg:expr),+ $(,)?) => {
		$crate::analyze::Type::Class($crate::analyze::ReifiedClass(
			$crate::analyze::ClassId::new($name),
			[$($arg),+].into(),
		))
	};
}

macro_rules! _T {
	($model:literal) => {
		$crate::analyze::type_cache().get_or_intern(Type::Model($model.into()))
	};
	($expr:expr) => {
		$crate::analyze::type_cache().get_or_intern($expr)
	};
}

macro_rules! _TR {
	($expr:expr) => {
		$crate::analyze::type_cache().resolve($expr)
	};
}

mod calls;
mod field_site;
mod mixins;
mod recordset;
mod stub_types;
mod types;
pub use calls::{Aggregate, parse_aggregate_spec};
pub use field_site::{DOTTED_GROUPBY, FieldArgument, FieldSite};
pub use mixins::{MethodMembers, MixinDefinition, MixinGap, ModelCall, UnknownMember};
pub use recordset::{Availability, FORM_METHODS, MemberType, RECORDSET_MEMBERS, RecordsetMember, Series};
use recordset::{recordset_call, recordset_member, recordset_member_in_series};
pub use types::{
	ClassId, DictKey, FunctionParam, Properties, ReifiedClass, Type, TypeArguments, TypeCache, TypeId, class,
	type_cache,
};
use types::{PrepareCallScopeError, builtin_attribute_type, class_of};

fn overridden_series(call: Node<'_>, contents: &str) -> Option<Series> {
	let callee = call.python_nth_named_child::<0>()?;
	if callee.kind() != "identifier" || &contents[callee.byte_range()] != "__odoolsp_override" {
		return None;
	}
	let arguments = call.python_nth_named_child::<1>()?;
	let mut cursor = arguments.walk();
	let mut numbers = arguments
		.named_children(&mut cursor)
		.filter(|argument| argument.kind() == "integer")
		.map(|argument| contents[argument.byte_range()].parse().ok());
	Some(Series(numbers.next()??, numbers.next()??))
}

pub fn series_of_release(source: &str) -> Option<Series> {
	let mut parser = Parser::new();
	parser.set_language(&tree_sitter_python::LANGUAGE.into()).ok()?;
	let tree = parser.parse(source, None)?;
	let root = tree.root_node();
	let mut statements = root.walk();
	let version_info = root.named_children(&mut statements).find_map(|statement| {
		let assignment = statement.python_nth_named_child::<0>()?;
		let left = assignment.child_by_field_name("left")?;
		(&source[left.byte_range()] == "version_info").then_some(())?;
		assignment.child_by_field_name("right")
	})?;
	let mut elements = version_info.walk();
	let mut numbers = (version_info.named_children(&mut elements))
		.filter(|element| element.kind() == "integer")
		.map(|element| source[element.byte_range()].parse().ok());
	Some(Series(numbers.next()??, numbers.next()??))
}

pub fn normalize<'r, 'n>(node: &'r mut Node<'n>) -> &'r mut Node<'n> {
	let mut cursor = node.walk();
	while matches!(
		node.kind(),
		"expression_statement" | "parenthesized_expression" | "module"
	) {
		let Some(child) = node.named_children(&mut cursor).find(|child| child.kind() != "comment") else {
			break;
		};
		*node = child;
	}
	node
}

#[rustfmt::skip]
query! {
	MappedCall(Callee, Iter);
((call
  (attribute (_) @CALLEE (identifier) @_mapped)
  (argument_list [
    (lambda (lambda_parameters . (identifier) @ITER))
    (keyword_argument
      (identifier) @_func
      (lambda (lambda_parameters . (identifier) @ITER)))]))
  (#match? @_func "^(func|key)$")
  (#match? @_mapped "^(mapp|filter|sort|group)ed$"))
}

#[rustfmt::skip]
query! {
	PythonBuiltinCall(AppendList, AppendMap, AppendMapKey, AppendValue, UpdateMap, UpdateArgs,
		SetdefaultMap, SetdefaultKey, SetdefaultValue);
// value.append(...) OR value['foobar'].append(...)
(call
  (attribute
    (subscript value: (identifier) @APPEND_MAP subscript: (_) @APPEND_MAP_KEY)
    (identifier) @_append)
  (argument_list . (_) @APPEND_VALUE)
  (#eq? @_append "append"))

(call
  (attribute
    (identifier) @APPEND_LIST
    (identifier) @_append)
  (argument_list . (_) @APPEND_VALUE)
  (#eq? @_append "append"))

// value.update(...)
(call
  (attribute
  	(identifier) @UPDATE_MAP
  	(identifier) @_update)
  (argument_list) @UPDATE_ARGS
  (#eq? @_update "update"))

// value.setdefault(key, default)
(call
  (attribute
  	(identifier) @SETDEFAULT_MAP
  	(identifier) @_setdefault)
  (argument_list . (_) @SETDEFAULT_KEY . (_) @SETDEFAULT_VALUE)
  (#eq? @_setdefault "setdefault"))
}

pub type ScopeControlFlow = ControlFlow<Option<Scope>, bool>;
impl Index {
	#[inline]
	pub fn model_of_range(&self, node: Node<'_>, range: ByteRange, contents: &str) -> Option<ModelName> {
		let (type_at_cursor, scope) = self.type_of_range(node, range, contents)?;
		self.try_resolve_model(_TR!(type_at_cursor), &scope)
	}
	pub fn type_of_range(&self, root: Node<'_>, range: ByteRange, contents: &str) -> Option<(TypeId, Scope)> {
		let anchor = determine_scope(root, contents, range.start.0)?;
		let scope_node = anchor.scope_node();
		let scope = scope_with_receiver(&anchor, contents);
		// TODO: a field declaration names its own type
		let node_at_cursor = scope_node.descendant_for_byte_range(range.start.0, range.end.0)?;
		if node_at_cursor.kind() == "identifier" && scope_node.child_by_field_name("name") == Some(node_at_cursor) {
			let (model, _) = anchor.model_receiver(contents)?;
			return Some((
				_T!(Type::Method(
					_T!(Type::Model(model.into())),
					contents[node_at_cursor.byte_range()].into()
				)),
				scope,
			));
		}
		self.type_of_node(Some(scope), scope_node, range, contents)
	}
	pub fn scope_at(&self, root: Node<'_>, offset: usize, contents: &str) -> Option<Scope> {
		let anchor = determine_scope(root, contents, offset)?;
		let scope_node = anchor.scope_node();
		let mut scope =
			self.build_scope_to_offset(scope_with_receiver(&anchor, contents), scope_node, offset, contents);
		for name in bound_names(scope_node, offset, contents) {
			if scope.get(name.as_str()).is_none() {
				scope.insert(name, _T!(Type::Value));
			}
		}
		Some(scope)
	}
	pub fn type_of_node(
		&self,
		scope: Option<Scope>,
		node: Node<'_>,
		range: ByteRange,
		contents: &str,
	) -> Option<(TypeId, Scope)> {
		let scope = self.build_scope_to_offset(scope.unwrap_or_default(), node, range.end.0, contents);
		let node_at_cursor = node.descendant_for_byte_range(range.start.0, range.end.0)?;
		let type_at_cursor = self.type_of(node_at_cursor, &scope, contents)?;
		Some((type_at_cursor, scope))
	}
	fn build_scope_to_offset(&self, mut scope: Scope, scope_node: Node<'_>, offset: usize, contents: &str) -> Scope {
		scope.parse_source_names_once(contents);
		let (outer, walked) = Self::walk_scope(scope_node, Some(scope), |scope, node| {
			self.build_scope(scope, node, offset, contents)
		});
		walked.unwrap_or(outer)
	}
	/// Builds the scope up to `offset`, in bytes.
	///
	/// #### About [ScopeControlFlow]
	/// This is one of the rare occasions where [ControlFlow] is used. It is similar to
	/// [Result] in that the try-operator (?) can be used to end iteration on a
	/// [ControlFlow::Break]. Otherwise, [ControlFlow::Continue] has a continuation value
	/// that must be passed up the chain, since it indicates whether [Scope::enter] was called.
	pub fn build_scope(&self, scope: &mut Scope, node: Node, offset: usize, contents: &str) -> ScopeControlFlow {
		scope.parse_source_names_once(contents);
		if node.start_byte() > offset {
			return ControlFlow::Break(Some(core::mem::take(scope)));
		}
		match node.kind() {
			"import_statement" | "import_from_statement" => {
				if let Some(stubs) = self.stubs.get() {
					for (bound_name, qualified_path) in imported_bindings(node, contents) {
						if let Some(type_) = stub_types::type_of_qualified_name(stubs, &qualified_path) {
							scope.insert(bound_name.to_string(), _T!(type_));
						}
					}
				}
			}
			"assignment" | "named_expression" => {
				// (_ left right)
				let lhs = node.python_nth_named_child::<0>().unwrap();
				if lhs.kind() == "identifier"
					&& let rhs = lhs.python_next_named_sibling().expect(format_loc!("rhs"))
					&& let Some(id) = self.type_of(rhs, scope, contents)
				{
					let lhs = &contents[lhs.byte_range()];
					scope.insert(lhs.to_string(), id);
				} else if lhs.kind() == "subscript"
					&& let Some(map) = lhs
						.child_by_field_name("value")
						.filter(|map| map.kind() == "identifier")
					&& let Some(key) = lhs.child_by_field_name("subscript")
					&& let Some(rhs) = lhs.python_next_named_sibling()
				{
					let value = self.type_of(rhs, scope, contents).unwrap_or_else(|| _T!(Type::Value));
					let literal_key = dig!(key, string_content[1]).map(|key| &contents[key.byte_range()]);
					let key = self.type_of(key, scope, contents);
					scope.edit_variable(&contents[map.byte_range()], |type_| {
						assign_into_map(type_, literal_key, key, value)
					});
				} else if lhs.kind() == "pattern_list"
					&& let Some(rhs) = lhs.python_next_named_sibling()
					&& let Some(type_) = self.type_of(rhs, scope, contents)
				{
					self.destructure_into_patternlist_like(lhs, type_, scope, contents);
				}
			}
			"for_statement" => {
				// (for_statement left right body)
				scope.enter(true);
				let lhs = node.python_nth_named_child::<0>().unwrap();

				if let Some(rhs) = lhs.python_next_named_sibling()
					&& let Some(type_) = self.type_of(rhs, scope, contents)
					&& let Some(inner) = self.type_of_iterable(type_)
				{
					self.destructure_into_patternlist_like(lhs, inner, scope, contents);
				}
				return ControlFlow::Continue(true);
			}
			"function_definition" => {
				let mut inherit_super = false;
				let mut node = node;
				while let Some(parent) = node.parent() {
					match parent.kind() {
						"decorated_definition" => {
							node = parent;
							continue;
						}
						"block" => inherit_super = parent.parent().is_some_and(|gp| gp.kind() == "class_definition"),
						_ => {}
					}
					break;
				}
				scope.enter(inherit_super);
				return ControlFlow::Continue(true);
			}
			"list_comprehension" | "set_comprehension" | "dictionary_comprehension" | "generator_expression"
				if node.byte_range().contains(&offset) =>
			{
				// (_ body: _ (for_in_clause left: _ right: _))
				let for_in = node.python_nth_named_child::<1>().unwrap();
				if let Some(lhs) = for_in.child_by_field_name("left")
					&& let Some(rhs) = for_in.child_by_field_name("right")
					&& let Some(tid) = self.type_of(rhs, scope, contents)
					&& let Some(inner) = self.type_of_iterable(tid)
				{
					self.destructure_into_patternlist_like(lhs, inner, scope, contents);
				}
			}
			"call" if node.byte_range().contains_end(offset) => {
				// model.{mapped,filtered,sorted,*}(lambda rec: ..)
				let query = MappedCall::query();
				let mut cursor = QueryCursor::new();
				let mut matches = cursor.matches(query, node, contents.as_bytes());
				if let Some(mapped_call) = matches.next()
					&& let callee = mapped_call
						.nodes_for_capture_index(MappedCall::Callee as _)
						.next()
						.unwrap()
					&& let Some(tid) = self.type_of(callee, scope, contents)
				{
					let iter = mapped_call
						.nodes_for_capture_index(MappedCall::Iter as _)
						.next()
						.unwrap();
					let iter = &contents[iter.byte_range()];
					scope.insert(iter.to_string(), tid);
				}
			}
			"call" => {
				let query = PythonBuiltinCall::query();
				let mut cursor = QueryCursor::new();
				let mut matches = cursor.matches(query, node, contents.as_bytes());
				let Some(call) = matches.next() else {
					return ControlFlow::Continue(false);
				};
				if let Some(value) = call.nodes_for_capture_index(PythonBuiltinCall::AppendValue as _).next()
					&& let Some(tid) = self.type_of(value, scope, contents)
				{
					if let Some(list) = call.nodes_for_capture_index(PythonBuiltinCall::AppendList as _).next() {
						scope.edit_variable(&contents[list.byte_range()], |type_| {
							let Type::Class(ReifiedClass(class, arguments)) = type_ else {
								return false;
							};
							if !class.has_qualified_name(class::LIST) || !arguments.is_empty() {
								return false;
							}
							*arguments = [tid].into();
							true
						});
					} else if let Some(map) = call.nodes_for_capture_index(PythonBuiltinCall::AppendMap as _).next() {
						let Some(key) = call
							.nodes_for_capture_index(PythonBuiltinCall::AppendMapKey as _)
							.next()
						else {
							return ControlFlow::Continue(false);
						};
						let literal_key = dig!(key, string_content[1]).map(|key| &contents[key.byte_range()]);
						let key = self.type_of(key, scope, contents);

						scope.edit_variable(&contents[map.byte_range()], |type_| match type_ {
							Type::DictBag(properties) => {
								literal_key.is_some_and(|literal| append_into_bag(properties, literal, tid))
							}
							Type::Class(ReifiedClass(class, arguments)) if class.has_qualified_name(class::DICT) => {
								append_into_dict(arguments, key, tid)
							}
							_ => false,
						});
					}
				} else if let Some(map) = call.nodes_for_capture_index(PythonBuiltinCall::UpdateMap as _).next() {
					let Some(args) = call.nodes_for_capture_index(PythonBuiltinCall::UpdateArgs as _).next() else {
						return ControlFlow::Continue(false);
					};

					let mut properties = Properties::default();
					let mut cursor = args.walk();
					let mut children = args.named_children(&mut cursor).peekable();
					if let Some(first) = children.peek()
						&& let Some(tid) = self.type_of(*first, scope, contents)
						&& let Type::DictBag(update_props) = _TR!(tid)
					{
						properties.merge(update_props);
						children.next();
					}

					for arg in children {
						if let Some((arg, value)) = arg.as_keyword_argument() {
							let key = &contents[arg.byte_range()];
							let type_ = self.type_of(value, scope, contents).unwrap_or_else(|| _T!(Type::Value));
							properties.set_key(key.into(), type_);
						} else if arg.kind() == "dictionary_splat"
							&& let Some(value) = arg.python_nth_named_child::<0>()
							&& let Some(tid) = self.type_of(value, scope, contents)
							&& let Type::DictBag(update_props) = _TR!(tid)
						{
							properties.merge(update_props);
						}
					}

					scope.edit_variable(&contents[map.byte_range()], |type_| {
						let mut ascribed = false;
						for (key, value) in properties.splay() {
							let (literal, key) = match key {
								DictKey::String(literal) => (Some(literal.as_str()), Some(_T!(_C!(class::STR)))),
								DictKey::Type(key) => (None, Some(*key)),
							};
							ascribed |= assign_into_map(type_, literal, key, *value);
						}
						ascribed
					});
				} else if let Some(map) = call
					.nodes_for_capture_index(PythonBuiltinCall::SetdefaultMap as _)
					.next()
				{
					let Some(key) = call
						.nodes_for_capture_index(PythonBuiltinCall::SetdefaultKey as _)
						.next()
					else {
						return ControlFlow::Continue(false);
					};
					let Some(value) = call
						.nodes_for_capture_index(PythonBuiltinCall::SetdefaultValue as _)
						.next()
					else {
						return ControlFlow::Continue(false);
					};
					let value = self.type_of(value, scope, contents).unwrap_or_else(|| _T!(Type::Value));
					let literal_key = dig!(key, string_content[1]).map(|key| &contents[key.byte_range()]);
					let key = self.type_of(key, scope, contents);
					scope.edit_variable(&contents[map.byte_range()], |type_| {
						assign_into_map(type_, literal_key, key, value)
					});
				}
			}
			"with_statement" => {
				if let Some(call) = dig!(node, with_clause.with_item.call)
					&& let Some(series) = overridden_series(call, contents)
				{
					scope.enter(false);
					scope.series = Some(series);
					return ControlFlow::Continue(true);
				}
				// with Form(self.env['..']) as alias:
				// TODO: Support more structures as needed
				// (with_statement
				// 	 (with_clause
				//     (with_item
				//       (as_pattern
				//         (call (identifier) ..)
				//         (as_pattern_target (identifier))))))
				if let Some(value) = dig!(node, with_clause.with_item.as_pattern.call)
					&& let Some(target) = value.python_next_named_sibling()
					&& target.kind() == "as_pattern_target"
					&& let Some(alias) = dig!(target, identifier)
					&& let Some(callee) = value.python_nth_named_child::<0>()
				{
					// TODO: Remove this hardcoded case
					if callee.kind() == "identifier"
						&& "Form" == &contents[callee.byte_range()]
						&& let Some(first_arg) = dig!(value, [1].[0])
						&& let Some(type_) = self.type_of(first_arg, scope, contents)
					{
						let alias = &contents[alias.byte_range()];
						scope.insert(alias.to_string(), type_);
					} else if let Some(type_) = self.type_of(value, scope, contents) {
						let alias = &contents[alias.byte_range()];
						scope.insert(alias.to_string(), type_);
					}
				}
			}
			_ => {}
		}

		ControlFlow::Continue(false)
	}
	/// [Type::Value] is not returned by this method.
	pub fn type_of(&self, mut node: Node, scope: &Scope, contents: &str) -> Option<TypeId> {
		// What contributes to value types?
		// 1. *.env['foo'] => Model('foo')
		// 2. *.env.ref(<record-id>) => Model(<model of record-id>)

		// What preserves value types?
		// 1. for foo in bar;
		//    bar: 't => foo: 't
		// 2. foo = bar;
		//    bar: 't => foo: 't (and various other operators)
		// 3. foo.sudo();
		//    foo: 't => foo.sudo(): 't
		//    sudo, with_user, with_env, with_context, ..
		// 4. [foo for foo in bar];
		//    bar: 't => foo: 't
		// 5: foo[..]
		//    foo: 't => foo[..]: 't

		// What transforms value types?
		// 1. foo.bar;
		//    foo: Model('t) => bar: Model('t).field('bar')
		// 2. foo.mapped('..')
		//    foo: Model('t) => _: Model('t).mapped('..')
		// 3. foo.mapped(lambda rec: 't): 't
		#[cfg(debug_assertions)]
		if node.byte_range().len() <= 64 {
			tracing::trace!("type_of {} '{}'", node.kind(), &contents[node.byte_range()]);
		} else {
			tracing::trace!("type_of {} range={:?}", node.kind(), node.byte_range());
		}
		match normalize(&mut node).kind() {
			"subscript" => {
				let lhs = node.child_by_field_name("value")?;
				let rhs = node.child_by_field_name("subscript")?;
				let obj_ty = self.type_of(lhs, scope, contents)?;
				match _TR!(obj_ty) {
					Type::Env if rhs.kind() == "string" => {
						Some(_T!(Type::Model(contents[rhs.byte_range().shrink(1)].into())))
					}
					Type::Env => Some(_T!["unknown"]),
					Type::Model(_) => Some(obj_ty),
					Type::Class(ReifiedClass(class, arguments))
						if class.has_qualified_name(class::DICT) && arguments.len() == 2 =>
					{
						let rhs = self.type_of(rhs, scope, contents);
						// FIXME: We trust that the user makes the correct judgment here and returns the type requested.
						rhs.is_none_or(|rhs| rhs == arguments[0]).then_some(arguments[1])
					}
					Type::DictBag(properties) => {
						// compare by key
						if let Some(rhs) = dig!(rhs, string_content[1]) {
							let rhs = &contents[rhs.byte_range()];
							for (key, value) in properties.splay() {
								match key {
									DictKey::String(key) if key.as_str() == rhs => {
										return Some(*value);
									}
									DictKey::String(_) | DictKey::Type(_) => {}
								}
							}
							return None;
						}

						// compare by type
						let rhs = self.type_of(rhs, scope, contents)?;
						for (key, value) in properties.splay() {
							match key {
								DictKey::Type(key) if *key == rhs => return Some(*value),
								DictKey::Type(_) | DictKey::String(_) => {}
							}
						}

						None
					}
					// FIXME: Again, just trust that the user is doing the right thing.
					Type::Class(ReifiedClass(class, arguments)) if class.has_qualified_name(class::LIST) => {
						arguments.first().copied()
					}
					_ => None,
				}
			}
			"attribute" => self.type_of_attribute_node(node, scope, contents),
			"identifier" => {
				if let Some(parent) = node.parent()
					&& parent.kind() == "attribute"
					&& parent.python_nth_named_child::<0>().unwrap() != node
				{
					return self.type_of_attribute_node(parent, scope, contents);
				}

				let key = &contents[node.byte_range()];
				if key == "super" {
					return Some(_T!(Type::Super));
				}
				if let Some(tid) = scope.get(key) {
					return Some(tid);
				}
				if key == "request" {
					return Some(_T!(Type::HttpRequest));
				}
				let declared = declared_type(self.stubs.get()?, scope.names()?, key)?;
				Some(_T!(declared))
			}
			"assignment" => {
				let rhs = node.python_nth_named_child::<1>()?;
				self.type_of(rhs, scope, contents)
			}
			"call" => self.type_of_call_node(node, scope, contents),
			"binary_operator" | "boolean_operator" => {
				// (_ left right)
				let Some(left) = node
					.child_by_field_name("left")
					.and_then(|left| self.type_of(left, scope, contents))
				else {
					return self.type_of(node.child_by_field_name("right")?, scope, contents);
				};
				let operated = || {
					let class = _TR!(left).instance_class()?;
					let dunder = binary_dunder_of(node.child_by_field_name("operator")?.kind())?;
					let right = self.type_of(node.child_by_field_name("right")?, scope, contents);
					let returns =
						stub_types::eval_call_rtype(self.stubs.get()?, class, dunder, &[right], Access::OnInstance)?;
					Some(_T!(returns))
				};
				operated().or(Some(left))
			}
			"unary_operator" => {
				let operand = node.child_by_field_name("argument")?;
				let operand = self.type_of(operand, scope, contents)?;
				let operated = || {
					let class = _TR!(operand).instance_class()?;
					let dunder = unary_dunder_of(node.child_by_field_name("operator")?.kind())?;
					let returns =
						stub_types::eval_call_rtype(self.stubs.get()?, class, dunder, &[], Access::OnInstance)?;
					Some(_T!(returns))
				};
				operated().or(Some(operand))
			}
			"not_operator" => Some(_T!(_C!(class::BOOL))),
			"conditional_expression" => {
				// a if b else c
				let ty = node
					.python_nth_named_child::<0>()
					.and_then(|child| self.type_of(child, scope, contents));
				ty.or_else(|| {
					node.python_nth_named_child::<2>()
						.and_then(|child| self.type_of(child, scope, contents))
				})
			}
			"dictionary_comprehension" => {
				let pair = dig!(node, pair)?;
				let comprehension_scope = self.comprehension_scope(node, scope, contents);
				let pair_scope = comprehension_scope.as_ref().unwrap_or(scope);
				let lhs = pair
					.python_nth_named_child::<0>()
					.and_then(|lhs| self.type_of(lhs, pair_scope, contents));
				let rhs = pair
					.python_nth_named_child::<1>()
					.and_then(|lhs| self.type_of(lhs, pair_scope, contents));
				if lhs.is_some() || rhs.is_some() {
					let value_id = _T!(Type::Value);
					Some(_T!(_C!(class::DICT, lhs.unwrap_or(value_id), rhs.unwrap_or(value_id))))
				} else {
					None
				}
			}
			"dictionary" => {
				let mut properties = Properties::default();
				let mut splatted = None;
				for child in node.named_children(&mut node.walk()) {
					if child.kind() == "pair"
						&& let Some(lhs) = child.child_by_field_name("key")
						&& let Some(rhs) = child.child_by_field_name("value")
					{
						let key = match dig!(lhs, string_content[1]) {
							Some(quoted) => DictKey::String(ImStr::from(&contents[quoted.byte_range()])),
							None if lhs.kind() == "string" => DictKey::String(ImStr::from("")),
							None => match self.type_of(lhs, scope, contents) {
								Some(lhs) => DictKey::Type(lhs),
								None => continue,
							},
						};

						let value = self.type_of(rhs, scope, contents).unwrap_or_else(|| _T!(Type::Value));
						properties.set(key, value);
					} else if child.kind() == "dictionary_splat"
						&& let Some(splat) = child.python_nth_named_child::<0>()
						&& let Some(splat) = self.type_of(splat, scope, contents)
					{
						match _TR!(splat) {
							Type::DictBag(splat) => properties.merge(splat),
							Type::Class(ReifiedClass(class, arguments))
								if class.has_qualified_name(class::DICT) && arguments.len() == 2 =>
							{
								splatted = Some((arguments[0], arguments[1]));
							}
							_ => {}
						}
					}
				}
				let has_literal_key = properties.splay().iter().any(|(key, _)| key.is_string_literal());
				if has_literal_key {
					return Some(_T!(Type::DictBag(properties)));
				}
				let value_id = _T!(Type::Value);
				let (key, value) = match properties.splay().first() {
					Some((DictKey::Type(key), value)) => (*key, *value),
					_ => splatted.unwrap_or((value_id, value_id)),
				};
				Some(_T!(_C!(class::DICT, key, value)))
			}
			"list" => {
				let element = node
					.named_children(&mut node.walk())
					.find_map(|child| self.type_of(child, scope, contents));
				Some(_T!(class_of(class::LIST, element)))
			}
			"set" => {
				let element = node
					.named_children(&mut node.walk())
					.find_map(|child| self.type_of(child, scope, contents));
				Some(_T!(class_of(class::SET, element)))
			}
			"set_comprehension" => {
				let body = node.python_nth_named_child::<0>()?;
				let comprehension_scope = self.comprehension_scope(node, scope, contents)?;
				let element = self.type_of(body, &comprehension_scope, contents);
				Some(_T!(class_of(class::SET, element)))
			}
			"expression_list" | "tuple" => {
				let mut cursor = node.walk();
				let value_id = _T!(Type::Value);
				let tuple = node.named_children(&mut cursor).filter_map(|child| {
					if child.kind() == "comment" {
						return None;
					}
					Some(self.type_of(child, scope, contents).unwrap_or(value_id))
				});
				Some(_T!(Type::Tuple(tuple.collect())))
			}
			"generator_expression" => {
				let body = node.python_nth_named_child::<0>()?;
				let comprehension_scope = self.comprehension_scope(node, scope, contents)?;
				let body_ty = self.type_of(body, &comprehension_scope, contents);
				Some(_T!(class_of(class::ITERABLE, body_ty)))
			}
			"string" => Some(_T!(_C!(string_literal_class(&contents[node.byte_range()])))),
			"integer" => Some(_T!(_C!(class::INT))),
			"float" => Some(_T!(_C!(class::FLOAT))),
			"true" | "false" | "comparison_operator" => Some(_T!(_C!(class::BOOL))),
			_ => None,
		}
	}
	pub(crate) fn type_of_iterable(&self, tid: TypeId) -> Option<TypeId> {
		match _TR!(tid) {
			Type::Model(_) => Some(tid),
			Type::Class(ReifiedClass(class, arguments))
				if matches!(
					class.qualified_name(),
					class::LIST | class::SET | class::FROZENSET | class::ITERABLE
				) =>
			{
				arguments.first().copied()
			}
			Type::Class(class) => self.stub_element_type(class),
			// TODO: tuple -> union
			Type::Env
			| Type::ModelFn(_)
			| Type::Super
			| Type::Method(..)
			| Type::Callable(_)
			| Type::HttpRequest
			| Type::ClassObject(_)
			| Type::Module(_)
			| Type::DictBag(_)
			| Type::Tuple(_)
			| Type::Value => None,
		}
	}
	fn stub_element_type(&self, class: &ReifiedClass) -> Option<TypeId> {
		let stubs = self.stubs.get()?;
		let Type::Class(iterator) = stub_types::eval_call_rtype(stubs, class, "__iter__", &[], Access::OnInstance)?
		else {
			return None;
		};
		let element = stub_types::eval_call_rtype(stubs, &iterator, "__next__", &[], Access::OnInstance)?;
		Some(_T!(element))
	}
	fn comprehension_scope(&self, node: Node, scope: &Scope, contents: &str) -> Option<Scope> {
		let for_in = dig!(node, for_in_clause[1])?;
		let lhs = for_in.child_by_field_name("left")?;
		let rhs = for_in.child_by_field_name("right")?;
		let iter_ty = self.type_of(rhs, scope, contents)?;
		let inner = self.type_of_iterable(iter_ty)?;
		let mut comprehension_scope = Scope::new(Some(scope.clone()));
		self.destructure_into_patternlist_like(lhs, inner, &mut comprehension_scope, contents);
		Some(comprehension_scope)
	}
	fn wrap_in_container<F: FnOnce(Type) -> Type>(type_: Type, producer: F) -> Type {
		match type_ {
			Type::Model(..) => type_,
			_ => producer(type_),
		}
	}
	#[instrument(level = "debug", skip_all, ret(level = "debug"))]
	fn type_of_attribute_node(&self, attribute: Node<'_>, scope: &Scope, contents: &str) -> Option<TypeId> {
		let lhs = attribute.python_nth_named_child::<0>()?;
		let lhsid = self.type_of(lhs, scope, contents)?;
		let lhs = _TR!(lhsid);
		let rhs = attribute.python_nth_named_child::<1>()?;
		let attrname = &contents[rhs.byte_range()];
		match &contents[rhs.byte_range()] {
			"__class__" if matches!(lhs, Type::Model(..)) => Some(lhs.clone()),
			"mapped" | "grouped" | "_read_group" | "read" => {
				let model = self.try_resolve_model(lhs, scope)?;
				Some(Type::Method(_T!(Type::Model(_R(model).into())), attrname.into()))
			}
			dict_method @ ("items" | "get" | "setdefault") if lhs.is_dictlike() => {
				Some(Type::Method(lhsid, dict_method.into()))
			}
			func if FORM_METHODS.contains(func) => self
				.try_resolve_model(lhs, scope)
				.map(|model| Type::ModelFn(_R(model).into())),
			ident if rhs.kind() == "identifier" => self.type_of_attribute(lhs, ident, scope),
			_ => None,
		}
		.map(|it| _T!(it))
	}
	#[instrument(level = "trace", skip_all, fields(attr=attr), ret)]
	pub fn type_of_attribute(&self, type_: &Type, attr: &str, scope: &Scope) -> Option<Type> {
		if let Some(hooked) = builtin_attribute_type(type_, attr) {
			return Some(hooked);
		}
		if let Type::Module(module) = type_ {
			return stub_types::type_of_qualified_name(self.stubs.get()?, &format!("{module}.{attr}"));
		}
		let Some(model) = self.try_resolve_model(type_, scope) else {
			let (class, access) = type_.accessed_class()?;
			return stub_types::attribute_of(self.stubs.get()?, class, attr, access);
		};
		let model_entry = self.models.populate_properties(model, None)?;
		if let Some(attr_key) = _G(attr)
			&& let Some(attr_kind) = model_entry.prop_kind(attr_key)
		{
			match attr_kind {
				PropertyInfo::Field(type_) => {
					drop(model_entry);
					if let Some(relation) = self.models.resolve_related_field(attr_key.into(), model.into()) {
						return Some(Type::Model(_R(relation).into()));
					}

					match _R(type_) {
						"Selection" | "Char" | "Text" | "Html" => Some(_C!(class::STR)),
						"Integer" => Some(_C!(class::INT)),
						"Float" | "Monetary" => Some(_C!(class::FLOAT)),
						"Date" => Some(_C!(class::DATE)),
						"Datetime" => Some(_C!(class::DATETIME)),
						_ => None,
					}
				}
				PropertyInfo::Method => Some(Type::Method(_T!(Type::Model(_R(model).into())), attr.into())),
				PropertyInfo::Property => {
					drop(model_entry);
					recordset_member(model, attr, self.series_at(scope)).or_else(|| {
						let getter = self.eval_method_rtype(attr_key.into(), model.into(), None)?;
						Some(_TR!(getter).clone())
					})
				}
				// TODO: type a class attribute from its value through the stubs
				PropertyInfo::ClassAttribute => {
					drop(model_entry);
					recordset_member(model, attr, self.series_at(scope))
				}
			}
		} else {
			recordset_member(model, attr, self.series_at(scope))
		}
	}
	pub(crate) fn series_at(&self, scope: &Scope) -> Option<Series> {
		scope.series.or_else(|| self.odoo_series())
	}
	pub(crate) fn series_enclosing(&self, node: Node<'_>, contents: &str) -> Option<Series> {
		let mut ancestors = core::iter::successors(Some(node), |node| node.parent());
		ancestors
			.find_map(|ancestor| match ancestor.kind() {
				"with_statement" => overridden_series(dig!(ancestor, with_clause.with_item.call)?, contents),
				_ => None,
			})
			.or_else(|| self.odoo_series())
	}
	pub fn has_attribute(&self, type_: &Type, attr: &str, scope: &Scope) -> bool {
		(|| -> Option<()> {
			let model = self.try_resolve_model(type_, scope)?;
			if builtin_attribute_type(type_, attr).is_some()
				|| recordset_member_in_series(attr, self.series_at(scope)).is_some()
			{
				return Some(());
			}
			let entry = self.models.populate_properties(model, None)?;
			let attr = _G(attr)?;
			entry.prop_kind(attr).map(|_| ())
		})()
		.is_some()
	}
	/// Call this method if it's unclear whether `type_` is a [`Type::Model`] and you just want the model's name.
	pub fn try_resolve_model(&self, type_: &Type, scope: &Scope) -> Option<ModelName> {
		match type_ {
			Type::Super => self.try_resolve_model(scope.resolve(scope.super_.as_deref()?)?, scope),
			type_ => type_.model(),
		}
	}
	#[inline]
	pub fn type_display(&self, type_: TypeId) -> Option<String> {
		self.type_display_indent(type_, 0)
	}
	fn type_display_indent(&self, type_: TypeId, indent: usize) -> Option<String> {
		match _TR!(type_) {
			Type::DictBag(properties) => {
				let preindent = " ".repeat(indent + 2);
				let empty_properties = properties.is_empty();
				let properties_fragment = fomat! {
					for (key, value) in properties.splay() {
						(preindent)
						match key {
							DictKey::String(key) => { "\"" (key) "\"" }
							DictKey::Type(key) if key.is_dictlike() => { "{...}" }
							DictKey::Type(key) => { (self.type_display_indent(*key, indent + 2).as_deref().unwrap_or("...")) }
						} ": " (self.type_display_indent(*value, indent + 2).as_deref().unwrap_or("..."))
					} sep { ",\n" }
				};
				let unindent = " ".repeat(indent);
				Some(fomat! {
					if !empty_properties {
						"{\n" (properties_fragment) "\n" (unindent) "}"
					} else {
						"{}"
					}
				})
			}
			Type::ClassObject(class) => Some(fomat! {
				"type[" (self.type_display_indent(_T!(Type::Class(class.clone())), indent).as_deref().unwrap_or("Unknown")) "]"
			}),
			Type::Class(ReifiedClass(class, arguments))
				if arguments.iter().all(|argument| _TR!(*argument).is_unknown()) =>
			{
				Some(class.name().to_string())
			}
			Type::Class(ReifiedClass(class, arguments)) => Some(fomat! {
				(class.name()) "["
				for argument in arguments.iter() {
					(self.type_display_indent(*argument, indent).as_deref().unwrap_or("..."))
				} sep { ", " }
				"]"
			}),
			Type::Env => Some("Environment".into()),
			Type::Model(model) => Some(format!(r#"Model["{model}"]"#)),
			Type::Module(module) => Some(format!(r#"Module["{module}"]"#)),
			Type::Tuple(items) => Some(fomat! {
				"tuple["
				for item in items {
					(self.type_display_indent(*item, indent).as_deref().unwrap_or("..."))
				} sep { ", " }
				"]"
			}),
			Type::Callable(returns) => Some(fomat! {
				"Callable[..., " (self.type_display_indent(*returns, indent).as_deref().unwrap_or("Unknown")) "]"
			}),
			Type::Method(receiver, method) => Some(fomat! {
				(self.type_display_indent(*receiver, indent).as_deref().unwrap_or("Unknown")) "." (method)
			}),
			Type::ModelFn(_) | Type::Super | Type::HttpRequest | Type::Value => {
				if cfg!(debug_assertions) {
					Some(format!("{type_:?}"))
				} else {
					None
				}
			}
		}
	}
	/// Iterates depth-first over `node` using [`PreTravel`]. Automatically calls [`Scope::exit`] at suitable points.
	///
	/// [`ControlFlow::Continue`] accepts a boolean to indicate whether [`Scope::enter`] was called.
	///
	/// To accumulate bindings into a scope, use [`Index::build_scope`].
	pub fn walk_scope<T>(
		node: Node,
		scope: Option<Scope>,
		mut step: impl FnMut(&mut Scope, Node) -> ControlFlow<Option<T>, bool>,
	) -> (Scope, Option<T>) {
		let mut scope = scope.unwrap_or_default();
		let mut scope_ends = vec![];
		for node in PreTravel::new(node) {
			if !node.is_named() {
				continue;
			}
			if let Some(&end) = scope_ends.last()
				&& node.start_byte() > end
			{
				scope.exit();
				scope_ends.pop();
			}
			match step(&mut scope, node) {
				ControlFlow::Break(value) => return (scope, value),
				ControlFlow::Continue(entered) => {
					if entered {
						scope_ends.push(node.end_byte());
					}
				}
			}
		}
		(scope, None)
	}
	/// The method a callee names, with its parameters and docstring populated.
	pub fn called_method(&self, callee: TypeId) -> Option<(ModelName, ImStr, Arc<Method>)> {
		let (model, method) = type_cache().resolve(callee).model_method()?;
		let key = _G(method)?;
		let entry = self.models.populate_properties(model, None)?;
		let resolved = entry.methods.as_ref()?.get(&key)?.clone();
		Some((model, method.clone(), resolved))
	}
	/// Resolves the return type of a method as well as populating its arguments and docstring.
	///
	/// `parameters` can be provided using [`Index::prepare_call_scope`].  
	#[instrument(level = "trace", ret, skip(self, model), fields(model = _R(model)))]
	pub fn eval_method_rtype(
		&self,
		method: Symbol<Method>,
		model: Spur,
		parameters: Option<(Vec<ImStr>, Scope)>,
	) -> Option<TypeId> {
		if !EVALUATING.with_borrow_mut(|evaluating| evaluating.insert((model, method))) {
			return None;
		}
		defer! {
			EVALUATING.with_borrow_mut(|evaluating| evaluating.remove(&(model, method)));
		}

		_ = self.models.populate_properties(model.into(), None);
		let model_entry = self.models.get(&model)?;
		let method_obj = model_entry.methods.as_ref()?.get(&method)?;

		let (argnames, mut scope) = parameters.unwrap_or_default();
		let cache_key = argnames
			.into_iter()
			.map(|arg| scope.get(&*arg).unwrap_or_else(|| _T!(Type::Value)))
			.collect::<Vec<_>>();
		match method_obj.eval_cache.get(&cache_key) {
			Some(Evaluated::Returns(tid)) => {
				drop(model_entry);
				return Some(tid);
			}
			Some(Evaluated::Nothing) => {
				drop(model_entry);
				return None;
			}
			None => {}
		}

		// The parse below must not hold a `models` shard guard, or it stalls every writer.
		let location = method_obj.locations.first().cloned();
		drop(model_entry);
		let location = location?;

		let parsed = self.cached_ast(location.path.to_path())?;
		let end_offset: ByteOffset = rope_conv(location.range.end, parsed.rope.slice(..));
		let contents = String::from(parsed.rope.clone());

		let (receiver, fn_scope) = match determine_scope(parsed.tree.root_node(), &contents, end_offset.0)? {
			ScopeAnchor::Method { receiver, function, .. } => (receiver, function),
			ScopeAnchor::Standalone(_) => return None,
		};
		let self_model = Type::Model(_R(model).into());
		scope.super_ = Some(receiver.into());
		scope.insert(receiver.to_string(), _T!(self_model.clone()));
		let type_ = declared_rtype(fn_scope, &contents, &self_model)
			.or_else(|| self.eval_returned_rtype(fn_scope, scope, &contents));

		let mut model = self.models.get_mut(&model)?;
		let method = Arc::make_mut(model.methods.as_mut()?.get_mut(&method)?);

		let docstring = Self::parse_method_docstring(fn_scope, &contents)
			.map(|doc| ImStr::from(Method::postprocess_docstring(doc)));
		method.docstring = docstring;

		let Some(type_) = type_ else {
			if EVALUATING.with_borrow(|evaluating| evaluating.len() == 1) {
				method
					.eval_cache
					.insert(cache_key.into_boxed_slice(), Evaluated::Nothing);
			}
			return None;
		};
		let tid = _T!(type_);
		method
			.eval_cache
			.insert(cache_key.into_boxed_slice(), Evaluated::Returns(tid));
		Some(tid)
	}
	pub(super) fn cached_ast(&self, path: PathBuf) -> Option<Arc<crate::index::AstCacheItem>> {
		if let Some(cached) = self.ast_cache.get(&path) {
			return Some(cached);
		}
		let contents = test_utils::fs::read_to_string(&path).ok()?;
		let rope = Rope::from_str(&contents);
		let mut parser = Parser::new();
		parser.set_language(&tree_sitter_python::LANGUAGE.into()).unwrap();
		let parsed = Arc::new(crate::index::AstCacheItem {
			tree: parser.parse(contents.as_bytes(), None)?,
			rope,
		});
		self.ast_cache.insert(path, parsed.clone());
		Some(parsed)
	}
	pub(super) fn eval_returned_rtype(&self, function: Node, scope: Scope, contents: &str) -> Option<Type> {
		let offset = function.end_byte();
		Self::walk_scope(function, Some(scope), |scope, node| {
			let entered = self.build_scope(scope, node, offset, contents).map_break(|_| None)?;
			if node.kind() != "return_statement" || !belongs_to_function(node, function) {
				return ControlFlow::Continue(entered);
			}
			let Some(child) = node.python_nth_named_child::<0>() else {
				return ControlFlow::Continue(entered);
			};
			let Some(type_) = self.type_of(child, scope, contents) else {
				return ControlFlow::Continue(entered);
			};
			let type_ = _TR!(type_);
			match self.try_resolve_model(type_, scope) {
				Some(resolved) => ControlFlow::Break(Some(Type::Model(ImStr::from(_R(resolved))))),
				None => ControlFlow::Break(Some(type_.clone())),
			}
		})
		.1
	}
	/// `pattern` is `(identifier | pattern_list | tuple_pattern)`, the `a, b` in `for a, b in ...`.
	fn destructure_into_patternlist_like(&self, pattern: Node, tid: TypeId, scope: &mut Scope, contents: &str) {
		if pattern.kind() == "identifier" {
			let name = &contents[pattern.byte_range()];
			scope.insert(name.to_string(), tid);
		} else if matches!(pattern.kind(), "pattern_list" | "tuple_pattern") {
			if let Type::Tuple(inner) = _TR!(tid) {
				let mut inner = inner.iter();
				for child in pattern.named_children(&mut pattern.walk()) {
					if matches!(child.kind(), "identifier" | "tuple_pattern")
						&& let Some(type_) = inner.next()
					{
						self.destructure_into_patternlist_like(child, *type_, scope, contents);
					}
				}
			} else if let Some(inner) = self.type_of_iterable(tid) {
				// spread this type to all params
				for child in pattern.named_children(&mut pattern.walk()) {
					if matches!(child.kind(), "identifier" | "tuple_pattern") {
						self.destructure_into_patternlist_like(child, inner, scope, contents);
					}
				}
			}
		}
	}
	fn parse_method_docstring<'out>(fn_scope: Node, contents: &'out str) -> Option<&'out str> {
		let block = fn_scope.child_by_field_name("body")?;
		dig!(block, expression_statement.string.string_content[1]).map(|node| &contents[node.byte_range()])
	}
}

fn append_into_bag(properties: &mut Properties, key: &str, value: TypeId) -> bool {
	let Some((_, slot)) = properties.splay_mut().iter_mut().find(|(prop, id)| match prop {
		DictKey::String(prop) => prop.as_str() == key && _T!(_C!(class::LIST)) == *id,
		DictKey::Type(_) => false,
	}) else {
		return false;
	};
	*slot = _T!(_C!(class::LIST, value));
	true
}

fn assign_into_map(type_: &mut Type, literal_key: Option<&str>, key: Option<TypeId>, value: TypeId) -> bool {
	match type_ {
		Type::DictBag(properties) => match (literal_key, key) {
			(Some(literal), _) => {
				properties.set_key(literal.into(), value);
				true
			}
			(None, Some(key)) => {
				properties.set(DictKey::Type(key), value);
				true
			}
			(None, None) => false,
		},
		Type::Class(ReifiedClass(class, arguments)) if class.has_qualified_name(class::DICT) => {
			let &[keys, values] = &arguments[..] else {
				return false;
			};
			*arguments = [
				key.map_or(keys, |key| known_type_or(keys, key)),
				known_type_or(values, value),
			]
			.into();
			true
		}
		_ => false,
	}
}

pub(super) fn known_type_or(current: TypeId, fallback: TypeId) -> TypeId {
	match _TR!(current).is_unknown() {
		true => fallback,
		false => current,
	}
}

fn append_into_dict(arguments: &mut TypeArguments, key: Option<TypeId>, value: TypeId) -> bool {
	let &[keys, values] = &arguments[..] else {
		return false;
	};
	let keys = match _TR!(keys) {
		Type::Value => key.unwrap_or(keys),
		_ => keys,
	};
	let appended = Index::wrap_in_container(_TR!(value).clone(), |it| _C!(class::LIST, _T!(it)));
	let values = match _TR!(values) {
		Type::Class(ReifiedClass(class, listed)) if class.has_qualified_name(class::LIST) && listed.is_empty() => {
			_T!(appended)
		}
		_ => values,
	};
	*arguments = [keys, values].into();
	true
}

fn belongs_to_function(mut node: Node, function: Node) -> bool {
	while node.kind() != "function_definition" {
		let Some(parent) = node.parent() else {
			return false;
		};
		node = parent;
	}
	node.id() == function.id()
}

/// Returns `(self_type, fn_scope, self_param)`.
///
/// `fn_scope` is customarily a `function_definition` node.
#[instrument(level = "trace", skip_all, ret)]
fn declared_rtype(fn_scope: Node, contents: &str, self_model: &Type) -> Option<Type> {
	if returns_self_decorator(fn_scope, contents) {
		return Some(self_model.clone());
	}
	let annotation = fn_scope.child_by_field_name("return_type")?;
	type_from_annotation(annotation, contents, self_model, &SourceNames::parse(contents))
}

fn returns_self_decorator(fn_scope: Node, contents: &str) -> bool {
	let Some(decorated) = fn_scope.parent().filter(|node| node.kind() == "decorated_definition") else {
		return false;
	};
	decorated
		.named_children(&mut decorated.walk())
		.filter(|node| node.kind() == "decorator")
		.filter_map(|decorator| dig!(decorator, call))
		.any(|call| {
			dig!(call, attribute.identifier[1]).is_some_and(|name| &contents[name.byte_range()] == "returns")
				&& dig!(call, [1].string.string_content[1]).is_some_and(|arg| &contents[arg.byte_range()] == "self")
		})
}

fn type_from_annotation(annotation: Node, contents: &str, self_model: &Type, names: &SourceNames) -> Option<Type> {
	match annotation.kind() {
		"type" => type_from_annotation(annotation.python_nth_named_child::<0>()?, contents, self_model, names),
		"identifier" | "attribute" => {
			let name = &contents[annotation.byte_range()];
			if name == "Self" {
				return Some(self_model.clone());
			}
			names.qualified_class(name).map(|qualified_name| _C!(&*qualified_name))
		}
		"union_type" | "binary_operator" => annotation
			.named_children(&mut annotation.walk())
			.find_map(|operand| type_from_annotation(operand, contents, self_model, names)),
		"generic_type" => {
			let generic = annotation.python_nth_named_child::<0>()?;
			let arguments = annotation
				.python_nth_named_child::<1>()
				.filter(|node| node.kind() == "type_parameter")
				.map(|parameters| {
					parameters
						.named_children(&mut parameters.walk())
						.map(
							|argument| match type_from_annotation(argument, contents, self_model, names) {
								Some(type_) => _T!(type_),
								None => _T!(Type::Value),
							},
						)
						.collect::<Vec<_>>()
				})
				.unwrap_or_default();
			let generic = &contents[generic.byte_range()];
			match generic.rsplit('.').next()? {
				"list" => Some(class_of(class::LIST, arguments.first().copied())),
				"set" => Some(class_of(class::SET, arguments.first().copied())),
				"frozenset" => Some(class_of(class::FROZENSET, arguments.first().copied())),
				"Iterable" | "Iterator" | "Sequence" => Some(class_of(class::ITERABLE, arguments.first().copied())),
				"dict" if arguments.len() == 2 => Some(_C!(class::DICT, arguments[0], arguments[1])),
				"tuple" => Some(Type::Tuple(arguments)),
				"Optional" => arguments.first().map(|inner| _TR!(*inner).clone()),
				_ => Some(Type::Class(ReifiedClass(
					ClassId::new(&names.qualified_class(generic)?),
					arguments.into_iter().collect(),
				))),
			}
		}
		_ => None,
	}
}

fn binary_dunder_of(operator: &str) -> Option<&'static str> {
	Some(match operator {
		"+" => "__add__",
		"-" => "__sub__",
		"*" => "__mul__",
		"/" => "__truediv__",
		"//" => "__floordiv__",
		"%" => "__mod__",
		"**" => "__pow__",
		"@" => "__matmul__",
		"&" => "__and__",
		"|" => "__or__",
		"^" => "__xor__",
		"<<" => "__lshift__",
		">>" => "__rshift__",
		_ => return None,
	})
}

fn string_literal_class(literal: &str) -> &'static str {
	let prefix = literal.split(['\'', '"']).next().unwrap_or_default();
	match prefix.contains(['b', 'B']) {
		true => class::BYTES,
		false => class::STR,
	}
}

fn unary_dunder_of(operator: &str) -> Option<&'static str> {
	Some(match operator {
		"-" => "__neg__",
		"+" => "__pos__",
		"~" => "__invert__",
		_ => return None,
	})
}

pub fn has_bare_decorator(function: Node, contents: &str, decorator_name: &str) -> bool {
	let Some(decorated) = function.parent().filter(|node| node.kind() == "decorated_definition") else {
		return false;
	};
	decorated
		.named_children(&mut decorated.walk())
		.filter(|node| node.kind() == "decorator")
		.filter_map(|decorator| decorator.python_nth_named_child::<0>())
		.any(|name| name.kind() == "identifier" && &contents[name.byte_range()] == decorator_name)
}

fn is_method_of_class(node: Node) -> bool {
	let owner = match node.parent() {
		Some(parent) if parent.kind() == "decorated_definition" => parent.parent(),
		parent => parent,
	};
	owner.is_some_and(|block| {
		block.kind() == "block" && block.parent().is_some_and(|parent| parent.kind() == "class_definition")
	})
}

fn model_name_of_class<'node>(class: Node<'node>, contents: &str) -> Option<Node<'node>> {
	let body = class.child_by_field_name("body")?;
	body.named_children(&mut body.walk())
		.filter_map(|statement| dig!(statement, assignment))
		.find_map(|assignment| {
			let name = assignment.python_nth_named_child::<0>()?;
			if !matches!(&contents[name.byte_range()], "_name" | "_inherit") {
				return None;
			}
			let value = assignment.child_by_field_name("right")?;
			match value.kind() {
				"string" => Some(value),
				"list" => dig!(value, string),
				_ => None,
			}
		})
}

thread_local! {
	/// A method already under evaluation on this stack; re-entering it would not terminate.
	static EVALUATING: std::cell::RefCell<std::collections::HashSet<(Spur, Symbol<Method>)>> = Default::default();
}

thread_local! {
	static EVALUATING_FUNCTIONS: std::cell::RefCell<std::collections::HashSet<usize>> = Default::default();
}

fn deepest_node_at<'node>(node: Node<'node>, offset: usize) -> Node<'node> {
	let mut deepest = node;
	'descend: loop {
		for child in deepest.named_children(&mut deepest.walk()) {
			if child.byte_range().contains_end(offset) {
				deepest = child;
				continue 'descend;
			}
		}
		return deepest;
	}
}

pub fn method_parameters(function: Node<'_>, contents: &str) -> Option<Box<[FunctionParam]>> {
	Some(function_parameters(function, contents)?.into_iter().skip(1).collect())
}

pub fn function_parameters(function: Node<'_>, contents: &str) -> Option<Vec<FunctionParam>> {
	// python parameters can be delineated by three separators:
	// - parameters before `/` are positional only (`positional_separator`)
	// - parameters between `/` and `*` can be either positional or named
	// - a catch-all positional `*args` (`keyword_separator` or `list_splat_pattern`)
	// - parameters after `*` and before `**` are named (`default_parameter`)
	// - a catch-all named `**kwargs` (`dictionary_splat_pattern` only)
	let params = function.child_by_field_name("parameters")?;
	let mut cursor = params.walk();
	Some(
		params
			.named_children(&mut cursor)
			.filter_map(|param| {
				Some(match param.kind() {
					"identifier" => FunctionParam::Param(ImStr::from(&contents[param.byte_range()])),
					"positional_separator" => FunctionParam::PosEnd,
					"keyword_separator" => FunctionParam::EitherEnd(None),
					"list_splat_pattern" => FunctionParam::EitherEnd(Some(ImStr::from(
						&contents[param.python_nth_named_child::<0>()?.byte_range()],
					))),
					"dictionary_splat_pattern" => FunctionParam::Kwargs("kwargs".into()),
					"default_parameter" => {
						let name = param.python_nth_named_child::<0>()?;
						FunctionParam::Named(ImStr::from(&contents[name.byte_range()]))
					}
					_ => return None,
				})
			})
			.collect(),
	)
}

fn scope_with_receiver(anchor: &ScopeAnchor, contents: &str) -> Scope {
	let mut scope = Scope::default();
	if let Some((model, receiver)) = anchor.model_receiver(contents) {
		scope.insert(receiver.to_string(), _T!(Type::Model(model.into())));
		scope.super_ = Some(receiver.into());
	}
	scope
}

pub fn declaration_named<'node>(needle: Node<'node>, name: &str, contents: &str) -> Option<Node<'node>> {
	let mut node = needle;
	while let Some(parent) = node.parent() {
		node = parent;
		if !matches!(node.kind(), "block" | "module") {
			continue;
		}
		if node.parent().is_some_and(|owner| owner.kind() == "class_definition") {
			continue;
		}
		let mut cursor = node.walk();
		let declared = (node.named_children(&mut cursor))
			.map(unwrap_decorated)
			.filter(|statement| matches!(statement.kind(), "function_definition" | "class_definition"))
			.find(|statement| {
				(statement.child_by_field_name("name")).is_some_and(|declared| &contents[declared.byte_range()] == name)
			});
		if declared.is_some() {
			return declared;
		}
	}
	None
}

fn unwrap_decorated(statement: Node) -> Node {
	match statement.kind() {
		"decorated_definition" => statement.child_by_field_name("definition").unwrap_or(statement),
		_ => statement,
	}
}

fn bound_names(anchor: Node, offset: usize, contents: &str) -> Vec<String> {
	let mut names = (function_parameters(anchor, contents).into_iter().flatten())
		.filter_map(|param| param.bound_name().map(ImStr::to_string))
		.collect::<Vec<_>>();
	let mut nested_until = None;
	for node in PreTravel::new(anchor) {
		if node.start_byte() > offset {
			break;
		}
		if nested_until.is_some_and(|end| node.start_byte() < end) {
			continue;
		}
		nested_until = None;
		match node.kind() {
			"function_definition" | "class_definition" if node != anchor => {
				match node.byte_range().contains(&offset) {
					true => names.extend(
						(function_parameters(node, contents).into_iter().flatten())
							.filter_map(|param| param.bound_name().map(ImStr::to_string)),
					),
					false => nested_until = Some(node.end_byte()),
				}
				if let Some(name) = node.child_by_field_name("name") {
					names.push(contents[name.byte_range()].to_string());
				}
			}
			"assignment" | "named_expression" | "for_statement" => {
				if let Some(target) = node.python_nth_named_child::<0>() {
					gather_targets(target, contents, &mut names);
				}
			}
			_ => {}
		}
	}
	names
}

fn gather_targets(target: Node, contents: &str, names: &mut Vec<String>) {
	if target.kind() == "identifier" {
		names.push(contents[target.byte_range()].to_string());
		return;
	}
	let mut cursor = target.walk();
	for child in target.named_children(&mut cursor) {
		gather_targets(child, contents, names);
	}
}

fn imported_bindings<'out>(statement: Node, contents: &'out str) -> Vec<(&'out str, Cow<'out, str>)> {
	let query = PyImports::query();
	let mut cursor = QueryCursor::new();
	let mut matches = cursor.matches(query, statement, contents.as_bytes());
	let mut bindings = vec![];
	while let Some(match_) = matches.next() {
		let captured_text =
			|capture| (match_.nodes_for_capture_index(capture as _).next()).map(|node| &contents[node.byte_range()]);
		let Some(name) = captured_text(PyImports::ImportName) else {
			continue;
		};
		let alias = captured_text(PyImports::ImportAlias);
		bindings.push(match (captured_text(PyImports::ImportModule), alias) {
			(Some(module), _) => (alias.unwrap_or(name), Cow::Owned(format!("{module}.{name}"))),
			(None, Some(alias)) => (alias, Cow::Borrowed(name)),
			(None, None) => {
				let package = name.split('.').next().unwrap_or(name);
				(package, Cow::Borrowed(package))
			}
		});
	}
	bindings
}

/// The block whose bindings are visible at an offset.
pub enum ScopeAnchor<'out, 'node> {
	/// A function inside a class body, bound to the class through its first parameter.
	Method {
		/// The `_name` or `_inherit` of the class, when it declares a model.
		model: Option<Node<'node>>,
		receiver: &'out str,
		function: Node<'node>,
	},
	/// A function outside any class body, or the module itself.
	Standalone(Node<'node>),
}

impl<'out, 'node> ScopeAnchor<'out, 'node> {
	pub fn scope_node(&self) -> Node<'node> {
		match self {
			ScopeAnchor::Method { function, .. } => *function,
			ScopeAnchor::Standalone(node) => *node,
		}
	}
	pub fn model_receiver<'a>(&self, contents: &'a str) -> Option<(&'a str, &'out str)> {
		match self {
			ScopeAnchor::Method { model, receiver, .. } => {
				Some((&contents[model.as_ref()?.byte_range().shrink(1)], receiver))
			}
			ScopeAnchor::Standalone(_) => None,
		}
	}
}

pub fn determine_scope<'out, 'node>(
	node: Node<'node>,
	contents: &'out str,
	offset: usize,
) -> Option<ScopeAnchor<'out, 'node>> {
	let mut enclosing = deepest_node_at(node, offset);
	let mut outermost_function = None;
	loop {
		if enclosing.kind() == "function_definition" {
			if let Some(method) = method_anchor(enclosing, contents) {
				return Some(method);
			}
			outermost_function = Some(enclosing);
		}
		let Some(parent) = enclosing.parent() else {
			return Some(ScopeAnchor::Standalone(outermost_function.unwrap_or(enclosing)));
		};
		enclosing = parent;
	}
}

pub(crate) fn method_anchor<'out, 'node>(
	function: Node<'node>,
	contents: &'out str,
) -> Option<ScopeAnchor<'out, 'node>> {
	if !is_method_of_class(function) || has_bare_decorator(function, contents, "staticmethod") {
		return None;
	}
	let receiver = dig!(function, :parameters.identifier)?;
	let mut class = function.parent()?;
	while class.kind() != "class_definition" {
		class = class.parent()?;
	}
	Some(ScopeAnchor::Method {
		model: model_name_of_class(class, contents),
		receiver: &contents[receiver.byte_range()],
		function,
	})
}

#[cfg(test)]
mod tests;
