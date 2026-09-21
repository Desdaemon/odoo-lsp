//! Methods related to type analysis. The two most important methods are
//! [`Index::model_of_range`] and [`Index::type_of`].

use core::borrow::Borrow;
use std::{
	fmt::{Debug, Write},
	hash::{Hash, Hasher},
	num::NonZero,
	ops::{ControlFlow, Deref},
	sync::{Arc, OnceLock, atomic::Ordering},
};

use dashmap::DashMap;
use fomat_macros::fomat;
use lasso::Spur;
use ropey::Rope;
use scopeguard::defer;
use tracing::instrument;
use tree_sitter::{Node, Parser, QueryCursor, StreamingIterator};

use crate::index::{_G, _I, _R, Index, Symbol};
use crate::model::{Method, ModelName, PropertyInfo};
use crate::prelude::*;
use crate::test_utils;
use crate::{ImStr, dig, format_loc};
use ts_macros::query;

mod scope;
mod stub_types;
pub use scope::Scope;
pub(crate) use stub_types::{
	Access, Binding, Declaration, SourceNames, StubSignature, declaration_of, method_signatures,
};

pub fn type_cache() -> &'static TypeCache {
	static CACHE: OnceLock<TypeCache> = OnceLock::new();
	CACHE.get_or_init(TypeCache::default)
}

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

pub static FORM_METHODS: phf::Set<&str> = phf::phf_set!("new", "edit", "save");

/// The subset of types that may resolve to a model.
#[derive(Clone, PartialEq, Eq, Hash)]
pub enum Type {
	Env,
	/// \*.env.ref()
	RefFn,
	/// Functions that return another model, regardless of input.
	ModelFn(ImStr),
	Model(ImStr),
	Super,
	Method(ModelName, ImStr),
	/// To hardcode some methods, such as dict.items()
	PythonMethod(TypeId, ImStr),
	/// Anything callable, carrying only what it returns.
	Callable(TypeId),
	/// `odoo.http.request`
	HttpRequest,
	Class(ReifiedClass),
	/// The class itself rather than an instance of it, e.g. `str`
	ClassObject(ReifiedClass),
	/// A bag of enumerated properties and their types
	DictBag(Properties),
	Tuple(Vec<TypeId>),
	/// Can never be resolved, useful for non-model bindings.
	Value,
}

/// A Python object class reified with its type arguments.
#[derive(Clone, PartialEq, Eq, Hash)]
pub struct ReifiedClass(pub ClassId, pub TypeArguments);

impl ReifiedClass {
	pub fn of(qualified_name: &str) -> Self {
		Self(ClassId::new(qualified_name), TypeArguments::default())
	}
}

#[derive(Clone)]
pub enum TypeArguments {
	Inline([Option<TypeId>; 2]),
	Boxed(Box<[TypeId]>),
}

const _: () = assert!(size_of::<Option<TypeId>>() == size_of::<TypeId>());
const _: () = assert!(size_of::<TypeArguments>() == size_of::<Box<[TypeId]>>());

impl Deref for TypeArguments {
	type Target = [TypeId];
	fn deref(&self) -> &[TypeId] {
		match self {
			TypeArguments::Inline([None, None]) => &[],
			TypeArguments::Inline([Some(inner), None]) => std::slice::from_ref(inner),
			TypeArguments::Inline([None, Some(_)]) => unreachable!(),
			TypeArguments::Inline(inline @ [Some(_), Some(_)]) => {
				let inline = inline.as_ptr().cast();
				// SAFETY: TypeId's valid bit patterns are a strict subset of Option<TypeId>
				unsafe { std::slice::from_raw_parts(inline, 2) }
			}
			TypeArguments::Boxed(boxed) => boxed,
		}
	}
}

impl Default for TypeArguments {
	fn default() -> Self {
		Self::Inline([None; 2])
	}
}

impl FromIterator<TypeId> for TypeArguments {
	fn from_iter<I: IntoIterator<Item = TypeId>>(arguments: I) -> Self {
		let mut arguments = arguments.into_iter();
		let inline = [arguments.next(), arguments.next()];
		let Some(third) = arguments.next() else {
			return Self::Inline(inline);
		};
		Self::Boxed(inline.into_iter().flatten().chain([third]).chain(arguments).collect())
	}
}

impl From<&[TypeId]> for TypeArguments {
	fn from(arguments: &[TypeId]) -> Self {
		arguments.iter().copied().collect()
	}
}

impl<const N: usize> From<[TypeId; N]> for TypeArguments {
	fn from(arguments: [TypeId; N]) -> Self {
		arguments.into_iter().collect()
	}
}

impl PartialEq for TypeArguments {
	fn eq(&self, other: &Self) -> bool {
		**self == **other
	}
}

impl Eq for TypeArguments {}

impl Hash for TypeArguments {
	fn hash<H: Hasher>(&self, state: &mut H) {
		(**self).hash(state);
	}
}

impl Debug for TypeArguments {
	fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
		(**self).fmt(f)
	}
}

impl Debug for Type {
	fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
		match self {
			Type::Env => f.write_str("Env"),
			Type::RefFn => f.write_str("RefFn"),
			Type::ModelFn(model) => f.debug_tuple("ModelFn").field(model).finish(),
			Type::Model(model) => f.debug_tuple("Model").field(model).finish(),
			Type::Super => f.write_str("Super"),
			Type::Method(model, method) => f.debug_tuple("Method").field(model).field(method).finish(),
			Type::PythonMethod(receiver, method) => {
				f.debug_tuple("PythonMethod").field(receiver).field(method).finish()
			}
			Type::Callable(returns) => f.debug_tuple("Callable").field(returns).finish(),
			Type::HttpRequest => f.write_str("HttpRequest"),
			Type::ClassObject(class) => f.debug_tuple("ClassObject").field(&Type::Class(class.clone())).finish(),
			Type::Class(ReifiedClass(class, arguments)) if arguments.is_empty() => f.write_str(class.name()),
			Type::Class(ReifiedClass(class, arguments)) => {
				f.write_str(class.name())?;
				f.write_char('[')?;
				for (index, argument) in arguments.iter().enumerate() {
					if index > 0 {
						f.write_str(", ")?;
					}
					argument.fmt(f)?;
				}
				f.write_char(']')
			}
			Type::DictBag(properties) => f.debug_tuple("DictBag").field(properties).finish(),
			Type::Tuple(items) => f.debug_tuple("Tuple").field(items).finish(),
			Type::Value => f.write_str("Value"),
		}
	}
}

impl Type {
	#[inline]
	fn is_dictlike(&self) -> bool {
		matches!(self, Type::DictBag(..)) || self.arguments_of(class::DICT).is_some()
	}
	#[inline]
	fn arguments_of(&self, qualified_name: &str) -> Option<&[TypeId]> {
		match self {
			Type::Class(ReifiedClass(class, arguments)) if class.is(qualified_name) => Some(arguments),
			_ => None,
		}
	}
}

impl Type {
	/// The class a member is read from, and which side it is read from.
	pub fn accessed_class(&self) -> Option<(&ReifiedClass, Access)> {
		match self {
			Type::Class(class) => Some((class, Access::OnInstance)),
			Type::ClassObject(class) => Some((class, Access::OnClass)),
			Type::Env
			| Type::RefFn
			| Type::ModelFn(_)
			| Type::Model(_)
			| Type::Super
			| Type::Method(..)
			| Type::PythonMethod(..)
			| Type::Callable(_)
			| Type::HttpRequest
			| Type::DictBag(_)
			| Type::Tuple(_)
			| Type::Value => None,
		}
	}
}

pub mod class {
	pub const STR: &str = "builtins.str";
	pub const INT: &str = "builtins.int";
	pub const FLOAT: &str = "builtins.float";
	pub const BOOL: &str = "builtins.bool";
	pub const BYTES: &str = "builtins.bytes";
	pub const LIST: &str = "builtins.list";
	pub const DICT: &str = "builtins.dict";
	pub const DATE: &str = "datetime.date";
	pub const DATETIME: &str = "datetime.datetime";
	pub const SET: &str = "builtins.set";
	pub const TUPLE: &str = "builtins.tuple";
	pub const FROZENSET: &str = "builtins.frozenset";
	pub const ITERABLE: &str = "typing.Iterable";
	pub const ID: &str = "odoo.Id";

	/// The classes an annotation may name without importing them.
	pub fn qualify(name: &str) -> Option<&'static str> {
		Some(match name {
			"str" => STR,
			"int" => INT,
			"float" => FLOAT,
			"bool" => BOOL,
			"bytes" => BYTES,
			"list" => LIST,
			"dict" => DICT,
			"set" => SET,
			"frozenset" => FROZENSET,
			_ => return None,
		})
	}

}

fn class_of(qualified_name: &str, element: Option<TypeId>) -> Type {
	match element {
		Some(element) => _C!(qualified_name, element),
		None => _C!(qualified_name),
	}
}

#[repr(transparent)]
#[derive(Clone, Copy, PartialEq, Eq, Hash)]
pub struct ClassId(Spur);

impl ClassId {
	#[inline]
	pub fn new(qualified_name: &str) -> Self {
		Self(_I(qualified_name))
	}
	#[inline]
	pub fn qualified_name(self) -> &'static str {
		_R(self.0)
	}
	#[inline]
	pub fn name(self) -> &'static str {
		let qualified_name = self.qualified_name();
		qualified_name.rsplit('.').next().unwrap_or(qualified_name)
	}
	#[inline]
	pub fn is(self, qualified_name: &str) -> bool {
		self.qualified_name() == qualified_name
	}
}

impl Debug for ClassId {
	fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
		f.write_str(self.name())
	}
}

#[derive(Clone, PartialEq, Eq, Hash)]
pub enum DictKey {
	String(ImStr),
	Type(TypeId),
}

impl Debug for DictKey {
	#[inline]
	fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
		match self {
			Self::String(key) => key.fmt(f),
			Self::Type(key) => key.fmt(f),
		}
	}
}

#[derive(Clone, Debug)]
pub enum FunctionParam {
	Param(ImStr),
	/// `(positional_separator)`, a single slash `/`
	PosEnd,
	/// `(keyword_separator)` or `(list_splat_pattern)`
	/// a star `*` optionally followed by a catch-all argument
	EitherEnd(Option<ImStr>),
	/// `(default_parameter)`
	Named(ImStr),
	Kwargs(ImStr),
}

impl core::fmt::Display for FunctionParam {
	fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> std::fmt::Result {
		match self {
			FunctionParam::Param(param) => f.write_str(param),
			FunctionParam::PosEnd => f.write_char('/'),
			FunctionParam::EitherEnd(None) => f.write_char('*'),
			FunctionParam::EitherEnd(Some(param)) => write!(f, "*{param}"),
			FunctionParam::Named(param) => write!(f, "{param}=..."),
			FunctionParam::Kwargs(param) => write!(f, "**{param}"),
		}
	}
}

#[derive(Default)]
pub struct TypeCache {
	types: boxcar::Vec<Type>,
	ids: DashMap<Type, TypeId>,
}

#[derive(Debug)]
enum PrepareCallScopeError {
	NeedsArguments,
}

impl TypeCache {
	#[inline]
	pub fn get_or_intern(&self, type_: Type) -> TypeId {
		if let Some(id) = self.ids.get(&type_) {
			return *id;
		}
		self.intern(type_)
	}
	fn intern(&self, type_: Type) -> TypeId {
		let slot: u32 = self.types.push(type_.clone()).try_into().unwrap();
		let id = TypeId(NonZero::new(slot + 1).unwrap());
		self.ids.insert(type_, id);
		id
	}
	#[inline]
	pub fn resolve<T: Borrow<TypeId>>(&self, id: T) -> &Type {
		let slot = id.borrow().slot();
		debug_assert!(slot < self.types.count(), "{slot} was never interned");
		unsafe { self.types.get_unchecked(slot) }
	}
}

#[repr(transparent)]
#[derive(Clone, Copy, PartialEq, Eq, Hash)]
pub struct TypeId(NonZero<u32>);

impl TypeId {
	#[inline]
	fn slot(self) -> usize {
		self.0.get() as usize - 1
	}
	#[inline]
	pub fn is_dictlike(&self) -> bool {
		type_cache().resolve(self).is_dictlike()
	}
	#[inline]
	pub fn is_dict(&self) -> bool {
		type_cache().resolve(self).arguments_of(class::DICT).is_some()
	}
	#[inline]
	pub fn is_dictbag(&self) -> bool {
		matches!(type_cache().resolve(self), Type::DictBag(..))
	}
}

impl Debug for TypeId {
	fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
		_TR!(*self).fmt(f)
	}
}

#[derive(Default, Clone, PartialEq, Eq, Hash)]
pub struct Properties(Vec<(DictKey, TypeId)>);

impl Debug for Properties {
	fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
		self.0.fmt(f)
	}
}

impl Properties {
	pub fn set(&mut self, key: DictKey, val: TypeId) {
		if let Some(pos) = self.0.iter().position(|(prop, _)| *prop == key) {
			self.0[pos].1 = val;
		} else {
			self.0.push((key, val));
		}
	}
	#[inline]
	pub fn set_key(&mut self, key: ImStr, val: TypeId) {
		self.set(DictKey::String(key), val)
	}
	pub fn merge(&mut self, other: &Self) {
		for (key, val) in &other.0 {
			self.set(key.clone(), *val);
		}
	}
	#[inline]
	pub fn is_empty(&self) -> bool {
		self.0.is_empty()
	}
	#[inline]
	pub fn splay(&self) -> &[(DictKey, TypeId)] {
		&self.0
	}
	#[inline]
	pub fn splay_mut(&mut self) -> &mut [(DictKey, TypeId)] {
		&mut self.0
	}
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
	PythonBuiltinCall(Append, AppendList, AppendMap, AppendMapKey, AppendValue, UpdateMap, UpdateArgs);
// value.append(...) OR value['foobar'].append(...)
(call
  (attribute
    (subscript (identifier) @APPEND_MAP (string (string_content) @APPEND_MAP_KEY))
    (identifier) @_append)
  (argument_list . (_) @APPEND_VALUE)
  (#eq? @_append "append"))

(call
  (attribute
    (identifier) @APPEND_LIST
    (identifier) @APPEND)
  (argument_list . (_) @APPEND_VALUE)
  (#eq? @_append "append"))

// value.update(...)
(call
  (attribute
  	(identifier) @UPDATE_MAP
  	(identifier) @_update)
  (argument_list) @UPDATE_ARGS
  (#eq? @_update "update"))
}

pub type ScopeControlFlow = ControlFlow<Option<Scope>, bool>;
impl Index {
	#[inline]
	pub fn model_of_range(&self, node: Node<'_>, range: ByteRange, contents: &str) -> Option<ModelName> {
		let (type_at_cursor, scope) = self.type_of_range(node, range, contents)?;
		self.try_resolve_model(_TR!(type_at_cursor), &scope)
	}
	pub fn type_of_range(&self, root: Node<'_>, range: ByteRange, contents: &str) -> Option<(TypeId, Scope)> {
		// Phase 1: Determine the scope.
		let anchor = determine_scope(root, contents, range.start.0)?;
		let body = anchor.body();

		// Phase 2: Build the scope up to offset
		// What contributes to a method scope's variables?
		// 1. Top-level statements; completely opaque to us.
		// 2. Class definitions; technically useless to us.
		//    Self-type analysis only uses a small part of the class definition.
		// 3. Parameters, e.g. self which always has a fixed type
		// 4. Assignments (including walrus-assignment)
		let mut scope = Scope::default();
		let self_type = match anchor {
			ScopeAnchor::Method { model, receiver, .. } => {
				let model = model.map(|model| &contents[model.byte_range().shrink(1)]);
				if let Some(model) = model {
					scope.insert(receiver.to_string(), _T!(Type::Model(model.into())));
					scope.super_ = Some(receiver.into());
				}
				model
			}
			ScopeAnchor::Standalone(_) => None,
		};

		// special case: is this a property?
		// TODO: fields
		let node_at_cursor = body.descendant_for_byte_range(range.start.0, range.end.0)?;
		if node_at_cursor.kind() == "identifier" && body.child_by_field_name("name") == Some(node_at_cursor) {
			return Some((
				_T!(Type::Method(
					_I(self_type?).into(),
					contents[node_at_cursor.byte_range()].into()
				)),
				scope,
			));
		}

		// Phase 3: With the proper context available, determine the type of the node.
		self.type_of_node(Some(scope), body, range, contents)
	}
	pub fn type_of_node(
		&self,
		scope: Option<Scope>,
		node: Node<'_>,
		range: ByteRange,
		contents: &str,
	) -> Option<(TypeId, Scope)> {
		let scope = scope.unwrap_or_default();
		let (orig_scope, scope) = Self::walk_scope(node, Some(scope), |scope, node| {
			self.build_scope(scope, node, range.end.0, contents)
		});
		let scope = scope.unwrap_or(orig_scope);
		let node_at_cursor = node.descendant_for_byte_range(range.start.0, range.end.0)?;
		let type_at_cursor = self.type_of(node_at_cursor, &scope, contents)?;
		Some((type_at_cursor, scope))
	}
	/// Builds the scope up to `offset`, in bytes.
	///
	/// #### About [ScopeControlFlow]
	/// This is one of the rare occasions where [ControlFlow] is used. It is similar to
	/// [Result] in that the try-operator (?) can be used to end iteration on a
	/// [ControlFlow::Break]. Otherwise, [ControlFlow::Continue] has a continuation value
	/// that must be passed up the chain, since it indicates whether [Scope::enter] was called.
	pub fn build_scope(&self, scope: &mut Scope, node: Node, offset: usize, contents: &str) -> ScopeControlFlow {
		if node.start_byte() > offset {
			return ControlFlow::Break(Some(core::mem::take(scope)));
		}
		match node.kind() {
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
					&& let Some(map) = dig!(lhs, identifier)
					&& let Some(key) = dig!(lhs, string[1].string_content[1])
					&& let Some(rhs) = lhs.python_next_named_sibling()
				{
					let value = self.type_of(rhs, scope, contents).unwrap_or_else(|| _T!(Type::Value));
					let key = &contents[key.byte_range()];
					scope.update(&contents[map.byte_range()], |type_| {
						let Type::DictBag(properties) = type_ else {
							return false;
						};
						properties.set_key(key.into(), value);
						true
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
						.unwrap() && let Some(tid) = self.type_of(callee, scope, contents)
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
						scope.update(&contents[list.byte_range()], |type_| {
							let Type::Class(ReifiedClass(class, arguments)) = type_ else {
								return false;
							};
							if !class.is(class::LIST) || !arguments.is_empty() {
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
						let key = &contents[key.byte_range()];

						scope.update(&contents[map.byte_range()], |type_| {
							let Type::DictBag(properties) = type_ else {
								return false;
							};
							let Some((_, slot)) = properties.splay_mut().iter_mut().find(|(prop, id)| match prop {
								DictKey::String(prop) => prop.as_str() == key && _T!(_C!(class::LIST)) == *id,
								DictKey::Type(_) => false,
							}) else {
								return false;
							};
							*slot = _T!(_C!(class::LIST, tid));
							true
						});
					}
				} else if let Some(map) = call.nodes_for_capture_index(PythonBuiltinCall::UpdateMap as _).next() {
					let Some(Type::DictBag(properties)) = scope.resolve(&contents[map.byte_range()]) else {
						return ControlFlow::Continue(false);
					};
					let Some(args) = call.nodes_for_capture_index(PythonBuiltinCall::UpdateArgs as _).next() else {
						return ControlFlow::Continue(false);
					};

					let mut properties = properties.clone();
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

					scope.insert(contents[map.byte_range()].to_string(), _T!(Type::DictBag(properties)));
				}
			}
			"with_statement" => {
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
					Type::Class(ReifiedClass(class, arguments)) if class.is(class::DICT) && arguments.len() == 2 => {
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
					Type::Class(ReifiedClass(class, arguments)) if class.is(class::LIST) => arguments.first().copied(),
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
				// TODO: read an imported class through the file's own bindings, not just the ambient ones
				self.ambient_class(key)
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
					let Type::Class(class) = _TR!(left) else {
						return None;
					};
					let dunder = dunder_of(node.child_by_field_name("operator")?.kind())?;
					let right = self.type_of(node.child_by_field_name("right")?, scope, contents);
					let returns = stub_types::eval_call_rtype(self.stubs.get()?, class, dunder, &[right])?;
					Some(_T!(returns))
				};
				operated().or(Some(left))
			}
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
				for child in node.named_children(&mut node.walk()) {
					if child.kind() == "pair"
						&& let Some(lhs) = child.child_by_field_name("key")
						&& let Some(rhs) = child.child_by_field_name("value")
					{
						let key;
						if let Some(lhs) = dig!(lhs, string_content[1]) {
							key = DictKey::String(ImStr::from(&contents[lhs.byte_range()]));
						} else if matches!(lhs.kind(), "true" | "false" | "string" | "none" | "float" | "integer") {
							key = DictKey::Type(_T!(_C!(&contents[lhs.byte_range()])));
						} else if let Some(lhs) = self.type_of(lhs, scope, contents) {
							key = DictKey::Type(lhs);
						} else {
							continue;
						}

						let value = self.type_of(rhs, scope, contents).unwrap_or_else(|| _T!(Type::Value));
						properties.set(key, value);
					} else if child.kind() == "dictionary_splat"
						&& let Some(splat) = child.python_nth_named_child::<0>()
						&& let Some(splat) = self.type_of(splat, scope, contents)
						&& let Type::DictBag(splat) = _TR!(splat)
					{
						properties.merge(splat);
					}
				}
				Some(_T!(Type::DictBag(properties)))
			}
			"list" => {
				let element = node
					.named_children(&mut node.walk())
					.find_map(|child| self.type_of(child, scope, contents));
				Some(_T!(class_of(class::LIST, element)))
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
			"string" => Some(_T!(_C!(class::STR))),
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
			// TODO: tuple -> union
			_ => self.stub_iterable(tid),
		}
	}
	fn stub_iterable(&self, tid: TypeId) -> Option<TypeId> {
		let stubs = self.stubs.get()?;
		let Type::Class(class) = _TR!(tid) else {
			return None;
		};
		let Type::Class(iterator) = stub_types::eval_call_rtype(stubs, class, "__iter__", &[])? else {
			return None;
		};
		let element = stub_types::eval_call_rtype(stubs, &iterator, "__next__", &[])?;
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
	fn argument_types(&self, call: Node<'_>, scope: &Scope, contents: &str) -> Vec<Option<TypeId>> {
		let Some(arguments) = call.python_nth_named_child::<1>() else {
			return vec![];
		};
		let arguments = arguments
			.named_children(&mut arguments.walk())
			.filter(|argument| !argument.is_extra())
			.collect::<Vec<_>>();
		let mut types = arguments
			.iter()
			.map(|argument| self.type_of(*argument, scope, contents))
			.collect::<Vec<_>>();
		let element = types.iter().flatten().find_map(|type_| self.type_of_iterable(*type_));
		for (argument, type_) in arguments.iter().zip(&mut types) {
			match type_.map(|type_| _TR!(type_)) {
				Some(Type::Method(model, method)) => {
					let returns = self.eval_method_rtype(_I(method).into(), (*model).into(), None);
					*type_ = Some(_T!(Type::Callable(returns.unwrap_or_else(|| _T!(Type::Value)))));
				}
				None => *type_ = self.type_of_callable(*argument, element, scope, contents),
				Some(_) => {}
			}
		}
		types
	}
	fn type_of_callable(
		&self,
		argument: Node<'_>,
		element: Option<TypeId>,
		scope: &Scope,
		contents: &str,
	) -> Option<TypeId> {
		let argument = match argument.kind() {
			"keyword_argument" => argument.child_by_field_name("value")?,
			_ => argument,
		};
		if argument.kind() == "lambda" {
			let mut scope = Scope::new(Some(scope.clone()));
			if let Some(parameter) = dig!(argument, :parameters.identifier) {
				scope.insert(contents[parameter.byte_range()].to_string(), element?);
			}
			let body = argument.child_by_field_name("body")?;
			let returns = self.type_of(body, &scope, contents)?;
			return Some(_T!(Type::Callable(returns)));
		}
		if argument.kind() != "identifier" {
			return None;
		}
		let stubs = self.stubs.get()?;
		let names = SourceNames::of(contents);
		let qualified_name = names.qualified_declaration(&contents[argument.byte_range()])?;
		let returns = stub_types::eval_declared_rtype(stubs, &qualified_name, &[element])?;
		Some(_T!(Type::Callable(_T!(returns))))
	}
	fn eval_declared_call(&self, call: Node<'_>, name: &str, scope: &Scope, contents: &str) -> Option<TypeId> {
		let stubs = self.stubs.get()?;
		let names = SourceNames::of(contents);
		let qualified_name = names.qualified_declaration(name)?;
		let arguments = self.argument_types(call, scope, contents);
		Some(_T!(stub_types::eval_declared_rtype(
			stubs,
			&qualified_name,
			&arguments
		)?))
	}
	fn type_of_call_node(&self, call: Node<'_>, scope: &Scope, contents: &str) -> Option<TypeId> {
		let func = call.python_nth_named_child::<0>()?;
		if func.kind() == "identifier" {
			match &contents[func.byte_range()] {
				"dict" => {
					if let Some(pairs) = dig!(call, [1].[0])
						&& let Some(pairs) = self.type_of(pairs, scope, contents)
						&& let Some(pair) = self.type_of_iterable(pairs)
					{
						if let Type::Tuple(pair) = _TR!(pair)
							&& let [key, value] = &pair[..]
						{
							return Some(_T!(_C!(class::DICT, *key, *value)));
						}
						return Some(_T!(_C!(class::DICT, _T!(Type::Value), _T!(Type::Value))));
					}
					return self.eval_declared_call(call, "dict", scope, contents);
				}
				"defaultdict" => {
					let arg = dig!(call, [1].[0])?;
					if let Some(Type::ClassObject(class)) = self.type_of(arg, scope, contents).map(|arg| _TR!(arg).clone())
					{
						return Some(_T!(_C!(class::DICT, _T!(Type::Value), _T!(Type::Class(class)))));
					}
					if arg.kind() != "lambda" {
						return Some(_T!(_C!(class::DICT, _T!(Type::Value), _T!(Type::Value))));
					}
					// (lambda body: (_))
					let body = arg.child_by_field_name("body")?;
					let body_ty = self.type_of(body, scope, contents).unwrap_or_else(|| _T!(Type::Value));
					return Some(_T!(_C!(class::DICT, _T!(Type::Value), body_ty)));
				}
				"next" => {
					let arg = dig!(call, generator_expression[1]).or_else(|| dig!(call, [1].[0]))?;
					let arg = self.type_of(arg, scope, contents)?;
					let iter = self.type_of_iterable(arg)?;
					return Some(iter);
				}
				"super" => {}
				name => return self.eval_declared_call(call, name, scope, contents),
			};
		}

		let func = self.type_of(func, scope, contents)?;
		match _TR!(func) {
			Type::Callable(returns) => Some(*returns),
			Type::RefFn => {
				let xml_id = dig!(call, [1].[0].string_content[1])?;
				let record = self.records.get(&_G(&contents[xml_id.byte_range()])?)?;
				let model = match record.model {
					Some(model) => _R(model).into(),
					None => "_unknown".into(),
				};
				Some(_T!(Type::Model(model)))
			}
			Type::ModelFn(model) => Some(_T!(Type::Model(model.clone()))),
			Type::Model(model) => Some(_T!(Type::Model(model.clone()))),
			Type::Super => scope.get(scope.super_.as_deref()?),
			Type::Method(model, mapped) if mapped.as_str() == "mapped" => {
				// (call (_) @func (argument_list . [(string) (lambda)] @mapped))
				let mapped = dig!(call, [1].[0])?;
				match mapped.kind() {
					"string" => {
						let mut model: Spur = (*model).into();
						let mut mapped = &contents[mapped.byte_range().shrink(1)];
						self.models.resolve_mapped(&mut model, &mut mapped, None).ok()?;
						let type_ = self.type_of_attribute(&Type::Model(_R(model).into()), mapped, scope)?;
						let type_ = Index::wrap_in_container(type_, |it| _C!(class::LIST, _T!(it)));
						Some(_T!(type_))
					}
					"lambda" => {
						// (lambda (lambda_parameters)? body: (_))
						let mut scope = Scope::new(Some(scope.clone()));
						if let Some(first_arg) = dig!(mapped, :parameters.identifier) {
							let first_arg = &contents[first_arg.byte_range()];
							scope.insert(first_arg.to_string(), _T!(Type::Model(_R(model).into())));
						}
						let body = mapped.child_by_field_name(b"body")?;
						let type_ = self.type_of(body, &scope, contents).unwrap_or_else(|| _T!(Type::Value));
						let type_ = Index::wrap_in_container(_TR!(type_).clone(), |it| _C!(class::LIST, _T!(it)));
						Some(_T!(type_))
					}
					_ => None,
				}
			}
			Type::Method(model, grouped) if grouped.as_str() == "grouped" => {
				// (call (_) @func (argument_list . [(string) (lambda)] @mapped))
				let grouped = dig!(call, [1].[0])?;
				match grouped.kind() {
					"string" => {
						let mut model: Spur = (*model).into();
						let mut grouped = &contents[grouped.byte_range().shrink(1)];
						self.models.resolve_mapped(&mut model, &mut grouped, None).ok()?;
						let model = Type::Model(_R(model).into());
						let groupby = self.type_of_attribute(&model, grouped, scope)?;
						Some(_T!(_C!(class::DICT, _T!(groupby), _T!(model))))
					}
					"lambda" => {
						let mut scope = Scope::new(Some(scope.clone()));
						if let Some(first_arg) = dig!(grouped, :parameters.identifier) {
							let first_arg = &contents[first_arg.byte_range()];
							scope.insert(first_arg.to_string(), _T!(Type::Model(_R(model).into())));
						}
						let body = grouped.child_by_field_name(b"body")?;
						let groupby = self.type_of(body, &scope, contents).unwrap_or_else(|| _T!(Type::Value));
						let model = Type::Model(_R(model).into());
						Some(_T!(_C!(class::DICT, groupby, _T!(model))))
					}
					_ => None,
				}
			}
			Type::Method(model, read_group) if read_group.as_str() == "_read_group" => {
				let mut groupby = vec![];
				let mut aggs = vec![];
				let args = call.python_nth_named_child::<1>()?;

				#[derive(PartialEq, Eq)]
				enum Aggregation<'a> {
					Recordset,
					Raw(&'a str),
				}

				fn gather_attributes<'out>(
					contents: &'out str,
					arg: Node,
					out: &mut Vec<(&'out str, Option<Aggregation<'out>>)>,
				) {
					let mut cursor = arg.walk();
					for field in arg.named_children(&mut cursor) {
						if let Some(field) = dig!(field, string_content[1]) {
							let mut field = &contents[field.byte_range()];
							let mut agg = None;
							if let Some((inner, raw_agg)) = field.split_once(':') {
								field = inner;
								match raw_agg {
									"recordset" => agg = Some(Aggregation::Recordset),
									_ => agg = Some(Aggregation::Raw(raw_agg)),
								}
							}
							out.push((field, agg));
						}
					}
				}

				for (idx, arg) in args.named_children(&mut args.walk()).enumerate().take(3) {
					if let Some((arg, value)) = arg.as_keyword_argument() {
						let out = match &contents[arg.byte_range()] {
							"groupby" => &mut groupby,
							"aggregates" => &mut aggs,
							_ => continue,
						};
						if value.kind() != "list" {
							continue;
						}
						gather_attributes(contents, value, out);
						continue;
					}

					if arg.kind() != "list" || idx > 2 || idx == 0 {
						continue;
					}

					let out = if idx == 1 { &mut groupby } else { &mut aggs };
					gather_attributes(contents, arg, out);
				}

				groupby.extend(aggs);
				groupby.dedup();
				let model = Type::Model(_R(*model).into());
				let model_tid = _T!(model.clone());
				let value_id = _T!(Type::Value);
				// FIXME: This is not quite correct as only recordset and numeric aggregations make sense.
				let aggs = groupby.into_iter().map(|(attr, agg)| {
					if attr == "id"
						&& let Some(Aggregation::Recordset) = agg
					{
						return model_tid;
					}
					match self.type_of_attribute(&model, attr, scope) {
						Some(type_) => _T!(type_),
						None => value_id,
					}
				});
				let tuple = _T!(Type::Tuple(aggs.collect()));
				Some(_T!(_C!(class::LIST, tuple)))
			}
			Type::Method(model, read) if read.as_str() == "read" => {
				let model = Type::Model(_R(model).into());
				let fields = dig!(call, [1].list)?;
				let mut dict = Properties::default();
				for field in fields.named_children(&mut fields.walk()) {
					let Some(field) = dig!(field, string_content[1]) else {
						continue;
					};
					let key = &contents[field.byte_range()];
					if let Some(field_ty) = self.type_of_attribute(&model, key, scope) {
						dict.set_key(key.into(), _T!(field_ty));
					}
				}
				Some(_T!(_C!(class::LIST, _T!(Type::DictBag(dict)))))
			}
			Type::Method(model, method) => {
				let method = _G(method)?;
				let args = self.prepare_call_scope(*model, method.into(), call, scope, contents);
				match args {
					Ok(args) => Some(self.eval_method_rtype(method.into(), **model, args)?),
					Err(PrepareCallScopeError::NeedsArguments) => {
						self.eval_method_rtype(method.into(), **model, None);
						let args = self
							.prepare_call_scope(*model, method.into(), call, scope, contents)
							.inspect_err(|_| {
								error!(
									"bug: eval_method_rtype could not prepare args after first eval for {}::{}",
									_R(**model),
									_R(method)
								)
							})
							.unwrap_or_default();
						Some(self.eval_method_rtype(method.into(), **model, args)?)
					}
				}
			}
			Type::PythonMethod(dict, method) if dict.is_dict() && matches!(method.as_str(), "items" | "get") => {
				let Some([lhs, rhs]) = _TR!(dict).arguments_of(class::DICT) else {
					unreachable!()
				};
				match method.as_str() {
					"items" => {
						let tuple = _T!(Type::Tuple(vec![*lhs, *rhs]));
						Some(_T!(_C!(class::ITERABLE, tuple)))
					}
					"get" => Some(*rhs),
					_ => None,
				}
			}
			Type::PythonMethod(dictbag, method) if dictbag.is_dictbag() => {
				let Type::DictBag(items) = _TR!(dictbag) else {
					unreachable!()
				};
				match method.as_str() {
					"get" => {
						let args = call.python_nth_named_child::<1>()?;
						let arg_as_string = dig!(args, string.string_content[1]);
						let argtype = args
							.python_nth_named_child::<0>()
							.and_then(|node| self.type_of(node, scope, contents))
							.unwrap_or_else(|| _T!(Type::Value));
						items.splay().iter().find_map(|(key, val)| match key {
							DictKey::String(key) => match arg_as_string {
								None => None,
								Some(arg) => (key.as_str() == &contents[arg.byte_range()]).then_some(*val),
							},
							DictKey::Type(key) => (*key == argtype).then_some(*val),
						})
					}
					_ => None,
				}
			}
			Type::PythonMethod(receiver, method) => {
				let (class, access) = _TR!(receiver).accessed_class()?;
				match access {
					Access::OnInstance => {
						let arguments = self.argument_types(call, scope, contents);
						let returns = stub_types::eval_call_rtype(self.stubs.get()?, class, method, &arguments)?;
						Some(_T!(returns))
					}
					// TODO: evaluate an unbound call by matching its first argument against the receiver
					Access::OnClass => None,
				}
			}
			Type::ClassObject(class) => {
				let arguments = self.argument_types(call, scope, contents);
				let returns =
					stub_types::eval_declared_rtype(self.stubs.get()?, class.0.qualified_name(), &arguments)?;
				Some(_T!(returns))
			}
			Type::Env | Type::HttpRequest | Type::Value | Type::Class(..) | Type::DictBag(..) | Type::Tuple(..) => None,
		}
	}

	#[instrument(level = "trace", skip_all, fields(model, method), ret)]
	fn prepare_call_scope(
		&self,
		model: ModelName,
		method: Symbol<Method>,
		call: Node,
		scope: &Scope,
		contents: &str,
	) -> Result<Option<(Vec<ImStr>, Scope)>, PrepareCallScopeError> {
		// (call
		//   (arguments_list
		//     (_)
		//     (keyword_argument (identifier) (_))))
		let arguments_list = some!(dig!(call, argument_list[1]));

		let model = some!(self.models.populate_properties(model, &[]));
		let method = some!(some!(model.methods.as_ref()).get(&method));
		let arguments = method.arguments.clone().ok_or(PrepareCallScopeError::NeedsArguments)?;
		if arguments.is_empty() {
			return Ok(None);
		}

		drop(model);
		let mut argtypes = Scope::new(None);
		let mut args = vec![];
		for (idx, arg) in arguments_list.named_children(&mut arguments_list.walk()).enumerate() {
			if let Some((arg, value)) = arg.as_keyword_argument() {
				let key = &contents[arg.byte_range()];
				if !arguments.iter().any(|arg| match arg {
					FunctionParam::Named(arg) => arg.as_str() == key,
					_ => false,
				}) {
					continue;
				}
				let Some(tid) = self.type_of(value, scope, contents) else {
					continue;
				};
				args.push(key.into());
				argtypes.insert(key.to_string(), tid);
			} else if let Some(FunctionParam::Param(argname)) = arguments.get(idx)
				&& let Some(tid) = self.type_of(arg, scope, contents)
			{
				args.push(argname.clone());
				argtypes.insert(argname.to_string(), tid);
			} else {
				continue;
			}
		}

		Ok(Some((args, argtypes)))
	}
	#[instrument(level = "debug", skip_all, ret)]
	fn type_of_attribute_node(&self, attribute: Node<'_>, scope: &Scope, contents: &str) -> Option<TypeId> {
		let lhs = attribute.python_nth_named_child::<0>()?;
		let lhsid = self.type_of(lhs, scope, contents)?;
		let lhs = _TR!(lhsid);
		let rhs = attribute.python_nth_named_child::<1>()?;
		let attrname = &contents[rhs.byte_range()];
		match &contents[rhs.byte_range()] {
			"env" if matches!(lhs, Type::Model(..) | Type::HttpRequest) => Some(Type::Env),
			"__class__" if matches!(lhs, Type::Model(..)) => Some(lhs.clone()),
			"website" if matches!(lhs, Type::HttpRequest) => Some(Type::Model("website".into())),
			"ref" if matches!(lhs, Type::Env) => Some(Type::RefFn),
			"user" if matches!(lhs, Type::Env) => Some(Type::Model("res.users".into())),
			"company" | "companies" if matches!(lhs, Type::Env) => Some(Type::Model("res.company".into())),
			"mapped" | "grouped" | "_read_group" | "read" => {
				let model = self.try_resolve_model(lhs, scope)?;
				Some(Type::Method(model, attrname.into()))
			}
			dict_method @ ("items" | "get") if lhs.is_dictlike() => Some(Type::PythonMethod(lhsid, dict_method.into())),
			func if FORM_METHODS.contains(func) => self
				.try_resolve_model(lhs, scope)
				.map(|model| Type::ModelFn(_R(model).into())),
			ident if rhs.kind() == "identifier" => self.type_of_attribute(lhs, ident, scope),
			_ => None,
		}
		.map(|it| _T!(it))
	}
	fn ambient_class(&self, name: &str) -> Option<TypeId> {
		let stubs = self.stubs.get()?;
		(stubs.declares_class("builtins", name))
			.then(|| _T!(Type::ClassObject(ReifiedClass::of(&format!("builtins.{name}")))))
	}
	#[instrument(level = "trace", skip_all, fields(attr=attr), ret)]
	pub fn type_of_attribute(&self, type_: &Type, attr: &str, scope: &Scope) -> Option<Type> {
		let Some(model) = self.try_resolve_model(type_, scope) else {
			let (class, access) = type_.accessed_class()?;
			return stub_types::attribute_of(self.stubs.get()?, class, attr, access);
		};
		let model_entry = self.models.populate_properties(model, &[])?;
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
				PropertyInfo::Method => Some(Type::Method(model, attr.into())),
			}
		} else {
			if matches!(type_, Type::Model(..) | Type::HttpRequest) && attr == "env" {
				return Some(Type::Env);
			}

			if matches!(type_, Type::Model(..)) {
				return match attr {
					"id" => Some(_C!(class::ID)),
					"ids" => Some(_C!(class::LIST, _T!(_C!(class::ID)))),
					"display_name" => Some(_C!(class::STR)),
					"create_date" | "write_date" => Some(_C!(class::DATETIME)),
					"create_uid" | "write_uid" => Some(Type::Model("res.users".into())),
					"_fields" => Some(_C!(class::DICT, _T!(_C!(class::STR)), _T!["ir.model.fields"])),
					_ => None,
				};
			}

			None
		}
	}
	pub fn has_attribute(&self, type_: &Type, attr: &str, scope: &Scope) -> bool {
		(|| -> Option<()> {
			let model = self.try_resolve_model(type_, scope)?;
			let entry = self.models.populate_properties(model, &[])?;
			let attr = _G(attr)?;
			entry.prop_kind(attr).map(|_| ())
		})()
		.is_some()
	}
	/// Call this method if it's unclear whether `type_` is a [`Type::Model`] and you just want the model's name.
	pub fn try_resolve_model(&self, type_: &Type, scope: &Scope) -> Option<ModelName> {
		match type_ {
			Type::Model(model) => Some(_G(model)?.into()),
			Type::Super => self.try_resolve_model(scope.resolve(scope.super_.as_deref()?)?, scope),
			_ => None,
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
			Type::Class(ReifiedClass(class, arguments)) if arguments.is_empty() => Some(class.name().to_string()),
			Type::Class(ReifiedClass(class, arguments)) => Some(fomat! {
				(class.name()) "["
				for argument in arguments.iter() {
					(self.type_display_indent(*argument, indent).as_deref().unwrap_or("..."))
				} sep { ", " }
				"]"
			}),
			Type::Env => Some("Environment".into()),
			Type::Model(model) => Some(format!(r#"Model["{model}"]"#)),
			Type::Tuple(items) => Some(fomat! {
				"tuple["
				for item in items {
					(self.type_display_indent(*item, indent).as_deref().unwrap_or("..."))
				} sep { ", " }
				"]"
			}),
			Type::Method(..) => unreachable!("Bug: this function should not handle methods"),
			Type::Callable(returns) => Some(fomat! {
				"Callable[..., " (self.type_display_indent(*returns, indent).as_deref().unwrap_or("Unknown")) "]"
			}),
			Type::PythonMethod(receiver, method) => Some(fomat! {
				(self.type_display_indent(*receiver, indent).as_deref().unwrap_or("Unknown")) "." (method)
			}),
			Type::RefFn | Type::ModelFn(_) | Type::Super | Type::HttpRequest | Type::Value => {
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
		_ = self.models.populate_properties(model.into(), &[]);
		let mut model_entry = self.models.get_mut_blocking(&model, loc!())?;
		let method_obj = model_entry.methods.as_mut()?.get_mut(&method)?;

		if method_obj
			.pending_eval
			.compare_exchange(false, true, Ordering::Acquire, Ordering::Relaxed)
			.is_err()
		{
			return None;
		}

		defer! {
			if let Some(model_entry) = self.models.get_mut_blocking(&model, loc!())
				&& let Some(methods) = model_entry.methods.as_ref()
				&& let Some(method) = methods.get(&method)
			{
				method.pending_eval.store(false, Ordering::Relaxed);
			}
		}

		let (argnames, mut scope) = parameters.unwrap_or_default();
		let cache_key = argnames
			.into_iter()
			.map(|arg| scope.get(&*arg).unwrap_or_else(|| _T!(Type::Value)))
			.collect::<Vec<_>>();
		if let Some(tid) = method_obj.eval_cache.get(&cache_key) {
			drop(model_entry);
			return Some(tid);
		}

		// Drop `model_entry` before the `?` may early-return: locals drop in reverse
		// declaration order, so an early return here would otherwise run the `defer!`
		// (which re-locks `self.models.get_mut_blocking(&model, loc!())`) while `model_entry` is still
		// held — a reentrant same-key deadlock.
		let location = method_obj.locations.first().cloned();
		drop(model_entry);
		let location = location?;

		let ast;
		let contents;
		let end_offset: ByteOffset;
		let path = location.path.to_path();
		if let Some(cached) = self.ast_cache.get(&path) {
			end_offset = rope_conv(location.range.end, cached.rope.slice(..));
			ast = cached.tree.clone();
			contents = String::from(cached.rope.clone());
		} else {
			contents = test_utils::fs::read_to_string(location.path.to_path()).unwrap();
			let rope = Rope::from_str(&contents);
			end_offset = rope_conv(location.range.end, rope.slice(..));
			let mut parser = Parser::new();
			parser.set_language(&tree_sitter_python::LANGUAGE.into()).unwrap();
			ast = parser.parse(contents.as_bytes(), None)?;
			self.ast_cache.insert(
				path,
				Arc::new(crate::index::AstCacheItem {
					tree: ast.clone(),
					rope,
				}),
			);
		}

		// TODO: Improve this heuristic
		fn is_toplevel_return(mut node: Node) -> bool {
			while node.kind() != "function_definition" {
				tracing::trace!("{}", node.kind());
				match node.parent() {
					Some(parent) => node = parent,
					None => return false,
				}
			}

			fn is_block_of_class(node: Node) -> bool {
				node.kind() == "block" && node.parent().is_some_and(|parent| parent.kind() == "class_definition")
			}

			if let Some(decoration) = node.parent()
				&& decoration.kind() == "decorated_definition"
			{
				return decoration.parent().is_some_and(is_block_of_class);
			}

			node.parent().is_some_and(is_block_of_class)
		}

		let (receiver, fn_scope) = match determine_scope(ast.root_node(), &contents, end_offset.0)? {
			ScopeAnchor::Method { receiver, body, .. } => (receiver, body),
			ScopeAnchor::Standalone(_) => return None,
		};
		let self_model = Type::Model(_R(model).into());
		scope.super_ = Some(receiver.into());
		scope.insert(receiver.to_string(), _T!(self_model.clone()));
		let offset = fn_scope.end_byte();
		let type_ = declared_rtype(fn_scope, &contents, &self_model).or_else(|| {
			Self::walk_scope(fn_scope, Some(scope), |scope, node| {
				let entered = self.build_scope(scope, node, offset, &contents).map_break(|_| None)?;
				// TODO: When implementing freestanding functions, make the toplevel check optional
				if node.kind() == "return_statement" && is_toplevel_return(node) {
					let Some(child) = node.python_nth_named_child::<0>() else {
						return ControlFlow::Continue(entered);
					};
					let Some(type_) = self.type_of(child, scope, &contents) else {
						return ControlFlow::Continue(entered);
					};

					let type_ = _TR!(type_);
					return match self.try_resolve_model(type_, scope) {
						Some(resolved) => ControlFlow::Break(Some(Type::Model(ImStr::from(_R(resolved))))),
						None => ControlFlow::Break(Some(type_.clone())),
					};
				}

				ControlFlow::Continue(entered)
			})
			.1
		});

		let mut model = self.models.get_mut_blocking(&model, loc!())?;
		let method = Arc::make_mut(model.methods.as_mut()?.get_mut(&method)?);

		let docstring = Self::parse_method_docstring(fn_scope, &contents)
			.map(|doc| ImStr::from(Method::postprocess_docstring(doc)));
		method.docstring = docstring;

		if let Some(type_) = type_ {
			let tid = _T!(type_);
			method.eval_cache.insert(cache_key.into_boxed_slice(), tid);
			Some(tid)
		} else {
			None
		}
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

/// Returns `(self_type, fn_scope, self_param)`.
///
/// `fn_scope` is customarily a `function_definition` node.
#[instrument(level = "trace", skip_all, ret)]
fn declared_rtype(fn_scope: Node, contents: &str, self_model: &Type) -> Option<Type> {
	if returns_self_decorator(fn_scope, contents) {
		return Some(self_model.clone());
	}
	let annotation = fn_scope.child_by_field_name("return_type")?;
	type_from_annotation(annotation, contents, self_model, &SourceNames::of(contents))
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

fn dunder_of(operator: &str) -> Option<&'static str> {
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

pub fn function_parameters(function: Node<'_>, contents: &str) -> Option<Box<[FunctionParam]>> {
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
			.skip(1)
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

/// The block whose bindings are visible at an offset.
pub enum ScopeAnchor<'out, 'node> {
	/// A function inside a class body, bound to the class through its first parameter.
	Method {
		/// The `_name` or `_inherit` of the class, when it declares a model.
		model: Option<Node<'node>>,
		receiver: &'out str,
		body: Node<'node>,
	},
	/// A function outside any class body, or the module itself.
	Standalone(Node<'node>),
}

impl<'node> ScopeAnchor<'_, 'node> {
	pub fn body(&self) -> Node<'node> {
		match self {
			ScopeAnchor::Method { body, .. } => *body,
			ScopeAnchor::Standalone(body) => *body,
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

fn method_anchor<'out, 'node>(function: Node<'node>, contents: &'out str) -> Option<ScopeAnchor<'out, 'node>> {
	if !is_method_of_class(function) {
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
		body: function,
	})
}

#[cfg(test)]
mod tests {

	use pretty_assertions::assert_eq;
	use ropey::Rope;
	use tower_lsp_server::ls_types::Position;
	use tree_sitter::Parser;

	use crate::analyze::{DictKey, Scope, Type, TypeArguments, class, type_cache};
	use crate::index::_I;
	use crate::test_utils::index::index_with_embedded_stubs;

	use crate::utils::{ByteOffset, rope_conv};
	use crate::{index::Index, test_utils::cases::foo::prepare_foo_index};

	#[test]
	fn views_inline_and_boxed_arguments_as_one_slice() {
		let arguments = |count| {
			(0..count)
				.map(|nth| _T!(Type::Model(format!("m{nth}").into())))
				.collect::<Vec<_>>()
		};

		for count in 0..4 {
			let held = TypeArguments::from(arguments(count).as_slice());
			assert_eq!(&*held, arguments(count).as_slice(), "{count} arguments");
			assert_eq!(held, arguments(count).into_iter().collect(), "{count} arguments");
		}
		assert!(matches!(
			TypeArguments::from(arguments(2).as_slice()),
			TypeArguments::Inline(_)
		));
		assert!(matches!(
			TypeArguments::from(arguments(3).as_slice()),
			TypeArguments::Boxed(_)
		));
	}

	#[test]
	fn test_stub_attribute() {
		let index = index_with_embedded_stubs((3, 12));
		let scope = Scope::default();
		let attribute = |type_: Type, attr: &str| index.type_of_attribute(&type_, attr, &scope);

		assert_eq!(attribute(_C!(class::DATE), "year"), Some(_C!(class::INT)));
		assert_eq!(attribute(_C!(class::DATETIME), "year"), Some(_C!(class::INT)));
		assert_eq!(
			attribute(_C!(class::DATE), "resolution"),
			Some(_C!("datetime.timedelta"))
		);
		assert_eq!(attribute(_C!(class::DATETIME), "min"), Some(_C!(class::DATETIME)));
		assert_eq!(
			attribute(_C!("builtins.ValueError"), "__cause__"),
			Some(_C!("builtins.BaseException"))
		);
		assert_eq!(attribute(_C!(class::DATE), "not_a_member"), None);
		assert_eq!(attribute(Type::Value, "year"), None);
	}

	fn type_of_expression(index: &Index, contents: &str, scope: &Scope) -> Option<Type> {
		let mut parser = Parser::new();
		parser.set_language(&tree_sitter_python::LANGUAGE.into()).unwrap();
		let ast = parser.parse(contents, None).unwrap();
		let expression = ast.root_node().child(0)?.child(0)?;
		index.type_of(expression, scope, contents).map(|it| _TR!(it).clone())
	}

	#[test]
	fn test_stub_call() {
		let index = index_with_embedded_stubs((3, 12));
		let mut scope = Scope::default();
		scope.insert("xs".to_string(), _T!(_C!(class::LIST, _T!(_C!(class::STR)))));
		scope.insert(
			"counts".to_string(),
			_T!(_C!("collections.Counter", _T!(_C!(class::STR)))),
		);
		scope.insert(
			"mapping".to_string(),
			_T!(_C!(class::DICT, _T!(_C!(class::STR)), _T!(_C!(class::INT)))),
		);
		let type_of = |source| type_of_expression(&index, source, &scope);

		assert_eq!(type_of("xs.pop()"), Some(_C!(class::STR)));
		assert_eq!(type_of("xs.pop(0)"), Some(_C!(class::STR)));
		assert_eq!(
			type_of("counts.popitem()"),
			Some(Type::Tuple(vec![_T!(_C!(class::STR)), _T!(_C!(class::INT))]))
		);
		assert_eq!(
			type_of("mapping.pop(key)"),
			Some(_C!(class::INT)),
			"the hardcoded dict arm answers items and get only"
		);
		assert_eq!(type_of("mapping.get(key)"), Some(_C!(class::INT)));
		assert_eq!(type_of("xs.not_a_method()"), None);
	}

	#[test]
	fn test_stub_attribute_without_an_interpreter() {
		let index = Index::default();
		assert_eq!(
			index.type_of_attribute(&_C!(class::DATE), "year", &Scope::default()),
			None
		);
	}

	#[test]
	fn test_type_display() {
		let index = Index::default();
		let display = |type_: Type| index.type_display(_T!(type_));

		assert_eq!(display(_C!(class::STR)).as_deref(), Some("str"));
		assert_eq!(display(_C!(class::ID)).as_deref(), Some("Id"));
		assert_eq!(display(_C!(class::LIST)).as_deref(), Some("list"));
		assert_eq!(
			display(_C!(class::LIST, _T!(_C!(class::STR)))).as_deref(),
			Some("list[str]")
		);
		assert_eq!(
			display(Type::Callable(_T!(_C!(class::INT)))).as_deref(),
			Some("Callable[..., int]")
		);
		assert_eq!(
			display(_C!(class::DICT, _T!(_C!(class::STR)), _T!(Type::Model("foo".into())))).as_deref(),
			Some(r#"dict[str, Model["foo"]]"#)
		);
		assert_eq!(
			display(Type::Tuple(vec![_T!(_C!(class::INT)), _T!(_C!(class::STR))])).as_deref(),
			Some("tuple[int, str]")
		);
		assert_eq!(
			display(Type::PythonMethod(
				_T!(_C!(class::LIST, _T!(_C!(class::STR)))),
				"pop".into()
			))
			.as_deref(),
			Some("list[str].pop")
		);
		assert_eq!(display(_C!(class::ITERABLE)).as_deref(), Some("Iterable"));
		assert_eq!(
			display(_C!(class::ITERABLE, _T!(_C!(class::INT)))).as_deref(),
			Some("Iterable[int]")
		);
	}

	#[test]
	fn test_determine_scope() {
		let mut parser = Parser::new();
		parser.set_language(&tree_sitter_python::LANGUAGE.into()).unwrap();
		let contents = r#"
class Foo(models.Model):
	_name = 'foo'
	def scope(self):
		pass
"#;
		let ast = parser.parse(contents, None).unwrap();
		let rope = Rope::from(contents);
		let fn_start: ByteOffset = rope_conv(Position { line: 3, character: 1 }, rope.slice(..));
		let fn_scope = ast
			.root_node()
			.named_descendant_for_byte_range(fn_start.0, fn_start.0)
			.unwrap();
		super::determine_scope(ast.root_node(), contents, fn_start.0)
			.unwrap_or_else(|| panic!("{}", fn_scope.to_sexp()));
	}

	#[test]
	fn types_an_ambient_class_as_the_class_itself() {
		let index = index_with_embedded_stubs((3, 12));
		let mut parser = Parser::new();
		parser.set_language(&tree_sitter_python::LANGUAGE.into()).unwrap();

		let mut type_at = |contents: &str, needle: &str| {
			let ast = parser.parse(contents, None).unwrap();
			let start = contents.rfind(needle).unwrap();
			let range = (ByteOffset(start)..ByteOffset(start + needle.len())).into();
			let (type_, _) = index.type_of_range(ast.root_node(), range, contents)?;
			index.type_display(type_)
		};

		assert_eq!(type_at("def f():\n\tstr\n", "str").as_deref(), Some("type[str]"));
		assert_eq!(
			type_at("def f():\n\tValueError\n", "ValueError").as_deref(),
			Some("type[ValueError]"),
			"every builtin class, not a hardcoded few"
		);
		assert_eq!(type_at("def f():\n\tlen\n", "len"), None, "a builtin function is not a class");
		assert_eq!(type_at("def f():\n\tnot_a_name\n", "not_a_name"), None);
		assert_eq!(
			type_at("def f():\n\tstr()\n", "str()").as_deref(),
			Some("str"),
			"calling the class builds an instance"
		);
		assert_eq!(
			type_at("def f():\n\tstr.split\n", "str.split").as_deref(),
			Some("type[str].split"),
			"a method read off the class"
		);
	}

	#[test]
	fn types_a_name_outside_any_class() {
		let index = index_with_embedded_stubs((3, 12));
		let mut parser = Parser::new();
		parser.set_language(&tree_sitter_python::LANGUAGE.into()).unwrap();

		let mut type_at = |contents: &str, needle: &str| {
			let ast = parser.parse(contents, None).unwrap();
			let start = contents.rfind(needle).unwrap();
			let range = (ByteOffset(start)..ByteOffset(start + needle.len())).into();
			let (type_, _) = index.type_of_range(ast.root_node(), range, contents)?;
			index.type_display(type_)
		};

		assert_eq!(
			type_at("def helper():\n\tgreeting = 'hi'\n\tgreeting\n", "greeting").as_deref(),
			Some("str"),
			"a plain function"
		);
		assert_eq!(
			type_at("def outer():\n\tcount = 1\n\tdef inner():\n\t\tcount\n", "count").as_deref(),
			Some("int"),
			"a function nested in a plain function"
		);
		assert_eq!(
			type_at("names = ['a']\nnames\n", "names").as_deref(),
			Some("list[str]"),
			"module level"
		);
	}

	#[test]
	fn test_resolve_method_returntype() {
		let index = Index {
			models: prepare_foo_index(),
			..Default::default()
		};

		assert_eq!(
			index.eval_method_rtype(_I("test").into(), _I("bar"), None),
			Some(type_cache().get_or_intern(Type::Model("foo".into())))
		)
	}

	#[test]
	fn test_super_analysis() {
		let index = Index {
			models: prepare_foo_index(),
			..Default::default()
		};

		assert_eq!(
			index.eval_method_rtype(_I("test").into(), _I("quux"), None),
			Some(type_cache().get_or_intern(Type::Model("foo".into())))
		);
	}

	#[test]
	fn test_scope_prep() {
		let index = Index {
			models: prepare_foo_index(),
			..Default::default()
		};

		let test_identity_ret = index
			.eval_method_rtype(_I("test_identity").into(), _I("quux"), None)
			.unwrap();
		let Type::DictBag(props) = _TR!(test_identity_ret) else {
			panic!("not a DictBag!");
		};

		assert_eq!(
			props.splay(),
			[
				(DictKey::String("int".into()), _T!(Type::Value)), // intentional, we aren't saving the default exprs yet
				(DictKey::String("self".into()), _T!(Type::Model("quux".into()))),
			],
		)
	}
}
