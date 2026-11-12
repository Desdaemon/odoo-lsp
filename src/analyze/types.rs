use std::{
	fmt::{Debug, Write},
	hash::{Hash, Hasher},
	num::NonZero,
	ops::Deref,
	sync::{LazyLock, OnceLock},
};

use core::borrow::Borrow;

use dashmap::DashMap;
use lasso::Spur;

use super::Access;
use crate::ImStr;
use crate::index::{_G, _I, _R};
use crate::model::ModelName;

pub fn type_cache() -> &'static TypeCache {
	static CACHE: OnceLock<TypeCache> = OnceLock::new();
	CACHE.get_or_init(TypeCache::default)
}

#[derive(Clone, PartialEq, Eq, Hash)]
pub enum Type {
	Env,
	/// Functions that return another model, regardless of input.
	ModelFn(ImStr),
	Model(ImStr),
	Super,
	Method(TypeId, ImStr),
	/// Anything callable, carrying only what it returns.
	Callable(TypeId),
	/// `odoo.http.request`
	HttpRequest,
	Class(ReifiedClass),
	/// The class itself rather than an instance of it, e.g. `str`
	ClassObject(ReifiedClass),
	Module(ImStr),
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
	pub fn unparameterized(qualified_name: &str) -> Self {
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
			Type::ModelFn(model) => f.debug_tuple("ModelFn").field(model).finish(),
			Type::Model(model) => f.debug_tuple("Model").field(model).finish(),
			Type::Super => f.write_str("Super"),
			Type::Method(receiver, method) => f.debug_tuple("Method").field(receiver).field(method).finish(),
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
			Type::Module(module) => f.debug_tuple("Module").field(module).finish(),
			Type::Value => f.write_str("Value"),
		}
	}
}

impl Type {
	#[inline]
	pub(super) fn is_dictlike(&self) -> bool {
		match self {
			Type::DictBag(..) => true,
			Type::Class(_) => self.arguments_of(class::DICT).is_some(),
			Type::Env
			| Type::ModelFn(_)
			| Type::Model(_)
			| Type::Super
			| Type::Method(..)
			| Type::Callable(_)
			| Type::HttpRequest
			| Type::ClassObject(_)
			| Type::Module(_)
			| Type::Tuple(_)
			| Type::Value => false,
		}
	}
	#[inline]
	pub(super) fn arguments_of(&self, qualified_name: &str) -> Option<&[TypeId]> {
		let ReifiedClass(class, arguments) = self.instance_class()?;
		class.has_qualified_name(qualified_name).then_some(&arguments[..])
	}
	pub fn instance_class(&self) -> Option<&ReifiedClass> {
		match self {
			Type::Class(class) => Some(class),
			Type::Env
			| Type::ModelFn(_)
			| Type::Model(_)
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
	pub fn is_unknown(&self) -> bool {
		matches!(self, Type::Value)
	}
	pub fn is_callable(&self) -> bool {
		matches!(self, Type::Callable(_))
	}
}

impl Type {
	/// The class a member is read from, and which side it is read from.
	pub fn accessed_class(&self) -> Option<(&ReifiedClass, Access)> {
		static ENVIRONMENT: LazyLock<ReifiedClass> =
			LazyLock::new(|| ReifiedClass::unparameterized(class::ENVIRONMENT));
		static REQUEST: LazyLock<ReifiedClass> = LazyLock::new(|| ReifiedClass::unparameterized(class::REQUEST));
		match self {
			Type::Class(class) => Some((class, Access::OnInstance)),
			Type::ClassObject(class) => Some((class, Access::OnClass)),
			Type::Env => Some((&ENVIRONMENT, Access::OnInstance)),
			Type::HttpRequest => Some((&REQUEST, Access::OnInstance)),
			Type::ModelFn(_)
			| Type::Model(_)
			| Type::Super
			| Type::Method(..)
			| Type::Callable(_)
			| Type::DictBag(_)
			| Type::Tuple(_)
			| Type::Module(_)
			| Type::Value => None,
		}
	}
	pub fn model(&self) -> Option<ModelName> {
		match self {
			Type::Model(model) => Some(_G(model)?.into()),
			Type::Env
			| Type::ModelFn(_)
			| Type::Super
			| Type::Method(..)
			| Type::Callable(_)
			| Type::HttpRequest
			| Type::Class(_)
			| Type::ClassObject(_)
			| Type::DictBag(_)
			| Type::Tuple(_)
			| Type::Module(_)
			| Type::Value => None,
		}
	}
	pub fn model_method(&self) -> Option<(ModelName, &ImStr)> {
		match self {
			Type::Method(receiver, method) => Some((_TR!(*receiver).model()?, method)),
			Type::Env
			| Type::ModelFn(_)
			| Type::Model(_)
			| Type::Super
			| Type::Callable(_)
			| Type::HttpRequest
			| Type::Class(_)
			| Type::ClassObject(_)
			| Type::DictBag(_)
			| Type::Tuple(_)
			| Type::Module(_)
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
	pub const ENVIRONMENT: &str = "odoo.api.Environment";
	pub const REQUEST: &str = "odoo.http.Request";
	pub const REGISTRY: &str = "odoo.modules.registry.Registry";
	pub const QUERY: &str = "odoo.osv.query.Query";
	pub const FIELD: &str = "odoo.fields.Field";
	pub const NONE: &str = "types.NoneType";

	/// The classes an annotation may name without importing them.
	pub fn qualified_builtin(name: &str) -> Option<&'static str> {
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

pub(super) fn builtin_attribute_type(type_: &Type, attr: &str) -> Option<Type> {
	match (type_, attr) {
		(Type::Model(..) | Type::HttpRequest, "env") => Some(Type::Env),
		(Type::Env, "ref") => Some(Type::Method(_T!(Type::Env), "ref".into())),
		(Type::Env, "user") => Some(Type::Model("res.users".into())),
		(Type::Env, "company" | "companies") => Some(Type::Model("res.company".into())),
		(Type::HttpRequest, "website") => Some(Type::Model("website".into())),
		_ => None,
	}
}

pub(super) fn class_of(qualified_name: &str, element: Option<TypeId>) -> Type {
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
	pub fn has_qualified_name(self, qualified_name: &str) -> bool {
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

impl DictKey {
	pub fn is_string_literal(&self) -> bool {
		matches!(self, DictKey::String(_))
	}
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

impl FunctionParam {
	pub fn ends_positional_arguments(&self) -> bool {
		match self {
			FunctionParam::EitherEnd(_) | FunctionParam::Kwargs(_) => true,
			FunctionParam::Param(_) | FunctionParam::PosEnd | FunctionParam::Named(_) => false,
		}
	}
	pub fn keyword_names(parameters: &[Self]) -> Vec<&ImStr> {
		let mut nameable = vec![];
		for parameter in parameters {
			match parameter {
				FunctionParam::Param(name) | FunctionParam::Named(name) => nameable.push(name),
				FunctionParam::PosEnd => nameable.clear(),
				FunctionParam::EitherEnd(_) | FunctionParam::Kwargs(_) => {}
			}
		}
		nameable
	}
	pub fn bound_name(&self) -> Option<&ImStr> {
		match self {
			FunctionParam::Param(param) | FunctionParam::Named(param) => Some(param),
			FunctionParam::PosEnd | FunctionParam::EitherEnd(_) | FunctionParam::Kwargs(_) => None,
		}
	}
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
pub(super) enum PrepareCallScopeError {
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
		let slot = id.borrow().cache_slot();
		debug_assert!(slot < self.types.count(), "{slot} was never interned");
		unsafe { self.types.get_unchecked(slot) }
	}
}

#[repr(transparent)]
#[derive(Clone, Copy, PartialEq, Eq, Hash)]
pub struct TypeId(NonZero<u32>);

impl TypeId {
	#[inline]
	fn cache_slot(self) -> usize {
		self.0.get() as usize - 1
	}
	#[inline]
	pub fn is_dictlike(&self) -> bool {
		type_cache().resolve(self).is_dictlike()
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
