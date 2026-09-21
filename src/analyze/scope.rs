use std::{borrow::Borrow, collections::HashMap, fmt::Debug, iter::FusedIterator, sync::Arc};

use tracing::instrument;

use super::{Series, SourceNames, Type, TypeId, type_cache};
use crate::ImStr;

/// The current environment, populated from the AST statement by statement.
#[derive(Default, Clone)]
pub struct Scope {
	variables: HashMap<String, TypeId>,
	pub parent: Option<Box<Scope>>,
	/// TODO: Allow super(_, \<self>)
	pub super_: Option<ImStr>,
	/// TODO: Seed this from `odoo/release.py`'s `version_info`; only `__odoolsp_override` sets it today.
	pub series: Option<Series>,
	names: Option<Arc<SourceNames>>,
}

impl Debug for Scope {
	fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
		f.debug_tuple("Scope").field(&"..").finish()
	}
}

impl Scope {
	pub fn new(parent: Option<Scope>) -> Self {
		Self {
			names: parent.as_ref().and_then(|parent| parent.names.clone()),
			series: parent.as_ref().and_then(|parent| parent.series),
			parent: parent.map(Box::new),
			..Default::default()
		}
	}
	pub fn read_names_of(&mut self, source: &str) {
		if self.names.is_none() {
			self.names = Some(Arc::new(SourceNames::of(source)));
		}
	}
	pub fn names(&self) -> Option<&SourceNames> {
		self.names.as_deref()
	}
	#[inline]
	pub fn get(&self, key: impl Borrow<str>) -> Option<TypeId> {
		fn impl_(self_: &Scope, key: &str) -> Option<TypeId> {
			self_
				.variables
				.get(key)
				.copied()
				.or_else(|| self_.parent.as_ref()?.get(key))
		}
		impl_(self, key.borrow())
	}
	#[inline]
	pub fn resolve(&self, key: impl Borrow<str>) -> Option<&'static Type> {
		self.get(key).map(|tid| type_cache().resolve(tid))
	}
	#[instrument(level = "trace", ret, skip(self))]
	pub fn insert(&mut self, key: String, value: TypeId) {
		self.variables.insert(key, value);
	}
	pub fn update(&mut self, key: &str, edit: impl FnOnce(&mut Type) -> bool) -> bool {
		fn binding<'me>(self_: &'me mut Scope, key: &str) -> Option<&'me mut TypeId> {
			if self_.variables.contains_key(key) {
				return self_.variables.get_mut(key);
			}
			binding(self_.parent.as_mut()?, key)
		}
		let Some(binding) = binding(self, key) else {
			return false;
		};
		let mut type_ = type_cache().resolve(*binding).clone();
		if !edit(&mut type_) {
			return false;
		}
		*binding = type_cache().get_or_intern(type_);
		true
	}
	pub fn enter(&mut self, inherit_super: bool) {
		*self = Scope::new(Some(core::mem::take(self)));
		if inherit_super {
			self.super_ = self.parent.as_ref().unwrap().super_.clone();
		}
	}
	pub fn exit(&mut self) {
		if let Some(parent) = self.parent.take() {
			*self = *parent;
		}
	}
	/// Iterates over the current scope and its parents.
	/// If the same variable is defined multiple times in the tree,
	/// each definition is returned from innermost to outermost.
	pub fn iter(&self) -> impl Iterator<Item = (&str, TypeId)> {
		Iter {
			variables: self.variables.iter(),
			parent: self.parent.as_deref(),
		}
	}
}

struct Iter<'a> {
	variables: std::collections::hash_map::Iter<'a, String, TypeId>,
	parent: Option<&'a Scope>,
}

impl FusedIterator for Iter<'_> {}

impl<'a> Iterator for Iter<'a> {
	type Item = (&'a str, TypeId);
	fn next(&mut self) -> Option<Self::Item> {
		if let Some((key, value)) = self.variables.next() {
			return Some((key.as_str(), *value));
		}

		let parent = self.parent.take()?;
		self.parent = parent.parent.as_deref();
		self.variables = parent.variables.iter();
		let (key, value) = self.variables.next()?;
		Some((key.as_str(), *value))
	}
}
