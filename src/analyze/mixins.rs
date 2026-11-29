use std::borrow::Cow;
use std::collections::HashSet;
use std::ops::ControlFlow;
use std::sync::Arc;

use tree_sitter::Node;

use super::{FORM_METHODS, Scope, ScopeAnchor, Type, determine_scope, type_cache};
use crate::index::{_I, _R, Index, PathSymbol};
use crate::model::{BASE_MODEL, ModelLocation, ModelName};
use crate::prelude::*;

pub struct UnknownMember<'text> {
	pub model: ModelName,
	pub member: &'text str,
	pub range: tree_sitter::Range,
}

pub struct ModelCall<'text> {
	pub model: ModelName,
	pub method: &'text str,
	pub range: tree_sitter::Range,
}

pub struct MethodMembers<'text> {
	pub owner: &'text str,
	pub unknown: Vec<UnknownMember<'text>>,
	pub calls: Vec<ModelCall<'text>>,
}

pub struct MixinDefinition {
	reported: HashSet<usize>,
	defers_members: bool,
	self_calls: Vec<ImStr>,
}

#[derive(Clone)]
pub struct MixinGap {
	pub mixin: ModelName,
	pub method: ImStr,
	pub member: ImStr,
	pub location: MinLoc,
}

impl Index {
	pub fn unknown_members<'text>(
		&self,
		root: Node,
		method: Node,
		contents: &'text str,
		instance: Option<ModelName>,
	) -> Option<MethodMembers<'text>> {
		let (owner, receiver, function) = match determine_scope(root, contents, method.start_byte())? {
			ScopeAnchor::Method {
				model,
				receiver,
				function,
			} => (model?, receiver, function),
			ScopeAnchor::Standalone(_) => return None,
		};
		let owner = &contents[owner.byte_range().shrink(1)];
		let receiver_model = instance.map_or(owner, |instance| _R(instance));
		let mut scope = Scope::default();
		scope.super_ = Some(receiver.into());
		scope.insert(
			receiver.to_string(),
			type_cache().get_or_intern(Type::Model(receiver_model.into())),
		);
		let mut unknown = vec![];
		let mut calls = vec![];
		let scope_end = function.end_byte();
		Index::walk_scope(function, Some(scope), |scope, node| {
			let entered = self.build_scope(scope, node, scope_end, contents)?;
			if node.kind() != "attribute" {
				return ControlFlow::Continue(entered);
			}
			let Some(attribute) = node.child_by_field_name("attribute") else {
				return ControlFlow::Continue(entered);
			};
			let member = &contents[attribute.byte_range()];
			if attribute.kind() != "identifier" || FORM_METHODS.contains(member) {
				return ControlFlow::Continue(entered);
			}
			let Some(object) = node.child_by_field_name("object") else {
				return ControlFlow::Continue(entered);
			};
			let Some(receiver) = self.type_of(object, scope, contents) else {
				return ControlFlow::Continue(entered);
			};
			let receiver = type_cache().resolve(receiver);
			let Some(model) = self.try_resolve_model(receiver, scope) else {
				return ControlFlow::Continue(entered);
			};
			let model = ModelName::from(model);
			if self.has_attribute(receiver, member, scope) {
				if node.parent().is_some_and(|parent| parent.kind() == "call") {
					calls.push(ModelCall {
						model,
						method: member,
						range: attribute.range(),
					});
				}
			} else if !member.starts_with('_') && !access_guarded_by_member_name(node, member, function, contents) {
				unknown.push(UnknownMember {
					model,
					member,
					range: attribute.range(),
				});
			}
			ControlFlow::Continue(entered)
		});
		Some(MethodMembers { owner, unknown, calls })
	}

	pub fn mixin_gaps(&self, model: ModelName, method: &str) -> Arc<[MixinGap]> {
		let key = (model, _I(method));
		if let Some(cached) = self.mixin_gaps_cache.get(&key) {
			return cached.clone();
		}
		self.mixin_gaps_cache.insert(key, Arc::from([]));
		let mut gaps = self.typecheck_mixin_method(model, method);
		let mut named = HashSet::new();
		gaps.retain(|gap: &MixinGap| named.insert(gap.member.clone()));
		let gaps: Arc<[MixinGap]> = gaps.into();
		self.mixin_gaps_cache.insert(key, gaps.clone());
		gaps
	}

	fn typecheck_mixin_method(&self, model: ModelName, method: &str) -> Vec<MixinGap> {
		let mixin_classes = self.mixin_classes_of(model);
		if mixin_classes.is_empty() {
			return vec![];
		}
		let Some(entry) = self.models.populate_properties(model, None) else {
			return vec![];
		};
		let locations = (entry.methods.as_ref())
			.and_then(|methods| methods.get(&_I(method)))
			.map(|declared| {
				declared
					.locations
					.iter()
					.map(|location| (**location).clone())
					.collect::<Vec<_>>()
			})
			.unwrap_or_default();
		drop(entry);
		let mut gaps = vec![];
		for location in locations {
			let Some((mixin, _)) = (mixin_classes.iter()).find(|(_, class)| {
				class.0.path == location.path
					&& class.0.range.start <= location.range.start
					&& location.range.start <= class.0.range.end
			}) else {
				continue;
			};
			let Some(parsed) = self.cached_ast(location.path.to_path()) else {
				continue;
			};
			let rope = parsed.rope.slice(..);
			let contents = Cow::from(rope);
			let root = parsed.tree.root_node();
			let ByteOffset(start) = rope_conv(location.range.start, rope);
			let Some(definition) = root.descendant_for_byte_range(start, start) else {
				continue;
			};
			let summary = self.mixin_definition(*mixin, location.path, root, definition, &contents);
			for called in summary.self_calls.iter() {
				gaps.extend(self.mixin_gaps(model, called).iter().cloned());
			}
			if !summary.defers_members {
				continue;
			}
			let Some(members) = self.unknown_members(root, definition, &contents, Some(model)) else {
				continue;
			};
			let gaps_here = (members.unknown.iter())
				.filter(|unknown| unknown.model == model && !summary.reported.contains(&unknown.range.start_byte));
			gaps.extend(gaps_here.map(|unknown| MixinGap {
				mixin: *mixin,
				method: method.into(),
				member: unknown.member.into(),
				location: MinLoc {
					path: location.path,
					range: span_conv(unknown.range),
				},
			}));
			for call in members.calls.iter().filter(|call| call.model == model) {
				gaps.extend(self.mixin_gaps(model, call.method).iter().cloned());
			}
		}
		gaps
	}

	fn mixin_definition(
		&self,
		mixin: ModelName,
		path: PathSymbol,
		root: Node,
		definition: Node,
		contents: &str,
	) -> Arc<MixinDefinition> {
		let key = (path, definition.start_byte());
		if let Some(cached) = self.mixin_definitions_cache.get(&key) {
			return cached.clone();
		}
		let members = self.unknown_members(root, definition, contents, None);
		let (unknown, calls) = members.map_or((vec![], vec![]), |members| (members.unknown, members.calls));
		let summary = Arc::new(MixinDefinition {
			reported: (unknown.iter())
				.filter(|unknown| unknown.model != mixin)
				.map(|unknown| unknown.range.start_byte)
				.collect(),
			defers_members: unknown.iter().any(|unknown| unknown.model == mixin),
			self_calls: (calls.iter())
				.filter(|call| call.model == mixin)
				.map(|call| call.method.into())
				.collect(),
		});
		self.mixin_definitions_cache.insert(key, summary.clone());
		summary
	}

	fn mixin_classes_of(&self, model: ModelName) -> Vec<(ModelName, ModelLocation)> {
		let mut pending = vec![model];
		let mut visited = HashSet::new();
		let mut classes = vec![];
		while let Some(ancestor) = pending.pop() {
			if !visited.insert(ancestor) || _R(ancestor) == BASE_MODEL {
				continue;
			}
			let Some(entry) = self.models.get(&ancestor) else {
				continue;
			};
			pending.extend(entry.ancestors.iter().copied());
			if ancestor != model && entry.storage.relies_on_inheritors() {
				let locations = entry.base.iter().chain(&entry.descendants).cloned();
				classes.extend(locations.map(|location| (ancestor, location)));
			}
		}
		classes
	}
}

fn access_guarded_by_member_name(access: Node<'_>, member: &str, function: Node<'_>, contents: &str) -> bool {
	let mut child = access;
	while let Some(parent) = child.parent()
		&& parent.id() != function.id()
	{
		let guard = match parent.kind() {
			"boolean_operator" => parent
				.child_by_field_name("left")
				.filter(|left| left.id() != child.id()),
			"if_statement" | "elif_clause" | "while_statement" => parent
				.child_by_field_name("condition")
				.filter(|condition| condition.id() != child.id()),
			"conditional_expression" => parent
				.python_nth_named_child::<1>()
				.filter(|condition| condition.id() != child.id()),
			_ => None,
		};
		if guard.is_some_and(|guard| names_member(guard, member, contents)) {
			return true;
		}
		child = parent;
	}
	false
}

fn names_member(guard: Node<'_>, member: &str, contents: &str) -> bool {
	if guard.kind() == "string_content" && &contents[guard.byte_range()] == member {
		return true;
	}
	let mut cursor = guard.walk();
	guard
		.named_children(&mut cursor)
		.any(|child| names_member(child, member, contents))
}
