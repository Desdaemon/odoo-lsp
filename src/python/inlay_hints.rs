use std::borrow::Cow;
use std::ops::ControlFlow;

use tower_lsp_server::ls_types::{InlayHint, InlayHintKind, InlayHintLabel, InlayHintParams};

use crate::analyze::{FunctionParam, ReifiedClass, Scope, ScopeAnchor, Type, TypeId, method_anchor, type_cache};
use crate::backend::BackendInner;
use crate::index::Index;
use crate::prelude::*;

pub type PythonInlay = (ByteOffset, InlayHintKind, String);

impl BackendInner {
	pub(crate) fn python_inlay_hints(
		&self,
		params: InlayHintParams,
		rope: RopeSlice<'_>,
	) -> anyhow::Result<Option<Vec<InlayHint>>> {
		let file_path = params.text_document.uri.to_file_path().unwrap();
		let ast = some!(self.ast_map.get(file_path.to_str().unwrap()));
		let contents = Cow::from(rope);
		let range = rope_conv(params.range, rope);
		let hints = (self.index)
			.python_inlay_hints(ast.root_node(), &contents, range)
			.into_iter()
			.map(|(at, kind, label)| InlayHint {
				position: rope_conv(at, rope),
				label: InlayHintLabel::String(label),
				kind: Some(kind),
				text_edits: None,
				tooltip: None,
				padding_left: None,
				padding_right: Some(kind == InlayHintKind::PARAMETER),
				data: None,
			})
			.collect();
		Ok(Some(hints))
	}
}

impl Index {
	pub fn python_inlay_hints(&self, root: Node<'_>, contents: &str, range: ByteRange) -> Vec<PythonInlay> {
		let mut hints = vec![];
		for statement in root.named_children(&mut root.walk()) {
			if !range.intersects(statement.byte_range()) {
				continue;
			}
			for body in scope_bodies(statement) {
				if range.intersects(body.byte_range()) {
					self.collect_inlay_hints(body, contents, &range, &mut hints);
				}
			}
		}
		hints
	}
	fn collect_inlay_hints(
		&self,
		statement: Node<'_>,
		contents: &str,
		range: &ByteRange,
		hints: &mut Vec<PythonInlay>,
	) {
		let visible_range = range.erase();
		Index::walk_scope(statement, None, |scope, node| {
			if visible_range.contains(&node.start_byte()) {
				hints.extend(self.bound_type_hint(node, scope, contents));
				hints.extend(self.argument_hints(node, scope, contents).unwrap_or_default());
			}
			let entered = self.build_scope(scope, node, visible_range.end, contents)?;
			if node.kind() == "function_definition"
				&& let Some(ScopeAnchor::Method {
					model: Some(model),
					receiver,
					..
				}) = method_anchor(node, contents)
			{
				let model = &contents[model.byte_range().shrink(1)];
				scope.insert(
					receiver.to_string(),
					type_cache().get_or_intern(Type::Model(model.into())),
				);
				scope.super_ = Some(receiver.into());
			}
			ControlFlow::Continue(entered)
		});
	}
	fn bound_type_hint(&self, node: Node<'_>, scope: &Scope, contents: &str) -> Option<PythonInlay> {
		let (target, value, bound_type) = match node.kind() {
			"assignment" if node.child_by_field_name("type").is_none() => {
				let value = node.child_by_field_name("right")?;
				(
					node.child_by_field_name("left")?,
					value,
					self.type_of(value, scope, contents)?,
				)
			}
			"for_statement" => {
				let value = node.child_by_field_name("right")?;
				let iterated = self.type_of(value, scope, contents)?;
				(
					node.child_by_field_name("left")?,
					value,
					self.type_of_iterable(iterated)?,
				)
			}
			_ => return None,
		};
		if target.kind() != "identifier" {
			return None;
		}
		let label = self.bound_type_label(bound_type, &contents[value.byte_range()])?;
		Some((ByteOffset(target.end_byte()), InlayHintKind::TYPE, label))
	}
	fn bound_type_label(&self, bound_type: TypeId, value: &str) -> Option<String> {
		let displayed = match type_cache().resolve(bound_type) {
			Type::Model(model) if !value.contains(&**model) => self.type_display(bound_type),
			Type::Class(ReifiedClass(_, arguments)) if !arguments.is_empty() => self.type_display(bound_type),
			Type::Model(_)
			| Type::Class(_)
			| Type::ClassObject(_)
			| Type::Env
			| Type::ModelFn(_)
			| Type::Super
			| Type::Method(..)
			| Type::Callable(_)
			| Type::HttpRequest
			| Type::DictBag(_)
			| Type::Tuple(_)
			| Type::Module(_)
			| Type::Value => None,
		}?;
		Some(format!(": {displayed}"))
	}
	fn argument_hints(&self, node: Node<'_>, scope: &Scope, contents: &str) -> Option<Vec<PythonInlay>> {
		if node.kind() != "call" {
			return None;
		}
		let callee = node.child_by_field_name("function")?;
		let argument_list = node.child_by_field_name("arguments")?;
		let called = self.type_of(callee, scope, contents)?;
		let (.., method) = self.called_method(called)?;
		let mut names = method
			.arguments
			.as_deref()?
			.iter()
			.take_while(|param| !matches!(param, FunctionParam::EitherEnd(_) | FunctionParam::Kwargs(_)))
			.filter_map(|param| match param {
				FunctionParam::Param(name) | FunctionParam::Named(name) => Some(name),
				FunctionParam::PosEnd | FunctionParam::EitherEnd(_) | FunctionParam::Kwargs(_) => None,
			});
		let mut cursor = argument_list.walk();
		let mut hints = vec![];
		for argument in argument_list.named_children(&mut cursor) {
			match argument.kind() {
				"keyword_argument" | "list_splat" | "dictionary_splat" => break,
				"comment" => continue,
				_ => {}
			}
			let Some(name) = names.next() else { break };
			let argument_text = &contents[argument.byte_range()];
			let member = (argument_text.rsplit_once('.')).map_or(argument_text, |(_, member)| member);
			if member != &**name {
				hints.push((
					ByteOffset(argument.start_byte()),
					InlayHintKind::PARAMETER,
					format!("{name}:"),
				));
			}
		}
		Some(hints)
	}
}

fn scope_bodies<'node>(statement: Node<'node>) -> Vec<Node<'node>> {
	if statement.kind() != "class_definition" {
		return vec![statement];
	}
	let Some(body) = statement.child_by_field_name("body") else {
		return vec![];
	};
	body.named_children(&mut body.walk()).collect()
}
