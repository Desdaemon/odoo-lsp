use std::borrow::Cow;
use std::ops::ControlFlow;

use tower_lsp_server::ls_types::{InlayHint, InlayHintKind, InlayHintLabel, InlayHintParams};

use crate::analyze::{ReifiedClass, Scope, ScopeAnchor, Type, TypeId, method_anchor, type_cache};
use crate::backend::Backend;
use crate::index::Index;
use crate::prelude::*;

impl Backend {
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
			.map(|(at, label)| InlayHint {
				position: rope_conv(at, rope),
				label: InlayHintLabel::String(label),
				kind: Some(InlayHintKind::TYPE),
				text_edits: None,
				tooltip: None,
				padding_left: None,
				padding_right: None,
				data: None,
			})
			.collect();
		Ok(Some(hints))
	}
}

impl Index {
	pub fn python_inlay_hints(&self, root: Node<'_>, contents: &str, range: ByteRange) -> Vec<(ByteOffset, String)> {
		let mut hints = vec![];
		for statement in root.named_children(&mut root.walk()) {
			if range.intersects(statement.byte_range()) {
				self.collect_inlay_hints(statement, contents, &range, &mut hints);
			}
		}
		hints
	}
	fn collect_inlay_hints(
		&self,
		statement: Node<'_>,
		contents: &str,
		range: &ByteRange,
		hints: &mut Vec<(ByteOffset, String)>,
	) {
		let visible_range = range.erase();
		Index::walk_scope(statement, None, |scope, node| {
			if visible_range.contains(&node.start_byte())
				&& let Some(hint) = self.inlay_hint_of(node, scope, contents)
			{
				hints.push(hint);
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
	fn inlay_hint_of(&self, node: Node<'_>, scope: &Scope, contents: &str) -> Option<(ByteOffset, String)> {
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
		let label = self.inlay_label(bound_type, &contents[value.byte_range()])?;
		Some((ByteOffset(target.end_byte()), label))
	}
	fn inlay_label(&self, bound_type: TypeId, value: &str) -> Option<String> {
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
			| Type::Value => None,
		}?;
		Some(format!(": {displayed}"))
	}
}
