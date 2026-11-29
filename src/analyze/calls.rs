use std::borrow::Cow;

use scopeguard::defer;
use tree_sitter::Node;

use super::{
	Access, Binding, DictKey, EVALUATING_FUNCTIONS, FunctionParam, Index, PrepareCallScopeError, Properties, Scope,
	Type, TypeId, class, function_parameters, recordset_call, stub_types,
};
use crate::ImStr;
use crate::model::{Method, ModelName};
use crate::prelude::*;

pub(super) fn call_argument<'out>(call: Node<'out>, position: usize, name: &str, contents: &str) -> Option<Node<'out>> {
	let arguments = call.python_nth_named_child::<1>()?;
	let mut cursor = arguments.walk();
	let mut positional = 0;
	for argument in arguments.named_children(&mut cursor) {
		let Some((keyword, value)) = argument.as_keyword_argument() else {
			if positional == position {
				return Some(argument);
			}
			positional += 1;
			continue;
		};
		if &contents[keyword.byte_range()] == name {
			return Some(value);
		}
	}
	None
}

pub(super) fn string_literal_contents<'out>(node: Node<'_>, contents: &'out str) -> Vec<&'out str> {
	if let Some(single) = dig!(node, string_content[1]) {
		return vec![&contents[single.byte_range()]];
	}
	let mut cursor = node.walk();
	node.named_children(&mut cursor)
		.filter_map(|item| dig!(item, string_content[1]))
		.map(|item| &contents[item.byte_range()])
		.collect()
}

pub enum Aggregate {
	Unchanged,
	Count,
	Average,
	Truth,
	Rows,
	Recordset,
}

pub fn parse_aggregate_spec(spec: &str) -> (&str, &str, Option<Aggregate>) {
	let Some((alias, applied)) = spec.split_once(':') else {
		return (spec, spec, Some(Aggregate::Unchanged));
	};
	let (function, field) = match applied.split_once('(') {
		Some((function, field)) => (function, field.trim_end_matches(')')),
		None => (applied, alias),
	};
	let aggregate = match function {
		"sum" | "min" | "max" => Some(Aggregate::Unchanged),
		"count" | "count_distinct" => Some(Aggregate::Count),
		"avg" => Some(Aggregate::Average),
		"bool_and" | "bool_or" => Some(Aggregate::Truth),
		"array_agg" => Some(Aggregate::Rows),
		"recordset" => Some(Aggregate::Recordset),
		_ => None,
	};
	(alias, field, aggregate)
}

impl Index {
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
				Some(Type::Method(receiver, method)) => {
					if let Some(model) = _TR!(*receiver).model() {
						let returns = self.eval_method_rtype(_I(method).into(), model.into(), None);
						*type_ = Some(_T!(Type::Callable(returns.unwrap_or_else(|| _T!(Type::Value)))));
					}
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
		let qualified_name = scope.names()?.qualified_declaration(&contents[argument.byte_range()])?;
		let returns = stub_types::eval_declared_rtype(stubs, &qualified_name, &[element])?;
		Some(_T!(Type::Callable(_T!(returns))))
	}
	fn eval_declared_call(&self, call: Node<'_>, name: &str, scope: &Scope, contents: &str) -> Option<TypeId> {
		let qualified_name = match scope.names()?.binding_of(name) {
			Binding::Declared => return self.eval_local_call(call, name, scope, contents),
			Binding::Imported(path) => path,
			Binding::Free => Cow::Owned(format!("builtins.{name}")),
		};
		let arguments = self.argument_types(call, scope, contents);
		if let Some(returns) = stub_types::eval_declared_rtype(self.stubs.get()?, &qualified_name, &arguments) {
			return Some(_T!(returns));
		}
		self.eval_imported_function_call(&qualified_name, call, scope, contents)
	}
	fn eval_local_call(&self, call: Node<'_>, name: &str, scope: &Scope, contents: &str) -> Option<TypeId> {
		let mut module = call;
		while let Some(parent) = module.parent() {
			module = parent;
		}
		let function = module_function(module, name, contents)?;
		self.eval_called_function_rtype(function, call, scope, contents, contents)
	}
	fn eval_imported_function_call(
		&self,
		qualified_name: &str,
		call: Node<'_>,
		scope: &Scope,
		contents: &str,
	) -> Option<TypeId> {
		let stubs = self.stubs.get()?;
		let (module, name) = qualified_name.rsplit_once('.')?;
		let (module, name) = stubs.declaration_of(module, name)?.symbol()?;
		let parsed = self.cached_ast(stubs.resolve_module(&module)?)?;
		let source = String::from(parsed.rope.clone());
		let function = module_function(parsed.tree.root_node(), &name, &source)?;
		self.eval_called_function_rtype(function, call, scope, contents, &source)
	}
	fn eval_called_function_rtype(
		&self,
		function: Node<'_>,
		call: Node<'_>,
		scope: &Scope,
		contents: &str,
		source: &str,
	) -> Option<TypeId> {
		if !EVALUATING_FUNCTIONS.with_borrow_mut(|evaluating| evaluating.insert(function.id())) {
			return None;
		}
		defer! {
			EVALUATING_FUNCTIONS.with_borrow_mut(|evaluating| evaluating.remove(&function.id()));
		}
		let bound = self.bind_call_scope(function, call, scope, contents, source)?;
		Some(_T!(self.eval_returned_rtype(function, bound, source)?))
	}
	fn bind_call_scope(
		&self,
		function: Node<'_>,
		call: Node<'_>,
		scope: &Scope,
		contents: &str,
		source: &str,
	) -> Option<Scope> {
		let parameters = function_parameters(function, source)?;
		let argument_list = call.python_nth_named_child::<1>()?;
		let mut cursor = argument_list.walk();
		let arguments = argument_list
			.named_children(&mut cursor)
			.filter(|argument| !argument.is_extra());

		let mut bound = Scope::new(None);
		bound.parse_source_names_once(source);
		let mut positional = 0;
		for (argument, type_) in arguments.zip(self.argument_types(call, scope, contents)) {
			let parameter = match argument.as_keyword_argument() {
				Some((keyword, _)) => &contents[keyword.byte_range()],
				None => {
					positional += 1;
					match parameters.get(positional - 1).and_then(FunctionParam::bound_name) {
						Some(parameter) => parameter.as_str(),
						None => continue,
					}
				}
			};
			let Some(type_) = type_ else { continue };
			bound.insert(parameter.to_string(), type_);
		}
		Some(bound)
	}
	pub(super) fn type_of_call_node(&self, call: Node<'_>, scope: &Scope, contents: &str) -> Option<TypeId> {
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
					if let Some(Type::ClassObject(class)) =
						self.type_of(arg, scope, contents).map(|arg| _TR!(arg).clone())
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
				name if scope.get(name).is_none() => return self.eval_declared_call(call, name, scope, contents),
				_ => {}
			};
		}

		let func = self.type_of(func, scope, contents)?;
		match _TR!(func) {
			Type::Callable(returns) => Some(*returns),
			Type::ModelFn(model) => Some(_T!(Type::Model(model.clone()))),
			Type::Model(model) => Some(_T!(Type::Model(model.clone()))),
			Type::Super => scope.get(scope.super_.as_deref()?),
			Type::Method(receiver, method) => self.eval_bound_call(*receiver, method, call, scope, contents),
			Type::ClassObject(class) => {
				let arguments = self.argument_types(call, scope, contents);
				let returns = stub_types::eval_declared_rtype(self.stubs.get()?, class.0.qualified_name(), &arguments)?;
				Some(_T!(returns))
			}
			callable @ (Type::Class(_) | Type::Env | Type::HttpRequest) => {
				let (class, _) = callable.accessed_class()?;
				let arguments = self.argument_types(call, scope, contents);
				let returns =
					stub_types::eval_call_rtype(self.stubs.get()?, class, "__call__", &arguments, Access::OnInstance)?;
				Some(_T!(returns))
			}
			Type::Value | Type::DictBag(..) | Type::Tuple(..) | Type::Module(_) => None,
		}
	}

	fn eval_bound_call(
		&self,
		receiver: TypeId,
		method: &ImStr,
		call: Node<'_>,
		scope: &Scope,
		contents: &str,
	) -> Option<TypeId> {
		if matches!(_TR!(receiver), Type::Env) && method.as_str() == "ref" {
			let xml_id = dig!(call, [1].[0].string_content[1])?;
			let record = self.records.get(&_G(&contents[xml_id.byte_range()])?)?;
			let model = match record.model {
				Some(model) => _R(model).into(),
				None => "_unknown".into(),
			};
			return Some(_T!(Type::Model(model)));
		}
		if let Some(model) = _TR!(receiver).model() {
			return self.eval_model_call(model, method, call, scope, contents);
		}
		if let Some([key, value]) = _TR!(receiver).arguments_of(class::DICT) {
			match method.as_str() {
				"items" => return Some(_T!(_C!(class::ITERABLE, _T!(Type::Tuple(vec![*key, *value]))))),
				"get" => return Some(*value),
				"setdefault" => {
					let default = dig!(call, [1].[1]).and_then(|node| self.type_of(node, scope, contents));
					return Some(default.map_or(*value, |default| super::known_type_or(*value, default)));
				}
				_ => {}
			}
		}
		match _TR!(receiver) {
			Type::DictBag(items) if matches!(method.as_str(), "get" | "setdefault") => {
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
			type_ => {
				let (class, access) = type_.accessed_class()?;
				let stubs = self.stubs.get()?;
				let arguments = self.argument_types(call, scope, contents);
				let returns = stub_types::eval_call_rtype(stubs, class, method, &arguments, access)?;
				Some(_T!(returns))
			}
		}
	}
	fn eval_model_call(
		&self,
		model: ModelName,
		method: &ImStr,
		call: Node<'_>,
		scope: &Scope,
		contents: &str,
	) -> Option<TypeId> {
		match method.as_str() {
			"mapped" => {
				// (call (_) @func (argument_list . [(string) (lambda)] @mapped))
				let mapped = dig!(call, [1].[0])?;
				match mapped.kind() {
					"string" => {
						let mut model: Spur = model.into();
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
			"grouped" => {
				// (call (_) @func (argument_list . [(string) (lambda)] @mapped))
				let grouped = dig!(call, [1].[0])?;
				match grouped.kind() {
					"string" => {
						let mut model: Spur = model.into();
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
			"_read_group" => {
				let model = Type::Model(_R(model).into());
				let mut columns = vec![];
				if let Some(groupby) = call_argument(call, 1, "groupby", contents) {
					for spec in string_literal_contents(groupby, contents) {
						columns.push(self.read_group_groupby_type(&model, spec, scope));
					}
				}
				if let Some(aggregates) = call_argument(call, 2, "aggregates", contents) {
					for spec in string_literal_contents(aggregates, contents) {
						columns.push(self.read_group_aggregate_type(&model, spec, scope));
					}
				}
				Some(_T!(_C!(class::LIST, _T!(Type::Tuple(columns)))))
			}
			"read" => self.eval_read_rows(model, call_argument(call, 0, "fields", contents), scope, contents),
			"search_read" => self.eval_read_rows(model, call_argument(call, 1, "fields", contents), scope, contents),
			"read_group" => {
				let model = Type::Model(_R(model).into());
				let mut rows = Properties::default();
				rows.set_key("__count".into(), _T!(_C!(class::INT)));
				if let Some(groupby) = call_argument(call, 2, "groupby", contents) {
					// TODO: under the default `lazy=True` only the first groupby is a row key, and it holds a
					// label for a date granularity or an (id, name) pair for a relation
					for key in string_literal_contents(groupby, contents) {
						rows.set_key(key.into(), _T!(Type::Value));
					}
				}
				if let Some(fields) = call_argument(call, 1, "fields", contents) {
					for spec in string_literal_contents(fields, contents) {
						let (alias, ..) = parse_aggregate_spec(spec);
						rows.set_key(alias.into(), self.read_group_aggregate_type(&model, spec, scope));
					}
				}
				Some(_T!(_C!(class::LIST, _T!(Type::DictBag(rows)))))
			}
			_ => _G(method)
				.and_then(|declared| self.eval_declared_method(model, declared, call, scope, contents))
				.or_else(|| Some(_T!(recordset_call(model, method, self.series_at(scope))?))),
		}
	}
	fn read_group_groupby_type(&self, model: &Type, spec: &str, scope: &Scope) -> TypeId {
		let field = spec.split_once(':').map_or(spec, |(field, _)| field);
		if field == "id" {
			return _T!(model.clone());
		}
		match self.type_of_attribute(model, field, scope) {
			Some(type_) => _T!(type_),
			None => _T!(Type::Value),
		}
	}
	fn read_group_aggregate_type(&self, model: &Type, spec: &str, scope: &Scope) -> TypeId {
		if spec == "__count" {
			return _T!(_C!(class::INT));
		}
		let (_, field, aggregate) = parse_aggregate_spec(spec);
		let aggregated = self.type_of_attribute(model, field, scope);
		match aggregate {
			Some(Aggregate::Unchanged) => aggregated.map_or_else(|| _T!(Type::Value), |it| _T!(it)),
			Some(Aggregate::Count) => _T!(_C!(class::INT)),
			Some(Aggregate::Average) => _T!(_C!(class::FLOAT)),
			Some(Aggregate::Truth) => _T!(_C!(class::BOOL)),
			Some(Aggregate::Rows) => {
				let item = aggregated.map_or_else(|| _T!(Type::Value), |it| _T!(it));
				_T!(_C!(class::LIST, item))
			}
			Some(Aggregate::Recordset) => match aggregated {
				Some(comodel @ Type::Model(_)) => _T!(comodel),
				_ => _T!(model.clone()),
			},
			None => _T!(Type::Value),
		}
	}
	fn eval_read_rows(
		&self,
		model: ModelName,
		fields: Option<Node<'_>>,
		scope: &Scope,
		contents: &str,
	) -> Option<TypeId> {
		let rows = match fields {
			Some(fields) => {
				let model = Type::Model(_R(model).into());
				let mut rows = Properties::default();
				for key in string_literal_contents(fields, contents) {
					if let Some(field_type) = self.type_of_attribute(&model, key, scope) {
						rows.set_key(key.into(), _T!(field_type));
					}
				}
				Type::DictBag(rows)
			}
			None => _C!(class::DICT),
		};
		Some(_T!(_C!(class::LIST, _T!(rows))))
	}
	fn eval_declared_method(
		&self,
		model: ModelName,
		method: Spur,
		call: Node<'_>,
		scope: &Scope,
		contents: &str,
	) -> Option<TypeId> {
		let args = self.prepare_call_scope(model, method.into(), call, scope, contents);
		match args {
			Ok(args) => self.eval_method_rtype(method.into(), model.into(), args),
			Err(PrepareCallScopeError::NeedsArguments) => {
				self.eval_method_rtype(method.into(), model.into(), None);
				let args = self
					.prepare_call_scope(model, method.into(), call, scope, contents)
					.inspect_err(|_| {
						error!(
							"bug: eval_method_rtype could not prepare args after first eval for {}::{}",
							_R(model),
							_R(method)
						)
					})
					.unwrap_or_default();
				self.eval_method_rtype(method.into(), model.into(), args)
			}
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

		let model = some!(self.models.populate_properties(model, None));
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
}

fn module_function<'node>(module: Node<'node>, name: &str, contents: &str) -> Option<Node<'node>> {
	(module.named_children(&mut module.walk()))
		.map(super::unwrap_decorated)
		.filter(|statement| statement.kind() == "function_definition")
		.find(|function| {
			function
				.child_by_field_name("name")
				.is_some_and(|declared| &contents[declared.byte_range()] == name)
		})
}
