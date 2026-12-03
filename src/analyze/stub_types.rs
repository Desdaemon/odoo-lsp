use std::borrow::Cow;
use std::collections::{HashMap, VecDeque};
use std::fmt::Write;
use std::ops::Range;
use std::sync::{Arc, Mutex, PoisonError};

use tree_sitter::Node;

use python_stubs::{
	Ancestor, Declared, Function, Guards, Import, Parameter, ParameterKind, StubModule, Stubs, Symbol, TypeExpr,
};

use super::{ClassId, ReifiedClass, Type, TypeArguments, TypeId, class, type_cache};

const DEPTH_BUDGET: u8 = 16;

pub struct SourceNames(StubModule);

const RECENT_SOURCES: usize = 8;

impl SourceNames {
	pub fn parse(source: &str) -> Arc<Self> {
		static RECENT: Mutex<VecDeque<(Arc<str>, Arc<SourceNames>)>> = Mutex::new(VecDeque::new());
		let recent_names = |recent: &VecDeque<(Arc<str>, Arc<SourceNames>)>| {
			(recent.iter()).find_map(|(text, names)| (**text == *source).then(|| names.clone()))
		};
		if let Some(names) = recent_names(&RECENT.lock().unwrap_or_else(PoisonError::into_inner)) {
			return names;
		}
		let guards = Guards {
			source,
			version: None,
			platform: None,
		};
		let names = Arc::new(Self(StubModule::parse(&guards).unwrap_or_default()));
		let mut recent = RECENT.lock().unwrap_or_else(PoisonError::into_inner);
		if recent.len() == RECENT_SOURCES {
			recent.pop_back();
		}
		recent.push_front((source.into(), names.clone()));
		names
	}
	pub fn binding_of(&self, name: &str) -> Binding<'_> {
		if self.0.symbols.contains_key(name) {
			return Binding::Declared;
		}
		let Some(import) = self.import_of(name) else {
			return Binding::Free;
		};
		Binding::Imported(match &import.name {
			Some(imported) => Cow::Owned(format!("{}.{imported}", import.module)),
			None if import.alias.is_some() => Cow::Borrowed(&*import.module),
			None => Cow::Borrowed(import.bound_name()),
		})
	}
	pub fn binding_of_head(&self, name: &str) -> Binding<'_> {
		let (head, member) = split_head(name);
		match self.binding_of(head) {
			Binding::Imported(path) => Binding::Imported(dotted_with_member(path, member)),
			Binding::Declared => Binding::Declared,
			Binding::Free => Binding::Free,
		}
	}
	pub fn qualified_class(&self, name: &str) -> Option<Cow<'_, str>> {
		let (head, member) = split_head(name);
		let head = match self.binding_of(head) {
			// FIXME: a class declared in this file is no type, so an annotation naming it reads as nothing
			Binding::Declared => return None,
			Binding::Imported(path) => path,
			// TODO: look a free name up in the stubs; an annotation is lowered without them
			Binding::Free => Cow::Borrowed(class::qualified_builtin(head)?),
		};
		Some(dotted_with_member(head, member))
	}
	pub fn binds_name(&self, name: &str) -> bool {
		match self.binding_of(name) {
			Binding::Declared | Binding::Imported(_) => true,
			Binding::Free => false,
		}
	}
	pub fn imports_module(&self, module: &str) -> bool {
		(self.0.imports.iter()).any(|import| import.name.is_none() && &*import.module == module)
	}
	pub fn import_of(&self, name: &str) -> Option<&Import> {
		self.0.imports.iter().find(|import| import.bound_name() == name)
	}
	pub fn names_bound_before(&self, cutoff: usize) -> impl Iterator<Item = (&str, ModuleBinding<'_>)> {
		let declared = (self.0.symbols.iter())
			.filter(move |(_, symbol)| symbol.range().start < cutoff)
			.map(|(name, symbol)| (&**name, ModuleBinding::Declared(symbol)));
		let imported = (self.0.imports.iter())
			.filter(move |import| import.range.start < cutoff)
			.map(|import| (import.bound_name(), ModuleBinding::Imported(import)));
		declared.chain(imported)
	}
	pub fn qualified_declaration(&self, name: &str) -> Option<Cow<'_, str>> {
		match self.binding_of(name) {
			Binding::Declared => None,
			Binding::Imported(path) => Some(path),
			Binding::Free => Some(Cow::Owned(format!("builtins.{name}"))),
		}
	}
}

pub enum ModuleBinding<'a> {
	Declared(&'a Symbol),
	Imported(&'a Import),
}

/// What a name means in the source it was read from.
pub enum Binding<'a> {
	/// Defined in this file.
	Declared,
	/// Bound by an import to this qualified path.
	Imported(Cow<'a, str>),
	/// Not bound here.
	// TODO: a parameter or a local assignment reads as free; a nested declaration is answered by the caller
	Free,
}

fn split_head(name: &str) -> (&str, Option<&str>) {
	name.split_once('.')
		.map_or((name, None), |(head, member)| (head, Some(member)))
}

fn dotted_with_member<'a>(head: Cow<'a, str>, member: Option<&str>) -> Cow<'a, str> {
	match member {
		Some(member) => Cow::Owned(format!("{head}.{member}")),
		None => head,
	}
}

pub type Bindings = HashMap<Arc<str>, Type>;

pub fn type_of_expr(
	stubs: &Stubs,
	module: &str,
	expr: &TypeExpr,
	receiver: Option<&ReifiedClass>,
	bindings: &Bindings,
) -> Option<Type> {
	StubTypeResolver {
		stubs,
		receiver,
		bindings,
	}
	.type_of(module, expr, DEPTH_BUDGET)
}

/// Which side of `str.split` versus `"text".split` a member is read from.
#[derive(Clone, Copy, PartialEq, Eq)]
pub enum Access {
	OnInstance,
	OnClass,
}

impl Access {
	fn receiver_type(self, class: &ReifiedClass) -> Type {
		match self {
			Access::OnInstance => Type::Class(class.clone()),
			Access::OnClass => Type::ClassObject(class.clone()),
		}
	}
	fn parameter_selector(self) -> fn(&Function) -> &[Parameter] {
		match self {
			Access::OnInstance => bound_parameters,
			Access::OnClass => class_parameters,
		}
	}
}

pub fn attribute_of(stubs: &Stubs, class: &ReifiedClass, attr: &str, access: Access) -> Option<Type> {
	let declaring = DeclaringClass::find_for_member(stubs, class, attr)?;
	let member = declaring.member(attr)?;
	let Some(type_expr) = member.declared_type() else {
		let receiver = type_cache().get_or_intern(access.receiver_type(&declaring.class));
		return member.overloads().map(|_| Type::Method(receiver, attr.into()));
	};
	let bindings = declaring.type_parameter_bindings(stubs);
	declaring.type_of(stubs, type_expr, &bindings)
}

pub fn eval_call_rtype(
	stubs: &Stubs,
	class: &ReifiedClass,
	method: &str,
	arguments: &[Option<TypeId>],
	access: Access,
) -> Option<Type> {
	let declaring = DeclaringClass::find_for_member(stubs, class, method)?;
	let overloads = declaring.member(method)?.overloads()?;
	let bindings = declaring.type_parameter_bindings(stubs);
	let chosen = declaring.chosen_overload(stubs, overloads, arguments, &bindings, access)?;
	let bound = inferred_bindings(
		stubs,
		declaring.module()?,
		access.parameter_selector()(chosen),
		arguments,
		bindings,
	);
	declaring.type_of(stubs, chosen.returns.as_ref()?, &bound)
}

pub struct StubSignature {
	pub label: String,
	pub parameters: Box<[Range<u32>]>,
	pub keyword_parameters: Box<[Arc<str>]>,
	pub docstring: Option<Arc<str>>,
}

pub fn method_signatures(
	stubs: &Stubs,
	class: &ReifiedClass,
	method: &str,
	access: Access,
) -> Option<Vec<StubSignature>> {
	let declaring = DeclaringClass::find_for_member(stubs, class, method)?;
	let overloads = declaring.member(method)?.overloads()?;
	Some(rendered_signatures(method, overloads, access.parameter_selector()))
}

pub enum Declaration {
	Module(Arc<str>),
	Class(Vec<StubSignature>),
	Function(Vec<StubSignature>),
	Method(Vec<StubSignature>),
	Variable(String),
}

const ODOO_NAMESPACE_SHORTCUTS: &[(&str, &str)] = &[
	("Command", "odoo.orm.commands.Command"),
	("SUPERUSER_ID", "odoo.orm.utils.SUPERUSER_ID"),
	("_", "odoo.tools.translate._"),
	("_lt", "odoo.tools.translate._lt"),
];

pub fn resolved_declaration(stubs: &Stubs, qualified_name: &str) -> Option<Declared> {
	if stubs.module(qualified_name).is_some() {
		return Some(Declared::Module(qualified_name.into()));
	}
	let (module, name) = qualified_name.rsplit_once('.')?;
	if let Some(declared) = stubs.declaration_of(module, name) {
		return Some(declared);
	}
	if module != "odoo" {
		return None;
	}
	let (_, patched) = ODOO_NAMESPACE_SHORTCUTS
		.iter()
		.find(|(shortcut, _)| *shortcut == name)?;
	resolved_declaration(stubs, patched)
}

pub fn declaring_member(stubs: &Stubs, class: &ReifiedClass, name: &str) -> Option<(Arc<str>, Range<usize>)> {
	let declaring = DeclaringClass::find_for_member(stubs, class, name)?;
	let module = declaring.mro.last()?.module.clone();
	Some((module, declaring.member(name)?.range()))
}

pub fn declaration_of(stubs: &Stubs, qualified_name: &str) -> Option<Declaration> {
	let (module, name) = match resolved_declaration(stubs, qualified_name)? {
		Declared::Module(path) => return Some(Declaration::Module(path)),
		Declared::Symbol { module, name } => (module, name),
	};
	let stub = stubs.module(&module)?;
	let symbol = stub.symbols.get(&name)?;
	if let Symbol::Class(_) = symbol {
		let class = ReifiedClass(ClassId::new(&format!("{module}.{name}")), TypeArguments::default());
		let head = parameterized_head(stubs, &module, &name);
		let constructor = ["__init__", "__new__"].into_iter().find_map(|ctor| {
			let declaring = DeclaringClass::find_for_member(stubs, &class, ctor)?;
			let overloads = declaring.member(ctor)?.overloads()?;
			Some(constructor_signatures(&head, overloads))
		});
		if let Some(constructor) = constructor {
			return Some(Declaration::Class(constructor));
		}
		return declared_symbol(&head, symbol);
	}
	declared_symbol(&name, symbol)
}

pub fn member_declaration(stubs: &Stubs, class: &ReifiedClass, name: &str, access: Access) -> Option<Declaration> {
	let declaring = DeclaringClass::find_for_member(stubs, class, name)?;
	// TODO: a type expression renders unbound, so `Pattern[str].pattern` reads as `AnyStr`
	match declaring.member(name)? {
		Symbol::Functions(overloads) => Some(match property_return(overloads) {
			Some(returns) => Declaration::Variable(format!("{name}: {returns}")),
			None => Declaration::Method(rendered_signatures(name, overloads, access.parameter_selector())),
		}),
		member @ (Symbol::Class(_) | Symbol::Variable(_) | Symbol::Alias(_) | Symbol::TypeVar(_)) => {
			declared_symbol(name, member)
		}
	}
}

fn property_return(overloads: &[Function]) -> Option<&TypeExpr> {
	(overloads.iter().find(|function| function.is_property())?.returns).as_ref()
}

pub fn declaration_at(contents: &str, declaration: Node) -> Option<Declaration> {
	let guards = Guards {
		source: contents,
		version: None,
		platform: None,
	};
	let (name, symbol) = StubModule::declaration_at(&guards, declaration)?;
	declared_symbol(&name, &symbol)
}

fn declared_symbol(name: &str, symbol: &Symbol) -> Option<Declaration> {
	match symbol {
		Symbol::Functions(overloads) => Some(Declaration::Function(rendered_signatures(
			name,
			overloads,
			|function| &function.parameters,
		))),
		Symbol::Class(declared) => match declared.members.get("__init__") {
			Some(Symbol::Functions(overloads)) => Some(Declaration::Class(constructor_signatures(name, overloads))),
			_ => Some(Declaration::Class(vec![StubSignature {
				label: format!("{name}()"),
				parameters: Box::default(),
				keyword_parameters: Box::default(),
				docstring: declared.docstring.clone(),
			}])),
		},
		Symbol::Variable(declaration) => Some(Declaration::Variable(match &declaration.type_expr {
			Some(type_expr) => format!("{name}: {type_expr}"),
			None => name.to_string(),
		})),
		// TODO: render an alias as what it points at, and a type variable with its bounds
		Symbol::Alias(_) | Symbol::TypeVar(_) => None,
	}
}

fn parameterized_head(stubs: &Stubs, module: &str, name: &str) -> String {
	let parameters = stubs.type_parameters(module, name);
	if parameters.is_empty() {
		return name.to_string();
	}
	let mut head = format!("{name}[");
	for (index, parameter) in parameters.iter().enumerate() {
		if index > 0 {
			head.push_str(", ");
		}
		head.push_str(parameter);
	}
	head.push(']');
	head
}

fn rendered_signatures(
	name: &str,
	overloads: &[Function],
	parameters: impl for<'a> Fn(&'a Function) -> &'a [Parameter],
) -> Vec<StubSignature> {
	overloads
		.iter()
		.map(|function| {
			let returns = match &function.returns {
				Some(returns) => returns.to_string(),
				None => "...".to_string(),
			};
			signature_of(name, parameters(function), function, Some(&returns))
		})
		.collect()
}

fn constructor_signatures(name: &str, overloads: &[Function]) -> Vec<StubSignature> {
	overloads
		.iter()
		.map(|function| signature_of(name, bound_parameters(function), function, None))
		.collect()
}

const SPILLED_ARITY: usize = 2;

fn signature_of(name: &str, parameters: &[Parameter], function: &Function, returns: Option<&str>) -> StubSignature {
	let nameable = (parameters.iter())
		.filter(|parameter| parameter.kind.accepts_keyword())
		.count();
	let (opening, separator, closing) = match nameable > SPILLED_ARITY {
		true => ("\n    ", ",\n    ", "\n"),
		false => ("", ", ", ""),
	};
	let mut label = format!("{name}(");
	let mut spans = vec![];
	for (index, parameter) in parameters.iter().enumerate() {
		label.push_str(match index {
			0 => opening,
			_ => separator,
		});
		let start = label.len() as u32;
		_ = write!(&mut label, "{parameter}");
		spans.push(start..label.len() as u32);
	}
	label.push_str(closing);
	label.push(')');
	if let Some(returns) = returns {
		_ = write!(&mut label, " -> {returns}");
	}
	StubSignature {
		label,
		parameters: spans.into(),
		keyword_parameters: (parameters.iter())
			.filter(|parameter| parameter.kind.accepts_keyword())
			.map(|parameter| parameter.name.clone())
			.collect(),
		docstring: function.docstring.clone(),
	}
}

pub fn declared_type(stubs: &Stubs, names: &SourceNames, name: &str) -> Option<Type> {
	type_of_qualified_name(stubs, &names.qualified_declaration(name)?)
}

pub fn type_of_qualified_name(stubs: &Stubs, qualified_name: &str) -> Option<Type> {
	let (module, name) = match resolved_declaration(stubs, qualified_name)? {
		Declared::Module(path) => return Some(Type::Module(path.as_ref().into())),
		Declared::Symbol { module, name } => (module, name),
	};
	let bindings = Bindings::new();
	match stubs.module(&module)?.symbols.get(&name)? {
		Symbol::Class(_) => Some(Type::ClassObject(ReifiedClass::unparameterized(&format!(
			"{module}.{name}"
		)))),
		Symbol::Functions(overloads) => {
			let returns = overloads
				.iter()
				.find_map(|overload| type_of_expr(stubs, &module, overload.returns.as_ref()?, None, &bindings))
				.unwrap_or(Type::Value);
			Some(Type::Callable(type_cache().get_or_intern(returns)))
		}
		Symbol::Variable(declaration) => type_of_expr(stubs, &module, declaration.type_expr.as_ref()?, None, &bindings),
		Symbol::Alias(declaration) => {
			let aliased = type_of_expr(stubs, &module, declaration.type_expr.as_ref()?, None, &bindings)?;
			Some(match aliased {
				Type::Class(class) => Type::ClassObject(class),
				aliased => aliased,
			})
		}
		Symbol::TypeVar(_) => None,
	}
}

pub fn eval_declared_rtype(stubs: &Stubs, qualified_name: &str, arguments: &[Option<TypeId>]) -> Option<Type> {
	let (module, name) = qualified_name.rsplit_once('.')?;
	let (module, name) = stubs.declaration_of(module, name)?.symbol()?;
	match stubs.module(&module)?.symbols.get(&name)? {
		Symbol::Class(_) => eval_ctor_rtype(stubs, &module, &name, arguments),
		Symbol::Functions(overloads) => {
			let chosen = overloads
				.iter()
				.find(|function| accepts_arity(&function.parameters, arguments.len()) && !returns_never(function))?;
			let bound = inferred_bindings(stubs, &module, &chosen.parameters, arguments, Bindings::new());
			type_of_expr(stubs, &module, chosen.returns.as_ref()?, None, &bound)
		}
		Symbol::Alias(declaration) => {
			let Type::Class(ReifiedClass(aliased, _)) =
				type_of_expr(stubs, &module, declaration.type_expr.as_ref()?, None, &Bindings::new())?
			else {
				return None;
			};
			let (module, name) = aliased.qualified_name().rsplit_once('.')?;
			eval_ctor_rtype(stubs, module, name, arguments)
		}
		Symbol::Variable(declaration) => {
			let Type::Class(receiver) =
				type_of_expr(stubs, &module, declaration.type_expr.as_ref()?, None, &Bindings::new())?
			else {
				return None;
			};
			eval_call_rtype(stubs, &receiver, "__call__", arguments, Access::OnInstance)
		}
		Symbol::TypeVar(_) => None,
	}
}

fn eval_ctor_rtype(stubs: &Stubs, module: &str, name: &str, arguments: &[Option<TypeId>]) -> Option<Type> {
	let qualified_name = format!("{module}.{name}");
	let reified = ReifiedClass::unparameterized(&qualified_name);
	let class = Type::Class(reified.clone());
	let Some((declaring, ctor)) = ["__init__", "__new__"]
		.into_iter()
		.find_map(|ctor| Some((DeclaringClass::find_for_member(stubs, &reified, ctor)?, ctor)))
	else {
		return Some(class);
	};
	let Some(overloads) = declaring.member(ctor).and_then(Symbol::overloads) else {
		return Some(class);
	};
	let Some(chosen) = declaring.chosen_overload(stubs, overloads, arguments, &Bindings::new(), Access::OnInstance)
	else {
		return Some(class);
	};
	let bound = inferred_bindings(stubs, module, bound_parameters(chosen), arguments, Bindings::new());
	let declared = (ctor == "__new__")
		.then_some(chosen.returns.as_ref())
		.flatten()
		.and_then(|returns| declaring.type_of(stubs, returns, &bound))
		.filter(|declared| !declared.arguments_of(&qualified_name).is_some_and(<[_]>::is_empty));
	Some(
		declared
			.or_else(|| parameterized_class(stubs, module, name, &bound))
			.unwrap_or(class),
	)
}

fn parameterized_class(stubs: &Stubs, module: &str, name: &str, bound: &Bindings) -> Option<Type> {
	let parameters = stubs.type_parameters(module, name);
	if !parameters.iter().any(|parameter| bound.contains_key(parameter)) {
		return None;
	}
	let arguments = parameters
		.iter()
		.map(|parameter| type_cache().get_or_intern(bound.get(parameter).cloned().unwrap_or(Type::Value)))
		.collect();
	Some(Type::Class(ReifiedClass(
		ClassId::new(&format!("{module}.{name}")),
		arguments,
	)))
}

fn inferred_bindings(
	stubs: &Stubs,
	module: &str,
	parameters: &[Parameter],
	arguments: &[Option<TypeId>],
	mut bound: Bindings,
) -> Bindings {
	for (parameter, argument) in parameters.iter().zip(arguments) {
		let (Some(annotation), Some(argument)) = (parameter.annotation.as_ref(), argument) else {
			continue;
		};
		let argument = type_cache().resolve(*argument).clone();
		bind_type_parameters(stubs, module, annotation, &argument, &mut bound, DEPTH_BUDGET);
	}
	bound
}

struct DeclaringClass {
	mro: Box<[Ancestor]>,
	class: ReifiedClass,
	stub: Arc<StubModule>,
}

impl DeclaringClass {
	fn find_for_member(stubs: &Stubs, class: &ReifiedClass, name: &str) -> Option<Self> {
		let (module, class_name) = class.0.qualified_name().rsplit_once('.')?;
		let mro = stubs.member_of(module, class_name, name)?;
		let stub = stubs.module(&mro.last()?.module)?;
		Some(Self {
			mro,
			class: class.clone(),
			stub,
		})
	}
	fn module(&self) -> Option<&str> {
		Some(&self.mro.last()?.module)
	}
	fn member(&self, name: &str) -> Option<&Symbol> {
		let declared = self.stub.symbols.get(&self.mro.last()?.class)?.class()?;
		declared.members.get(name)
	}
	fn type_of(&self, stubs: &Stubs, type_expr: &TypeExpr, bindings: &Bindings) -> Option<Type> {
		type_of_expr(stubs, &self.mro.last()?.module, type_expr, Some(&self.class), bindings)
	}
	fn type_parameter_bindings(&self, stubs: &Stubs) -> Bindings {
		bindings_along_mro(stubs, &self.mro, &self.class)
	}
	fn chosen_overload<'a>(
		&self,
		stubs: &Stubs,
		overloads: &'a [Function],
		arguments: &[Option<TypeId>],
		bindings: &Bindings,
		access: Access,
	) -> Option<&'a Function> {
		let callable = || {
			overloads.iter().filter(|function| {
				accepts_arity(access.parameter_selector()(function), arguments.len()) && !returns_never(function)
			})
		};
		callable()
			.find(|function| self.accepts_argument_types(stubs, function, arguments, bindings, access))
			.or_else(|| callable().next())
	}
	fn accepts_argument_types(
		&self,
		stubs: &Stubs,
		function: &Function,
		arguments: &[Option<TypeId>],
		bindings: &Bindings,
		access: Access,
	) -> bool {
		for (parameter, argument) in access.parameter_selector()(function).iter().zip(arguments) {
			if parameter.kind.is_variadic() {
				break;
			}
			let (Some(annotation), Some(argument)) = (parameter.annotation.as_ref(), argument) else {
				continue;
			};
			if self
				.module()
				.is_some_and(|module| mentions_unbound_type_parameter(stubs, module, annotation, bindings))
			{
				continue;
			}
			let Some(declared) = self.type_of(stubs, annotation, bindings) else {
				continue;
			};
			if type_cache().get_or_intern(declared) != *argument {
				return false;
			}
		}
		true
	}
}

fn bindings_along_mro(stubs: &Stubs, mro: &[Ancestor], class: &ReifiedClass) -> Bindings {
	let Some(mut ancestor) = mro.first() else {
		return Bindings::new();
	};
	let arguments = class.1.iter().map(|argument| type_cache().resolve(*argument).clone());
	let mut bindings = positional_bindings(stubs.type_parameters(&ancestor.module, &ancestor.class), arguments);
	for next in &mro[1..] {
		let arguments = ancestor
			.base_arguments
			.iter()
			.map(|argument| {
				type_of_expr(stubs, &ancestor.module, argument, Some(class), &bindings).unwrap_or(Type::Value)
			})
			.collect::<Vec<_>>();
		bindings = positional_bindings(stubs.type_parameters(&next.module, &next.class), arguments);
		ancestor = next;
	}
	bindings
}

fn bind_type_parameters(
	stubs: &Stubs,
	module: &str,
	annotation: &TypeExpr,
	argument: &Type,
	into: &mut Bindings,
	budget: u8,
) {
	if budget == 0 {
		return;
	}
	match (annotation, argument) {
		(TypeExpr::Name(name), _) if stubs.declares_type_var(module, name) => {
			into.entry(name.clone()).or_insert_with(|| argument.clone());
		}
		(TypeExpr::Generic(head, arguments), Type::Callable(returns)) if last_segment(head) == "Callable" => {
			let Some(declared) = arguments.last() else {
				return;
			};
			bind_type_parameters(
				stubs,
				module,
				declared,
				type_cache().resolve(*returns),
				into,
				budget - 1,
			);
		}
		(TypeExpr::Generic(head, arguments), Type::Model(_)) if names_an_iterable_protocol(head) => {
			if let Some(element) = arguments.first() {
				bind_type_parameters(stubs, module, element, argument, into, budget - 1);
			}
		}
		(TypeExpr::Generic(head, arguments), Type::Class(class)) if last_segment(head) != "Callable" => {
			let Some((ancestor_module, ancestor_class)) = stubs.declaration_of(module, head).and_then(Declared::symbol)
			else {
				return;
			};
			let Some((class_module, class_name)) = class.0.qualified_name().rsplit_once('.') else {
				return;
			};
			let inherited = stubs.ancestry(class_module, class_name, (&ancestor_module, &ancestor_class));
			let Some(resolved) = inherited
				.map(|mro| bindings_along_mro(stubs, &mro, class))
				.or_else(|| protocol_bindings(stubs, &ancestor_module, &ancestor_class, class, budget - 1))
			else {
				return;
			};
			let parameters = stubs.type_parameters(&ancestor_module, &ancestor_class);
			for (nested, parameter) in arguments.iter().zip(parameters) {
				if let Some(bound) = resolved.get(&parameter) {
					bind_type_parameters(stubs, module, nested, bound, into, budget - 1);
				}
			}
		}
		_ => {}
	}
}

fn protocol_bindings(stubs: &Stubs, module: &str, name: &str, argument: &ReifiedClass, budget: u8) -> Option<Bindings> {
	let declaring = stubs.module(module)?;
	let protocol = declaring.symbols.get(name)?.class()?;
	if !protocol.bases.iter().any(declares_a_protocol) {
		return None;
	}
	let (method, declared) = protocol.members.iter().find_map(|(method, member)| match member {
		Symbol::Functions(overloads) => Some((method, overloads.first()?)),
		Symbol::Class(_) | Symbol::Variable(_) | Symbol::Alias(_) | Symbol::TypeVar(_) => None,
	})?;
	let arity = bound_parameters(declared)
		.iter()
		.filter(|parameter| parameter.kind.requires_argument())
		.count();
	let returns = eval_call_rtype(stubs, argument, method, &vec![None; arity], Access::OnInstance)?;
	let mut bound = Bindings::new();
	bind_type_parameters(stubs, module, declared.returns.as_ref()?, &returns, &mut bound, budget);
	Some(bound)
}

fn declares_a_protocol(base: &TypeExpr) -> bool {
	match base {
		TypeExpr::Name(name) | TypeExpr::Forward(name) => last_segment(name) == "Protocol",
		TypeExpr::Generic(head, _) => last_segment(head) == "Protocol",
		TypeExpr::Union(_) | TypeExpr::Literal(_) | TypeExpr::NoneType | TypeExpr::Ellipsis | TypeExpr::Group(_) => {
			false
		}
	}
}

fn mentions_unbound_type_parameter(stubs: &Stubs, module: &str, expr: &TypeExpr, bindings: &Bindings) -> bool {
	match expr {
		TypeExpr::Name(name) => !bindings.contains_key(name) && stubs.declares_type_var(module, name),
		TypeExpr::Generic(_, arguments) | TypeExpr::Union(arguments) | TypeExpr::Group(arguments) => arguments
			.iter()
			.any(|argument| mentions_unbound_type_parameter(stubs, module, argument, bindings)),
		_ => false,
	}
}

fn names_an_iterable_protocol(head: &str) -> bool {
	matches!(
		last_segment(head),
		"Iterable" | "Iterator" | "Collection" | "Sequence" | "Reversible" | "Container"
	)
}

fn positional_bindings(parameters: Box<[Arc<str>]>, arguments: impl IntoIterator<Item = Type>) -> Bindings {
	parameters.into_iter().zip(arguments).collect()
}

fn returns_never(function: &Function) -> bool {
	let Some(TypeExpr::Name(returns)) = &function.returns else {
		// NB: only a bare name spells `Never` or `NoReturn`
		return false;
	};
	matches!(returns.rsplit('.').next().unwrap_or(returns), "Never" | "NoReturn")
}

fn class_parameters(function: &Function) -> &[Parameter] {
	let receiver = function
		.decorators
		.iter()
		.any(|decorator| &**decorator == "classmethod");
	function.parameters.get(receiver as usize..).unwrap_or_default()
}

fn bound_parameters(function: &Function) -> &[Parameter] {
	let receiver = !function
		.decorators
		.iter()
		.any(|decorator| &**decorator == "staticmethod");
	function.parameters.get(receiver as usize..).unwrap_or_default()
}

fn accepts_arity(parameters: &[Parameter], arity: usize) -> bool {
	let mut required = 0;
	let mut defaulted = 0;
	for parameter in parameters {
		match parameter.kind {
			ParameterKind::Required | ParameterKind::Positional => required += 1,
			ParameterKind::Defaulted | ParameterKind::PositionalDefaulted => defaulted += 1,
			ParameterKind::Star | ParameterKind::DoubleStar => return arity >= required,
		}
	}
	(required..=required + defaulted).contains(&arity)
}

struct StubTypeResolver<'a> {
	stubs: &'a Stubs,
	receiver: Option<&'a ReifiedClass>,
	bindings: &'a Bindings,
}

impl StubTypeResolver<'_> {
	fn type_of(&self, module: &str, expr: &TypeExpr, budget: u8) -> Option<Type> {
		let budget = budget.checked_sub(1)?;
		match expr {
			TypeExpr::Name(name) | TypeExpr::Forward(name) => self.type_of_name(module, name, budget),
			TypeExpr::Generic(head, arguments) => self.type_of_generic(module, head, arguments, budget),
			TypeExpr::Union(arms) => self.type_of_union(module, arms, budget),
			TypeExpr::Literal(value) => Some(type_of_literal(value)),
			TypeExpr::NoneType | TypeExpr::Ellipsis => Some(Type::Value),
			TypeExpr::Group(_) => None,
		}
	}
	fn type_of_name(&self, module: &str, name: &str, budget: u8) -> Option<Type> {
		if let Some(bound) = self.bindings.get(name) {
			return Some(bound.clone());
		}
		match name {
			"Self" => return Some(Type::Class(self.receiver?.clone())),
			"Any" => return Some(Type::Value),
			"LiteralString" => return Some(_C!(class::STR)),
			_ => {}
		}
		if let Some((prefix, last)) = name.rsplit_once('.') {
			let qualifier = self.module_of(module, prefix)?;
			return self.type_of_name(&qualifier, last, budget);
		}
		let (module, name) = self.stubs.declaration_of(module, name)?.symbol()?;
		match self.stubs.module(&module)?.symbols.get(&name)? {
			Symbol::Class(_) => Some(_C!(&format!("{module}.{name}"))),
			Symbol::Alias(declaration) => self.type_of(&module, declaration.type_expr.as_ref()?, budget),
			Symbol::Variable(_) | Symbol::Functions(_) | Symbol::TypeVar(_) => None,
		}
	}
	fn module_of(&self, module: &str, prefix: &str) -> Option<Arc<str>> {
		let (head, nested) = match prefix.split_once('.') {
			Some((head, nested)) => (head, Some(nested)),
			None => (prefix, None),
		};
		let Declared::Module(bound) = self.stubs.declaration_of(module, head)? else {
			// TODO: a qualifier that names a class holds nested classes of its own
			return None;
		};
		Some(match nested {
			Some(nested) => format!("{bound}.{nested}").into(),
			None => bound,
		})
	}
	fn type_of_generic(&self, module: &str, head: &str, arguments: &[TypeExpr], budget: u8) -> Option<Type> {
		let first = || self.type_of(module, arguments.first()?, budget);
		match last_segment(head) {
			"Optional" | "ClassVar" | "Final" | "Annotated" => return first(),
			"Union" => return self.type_of_union(module, arguments, budget),
			"Literal" => return literal_argument(arguments.first()?),
			"TypeIs" | "TypeGuard" => return Some(_C!(class::BOOL)),
			"Callable" => return None,
			_ => {}
		}
		let named = self.type_of_name(module, head, budget)?;
		let class = named.instance_class()?.0;
		let arguments = arguments
			.iter()
			.map(|argument| type_cache().get_or_intern(self.type_of(module, argument, budget).unwrap_or(Type::Value)))
			.collect();
		if class.has_qualified_name(class::TUPLE) {
			return Some(Type::Tuple(arguments));
		}
		Some(Type::Class(ReifiedClass(class, arguments.into_iter().collect())))
	}
	fn type_of_union(&self, module: &str, arms: &[TypeExpr], budget: u8) -> Option<Type> {
		arms.iter()
			.filter(|arm| !arm.is_none_type())
			.find_map(|arm| self.type_of(module, arm, budget))
	}
}

fn literal_argument(argument: &TypeExpr) -> Option<Type> {
	match argument {
		TypeExpr::Forward(_) => Some(_C!(class::STR)),
		TypeExpr::Literal(value) => Some(type_of_literal(value)),
		TypeExpr::NoneType => Some(Type::Value),
		_ => None,
	}
}

fn type_of_literal(value: &str) -> Type {
	_C!(match value {
		"True" | "False" => class::BOOL,
		_ if value.contains('.') => class::FLOAT,
		_ => class::INT,
	})
}

fn last_segment(name: &str) -> &str {
	name.rsplit('.').next().unwrap_or(name)
}

#[cfg(test)]
mod tests {
	use pretty_assertions::assert_eq;

	use super::*;
	use crate::test_utils::index::index_with_embedded_stubs;

	fn reified_class(qualified_name: &str, arguments: &[TypeId]) -> ReifiedClass {
		ReifiedClass(ClassId::new(qualified_name), arguments.into())
	}

	fn intern(type_: Type) -> super::super::TypeId {
		type_cache().get_or_intern(type_)
	}

	fn name_expr(name: &str) -> TypeExpr {
		TypeExpr::Name(name.into())
	}

	#[test]
	fn resolves_a_name_through_the_source_imports() {
		let names = SourceNames::parse(
			"import datetime\nfrom collections import Counter\nfrom datetime import date as baking_day\n\nclass date:\n    pass\n",
		);
		let qualified_class = |name| names.qualified_class(name).map(|name| name.into_owned());

		assert_eq!(qualified_class("baking_day").as_deref(), Some("datetime.date"));
		assert_eq!(qualified_class("datetime.date").as_deref(), Some("datetime.date"));
		assert_eq!(qualified_class("Counter").as_deref(), Some("collections.Counter"));
		assert_eq!(qualified_class("list").as_deref(), Some("builtins.list"));
		assert_eq!(
			qualified_class("date"),
			None,
			"a class declared here shadows datetime.date"
		);
		assert_eq!(qualified_class("timedelta"), None, "an unimported name names nothing");
	}

	fn generic_expr(head: &str, arguments: impl IntoIterator<Item = TypeExpr>) -> TypeExpr {
		TypeExpr::Generic(head.into(), arguments.into_iter().collect())
	}

	#[test]
	fn signs_a_class_that_declares_no_constructor() {
		let index = index_with_embedded_stubs((3, 12));
		let stubs = index.stubs.get().unwrap();
		let heads = |qualified_name| match declaration_of(stubs, qualified_name)? {
			Declaration::Class(overloads) => Some(overloads.into_iter().map(|overload| overload.label).collect()),
			Declaration::Module(_) | Declaration::Function(_) | Declaration::Method(_) | Declaration::Variable(_) => {
				None
			}
		};

		assert_eq!(heads("abc.ABC"), Some(vec!["ABC()".to_string()]));
		assert_eq!(
			heads("os.PathLike"),
			Some(vec!["PathLike[AnyStr_co]()".to_string()]),
			"a class names its type parameters even without a constructor"
		);
		let timedelta = heads("datetime.timedelta").unwrap_or_default();
		assert!(
			timedelta
				.first()
				.is_some_and(|head| head.starts_with("timedelta(\n    days: float")),
			"a declared constructor still signs the class: {timedelta:?}"
		);
	}

	#[test]
	fn reads_every_type_expression() {
		let index = index_with_embedded_stubs((3, 12));
		let stubs = index.stubs.get().unwrap();
		let receiver = reified_class(class::DATE, &[]);
		let read = |expr: TypeExpr| type_of_expr(stubs, "datetime", &expr, Some(&receiver), &Bindings::new());
		let int = || _C!(class::INT);
		let str_ = || _C!(class::STR);

		assert_eq!(read(name_expr("int")), Some(int()));
		assert_eq!(read(name_expr("date")), Some(_C!(class::DATE)));
		assert_eq!(read(name_expr("Self")), Some(Type::Class(receiver.clone())));
		assert_eq!(read(name_expr("Any")), Some(Type::Value));
		assert_eq!(read(name_expr("nonexistent")), None);
		assert_eq!(read(TypeExpr::Forward("date".into())), Some(_C!(class::DATE)));
		assert_eq!(read(TypeExpr::Forward("".into())), None);
		assert_eq!(read(TypeExpr::NoneType), Some(Type::Value));
		assert_eq!(read(TypeExpr::Ellipsis), Some(Type::Value));
		assert_eq!(read(TypeExpr::Literal("True".into())), Some(_C!(class::BOOL)));
		assert_eq!(read(TypeExpr::Literal("-1".into())), Some(int()));
		assert_eq!(read(TypeExpr::Literal("1.5".into())), Some(_C!(class::FLOAT)));
		assert_eq!(read(TypeExpr::Group(Box::new([name_expr("int")]))), None);

		assert_eq!(read(generic_expr("Optional", [name_expr("int")])), Some(int()));
		assert_eq!(
			read(generic_expr("ClassVar", [name_expr("date")])),
			Some(_C!(class::DATE))
		);
		assert_eq!(
			read(generic_expr("Annotated", [name_expr("int"), name_expr("date")])),
			Some(int())
		);
		assert_eq!(
			read(generic_expr("Union", [TypeExpr::NoneType, name_expr("int")])),
			Some(int())
		);
		assert_eq!(
			read(TypeExpr::Union(Box::new([name_expr("nonexistent"), name_expr("int")]))),
			Some(int())
		);
		assert_eq!(
			read(generic_expr("Literal", [TypeExpr::Forward("r".into())])),
			Some(str_())
		);
		assert_eq!(
			read(generic_expr("Literal", [TypeExpr::Literal("0".into())])),
			Some(int()),
			"Literal[0] is an int, not the name 0"
		);
		assert_eq!(read(generic_expr("Callable", [name_expr("int")])), None);
		assert_eq!(
			read(generic_expr("list", [name_expr("str")])),
			Some(Type::Class(ReifiedClass(
				ClassId::new(class::LIST),
				[intern(str_())].into()
			)))
		);
		assert_eq!(
			read(generic_expr("list", [name_expr("nonexistent")])),
			Some(Type::Class(ReifiedClass(
				ClassId::new(class::LIST),
				[intern(Type::Value)].into()
			)))
		);
		assert_eq!(
			read(generic_expr("tuple", [name_expr("int"), name_expr("str")])),
			Some(Type::Tuple(vec![intern(int()), intern(str_())]))
		);
	}

	#[test]
	fn honours_the_interpreter_version() {
		let exception_group = |version| {
			let index = index_with_embedded_stubs(version);
			type_of_expr(
				index.stubs.get().unwrap(),
				"builtins",
				&name_expr("BaseExceptionGroup"),
				None,
				&Bindings::new(),
			)
		};
		assert_eq!(exception_group((3, 10)), None);
		assert_eq!(exception_group((3, 11)), Some(_C!("builtins.BaseExceptionGroup")));
	}

	#[test]
	fn substitutes_a_type_parameter_into_a_return_type() {
		let index = index_with_embedded_stubs((3, 12));
		let stubs = index.stubs.get().unwrap();
		let str_ = || _C!(class::STR);
		let call = |class: ReifiedClass, method: &str, arguments: &[Option<TypeId>]| {
			eval_call_rtype(stubs, &class, method, arguments, Access::OnInstance)
		};

		assert_eq!(
			call(reified_class(class::LIST, &[intern(str_())]), "pop", &[]),
			Some(str_())
		);
		assert_eq!(
			call(
				reified_class(class::LIST, &[intern(str_())]),
				"pop",
				&[Some(intern(_C!(class::INT)))]
			),
			Some(str_()),
			"list.pop declares SupportsIndex, so an exact fit is preferred but never required"
		);
		assert_eq!(
			call(
				reified_class(class::DICT, &[intern(str_()), intern(_C!(class::INT))]),
				"pop",
				&[None]
			),
			Some(_C!(class::INT)),
			"dict.pop must not be swallowed by the hardcoded items/get arm"
		);
		assert_eq!(
			call(reified_class("collections.Counter", &[intern(str_())]), "get", &[None]),
			Some(_C!(class::INT)),
			"Counter extends dict[_T, int], so its values are counts"
		);
		assert_eq!(
			call(reified_class("collections.Counter", &[intern(str_())]), "popitem", &[]),
			Some(Type::Tuple(vec![intern(str_()), intern(_C!(class::INT))])),
			"Counter -> dict[_T, int] -> MutableMapping[_KT, _VT] rebinds at each ancestor"
		);
		assert_eq!(call(reified_class(class::STR, &[]), "not_a_method", &[]), None);
	}

	#[test]
	fn infers_a_type_parameter_from_an_argument() {
		let index = index_with_embedded_stubs((3, 12));
		let stubs = index.stubs.get().unwrap();
		let inferred = |annotation: TypeExpr, argument: Type| {
			let mut bound = Bindings::new();
			bind_type_parameters(stubs, "itertools", &annotation, &argument, &mut bound, DEPTH_BUDGET);
			let mut bound = bound.into_iter().collect::<Vec<_>>();
			bound.sort_by(|left, right| left.0.cmp(&right.0));
			bound
		};
		let list_of = |element: Type| Type::Class(ReifiedClass(ClassId::new(class::LIST), [intern(element)].into()));
		let str_ = || _C!(class::STR);
		let iterable_of_t = || generic_expr("Iterable", [name_expr("_T1")]);

		assert_eq!(
			inferred(name_expr("_T1"), str_()),
			[("_T1".into(), str_())],
			"a bare type parameter"
		);
		assert_eq!(
			inferred(iterable_of_t(), list_of(str_())),
			[("_T1".into(), str_())],
			"a list is an Iterable of its element"
		);
		assert_eq!(
			inferred(iterable_of_t(), str_()),
			[("_T1".into(), str_())],
			"a str iterates itself, five hops up"
		);
		assert_eq!(
			inferred(
				iterable_of_t(),
				Type::Class(ReifiedClass(
					ClassId::new(class::DICT),
					[intern(str_()), intern(_C!(class::INT))].into()
				))
			),
			[("_T1".into(), str_())],
			"a dict is an Iterable of its keys"
		);
		assert_eq!(
			inferred(generic_expr("list", [name_expr("_T1")]), list_of(list_of(str_()))),
			[("_T1".into(), list_of(str_()))],
			"the same class binds positionally"
		);
		assert!(
			inferred(iterable_of_t(), _C!(class::INT)).is_empty(),
			"an int is not iterable"
		);
		assert!(
			inferred(name_expr("int"), str_()).is_empty(),
			"a class is not a type parameter"
		);
		assert!(
			inferred(
				generic_expr(
					"Callable",
					[TypeExpr::Group(Box::new([name_expr("_T1")])), name_expr("_T2")]
				),
				str_()
			)
			.is_empty(),
			"a callable argument binds nothing"
		);
	}

	#[test]
	fn renders_every_overload_of_a_method() {
		let index = index_with_embedded_stubs((3, 12));
		let stubs = index.stubs.get().unwrap();
		let labels = |class: &str, method| {
			method_signatures(stubs, &reified_class(class, &[]), method, Access::OnInstance)
				.unwrap()
				.into_iter()
				.map(|signature| signature.label)
				.collect::<Vec<_>>()
		};

		assert_eq!(
			labels(class::LIST, "pop"),
			["pop(index: SupportsIndex = ...) -> _T"],
			"the receiver is not a parameter"
		);
		assert_eq!(
			labels(class::DATE, "__sub__"),
			[
				"__sub__(value: datetime) -> Never",
				"__sub__(value: Self) -> timedelta",
				"__sub__(value: timedelta) -> Self"
			],
			"every overload is offered, including the one a call would never choose"
		);
		assert!(
			labels(class::STR, "format")
				.iter()
				.any(|label| label.contains("*args: object, **kwargs: object")),
			"{:?}",
			labels(class::STR, "format")
		);
		assert!(
			method_signatures(
				stubs,
				&reified_class(class::DATE, &[]),
				"not_a_member",
				Access::OnInstance
			)
			.is_none()
		);
	}

	#[test]
	fn renders_a_declared_function_and_class() {
		let index = index_with_embedded_stubs((3, 12));
		let stubs = index.stubs.get().unwrap();
		let labels = |qualified_name| {
			let Some(Declaration::Class(overloads) | Declaration::Function(overloads)) =
				declaration_of(stubs, qualified_name)
			else {
				panic!("{qualified_name} is not a class or a function")
			};
			overloads
				.into_iter()
				.map(|signature| signature.label)
				.collect::<Vec<_>>()
		};

		assert_eq!(labels("builtins.len"), ["len(obj: Sized) -> int"]);
		let timedelta = labels("datetime.timedelta");
		assert!(
			timedelta[0].starts_with("timedelta(\n    days: float = ...,\n    seconds: float = ...")
				&& timedelta[0].ends_with("weeks: float = ...\n)"),
			"{timedelta:?}"
		);
		assert_eq!(
			labels("collections.Counter"),
			[
				"Counter[_T](iterable: None = ...)",
				"Counter[_T](iterable: None = ..., **kwargs: int)",
				"Counter[_T](mapping: SupportsKeysAndGetItem[_T, int])",
				"Counter[_T](iterable: Iterable[_T])"
			],
			"a class renders its type parameters and the overloads of its constructor"
		);
		assert!(declaration_of(stubs, "builtins.not_a_name").is_none());
		assert!(matches!(
			declaration_of(stubs, "builtins.NotImplemented"),
			Some(Declaration::Variable(_))
		));
	}

	#[test]
	fn keeps_the_receiver_of_a_method_read_off_the_class() {
		let index = index_with_embedded_stubs((3, 12));
		let stubs = index.stubs.get().unwrap();
		let label = |access| {
			method_signatures(stubs, &reified_class(class::STR, &[]), "split", access)
				.unwrap()
				.remove(0)
				.label
		};

		assert!(
			label(Access::OnClass).starts_with("split(\n    self: "),
			"{}",
			label(Access::OnClass)
		);
		assert!(
			!label(Access::OnInstance).contains("self"),
			"{}",
			label(Access::OnInstance)
		);

		let from_keys = method_signatures(stubs, &reified_class(class::DICT, &[]), "fromkeys", Access::OnClass)
			.unwrap()
			.remove(0)
			.label;
		assert!(
			!from_keys.starts_with("fromkeys(cls"),
			"a classmethod binds its own receiver: {from_keys}"
		);
	}

	#[test]
	fn spans_the_parameters_of_the_label_it_renders() {
		let index = index_with_embedded_stubs((3, 12));
		let stubs = index.stubs.get().unwrap();
		let signature = method_signatures(stubs, &reified_class(class::STR, &[]), "split", Access::OnInstance)
			.unwrap()
			.remove(0);
		let spans = signature
			.parameters
			.iter()
			.map(|span| &signature.label[span.start as usize..span.end as usize])
			.collect::<Vec<_>>();
		assert_eq!(
			spans,
			["sep: LiteralString | None = ...", "maxsplit: SupportsIndex = ..."]
		);

		let spilled = method_signatures(stubs, &reified_class(class::STR, &[]), "split", Access::OnClass)
			.unwrap()
			.remove(0);
		let spans = spilled
			.parameters
			.iter()
			.map(|span| &spilled.label[span.start as usize..span.end as usize])
			.collect::<Vec<_>>();
		assert_eq!(
			spans,
			[
				"self: LiteralString",
				"sep: LiteralString | None = ...",
				"maxsplit: SupportsIndex = ..."
			]
		);
	}

	#[test]
	fn prefers_the_overload_whose_parameter_fits() {
		let index = index_with_embedded_stubs((3, 12));
		let stubs = index.stubs.get().unwrap();
		let date = || _C!(class::DATE);
		let timedelta = || _C!("datetime.timedelta");
		let subtract = |argument: Type| {
			eval_call_rtype(
				stubs,
				&reified_class(class::DATE, &[]),
				"__sub__",
				&[Some(intern(argument))],
				Access::OnInstance,
			)
		};

		assert_eq!(subtract(date()), Some(timedelta()));
		assert_eq!(subtract(timedelta()), Some(date()));
		assert_eq!(
			subtract(_C!(class::INT)),
			Some(timedelta()),
			"no parameter fits, so the first overload that is not Never answers"
		);
	}

	#[test]
	fn reads_an_attribute_through_the_resolution_order() {
		let index = index_with_embedded_stubs((3, 12));
		let stubs = index.stubs.get().unwrap();
		let list_of_str = reified_class(class::LIST, &[intern(_C!(class::STR))]);
		assert_eq!(
			attribute_of(stubs, &list_of_str, "pop", Access::OnInstance),
			Some(Type::Method(intern(Type::Class(list_of_str.clone())), "pop".into())),
			"a plain method becomes callable, not a value"
		);
		assert_eq!(
			attribute_of(stubs, &reified_class(class::DATE, &[]), "year", Access::OnInstance),
			Some(_C!(class::INT))
		);
		assert_eq!(
			attribute_of(stubs, &list_of_str, "not_a_member", Access::OnInstance),
			None
		);
	}

	#[test]
	fn resolves_a_name_qualified_by_a_module() {
		let index = index_with_embedded_stubs((3, 12));
		let stubs = index.stubs.get().unwrap();
		assert_eq!(
			type_of_expr(stubs, "socket", &name_expr("_socket.socket"), None, &Bindings::new()),
			Some(_C!("_socket.socket"))
		);
		assert_eq!(
			type_of_expr(
				stubs,
				"datetime",
				&name_expr("time.struct_time"),
				None,
				&Bindings::new()
			),
			None,
			"datetime declares a class named time, so time.struct_time names nothing"
		);
	}

	#[test]
	fn follows_an_alias_to_its_target() {
		let index = index_with_embedded_stubs((3, 12));
		let stubs = index.stubs.get().unwrap();
		assert_eq!(
			type_of_expr(stubs, "datetime", &name_expr("_TzInfo"), None, &Bindings::new()),
			Some(_C!("datetime.tzinfo")),
			"datetime aliases _TzInfo to tzinfo"
		);
	}
}
