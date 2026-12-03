use crate::analyze::FieldSite;
use pretty_assertions::assert_eq;
use ropey::Rope;
use tower_lsp_server::ls_types::Position;
use tree_sitter::Parser;

use python_stubs::{Guards, StubModule, Symbol as StubSymbol, embedded_typeshed};

use std::path::Path;

use tower_lsp_server::ls_types::Range;

use crate::analyze::{
	DictKey, FieldArgument, Scope, Series, Type, TypeArguments, class, series_of_release, type_cache,
};
use crate::index::{_I, _R, PathSymbol};
use crate::record::Record;
use crate::test_utils::index::index_with_embedded_stubs;
use crate::utils::MinLoc;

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
fn test_recordset_methods() {
	let index = Index {
		models: prepare_foo_index(),
		..Default::default()
	};
	let mut scope = Scope::default();
	scope.insert("rec".to_string(), _T!(Type::Model("foo".into())));
	scope.insert("quux".to_string(), _T!(Type::Model("quux".into())));
	let type_of = |source| type_of_expression(&index, source, &scope);

	assert_eq!(type_of("rec.sudo()"), Some(Type::Model("foo".into())));
	assert_eq!(type_of("rec.with_context(a=1)"), Some(Type::Model("foo".into())));
	assert_eq!(type_of("rec.search_count([])"), Some(_C!(class::INT)));
	assert_eq!(
		type_of("rec.search_read([])"),
		Some(_C!(class::LIST, _T!(_C!(class::DICT)))),
		"rows are opaque until the call names its fields"
	);
	assert_eq!(type_of("rec.search_read([], ['bar'])[0]['bar']"), Some(_C!(class::STR)));
	assert_eq!(
		type_of("rec.search_read([], fields=['bar'])[0]['bar']"),
		Some(_C!(class::STR))
	);
	assert_eq!(type_of("rec.read(['bar'])[0]['bar']"), Some(_C!(class::STR)));
	assert_eq!(
		type_of("rec.read_group([], ['bar'], ['bar'])[0]['__count']"),
		Some(_C!(class::INT))
	);
	assert_eq!(
		type_of("rec.read_group([], ['total:sum(bar)'], ['bar'])[0]['total']"),
		Some(_C!(class::STR)),
		"an aggregate is keyed by its alias and typed by the field it reads"
	);
	assert_eq!(type_of("rec.browse(1).bar"), Some(_C!(class::STR)));
	assert_eq!(type_of("rec.display_name"), Some(_C!(class::STR)));
	assert_eq!(type_of("rec.ids"), Some(_C!(class::LIST, _T!(_C!(class::ID)))));
	assert_eq!(
		type_of("rec.label"),
		Some(_C!(class::STR)),
		"a declared property answers what its getter returns"
	);
	assert_eq!(type_of("rec.create_uid"), Some(Type::Model("res.users".into())));
	assert_eq!(
		type_of("rec._origin.bar"),
		Some(_C!(class::STR)),
		"a property answers its value, not a bound method"
	);
	assert_eq!(
		type_of("rec.sudo"),
		Some(Type::Method(_T!(Type::Model("foo".into())), "sudo".into()))
	);
	assert_eq!(
		type_of("rec.sudo().search([]).filtered(lambda r: True)"),
		Some(Type::Model("foo".into()))
	);
	assert_eq!(
		type_of("rec.sudo().mapped('bar')"),
		Some(_C!(class::LIST, _T!(_C!(class::STR))))
	);
	assert_eq!(
		type_of("quux.search([])"),
		Some(Type::Model("bar".into())),
		"a model that declares the method answers before the recordset table"
	);
}

#[test]
fn test_field_sites() {
	let index = Index {
		models: prepare_foo_index(),
		..Default::default()
	};
	let contents = concat!(
		"class Foo(Model):\n\t_name = 'foo'\n\n\tdef act(self):\n",
		"\t\tself.mapped('bar')\n",
		"\t\tself.read(['bar'])\n",
		"\t\tself.read_group([], ['total:sum(bar)'], ['bar'])\n",
		"\t\tself._read_group([], groupby=['bar'])\n",
		"\t\tself.search([('bar', '=', 1)])\n",
		"\t\tself.search_read([], fields=['bar'])\n",
		"\t\tself.write({'bar': 1})\n",
		"\t\tself.search([('bar', '=', self.env.ref('base.group_user'))])\n",
		"\t\tsuper().write({'bar': 1})\n",
		"\t\t_logger.info('starting')\n",
		"\t\tself.sudo().mapped('bar')\n",
		"\t\tself.with_context(a=1).search([('bar', '=', 1)])\n",
	);
	let mut parser = Parser::new();
	parser.set_language(&tree_sitter_python::LANGUAGE.into()).unwrap();
	let ast = parser.parse(contents, None).unwrap();
	let role = |snippet: &str| {
		let start = contents.find(snippet).unwrap() + snippet.find('\'').unwrap() + 1;
		match index.field_site(ast.root_node(), start, contents)? {
			FieldSite::OnModel(model, role) => Some((_R(model).to_string(), std::mem::discriminant(role))),
			FieldSite::OnSelf(role) => Some(("self".to_string(), std::mem::discriminant(role))),
		}
	};
	let foo = "foo".to_string();
	let path = std::mem::discriminant(&FieldArgument::Path);
	let name = std::mem::discriminant(&FieldArgument::Name);
	let aggregate = std::mem::discriminant(&FieldArgument::Aggregate);
	let groupby = std::mem::discriminant(&FieldArgument::GroupBy);

	assert_eq!(
		role("mapped('bar'"),
		Some((foo.clone(), path)),
		"mapped walks relations"
	);
	assert_eq!(role("read(['bar'"), Some((foo.clone(), name)), "read names one field");
	assert_eq!(role("['total:sum(bar)'"), Some((foo.clone(), aggregate)));
	assert_eq!(
		role("], ['bar'"),
		Some((foo.clone(), groupby)),
		"read_group takes groupby third"
	);
	assert_eq!(role("groupby=['bar'"), Some((foo.clone(), groupby)));
	assert_eq!(role("search([('bar'"), Some((foo.clone(), path)), "a domain leaf");
	assert_eq!(
		role("fields=['bar'"),
		Some((foo.clone(), name)),
		"a keyword answers by its name"
	);
	assert_eq!(role("write({'bar'"), Some((foo, name)), "a vals key names a field");
	assert_eq!(
		role("ref('base.group_user'"),
		None,
		"a nested call that takes no field argument answers nothing"
	);
	assert_eq!(role("super().write({'bar'"), Some(("foo".to_string(), name)));
	assert_eq!(
		role("info('starting'"),
		None,
		"a call that takes no field argument answers nothing"
	);
	assert_eq!(
		role("sudo().mapped('bar'"),
		Some(("foo".to_string(), path)),
		"a chained recordset keeps its model"
	);
	assert_eq!(
		role("with_context(a=1).search([('bar'"),
		Some(("foo".to_string(), path))
	);
}

#[test]
fn test_env_hooks() {
	let index = Index::default();
	let scope = Scope::default();
	index.records.insert(
		_I("base.group_user").into(),
		Record {
			deleted: false,
			id: "group_user".into(),
			module: _I("base").into(),
			model: Some(_I("res.groups").into()),
			inherit_id: None,
			location: MinLoc {
				path: PathSymbol::strip_root(_I("/fake"), Path::new("/fake/base/data/groups.xml")),
				range: Range {
					start: Position { line: 0, character: 0 },
					end: Position { line: 0, character: 0 },
				},
			},
		},
		None,
		None,
	);
	let attribute = |type_: Type, attr: &str| index.type_of_attribute(&type_, attr, &scope);

	assert_eq!(attribute(Type::Env, "user"), Some(Type::Model("res.users".into())));
	assert_eq!(
		attribute(Type::Env, "companies"),
		Some(Type::Model("res.company".into()))
	);
	assert_eq!(attribute(Type::HttpRequest, "env"), Some(Type::Env));
	assert_eq!(
		attribute(Type::Env, "ref"),
		Some(Type::Method(_T!(Type::Env), "ref".into()))
	);
	let mut env_scope = Scope::default();
	env_scope.insert("env".to_string(), _T!(Type::Env));
	assert_eq!(
		type_of_expression(&index, "env.ref('base.group_user')", &env_scope),
		Some(Type::Model("res.groups".into()))
	);
	assert_eq!(
		Type::Env.accessed_class().map(|(class, _)| class.0.qualified_name()),
		Some(class::ENVIRONMENT),
		"an unhooked member is read off the environment class"
	);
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
		display(Type::Method(_T!(_C!(class::LIST, _T!(_C!(class::STR)))), "pop".into())).as_deref(),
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
	super::determine_scope(ast.root_node(), contents, fn_start.0).unwrap_or_else(|| panic!("{}", fn_scope.to_sexp()));
}

#[test]
fn types_an_ambient_class_as_the_class_itself() {
	let index = index_with_embedded_stubs((3, 12));
	let mut parser = Parser::new();
	parser.set_language(&tree_sitter_python::LANGUAGE.into()).unwrap();

	let mut type_at = |contents: &str, needle: &str| {
		let ast = parser.parse(contents, None).unwrap();
		let start = contents.rfind(needle).unwrap();
		let range = ByteOffset(start)..ByteOffset(start + needle.len());
		let (type_, _) = index.type_of_range(ast.root_node(), range, contents)?;
		index.type_display(type_)
	};

	assert_eq!(type_at("def f():\n\tstr\n", "str").as_deref(), Some("type[str]"));
	assert_eq!(
		type_at("def f():\n\tValueError\n", "ValueError").as_deref(),
		Some("type[ValueError]"),
		"every builtin class, not a hardcoded few"
	);
	assert_eq!(
		type_at("def f():\n\tlen\n", "len").as_deref(),
		Some("Callable[..., int]"),
		"a builtin function reads as what it returns"
	);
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
fn infers_every_name_builtins_declares() {
	let index = index_with_embedded_stubs((3, 12));
	let source = embedded_typeshed().available_stub_text("builtins", (3, 12)).unwrap();
	let declared = StubModule::parse(&Guards {
		source,
		version: Some((3, 12)),
		platform: Some("linux"),
	})
	.unwrap();
	let mut parser = Parser::new();
	parser.set_language(&tree_sitter_python::LANGUAGE.into()).unwrap();
	let mut type_at = |contents: &str, needle: &str| {
		let ast = parser.parse(contents, None).unwrap();
		let start = contents.rfind(needle).unwrap();
		let range = ByteOffset(start)..ByteOffset(start + needle.len());
		let (type_, _) = index.type_of_range(ast.root_node(), range, contents)?;
		index.type_display(type_)
	};

	let mut declared = declared
		.symbols
		.iter()
		.filter(|(name, _)| !name.starts_with('_'))
		.collect::<Vec<_>>();
	declared.sort_by_key(|(name, _)| name.to_string());

	for (name, symbol) in declared {
		let value = type_at(&format!("def f():\n\t{name}\n"), name);
		let called = type_at(&format!("def f():\n\t{name}()\n"), &format!("{name}()"));
		match symbol {
			StubSymbol::Class(_) if &**name == "super" => {
				assert_eq!(value.as_deref(), Some("Super"), "super names its own receiver");
			}
			StubSymbol::Class(_) => {
				assert_eq!(
					value.as_deref(),
					Some(&*format!("type[{name}]")),
					"{name} reads as its class"
				);
				assert!(
					called.as_deref().is_some_and(|called| called.starts_with(&**name)),
					"{name}() builds an instance, read as {called:?}"
				);
			}
			StubSymbol::Functions(_) => assert!(
				value
					.as_deref()
					.is_some_and(|value| value.starts_with("Callable[..., ")),
				"{name} reads as what it returns, read as {value:?}"
			),
			StubSymbol::Variable(_) | StubSymbol::Alias(_) => assert!(
				value.is_some(),
				"{name} reads as what it was declared as, read as {value:?}"
			),
			StubSymbol::TypeVar(_) => {}
		}
	}
}

#[test]
fn reads_the_aliases_and_variables_builtins_declares() {
	let index = index_with_embedded_stubs((3, 12));
	let mut parser = Parser::new();
	parser.set_language(&tree_sitter_python::LANGUAGE.into()).unwrap();
	let mut type_of = |needle: &str| {
		let contents = format!("def f():\n\t{needle}\n");
		let ast = parser.parse(&contents, None).unwrap();
		let start = contents.rfind(needle).unwrap();
		let range = ByteOffset(start)..ByteOffset(start + needle.len());
		let (type_, _) = index.type_of_range(ast.root_node(), range, &contents)?;
		index.type_display(type_)
	};

	assert_eq!(type_of("IOError").as_deref(), Some("type[OSError]"));
	assert_eq!(type_of("EnvironmentError").as_deref(), Some("type[OSError]"));
	assert_eq!(
		type_of("IOError()").as_deref(),
		Some("OSError"),
		"an alias builds what it names"
	);
	assert_eq!(type_of("Ellipsis").as_deref(), Some("EllipsisType"));
	assert_eq!(type_of("NotImplemented").as_deref(), Some("NotImplementedType"));
	assert_eq!(type_of("exit").as_deref(), Some("Quitter"));
	assert_eq!(type_of("help").as_deref(), Some("_Helper"));
	assert_eq!(
		type_of("help()").as_deref(),
		Some("Value"),
		"an object is called through __call__"
	);
	assert_eq!(
		type_of("exit()"),
		None,
		"Quitter.__call__ never returns, so the call has no type"
	);
}

#[test]
fn infers_every_call_builtins_declares() {
	let index = index_with_embedded_stubs((3, 12));
	let mut parser = Parser::new();
	parser.set_language(&tree_sitter_python::LANGUAGE.into()).unwrap();
	let mut called = |needle: &str| {
		let contents = format!("def f():\n\t{needle}\n");
		let ast = parser.parse(&contents, None).unwrap();
		let start = contents.rfind(needle).unwrap();
		let range = ByteOffset(start)..ByteOffset(start + needle.len());
		let (type_, _) = index.type_of_range(ast.root_node(), range, &contents)?;
		index.type_display(type_)
	};
	let calls = [
		("abs(-1)", Some("int")),
		("abs(1.5)", Some("float")),
		("all([])", Some("bool")),
		("any([])", Some("bool")),
		("ascii(1)", Some("str")),
		("bin(1)", Some("str")),
		("breakpoint()", Some("Value")),
		("callable(1)", Some("bool")),
		("chr(1)", Some("str")),
		("compile('1', 'f', 'exec')", Some("CodeType")),
		("delattr(1, 'a')", Some("Value")),
		("dir()", Some("list[str]")),
		("divmod(1, 2)", Some("tuple[int, int]")),
		("eval('1')", Some("Value")),
		("exec('1')", Some("Value")),
		("format(1)", Some("str")),
		("getattr(1, 'a')", Some("Value")),
		("globals()", Some("dict[str, Value]")),
		("hasattr(1, 'a')", Some("bool")),
		("hash(1)", Some("int")),
		("hex(1)", Some("str")),
		("id(1)", Some("int")),
		("input()", Some("str")),
		("isinstance(1, int)", Some("bool")),
		("issubclass(int, int)", Some("bool")),
		("iter([1])", Some("Iterator[int]")),
		("len([])", Some("int")),
		("locals()", Some("dict[str, Value]")),
		("max([1])", Some("int")),
		("min([1])", Some("int")),
		("next(iter([1]))", Some("int")),
		("oct(1)", Some("str")),
		("open('f')", Some("TextIOWrapper")),
		("ord('a')", Some("int")),
		("pow(2, 3)", Some("int")),
		("print()", Some("Value")),
		("repr(1)", Some("str")),
		("round(1.5)", Some("int")),
		("setattr(1, 'a', 1)", Some("Value")),
		("sorted([1])", Some("list[int]")),
		("sum([1])", Some("int")),
		("vars()", Some("dict[str, Value]")),
		("__import__('os')", Some("ModuleType")),
	];

	for (call, expected) in calls {
		assert_eq!(called(call).as_deref(), expected, "{call}");
	}

	assert_eq!(
		called("round(1.5, 2)").as_deref(),
		Some("int"),
		"a protocol's method is read without the arguments that would pick its overload"
	);
	assert_eq!(
		called("aiter([])"),
		None,
		"a list declares no __aiter__, and builtins declares nothing that does"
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
		let range = ByteOffset(start)..ByteOffset(start + needle.len());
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

#[test]
fn a_guarded_recursion_does_not_poison_the_cache() {
	let py: &'static str = r#"
class Order(models.Model):
    _name = 'sale.order'

    def leader(self):
        if self.name:
            return self.follower()
        return self.env['sale.order.line']

    def follower(self):
        return self.leader()
"#;
	let mut index = Index::default();
	crate::test_utils::index::index_models_with_properties(&mut index, Some(py), None, None);

	let model = _I("sale.order");
	let leader = _I("leader").into();
	let follower = _I("follower").into();

	assert_eq!(
		index.eval_method_rtype(leader, model, None),
		Some(_T!(Type::Model("sale.order.line".into()))),
		"leader returns a recordset"
	);
	assert_eq!(
		index.eval_method_rtype(follower, model, None),
		Some(_T!(Type::Model("sale.order.line".into()))),
		"follower is evaluated on its own stack, not the one leader guarded"
	);
}

#[test]
fn a_release_module_names_its_series() {
	assert_eq!(
		series_of_release("version_info = (17, 0, 0, FINAL, 0, '')"),
		Some(Series(17, 0))
	);
	assert_eq!(
		series_of_release("ALPHA = 'alpha'\nversion_info = (20, 1, 0, ALPHA, 1, '')\nversion = '20.1'"),
		Some(Series(20, 1))
	);
	assert_eq!(series_of_release("version = '17.0'"), None);
}

#[test]
fn the_odoo_checkout_dates_the_workspace() {
	let index = index_with_embedded_stubs((3, 12));
	let orm_stub = Path::new(env!("CARGO_MANIFEST_DIR")).join("testing/orm_stub");
	index.stubs.get().unwrap().add_workspace_root(&orm_stub);
	index.detect_odoo_series();

	assert_eq!(index.odoo_series(), Some(Series(17, 0)));
	assert_eq!(index.series_at(&Scope::default()), Some(Series(17, 0)));

	let mut overridden = Scope::default();
	overridden.series = Some(Series(16, 0));
	assert_eq!(index.series_at(&overridden), Some(Series(16, 0)));
}
