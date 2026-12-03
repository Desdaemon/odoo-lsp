use std::collections::{HashSet, VecDeque};
use std::path::{Path, PathBuf};
use std::sync::atomic::{AtomicU64, Ordering};
use std::sync::{Arc, Mutex, RwLock};

use dashmap::{DashMap, DashSet};

use crate::exports::{ExportedName, ExportedNames, Provenance, exposed_names, is_public};
use crate::stub::{Class, Symbol, TypeExpr};
use crate::{Guards, Interpreter, ModuleMounts, StubModule, embedded_typeshed, module_file};

const RETAINED_MODULES: usize = 256;

/// Cached module lookups for one interpreter, from typeshed, `site-packages`, mounts and workspace roots.
pub struct Stubs {
	interpreter: Interpreter,
	mounts: Arc<ModuleMounts>,
	mounted: AtomicU64,
	workspace_roots: RwLock<Vec<PathBuf>>,
	modules: DashMap<Box<str>, ReadModule>,
	resolved: DashMap<Box<str>, Arc<[ExportedName]>>,
	retained: Mutex<VecDeque<Box<str>>>,
	unresolved: DashSet<Box<str>>,
	members: DashMap<Box<str>, Option<Box<[Ancestor]>>>,
	exported_names: RwLock<Option<Arc<ExportedNames>>>,
}

#[derive(Clone)]
struct ReadModule {
	parsed: Arc<StubModule>,
	provenance: Provenance,
	package: bool,
}

#[derive(Debug, Clone, PartialEq)]
/// A class on an inheritance path.
pub struct Ancestor {
	/// The dotted path of the declaring module.
	pub module: Arc<str>,
	/// The class name.
	pub class: Arc<str>,
	/// The type arguments passed to the next class on the path, such as `int` in `class A(Base[int])`.
	pub base_arguments: Box<[TypeExpr]>,
}

#[derive(Clone, Copy)]
enum TraceTarget<'a> {
	Member(&'a str),
	Class(&'a str, &'a str),
}

impl TraceTarget<'_> {
	fn reached_by(&self, ancestor: &Ancestor, declared: &Class) -> bool {
		match self {
			TraceTarget::Member(name) => declared.members.contains_key(*name),
			TraceTarget::Class(module, class) => &*ancestor.module == *module && &*ancestor.class == *class,
		}
	}
}

#[derive(Debug, Clone, PartialEq, Eq)]
/// The declaration a name resolves to.
pub enum Declared {
	/// A symbol declared in a module.
	Symbol {
		/// The dotted path of the declaring module.
		module: Arc<str>,
		/// The declared name.
		name: Arc<str>,
	},
	/// A module, bound by an import.
	Module(Arc<str>),
}

impl Declared {
	/// The declaring module and name, for a symbol.
	pub fn symbol(self) -> Option<(Arc<str>, Arc<str>)> {
		match self {
			Declared::Symbol { module, name } => Some((module, name)),
			Declared::Module(_) => None,
		}
	}
}

impl Stubs {
	/// Creates empty caches for `interpreter`, sharing `mounts` with the caller.
	pub fn new(interpreter: Interpreter, mounts: Arc<ModuleMounts>) -> Self {
		Self {
			mounted: AtomicU64::new(mounts.generation()),
			interpreter,
			mounts,
			workspace_roots: RwLock::default(),
			modules: DashMap::new(),
			resolved: DashMap::new(),
			retained: Mutex::default(),
			unresolved: DashSet::new(),
			members: DashMap::new(),
			exported_names: RwLock::default(),
		}
	}
	/// Adds `directory` to the module search path, after mounts and the interpreter.
	pub fn add_workspace_root(&self, directory: &Path) {
		let mut workspace_roots = self.workspace_roots.write().unwrap();
		if workspace_roots.iter().any(|root| root == directory) {
			return;
		}
		workspace_roots.push(directory.to_path_buf());
		drop(workspace_roots);
		self.clear_resolution_caches();
	}
	fn clear_resolution_caches(&self) {
		self.unresolved.clear();
		self.resolved.clear();
		self.members.retain(|_, found| found.is_some());
	}
	/// The interpreter the stubs are read for.
	pub fn interpreter(&self) -> &Interpreter {
		&self.interpreter
	}
	/// The last built index of exported names.
	pub fn exported_names(&self) -> Option<Arc<ExportedNames>> {
		self.exported_names.read().unwrap().clone()
	}
	/// Builds the index of exported names from the standard library only.
	pub fn index_stdlib_names(&self) -> Arc<ExportedNames> {
		self.publish_exported_names(ExportedNames::build_index(
			self.interpreter.version,
			&self.interpreter.platform,
			&[],
			&[],
			&ModuleMounts::default(),
		))
	}
	/// Builds the index of exported names from the standard library, `site-packages`, workspace roots and mounts.
	pub fn index_installed_names(&self) -> Arc<ExportedNames> {
		let workspaces = self.workspace_roots.read().unwrap().clone();
		self.publish_exported_names(ExportedNames::build_index(
			self.interpreter.version,
			&self.interpreter.platform,
			&self.interpreter.site,
			&workspaces,
			&self.mounts,
		))
	}
	fn publish_exported_names(&self, indexed: ExportedNames) -> Arc<ExportedNames> {
		let indexed = Arc::new(indexed);
		*self.exported_names.write().unwrap() = Some(indexed.clone());
		indexed
	}
	/// The known modules starting with `prefix`, without deeper submodules.
	pub fn modules_starting_with(&self, prefix: &str) -> Vec<Arc<str>> {
		let mut found = self.mounts.modules_starting_with(prefix);
		if let Some(exports) = self.exported_names() {
			found.extend(exports.modules_starting_with(prefix).cloned());
		}
		found.sort_unstable();
		found.dedup();
		found
	}
	/// The names of the direct submodules of `package` starting with `prefix`.
	pub fn submodules_of(&self, package: &str, prefix: &str) -> Vec<Arc<str>> {
		(self.modules_starting_with(&format!("{package}.{prefix}")).into_iter())
			.map(|module| module[package.len() + 1..].into())
			.collect()
	}
	/// Whether `dotted_path` is mounted or in the index of exported names.
	pub fn has_module(&self, dotted_path: &str) -> bool {
		self.mounts.has_module(dotted_path)
			|| (self.exported_names()).is_some_and(|exports| exports.has_module(dotted_path))
	}
	/// The parsed module `dotted_path`, from typeshed first, then from disk.
	pub fn module(&self, dotted_path: &str) -> Option<Arc<StubModule>> {
		Some(self.cached_module(dotted_path)?.parsed)
	}
	/// The names exported by module `dotted_path` starting with `prefix`, star imports and `__all__` included.
	pub fn members_of_module(&self, dotted_path: &str, prefix: &str) -> Vec<ExportedName> {
		if let Some(exports) = self.exported_names()
			&& exports.is_indexed(dotted_path)
		{
			return exports.members_of(dotted_path, prefix).to_vec();
		}
		if !names_a_module(dotted_path) {
			return vec![];
		}
		let resolved = self.resolved_members(dotted_path);
		let start = resolved.partition_point(|entry| entry.name.as_ref() < prefix);
		let rest = &resolved[start..];
		rest[..rest.partition_point(|entry| entry.name.starts_with(prefix))].to_vec()
	}
	fn resolved_members(&self, dotted_path: &str) -> Arc<[ExportedName]> {
		if let Some(cached) = self.resolved.get(dotted_path) {
			return cached.clone();
		}
		let read = |module: &str| {
			let read = self.cached_module(module)?;
			Some((read.parsed, read.provenance, read.package))
		};
		let resolved: Arc<[ExportedName]> = exposed_names(dotted_path, &read).into();
		self.resolved.insert(dotted_path.into(), resolved.clone());
		resolved
	}
	fn cached_module(&self, dotted_path: &str) -> Option<ReadModule> {
		let mounted = self.mounts.generation();
		if self.mounted.swap(mounted, Ordering::AcqRel) != mounted {
			self.clear_resolution_caches();
		}
		if let Some(cached) = self.modules.get(dotted_path) {
			return Some(cached.clone());
		}
		if self.unresolved.contains(dotted_path) {
			return None;
		}
		let Some(read) = self.read_module(dotted_path) else {
			self.unresolved.insert(dotted_path.into());
			return None;
		};
		self.retain_module(dotted_path.into(), read.clone());
		Some(read)
	}
	fn retain_module(&self, dotted_path: Box<str>, module: ReadModule) {
		self.modules.insert(dotted_path.clone(), module);
		let mut retained = self.retained.lock().unwrap();
		retained.push_back(dotted_path);
		while retained.len() > RETAINED_MODULES
			&& let Some(evicted) = retained.pop_front()
		{
			self.modules.remove(&evicted);
		}
	}
	fn read_module(&self, dotted_path: &str) -> Option<ReadModule> {
		let version = self.interpreter.version;
		let from_disk;
		let (source, package, provenance) = match embedded_typeshed().available_stub_text(dotted_path, version) {
			Some(source) => (
				source,
				embedded_typeshed().is_package(dotted_path),
				Provenance::Typeshed,
			),
			None => {
				let path = self.resolve_module(dotted_path)?;
				from_disk = std::fs::read_to_string(&path).ok()?;
				(
					&*from_disk,
					path.file_stem().is_some_and(|stem| stem == "__init__"),
					Provenance::from_file_extension(&path),
				)
			}
		};
		let parsed = StubModule::parse_in_package(
			&Guards {
				source,
				version: Some(version),
				platform: Some(&self.interpreter.platform),
			},
			package_of(dotted_path, package),
		)?;
		Some(ReadModule {
			parsed: Arc::new(parsed),
			provenance,
			package,
		})
	}
	/// The file of module `dotted_path`, searched in mounts, the interpreter paths, then workspace roots.
	pub fn resolve_module(&self, dotted_path: &str) -> Option<PathBuf> {
		(self.mounts.resolve_module(dotted_path))
			.or_else(|| self.interpreter.resolve_module(dotted_path))
			.or_else(|| module_file(self.workspace_roots.read().unwrap().iter(), dotted_path))
	}
	/// Follows `name` in module `dotted_path` through imports and star imports to the module that declares it, falling
	/// back to `builtins`.
	pub fn declaration_of(&self, dotted_path: &str, name: &str) -> Option<Declared> {
		fn trace_declaration(
			stubs: &Stubs,
			dotted_path: &str,
			name: &str,
			visited: &mut HashSet<Arc<str>>,
		) -> Option<Declared> {
			if !visited.insert(dotted_path.into()) {
				return None;
			}
			let module = stubs.module(dotted_path)?;
			if module.symbols.contains_key(name) {
				return Some(Declared::Symbol {
					module: dotted_path.into(),
					name: name.into(),
				});
			}
			for import in &module.imports {
				match (&import.name, &import.alias) {
					(Some(imported), alias) if alias.as_deref().unwrap_or(imported) == name => {
						return trace_declaration(stubs, &import.module, imported, visited).or_else(|| {
							stubs
								.module(&qualified_name(&import.module, imported))
								.map(|_| Declared::Module(qualified_name(&import.module, imported)))
						});
					}
					(None, Some(alias)) if &**alias == name => return Some(Declared::Module(import.module.clone())),
					(None, None) if import.module.split('.').next() == Some(name) => {
						return Some(Declared::Module(name.into()));
					}
					_ => {}
				}
			}
			for origin in &module.star_imports {
				if let Some(declared) = trace_declaration(stubs, origin, name, visited) {
					return Some(declared);
				}
			}
			None
		}
		trace_declaration(self, dotted_path, name, &mut HashSet::new())
			.or_else(|| trace_declaration(self, "builtins", name, &mut HashSet::new()))
	}
	/// The base classes walked from `class` to the first one that declares `name`, depth-first in base order; the last
	/// entry declares it.
	pub fn member_of(&self, dotted_path: &str, class: &str, name: &str) -> Option<Box<[Ancestor]>> {
		self.traced_ancestry(
			dotted_path,
			class,
			format!("{dotted_path}.{class}.{name}"),
			TraceTarget::Member(name),
		)
	}
	/// The public members of `class` and its base classes starting with `prefix`; a subclass declaration shadows its
	/// bases.
	pub fn members_of_class(&self, dotted_path: &str, class: &str, prefix: &str) -> Vec<ExportedName> {
		fn collect_members(
			stubs: &Stubs,
			dotted_path: &str,
			class: &str,
			prefix: &str,
			members: &mut Vec<ExportedName>,
			visited: &mut HashSet<Arc<str>>,
			bound: &mut HashSet<Arc<str>>,
		) {
			let Some((module, name)) = stubs.declaration_of(dotted_path, class).and_then(Declared::symbol) else {
				return;
			};
			if !visited.insert(qualified_name(&module, &name)) {
				return;
			}
			let Some(stub) = stubs.module(&module) else {
				return;
			};
			let Some(declared) = stub.symbols.get(&name).and_then(Symbol::class) else {
				// TODO: an alias used as a base names a class of its own
				return;
			};
			for (member, symbol) in &declared.members {
				let Some(kind) = symbol.export_kind() else { continue };
				if !is_public(member) || !member.starts_with(prefix) || !bound.insert(member.clone()) {
					continue;
				}
				members.push(ExportedName {
					name: member.clone(),
					module: module.clone(),
					kind,
				});
			}
			for base in &declared.bases {
				let base = match base {
					TypeExpr::Name(base) | TypeExpr::Generic(base, _) => base,
					_ => continue,
				};
				collect_members(stubs, &module, base, prefix, members, visited, bound);
			}
		}
		let mut members = vec![];
		collect_members(
			self,
			dotted_path,
			class,
			prefix,
			&mut members,
			&mut HashSet::new(),
			&mut HashSet::new(),
		);
		members.sort_by(|left, right| left.name.cmp(&right.name));
		members
	}
	/// The base classes walked from `class` to `ancestor`, given as a module and class name; the last entry is
	/// `ancestor`.
	pub fn ancestry(&self, dotted_path: &str, class: &str, ancestor: (&str, &str)) -> Option<Box<[Ancestor]>> {
		let (module, name) = ancestor;
		let key = format!("{dotted_path}.{class}={module}.{name}");
		self.traced_ancestry(dotted_path, class, key, TraceTarget::Class(module, name))
	}
	fn traced_ancestry(
		&self,
		dotted_path: &str,
		class: &str,
		key: String,
		target: TraceTarget,
	) -> Option<Box<[Ancestor]>> {
		fn search_ancestry(
			stubs: &Stubs,
			dotted_path: &str,
			class: &str,
			target: TraceTarget,
			mro: &mut Vec<Ancestor>,
			seen: &mut HashSet<Arc<str>>,
		) -> bool {
			let Some((module, class)) = stubs.declaration_of(dotted_path, class).and_then(Declared::symbol) else {
				return false;
			};
			if !seen.insert(qualified_name(&module, &class)) {
				return false;
			}
			let Some(stub) = stubs.module(&module) else {
				return false;
			};
			let Some(declared) = stub.symbols.get(&class).and_then(Symbol::class) else {
				// TODO: an alias used as a base names a class of its own
				return false;
			};
			let depth = mro.len();
			mro.push(Ancestor {
				module: module.clone(),
				class,
				base_arguments: Box::default(),
			});
			if target.reached_by(&mro[depth], declared) {
				return true;
			}
			for base in &declared.bases {
				let (base, arguments) = match base {
					TypeExpr::Name(base) => (base, [].as_slice()),
					TypeExpr::Generic(base, arguments) => (base, &arguments[..]),
					_ => continue,
				};
				mro[depth].base_arguments = arguments.into();
				if search_ancestry(stubs, &module, base, target, mro, seen) {
					return true;
				}
				mro.truncate(depth + 1);
			}
			mro.truncate(depth);
			false
		}
		let key: Box<str> = key.into();
		if let Some(cached) = self.members.get(&key) {
			return cached.clone();
		}
		let mut mro = vec![];
		let found = search_ancestry(self, dotted_path, class, target, &mut mro, &mut HashSet::new())
			.then(|| mro.into_boxed_slice());
		self.members.insert(key, found.clone());
		found
	}
	/// The type parameter names of `class`, from its `Generic[...]` or `Protocol[...]` base, otherwise from the type
	/// variables in its bases.
	pub fn type_parameters(&self, dotted_path: &str, class: &str) -> Box<[Arc<str>]> {
		let Some((module, name)) = self.declaration_of(dotted_path, class).and_then(Declared::symbol) else {
			return Box::default();
		};
		let Some(stub) = self.module(&module) else {
			return Box::default();
		};
		let Some(declared) = stub.symbols.get(&name).and_then(Symbol::class) else {
			return Box::default();
		};
		let parameterized = declared.bases.iter().find_map(|base| match base {
			TypeExpr::Generic(head, arguments) if matches!(last_segment(head), "Generic" | "Protocol") => {
				Some(arguments)
			}
			_ => None,
		});
		let mut parameters = vec![];
		self.collect_type_parameters(
			&module,
			parameterized.map_or(&declared.bases, |arguments| arguments),
			&mut parameters,
		);
		parameters.into_boxed_slice()
	}
	fn collect_type_parameters(&self, module: &str, arguments: &[TypeExpr], parameters: &mut Vec<Arc<str>>) {
		for argument in arguments {
			match argument {
				TypeExpr::Name(name) if self.declares_type_var(module, name) => {
					if !parameters.contains(name) {
						parameters.push(name.clone());
					}
				}
				TypeExpr::Generic(_, arguments) => self.collect_type_parameters(module, arguments, parameters),
				_ => {}
			}
		}
	}
	/// Whether `name` in `module` resolves to a type variable.
	pub fn declares_type_var(&self, module: &str, name: &str) -> bool {
		let Some((module, name)) = self.declaration_of(module, name).and_then(Declared::symbol) else {
			return false;
		};
		self.module(&module)
			.is_some_and(|stub| stub.symbols.get(&name).is_some_and(Symbol::is_type_variable))
	}
}

fn names_a_module(dotted_path: &str) -> bool {
	!dotted_path.is_empty()
		&& (dotted_path.split('.')).all(|segment| {
			!segment.is_empty()
				&& !segment.starts_with(|first: char| first.is_ascii_digit())
				&& (segment.chars()).all(|letter| letter == '_' || letter.is_alphanumeric())
		})
}

pub(crate) fn package_of(dotted_path: &str, is_package: bool) -> Option<&str> {
	match is_package {
		true => Some(dotted_path),
		false => dotted_path.rsplit_once('.').map(|(package, _)| package),
	}
}

fn last_segment(name: &str) -> &str {
	name.rsplit('.').next().unwrap_or(name)
}

fn qualified_name(module: &str, name: &str) -> Arc<str> {
	format!("{module}.{name}").into()
}

#[cfg(test)]
mod tests {
	use std::path::Path;

	use super::*;

	fn local_python_stubs() -> Stubs {
		let executable = crate::tests::runnable_python().expect("no interpreter to probe");
		Stubs::new(Interpreter::probe_executable(&executable).unwrap(), Arc::default())
	}

	fn symbol(stubs: &Stubs, module: &str, name: &str) -> Option<Arc<str>> {
		match stubs.declaration_of(module, name)? {
			Declared::Symbol { module, .. } => Some(module),
			Declared::Module(module) => panic!("{name} resolved to module {module}"),
		}
	}

	#[test]
	fn follows_an_import_to_the_declaring_module() {
		let stubs = local_python_stubs();
		assert_eq!(symbol(&stubs, "datetime", "ClassVar").as_deref(), Some("typing"));
		assert_eq!(symbol(&stubs, "datetime", "struct_time").as_deref(), Some("time"));
		assert_eq!(symbol(&stubs, "datetime", "datetime").as_deref(), Some("datetime"));
		assert_eq!(stubs.declaration_of("datetime", "Optional"), None);
	}

	#[test]
	fn follows_a_star_import() {
		let stubs = local_python_stubs();
		assert_eq!(symbol(&stubs, "os.path", "sep").as_deref(), Some("posixpath"));
		assert_eq!(
			symbol(&stubs, "collections.abc", "Sequence").as_deref(),
			Some("typing"),
			"collections.abc star-imports _collections_abc, which re-exports Sequence from typing"
		);
	}

	#[test]
	fn follows_a_relative_star_import() {
		let stubs = local_python_stubs();
		assert_eq!(
			symbol(&stubs, "asyncio", "AbstractEventLoop").as_deref(),
			Some("asyncio.events"),
			"asyncio/__init__.pyi re-exports it as `from .events import *`"
		);
		assert_eq!(symbol(&stubs, "asyncio", "sleep").as_deref(), Some("asyncio.tasks"));
		assert_eq!(
			symbol(&stubs, "asyncio.base_tasks", "Task").as_deref(),
			Some("_asyncio"),
			"`from .tasks import Task` resolves against asyncio, which re-exports it from _asyncio"
		);
	}

	#[test]
	fn falls_back_to_builtins() {
		let stubs = local_python_stubs();
		assert_eq!(symbol(&stubs, "datetime", "int").as_deref(), Some("builtins"));
		assert_eq!(symbol(&stubs, "posixpath", "str").as_deref(), Some("builtins"));
	}

	#[test]
	fn resolves_a_bound_module_as_a_module() {
		let stubs = local_python_stubs();
		assert_eq!(
			stubs.declaration_of("datetime", "sys"),
			Some(Declared::Module("sys".into()))
		);
	}

	#[test]
	fn gives_up_on_an_unknown_name_without_looping() {
		let stubs = local_python_stubs();
		assert_eq!(stubs.declaration_of("os.path", "definitely_not_declared"), None);
		assert_eq!(stubs.declaration_of("not_a_module", "anything"), None);
	}

	fn member_declared_type(stubs: &Stubs, module: &str, class: &str, name: &str) -> Option<TypeExpr> {
		let mro = stubs.member_of(module, class, name)?;
		let ancestor = mro.last().unwrap();
		let stub = stubs.module(&ancestor.module).unwrap();
		let Symbol::Class(declared) = stub.symbols.get(&ancestor.class).unwrap() else {
			panic!("{} is not a class", ancestor.class)
		};
		declared.members.get(name).unwrap().declared_type().cloned()
	}

	#[test]
	fn lists_the_members_a_class_inherits() {
		let stubs = local_python_stubs();
		let names = |module, class, prefix: &str| {
			(stubs.members_of_class(module, class, prefix).into_iter())
				.map(|member| member.name.to_string())
				.collect::<Vec<_>>()
		};

		let split = names("builtins", "str", "split");
		assert_eq!(split, ["split", "splitlines"]);

		let inherited = names("builtins", "ValueError", "with_");
		assert_eq!(inherited, ["with_traceback"], "declared on BaseException");

		assert!(
			!names("builtins", "str", "").iter().any(|name| name.starts_with('_')),
			"dunders stay out of a completion list"
		);
		assert!(names("builtins", "not_a_class", "").is_empty());
	}

	fn ancestors(stubs: &Stubs, module: &str, class: &str, name: &str) -> Vec<String> {
		stubs
			.member_of(module, class, name)
			.expect("no such member")
			.iter()
			.map(|ancestor| qualified_name(&ancestor.module, &ancestor.class).to_string())
			.collect()
	}

	#[test]
	fn reads_a_member_of_a_class() {
		let stubs = local_python_stubs();
		assert_eq!(
			member_declared_type(&stubs, "datetime", "date", "year"),
			Some(TypeExpr::Name("int".into()))
		);
		assert_eq!(
			member_declared_type(&stubs, "datetime", "date", "min"),
			Some(TypeExpr::Generic(
				"ClassVar".into(),
				Box::new([TypeExpr::Name("date".into())])
			))
		);
		assert_eq!(stubs.member_of("datetime", "date", "not_a_member"), None);
	}

	#[test]
	fn inherits_a_member_from_a_base() {
		let stubs = local_python_stubs();
		assert_eq!(
			ancestors(&stubs, "datetime", "datetime", "year"),
			["datetime.datetime", "datetime.date"],
			"datetime declares no year; it comes from date"
		);
		assert_eq!(
			member_declared_type(&stubs, "builtins", "bool", "numerator"),
			Some(TypeExpr::Name("int".into())),
			"bool inherits int's numerator property"
		);
		assert_eq!(
			ancestors(&stubs, "builtins", "ValueError", "args"),
			["builtins.ValueError", "builtins.Exception", "builtins.BaseException"],
			"ValueError reaches BaseException through an empty Exception body"
		);
	}

	#[test]
	fn carries_each_hop_base_arguments() {
		let stubs = local_python_stubs();
		let mro = stubs.member_of("collections", "Counter", "get").unwrap();
		assert_eq!(
			mro.iter().map(|ancestor| &*ancestor.class).collect::<Vec<_>>(),
			["Counter", "dict"]
		);
		assert_eq!(
			&*mro[0].base_arguments,
			[TypeExpr::Name("_T".into()), TypeExpr::Name("int".into())],
			"Counter extends dict[_T, int]"
		);
		assert!(mro[1].base_arguments.is_empty(), "dict declares get itself");
	}

	#[test]
	fn walks_to_a_named_ancestor() {
		let stubs = local_python_stubs();
		let hops = |class, target| {
			stubs
				.ancestry("builtins", class, ("typing", target))
				.expect("no such ancestor")
				.iter()
				.map(|ancestor| qualified_name(&ancestor.module, &ancestor.class).to_string())
				.collect::<Vec<_>>()
		};

		assert_eq!(
			stubs
				.ancestry("builtins", "list", ("builtins", "list"))
				.map(|mro| mro.len()),
			Some(1),
			"a class is its own ancestor"
		);
		let iterable = hops("str", "Iterable");
		assert_eq!(iterable.first().map(|hop| &**hop), Some("builtins.str"));
		assert_eq!(iterable.last().map(|hop| &**hop), Some("typing.Iterable"));
		assert!(
			stubs.ancestry("builtins", "int", ("typing", "Iterable")).is_none(),
			"an int is not iterable"
		);
		assert!(stubs.ancestry("builtins", "list", ("typing", "not_a_class")).is_none());
	}

	#[test]
	fn reads_the_type_parameters_of_a_class() {
		let stubs = local_python_stubs();
		assert_eq!(&*stubs.type_parameters("builtins", "list"), ["_T".into()]);
		assert_eq!(
			&*stubs.type_parameters("builtins", "dict"),
			["_KT".into(), "_VT".into()]
		);
		assert_eq!(
			&*stubs.type_parameters("collections", "Counter"),
			["_T".into()],
			"Generic[_T] wins over dict[_T, int]"
		);
		assert!(stubs.type_parameters("builtins", "int").is_empty());
		assert!(stubs.type_parameters("builtins", "not_a_class").is_empty());
	}

	#[test]
	fn forgets_the_modules_it_read_first() {
		let stubs = local_python_stubs();
		let mut read = vec![];
		for module in embedded_typeshed().modules().map(String::from) {
			if read.len() > RETAINED_MODULES && stubs.modules.len() == RETAINED_MODULES {
				break;
			}
			if stubs.module(&module).is_some() {
				read.push(module);
			}
		}
		assert_eq!(stubs.modules.len(), RETAINED_MODULES);
		assert!(
			!stubs.modules.contains_key(&**read.first().unwrap()),
			"the oldest is gone"
		);
		assert!(
			stubs.modules.contains_key(&**read.last().unwrap()),
			"the newest is kept"
		);
	}

	#[test]
	fn resolves_an_installed_submodule_the_index_only_listed() {
		let fixture = Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/site-packages");
		let stubs = Stubs::new(
			Interpreter {
				executable: Default::default(),
				stdlib: Default::default(),
				site: vec![fixture],
				version: (3, 12),
				platform: "linux".into(),
			},
			Arc::default(),
		);
		stubs.index_installed_names();
		let exports = stubs.exported_names().unwrap();
		assert!(exports.has_module("fizz.api"));
		assert!(!exports.is_indexed("fizz.api"), "only a top-level module is indexed");

		let names = |module, prefix| {
			(stubs.members_of_module(module, prefix).into_iter())
				.map(|entry| entry.name.to_string())
				.collect::<Vec<_>>()
		};
		assert_eq!(names("fizz.api", ""), ["brew"], "resolved on demand");
		assert_eq!(names("fizz.api", "br"), ["brew"]);
		assert_eq!(names("fizz", ""), ["brew", "hidden_helper"], "read from the index");
	}

	#[test]
	fn reads_a_module_mounted_after_it_came_back_missing() {
		let mounts = Arc::new(ModuleMounts::default());
		let stubs = Stubs::new(
			Interpreter {
				executable: Default::default(),
				stdlib: Default::default(),
				site: vec![],
				version: (3, 12),
				platform: "linux".into(),
			},
			mounts.clone(),
		);
		assert!(stubs.module("odoo.addons.fizz").is_none());

		let fixture = Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/site-packages");
		mounts.mount("odoo.addons.fizz", fixture.join("fizz"));
		assert!(stubs.module("odoo.addons.fizz").is_some());
		assert_eq!(
			(stubs.members_of_module("odoo.addons.fizz.api", "").into_iter())
				.map(|entry| entry.name.to_string())
				.collect::<Vec<_>>(),
			["brew"]
		);
	}

	#[test]
	fn resolves_the_members_of_a_module_the_index_skipped() {
		let stubs = local_python_stubs();
		let names = |module, prefix| {
			(stubs.members_of_module(module, prefix).into_iter())
				.map(|entry| entry.name.to_string())
				.collect::<Vec<_>>()
		};
		assert!(names("os.path", "").contains(&"sep".to_string()));
		assert_eq!(names("os.path", "seps"), Vec::<String>::new());
		assert!(
			names("asyncio", "sle").contains(&"sleep".to_string()),
			"a star import still resolves"
		);
		assert!(names("not_a_module", "").is_empty());
		assert!(names(".", "").is_empty(), "a relative import names no module");
	}

	#[test]
	fn caches_each_module_once() {
		let stubs = local_python_stubs();
		assert!(stubs.module("datetime").is_some());
		assert!(stubs.module("datetime").is_some());
		assert!(stubs.module("not_a_module").is_none());
		assert!(stubs.module("not_a_module").is_none());
		assert_eq!(stubs.modules.len(), 1);
		assert_eq!(stubs.unresolved.len(), 1);
		assert_eq!(stubs.member_of("datetime", "date", "not_a_member"), None);
		assert_eq!(stubs.member_of("datetime", "date", "not_a_member"), None);
		assert_eq!(stubs.members.len(), 1);
	}
}
