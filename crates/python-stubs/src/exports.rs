use std::collections::{HashMap, HashSet};
use std::path::PathBuf;
use std::sync::Arc;

use rayon::prelude::*;

use crate::site::{SiteModule, site_modules};
use crate::stub::{Import, Symbol};
use crate::stubs::package_of;
use crate::{Guards, ModuleMounts, StubModule, Version, typeshed};

pub mod precomputed;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ExportKind {
	Class,
	Function,
	Variable,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ExportedName {
	pub name: Arc<str>,
	pub module: Arc<str>,
	pub kind: ExportKind,
}

pub struct ExportedNames {
	by_name: Box<[ExportedName]>,
	by_module: Box<[ExportedName]>,
	modules: Box<[Arc<str>]>,
	indexed: Box<[Arc<str>]>,
}

impl ExportedNames {
	pub fn of(
		version: Version,
		platform: &str,
		installed: &[PathBuf],
		workspaces: &[PathBuf],
		mounts: &ModuleMounts,
	) -> Self {
		let installed = site_modules(installed, workspaces, mounts);
		let declarations = Declarations::read(version, platform, &installed);
		let mut ranked = vec![];
		let mut indexed = vec![];
		let mut modules = (installed.iter())
			.map(|found| found.dotted_path.clone())
			.filter(|module| is_importable(module))
			.collect::<Vec<_>>();
		for module in declarations.public_modules() {
			modules.push(module.clone());
			indexed.push(module.clone());
			let provenance = declarations.modules[module].provenance;
			ranked.extend(declarations.exposed_by(module).map(|(name, kind)| {
				(
					provenance,
					ExportedName {
						name,
						module: module.clone(),
						kind,
					},
				)
			}));
		}
		ranked.sort_unstable_by(|(left_from, left), (right_from, right)| {
			(left.name.as_ref(), left_from, rank(&left.module)).cmp(&(
				right.name.as_ref(),
				right_from,
				rank(&right.module),
			))
		});
		let by_name = ranked.into_iter().map(|(_, entry)| entry).collect::<Vec<_>>();
		let mut by_module = by_name.clone();
		by_module.sort_unstable_by(|left, right| {
			(left.module.as_ref(), left.name.as_ref()).cmp(&(right.module.as_ref(), right.name.as_ref()))
		});
		modules.sort_unstable();
		modules.dedup();
		indexed.sort_unstable();
		Self {
			by_name: by_name.into_boxed_slice(),
			by_module: by_module.into_boxed_slice(),
			modules: modules.into_boxed_slice(),
			indexed: indexed.into_boxed_slice(),
		}
	}
	pub fn module_count(&self) -> usize {
		self.modules.len()
	}
	pub fn is_indexed(&self, module: &str) -> bool {
		(self.indexed)
			.binary_search_by(|known| known.as_ref().cmp(module))
			.is_ok()
	}
	pub fn has_module(&self, module: &str) -> bool {
		self.modules
			.binary_search_by(|known| known.as_ref().cmp(module))
			.is_ok()
	}
	pub fn modules_starting_with(&self, prefix: &str) -> impl Iterator<Item = &Arc<str>> {
		let start = self.modules.partition_point(|module| module.as_ref() < prefix);
		let rest = &self.modules[start..];
		let matching = &rest[..rest.partition_point(|module| module.starts_with(prefix))];
		(matching.iter()).filter(move |module| !module[prefix.len()..].contains('.'))
	}
	pub fn submodules_of(&self, package: &str, prefix: &str) -> Vec<&str> {
		(self.modules_starting_with(&format!("{package}.{prefix}")))
			.map(|module| &module[package.len() + 1..])
			.collect()
	}
	pub fn members_of(&self, module: &str, prefix: &str) -> &[ExportedName] {
		let start = (self.by_module).partition_point(|entry| (&*entry.module, &*entry.name) < (module, prefix));
		let rest = &self.by_module[start..];
		&rest[..rest.partition_point(|entry| &*entry.module == module && entry.name.starts_with(prefix))]
	}
	pub fn starting_with(&self, prefix: &str) -> &[ExportedName] {
		let start = self.by_name.partition_point(|entry| entry.name.as_ref() < prefix);
		let rest = &self.by_name[start..];
		&rest[..rest.partition_point(|entry| entry.name.starts_with(prefix))]
	}
}

type Exposed = Arc<HashMap<Arc<str>, ExportKind>>;

#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub enum Provenance {
	Typeshed,
	SiteStub,
	SiteRuntime,
}

#[derive(Clone)]
pub struct Declaration {
	names: HashMap<Arc<str>, ExportKind>,
	reexports: Vec<(Arc<str>, Arc<str>)>,
	star_imports: Vec<Arc<str>>,
	all: Option<Vec<Arc<str>>>,
	provenance: Provenance,
}

type Declare<'a> = Box<dyn Fn(&str) -> Option<Declaration> + 'a>;

struct Declarations<'a> {
	declare: Declare<'a>,
	modules: HashMap<Arc<str>, Declaration>,
	indexed: Vec<Arc<str>>,
	exposed: HashMap<Arc<str>, Exposed>,
}

impl<'a> Declarations<'a> {
	fn read(version: Version, platform: &'a str, installed: &'a [SiteModule]) -> Declarations<'a> {
		let mut modules = read_site(version, platform, installed)
			.into_iter()
			.collect::<HashMap<_, _>>();
		modules.extend(read_typeshed(version, platform));
		let indexed = modules.keys().cloned().collect::<Vec<_>>();
		let unread = (installed.iter())
			.filter(|found| !found.exports_indexed)
			.map(|found| (&*found.dotted_path, found))
			.collect::<HashMap<_, _>>();
		let mut this = Declarations {
			declare: Box::new(move |module| {
				let found = unread.get(module)?;
				let source = std::fs::read_to_string(&found.file).ok()?;
				let package = package_of(module, found.package);
				let parsed = parse(&source, package, version, platform)?;
				Some(declaration_of(&parsed, package, Provenance::of_file(&found.file)))
			}),
			modules,
			indexed,
			exposed: HashMap::new(),
		};
		for module in this.indexed.clone() {
			this.resolve(&module, &mut HashSet::new());
		}
		this
	}
	fn over(declare: Declare<'a>) -> Declarations<'a> {
		Declarations {
			declare,
			modules: HashMap::new(),
			indexed: vec![],
			exposed: HashMap::new(),
		}
	}
	fn public_modules(&self) -> impl Iterator<Item = &Arc<str>> {
		(self.indexed.iter()).filter(|module| is_importable(module))
	}
	fn pull_in(&mut self, module: &Arc<str>) -> bool {
		let Some(declaration) = (self.declare)(module) else {
			return false;
		};
		self.modules.insert(module.clone(), declaration);
		true
	}
	fn exposed_by(&self, module: &Arc<str>) -> impl Iterator<Item = (Arc<str>, ExportKind)> {
		(self.exposed.get(module).into_iter())
			.flat_map(|exposed| exposed.iter())
			.map(|(name, &kind)| (name.clone(), kind))
	}
	fn resolve(&mut self, module: &Arc<str>, visiting: &mut HashSet<Arc<str>>) -> Exposed {
		if let Some(exposed) = self.exposed.get(module) {
			return exposed.clone();
		}
		if !visiting.insert(module.clone()) {
			return Exposed::default();
		}
		if !self.modules.contains_key(module) && !self.pull_in(module) {
			return Exposed::default();
		}
		let declaration = &self.modules[module];
		let mut names = declaration.names.clone();
		let reexports = declaration.reexports.clone();
		let star_imports = declaration.star_imports.clone();
		let listed = declaration.all.clone();
		for (name, origin) in reexports {
			let Some(&kind) = self.resolve(&origin, visiting).get(&name) else {
				continue;
			};
			names.insert(name, kind);
		}
		for origin in star_imports {
			names.extend(
				self.resolve(&origin, visiting)
					.iter()
					.map(|(name, &kind)| (name.clone(), kind)),
			);
		}
		if let Some(listed) = listed {
			names = (listed.into_iter())
				.filter_map(|name| {
					let kind = *names.get(&name)?;
					Some((name, kind))
				})
				.collect();
		}
		let exposed = Exposed::new(names);
		self.exposed.insert(module.clone(), exposed.clone());
		exposed
	}
}

pub type ReadModule<'a> = dyn Fn(&str) -> Option<(Arc<StubModule>, Provenance, bool)> + 'a;

pub fn exposed_names(module: &str, read: &ReadModule) -> Vec<ExportedName> {
	let declare = |dotted_path: &str| {
		let (parsed, provenance, package) = read(dotted_path)?;
		Some(declaration_of(&parsed, package_of(dotted_path, package), provenance))
	};
	let mut declarations = Declarations::over(Box::new(declare));
	let module: Arc<str> = module.into();
	let exposed = declarations.resolve(&module, &mut HashSet::new());
	let mut names = (exposed.iter())
		.map(|(name, &kind)| ExportedName {
			name: name.clone(),
			module: module.clone(),
			kind,
		})
		.collect::<Vec<_>>();
	names.sort_unstable_by(|left, right| left.name.cmp(&right.name));
	names
}

fn read_typeshed(version: Version, platform: &str) -> Vec<(Arc<str>, Declaration)> {
	match precomputed::declarations(version, platform) {
		Some(tabulated) => tabulated,
		None => parse_typeshed(version, platform),
	}
}

fn parse_typeshed(version: Version, platform: &str) -> Vec<(Arc<str>, Declaration)> {
	let available = (typeshed().modules())
		.filter(|module| typeshed().available(module, version))
		.collect::<Vec<_>>();
	let mut parsed: Vec<(Arc<str>, Declaration)> = (available.into_par_iter())
		.filter_map(|module| {
			let source = typeshed().source(module)?;
			let package = package_of(module, typeshed().is_package(module));
			let parsed = parse(source, package, version, platform)?;
			Some((module.into(), declaration_of(&parsed, package, Provenance::Typeshed)))
		})
		.collect();
	parsed.sort_unstable_by(|left, right| left.0.cmp(&right.0));
	parsed
}

fn read_site(version: Version, platform: &str, installed: &[SiteModule]) -> Vec<(Arc<str>, Declaration)> {
	(installed.par_iter())
		.filter(|found| found.exports_indexed)
		.filter_map(|found| {
			let source = std::fs::read_to_string(&found.file).ok()?;
			let package = package_of(&found.dotted_path, found.package);
			let parsed = parse(&source, package, version, platform)?;
			let declaration = declaration_of(&parsed, package, Provenance::of_file(&found.file));
			Some((found.dotted_path.clone(), declaration))
		})
		.collect()
}

impl Provenance {
	pub fn of_file(path: &std::path::Path) -> Self {
		match path.extension().is_some_and(|extension| extension == "pyi") {
			true => Provenance::SiteStub,
			false => Provenance::SiteRuntime,
		}
	}
}

fn parse(source: &str, package: Option<&str>, version: Version, platform: &str) -> Option<StubModule> {
	StubModule::parse_in_package(
		&Guards {
			source,
			version: Some(version),
			platform: Some(platform),
		},
		package,
	)
}

fn declaration_of(parsed: &StubModule, package: Option<&str>, provenance: Provenance) -> Declaration {
	let names = (parsed.symbols.iter())
		.filter(|(name, _)| is_public(name))
		.filter_map(|(name, symbol)| Some((name.clone(), kind_of(symbol)?)))
		.collect();
	let reexports = (parsed.imports.iter())
		.filter_map(|import| {
			let name = bound_name(import)?;
			(is_public(&name) && is_reexport(import, &name, package, provenance)).then(|| (name, import.module.clone()))
		})
		.collect();
	Declaration {
		names,
		reexports,
		star_imports: parsed.star_imports.clone(),
		all: (provenance == Provenance::SiteRuntime)
			.then(|| parsed.all.clone())
			.flatten(),
		provenance,
	}
}

fn bound_name(import: &Import) -> Option<Arc<str>> {
	(import.name.clone()).or_else(|| Some(import.module.split('.').next()?.into()))
}

fn is_reexport(import: &Import, name: &Arc<str>, package: Option<&str>, provenance: Provenance) -> bool {
	if import.alias.as_ref() == Some(name) {
		return true;
	}
	provenance == Provenance::SiteRuntime && package.is_some_and(|package| within(package, &import.module))
}

fn within(package: &str, module: &str) -> bool {
	(module.strip_prefix(package)).is_some_and(|rest| rest.is_empty() || rest.starts_with('.'))
}

pub(crate) fn kind_of(symbol: &Symbol) -> Option<ExportKind> {
	match symbol {
		Symbol::Class(_) => Some(ExportKind::Class),
		Symbol::Functions(overloads) if overloads.iter().any(|function| function.is_property()) => {
			Some(ExportKind::Variable)
		}
		Symbol::Functions(_) => Some(ExportKind::Function),
		Symbol::Variable(_) | Symbol::Alias(_) => Some(ExportKind::Variable),
		Symbol::TypeVar(_) => None,
	}
}

pub(crate) fn is_public(name: &str) -> bool {
	!name.starts_with('_')
}

fn is_importable(module: &str) -> bool {
	module.split('.').all(is_public)
}

fn rank(module: &str) -> (u8, usize, usize, &str) {
	(
		u8::from(module != "builtins"),
		module.split('.').count(),
		module.len(),
		module,
	)
}

#[cfg(test)]
mod tests {
	use super::*;

	fn exports() -> ExportedNames {
		ExportedNames::of((3, 12), "linux", &[], &[], &ModuleMounts::default())
	}

	fn modules_of<'a>(exports: &'a ExportedNames, name: &str) -> Vec<&'a str> {
		(exports.starting_with(name).iter())
			.filter(|entry| &*entry.name == name)
			.map(|entry| &*entry.module)
			.collect()
	}

	fn kind_in(exports: &ExportedNames, module: &str, name: &str) -> Option<ExportKind> {
		(exports.starting_with(name).iter())
			.find(|entry| &*entry.name == name && &*entry.module == module)
			.map(|entry| entry.kind)
	}

	fn fixture() -> PathBuf {
		std::path::Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/site-packages")
	}

	fn installed() -> ExportedNames {
		ExportedNames::of((3, 12), "linux", &[fixture()], &[], &ModuleMounts::default())
	}

	fn members(exports: &ExportedNames, module: &str) -> Vec<String> {
		let mut names = (exports.members_of(module, "").iter())
			.map(|entry| entry.name.to_string())
			.collect::<Vec<_>>();
		names.sort();
		names
	}

	#[test]
	fn exposes_what_a_package_imports_from_inside_itself() {
		let exports = installed();
		assert_eq!(members(&exports, "fizz"), ["brew", "hidden_helper"]);
		assert!(
			!members(&exports, "fizz").contains(&"Optional".to_string()),
			"typing is outside the package"
		);
	}

	#[test]
	fn honours_the_all_of_a_runtime_module() {
		assert_eq!(members(&installed(), "buzz"), ["Kettle"]);
	}

	#[test]
	fn reads_a_stub_beside_its_implementation_under_stub_rules() {
		let exports = installed();
		assert_eq!(
			members(&exports, "gadget"),
			["Gizmo", "Optional"],
			"Runtime is shadowed"
		);
	}

	#[test]
	fn withholds_a_private_installed_module() {
		let exports = installed();
		assert!(!exports.has_module("_private"));
		assert!(!exports.has_module("fizz._inner"));
	}

	#[test]
	fn lists_an_installed_submodule_without_indexing_its_names() {
		let exports = installed();
		assert!(exports.has_module("fizz.api"));
		assert!(!exports.is_indexed("fizz.api"));
		assert!(exports.is_indexed("fizz"));
		assert_eq!(exports.submodules_of("fizz", ""), ["api", "deep"]);
		assert!(members(&exports, "fizz.api").is_empty());

		let workspace = ExportedNames::of((3, 12), "linux", &[], &[fixture()], &ModuleMounts::default());
		assert!(workspace.is_indexed("fizz.api"));
		assert_eq!(members(&workspace, "fizz.api"), ["brew"]);
	}

	#[test]
	fn ranks_a_stdlib_name_above_an_installed_one() {
		let exports = installed();
		assert!(modules_of(&exports, "Optional").contains(&"gadget"));
		assert_eq!(modules_of(&exports, "Optional").first(), Some(&"typing"));
	}

	#[test]
	fn exposes_a_name_from_the_module_that_declares_it() {
		let exports = exports();
		assert_eq!(modules_of(&exports, "defaultdict"), ["collections"]);
		assert_eq!(modules_of(&exports, "dataclass"), ["dataclasses"]);
		assert_eq!(modules_of(&exports, "print").first(), Some(&"builtins"));
	}

	#[test]
	fn exposes_a_name_reached_through_a_star_import() {
		let exports = exports();
		assert!(
			modules_of(&exports, "sleep").contains(&"asyncio"),
			"asyncio/__init__.pyi star-imports .tasks"
		);
		assert!(modules_of(&exports, "sleep").contains(&"time"));
	}

	#[test]
	fn withholds_a_name_that_is_only_imported() {
		let exports = exports();
		assert!(
			!modules_of(&exports, "ClassVar").contains(&"datetime"),
			"datetime imports ClassVar without re-exporting it"
		);
		assert_eq!(modules_of(&exports, "ClassVar").first(), Some(&"typing"));
	}

	#[test]
	fn withholds_private_names_and_modules() {
		let exports = exports();
		assert!(exports.starting_with("_").is_empty());
		assert!(
			!modules_of(&exports, "Task").contains(&"_asyncio"),
			"asyncio re-exports Task, but _asyncio is not importable"
		);
		assert!(modules_of(&exports, "_T").is_empty(), "type variables are not names");
	}

	#[test]
	fn honours_the_availability_of_a_module() {
		assert!(modules_of(&exports(), "TOMLDecodeError").contains(&"tomllib"));
		let older = ExportedNames::of((3, 10), "linux", &[], &[], &ModuleMounts::default());
		assert!(modules_of(&older, "TOMLDecodeError").is_empty());
	}

	#[test]
	fn keeps_the_prefix_range_sorted_by_module_rank() {
		let exports = exports();
		let names = exports.starting_with("defaultdi");
		assert!(names.iter().all(|entry| entry.name.starts_with("defaultdi")));
		assert_eq!(modules_of(&exports, "Sequence").first(), Some(&"typing"));
		assert!(modules_of(&exports, "Sequence").contains(&"collections.abc"));
	}

	#[test]
	fn lists_the_importable_modules() {
		let exports = exports();
		assert!(exports.has_module("typing"));
		assert!(exports.has_module("collections.abc"));
		assert!(!exports.has_module("_collections_abc"));
		assert!(!exports.has_module("not_a_module"));
		let typed = exports.modules_starting_with("typ").collect::<Vec<_>>();
		assert!(typed.iter().any(|module| &***module == "typing"));
		assert!(typed.iter().all(|module| module.starts_with("typ")));
	}

	#[test]
	fn lists_one_dotted_level_at_a_time() {
		let exports = exports();
		let starting_with = |prefix| {
			(exports.modules_starting_with(prefix))
				.map(|module| &**module)
				.collect::<Vec<_>>()
		};
		assert!(starting_with("os").contains(&"os"));
		assert!(!starting_with("os").contains(&"os.path"), "a dot must be typed first");
		assert_eq!(starting_with("os."), ["os.path"]);
		assert!(starting_with("xml.etree.").contains(&"xml.etree.ElementTree"));
		assert_eq!(exports.submodules_of("os", ""), ["path"]);
		assert_eq!(exports.submodules_of("collections", "a"), ["abc"]);
		assert!(exports.submodules_of("itertools", "").is_empty());
	}

	#[test]
	fn lists_the_members_of_one_module() {
		let exports = exports();
		let names = |module, prefix| {
			(exports.members_of(module, prefix).iter())
				.map(|entry| &*entry.name)
				.collect::<Vec<_>>()
		};
		assert!(names("typing", "").contains(&"TYPE_CHECKING"));
		assert_eq!(names("collections", "defaultd"), ["defaultdict"]);
		assert!(names("asyncio", "sle").contains(&"sleep"), "star-imported names count");
		assert!(names("os.path", "").contains(&"sep"));
		assert!(names("not_a_module", "").is_empty());
	}

	#[test]
	fn carries_the_kind_of_each_name() {
		let exports = exports();
		assert_eq!(kind_in(&exports, "builtins", "dict"), Some(ExportKind::Class));
		assert_eq!(kind_in(&exports, "builtins", "print"), Some(ExportKind::Function));
		assert_eq!(kind_in(&exports, "sys", "argv"), Some(ExportKind::Variable));
		assert_eq!(kind_in(&exports, "asyncio", "sleep"), Some(ExportKind::Function));
	}
}
