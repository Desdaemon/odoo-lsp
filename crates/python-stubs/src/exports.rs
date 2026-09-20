use std::collections::{HashMap, HashSet};
use std::sync::Arc;

use crate::stub::Symbol;
use crate::stubs::package_of;
use crate::{Guards, StubModule, Version, typeshed};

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
}

impl ExportedNames {
	pub fn of_typeshed(version: Version, platform: &str) -> Self {
		let declarations = Declarations::read(version, platform);
		let mut by_name = vec![];
		let mut modules = vec![];
		for module in declarations.public_modules() {
			modules.push(module.clone());
			by_name.extend(declarations.exposed_by(module).map(|(name, kind)| ExportedName {
				name,
				module: module.clone(),
				kind,
			}));
		}
		by_name.sort_unstable_by(|left, right| {
			(left.name.as_ref(), rank(&left.module)).cmp(&(right.name.as_ref(), rank(&right.module)))
		});
		let mut by_module = by_name.clone();
		by_module.sort_unstable_by(|left, right| {
			(left.module.as_ref(), left.name.as_ref()).cmp(&(right.module.as_ref(), right.name.as_ref()))
		});
		modules.sort_unstable();
		Self {
			by_name: by_name.into_boxed_slice(),
			by_module: by_module.into_boxed_slice(),
			modules: modules.into_boxed_slice(),
		}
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

struct Declaration {
	names: HashMap<Arc<str>, ExportKind>,
	reexports: Vec<(Arc<str>, Arc<str>)>,
	star_imports: Vec<Arc<str>>,
}

struct Declarations {
	modules: HashMap<Arc<str>, Declaration>,
	exposed: HashMap<Arc<str>, Exposed>,
}

impl Declarations {
	fn read(version: Version, platform: &str) -> Self {
		let available = (typeshed().modules())
			.filter(|module| typeshed().available(module, version))
			.map(Arc::<str>::from)
			.collect::<Vec<_>>();
		let mut modules = HashMap::with_capacity(available.len());
		for module in available {
			let Some(source) = typeshed().source(&module) else {
				continue;
			};
			let guards = Guards {
				source,
				version: Some(version),
				platform: Some(platform),
			};
			let package = package_of(&module, typeshed().is_package(&module));
			let Some(parsed) = StubModule::parse_in_package(&guards, package) else {
				continue;
			};
			modules.insert(module, declaration_of(parsed));
		}
		let mut this = Self {
			modules,
			exposed: HashMap::new(),
		};
		for module in this.modules.keys().cloned().collect::<Vec<_>>() {
			this.resolve(&module, &mut HashSet::new());
		}
		this
	}
	fn public_modules(&self) -> impl Iterator<Item = &Arc<str>> {
		(self.modules.keys()).filter(|module| module.split('.').all(is_public))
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
		let Some(declaration) = self.modules.get(module) else {
			return Exposed::default();
		};
		let mut names = declaration.names.clone();
		let reexports = declaration.reexports.clone();
		let star_imports = declaration.star_imports.clone();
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
		let exposed = Exposed::new(names);
		self.exposed.insert(module.clone(), exposed.clone());
		exposed
	}
}

fn declaration_of(parsed: StubModule) -> Declaration {
	let names = (parsed.symbols.into_iter())
		.filter(|(name, _)| is_public(name))
		.filter_map(|(name, symbol)| Some((name, kind_of(&symbol)?)))
		.collect();
	let reexports = (parsed.imports.into_iter())
		.filter_map(|import| {
			let name = import.name.or_else(|| Some(import.module.split('.').next()?.into()))?;
			(import.alias.as_deref() == Some(&name) && is_public(&name)).then_some((name, import.module))
		})
		.collect();
	Declaration {
		names,
		reexports,
		star_imports: parsed.star_imports,
	}
}

fn kind_of(symbol: &Symbol) -> Option<ExportKind> {
	match symbol {
		Symbol::Class(_) => Some(ExportKind::Class),
		Symbol::Functions(_) => Some(ExportKind::Function),
		Symbol::Variable(_) | Symbol::Alias(_) => Some(ExportKind::Variable),
		Symbol::TypeVar(_) => None,
	}
}

fn is_public(name: &str) -> bool {
	!name.starts_with('_')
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
		ExportedNames::of_typeshed((3, 12), "linux")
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
		let older = ExportedNames::of_typeshed((3, 10), "linux");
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
