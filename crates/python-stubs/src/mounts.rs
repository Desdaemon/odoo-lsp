use std::path::{Path, PathBuf};
use std::sync::Arc;
use std::sync::atomic::{AtomicU64, Ordering};

use dashmap::{DashMap, DashSet};

use crate::exports::is_public;
use crate::module_file;

#[derive(Default)]
/// Directories mounted as modules outside any `site-packages`, such as Odoo addons under `odoo.addons`.
pub struct ModuleMounts {
	directories: DashMap<Arc<str>, PathBuf>,
	packages: DashSet<Arc<str>>,
	package_roots: DashSet<PathBuf>,
	generation: AtomicU64,
}

impl ModuleMounts {
	/// Mounts `directory` as module `dotted_path`, its parent packages included.
	pub fn mount(&self, dotted_path: &str, directory: PathBuf) {
		if (self.directories.get(dotted_path)).is_some_and(|mounted| *mounted == directory) {
			return;
		}
		if let Some(root) = package_root(dotted_path, &directory) {
			self.package_roots.insert(root.to_path_buf());
		}
		let mounted: Arc<str> = dotted_path.into();
		let mut package = &*mounted;
		while let Some((ancestor, _)) = package.rsplit_once('.') {
			self.packages.insert(ancestor.into());
			package = ancestor;
		}
		self.directories.insert(mounted, directory);
		self.generation.fetch_add(1, Ordering::Release);
	}
	pub(crate) fn generation(&self) -> u64 {
		self.generation.load(Ordering::Acquire)
	}
	pub(crate) fn mounted_directories(&self) -> Vec<PathBuf> {
		(self.directories.iter()).map(|entry| entry.value().clone()).collect()
	}
	/// Whether `dotted_path` is a mounted module, its parent package, or a module under either.
	pub fn has_module(&self, dotted_path: &str) -> bool {
		self.packages.contains(dotted_path) || self.resolve_module(dotted_path).is_some()
	}
	/// The `.pyi` or `.py` file of module `dotted_path`, searched under the mounted directories.
	pub fn resolve_module(&self, dotted_path: &str) -> Option<PathBuf> {
		let Some((mounted, below)) = self.mount_of(dotted_path) else {
			return module_file(self.package_roots().iter(), dotted_path);
		};
		module_file(core::iter::once(&mounted), below.strip_prefix('.').unwrap_or(""))
	}
	fn package_roots(&self) -> Vec<PathBuf> {
		(self.package_roots.iter()).map(|root| root.clone()).collect()
	}
	/// The mounted modules starting with `prefix`, without deeper submodules.
	pub fn modules_starting_with(&self, prefix: &str) -> Vec<Arc<str>> {
		let named = (self.packages.iter().map(|package| package.clone()))
			.chain(self.directories.iter().map(|entry| entry.key().clone()))
			.filter(|module| module.starts_with(prefix) && !module[prefix.len()..].contains('.'));
		let mut found = named.collect::<Vec<_>>();
		found.extend(self.mounted_modules_starting_with(prefix));
		found.sort_unstable();
		found.dedup();
		found
	}
	fn mounted_modules_starting_with(&self, prefix: &str) -> Vec<Arc<str>> {
		let Some((mounted, below)) = self.mount_of(prefix) else {
			return vec![];
		};
		let Some(below) = below.strip_prefix('.') else {
			return vec![];
		};
		let (package, named) = below.rsplit_once('.').unwrap_or(("", below));
		let directory = mounted.join(package.replace('.', "/"));
		let Ok(entries) = std::fs::read_dir(&directory) else {
			return vec![];
		};
		let parent_path = &prefix[..prefix.len() - named.len()];
		(entries.flatten())
			.filter_map(|entry| {
				let name = entry.file_name().into_string().ok()?;
				let name = importable_name(&entry.path(), &name)?;
				(name.starts_with(named) && is_public(name)).then(|| format!("{parent_path}{name}").into())
			})
			.collect()
	}
	fn mount_of<'a>(&self, dotted_path: &'a str) -> Option<(PathBuf, &'a str)> {
		let mut package = dotted_path;
		loop {
			if let Some(directory) = self.directories.get(package) {
				return Some((directory.clone(), &dotted_path[package.len()..]));
			}
			package = package.rsplit_once('.')?.0;
		}
	}
}

fn package_root<'a>(dotted_path: &str, directory: &'a Path) -> Option<&'a Path> {
	let relative = dotted_path.split('.').collect::<PathBuf>();
	if !directory.ends_with(&relative) {
		return None;
	}
	directory.ancestors().nth(relative.components().count())
}

fn importable_name<'a>(path: &Path, file_name: &'a str) -> Option<&'a str> {
	if path.is_dir() {
		return contains_python_file(path).then_some(file_name);
	}
	let stem = (file_name.strip_suffix(".pyi")).or_else(|| file_name.strip_suffix(".py"))?;
	(stem != "__init__").then_some(stem)
}

fn contains_python_file(directory: &Path) -> bool {
	let Ok(entries) = std::fs::read_dir(directory) else {
		return false;
	};
	(entries.flatten())
		.any(|entry| (entry.file_name().to_str()).is_some_and(|name| name.ends_with(".py") || name.ends_with(".pyi")))
}

#[cfg(test)]
mod tests {
	use super::*;

	fn site_packages_fixture() -> PathBuf {
		Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/site-packages")
	}

	fn fixture_mounts() -> ModuleMounts {
		let mounts = ModuleMounts::default();
		mounts.mount("odoo.addons.fizz", site_packages_fixture().join("fizz"));
		mounts.mount("odoo.addons.gadget", site_packages_fixture().join("namespaced"));
		mounts
	}

	fn modules_starting_with(mounts: &ModuleMounts, prefix: &str) -> Vec<String> {
		(mounts.modules_starting_with(prefix).into_iter())
			.map(|module| module.to_string())
			.collect()
	}

	#[test]
	fn resolves_a_grafted_package_and_what_it_holds() {
		let mounts = fixture_mounts();
		assert_eq!(
			mounts.resolve_module("odoo.addons.fizz"),
			Some(site_packages_fixture().join("fizz/__init__.py"))
		);
		assert_eq!(
			mounts.resolve_module("odoo.addons.fizz.api"),
			Some(site_packages_fixture().join("fizz/api.py"))
		);
		assert_eq!(
			mounts.resolve_module("odoo.addons.fizz.deep"),
			Some(site_packages_fixture().join("fizz/deep/__init__.py"))
		);
		assert_eq!(mounts.resolve_module("odoo.addons.fizz.nowhere"), None);
		assert_eq!(mounts.resolve_module("odoo.addons.buzz"), None);
		assert_eq!(mounts.resolve_module("fizz"), None);
	}

	#[test]
	fn lists_one_dotted_level_at_a_time() {
		let mounts = fixture_mounts();
		assert_eq!(modules_starting_with(&mounts, "odoo"), ["odoo"]);
		assert_eq!(modules_starting_with(&mounts, "odoo."), ["odoo.addons"]);
		assert_eq!(
			modules_starting_with(&mounts, "odoo.addons."),
			["odoo.addons.fizz", "odoo.addons.gadget"]
		);
		assert_eq!(modules_starting_with(&mounts, "odoo.addons.fi"), ["odoo.addons.fizz"]);
		assert_eq!(
			modules_starting_with(&mounts, "odoo.addons.fizz"),
			["odoo.addons.fizz"],
			"a mount spelled out in full is one name, not the start of its children"
		);
		assert_eq!(
			modules_starting_with(&mounts, "odoo.addons.fizz.deep"),
			["odoo.addons.fizz.deep"]
		);
		assert_eq!(modules_starting_with(&mounts, "bakery"), Vec::<String>::new());
	}

	#[test]
	fn reads_what_a_mounted_directory_holds() {
		let mounts = fixture_mounts();
		assert_eq!(
			modules_starting_with(&mounts, "odoo.addons.fizz."),
			["odoo.addons.fizz.api", "odoo.addons.fizz.deep"],
			"_inner is private, deep holds one and __init__ names the package itself"
		);
		assert_eq!(
			modules_starting_with(&mounts, "odoo.addons.fizz.a"),
			["odoo.addons.fizz.api"]
		);
		assert_eq!(
			modules_starting_with(&mounts, "odoo.addons.gadget."),
			["odoo.addons.gadget.thing"],
			"a namespace package holds modules without an __init__"
		);
	}

	#[test]
	fn knows_the_packages_it_grafts_under() {
		let mounts = fixture_mounts();
		assert!(mounts.has_module("odoo"));
		assert!(mounts.has_module("odoo.addons"));
		assert!(mounts.has_module("odoo.addons.fizz.api"));
		assert!(!mounts.has_module("odoo.addons.buzz"));
		assert!(!mounts.has_module("fizz"));
	}

	#[test]
	fn moves_a_mount_once_and_says_so() {
		let mounts = fixture_mounts();
		let unchanged = mounts.generation();
		mounts.mount("odoo.addons.fizz", site_packages_fixture().join("fizz"));
		assert_eq!(mounts.generation(), unchanged);
		mounts.mount("odoo.addons.fizz", site_packages_fixture().join("buzz"));
		assert_ne!(mounts.generation(), unchanged);
	}
}
