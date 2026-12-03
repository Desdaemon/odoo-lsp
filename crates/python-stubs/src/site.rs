use std::collections::{HashMap, HashSet};
use std::path::{Path, PathBuf};
use std::sync::Arc;

use crate::ModuleMounts;

pub(crate) struct SiteModule {
	pub dotted_path: Arc<str>,
	pub file: PathBuf,
	pub package: bool,
	pub exports_indexed: bool,
}

pub(crate) fn site_modules(installed: &[PathBuf], workspaces: &[PathBuf], mounts: &ModuleMounts) -> Vec<SiteModule> {
	let mut found = vec![];
	let grafted = mounts.mounted_directories().into_iter().collect::<HashSet<_>>();
	for directory in installed {
		collect_site_modules(directory, None, false, &grafted, &mut found);
	}
	for directory in workspaces {
		collect_site_modules(directory, None, true, &grafted, &mut found);
	}
	found
}

fn collect_site_modules(
	directory: &Path,
	dotted_path: Option<&str>,
	indexed: bool,
	grafted: &HashSet<PathBuf>,
	found: &mut Vec<SiteModule>,
) {
	let Ok(entries) = std::fs::read_dir(directory) else {
		return;
	};
	let mut sources = HashMap::new();
	let mut subdirectories = vec![];
	for entry in entries.flatten() {
		let name = entry.file_name();
		let Some(name) = name.to_str() else { continue };
		if entry.file_type().is_ok_and(|kind| kind.is_dir()) {
			if is_identifier(name) {
				subdirectories.push((name.to_string(), entry.path()));
			}
			continue;
		}
		let Some(stem) = module_stem(name) else { continue };
		let preferred = sources.entry(stem.to_string()).or_insert_with(|| entry.path());
		if name.ends_with(".pyi") {
			*preferred = entry.path();
		}
	}

	if let (Some(dotted_path), Some(file)) = (dotted_path, sources.remove("__init__")) {
		found.push(SiteModule {
			dotted_path: dotted_path.into(),
			file,
			package: true,
			exports_indexed: indexed || !dotted_path.contains('.'),
		});
	}
	for (stem, file) in sources {
		let dotted_path = dotted_in_package(dotted_path, &stem);
		found.push(SiteModule {
			exports_indexed: indexed || !dotted_path.contains('.'),
			dotted_path,
			file,
			package: false,
		});
	}
	for (name, subdirectory) in subdirectories {
		if grafted.contains(&subdirectory) {
			continue;
		}
		let dotted_path = dotted_in_package(dotted_path, &name);
		collect_site_modules(&subdirectory, Some(&dotted_path), indexed, grafted, found);
	}
}

fn dotted_in_package(package: Option<&str>, name: &str) -> Arc<str> {
	match package {
		Some(package) => format!("{package}.{name}").into(),
		None => name.into(),
	}
}

fn module_stem(file_name: &str) -> Option<&str> {
	let stem = (file_name.strip_suffix(".pyi")).or_else(|| file_name.strip_suffix(".py"))?;
	is_identifier(stem).then_some(stem)
}

fn is_identifier(name: &str) -> bool {
	!name.is_empty()
		&& !name.starts_with(|first: char| first.is_ascii_digit())
		&& name.chars().all(|letter| letter == '_' || letter.is_alphanumeric())
}

#[cfg(test)]
mod tests {
	use super::*;

	fn site_packages_fixture() -> PathBuf {
		Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/site-packages")
	}

	fn site_module_names(installed: &[PathBuf], workspaces: &[PathBuf], mounts: &ModuleMounts) -> Vec<String> {
		let mut names = (site_modules(installed, workspaces, mounts).into_iter())
			.map(|found| found.dotted_path.to_string())
			.collect::<Vec<_>>();
		names.sort();
		names
	}

	#[test]
	fn lists_every_module_under_a_directory() {
		assert_eq!(
			site_module_names(&[site_packages_fixture()], &[], &ModuleMounts::default()),
			[
				"_private",
				"buzz",
				"fizz",
				"fizz._inner",
				"fizz.api",
				"fizz.deep",
				"gadget",
				"namespaced.thing",
			],
			"a dist-info directory is not an identifier, and namespaced/ declares no __init__"
		);
	}

	#[test]
	fn prefers_a_stub_beside_its_implementation() {
		let found = site_modules(&[site_packages_fixture()], &[], &ModuleMounts::default());
		let gadget = (found.iter()).find(|found| &*found.dotted_path == "gadget").unwrap();
		assert_eq!(gadget.file.extension().unwrap(), "pyi");
	}

	#[test]
	fn indexes_the_exports_of_a_workspace_at_every_depth() {
		let installed = site_modules(&[site_packages_fixture()], &[], &ModuleMounts::default());
		let deep = |found: &Vec<SiteModule>, module: &str| {
			(found.iter().find(|found| &*found.dotted_path == module))
				.unwrap()
				.exports_indexed
		};
		assert!(deep(&installed, "fizz"));
		assert!(!deep(&installed, "fizz.api"), "an installed submodule is listed only");

		let workspace = site_modules(&[], &[site_packages_fixture()], &ModuleMounts::default());
		assert!(deep(&workspace, "fizz.api"));
	}

	#[test]
	fn leaves_a_grafted_directory_to_the_mount_that_names_it() {
		let mounts = ModuleMounts::default();
		mounts.mount("odoo.addons.fizz", site_packages_fixture().join("fizz"));
		let names = site_module_names(&[], &[site_packages_fixture()], &mounts);
		assert!(!names.contains(&"fizz".to_string()));
		assert!(!names.contains(&"fizz.api".to_string()));
		assert!(names.contains(&"buzz".to_string()));
	}
}
