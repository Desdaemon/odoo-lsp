#![doc = include_str!("../README.md")]

use std::io::{self, Write};
use std::path::{Path, PathBuf};
use std::process::{Command, Stdio};

use serde::Deserialize;

mod exports;
mod guards;
mod mounts;
mod site;
mod stub;
mod stubs;
mod typeshed;

pub use exports::precomputed::{has_tabulated_exports, serialize_export_table};
pub use exports::{ExportKind, ExportedName, ExportedNames};
pub use guards::Guards;
pub use mounts::ModuleMounts;
pub use stub::{Class, Function, Import, Parameter, ParameterKind, StubModule, Symbol, TypeExpr};
pub use stubs::{Ancestor, Declared, Stubs};
pub use typeshed::{Typeshed, Version, embedded_typeshed};

pub(crate) fn module_file<'a>(mut roots: impl Iterator<Item = &'a PathBuf>, dotted_path: &str) -> Option<PathBuf> {
	let relative = dotted_path.replace('.', "/");
	roots.find_map(|root| {
		let base = root.join(&relative);
		[
			base.with_added_extension("pyi"),
			base.join("__init__.pyi"),
			base.with_added_extension("py"),
			base.join("__init__.py"),
		]
		.into_iter()
		.find(|candidate| candidate.exists() && exists_case_sensitively(candidate, root))
	})
}

fn exists_case_sensitively(path: &Path, root: &Path) -> bool {
	(path.ancestors().take_while(|ancestor| !root.starts_with(ancestor))).all(|ancestor| {
		let (Some(parent), Some(name)) = (ancestor.parent(), ancestor.file_name()) else {
			return false;
		};
		std::fs::read_dir(parent).is_ok_and(|entries| entries.flatten().any(|entry| entry.file_name() == name))
	})
}

#[cfg(windows)]
const VENV_PYTHON: &str = "Scripts/python.exe";
#[cfg(not(windows))]
const VENV_PYTHON: &str = "bin/python";

const PROBE_SCRIPT: &[u8] = br#"
import sys, sysconfig, site, json
print(json.dumps({
'stdlib':sysconfig.get_path('stdlib'),
'site':site.getsitepackages(),
'version':list(sys.version_info[:2]),
'platform':sys.platform,
}))"#;

#[derive(Debug, Clone, PartialEq, Eq)]
/// A Python interpreter, reported from `sys` and `sysconfig`.
pub struct Interpreter {
	/// The probed executable.
	pub executable: PathBuf,
	/// The standard library directory, from `sysconfig.get_path("stdlib")`.
	pub stdlib: PathBuf,
	/// The `site-packages` directories, from `site.getsitepackages()`.
	pub site: Vec<PathBuf>,
	/// The major and minor version, `sys.version_info[:2]`.
	pub version: (u8, u8),
	/// `sys.platform`, such as `linux`, `darwin` or `win32`.
	pub platform: String,
}

/// Hints to search for interpreters. See [`Interpreter::discover_executable`].
#[derive(Default, Clone, Copy)]
pub struct Discovery<'a> {
	/// An explicit interpreter, relative to `root` if given.
	pub interpreter: Option<&'a Path>,
	/// A virtual environment, relative to `root` if given.
	pub venv: Option<&'a Path>,
	/// The workspace root, which may hold a `.venv`.
	pub root: Option<&'a Path>,
}

#[derive(Deserialize)]
struct Probe {
	stdlib: PathBuf,
	site: Vec<PathBuf>,
	version: (u8, u8),
	platform: String,
}

impl Interpreter {
	/// Finds an interpreter executable: the explicit interpreter or venv, then `$VIRTUAL_ENV`, then `root/.venv`.
	///
	/// Only the last two are checked for existence.
	pub fn discover_executable(discovery: Discovery) -> Option<PathBuf> {
		let Discovery {
			interpreter,
			venv,
			root,
		} = discovery;
		let under_root = |path: &Path| root.map_or_else(|| path.to_path_buf(), |root| root.join(path));
		if let Some(interpreter) = interpreter {
			return Some(under_root(interpreter));
		}
		if let Some(venv) = venv {
			return Some(under_root(venv).join(VENV_PYTHON));
		}
		std::env::var_os("VIRTUAL_ENV")
			.map(|venv| PathBuf::from(venv).join(VENV_PYTHON))
			.into_iter()
			.chain(root.map(|root| root.join(".venv").join(VENV_PYTHON)))
			.find(|candidate| candidate.exists())
	}
	/// Runs `executable` once to read its paths, version and platform.
	pub fn probe_executable(executable: &Path) -> io::Result<Self> {
		let (stream, mut sink) = io::pipe()?;
		let child = Command::new(executable)
			.arg("-")
			.stdin(stream)
			.stdout(Stdio::piped())
			.stderr(Stdio::null())
			.spawn()?;
		sink.write_all(PROBE_SCRIPT)?;
		drop(sink);
		let output = child.wait_with_output()?;
		let Probe {
			stdlib,
			site,
			version,
			platform,
		} = serde_json::from_slice(&output.stdout).map_err(io::Error::other)?;
		Ok(Self {
			executable: executable.to_path_buf(),
			stdlib,
			site,
			version,
			platform,
		})
	}
	/// The `.pyi` or `.py` file of module `dotted_path`, searched in the standard library, then `site-packages`.
	pub fn resolve_module(&self, dotted_path: &str) -> Option<PathBuf> {
		module_file(core::iter::once(&self.stdlib).chain(&self.site), dotted_path)
	}
}

#[cfg(test)]
mod tests {
	use super::*;

	#[test]
	fn probe_reports_a_python_3_interpreter() {
		let Some(executable) = runnable_python() else {
			return;
		};
		let interpreter = Interpreter::probe_executable(&executable).unwrap();
		assert_eq!(interpreter.version.0, 3);
		assert!(!interpreter.platform.is_empty());
		assert!(interpreter.stdlib.is_dir(), "{:?}", interpreter.stdlib);
		assert!(
			interpreter.resolve_module("collections").is_some(),
			"collections not found under {:?}",
			interpreter.stdlib
		);
	}

	#[test]
	fn discovery_resolves_relative_to_the_root() {
		let root = Path::new("/workspace");
		let venv = Discovery {
			venv: Some(Path::new("sub/.venv")),
			root: Some(root),
			..Default::default()
		};
		assert_eq!(
			Interpreter::discover_executable(venv).unwrap(),
			Path::new("/workspace/sub/.venv").join(VENV_PYTHON)
		);

		let absolute = Discovery {
			venv: Some(Path::new("/elsewhere/.venv")),
			root: Some(root),
			..Default::default()
		};
		assert_eq!(
			Interpreter::discover_executable(absolute).unwrap(),
			Path::new("/elsewhere/.venv").join(VENV_PYTHON)
		);

		let both = Discovery {
			interpreter: Some(Path::new("bin/py")),
			venv: Some(Path::new("sub/.venv")),
			root: Some(root),
		};
		assert_eq!(
			Interpreter::discover_executable(both).unwrap(),
			Path::new("/workspace/bin/py")
		);
	}

	pub(crate) fn runnable_python() -> Option<PathBuf> {
		let discovery = Discovery {
			root: Some(Path::new(".")),
			..Default::default()
		};
		let on_path = ["python3", "python"].into_iter().map(PathBuf::from);
		let runs = |python: &PathBuf| {
			Command::new(python)
				.args(["-c", "pass"])
				.status()
				.is_ok_and(|status| status.success())
		};
		Interpreter::discover_executable(discovery)
			.into_iter()
			.chain(on_path)
			.find(runs)
	}
}
