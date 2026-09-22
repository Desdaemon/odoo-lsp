use std::fs;
use std::path::{Path, PathBuf};
use std::process::Command;

#[cfg(windows)]
const VENV_PYTHON: &str = "Scripts/python.exe";
#[cfg(not(windows))]
const VENV_PYTHON: &str = "bin/python";

fn visit_folder(dir: &Path) {
	if let Ok(entries) = fs::read_dir(dir) {
		for entry in entries.flatten() {
			let path = entry.path();
			println!("cargo:rerun-if-changed={}", path.display());
			if path.is_dir() {
				visit_folder(&path);
			}
		}
	}
}

fn empty_venv() -> Option<PathBuf> {
	let venv = PathBuf::from(std::env::var_os("OUT_DIR")?).join("venv");
	if venv.join(VENV_PYTHON).exists() {
		return Some(venv);
	}
	let built = ["python3", "python"].into_iter().find(|python| {
		Command::new(python)
			.args(["-m", "venv", "--without-pip"])
			.arg(&venv)
			.status()
			.is_ok_and(|status| status.success())
	});
	built.map(|_| venv)
}

fn main() {
	let fixtures_dir = Path::new("fixtures");
	println!("cargo:rerun-if-changed={}", fixtures_dir.display());
	visit_folder(fixtures_dir);

	if let Some(venv) = empty_venv() {
		println!("cargo:rustc-env=TEST_VENV={}", venv.display());
	}
}
