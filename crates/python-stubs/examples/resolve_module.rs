use std::env::args;
use std::fs::File;
use std::path::Path;
use std::process::exit;

use python_stubs::{Discovery, Interpreter};

fn main() {
	let Some(module) = args().nth(1) else {
		eprintln!("At least one Python module path is required!");
		exit(1);
	};

	let root = std::env::current_dir().unwrap();
	let discovery = Discovery {
		root: Some(&root),
		..Default::default()
	};
	let Some(executable) = Interpreter::discover_executable(discovery) else {
		eprintln!("No VIRTUAL_ENV defined and no .venv found at the working directory!");
		exit(1);
	};

	let interpreter = Interpreter::probe_executable(&executable).unwrap();
	eprintln!(
		"# {} (Python {}.{} on {})",
		executable.display(),
		interpreter.version.0,
		interpreter.version.1,
		interpreter.platform
	);

	let Some(path) = interpreter.resolve_module(&module) else {
		println!("Module {module} could not be resolved");
		exit(1);
	};

	if path.file_stem().is_some_and(|stem| stem == "__init__") {
		print_submodules(&path);
	}
	println!("# {module} defined in {}:", path.display());
	std::io::copy(&mut File::open(&path).unwrap(), &mut std::io::stdout()).unwrap();
}

fn print_submodules(path: &Path) {
	println!("# Visible child modules:");
	let root = path.parent().unwrap();
	for file in root.read_dir().unwrap() {
		let Ok(file) = file else { continue };
		if file.path() != path {
			println!("#  {}", file.path().display());
		}
	}
}
