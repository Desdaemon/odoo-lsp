use std::io::Write;

fn main() {
	let encoded = python_stubs::exports::precomputed::encode();
	std::io::stdout()
		.write_all(&encoded)
		.expect("could not write the export table");
}
