set quiet

test *args="--workspace --no-fail-fast": (_test args)

bench: (ensure_cargo "gungraun-runner")
	gungraun-runner -V
	cargo bench -p odoo-lsp-tests

install profile="dev":
	cargo install --path . --profile={{profile}}

coverage clean="0": (ensure_cargo "cargo-llvm-cov")
	test {{clean}} = "0" || cargo llvm-cov clean --workspace -v
	cargo llvm-cov nextest -p odoo-lsp -p odoo-lsp-tests --html --open

[private]
ensure_cargo command:
	command -v {{command}} >/dev/null || \
		(command -v cargo-binstall >/dev/null && cargo binstall {{command}} --force -y) || \
		(command -v cargo >/dev/null && cargo install cargo-binstall && cargo binstall {{command}} --force -y) || \
		(echo 'cargo is not installed, exiting' && exit 1)

[private]
report-md:
	glow -p -w 0 || cat

[private]
_test *args: (ensure_cargo "cargo-nextest")
	NEXTEST_EXPERIMENTAL_LIBTEST_JSON=1 cargo nextest run --message-format=libtest-json-plus {{args}} \
		| ./scripts/libtest_to_md.mjs | just report-md

typeshed revision:
	rm -rf {{justfile_directory()}}/target/typeshed
	git clone --filter=blob:none --no-checkout -q https://github.com/python/typeshed.git \
		{{justfile_directory()}}/target/typeshed
	cd {{justfile_directory()}}/target/typeshed && \
		git sparse-checkout set --no-cone stdlib /LICENSE && \
		git checkout -q {{revision}}
	cd {{justfile_directory()}}/target/typeshed && \
		tar --sort=name --owner=0 --group=0 --numeric-owner --mtime='@0' -cf - --exclude='stdlib/@tests' stdlib \
		| zstd -19 -q -o {{justfile_directory()}}/crates/python-stubs/typeshed.tar.zst -f
	cp {{justfile_directory()}}/target/typeshed/LICENSE {{justfile_directory()}}/crates/python-stubs/LICENSE-typeshed
	cd {{justfile_directory()}} && cargo run -q --release -p python-stubs --example typeshed_exports \
		| zstd -19 -q -o {{justfile_directory()}}/crates/python-stubs/typeshed.exports.zst -f
	cd {{justfile_directory()}}/target/typeshed && git rev-parse HEAD \
		> {{justfile_directory()}}/crates/python-stubs/typeshed.revision
	ls -l {{justfile_directory()}}/crates/python-stubs/typeshed.tar.zst \
		{{justfile_directory()}}/crates/python-stubs/typeshed.exports.zst
