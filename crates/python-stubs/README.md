# python-stubs

Utilities for parsing Python type information for language tooling.

[`Interpreter`] finds and probes the interpreter of a workspace. [`Stubs`] reads modules from the
built-in [typeshed] standard library stubs, then from `site-packages` and the workspace, and returns a
symbol's declaration sites, class inheritances, and module exports.

```rust,no_run
use std::sync::Arc;

use python_stubs::{Declared, Discovery, Interpreter, Stubs};

fn main() -> std::io::Result<()> {
    let root = std::env::current_dir()?;
    let discovery = Discovery { root: Some(&root), ..Default::default() };
    let executable = Interpreter::discover_executable(discovery).expect("no virtual environment");
    let stubs = Stubs::new(Interpreter::probe_executable(&executable)?, Arc::default());

    let declared = stubs.declaration_of("os", "PathLike");
    assert_eq!(declared, Some(Declared::Symbol { module: "os".into(), name: "PathLike".into() }));
    Ok(())
}
```

## Built-in typeshed

The typeshed standard library stubs are compiled into this crate, so no typeshed checkout or download is
needed. Each release pins one typeshed commit:

| python-stubs | typeshed commit | Committed  | Python versions supported by typeshed | Precomputed exports                  |
| ------------ | --------------- | ---------- | ------------------------------------- | ------------------------------------ |
| 0.1.0        | [`57035b1`]     | 2026-09-17 | 3.10 – 3.14                           | 3.9 – 3.15 on linux, darwin, win32   |

Stubs are read for any interpreter version: `sys.version_info` and `sys.platform` checks are evaluated
against the probed interpreter, and a typeshed module is used only for the versions typeshed's `VERSIONS`
file lists for it, otherwise the interpreter's own files are read. For a version and platform with
precomputed exports, the standard library is indexed without parsing its stubs.

[typeshed]: https://github.com/python/typeshed
[`57035b1`]: https://github.com/python/typeshed/tree/57035b1ff65babcc82b1bc9ae8ad96efa879bc06
[`Interpreter`]: https://docs.rs/python-stubs/latest/python_stubs/struct.Interpreter.html
[`Stubs`]: https://docs.rs/python-stubs/latest/python_stubs/struct.Stubs.html
