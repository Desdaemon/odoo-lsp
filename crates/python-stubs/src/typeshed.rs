use std::collections::HashMap;
use std::io::{self, Read};
use std::ops::Range;
use std::path::Path;
use std::sync::OnceLock;

static ARCHIVE: &[u8] = include_bytes!("../typeshed.tar.zst");

/// A Python major and minor version.
pub type Version = (u8, u8);

/// The typeshed standard library stubs, unpacked in memory.
pub struct Typeshed {
	sources: Box<[u8]>,
	modules: HashMap<Box<str>, Module>,
	availability: HashMap<Box<str>, (Version, Option<Version>)>,
}

struct Module {
	source: Range<usize>,
	package: bool,
}

/// The typeshed standard library stubs compiled into this crate, unpacked on first use.
pub fn embedded_typeshed() -> &'static Typeshed {
	static TYPESHED: OnceLock<Typeshed> = OnceLock::new();
	TYPESHED.get_or_init(|| Typeshed::unpack_archive(ARCHIVE).expect("the embedded typeshed archive is corrupt"))
}

impl Typeshed {
	pub(crate) fn unpack_archive(archive: &[u8]) -> io::Result<Self> {
		let decoder = ruzstd::decoding::StreamingDecoder::new(archive).map_err(io::Error::other)?;
		let mut entries = tar::Archive::new(decoder);

		let mut sources = Vec::new();
		let mut modules = HashMap::new();
		let mut versions = String::new();
		for entry in entries.entries()? {
			let mut entry = entry?;
			let path = entry.path()?.to_path_buf();
			let Ok(relative) = path.strip_prefix("stdlib") else {
				continue;
			};
			if relative.as_os_str() == "VERSIONS" {
				entry.read_to_string(&mut versions)?;
				continue;
			}
			let Some((module, package)) = dotted_name(relative) else {
				continue;
			};
			let start = sources.len();
			entry.read_to_end(&mut sources)?;
			modules.insert(
				module,
				Module {
					source: start..sources.len(),
					package,
				},
			);
		}

		Ok(Self {
			sources: sources.into_boxed_slice(),
			modules,
			availability: parse_versions(&versions),
		})
	}
	#[cfg(test)]
	pub(crate) fn all_stub_texts(&self) -> impl Iterator<Item = (&str, &str)> {
		self.modules
			.iter()
			.filter_map(|(module, entry)| Some((&**module, str::from_utf8(&self.sources[entry.source.clone()]).ok()?)))
	}
	/// The dotted paths of every stub module.
	pub fn modules(&self) -> impl Iterator<Item = &str> {
		self.modules.keys().map(|module| &**module)
	}
	pub(crate) fn stub_text(&self, module: &str) -> Option<&str> {
		let entry = self.modules.get(module)?;
		str::from_utf8(&self.sources[entry.source.clone()]).ok()
	}
	pub(crate) fn is_package(&self, module: &str) -> bool {
		self.modules.get(module).is_some_and(|entry| entry.package)
	}
	pub(crate) fn has_module_in_version(&self, module: &str, version: Version) -> bool {
		let Some(&(since, until)) = self.nearest_availability_range(module) else {
			return false;
		};
		version >= since && until.is_none_or(|until| version <= until)
	}
	#[cfg(test)]
	fn has_availability_entry(&self, module: &str) -> bool {
		self.nearest_availability_range(module).is_some()
	}
	fn nearest_availability_range(&self, module: &str) -> Option<&(Version, Option<Version>)> {
		let mut candidate = module;
		loop {
			if let Some(entry) = self.availability.get(candidate) {
				return Some(entry);
			}
			candidate = candidate.rsplit_once('.')?.0;
		}
	}
	/// The stub source of `module`, if typeshed's `VERSIONS` lists it for `version`.
	pub fn available_stub_text(&self, module: &str, version: Version) -> Option<&str> {
		self.has_module_in_version(module, version)
			.then(|| self.stub_text(module))
			.flatten()
	}
}

fn dotted_name(relative: &Path) -> Option<(Box<str>, bool)> {
	let stem = relative.to_str()?.strip_suffix(".pyi")?;
	let dotted = stem.replace('/', ".");
	let (dotted, package) = match dotted.strip_suffix(".__init__") {
		Some(package) => (package, true),
		None => (&*dotted, false),
	};
	(!dotted.is_empty()).then(|| (dotted.into(), package))
}

fn parse_versions(versions: &str) -> HashMap<Box<str>, (Version, Option<Version>)> {
	versions
		.lines()
		.filter_map(|line| {
			let line = line.split('#').next()?.trim();
			let (module, range) = line.split_once(':')?;
			let (since, until) = range.trim().split_once('-')?;
			Some((module.into(), (parse_version(since)?, parse_version(until))))
		})
		.collect()
}

fn parse_version(version: &str) -> Option<Version> {
	let (major, minor) = version.trim().split_once('.')?;
	Some((major.parse().ok()?, minor.parse().ok()?))
}

#[cfg(test)]
mod tests {
	use super::*;

	#[test]
	fn unpacks_modules_the_venv_cannot_see() {
		let typeshed = embedded_typeshed();
		for module in ["builtins", "itertools", "collections", "datetime"] {
			let source = typeshed
				.stub_text(module)
				.unwrap_or_else(|| panic!("{module} is missing"));
			assert!(source.contains("class "), "{module} declares no classes");
		}
		assert!(typeshed.stub_text("builtins").unwrap().contains("class str"));
		assert!(typeshed.stub_text("itertools").unwrap().contains("class groupby"));
		assert!(typeshed.stub_text("collections").unwrap().contains("class defaultdict"));
		assert_eq!(
			typeshed.stub_text("collections.abc").unwrap().lines().next(),
			Some("from _collections_abc import *")
		);
	}

	#[test]
	fn gates_modules_on_the_interpreter_version() {
		let typeshed = embedded_typeshed();
		assert!(!typeshed.has_module_in_version("tomllib", (3, 10)));
		assert!(typeshed.has_module_in_version("tomllib", (3, 11)));
		assert!(typeshed.has_module_in_version("distutils", (3, 11)));
		assert!(!typeshed.has_module_in_version("distutils", (3, 12)));

		assert!(typeshed.available_stub_text("tomllib", (3, 11)).is_some());
		assert!(typeshed.available_stub_text("tomllib", (3, 10)).is_none());
	}

	#[test]
	fn every_stub_has_an_availability_entry() {
		let typeshed = embedded_typeshed();
		let orphans = typeshed
			.modules
			.keys()
			.filter(|module| !typeshed.has_availability_entry(module))
			.collect::<Vec<_>>();
		assert!(orphans.is_empty(), "no VERSIONS entry covers {orphans:?}");
		assert_eq!(typeshed.availability.len(), 330);
		assert_eq!(typeshed.modules.len(), 752);
	}

	#[test]
	fn availability_falls_back_to_the_nearest_ancestor() {
		let typeshed = embedded_typeshed();
		assert!(!typeshed.availability.contains_key("os.path"));
		assert!(typeshed.has_module_in_version("os.path", (3, 9)));

		assert!(!typeshed.has_module_in_version("asyncio.taskgroups", (3, 10)));
		assert!(typeshed.has_module_in_version("asyncio.taskgroups", (3, 11)));
		assert!(typeshed.has_module_in_version("asyncio", (3, 10)));

		assert!(!typeshed.has_module_in_version("not_a_module", (3, 13)));
	}
}
