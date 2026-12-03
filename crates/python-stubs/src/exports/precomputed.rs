use std::collections::HashMap;
use std::io::Read;
use std::sync::{Arc, OnceLock};

use super::{Declaration, ExportKind, Provenance, parse_typeshed};
use crate::Version;

static ENCODED: &[u8] = include_bytes!("../../typeshed.exports.zst");

const TABULATED_VERSIONS: [Version; 7] = [(3, 9), (3, 10), (3, 11), (3, 12), (3, 13), (3, 14), (3, 15)];
const TABULATED_PLATFORMS: [&str; 3] = ["linux", "darwin", "win32"];

/// Whether the built-in export table covers `version` on `platform`, so the standard library is indexed without
/// parsing.
pub fn has_tabulated_exports(version: Version, platform: &str) -> bool {
	TABULATED_VERSIONS.contains(&version) && TABULATED_PLATFORMS.contains(&platform)
}

pub(super) fn tabulated_declarations(version: Version, platform: &str) -> Option<Vec<(Arc<str>, Declaration)>> {
	has_tabulated_exports(version, platform).then_some(())?;
	let mut reader = Reader(decompress_export_table());
	let pool = (0..reader.read_u32())
		.map(|_| Arc::<str>::from(reader.read_text()))
		.collect::<Vec<_>>();
	let rows = (0..reader.read_u32())
		.map(|_| read_declaration_row(&mut reader, &pool))
		.collect::<Vec<_>>();
	for _ in 0..reader.read_u32() {
		let tabulated = (reader.read_u8(), reader.read_u8());
		let platform_id = reader.read_u32() as usize;
		let entries = reader.read_u32();
		if tabulated != version || &*pool[platform_id] != platform {
			reader.skip_bytes(entries as usize * 8);
			continue;
		}
		return Some(
			(0..entries)
				.map(|_| {
					let module = reader.read_u32() as usize;
					let row = reader.read_u32() as usize;
					(pool[module].clone(), rows[row].clone())
				})
				.collect(),
		);
	}
	None
}

/// The uncompressed export table of the built-in typeshed stubs, for each tabulated version and platform.
pub fn serialize_export_table() -> Vec<u8> {
	let mut pool = Pool::default();
	let mut rows = Vec::new();
	let mut known_rows = HashMap::new();
	let mut tables = Vec::new();

	for version in TABULATED_VERSIONS {
		for platform in TABULATED_PLATFORMS {
			let parsed = parse_typeshed(version, platform);
			let entries = (parsed.iter())
				.map(|(module, declaration)| {
					let encoded = write_declaration_row(declaration, &mut pool);
					let row = *known_rows.entry(encoded).or_insert_with_key(|encoded: &Vec<u8>| {
						rows.push(encoded.clone());
						rows.len() as u32 - 1
					});
					(pool.intern(module), row)
				})
				.collect::<Vec<_>>();
			tables.push((version, pool.intern(platform), entries));
		}
	}

	let mut bytes = Vec::new();
	write_u32(&mut bytes, pool.strings.len());
	for text in &pool.strings {
		write_u32(&mut bytes, text.len());
		bytes.extend_from_slice(text.as_bytes());
	}
	write_u32(&mut bytes, rows.len());
	for row in &rows {
		bytes.extend_from_slice(row);
	}
	write_u32(&mut bytes, tables.len());
	for (version, platform, entries) in &tables {
		bytes.push(version.0);
		bytes.push(version.1);
		write_u32(&mut bytes, *platform as usize);
		write_u32(&mut bytes, entries.len());
		for (module, row) in entries {
			write_u32(&mut bytes, *module as usize);
			write_u32(&mut bytes, *row as usize);
		}
	}
	bytes
}

fn decompress_export_table() -> &'static [u8] {
	static DECODED: OnceLock<Vec<u8>> = OnceLock::new();
	DECODED.get_or_init(|| {
		let mut decoder =
			ruzstd::decoding::StreamingDecoder::new(ENCODED).expect("the embedded export table is corrupt");
		let mut bytes = Vec::new();
		decoder
			.read_to_end(&mut bytes)
			.expect("the embedded export table is corrupt");
		bytes
	})
}

#[derive(Default)]
struct Pool {
	ids: HashMap<Arc<str>, u32>,
	strings: Vec<Arc<str>>,
}

impl Pool {
	fn intern(&mut self, text: &str) -> u32 {
		if let Some(&known) = self.ids.get(text) {
			return known;
		}
		let text: Arc<str> = text.into();
		let id = self.strings.len() as u32;
		self.ids.insert(text.clone(), id);
		self.strings.push(text);
		id
	}
}

struct Reader<'a>(&'a [u8]);

impl<'a> Reader<'a> {
	fn take_bytes(&mut self, count: usize) -> &'a [u8] {
		let (head, rest) = self.0.split_at(count);
		self.0 = rest;
		head
	}
	fn skip_bytes(&mut self, count: usize) {
		self.take_bytes(count);
	}
	fn read_u8(&mut self) -> u8 {
		self.take_bytes(1)[0]
	}
	fn read_u32(&mut self) -> u32 {
		u32::from_le_bytes(
			self.take_bytes(4)
				.try_into()
				.expect("the embedded export table is corrupt"),
		)
	}
	fn read_text(&mut self) -> &'a str {
		let length = self.read_u32() as usize;
		str::from_utf8(self.take_bytes(length)).expect("the embedded export table is corrupt")
	}
}

fn write_u32(bytes: &mut Vec<u8>, value: usize) {
	bytes.extend_from_slice(&(value as u32).to_le_bytes());
}

fn write_declaration_row(declaration: &Declaration, pool: &mut Pool) -> Vec<u8> {
	debug_assert!(declaration.all.is_none(), "typeshed declarations withhold __all__");
	let mut names = declaration.names.iter().collect::<Vec<_>>();
	names.sort_unstable_by(|left, right| left.0.cmp(right.0));

	let mut bytes = Vec::new();
	write_u32(&mut bytes, names.len());
	for (name, kind) in names {
		write_u32(&mut bytes, pool.intern(name) as usize);
		bytes.push(kind_byte(*kind));
	}
	write_u32(&mut bytes, declaration.reexports.len());
	for (name, origin) in &declaration.reexports {
		write_u32(&mut bytes, pool.intern(name) as usize);
		write_u32(&mut bytes, pool.intern(origin) as usize);
	}
	write_u32(&mut bytes, declaration.star_imports.len());
	for origin in &declaration.star_imports {
		write_u32(&mut bytes, pool.intern(origin) as usize);
	}
	bytes
}

fn read_declaration_row(reader: &mut Reader, pool: &[Arc<str>]) -> Declaration {
	let names = (0..reader.read_u32())
		.map(|_| {
			let name = pool[reader.read_u32() as usize].clone();
			(name, export_kind_from_byte(reader.read_u8()))
		})
		.collect();
	let reexports = (0..reader.read_u32())
		.map(|_| {
			let name = pool[reader.read_u32() as usize].clone();
			(name, pool[reader.read_u32() as usize].clone())
		})
		.collect();
	let star_imports = (0..reader.read_u32())
		.map(|_| pool[reader.read_u32() as usize].clone())
		.collect();
	Declaration {
		names,
		reexports,
		star_imports,
		all: None,
		provenance: Provenance::Typeshed,
	}
}

fn kind_byte(kind: ExportKind) -> u8 {
	match kind {
		ExportKind::Class => 0,
		ExportKind::Function => 1,
		ExportKind::Variable => 2,
	}
}

fn export_kind_from_byte(byte: u8) -> ExportKind {
	match byte {
		0 => ExportKind::Class,
		1 => ExportKind::Function,
		2 => ExportKind::Variable,
		_ => panic!("the embedded export table is corrupt"),
	}
}

#[cfg(test)]
mod tests {
	use super::*;

	#[test]
	fn the_committed_table_matches_the_parser() {
		assert!(
			serialize_export_table() == decompress_export_table(),
			"typeshed.exports.zst is stale; regenerate it with `just typeshed $(cat crates/python-stubs/typeshed.revision)`"
		);
	}

	#[test]
	fn a_tabulated_combination_matches_a_fresh_parse() {
		let tabulated = tabulated_declarations((3, 12), "linux").unwrap();
		let parsed = parse_typeshed((3, 12), "linux");
		assert_eq!(tabulated.len(), parsed.len());
		for ((left, tabulated), (right, parsed)) in tabulated.iter().zip(&parsed) {
			assert_eq!(left, right);
			assert_eq!(tabulated.names, parsed.names, "{left}");
			assert_eq!(tabulated.reexports, parsed.reexports, "{left}");
			assert_eq!(tabulated.star_imports, parsed.star_imports, "{left}");
		}
	}

	#[test]
	fn an_untabulated_interpreter_falls_back() {
		assert!(!has_tabulated_exports((3, 12), "sunos5"));
		assert!(!has_tabulated_exports((3, 20), "linux"));
		assert!(tabulated_declarations((3, 12), "sunos5").is_none());
	}
}
