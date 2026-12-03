//! This module contains all leaf methods for [Backend] that are not suitable
//! for inclusion in [`server`][crate::server]
//!
//! This is the final destination in the flowchart.

use std::borrow::Cow;
use std::ops::Deref;
use std::path::{Path, PathBuf};
use std::sync::Arc;
use std::sync::atomic::Ordering::Relaxed;
use std::sync::atomic::{AtomicBool, AtomicUsize};

use dashmap::DashMap;
use derive_more::{Deref, DerefMut};
use fomat_macros::fomat;
use globwalk::FileType;
use python_stubs::{Discovery, Guards, Interpreter, StubModule};
use serde_json::Value;
use smart_default::SmartDefault;
use tower_lsp_server::Client;
use tower_lsp_server::ls_types::*;
use tree_sitter::{InputEdit, Parser, Point, Tree};

use crate::analyze::{
	Access, Declaration, ReifiedClass, Scope, StubSignature, Type, TypeId, declaration_of, declaring_member,
	member_declaration, type_cache,
};
use crate::prelude::*;

use crate::component::{Prop, PropDescriptor};
use crate::config::{CompletionsConfig, Config, ModuleConfig, PythonConfig, ReferencesConfig, XmlConfig};
use crate::index::{Component, Index, ModuleName, RecordId, Symbol, SymbolSet};
use crate::lint::{Deny, Ruleset, Strictness};
use crate::model::{Field, FieldKind, Method, MethodKind, ModelEntry, ModelLocation, ModelName, PropertyKind};
use crate::python::top_level_stmt;
use crate::record::Record;
use crate::utils::{MaxVec, Semaphore, strict_canonicalize, to_display_path};
use crate::{await_did_open_document, errloc, format_loc, loc, some};

#[derive(Deref)]
pub struct Backend {
	pub client: Client,
	#[deref]
	pub inner: BackendInner,
}

#[derive(SmartDefault)]
pub struct BackendInner {
	/// fs path -> rope, diagnostics etc.
	pub documents: Documents,
	#[default(_code = "DashMap::with_shard_amount(4)")]
	pub record_ranges: DashMap<String, Box<[ByteRange]>>,
	#[default(_code = "DashMap::with_shard_amount(4)")]
	pub ast_map: DashMap<String, Tree>,
	pub index: Index,
	pub workspaces: Workspaces,
	#[default(_code = "Semaphore::init_semaphore()")]
	pub root_setup: Semaphore,
	pub capabilities: Capabilities,
	pub project_config: BackendConfig,
}

#[derive(Debug, Default, Clone)]
pub struct Workspace {
	// pub symbols: SymbolsConfig,
	pub completions: CompletionsConfig,
	pub references: ReferencesConfig,
	pub xml: XmlConfig,
	pub lint: Ruleset,
}

#[derive(SmartDefault)]
pub struct BackendConfig {
	#[default(200.into())]
	pub symbols_limit: AtomicUsize,
	#[default(200.into())]
	pub completions_limit: AtomicUsize,
	#[default(200.into())]
	pub references_limit: AtomicUsize,
	/// Whether the built-in RELAX NG schema assistance is enabled globally.
	#[default(true.into())]
	pub xml_schema_completions: AtomicBool,
}

#[derive(Deref, DerefMut, SmartDefault, Debug)]
pub struct Workspaces {
	#[deref]
	#[default(_code = "DashMap::with_shard_amount(4)")]
	inner: DashMap<PathBuf, Workspace>,
}
impl Workspaces {
	#[inline]
	pub fn find_workspace_of<T>(&self, path: &Path, mut func: impl FnMut(&Path, &Workspace) -> Option<T>) -> Option<T> {
		for ws in &self.inner {
			if path.starts_with(ws.key())
				&& let Some(res) = func(ws.key(), &ws)
			{
				return Some(res);
			}
		}
		None
	}
}

#[derive(Debug, Default)]
pub struct Capabilities {
	pub can_notify_changed_config: AtomicBool,
	pub can_notify_changed_watched_files: AtomicBool,
	/// Whether the client is able and expected to explicitly request for diagnostics.
	pub pull_diagnostics: AtomicBool,
	/// Whether [`workspace/workspaceFolders`][request::WorkspaceFoldersRequest] can be called.
	pub workspace_folders: AtomicBool,
	pub can_create_wdp: AtomicBool,
}

pub struct TextDocumentItem {
	pub uri: Uri,
	pub text: Text,
	pub version: i32,
	pub language: Option<Language>,
	pub old_rope: Option<Rope>,
	pub open: bool,
}

pub enum Text {
	Full(String),
	Delta(Vec<TextDocumentContentChangeEvent>),
}

#[derive(Debug)]
pub enum Language {
	Python,
	Xml,
	Javascript,
}

pub struct Document {
	pub rope: Rope,
	pub diagnostics_cache: Vec<Diagnostic>,
	pub damage: Damage,
	pub revision: u64,
	pub setup: Arc<Semaphore>,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Damage {
	Clean,
	Zone(ByteRange),
	Whole,
}

impl Damage {
	pub fn is_clean(&self) -> bool {
		matches!(self, Damage::Clean)
	}
}

impl Document {
	pub fn new(rope: Rope) -> Self {
		Self {
			rope,
			diagnostics_cache: vec![],
			damage: Damage::Whole,
			revision: 0,
			setup: Default::default(),
		}
	}
	pub fn replace_text(&mut self, text: &str) {
		self.rope = Rope::from_str(text);
		self.diagnostics_cache.clear();
		self.damage = Damage::Whole;
		self.revision += 1;
	}
	pub fn widen_damage(&mut self, range: core::ops::Range<usize>) {
		self.damage = match &self.damage {
			Damage::Clean => Damage::Zone(range.map_unit(ByteOffset)),
			Damage::Zone(zone) => {
				Damage::Zone((zone.start.0.min(range.start)..zone.end.0.max(range.end)).map_unit(ByteOffset))
			}
			Damage::Whole => Damage::Whole,
		};
	}
	pub fn store_diagnostics(&mut self, revision: u64, diagnostics: &[Diagnostic]) {
		if self.revision == revision {
			self.diagnostics_cache = diagnostics.to_vec();
			self.damage = Damage::Clean;
		}
	}
	pub fn apply_content_changes(&mut self, uri: &Uri, changes: &[TextDocumentContentChangeEvent]) {
		for change in changes {
			let Some(range) = change.range else {
				self.replace_text(&change.text);
				continue;
			};
			self.revision += 1;
			let chars: CharRange = rope_conv(range, self.rope.slice(..));
			let start = self.rope.char_to_byte_idx(chars.start.0);
			let old_end = self.rope.char_to_byte_idx(chars.end.0);
			let new_end = start + change.text.len();
			let moved = |at: usize| match at >= old_end {
				true => at - old_end + new_end,
				false => at.min(new_end),
			};
			let offsets = (cached_positions(&mut self.diagnostics_cache, uri))
				.map(|position| moved(rope_conv::<_, ByteOffset>(*position, self.rope.slice(..)).0))
				.collect::<Vec<_>>();
			self.rope.remove(chars.erase());
			if !change.text.is_empty() {
				self.rope.insert(chars.start.0, &change.text);
			}
			for (position, offset) in cached_positions(&mut self.diagnostics_cache, uri).zip(offsets) {
				*position = rope_conv(ByteOffset(offset), self.rope.slice(..));
			}
			self.damage = match &self.damage {
				Damage::Clean => Damage::Zone((start..new_end).map_unit(ByteOffset)),
				Damage::Zone(zone) => {
					let zone = moved(zone.start.0).min(start)..moved(zone.end.0).max(new_end);
					Damage::Zone(zone.map_unit(ByteOffset))
				}
				Damage::Whole => Damage::Whole,
			};
		}
	}
}

fn cached_positions<'cache>(
	diagnostics: &'cache mut [Diagnostic],
	uri: &'cache Uri,
) -> impl Iterator<Item = &'cache mut Position> {
	diagnostics.iter_mut().flat_map(move |diagnostic| {
		let related = (diagnostic.related_information.iter_mut().flatten())
			.filter(|related| related.location.uri == *uri)
			.flat_map(|related| [&mut related.location.range.start, &mut related.location.range.end]);
		[&mut diagnostic.range.start, &mut diagnostic.range.end]
			.into_iter()
			.chain(related)
	})
}

/// `fs path -> `[`Document`]. A newtype over [`DashMap`] so shard access can offer the
/// contention-tolerant [`await_document`](DocumentMap::await_document) reader.
#[derive(Deref, DerefMut)]
pub struct Documents(DashMap<String, Document>);

impl Default for Documents {
	fn default() -> Self {
		Self(DashMap::with_shard_amount(4))
	}
}

impl Documents {
	/// Backstop for [`await_document`](Self::await_document): if a document shard stays locked
	/// this long, treat it as a genuine deadlock rather than transient contention and panic.
	const LOCK_TIMEOUT: core::time::Duration = core::time::Duration::from_secs(5);

	/// Reads a document out of the map, retrying with a short async backoff while its shard is
	/// [`TryResult::Locked`](dashmap::try_result::TryResult::Locked) by another handler.
	///
	/// Since request handlers now run in parallel ([`Spawn`](crate::utils::Spawn)), two handlers
	/// touching the same document race on its shard; a plain `get`/`try_get().expect("deadlock")`
	/// would either wedge a worker thread or panic on that transient contention, dropping the
	/// in-flight edit/request. None of the handlers hold a document guard across an `.await`, so
	/// waiting out the (sub-millisecond) critical section is safe. A genuine deadlock is still
	/// surfaced via the [`LOCK_TIMEOUT`](Self::LOCK_TIMEOUT) panic.
	pub async fn get_blocking(&self, key: &str, ctx: &str) -> Option<dashmap::mapref::one::Ref<'_, String, Document>> {
		use dashmap::try_result::TryResult;
		let fut = async {
			loop {
				match self.0.try_get(key) {
					TryResult::Present(document) => break Some(document),
					TryResult::Absent => break None,
					TryResult::Locked => tokio::time::sleep(core::time::Duration::from_millis(1)).await,
				}
			}
		};
		match tokio::time::timeout(Self::LOCK_TIMEOUT, fut).await {
			Ok(result) => result,
			Err(_) => panic!("{ctx} deadlock"),
		}
	}
}

/// Data provided by completion providers to be consumed by `completion_resolve`
#[derive(Serialize, Deserialize)]
pub struct CompletionData {
	pub model: String,
}

impl Backend {
	#[inline]
	pub fn new(client: Client) -> Self {
		Self {
			client,
			inner: Default::default(),
		}
	}

	#[instrument(skip_all, ret(level = "debug"))]
	pub async fn on_change(&self, params: TextDocumentItem) -> anyhow::Result<()> {
		let split_uri = params.uri.path().as_str().rsplit_once('.');
		let rope = with_entry_mut(&self.documents, params.uri.path().as_str(), |document| {
			match &params.text {
				Text::Full(full) => document.replace_text(full),
				// Rope updates are handled by did_change
				Text::Delta(_) => {}
			}
			document.rope.clone()
		})
		.expect(format_loc!("(on_change) did not build document"));
		let path = params.uri.to_file_path().unwrap();
		let eager_diagnostics = self.eager_diagnostics(params.open, &rope);

		if params.open {
			self.index.load_modules_for_document(&path).await;
		}
		let slice = rope.slice(..);
		match (split_uri, params.language) {
			(Some((_, "py")), _) | (_, Some(Language::Python)) => {
				self.on_change_python(&params.text, &params.uri, slice, params.old_rope)?;
				if eager_diagnostics {
					self.refresh_python_diagnostics(&params.uri);
				}
			}
			(Some((_, "xml")), _) | (_, Some(Language::Xml)) => {
				let root = _P(ok!(self.index.find_root_of(&path), "file not under any root"));
				self.update_xml(root, &params.text, &params.uri, slice, false)?;
				if eager_diagnostics {
					let file_path = params.uri.to_file_path().unwrap();
					let mut diagnostics = vec![];
					self.diagnose_xml(&file_path, slice, &mut diagnostics);
					with_entry_mut(&self.documents, params.uri.path().as_str(), |document| {
						document.diagnostics_cache = diagnostics
					});
				}
			}
			(Some((_, "js")), _) | (_, Some(Language::Javascript)) => {
				self.on_change_js(&params.text, &params.uri, slice, params.old_rope)?;
			}
			other => return Err(errloc!("Unhandled language: {:?}", other)),
		}

		if eager_diagnostics {
			let client = self.client.clone();
			let diagnostics = {
				self.documents
					.get(params.uri.path().as_str())
					.unwrap()
					.diagnostics_cache
					.clone()
			};
			tokio::spawn(async move {
				client
					.publish_diagnostics(params.uri, diagnostics, Some(params.version))
					.await
			});
		}

		Ok(())
	}
	pub async fn did_save_impl(&self, params: DidSaveTextDocumentParams) -> anyhow::Result<()> {
		let uri = params.text_document.uri;
		debug!("{}", uri.path().as_str());
		let (_, extension) = ok!(uri.path().as_str().rsplit_once('.'), "no extension");
		let path = uri.to_file_path().unwrap();
		let root = ok!(self.index.find_root_of(&path), "out of root");
		let root = _P(&root);

		match extension {
			"py" => self.did_save_python(uri, root).await?,
			"xml" => self.did_save_xml(uri, root)?,
			_ => {}
		}
		Ok(())
	}
	pub async fn debug_inspect_type(
		&self,
		params: TextDocumentPositionParams,
	) -> tower_lsp_server::jsonrpc::Result<Option<String>> {
		self.root_setup.wait(loc!()).await;
		let uri = &params.text_document.uri;
		await_did_open_document!(self, uri.path().as_str());
		let rope = {
			let document = some!(self.documents.get(uri.path().as_str()));
			document.rope.clone()
		};
		let file_path = uri.to_file_path().unwrap();
		match file_path.extension().and_then(|ext| ext.to_str()) {
			Some("py") => {
				let ast = some!(self.ast_map.get(file_path.to_str().unwrap()).map(|ast| ast.clone()));
				let ByteOffset(offset) = rope_conv(params.position, rope.slice(..));
				let contents = Cow::from(&rope);
				let root = some!(top_level_stmt(ast.root_node(), offset));
				let needle = some!(root.named_descendant_for_byte_range(offset, offset));
				let (type_, _) =
					some!((self.index).type_of_range(root, needle.byte_range().map_unit(ByteOffset), &contents));
				Ok(Some(format!("{type_:?}").replacen("Text::", "", 1)))
			}
			Some("xml") => {
				let res = some!(self.xml_debug_inspect_type(params, rope.slice(..)).ok().flatten());
				Ok(Some(res))
			}
			_ => Ok(None),
		}
	}
}

/// General-purpose methods.
impl BackendInner {
	/// Maximum number of descendants to show in docstring.
	const INHERITS_LIMIT: usize = 3;

	/// Maximum file line count to process diagnostics each on_change
	pub const DIAGNOSTICS_LINE_LIMIT: usize = 1200;

	pub fn init_workspaces(&self, params: &InitializeParams) {
		let mut workspaces = params
			.workspace_folders
			.as_ref()
			.map(|dirs| {
				dirs.iter()
					.filter_map(|wsdir| {
						let Some(path) = wsdir.uri.to_file_path() else {
							error!("{:?} does not resolve to a proper path, ignoring", wsdir.uri);
							return None;
						};
						Some(path.into_owned())
					})
					.collect::<Vec<_>>()
			})
			.unwrap_or_default();
		if workspaces.is_empty() {
			#[allow(deprecated)]
			if let Some(root) = params
				.root_uri
				.as_ref()
				.and_then(|uri| uri.to_file_path())
				.or_else(|| params.root_path.as_deref().map(Path::new).map(Cow::<Path>::from))
			{
				workspaces.push(root.into_owned());
			}
		}
		if workspaces.is_empty()
			&& let Ok(pwd) = std::env::current_dir()
		{
			workspaces.push(pwd);
		}
		if workspaces.is_empty() {
			warn!("No workspace folders were detected");
		}

		for dir in workspaces {
			if !self.load_config_file(&dir) {
				self.workspaces.insert(dir, Workspace::default());
			}
		}

		if let Some(ref config) = params.initialization_options
			&& let Ok(config) = serde_json::from_value(config.clone())
		{
			self.on_change_config(config, None);
		}
	}

	pub fn load_config_file(&self, workspace: &Path) -> bool {
		for choice in [".odoo_lsp", ".odoo_lsp.json"] {
			let path = workspace.join(choice);
			let Ok(file) = std::fs::File::open(&path) else { continue };
			match serde_json::from_reader(file) {
				Ok(config) => {
					self.on_change_config(config, Some(workspace));
					return true;
				}
				Err(err) => error!("could not parse config at {}:\n{err}", path.display()),
			}
			return false;
		}
		false
	}

	pub fn editor_strictness(&self, path: &Path) -> Strictness {
		let ruleset = (self.workspaces)
			.find_workspace_of(path, |_, workspace| Some(workspace.lint))
			.unwrap_or_default();
		Strictness {
			ruleset,
			deny: Deny::Errors,
		}
	}
	/// Whether diagnostics should be processed/pushed with each `on_change`.
	pub fn eager_diagnostics(&self, open: bool, rope: &Rope) -> bool {
		!self.capabilities.pull_diagnostics.load(Relaxed)
			&& (open || rope.len_lines(LINE_TYPE) < Self::DIAGNOSTICS_LINE_LIMIT)
	}
	#[instrument(skip_all, fields(uri))]
	pub fn update_ast(
		&self,
		text: &Text,
		uri: &Uri,
		rope: RopeSlice<'_>,
		old_rope: Option<Rope>,
		mut parser: Parser,
	) -> anyhow::Result<()> {
		let file_path = uri.to_file_path().unwrap();
		let file_path = file_path.to_str().unwrap();
		let ast = match text {
			Text::Full(full) => parser.parse(full, None),
			Text::Delta(delta) => {
				let mut ast = ok!(
					self.ast_map.get(file_path).map(|ast| ast.clone()),
					"(update_ast) got delta but no ast"
				);
				let old_rope = ok!(old_rope, "delta requires old rope");
				for edit in input_edits(old_rope, delta)? {
					ast.edit(&edit);
				}
				let slice = Cow::from(rope.slice(..));
				let reparsed = parser.parse(slice.as_bytes(), Some(&ast));
				let restructured = (reparsed.iter())
					.flat_map(|reparsed| ast.changed_ranges(reparsed))
					.map(|range| range.start_byte..range.end_byte)
					.reduce(|union, range| union.start.min(range.start)..union.end.max(range.end));
				if let Some(restructured) = restructured {
					with_entry_mut(&self.documents, uri.path().as_str(), |document| {
						document.widen_damage(restructured)
					});
				}
				reparsed
			}
		};
		let ast = ok!(ast, "No AST was parsed");
		self.ast_map.insert(file_path.to_string(), ast);
		Ok(())
	}
	pub fn model_references(&self, path: &Path, model: &ModelName) -> anyhow::Result<Option<Vec<Location>>> {
		let record_locations = self
			.index
			.records
			.by_model(model)
			.map(|record| record.location.clone().into());
		let limit = self
			.workspaces
			.find_workspace_of(path, |_, ws| ws.references.limit)
			.unwrap_or_else(|| self.project_config.references_limit.load(Relaxed));
		if let Some(entry) = self.index.models.get(model) {
			let inherit_locations = entry.descendants.iter().map(|loc| loc.0.clone().into());
			Ok(Some(inherit_locations.chain(record_locations).take(limit).collect()))
		} else {
			Ok(Some(record_locations.take(limit).collect()))
		}
	}
	pub fn record_references(
		&self,
		path: &Path,
		inherit_id: &str,
		current_module: Option<ModuleName>,
	) -> anyhow::Result<Option<Vec<Location>>> {
		let inherit_id = if inherit_id.contains('.') {
			Cow::from(inherit_id)
		} else if let Some(current_module) = current_module {
			Cow::from(format!("{}.{}", _R(current_module), inherit_id))
		} else {
			debug!("No current module to resolve the XML ID {inherit_id}");
			return Ok(None);
		};
		let inherit_id = RecordId::from(some!(_G(inherit_id)));
		let limit = self
			.workspaces
			.find_workspace_of(path, |_, ws| ws.references.limit)
			.unwrap_or_else(|| self.project_config.references_limit.load(Relaxed));
		let locations = self
			.index
			.records
			.by_inherit_id(&inherit_id)
			.map(|record| record.location.clone().into())
			.take(limit);
		Ok(Some(locations.collect()))
	}
	/// The main entrypoint for configuration changes.
	///
	/// If `roots` is not given, only `project_config` will be updated.
	pub fn on_change_config(&self, config: Config, root: Option<&Path>) {
		let Config {
			symbols,
			references,
			module,
			completions,
			xml,
			python,
			lint,
		} = config;
		self.resolve_interpreter(python.unwrap_or_default(), root);

		let Some(root) = root else {
			if module.is_some() {
				warn!("TODO: discarding project config for `module`: {:?}", module);
			}
			if let Some(limit) = completions.and_then(|c| c.limit) {
				self.project_config.completions_limit.store(limit, Relaxed);
			}
			if let Some(enabled) = xml.and_then(|x| x.schema_completions) {
				self.project_config.xml_schema_completions.store(enabled, Relaxed);
			}
			if let Some(limit) = references.and_then(|c| c.limit) {
				self.project_config.references_limit.store(limit, Relaxed);
			}
			if let Some(limit) = symbols.and_then(|c| c.limit) {
				self.project_config.symbols_limit.store(limit, Relaxed);
			}
			if let Some(ModuleConfig { roots: Some(roots) }) = module.as_ref() {
				for root in roots {
					self.workspaces.insert(PathBuf::from(root), Default::default());
				}
			}
			return;
		};

		let root_config = Workspace {
			// symbols: symbols.unwrap_or_default(),
			references: references.unwrap_or_default(),
			completions: completions.unwrap_or_default(),
			xml: xml.unwrap_or_default(),
			lint: lint.unwrap_or_default(),
		};

		let Some(ModuleConfig { roots: Some(subroots) }) = module else {
			self.workspaces.insert(root.to_path_buf(), root_config);
			return;
		};

		for subroot in subroots {
			let path = root.join(&subroot);
			let Ok(root) = strict_canonicalize(path) else {
				continue;
			};
			let root_display = root.to_string_lossy();
			if root_display.contains('*') {
				let Ok(glob) = globwalk::glob_builder(root_display)
					.file_type(FileType::DIR | FileType::SYMLINK)
					.build()
				else {
					continue;
				};
				for dir_entry in glob {
					let Ok(root) = dir_entry else { continue };
					self.workspaces.insert(root.path().to_owned(), root_config.clone());
				}
			} else if std::fs::exists(&root).unwrap_or(false) {
				self.workspaces.insert(root.clone(), root_config.clone());
			}
		}
	}
	fn resolve_interpreter(&self, python: PythonConfig, root: Option<&Path>) {
		let discovery = Discovery {
			interpreter: python.interpreter.as_deref().map(Path::new),
			venv: python.venv.as_deref().map(Path::new),
			root,
		};
		let Some(executable) = Interpreter::discover_executable(discovery) else {
			if self.index.stubs.get().is_none() {
				warn!("No Python interpreter found; set python.venv to enable stub analysis");
			}
			return;
		};
		self.probe_interpreter(&executable);
	}
	fn probe_interpreter(&self, executable: &Path) {
		if let Some(stubs) = self.index.stubs.get() {
			if stubs.interpreter().executable != executable {
				warn!(
					"Ignoring Python interpreter at {}; already probed {}",
					executable.display(),
					stubs.interpreter().executable.display()
				);
			}
			return;
		}
		match Interpreter::probe_executable(executable) {
			Ok(interpreter) => {
				info!(
					"Python {}.{} on {} at {}",
					interpreter.version.0,
					interpreter.version.1,
					interpreter.platform,
					executable.display()
				);
				self.index.install_stubs(interpreter);
				if !self.root_setup.should_wait() {
					self.index.index_importable_names();
				}
			}
			Err(err) => warn!("Could not probe {}: {err}", executable.display()),
		}
	}
	pub fn ensure_nonoverlapping_roots(&self) {
		let mut redundant = vec![];
		let mut roots = self.workspaces.iter().map(|r| r.key().to_owned()).collect::<Vec<_>>();
		roots.sort_unstable_by_key(|root| root.as_os_str().len());
		info!("{roots:?}");
		for lhs in 1..roots.len() {
			for rhs in 0..lhs {
				if roots[lhs].starts_with(&roots[rhs]) {
					redundant.push(&roots[lhs]);
					break;
				}
			}
		}
		if !redundant.is_empty() {
			warn!(
				concat!(
					"The following configured roots are redundant: {:?}\n",
					"Reconfigure your roots to dismiss this warning.\n",
					"Note that in VSCode, .odoo_lsp configs are applied before workspace folders."
				),
				redundant
			);
		}
		for root in redundant {
			self.workspaces.remove(Path::new(root));
		}
	}
}

// Helpers that can be scoped to Index and independently testable.
impl Index {
	pub fn complete_model(&self, needle: &str, range: Range, items: &mut MaxVec<CompletionItem>) -> anyhow::Result<()> {
		if !items.has_space() {
			return Ok(());
		}
		let Ok(by_prefix) = self.models.by_prefix.read() else {
			return Ok(());
		};
		let matches = by_prefix
			.iter_prefix(needle.as_bytes())
			.flat_map(|(_, key)| self.models.get(key))
			.map(|model| {
				let label = _R(*model.key()).to_string();
				let module = model.base.as_ref().and_then(|base| {
					let module = self.find_module_of(&base.0.path.to_path())?;
					Some(_R(module).to_string())
				});
				CompletionItem {
					text_edit: Some(CompletionTextEdit::Edit(TextEdit {
						new_text: label.clone(),
						range,
					})),
					label,
					detail: module,
					kind: Some(CompletionItemKind::CLASS),
					..Default::default()
				}
			});
		items.extend(matches);
		Ok(())
	}
	/// If `view_model` is set and `model_filter` is exactly `["ir.ui.view"]`,
	/// only views targeting the provided view model will be completed.
	pub fn complete_xml_id(
		&self,
		needle: &str,
		range: ByteRange,
		rope: RopeSlice<'_>,
		model_filter: Option<&[ImStr]>,
		current_module: Option<ModuleName>,
		view_model: Option<ModelName>,
		items: &mut MaxVec<CompletionItem>,
	) -> anyhow::Result<()> {
		if !items.has_space() {
			return Ok(());
		}
		let range = rope_conv(range, rope);
		let Ok(by_prefix) = self.records.by_prefix.try_read() else {
			return Ok(());
		};
		let filters_is_view_filter = matches!(model_filter, Some([ir_ui_view]) if ir_ui_view.as_str() == "ir.ui.view");
		let model_filters: Option<Vec<ModelName>> = model_filter.map(|models| {
			models
				.iter()
				.filter_map(|model| _G(model).map(ModelName::from))
				.collect()
		});
		fn completion_item(
			record: &Record,
			current_module: Option<ModuleName>,
			range: Range,
			scoped: bool,
		) -> CompletionItem {
			let label = if current_module == Some(record.module) && !scoped {
				record.id.to_string()
			} else {
				record.qualified_id()
			};
			let model = record.model.as_ref().map(|model| _R(*model).to_string());
			CompletionItem {
				text_edit: Some(CompletionTextEdit::InsertAndReplace(InsertReplaceEdit {
					new_text: label.clone(),
					insert: range,
					replace: range,
				})),
				label,
				detail: model,
				kind: Some(CompletionItemKind::REFERENCE),
				..Default::default()
			}
		}
		if let Some((module, needle)) = needle.split_once('.') {
			let Some(module) = _G(module).map(Into::into) else {
				return Ok(());
			};
			let completions = by_prefix.iter_prefix(needle.as_bytes()).flat_map(|(_, keys)| {
				keys.iter().flat_map(|key| {
					if let Some(record) = self.records.get(key)
						&& record.module == module
						&& model_filters
							.as_ref()
							.is_none_or(|filters| record.model.as_ref().map(|m| filters.contains(m)).unwrap_or(false))
						&& (!filters_is_view_filter
							|| view_model
								.is_none_or(|view_model| self.records.is_target_view_model_of(&view_model, key)))
					{
						Some(completion_item(&record, current_module, range, true))
					} else {
						None
					}
				})
			});
			items.extend(completions);
		} else {
			let completions = by_prefix.iter_prefix(needle.as_bytes()).flat_map(|(_, keys)| {
				keys.iter().flat_map(|key| {
					if let Some(record) = self.records.get(key)
						&& model_filters
							.as_ref()
							.is_none_or(|filters| record.model.as_ref().map(|m| filters.contains(m)).unwrap_or(false))
						&& (!filters_is_view_filter
							|| view_model
								.is_none_or(|view_model| self.records.is_target_view_model_of(&view_model, key)))
					{
						Some(completion_item(&record, current_module, range, false))
					} else {
						None
					}
				})
			});
			items.extend(completions);
		}
		Ok(())
	}
	/// `for_only_prop` should be specified if a particular kind of [property][PropertyKind] should be included,
	/// defaults to any if not specified.
	///
	/// If set, `field_model_filter` will remove relational (and non-Many2one) fields that do not match the specified model.
	pub fn complete_property_name(
		&self,
		needle: &str,
		range: ByteRange,
		model: ImStr,
		rope: RopeSlice<'_>,
		for_only_prop: Option<PropertyKind>,
		field_model_filter: Option<&str>,
		in_string: bool,
		public_only: bool,
		items: &mut MaxVec<CompletionItem>,
	) -> anyhow::Result<()> {
		if !items.has_space() {
			return Ok(());
		}
		let model_key = _I(&model);
		let range = rope_conv(range.clone(), rope);
		let Some(model_entry) = self.models.populate_properties(model_key.into(), None) else {
			return Ok(());
		};
		trace!(needle, ?range, model = %model, ?for_only_prop);
		let iter = if needle.is_empty() {
			model_entry.properties_by_prefix.iter()
		} else {
			model_entry.properties_by_prefix.iter_prefix(needle.as_bytes())
		};
		let completions = iter.filter_map(|(property_name, kind)| {
			if for_only_prop.as_ref().is_some_and(|target| target != kind) {
				return None;
			}
			if public_only && property_name.starts_with(b"_") {
				return None;
			}
			// SAFETY: only utf-8 bytestrings from interner() are allowed
			let label = unsafe { core::str::from_utf8_unchecked(property_name).to_string() };
			let mut new_text = label.to_string();
			let mut insert_text_format = None;
			if !in_string && matches!(kind, PropertyKind::Method) {
				let takes_no_arguments = _G(&label)
					.zip(model_entry.methods.as_ref())
					.and_then(|(key, methods)| methods.get(&Symbol::<Method>::from(key)))
					.is_some_and(|method| matches!(method.arguments.as_deref(), Some([])));
				new_text += if takes_no_arguments { "()$0" } else { "(${1:})$0" };
				insert_text_format = Some(InsertTextFormat::SNIPPET);
			}
			let lsp_kind;
			let mut label_details = None;
			match kind {
				PropertyKind::Field => {
					lsp_kind = CompletionItemKind::FIELD;
					if let Some(field_key) = _G(&label)
						&& let Some(ref fields) = model_entry.fields
						&& let Some(field) = fields.get(&field_key)
					{
						let mut description = None;
						if let FieldKind::Relational(rel) = field.kind {
							if field_model_filter
								.is_some_and(|filter| _R(field.type_) != "Many2one" || _R(rel) != filter)
							{
								return None;
							}
							description = Some(_R(rel).to_string());
						} else if field_model_filter.is_some() {
							return None;
						}
						let field_type = _R(field.type_);
						label_details = Some(CompletionItemLabelDetails {
							detail: Some(format!(" {field_type}")),
							description,
						});
					}
				}
				PropertyKind::Method => {
					lsp_kind = CompletionItemKind::METHOD;
				}
				PropertyKind::Property => {
					lsp_kind = CompletionItemKind::PROPERTY;
				}
				PropertyKind::ClassAttribute => {
					lsp_kind = CompletionItemKind::VARIABLE;
				}
			}
			Some(CompletionItem {
				label,
				label_details,
				kind: Some(lsp_kind),
				insert_text_format,
				text_edit: Some(CompletionTextEdit::Edit(TextEdit { range, new_text })),
				data: serde_json::to_value(CompletionData {
					model: model.to_string(),
				})
				.ok(),
				..Default::default()
			})
		});
		items.extend(completions);
		Ok(())
	}
	pub fn complete_component_prop(
		&self,
		range: ByteRange,
		rope: RopeSlice<'_>,
		component: &str,
		items: &mut MaxVec<CompletionItem>,
	) -> anyhow::Result<()> {
		let component = ok!(_G(component), "(complete_component_prop) component");
		let component = ok!(self.components.get(&component), "component");
		let range = rope_conv(range, rope);
		let completions = component.props.iter().map(|(prop, desc)| {
			let prop = _R(prop);
			CompletionItem {
				text_edit: Some(CompletionTextEdit::InsertAndReplace(InsertReplaceEdit {
					new_text: prop.to_string(),
					insert: range,
					replace: range,
				})),
				label: prop.to_string(),
				kind: Some(CompletionItemKind::PROPERTY),
				detail: Some(format!("{:?}", desc.type_)),
				..Default::default()
			}
		});
		items.extend(completions);
		Ok(())
	}
	pub fn complete_template_name(
		&self,
		needle: &str,
		range: Range,
		items: &mut MaxVec<CompletionItem>,
	) -> anyhow::Result<()> {
		if !items.has_space() {
			return Ok(());
		}
		let Ok(by_prefix) = self.templates.by_prefix.read() else {
			return Ok(());
		};
		let matches = by_prefix.iter_prefix(needle.as_bytes()).map(|(_, key)| {
			let label = _R(*key).to_string();
			CompletionItem {
				text_edit: Some(CompletionTextEdit::InsertAndReplace(InsertReplaceEdit {
					new_text: label.clone(),
					insert: range,
					replace: range,
				})),
				label,
				kind: Some(CompletionItemKind::REFERENCE),
				..Default::default()
			}
		});
		items.extend(matches);
		Ok(())
	}
	pub fn completion_resolve_method(&self, completion: &mut CompletionItem) -> Option<()> {
		let CompletionData { model } = completion
			.data
			.take()
			.and_then(|raw| serde_json::from_value(raw).ok())?;
		let method = _G(&completion.label)?;
		let model_key = _G(&model)?;
		let method_name = _R(method);
		let rtype = self.eval_method_rtype(method.into(), model_key, None);
		let rtype = rtype.and_then(|rtype| self.type_display(rtype));
		let entry = self.models.get(&model_key)?;
		let methods = entry.methods.as_ref()?;
		let method_entry = methods.get(&method)?;

		completion.documentation = Some(Documentation::MarkupContent(MarkupContent {
			kind: MarkupKind::Markdown,
			value: self.method_docstring(method_name, method_entry, rtype.as_deref()),
		}));

		Some(())
	}
	pub fn member_docstring(&self, class: &ReifiedClass, member: &str, access: Access) -> Option<String> {
		rendered_declaration(member_declaration(self.stubs.get()?, class, member, access)?)
	}
	pub fn declared_docstring(&self, qualified_name: &str) -> Option<String> {
		rendered_declaration(declaration_of(self.stubs.get()?, qualified_name)?)
	}
}

pub fn rendered_declaration(declaration: Declaration) -> Option<String> {
	match declaration {
		Declaration::Module(module) => Some(declaration_docstring("module", &module, None)),
		Declaration::Variable(declaration) => Some(declaration_docstring("variable", &declaration, None)),
		Declaration::Class(overloads) => overload_docstring("class", overloads, |signature| signature.label.clone()),
		Declaration::Function(overloads) => {
			overload_docstring("function", overloads, |signature| format!("def {}", signature.label))
		}
		Declaration::Method(overloads) => {
			overload_docstring("method", overloads, |signature| format!("def {}", signature.label))
		}
	}
}

impl Index {
	pub fn method_docstring(&self, name: &str, method: &Method, rtype: Option<&str>) -> String {
		let origin_fragment = match method.locations.as_slice() {
			[] => String::new(),
			[first, rest @ ..] => {
				let rest = rest.iter().filter_map(|override_| {
					self.find_module_of(&override_.path.to_path())
						.map(|module| (_R(module), override_, override_.range))
				});
				fomat! {
					if let Some(module) = self.find_module_of(&first.path.to_path())
					{
						"*Defined in:* `" (_R(module)) "`  \n"
					}
					if let Some(help) = &method.docstring {
						match help.to_string() {
							empty if empty.is_empty() => {}
							other => {
								(other) "\n\n"
							}
						}
					}
					for (idx, (module, override_, range)) in rest.enumerate() {
						if idx == 0 { "*Overridden in:*\n" }
						"- [`" (module) "`](" (to_display_path(override_.path.to_path())) "#L" (range.start.line + 1) ") in " (override_.path.subpath()) ":" (range.start.line + 1)
					} sep { "\n" }
				}
			}
		};
		let rtype = rtype.unwrap_or("...");
		let signature = match method.kind {
			MethodKind::Property => fomat! { "(property) " (name) ": " (rtype) },
			MethodKind::Method => {
				let params_fragment = match method.arguments.as_deref() {
					None => "...".to_string(),
					Some([]) => String::new(),
					Some([single]) => format!("{single}"),
					Some([one, two]) => format!("{one}, {two}"),
					Some(params) => fomat! {
						"\n    "
						for param in params { (param) } sep { ",\n    " }
						"\n"
					},
				};
				fomat! { "(method) def " (name) "(" (params_fragment) ") -> " (rtype) }
			}
		};
		fomat! {
			"```python\n"
			(signature)
			"\n```\n"
			(origin_fragment)
		}
	}
	#[instrument(level = "trace", skip_all, fields(name, type_))]
	pub fn hover_variable(
		&self,
		name: Option<&str>,
		type_: TypeId,
		range: Option<Range>,
	) -> anyhow::Result<Option<Hover>> {
		if let Type::Method(receiver, method) = type_cache().resolve(type_)
			&& let Some((class, access)) = type_cache().resolve(*receiver).accessed_class()
			&& let Some(value) = self.member_docstring(class, method, access)
		{
			return Ok(Some(markdown_hover(value, range)));
		}
		let type_fragment = match type_cache().resolve(type_) {
			method_type @ Type::Method(_, method) => match method_type.model_method() {
				Some((model, _)) => return self.hover_property_name(method, _R(model), range),
				None => self.type_display(type_),
			},
			Type::Module(module) => match self.declared_docstring(module) {
				Some(value) => return Ok(Some(markdown_hover(value, range))),
				None => self.type_display(type_),
			},
			_ => self.type_display(type_),
		};
		Ok(Some(variable_hover(
			name,
			type_fragment.as_deref().unwrap_or("Unknown"),
			range,
		)))
	}
	pub fn completion_resolve_field(&self, completion: &mut CompletionItem) -> Option<()> {
		let CompletionData { model } = completion
			.data
			.take()
			.and_then(|raw| serde_json::from_value(raw).ok())?;
		let field = _G(&completion.label)?;
		let model = _G(model)?;
		let field_entry = (self.models)
			.get(&model)
			.and_then(|entry| entry.fields.as_ref()?.get(&field).cloned())?;

		let type_ = _R(field_entry.type_);
		let mut relation = completion
			.label_details
			.as_ref()
			.and_then(|label_details| label_details.description.as_deref());
		if relation.is_none()
			&& let Some(rel) = self.models.resolve_related_field(field.into(), model)
		{
			relation = Some(_R(rel))
		}
		completion.detail = match relation {
			None => Some(format!("{type_}(…)")),
			Some(relation) => Some(format!("{type_}(\"{relation}\", …)")),
		};
		completion.documentation = Some(Documentation::MarkupContent(MarkupContent {
			kind: MarkupKind::Markdown,
			value: self.field_docstring(&field_entry, false),
		}));

		Some(())
	}
	pub fn field_docstring(&self, field: &Field, signature: bool) -> String {
		fomat! {
			if signature {
				"```python\n"
				"(field) " (_R(field.type_)) r#"("#
				match &field.kind {
					FieldKind::Value | FieldKind::Related(_) => {}
					FieldKind::Relational(relation) => { "\"" (_R(*relation)) "\", " }
				}
				"…)\n```  \n"
			}
			if let Some(module) = self.find_module_of(&field.location.path.to_path())
			{
				"*Defined in:* `" (_R(module)) "`  \n"
			}
			if let Some(help) = &field.help { (help.to_string()) }
		}
	}
	#[instrument(level = "trace", skip_all, fields(name, model))]
	pub fn hover_property_name(&self, name: &str, model: &str, range: Option<Range>) -> anyhow::Result<Option<Hover>> {
		let model_key = _I(model);
		let entry = some!(self.models.populate_properties(model_key.into(), None));
		let prop = _G(name);
		if let Some(prop) = prop
			&& let Some(ref fields) = entry.fields
			&& let Some(field) = fields.get(&prop)
		{
			Ok(Some(Hover {
				range,
				contents: HoverContents::Markup(MarkupContent {
					kind: MarkupKind::Markdown,
					value: self.field_docstring(field, true),
				}),
			}))
		} else if let Some(prop) = prop
			&& let Some(methods) = entry.methods.as_ref()
			&& let Some(kind) = methods.get(&prop).map(|method| method.kind)
		{
			drop(entry);
			let evaluated = self.eval_method_rtype(prop.into(), model_key, None);
			let rtype = match kind {
				MethodKind::Method => evaluated,
				MethodKind::Property => {
					(self.type_of_attribute(&Type::Model(ImStr::from(model)), name, &Scope::new(None)))
						.map(|type_| type_cache().get_or_intern(type_))
				}
			};
			let rtype = rtype.and_then(|rtype| self.type_display(rtype));
			let model = self.models.get(&model_key).unwrap();
			let method = model.methods.as_ref().unwrap().get(&prop).unwrap();
			Ok(Some(Hover {
				range,
				contents: HoverContents::Markup(MarkupContent {
					kind: MarkupKind::Markdown,
					value: self.method_docstring(name, method, rtype.as_deref()),
				}),
			}))
		} else {
			drop(entry);
			let attr_type = some!(self.type_of_attribute(&Type::Model(ImStr::from(model)), name, &Scope::new(None)));
			self.hover_variable(Some(name), type_cache().get_or_intern(attr_type), range)
		}
	}
	/// Returns a Markdown-formatted docstring for a model.
	pub fn model_docstring(&self, model: &ModelEntry, model_name: Option<&str>, identifier: Option<&str>) -> String {
		let module = model
			.base
			.as_ref()
			.and_then(|base| self.find_module_of(&base.0.path.to_path()));
		let mut descendants = model
			.descendants
			.iter()
			.map(|loc| &loc.0)
			.scan(SymbolSet::default(), |mods, loc| {
				let Some(module) = self.find_module_of(&loc.path.to_path()) else {
					return Some(None);
				};
				if mods.insert(module) {
					Some(Some(module))
				} else {
					Some(None)
				}
			})
			.flatten();
		fomat! {
			if let Some(name) = model_name {
				"```python\n"
				if let Some(ident) = identifier { "(variable) " (ident) ": " } "Model[\"" (name) "\"]\n"
				"```  \n"
			}
			if let Some(module) = module {
				"*Defined in:* `" (_R(module)) "`  \n"
			}
			for (idx, descendant) in descendants
				.by_ref()
				.take(BackendInner::INHERITS_LIMIT)
				.enumerate()
			{
				if idx == 0 { "*Inherited in:* " } "`" (_R(descendant)) "`"
			} sep { ", " }
			match descendants.count() {
				0 => {}
				remaining => { " (+" (remaining) " modules)" }
			}
			if let Some(help) = &model.docstring {
				match help.to_string() {
					empty if empty.is_empty() => {}
					other => {
						"  \n" (other)
					}
				}
			}
		}
	}
	pub fn template_references(&self, name: &str, include_definition: bool) -> anyhow::Result<Option<Vec<Location>>> {
		let name = some!(_G(name));
		let template = some!(self.templates.get(&name));
		let definition_location = if include_definition {
			template.value().location.clone().map(Location::from)
		} else {
			None
		};
		let descendant_locations = (template.value().descendants)
			.iter()
			.flat_map(|tpl| tpl.location.clone().map(Location::from));
		let mut locations = definition_location
			.into_iter()
			.chain(descendant_locations)
			.collect::<Vec<_>>();

		if let Some(component) = self.components.by_template.get(&name)
			&& let Some(component) = self.components.get(component.value())
			&& let Some(ref location) = component.location
		{
			locations.push(location.clone().into());
			let last = locations.swap_remove(0);
			locations.push(last);
		}
		Ok(Some(locations))
	}
	pub fn method_references(&self, prop: &str, model: &str) -> anyhow::Result<Option<Vec<Location>>> {
		let model_key = _I(model);
		let entry = some!(self.models.populate_properties(model_key.into(), None));
		let prop = some!(_G(prop));
		let method = some!(some!(entry.methods.as_ref()).get(&prop));
		Ok(Some(
			method.locations.iter().map(|loc| loc.deref().clone().into()).collect(),
		))
	}
	pub fn hover_record(&self, xml_id: &str, range: Option<Range>) -> anyhow::Result<Option<Hover>> {
		let key = some!(_G(xml_id));
		let record = some!(self.records.get(&key));
		let model = match record.model.as_ref() {
			Some(model) => _R(*model),
			None => "<unknown>",
		};
		let value = format!("<record id=\"{xml_id}\" model=\"{model}\"/>");
		Ok(Some(Hover {
			contents: HoverContents::Scalar(MarkedString::LanguageString(LanguageString {
				language: "xml".to_owned(),
				value,
			})),
			range,
		}))
	}
	fn find_prop_recursive(&self, component: &Symbol<Component>, prop: &Symbol<Prop>) -> Option<PropDescriptor> {
		let component = self.components.get(component)?;
		if let Some(prop) = component.props.get(prop) {
			return Some(prop.clone());
		}
		for ancestor in &component.ancestors {
			if let Some(prop) = self.find_prop_recursive(ancestor, prop) {
				return Some(prop);
			}
		}
		None
	}
	pub fn jump_def_component_prop(&self, component: &str, prop: &str) -> anyhow::Result<Option<Location>> {
		let component = some!(_G(component));
		let prop = some!(_G(prop));
		let prop = some!(self.find_prop_recursive(&component.into(), &prop.into()));
		Ok(Some(prop.location.into()))
	}
	pub fn jump_def_template_name(&self, name: &str) -> anyhow::Result<Option<Location>> {
		let name = some!(_G(name));
		let entry = some!(self.templates.get(&name));
		let location = some!(&entry.value().location);
		Ok(Some(location.clone().into()))
	}
	pub fn jump_def_widget(&self, widget: &str) -> anyhow::Result<Option<Location>> {
		let field = some!(self.widgets.get(widget.as_bytes()));
		Ok(Some(field.value().clone().into()))
	}
	pub fn hover_template(&self, name: &str, range: Option<Range>) -> Option<Hover> {
		let key = _G(name)?;
		let template = self.templates.get(&key)?;
		let module = template
			.location
			.as_ref()
			.and_then(|loc| self.find_module_of(&loc.path.to_path()));
		let value = fomat!(
			"```xml\n"
			"<t t-name=\"" (name) "\"/>\n"
			"```"
			if let Some(module) = module {
				"\n*Defined in:* `" (_R(module)) "`"
			}
		);
		Some(Hover {
			contents: HoverContents::Scalar(MarkedString::String(value)),
			range,
		})
	}
	#[instrument(skip_all, fields(property, model))]
	pub fn jump_def_property_name(&self, property: &str, model: &str) -> anyhow::Result<Option<Location>> {
		let model_key = _I(model);
		let entry = some!(self.models.populate_properties(model_key.into(), None));
		let prop = some!(_G(property));
		if let Some(ref fields) = entry.fields
			&& let Some(field) = fields.get(&prop)
		{
			Ok(Some(field.location.deref().clone().into()))
		} else if let Some(ref methods) = entry.methods
			&& let Some(method) = methods.get(&prop)
		{
			Ok(Some(some!(method.locations.first()).deref().clone().into()))
		} else if let Some(ref class_attributes) = entry.class_attributes
			&& let Some(location) = class_attributes.get(&prop)
		{
			Ok(Some(location.deref().clone().into()))
		} else {
			warn!(
				has_fields = entry.fields.is_some(),
				has_methods = entry.methods.is_some(),
				has_class_attributes = entry.class_attributes.is_some(),
				"{model}::{property} is not a field, method or class attribute"
			);
			Ok(None)
		}
	}
	pub fn jump_def_action_tag(&self, tag: &str) -> anyhow::Result<Option<Location>> {
		let field = some!(self.actions.get(tag.as_bytes()));
		Ok(Some(field.value().clone().into()))
	}
	pub fn jump_def_config_parameter(&self, key: &str) -> anyhow::Result<Option<Location>> {
		let locations = some!(self.config_parameters.get(key.as_bytes()));
		Ok(locations.value().first().map(|loc| loc.clone().into()))
	}
	pub fn config_parameter_references(&self, key: &str) -> anyhow::Result<Option<Vec<Location>>> {
		let locations = some!(self.config_parameters.get(key.as_bytes()));
		Ok(Some(locations.value().iter().map(|loc| loc.clone().into()).collect()))
	}
	pub fn hover_config_parameter(&self, key: &str, range: Option<Range>) -> anyhow::Result<Option<Hover>> {
		let locations = some!(self.config_parameters.get(key.as_bytes()));
		let module = (locations.value().first()).and_then(|loc| self.find_module_of(&loc.path.to_path()));
		let value = fomat!(
			"```\n"
			"(ir.config_parameter) " (key) "\n"
			"```"
			if let Some(module) = module {
				"\n*Defined in:* `" (_R(module)) "`"
			}
		);
		Ok(Some(Hover {
			contents: HoverContents::Scalar(MarkedString::String(value)),
			range,
		}))
	}
	#[instrument(level = "trace", skip(self), ret)]
	pub fn hover_model(
		&self,
		model_str_key: &str,
		range: Option<Range>,
		definition: bool,
		identifier: Option<&str>,
	) -> anyhow::Result<Option<Hover>> {
		let model_key = some!(_G(model_str_key));
		let model = some!(self.models.get(&model_key));
		Ok(Some(Hover {
			range,
			contents: HoverContents::Markup(MarkupContent {
				kind: MarkupKind::Markdown,
				value: self.model_docstring(&model, definition.then_some(model_str_key), identifier),
			}),
		}))
	}
	pub fn jump_def_declaration(&self, module: &str, name: &str) -> Option<Location> {
		(self.jump_def_symbol(module, name)).or_else(|| self.jump_def_module(&format!("{module}.{name}")))
	}
	pub fn jump_def_module(&self, module: &str) -> Option<Location> {
		let path = self.resolve_py_module(module)?;
		Some(Location {
			uri: Uri::from_file_path(&path)?,
			range: Range::default(),
		})
	}
	pub fn jump_def_member(&self, class: &ReifiedClass, name: &str) -> Option<Location> {
		let (module, declaration) = declaring_member(self.stubs.get()?, class, name)?;
		let path = self.resolve_py_module(&module)?;
		let source = test_utils::fs::read_to_string(&path).ok()?;
		let declared: Position = rope_conv(ByteOffset(declaration.start), Rope::from_str(&source).slice(..));
		Some(Location {
			uri: Uri::from_file_path(&path)?,
			range: Range::new(declared, declared),
		})
	}
	fn jump_def_symbol(&self, module: &str, name: &str) -> Option<Location> {
		let path = self.resolve_py_module(module)?;
		let source = test_utils::fs::read_to_string(&path).ok()?;
		let uri = Uri::from_file_path(&path)?;
		let interpreter = self.stubs.get()?.interpreter();
		let parsed = StubModule::parse(&Guards {
			source: &source,
			version: Some(interpreter.version),
			platform: Some(&interpreter.platform),
		})?;
		let declaration = parsed.symbols.get(name)?.range();
		let declared: Position = rope_conv(ByteOffset(declaration.start), Rope::from_str(&source).slice(..));
		Some(Location {
			uri,
			range: Range::new(declared, declared),
		})
	}
	pub fn jump_def_model(&self, model: &str) -> anyhow::Result<Option<Location>> {
		let model = some!(_G(model));
		if let Some(model) = self.models.get(&model)
			&& let Some(ModelLocation(ref base, _)) = model.base
		{
			return Ok(Some(base.clone().into()));
		}

		Ok(None)
	}
	/// - `uri`: the currently editing file's URL, used to determine the correct module if `cursor_value` is unscoped (i.e. contains no `.`)
	pub fn jump_def_xml_id(&self, cursor_value: &str, uri: &Uri) -> anyhow::Result<Option<Location>> {
		let mut value = Cow::from(cursor_value);
		let path = some!(uri.to_file_path());
		if !value.contains('.') {
			'unscoped: {
				if let Some(module) = self.find_module_of(&path) {
					value = format!("{}.{value}", _R(module)).into();
					break 'unscoped;
				}
				debug!(
					"Could not find a reference for {} in {}: could not infer module",
					cursor_value,
					uri.path().as_str()
				);
				return Ok(None);
			}
		}
		let record_id = some!(_G(value));
		Ok((self.records.get(&record_id)).map(|record| record.location.clone().into()))
	}
	pub fn complete_action_tag(
		&self,
		range: ByteRange,
		rope: RopeSlice<'_>,
		items: &mut MaxVec<CompletionItem>,
	) -> anyhow::Result<()> {
		let range = rope_conv(range, rope);
		let completions = self.actions.iter().flat_map(|tag| {
			let tag = tag.key().to_string();
			Some(CompletionItem {
				text_edit: Some(CompletionTextEdit::Edit(TextEdit {
					range,
					new_text: tag.clone(),
				})),
				label: tag,
				kind: Some(CompletionItemKind::ENUM),
				..Default::default()
			})
		});
		items.extend(completions);
		Ok(())
	}
	pub fn complete_config_parameter(
		&self,
		needle: &str,
		range: ByteRange,
		rope: RopeSlice<'_>,
		items: &mut MaxVec<CompletionItem>,
	) -> anyhow::Result<()> {
		let range = rope_conv(range, rope);
		let mut keys = (self.config_parameters.iter())
			.filter(|entry| entry.key().starts_with(needle))
			.map(|entry| entry.key().to_string())
			.collect::<Vec<_>>();
		keys.sort();
		items.extend(keys.into_iter().map(|key| CompletionItem {
			text_edit: Some(CompletionTextEdit::Edit(TextEdit {
				range,
				new_text: key.clone(),
			})),
			label: key,
			kind: Some(CompletionItemKind::CONSTANT),
			..Default::default()
		}));
		Ok(())
	}
	pub fn hover_component(&self, name: &str, range: Option<Range>) -> Option<Hover> {
		let key = _G(name)?;
		let component = self.components.get(&key)?;
		let module = component
			.location
			.as_ref()
			.and_then(|loc| self.find_module_of(&loc.path.to_path()));
		let value = fomat!(
			"```js\n"
			"(component) class " (name) "\n"
			"```"
			if let Some(module) = module {
				"\n*Defined in:* `" (_R(module)) "`"
			}
		);
		Some(Hover {
			contents: HoverContents::Scalar(MarkedString::String(value)),
			range,
		})
	}
	pub fn complete_widget(
		&self,
		range: ByteRange,
		rope: RopeSlice<'_>,
		items: &mut MaxVec<CompletionItem>,
	) -> anyhow::Result<()> {
		let range = rope_conv(range, rope);
		let completions = self.widgets.iter().flat_map(|widget| {
			let widget = widget.key().to_string();
			Some(CompletionItem {
				text_edit: Some(CompletionTextEdit::Edit(TextEdit {
					range,
					new_text: widget.clone(),
				})),
				label: widget,
				kind: Some(CompletionItemKind::ENUM),
				..Default::default()
			})
		});
		items.extend(completions);
		Ok(())
	}
	pub fn code_action_for_model(&self, model: &str, path: &Path) -> anyhow::Result<Option<CodeActionResponse>> {
		some!(_G(model));
		let mut out = vec![CodeActionOrCommand::Command(Command {
			title: "Jump to view definitions".to_string(),
			command: "jump_view".to_string(),
			arguments: Some(vec![Value::String(model.to_string())]),
		})];
		if let Some(module) = self.find_module_of(path) {
			out.push(CodeActionOrCommand::Command(Command {
				title: "Jump to view definition in this module".to_string(),
				command: "jump_view".to_string(),
				arguments: Some(vec![
					Value::String(model.to_string()),
					Value::String(_R(module).to_string()),
				]),
			}));
		}
		Ok(Some(out))
	}
}

fn input_edits(old_rope: Rope, deltas: &[TextDocumentContentChangeEvent]) -> anyhow::Result<Vec<InputEdit>> {
	let mut replayed = old_rope;
	let mut edits = Vec::with_capacity(deltas.len());
	for change in deltas {
		let range = ok!(change.range, "delta without range");
		let chars: CharRange = rope_conv(range, replayed.slice(..));
		let start = replayed.char_to_byte_idx(chars.start.0);
		let old_end = replayed.char_to_byte_idx(chars.end.0);
		let start_position = point_at_byte(replayed.slice(..), start);
		let old_end_position = point_at_byte(replayed.slice(..), old_end);
		replayed.remove(chars.erase());
		replayed.insert(chars.start.0, &change.text);
		let new_end = start + change.text.len();
		edits.push(InputEdit {
			start_byte: start,
			old_end_byte: old_end,
			new_end_byte: new_end,
			start_position,
			old_end_position,
			new_end_position: point_at_byte(replayed.slice(..), new_end),
		});
	}
	Ok(edits)
}

fn point_at_byte(rope: RopeSlice<'_>, byte: usize) -> Point {
	let row = rope.byte_to_line_idx(byte, LINE_TYPE);
	Point {
		row,
		column: byte - rope.line_to_byte_idx(row, LINE_TYPE),
	}
}

#[cfg(test)]
mod tests;

fn overload_docstring(
	kind: &str,
	overloads: Vec<StubSignature>,
	head: impl FnOnce(&StubSignature) -> String,
) -> Option<String> {
	let shadowed = overloads.len().saturating_sub(1);
	let signature = overloads.into_iter().next()?;
	let declaration = match shadowed {
		0 => head(&signature),
		1 => format!("{}\n+1 overload", head(&signature)),
		shadowed => format!("{}\n+{shadowed} overloads", head(&signature)),
	};
	Some(declaration_docstring(
		kind,
		&declaration,
		signature.docstring.as_deref(),
	))
}

pub(crate) fn variable_hover(name: Option<&str>, type_fragment: &str, range: Option<Range>) -> Hover {
	let value = fomat! {
		"```python\n"
		if let Some(name) = name { "(variable) " (name) ": " } (type_fragment)
		"\n```"
	};
	markdown_hover(value, range)
}

fn markdown_hover(value: String, range: Option<Range>) -> Hover {
	Hover {
		range,
		contents: HoverContents::Markup(MarkupContent {
			kind: MarkupKind::Markdown,
			value,
		}),
	}
}

fn declaration_docstring(kind: &str, declaration: &str, docstring: Option<&str>) -> String {
	fomat! {
		"```python\n(" (kind) ") " (declaration) "\n```\n"
		if let Some(help) = docstring { (help) }
	}
}
