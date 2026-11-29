//! One-shot commands.

use std::path::{Path, PathBuf};
use std::{env::current_dir, io::stdout, process::exit, sync::Arc};

use anyhow::Context;
use globwalk::FileType;
use odoo_lsp::backend::{BackendInner, Damage, Text, Workspace};
use odoo_lsp::config::{CompletionsConfig, Config, ModuleConfig, ReferencesConfig, SymbolsConfig};
use odoo_lsp::index::{_I, _R, Index};
use odoo_lsp::lint::{Deny, Level, Ruleset, Strictness};
use odoo_lsp::utils::strict_canonicalize;
use odoo_lsp::{GITVER, NAME, VERSION, errloc, format_loc, loc, ok};
use ropey::Rope;
use serde_json::Value;
use tower_lsp_server::ls_types::{NumberOrString, Uri};
use tracing::{debug, warn};

mod tsconfig;
#[cfg(feature = "tui")]
mod tui;

#[derive(Default)]
pub struct Args<'a> {
	pub addons_path: Vec<&'a str>,
	pub output: Option<&'a str>,
	pub threads: Option<usize>,
	pub log_format: LogFormat,
	pub command: Command<'a>,
}

impl Args<'_> {
	pub fn logs_to_stderr(&self) -> bool {
		match self.command {
			Command::Lint {
				report: Report::Tui, ..
			} => false,
			Command::Lint {
				report: Report::Text, ..
			}
			| Command::Run
			| Command::Init { .. }
			| Command::TsConfig
			| Command::SelfUpdate { .. } => true,
		}
	}
}

#[derive(Default)]
pub enum Command<'a> {
	#[default]
	Run,
	Init {
		tsconfig: bool,
	},
	TsConfig,
	SelfUpdate {
		nightly: bool,
	},
	Lint {
		strictness: Strictness,
		targets: Vec<&'a str>,
		report: Report,
	},
}

#[derive(Clone, Copy, Debug, Default)]
pub enum Report {
	#[default]
	Text,
	Tui,
}

#[derive(Default, Clone, Copy)]
pub enum LogFormat {
	#[default]
	Compact,
	Json,
}

const HELP: &str = include_str!("../contrib/usage.txt");

pub fn parse_args<'r>(mut args: &[&'r str]) -> Args<'r> {
	let mut out = Args::default();
	loop {
		match args {
			["tsconfig", rest @ ..] => {
				args = rest;
				out.command = Command::TsConfig;
			}
			["init", rest @ ..] => {
				args = rest;
				out.command = Command::Init { tsconfig: false };
			}
			["self-update", rest @ ..] => {
				args = rest;
				out.command = Command::SelfUpdate { nightly: false };
			}
			["check", rest @ ..] => {
				args = rest;
				out.command = Command::Lint {
					strictness: Strictness::default(),
					targets: vec![],
					report: Report::Text,
				};
			}
			["-h" | "--help", ..] => {
				if print_usage().is_err() {
					eprintln!("{HELP}");
				}
				exit(0);
			}
			["-v" | "--version", ..] => {
				eprintln!("{NAME} v{VERSION} git:{GITVER}");
				exit(0);
			}
			["--addons-path", path, rest @ ..] => {
				args = rest;
				out.addons_path.extend(path.split(','));
			}
			["-o" | "--out", path, rest @ ..] => {
				args = rest;
				out.output = Some(path);
			}
			["--tsconfig", rest @ ..] => {
				args = rest;
				if let Command::Init { tsconfig } = &mut out.command {
					*tsconfig = true;
				}
			}
			["--nightly", rest @ ..] => {
				args = rest;
				if let Command::SelfUpdate { nightly } = &mut out.command {
					*nightly = true;
				}
			}
			["--pedantic", rest @ ..] => {
				args = rest;
				if let Command::Lint { strictness, .. } = &mut out.command {
					strictness.ruleset = Ruleset::Pedantic;
				}
			}
			["--tui", rest @ ..] => {
				args = rest;
				if let Command::Lint { report, .. } = &mut out.command {
					*report = Report::Tui;
				}
			}
			["--deny", "warnings", rest @ ..] => {
				args = rest;
				if let Command::Lint { strictness, .. } = &mut out.command {
					strictness.deny = Deny::Warnings;
				}
			}
			["--deny", "pedantic", rest @ ..] => {
				args = rest;
				if let Command::Lint { strictness, .. } = &mut out.command {
					strictness.ruleset = Ruleset::Pedantic;
					strictness.deny = Deny::Pedantic;
				}
			}
			["-j" | "--threads", threads, rest @ ..] => {
				args = rest;
				match threads.parse::<usize>() {
					Ok(0) => {
						eprintln!("Invalid thread count specified, ignoring.");
					}
					Ok(threads) => out.threads = Some(threads),
					Err(err) => {
						eprintln!("Cannot parse threads: {err}");
						exit(1);
					}
				}
			}
			["--log-format", "json", rest @ ..] => {
				args = rest;
				out.log_format = LogFormat::Json;
			}
			[] => break,
			[target, rest @ ..] if !target.starts_with('-') => match &mut out.command {
				Command::Lint { targets, .. } => {
					args = rest;
					targets.push(target);
				}
				Command::Run | Command::Init { .. } | Command::TsConfig | Command::SelfUpdate { .. } => {
					exit_with_usage()
				}
			},
			_ => exit_with_usage(),
		}
	}

	out
}

fn exit_with_usage() -> ! {
	if print_usage().is_err() {
		eprintln!("{HELP}");
	}
	exit(1);
}

fn print_usage() -> anyhow::Result<()> {
	use std::io::Write;
	use std::process::{Command, Stdio};

	const MANPAGE: &str = include_str!("../contrib/debian/usr/share/man/man1/odoo-lsp.1");

	let mut man = Command::new("man").args(["-l", "-"]).stdin(Stdio::piped()).spawn()?;
	{
		let mut stdin = ok!(man.stdin.take(), "failed to open man stdin");
		stdin.write_all(MANPAGE.as_bytes())?;
	}
	man.wait()?;

	Ok(())
}

/// Returns true if a CLI handler has been invoked.
pub async fn run(args: Args<'_>) -> bool {
	match args.command {
		Command::Run => return false,
		Command::TsConfig => {
			_ = tsconfig(&args.addons_path, args.output)
				.await
				.inspect_err(|err| eprintln!("{} tsconfig failed: {err}", loc!()));
		}
		Command::Init { tsconfig } => {
			_ = init(&args.addons_path, args.output).inspect_err(|err| eprintln!("{} init failed: {err}", loc!()));
			if tsconfig {
				_ = self::tsconfig(&args.addons_path, None)
					.await
					.inspect_err(|err| eprintln!("{} tsconfig failed: {err}", loc!()));
			}
		}
		#[cfg(feature = "self-update")]
		Command::SelfUpdate { nightly } => {
			_ = tokio::task::spawn_blocking(move || self_update(nightly))
				.await
				.unwrap()
				.inspect_err(|err| eprintln!("{} self-update failed: {err}", loc!()));
		}
		#[cfg(not(feature = "self-update"))]
		Command::SelfUpdate { .. } => {
			eprintln!("This build of odoo-lsp has not been compiled with self-update support!");
			exit(1);
		}
		Command::Lint {
			strictness,
			targets,
			report,
		} => match report_findings(report, &args.addons_path, &targets, strictness).await {
			Ok(0) => exit(0),
			Ok(_) => exit(1),
			Err(err) => {
				eprintln!("{} check failed: {err}", loc!());
				exit(2);
			}
		},
	}
	true
}

async fn report_findings(
	report: Report,
	addons_path: &[&str],
	targets: &[&str],
	strictness: Strictness,
) -> anyhow::Result<usize> {
	match report {
		Report::Text => {
			let mut findings = vec![];
			lint_findings(addons_path, targets, strictness, |progress| match progress {
				Progress::Collected { .. } => {}
				Progress::Linted(linted) => findings.extend(linted),
			})
			.await?;
			findings.sort_by(|lhs, rhs| (&lhs.path, lhs.line, lhs.column).cmp(&(&rhs.path, rhs.line, rhs.column)));
			for finding in &findings {
				println!("{finding}");
			}
			Ok(denied_count(&findings, strictness.deny))
		}
		#[cfg(feature = "tui")]
		Report::Tui => browse_findings(addons_path, targets, strictness).await,
		#[cfg(not(feature = "tui"))]
		Report::Tui => anyhow::bail!("this build of odoo-lsp has not been compiled with tui support"),
	}
}

#[cfg(feature = "tui")]
async fn browse_findings(addons_path: &[&str], targets: &[&str], strictness: Strictness) -> anyhow::Result<usize> {
	use std::io::IsTerminal;
	if !stdout().is_terminal() {
		anyhow::bail!("--tui needs a terminal on stdout");
	}
	let (event_sender, event_receiver) = std::sync::mpsc::channel();
	let (rescan_sender, rescan_receiver) = tokio::sync::mpsc::unbounded_channel();
	let browser =
		tokio::task::spawn_blocking(move || tui::run_findings_browser(event_receiver, rescan_sender, strictness.deny));
	let addons_path = addons_path.iter().map(ToString::to_string).collect::<Vec<_>>();
	let targets = targets.iter().map(ToString::to_string).collect::<Vec<_>>();
	tokio::spawn(async move {
		let addons_path = addons_path.iter().map(String::as_str).collect::<Vec<_>>();
		let targets = targets.iter().map(String::as_str).collect::<Vec<_>>();
		scan_on_request(&addons_path, &targets, strictness, event_sender, rescan_receiver).await;
	});
	browser.await?
}

#[cfg(feature = "tui")]
async fn scan_on_request(
	addons_path: &[&str],
	targets: &[&str],
	strictness: Strictness,
	events: std::sync::mpsc::Sender<tui::ScanEvent>,
	mut rescans: tokio::sync::mpsc::UnboundedReceiver<()>,
) {
	use tui::ScanEvent;
	'scans: loop {
		let scan = lint_findings(addons_path, targets, strictness, |progress| {
			_ = events.send(ScanEvent::Progress(progress));
		});
		let outcome = tokio::select! {
			outcome = scan => outcome,
			rescan = rescans.recv() => match rescan {
				Some(()) => continue 'scans,
				None => return,
			},
		};
		let event = match outcome {
			Ok(()) => ScanEvent::Finished,
			Err(err) => ScanEvent::Failed(err),
		};
		if events.send(event).is_err() {
			return;
		}
		match rescans.recv().await {
			Some(()) => continue,
			None => return,
		}
	}
}

pub enum Progress {
	Collected {
		#[cfg_attr(not(feature = "tui"), allow(dead_code))]
		files: usize,
	},
	Linted(Vec<Finding>),
}

pub struct Finding {
	pub path: PathBuf,
	#[cfg_attr(not(feature = "tui"), allow(dead_code))]
	pub module: Option<String>,
	pub line: u32,
	pub column: u32,
	pub level: Level,
	pub code: String,
	pub message: String,
}

impl std::fmt::Display for Finding {
	fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
		let Finding {
			path,
			line,
			column,
			level,
			code,
			message,
			..
		} = self;
		write!(f, "{}:{line}:{column}: {level}[{code}]: {message}", path.display())
	}
}

fn denied_count(findings: &[Finding], deny: Deny) -> usize {
	findings
		.iter()
		.filter(|finding| deny.denies_level(finding.level))
		.count()
}

async fn lint_findings(
	addons_path: &[&str],
	targets: &[&str],
	strictness: Strictness,
	mut on_progress: impl FnMut(Progress),
) -> anyhow::Result<()> {
	let backend = BackendInner::default();
	backend.load_config_file(&current_dir()?);
	for root in addons_path {
		let root = strict_canonicalize(root).with_context(|| format_loc!("{} could not be canonicalized", root))?;
		backend.workspaces.insert(root, Workspace::default());
	}
	backend.ensure_nonoverlapping_roots();
	let roots = backend
		.workspaces
		.iter()
		.map(|root| root.key().to_owned())
		.collect::<Vec<_>>();
	if roots.is_empty() {
		anyhow::bail!("no addons to index: pass --addons-path, or run where a .odoo_lsp lists module roots");
	}
	for root in &roots {
		backend.index.add_root(root, None).await?;
	}
	backend.index.index_importable_names();

	let files = python_files(targets)?;
	on_progress(Progress::Collected { files: files.len() });
	for path in &files {
		on_progress(Progress::Linted(lint_file(&backend, path, strictness).await?));
		tokio::task::yield_now().await;
	}
	Ok(())
}

fn python_files(targets: &[&str]) -> anyhow::Result<Vec<PathBuf>> {
	let targets = if targets.is_empty() { &["."][..] } else { targets };
	let mut files = vec![];
	for target in targets {
		let target =
			strict_canonicalize(target).with_context(|| format_loc!("{} could not be canonicalized", target))?;
		if target.is_file() {
			files.push(target);
			continue;
		}
		for file in globwalk::GlobWalkerBuilder::from_patterns(&target, &["**/*.py", "!.*/"]).build()? {
			files.push(file?.into_path());
		}
	}
	Ok(files)
}

async fn lint_file(backend: &BackendInner, path: &Path, strictness: Strictness) -> anyhow::Result<Vec<Finding>> {
	let configured = backend.editor_strictness(path).ruleset;
	let strictness = Strictness {
		ruleset: strictness.ruleset.merge(configured),
		..strictness
	};
	let contents = std::fs::read_to_string(path)?;
	let rope = Rope::from_str(&contents);
	let uri = ok!(Uri::from_file_path(path), "{} has no file URI", path.display());
	backend.index.load_modules_for_document(path).await;
	backend.on_change_python(&Text::Full(contents), &uri, rope.slice(..), None)?;

	let mut diagnostics = vec![];
	let path_text = ok!(path.to_str(), "{} is not UTF-8", path.display());
	backend.diagnose_python(path_text, rope.slice(..), Damage::Whole, &mut diagnostics, strictness);

	let display_path = pathdiff::diff_paths(path, current_dir()?).unwrap_or_else(|| path.to_path_buf());
	let module = backend.index.find_module_of(path).map(|module| _R(module).to_string());
	let findings = diagnostics.into_iter().filter_map(|diagnostic| {
		let level = diagnostic.severity.and_then(Level::from_severity)?;
		let code = match diagnostic.code {
			Some(NumberOrString::String(code)) => code,
			Some(NumberOrString::Number(code)) => code.to_string(),
			None => String::new(),
		};
		Some(Finding {
			path: display_path.clone(),
			module: module.clone(),
			line: diagnostic.range.start.line + 1,
			column: diagnostic.range.start.character + 1,
			level,
			code,
			message: diagnostic.message,
		})
	});
	Ok(findings.collect())
}

async fn confirm_yn(msg: &str) -> Option<bool> {
	use tokio::io::{AsyncBufReadExt, BufReader};
	let mut lines = BufReader::new(tokio::io::stdin()).lines();
	loop {
		eprint!("{msg} [y/N] ");
		tokio::select! {
			ans = lines.next_line() => {
				let Ok(Some(ans)) = ans else {
					return None;
				};
				match &ans.trim().to_ascii_lowercase()[..] {
					"y" | "Y" => return Some(true),
					"n" | "N" | "" => return Some(false),
					_ => {}
				}
			}
			_ = tokio::signal::ctrl_c() => {
				return None;
			}
		}
		eprint!("\x1b[A\r\x1b[K");
	}
}

async fn tsconfig(addons_path: &[&str], output: Option<&str>) -> anyhow::Result<()> {
	let output = output.unwrap_or("tsconfig.json");
	if output != "-" && Path::new(output).exists() {
		let Some(true) = confirm_yn(&format!("{output} already exists, confirm overwrite?")).await else {
			exit(1);
		};
	}

	let addons_path = addons_path
		.iter()
		.map(|path| strict_canonicalize(path).with_context(|| format_loc!("{} could not be canonicalized", path)))
		.collect::<anyhow::Result<Vec<_>>>()?;

	let index = Index::default();

	for addons in &addons_path {
		// let path = addons.to_string_lossy();
		index.add_root(addons, None).await?;
	}

	let mut ts_paths = serde_json::Map::new();
	let pwd = current_dir()?;

	let mut includes = vec![];
	let mut type_roots = vec![];

	let defines = Arc::new(tsconfig::DefineIndex::default());

	let mut outputs = tokio::task::JoinSet::new();

	for entry in &index.roots {
		let root =
			pathdiff::diff_paths(entry.key(), &pwd).ok_or_else(|| errloc!("Cannot diff {:?} to pwd", entry.key()))?;

		if entry.contains_key(&_I("base")) {
			type_roots.push(root.join("addons/web/tooling/types").to_string_lossy().into_owned());
			type_roots.push(
				root.join("addons/mail/static/src/js/tooling/types")
					.to_string_lossy()
					.into_owned(),
			);
		}

		includes.push(root.join("**/static/src").to_string_lossy().into_owned());
		for (module, entry) in entry.value().iter() {
			let module = _R(*module);
			ts_paths
				.entry(format!("@{module}/*"))
				.or_insert_with(|| Value::Array(vec![]))
				.as_array_mut()
				.unwrap()
				.push(
					root.join(format!("{}/static/src/*", entry.path))
						.to_string_lossy()
						.into_owned()
						.into(),
				);
		}
		let scripts = globwalk::glob_builder(entry.key().join("**/*.js").to_string_lossy())
			.file_type(FileType::FILE | FileType::SYMLINK)
			.follow_links(true)
			.build()?;
		for js in scripts {
			let Ok(js) = js else { continue };
			let path = js.path().to_path_buf();
			let path =
				pathdiff::diff_paths(&path, &pwd).ok_or_else(|| errloc!("Cannot diff {} to pwd", path.display()))?;
			let defines = Arc::clone(&defines);
			outputs.spawn(tsconfig::gather_defines(path, defines));
		}
	}

	while let Some(res) = outputs.join_next().await {
		match res {
			Ok(Ok(())) => {}
			Ok(Err(err)) => {
				warn!("{err}");
			}
			Err(err) => {
				debug!("join error: {err}")
			}
		}
	}

	for entry in defines.iter() {
		let location = Value::String(_R(*entry.key()).to_string());
		for define in entry.value() {
			ts_paths
				.entry(define.to_string())
				.or_insert_with(|| Value::Array(vec![]))
				.as_array_mut()
				.unwrap()
				.push(location.clone())
		}
	}

	let tsconfig = serde_json::json! {{
		"include": includes,
		"compilerOptions": {
			"target": "es2019",
			"checkJs": true,
			"allowJs": true,
			"noEmit": true,
			"typeRoots": type_roots,
			"paths": ts_paths,
		},
	}};

	if output == "-" {
		serde_json::to_writer_pretty(stdout(), &tsconfig)?;
	} else {
		let file = std::fs::OpenOptions::new()
			.write(true)
			.truncate(true)
			.create(true)
			.open(output)?;
		serde_json::to_writer_pretty(file, &tsconfig)?;
		eprintln!("TypeScript config file generated at {output}");
	}
	Ok(())
}

fn init(addons_path: &[&str], output: Option<&str>) -> anyhow::Result<()> {
	let config = Config {
		module: Some(ModuleConfig {
			roots: Some(addons_path.iter().map(ToString::to_string).collect()),
		}),
		symbols: Some(SymbolsConfig { limit: Some(80) }),
		references: Some(ReferencesConfig { limit: Some(80) }),
		completions: Some(CompletionsConfig { limit: Some(200) }),
		xml: None,
		python: None,
		lint: None,
	};
	let output = output.unwrap_or(".odoo_lsp");
	if output == "-" {
		serde_json::to_writer_pretty(stdout(), &config)?;
	} else {
		let file = std::fs::OpenOptions::new()
			.write(true)
			.truncate(true)
			.create(true)
			.open(output)?;
		serde_json::to_writer_pretty(file, &config)?;
		eprintln!("Config file generated at {output}");
	}
	Ok(())
}

#[cfg(feature = "self-update")]
fn self_update(nightly: bool) -> anyhow::Result<()> {
	use odoo_lsp::GIT_VERSION;
	use self_update::backends::github;

	const _: () = {
		if option_env!("CI").is_some() {
			assert!(!GIT_VERSION.is_empty(), "Git tag must be present when running in CI");
		}
	};

	let mut task = github::Update::configure();
	let mut task = task
		.repo_owner("Desdaemon")
		.repo_name("odoo-lsp")
		.bin_name("odoo-lsp")
		.show_download_progress(true)
		.current_version(VERSION);

	if nightly {
		let mut releases = github::ReleaseList::configure()
			.repo_owner("Desdaemon")
			.repo_name("odoo-lsp")
			.build()?
			.fetch()?
			.into_vec();
		releases.sort_unstable_by(|a, z| z.date().cmp(a.date()));
		if GIT_VERSION.starts_with("nightly") {
			releases.retain(|rel| rel.version() > GIT_VERSION);
		}
		if let Some(latest_nightly) = releases.iter().find(|rel| rel.name().starts_with("nightly")) {
			eprintln!("Latest nightly is {}", latest_nightly.version());
			task = task.release_tag(latest_nightly.version());
		} else {
			eprintln!("No nightly versions found; defaulting to stable releases.");
		}
	}

	let status = task.build()?.update()?;
	match status.is_updated() {
		true => eprintln!("Updated odoo-lsp to {}", status.version()),
		false => eprintln!("odoo-lsp is already at the latest version: {}", status.version()),
	}
	Ok(())
}

#[cfg(test)]
mod tests {
	use super::*;

	use serde_json::Value;

	#[test]
	fn parse_args_defaults() {
		let args = parse_args(&[]);
		assert!(matches!(args.command, Command::Run));
		assert!(args.addons_path.is_empty());
		assert!(args.output.is_none());
		assert!(args.threads.is_none());
		assert!(matches!(args.log_format, LogFormat::Compact));
	}

	#[test]
	fn parse_args_tsconfig() {
		let args = parse_args(&["tsconfig", "--addons-path", "a,b", "-o", "out"]);
		assert!(matches!(args.command, Command::TsConfig));
		assert_eq!(args.addons_path, vec!["a", "b"]);
		assert_eq!(args.output, Some("out"));
	}

	#[test]
	fn parse_args_init_tsconfig_threads_json() {
		let args = parse_args(&[
			"init",
			"--addons-path",
			"foo",
			"--tsconfig",
			"-j",
			"8",
			"--log-format",
			"json",
		]);
		assert!(matches!(args.command, Command::Init { tsconfig: true }));
		assert_eq!(args.addons_path, vec!["foo"]);
		assert_eq!(args.threads, Some(8));
		assert!(matches!(args.log_format, LogFormat::Json));
	}

	#[test]
	fn parse_args_check_deny_pedantic() {
		let args = parse_args(&["check", "--addons-path", "addons", "--deny", "pedantic", "addons/sale"]);
		let Command::Lint {
			strictness,
			targets,
			report: Report::Text,
		} = args.command
		else {
			panic!("check did not parse as a lint");
		};
		assert!(matches!(strictness.ruleset, Ruleset::Pedantic));
		assert!(matches!(strictness.deny, Deny::Pedantic));
		assert_eq!(targets, vec!["addons/sale"]);
		assert_eq!(args.addons_path, vec!["addons"]);
	}

	#[test]
	fn parse_args_check_tui() {
		let args = parse_args(&["check", "--tui", "--pedantic"]);
		let Command::Lint {
			report: Report::Tui,
			strictness,
			..
		} = args.command
		else {
			panic!("check --tui did not parse as a tui lint");
		};
		assert!(matches!(strictness.ruleset, Ruleset::Pedantic));
		assert!(!args.logs_to_stderr());
	}

	#[test]
	fn parse_args_self_update_nightly() {
		let args = parse_args(&["self-update", "--nightly"]);
		assert!(matches!(args.command, Command::SelfUpdate { nightly: true }));
	}

	#[test]
	fn init_writes_config() {
		let tmp = std::env::temp_dir().join("odoo_lsp_test_init.json");
		init(&["foo"], Some(tmp.to_str().unwrap())).unwrap();
		let contents = std::fs::read_to_string(&tmp).unwrap();
		std::fs::remove_file(&tmp).unwrap();

		let json: Value = serde_json::from_str(&contents).unwrap();
		assert_eq!(json["module"]["roots"].as_array().unwrap()[0].as_str().unwrap(), "foo");
	}
}
