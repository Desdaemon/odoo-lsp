use std::collections::HashMap;
use std::path::Path;
use std::path::PathBuf;
use std::process::ExitCode;
use std::sync::Mutex;
use std::sync::OnceLock;
use std::time::Duration;

use async_lsp::LanguageServer;
use async_lsp::lsp_types::*;
use futures::{StreamExt, stream::FuturesUnordered};
use odoo_lsp::prelude::*;
use pretty_assertions::{Comparison, StrComparison};
use rstest::*;
use tree_sitter::Parser;
use tree_sitter::Query;
use tree_sitter::QueryCursor;
use tree_sitter::StreamingIterator;
use ts_macros::query;

use crate::server;

use std::sync::Once;

static TRACING_INIT: Once = Once::new();

fn init_tracing() {
	TRACING_INIT.call_once(|| {
		let builder = tracing_subscriber::EnvFilter::builder();
		tracing_subscriber::fmt()
			.with_env_filter(
				builder
					.try_from_env()
					.unwrap_or_else(|_| builder.parse("warn,odoo_lsp=debug").unwrap()),
			)
			.init();
	});
}

#[rstest]
#[tokio::test(flavor = "multi_thread")]
#[timeout(Duration::from_secs(15))]
async fn fixture_test(
	#[files("fixtures/*")]
	#[dirs]
	root: PathBuf,
) -> ExitCode {
	let root = odoo_lsp::utils::strict_canonicalize(&root).unwrap();
	std::env::set_current_dir(&root).unwrap();
	let mut server = server::setup_lsp_server(Some(2));
	init_tracing();

	_ = server
		.initialize(server::initialize_params(&root))
		.await
		.expect("initialization failed");

	_ = server.notify::<notification::Initialized>(InitializedParams {});

	// <!> collect expected samples
	let mut expected = gather_assertions(&root, TestLanguages::Python);
	expected.extend(gather_assertions(&root, TestLanguages::Xml));
	expected.extend(gather_assertions(&root, TestLanguages::JavaScript));
	expected.retain(|_, expected| {
		!expected.complete.is_empty()
			|| !expected.diag.is_empty()
			|| !expected.r#type.is_empty()
			|| !expected.hover.is_empty()
			|| !expected.def.is_empty()
			|| !expected.related.is_empty()
	});

	// <!> compare and run
	for path in expected.keys() {
		open_document(&mut server, path);
	}
	for path in expected.keys() {
		settle_document(server.clone(), path).await;
	}

	let mut expected: FuturesUnordered<_> = expected
		.into_iter()
		.map(|(path, expected)| gather_expecteds(server.clone(), root.clone(), path, expected))
		.collect();

	let mut messages = vec![];
	while let Some(diffs) = expected.next().await {
		messages.extend(diffs);
	}

	_ = server.shutdown(()).await;
	_ = server.exit(());

	let message = messages.join("\n");
	let message = message.trim_ascii();
	if !message.is_empty() {
		eprintln!("tests failed:\n{message}");
		ExitCode::FAILURE
	} else {
		ExitCode::SUCCESS
	}
}

/// End-to-end check that the built-in RELAX NG (`odoo.rng`) schema fallback
/// honors the `xml.schemaCompletions` toggle.
///
/// Both fixtures request a completion at the same `<field …/>` element-name
/// position — a spot only the schema fallback (not the semantic analyzer) can
/// complete. `xml_schema` leaves the feature at its default (enabled) and must
/// offer `field`; `xml_schema_disabled` ships a `.odoo_lsp` with
/// `"xml": { "schemaCompletions": false }` and must offer nothing there.
#[rstest]
#[case::enabled("xml_schema", true)]
#[case::disabled("xml_schema_disabled", false)]
#[tokio::test(flavor = "multi_thread")]
#[timeout(Duration::from_secs(10))]
async fn xml_schema_toggle(#[case] fixture: &str, #[case] expect_schema: bool) {
	init_tracing();
	let root = PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("fixtures").join(fixture);
	let mut server = server::setup_lsp_server(Some(2));

	server
		.initialize(server::initialize_params(&root))
		.await
		.expect("initialize failed");
	_ = server.notify::<notification::Initialized>(InitializedParams {});

	let path = root.join("foo").join("data.xml");
	let uri = Url::from_file_path(&path).unwrap();
	let text = std::fs::read_to_string(&path).unwrap();
	_ = server.did_open(DidOpenTextDocumentParams {
		text_document: TextDocumentItem {
			uri: uri.clone(),
			language_id: "xml".to_string(),
			version: 1,
			text,
		},
	});

	let position = labelled_position(&path, "element_name");
	let completions = server
		.completion(CompletionParams {
			text_document_position: TextDocumentPositionParams {
				text_document: TextDocumentIdentifier { uri },
				position,
			},
			work_done_progress_params: Default::default(),
			partial_result_params: Default::default(),
			context: None,
		})
		.await
		.expect("completion request failed");

	let labels: Vec<String> = match completions {
		Some(CompletionResponse::List(list)) => list.items.iter().map(|it| it.label.clone()).collect(),
		Some(CompletionResponse::Array(items)) => items.iter().map(|it| it.label.clone()).collect(),
		None => vec![],
	};

	if expect_schema {
		assert!(
			labels.iter().any(|l| l == "field"),
			"schema enabled: expected `field` completion, got {labels:?}"
		);
	} else {
		assert!(
			labels.is_empty(),
			"schema disabled: expected no completions, got {labels:?}"
		);
	}

	_ = server.shutdown(()).await;
	_ = server.exit(());
}

#[rstest]
#[case::inserts_a_new_import("fresh.py", "from collections import defaultdict\n")]
#[case::completes_a_parameter_default("flavoured.py", "from collections import defaultdict\n")]
#[case::extends_an_existing_import("stocked.py", ", defaultdict")]
#[tokio::test(flavor = "multi_thread")]
#[timeout(Duration::from_secs(30))]
async fn completes_an_unimported_stdlib_name(#[case] file: &str, #[case] import: &str) {
	init_tracing();
	let root = PathBuf::from(env!("CARGO_MANIFEST_DIR"))
		.join("fixtures")
		.join("python_auto_import");
	let mut server = server::setup_lsp_server(Some(2));
	server
		.initialize(server::initialize_params(&root))
		.await
		.expect("initialize failed");
	_ = server.notify::<notification::Initialized>(InitializedParams {});

	let path = root.join("bakery").join("models").join(file);
	let uri = Url::from_file_path(&path).unwrap();
	_ = server.did_open(DidOpenTextDocumentParams {
		text_document: TextDocumentItem {
			uri: uri.clone(),
			language_id: "python".to_string(),
			version: 1,
			text: std::fs::read_to_string(&path).unwrap(),
		},
	});

	let completions = server
		.completion(CompletionParams {
			text_document_position: TextDocumentPositionParams {
				text_document: TextDocumentIdentifier { uri },
				position: labelled_position(&path, "cursor"),
			},
			work_done_progress_params: Default::default(),
			partial_result_params: Default::default(),
			context: None,
		})
		.await
		.expect("completion request failed");

	let items = match completions {
		Some(CompletionResponse::List(list)) => list.items,
		Some(CompletionResponse::Array(items)) => items,
		None => vec![],
	};
	let offered = items
		.iter()
		.find(|item| item.label == "defaultdict")
		.unwrap_or_else(|| {
			panic!(
				"defaultdict was not offered, got {:?}",
				items.iter().map(|item| &item.label).collect::<Vec<_>>()
			)
		});
	assert_eq!(
		offered
			.label_details
			.as_ref()
			.and_then(|details| details.description.as_deref()),
		Some("collections")
	);
	assert_eq!(offered.detail.as_deref(), Some("from collections import defaultdict"));
	assert_eq!(offered.insert_text_format, Some(InsertTextFormat::SNIPPET));
	assert!(
		matches!(offered.text_edit.as_ref(), Some(CompletionTextEdit::Edit(edit)) if edit.new_text == "defaultdict($0)"),
		"expected a call snippet, got {:?}",
		offered.text_edit
	);
	let import_at = labelled_position(&path, "import");
	let expected = TextEdit {
		range: async_lsp::lsp_types::Range::new(import_at, import_at),
		new_text: import.to_string(),
	};
	assert_eq!(offered.additional_text_edits.as_deref(), Some([expected].as_slice()));

	_ = server.shutdown(()).await;
	_ = server.exit(());
}

#[rstest]
#[case::completes_a_member("grinder.py", "chain", CompletionItemKind::CLASS)]
#[case::completes_a_submodule("sieve.py", "path", CompletionItemKind::MODULE)]
#[case::completes_a_dotted_module("scale.py", "os.path", CompletionItemKind::MODULE)]
#[tokio::test(flavor = "multi_thread")]
#[timeout(Duration::from_secs(30))]
async fn completes_a_name_inside_an_import(#[case] file: &str, #[case] label: &str, #[case] kind: CompletionItemKind) {
	init_tracing();
	let root = PathBuf::from(env!("CARGO_MANIFEST_DIR"))
		.join("fixtures")
		.join("python_auto_import");
	let mut server = server::setup_lsp_server(Some(2));
	server
		.initialize(server::initialize_params(&root))
		.await
		.expect("initialize failed");
	_ = server.notify::<notification::Initialized>(InitializedParams {});

	let path = root.join("bakery").join("models").join(file);
	let uri = Url::from_file_path(&path).unwrap();
	_ = server.did_open(DidOpenTextDocumentParams {
		text_document: TextDocumentItem {
			uri: uri.clone(),
			language_id: "python".to_string(),
			version: 1,
			text: std::fs::read_to_string(&path).unwrap(),
		},
	});

	let completions = server
		.completion(CompletionParams {
			text_document_position: TextDocumentPositionParams {
				text_document: TextDocumentIdentifier { uri },
				position: labelled_position(&path, "cursor"),
			},
			work_done_progress_params: Default::default(),
			partial_result_params: Default::default(),
			context: None,
		})
		.await
		.expect("completion request failed");

	let items = match completions {
		Some(CompletionResponse::List(list)) => list.items,
		Some(CompletionResponse::Array(items)) => items,
		None => vec![],
	};
	let offered = items.iter().filter(|item| item.label == label).collect::<Vec<_>>();
	assert_eq!(
		offered.len(),
		1,
		"expected one {label}, got {:?}",
		items.iter().map(|item| &item.label).collect::<Vec<_>>()
	);
	let offered = offered[0];
	assert_eq!(offered.kind, Some(kind));
	assert_eq!(offered.additional_text_edits, None);
	assert_eq!(offered.insert_text_format, None);
	assert!(
		matches!(offered.text_edit.as_ref(), Some(CompletionTextEdit::Edit(edit)) if edit.new_text == label),
		"expected a plain name, got {:?}",
		offered.text_edit
	);

	_ = server.shutdown(()).await;
	_ = server.exit(());
}

#[rstest]
#[tokio::test(flavor = "multi_thread")]
#[timeout(Duration::from_secs(30))]
async fn keeps_an_existing_module_import() {
	init_tracing();
	let root = PathBuf::from(env!("CARGO_MANIFEST_DIR"))
		.join("fixtures")
		.join("python_auto_import");
	let mut server = server::setup_lsp_server(Some(2));
	server
		.initialize(server::initialize_params(&root))
		.await
		.expect("initialize failed");
	_ = server.notify::<notification::Initialized>(InitializedParams {});

	let path = root.join("bakery").join("models").join("pot.py");
	let uri = Url::from_file_path(&path).unwrap();
	_ = server.did_open(DidOpenTextDocumentParams {
		text_document: TextDocumentItem {
			uri: uri.clone(),
			language_id: "python".to_string(),
			version: 1,
			text: std::fs::read_to_string(&path).unwrap(),
		},
	});

	let completions = server
		.completion(CompletionParams {
			text_document_position: TextDocumentPositionParams {
				text_document: TextDocumentIdentifier { uri },
				position: labelled_position(&path, "cursor"),
			},
			work_done_progress_params: Default::default(),
			partial_result_params: Default::default(),
			context: None,
		})
		.await
		.expect("completion request failed");

	let items = match completions {
		Some(CompletionResponse::List(list)) => list.items,
		Some(CompletionResponse::Array(items)) => items,
		None => vec![],
	};
	let offered = items
		.iter()
		.find(|item| item.label == "TYPE_CHECKING")
		.unwrap_or_else(|| {
			panic!(
				"TYPE_CHECKING was not offered, got {:?}",
				items.iter().map(|item| &item.label).collect::<Vec<_>>()
			)
		});
	assert_eq!(offered.detail.as_deref(), Some("typing"));
	assert_eq!(offered.additional_text_edits, None);

	_ = server.shutdown(()).await;
	_ = server.exit(());
}

#[rstest]
#[tokio::test(flavor = "multi_thread")]
#[timeout(Duration::from_secs(30))]
async fn completes_a_module_member_after_typing_the_dot() {
	init_tracing();
	let root = PathBuf::from(env!("CARGO_MANIFEST_DIR"))
		.join("fixtures")
		.join("python_auto_import");
	let mut server = server::setup_lsp_server(Some(2));
	server
		.initialize(server::initialize_params(&root))
		.await
		.expect("initialize failed");
	_ = server.notify::<notification::Initialized>(InitializedParams {});

	let path = root.join("bakery").join("models").join("boiler.py");
	let uri = Url::from_file_path(&path).unwrap();
	let typed = std::fs::read_to_string(&path).unwrap();
	_ = server.did_open(DidOpenTextDocumentParams {
		text_document: TextDocumentItem {
			uri: uri.clone(),
			language_id: "python".to_string(),
			version: 1,
			text: typed.replacen("        if typing.\n", "", 1),
		},
	});
	let cursor = labelled_position(&path, "cursor");
	for (step, letter) in "        if typing.\n".char_indices() {
		_ = server.did_change(DidChangeTextDocumentParams {
			text_document: VersionedTextDocumentIdentifier {
				uri: uri.clone(),
				version: step as i32 + 2,
			},
			content_changes: vec![TextDocumentContentChangeEvent {
				range: Some(async_lsp::lsp_types::Range {
					start: Position::new(cursor.line, step as u32),
					end: Position::new(cursor.line, step as u32),
				}),
				range_length: None,
				text: letter.to_string(),
			}],
		});
	}

	let completions = server
		.completion(CompletionParams {
			text_document_position: TextDocumentPositionParams {
				text_document: TextDocumentIdentifier { uri },
				position: cursor,
			},
			work_done_progress_params: Default::default(),
			partial_result_params: Default::default(),
			context: Some(CompletionContext {
				trigger_kind: CompletionTriggerKind::TRIGGER_CHARACTER,
				trigger_character: Some(".".to_string()),
			}),
		})
		.await
		.expect("completion request failed");

	let items = match completions {
		Some(CompletionResponse::List(list)) => list.items,
		Some(CompletionResponse::Array(items)) => items,
		None => vec![],
	};
	assert!(
		items.iter().any(|item| item.label == "TYPE_CHECKING"),
		"TYPE_CHECKING was not offered, got {:?}",
		items.iter().map(|item| &item.label).collect::<Vec<_>>()
	);

	_ = server.shutdown(()).await;
	_ = server.exit(());
}

#[rstest]
#[case::offers_the_module_itself("oven.py", "typing", CompletionItemKind::MODULE, "import typing")]
#[case::offers_a_member_of_the_module("timer.py", "TYPE_CHECKING", CompletionItemKind::VARIABLE, "import typing")]
#[case::offers_every_member_on_the_dot("kettle.py", "TYPE_CHECKING", CompletionItemKind::VARIABLE, "import typing")]
#[case::offers_every_member_before_another_statement(
	"boiler.py",
	"TYPE_CHECKING",
	CompletionItemKind::VARIABLE,
	"import typing"
)]
#[case::ignores_a_submodule_of_the_same_name("ramekin.py", "ABCMeta", CompletionItemKind::CLASS, "import abc")]
#[tokio::test(flavor = "multi_thread")]
#[timeout(Duration::from_secs(30))]
async fn completes_an_unimported_module(
	#[case] file: &str,
	#[case] label: &str,
	#[case] kind: CompletionItemKind,
	#[case] detail: &str,
) {
	init_tracing();
	let root = PathBuf::from(env!("CARGO_MANIFEST_DIR"))
		.join("fixtures")
		.join("python_auto_import");
	let mut server = server::setup_lsp_server(Some(2));
	server
		.initialize(server::initialize_params(&root))
		.await
		.expect("initialize failed");
	_ = server.notify::<notification::Initialized>(InitializedParams {});

	let path = root.join("bakery").join("models").join(file);
	let uri = Url::from_file_path(&path).unwrap();
	_ = server.did_open(DidOpenTextDocumentParams {
		text_document: TextDocumentItem {
			uri: uri.clone(),
			language_id: "python".to_string(),
			version: 1,
			text: std::fs::read_to_string(&path).unwrap(),
		},
	});

	let completions = server
		.completion(CompletionParams {
			text_document_position: TextDocumentPositionParams {
				text_document: TextDocumentIdentifier { uri },
				position: labelled_position(&path, "cursor"),
			},
			work_done_progress_params: Default::default(),
			partial_result_params: Default::default(),
			context: None,
		})
		.await
		.expect("completion request failed");

	let items = match completions {
		Some(CompletionResponse::List(list)) => list.items,
		Some(CompletionResponse::Array(items)) => items,
		None => vec![],
	};
	let offered = items.iter().find(|item| item.label == label).unwrap_or_else(|| {
		panic!(
			"{label} was not offered, got {:?}",
			items.iter().map(|item| &item.label).collect::<Vec<_>>()
		)
	});
	assert_eq!(offered.kind, Some(kind));
	assert_eq!(offered.detail.as_deref(), Some(detail));
	let import_at = labelled_position(&path, "import");
	let expected = TextEdit {
		range: async_lsp::lsp_types::Range::new(import_at, import_at),
		new_text: format!("{detail}\n"),
	};
	assert_eq!(offered.additional_text_edits.as_deref(), Some([expected].as_slice()));

	_ = server.shutdown(()).await;
	_ = server.exit(());
}

#[rstest]
#[case::through_a_from_import("mixer.py", "Awaitable", "collections.abc", Some("ABCMeta"))]
#[case::through_an_alias("whisk.py", "OrderedDict", "collections", None)]
#[case::through_the_head_of_a_dotted_import("tray.py", "getcwd", "os", None)]
#[tokio::test(flavor = "multi_thread")]
#[timeout(Duration::from_secs(30))]
async fn completes_a_member_of_an_imported_module(
	#[case] file: &str,
	#[case] label: &str,
	#[case] detail: &str,
	#[case] absent: Option<&str>,
) {
	init_tracing();
	let root = PathBuf::from(env!("CARGO_MANIFEST_DIR"))
		.join("fixtures")
		.join("python_auto_import");
	let mut server = server::setup_lsp_server(Some(2));
	server
		.initialize(server::initialize_params(&root))
		.await
		.expect("initialize failed");
	_ = server.notify::<notification::Initialized>(InitializedParams {});

	let path = root.join("bakery").join("models").join(file);
	let uri = Url::from_file_path(&path).unwrap();
	_ = server.did_open(DidOpenTextDocumentParams {
		text_document: TextDocumentItem {
			uri: uri.clone(),
			language_id: "python".to_string(),
			version: 1,
			text: std::fs::read_to_string(&path).unwrap(),
		},
	});

	let completions = server
		.completion(CompletionParams {
			text_document_position: TextDocumentPositionParams {
				text_document: TextDocumentIdentifier { uri },
				position: labelled_position(&path, "cursor"),
			},
			work_done_progress_params: Default::default(),
			partial_result_params: Default::default(),
			context: None,
		})
		.await
		.expect("completion request failed");

	let items = match completions {
		Some(CompletionResponse::List(list)) => list.items,
		Some(CompletionResponse::Array(items)) => items,
		None => vec![],
	};
	let labels = || items.iter().map(|item| &item.label).collect::<Vec<_>>();
	let offered = items
		.iter()
		.find(|item| item.label == label)
		.unwrap_or_else(|| panic!("{label} was not offered, got {:?}", labels()));
	assert_eq!(offered.detail.as_deref(), Some(detail));
	assert_eq!(offered.additional_text_edits, None);
	if let Some(absent) = absent {
		assert!(
			!items.iter().any(|item| item.label == absent),
			"{absent} came from the wrong module, got {:?}",
			labels()
		);
	}

	_ = server.shutdown(()).await;
	_ = server.exit(());
}

/// Full-server harness for the "deadlock when opening files" symptom.
///
/// Mimics an editor opening every source file in a project at once on a low-core
/// machine (`worker_threads = 1`, high `concurrency_level`) and immediately asking
/// each for diagnostics. If any shared lock (a `DashMap` shard guard or a `by_prefix`
/// `RwLock`) is held across an `.await` — or across the blocking module-load globwalk
/// — a worker thread wedges and the diagnostic requests never return. That is caught
/// by the per-probe `tokio::time::timeout` (a true worker-block can't be rescued by
/// the server's own `TimeoutLayer`, since a blocked thread can't poll it).
#[rstest]
#[case("basic")]
#[case("basic_xml")]
#[case("auto_install_basic")]
#[case("super_analysis")]
#[case("python_imports")]
#[tokio::test(flavor = "multi_thread", worker_threads = 1)]
#[timeout(Duration::from_secs(120))]
async fn concurrent_open_stays_responsive(#[case] fixture: &str) {
	init_tracing();
	let root = PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("fixtures").join(fixture);
	// High concurrency + a single worker thread is the worst case that matches the
	// user's report (deadlocks more often on weaker machines / lower core counts).
	let mut server = server::setup_lsp_server(Some(16));

	server
		.initialize(server::initialize_params(&root))
		.await
		.expect("initialize failed");
	_ = server.notify::<notification::Initialized>(InitializedParams {});

	let pattern = root.join("**/*.{py,xml,js}");
	let files: Vec<PathBuf> = globwalk::glob(pattern.to_string_lossy())
		.unwrap()
		.filter_map(|entry| entry.ok().map(|entry| entry.into_path()))
		.collect();
	assert!(!files.is_empty(), "fixture {fixture} has no source files");

	// Open every file at once and demand diagnostics for each, all concurrently.
	let mut probes: FuturesUnordered<_> = files
		.iter()
		.cloned()
		.map(|path| {
			let mut server = server.clone();
			async move {
				let text = std::fs::read_to_string(&path).unwrap_or_default();
				let uri = Url::from_file_path(&path).unwrap();
				let language_id = match path.extension().and_then(|ext| ext.to_str()) {
					Some("xml") => "xml",
					Some("js") => "javascript",
					_ => "python",
				}
				.to_string();
				_ = server.did_open(DidOpenTextDocumentParams {
					text_document: TextDocumentItem {
						uri: uri.clone(),
						language_id,
						version: 1,
						text,
					},
				});
				server
					.document_diagnostic(DocumentDiagnosticParams {
						text_document: TextDocumentIdentifier { uri },
						identifier: None,
						previous_result_id: None,
						work_done_progress_params: Default::default(),
						partial_result_params: Default::default(),
					})
					.await
			}
		})
		.collect();

	let mut completed = 0usize;
	loop {
		match tokio::time::timeout(Duration::from_secs(30), probes.next()).await {
			Ok(Some(res)) => {
				res.unwrap_or_else(|err| panic!("diagnostic request errored: {err:?}"));
				completed += 1;
			}
			Ok(None) => break,
			Err(_) => panic!(
				"server became unresponsive after {completed}/{} files — deadlock while opening files",
				files.len()
			),
		}
	}
	assert_eq!(completed, files.len());

	_ = server.shutdown(()).await;
	_ = server.exit(());
}

fn open_document(server: &mut async_lsp::ServerSocket, path: &Path) {
	let text = match std::fs::read_to_string(path) {
		Ok(text) => text,
		Err(err) => panic!("Failed to read {}: {err}", path.display()),
	};
	let language_id = match path.extension().unwrap().to_string_lossy().as_ref() {
		"py" => "python",
		"xml" => "xml",
		"js" => "javascript",
		unk => panic!("unknown file extension {unk}"),
	}
	.to_string();
	_ = server.did_open(DidOpenTextDocumentParams {
		text_document: TextDocumentItem {
			uri: Url::from_file_path(path).unwrap(),
			language_id,
			version: 1,
			text,
		},
	});
}

/// Every assertion below reads an index the other documents are still filling, so each open is
/// waited out before any of them is asked anything.
async fn settle_document(mut server: async_lsp::ServerSocket, path: &Path) {
	_ = server
		.hover(HoverParams {
			text_document_position_params: TextDocumentPositionParams {
				text_document: TextDocumentIdentifier {
					uri: Url::from_file_path(path).unwrap(),
				},
				position: Position::default(),
			},
			work_done_progress_params: Default::default(),
		})
		.await;
}

async fn gather_expecteds(
	mut server: async_lsp::ServerSocket,
	root: PathBuf,
	path: PathBuf,
	expected: Expected,
) -> Vec<String> {
	let mut diffs = vec![];
	let uri = Url::from_file_path(&path).unwrap();

	let diags = server
		.document_diagnostic(DocumentDiagnosticParams {
			text_document: TextDocumentIdentifier { uri: uri.clone() },
			identifier: None,
			previous_result_id: None,
			work_done_progress_params: Default::default(),
			partial_result_params: Default::default(),
		})
		.await;
	if let Ok(DocumentDiagnosticReportResult::Report(DocumentDiagnosticReport::Full(report))) = diags {
		let actual = report
			.full_document_diagnostic_report
			.items
			.iter()
			.map(|diag| (diag.range.start, diag.message.clone()))
			.collect::<Vec<_>>();
		if expected.diag[..] != actual[..] {
			diffs.push(format!(
				"[diag] {}\n{}",
				path.display(),
				Comparison::new(&expected.diag[..], &actual[..]),
			));
		}

		if !expected.related.is_empty() {
			// Group consecutive ^related assertions by their position
			// They should all point to the same line/character where an assertion exists
			let mut related_groups: Vec<(Position, Vec<String>)> = Vec::new();

			for (pos, msg) in &expected.related {
				if let Some(last_group) = related_groups.last_mut()
					&& last_group.0 == *pos
				{
					last_group.1.push(msg.clone());
					continue;
				}
				// Start a new group
				related_groups.push((*pos, vec![msg.clone()]));
			}

			for (pos, expected_msgs) in related_groups {
				// The position of ^related assertions points to the line above them
				// First check if there's a diagnostic at this position
				let diag_at_pos = report
					.full_document_diagnostic_report
					.items
					.iter()
					.find(|d| d.range.start.line == pos.line && d.range.start.character == pos.character);

				if let Some(diag) = diag_at_pos {
					let actual_related = diag
						.related_information
						.as_ref()
						.map(|r| r.iter().map(|info| info.message.clone()).collect::<Vec<_>>())
						.unwrap_or_default();

					if expected_msgs.len() != actual_related.len() {
						diffs.push(format!(
							"[related] {}:{}:{}\n\nExpected {} related entries but found {}:\n\nExpected:\n{}\n\nActual:\n{}",
							path.display(),
							pos.line + 1,
							pos.character + 1,
							expected_msgs.len(),
							actual_related.len(),
							expected_msgs
								.iter()
								.map(|m| format!("  - {}", m))
								.collect::<Vec<_>>()
								.join("\n"),
							if actual_related.is_empty() {
								"  (no related information)".to_string()
							} else {
								actual_related
									.iter()
									.map(|m| format!("  - {}", m))
									.collect::<Vec<_>>()
									.join("\n")
							}
						));
					} else {
						for expected_msg in &expected_msgs {
							if !actual_related.iter().any(|actual| actual.contains(expected_msg)) {
								diffs.push(format!(
									"[related] {}:{}:{}\n\nRelated entry mismatch:\n\nExpected to find:\n  \"{}\"\n\nBut actual related entries were:\n{}",
									path.display(),
									pos.line + 1,
									pos.character + 1,
									expected_msg,
									actual_related.iter().map(|m| format!("  - {}", m)).collect::<Vec<_>>().join("\n")
								));
							}
						}
					}
				} else {
					diffs.push(format!(
						"[related] {}:{}:{}\n\nNo diagnostic found at this position to attach related information to",
						path.display(),
						pos.line + 1,
						pos.character + 1
					));
				}
			}
		}
	} else {
		diffs.push(format!("[diag] failed to get diag: {diags:?}\n\tat {}", path.display()))
	}

	let completions: FuturesUnordered<_> = expected
		.complete
		.iter()
		.map(|(position, expected)| expected_completions(server.clone(), &path, &uri, position, expected))
		.collect();

	let gotodefs: FuturesUnordered<_> = expected
		.jumpdef
		.iter()
		.map(|position| expected_gotodefs(server.clone(), &path, &uri, position))
		.collect();

	let types: FuturesUnordered<_> = expected
		.r#type
		.iter()
		.map(|(position, expected)| expected_types(&server, &path, &uri, position, expected))
		.collect();

	let hovers: FuturesUnordered<_> = expected
		.hover
		.iter()
		.map(|(position, expected)| expected_hovers(&server, &root, &path, &uri, position, expected))
		.collect();

	let definitions: FuturesUnordered<_> = expected
		.def
		.iter()
		.map(|(position, declaration)| expected_definitions(&server, &root, &path, &uri, position, declaration))
		.collect();

	let mut items = completions //
		.chain(gotodefs)
		.chain(types)
		.chain(hovers)
		.chain(definitions);
	while let Some(diff) = items.next().await {
		diffs.push(diff);
	}

	diffs.retain(|diff| !diff.is_empty());

	diffs
}

async fn expected_definitions(
	server: &async_lsp::ServerSocket,
	root: &Path,
	path: &Path,
	uri: &Url,
	position: &Position,
	declaration: &str,
) -> String {
	let mut server = server.clone();
	let uri = uri.clone();
	let at = format!("{}:{}:{}", path.display(), position.line + 1, position.character + 1);
	if declaration.is_empty() {
		return format!("[def] {at}\n\nthe marker names no declaration, write `^def <path>:<line>:<character>`");
	}
	let definition = server
		.definition(GotoDefinitionParams {
			text_document_position_params: TextDocumentPositionParams {
				text_document: TextDocumentIdentifier { uri },
				position: *position,
			},
			work_done_progress_params: Default::default(),
			partial_result_params: Default::default(),
		})
		.await;
	let located = match definition {
		Ok(Some(GotoDefinitionResponse::Scalar(location))) => vec![location],
		Ok(Some(GotoDefinitionResponse::Array(locations))) => locations,
		Ok(Some(GotoDefinitionResponse::Link(links))) => links
			.into_iter()
			.map(|link| Location {
				uri: link.target_uri,
				range: link.target_selection_range,
			})
			.collect(),
		Ok(None) => return format!("[def] {at}\n\nExpected {declaration} but no definition was found"),
		Err(err) => return format!("[def] {at}\n\nfailed to get definition: {err:?}"),
	};
	let declared = located
		.iter()
		.map(|location| declaration_label(root, location))
		.collect::<Vec<_>>();
	if declared.iter().any(|declared| declared == declaration) {
		return String::new();
	}
	format!(
		"[def] {at}\n\nExpected {declaration} but jumped to:\n{}",
		declared
			.iter()
			.map(|declared| format!("  - {declared}"))
			.collect::<Vec<_>>()
			.join("\n")
	)
}

fn declaration_label(root: &Path, location: &Location) -> String {
	let path = location.uri.to_file_path();
	let path = path.as_deref().unwrap_or(Path::new(location.uri.path()));
	let path = match path.strip_prefix(root) {
		Ok(relative) => (relative.components())
			.map(|component| component.as_os_str().to_string_lossy())
			.collect::<Vec<_>>()
			.join("/"),
		Err(_) => path.display().to_string(),
	};
	format!(
		"{}:{}:{}",
		path,
		location.range.start.line + 1,
		location.range.start.character + 1
	)
}

async fn expected_gotodefs(mut server: async_lsp::ServerSocket, path: &Path, uri: &Url, position: &Position) -> String {
	let uri = uri.clone();
	let path = path.display();
	let definition = server
		.definition(GotoDefinitionParams {
			text_document_position_params: TextDocumentPositionParams {
				text_document: TextDocumentIdentifier { uri },
				position: *position,
			},
			work_done_progress_params: Default::default(),
			partial_result_params: Default::default(),
		})
		.await;

	if let Err(_) | Ok(None) = definition {
		return format!("[jumpdef] in {path}:{}:{}", position.line + 1, position.character + 1);
	}

	String::new()
}

async fn expected_completions(
	mut server: async_lsp::ServerSocket,
	path: &Path,
	uri: &Url,
	position: &Position,
	expected: &[String],
) -> String {
	let uri = uri.clone();
	let path = path.display();
	let completions = server
		.completion(CompletionParams {
			text_document_position: TextDocumentPositionParams {
				text_document: TextDocumentIdentifier { uri },
				position: *position,
			},
			work_done_progress_params: Default::default(),
			partial_result_params: Default::default(),
			context: None,
		})
		.await;
	if let Ok(Some(CompletionResponse::List(list))) = completions {
		let mut actual = list.items.iter().map(|comp| comp.label.to_string()).collect::<Vec<_>>();
		let mut expected_sorted = expected.to_owned();
		actual.sort();
		expected_sorted.sort();
		if expected_sorted != actual {
			format!(
				"[complete] in {path}:{}:{}\n{}",
				position.line + 1,
				position.character + 1,
				Comparison::new(expected, &actual[..]),
			)
		} else {
			String::new()
		}
	} else {
		format!(
			"[complete] failed to get completions: {completions:?}\n\tat {path}:{}:{}",
			position.line + 1,
			position.character + 1
		)
	}
}

async fn expected_hovers(
	server: &async_lsp::ServerSocket,
	root: &Path,
	path: &Path,
	uri: &Url,
	position: &Position,
	expected: &str,
) -> String {
	let mut server = server.clone();
	let uri = uri.clone();
	let at = format!("{}:{}:{}", path.display(), position.line + 1, position.character + 1);
	let hover = server
		.hover(HoverParams {
			text_document_position_params: TextDocumentPositionParams {
				text_document: TextDocumentIdentifier { uri },
				position: *position,
			},
			work_done_progress_params: Default::default(),
		})
		.await;
	let Ok(hover) = hover else {
		return format!("[hover] failed to get hover: {hover:?}\n\tat {at}");
	};
	let actual = hover.as_ref().map_or_else(|| "None".to_string(), fenced_declaration);
	let Some(id) = expected.strip_prefix("id:") else {
		if expected == actual {
			return String::new();
		}
		return format!("[hover] {at}  {}", StrComparison::new(expected, &actual));
	};
	let goldens = goldens_path(root);
	let shown = goldens.file_name().unwrap_or_default().to_string_lossy().to_string();
	if id == "PROBE" {
		if std::env::var_os("CI").is_some() {
			return format!("[hover] {at}\n\n`^hover id:PROBE` records a golden locally and must not be committed");
		}
		let id = probe_id(root, path, position);
		return match record_golden(&goldens, &id, &actual) {
			Ok(()) => format!("[hover] {at}\n\nrecorded goldens/{shown} as `{id}`, now write `^hover id:{id}`"),
			Err(err) => format!("[hover] {at}\n\ncannot record goldens/{shown}: {err}"),
		};
	}
	let Some(golden) = golden_entries(&goldens).into_iter().find(|(key, _)| key == id) else {
		return format!("[hover] {at}\n\ngoldens/{shown} has no entry `{id}`, write `^hover id:PROBE` to record one");
	};
	if golden.1 == actual {
		return String::new();
	}
	format!("[hover] {at}  {}", StrComparison::new(&golden.1, &actual))
}

fn goldens_path(root: &Path) -> PathBuf {
	let fixture = root.file_name().unwrap_or_default();
	Path::new(env!("CARGO_MANIFEST_DIR"))
		.join("goldens")
		.join(fixture)
		.with_extension("txt")
}

fn probe_id(root: &Path, path: &Path, position: &Position) -> String {
	let relative = path.strip_prefix(root).unwrap_or(path).with_extension("");
	let slug = relative.to_string_lossy().replace(['/', '\\', '.'], "-");
	format!("{slug}-{}-{}", position.line + 1, position.character + 1)
}

fn golden_entries(goldens: &Path) -> Vec<(String, String)> {
	let Ok(contents) = std::fs::read_to_string(goldens) else {
		return vec![];
	};
	let mut entries: Vec<(String, Vec<&str>)> = vec![];
	for line in contents.lines() {
		if let Some(id) = line.strip_prefix('[').and_then(|line| line.strip_suffix(']')) {
			entries.push((id.to_string(), vec![]));
			continue;
		}
		let line = line.trim();
		if let Some((_, lines)) = entries.last_mut()
			&& !line.is_empty()
		{
			lines.push(line);
		}
	}
	entries.into_iter().map(|(id, lines)| (id, lines.join(" "))).collect()
}

fn record_golden(goldens: &Path, id: &str, content: &str) -> std::io::Result<()> {
	static RECORDING: Mutex<()> = Mutex::new(());
	let _recording = RECORDING.lock().unwrap_or_else(|err| err.into_inner());
	let mut entries = golden_entries(goldens);
	match entries.iter_mut().find(|(key, _)| key == id) {
		Some((_, existing)) => content.clone_into(existing),
		None => entries.push((id.to_string(), content.to_string())),
	}
	if let Some(parent) = goldens.parent() {
		std::fs::create_dir_all(parent)?;
	}
	let rendered = (entries.iter())
		.map(|(id, content)| format!("[{id}]\n{content}\n"))
		.collect::<Vec<_>>()
		.join("\n");
	std::fs::write(goldens, rendered)
}

fn fenced_declaration(hover: &Hover) -> String {
	let markup = match &hover.contents {
		HoverContents::Markup(markup) => markup,
		HoverContents::Scalar(_) | HoverContents::Array(_) => return "None".to_string(),
	};
	let Some(fenced) = markup.value.strip_prefix("```python\n") else {
		return "None".to_string();
	};
	(fenced.split("\n```").next().unwrap_or(fenced))
		.lines()
		.map(str::trim)
		.filter(|line| !line.is_empty())
		.collect::<Vec<_>>()
		.join(" ")
}

async fn expected_types(
	server: &async_lsp::ServerSocket,
	path: &Path,
	uri: &Url,
	position: &Position,
	expected: &String,
) -> String {
	let uri = uri.clone();
	let path = path.display();
	let r#type = server
		.request::<InspectType>(TextDocumentPositionParams {
			text_document: TextDocumentIdentifier { uri: uri.clone() },
			position: *position,
		})
		.await;
	if let Ok(actual) = r#type {
		let actual = actual.as_deref().unwrap_or("None");
		if expected != actual {
			format!(
				"[type] in {path}:{}:{}  {}",
				position.line + 1,
				position.character + 1,
				StrComparison::new(expected, actual),
			)
		} else {
			String::new()
		}
	} else {
		format!(
			"[type] failed to get type: {type:?}\n\tat {path}:{}:{}",
			position.line + 1,
			position.character + 1
		)
	}
}

query! {
	PyExpected();

	((comment) @diag
	(#match? @diag "\\^diag "))

	((comment) @complete
	(#match? @complete "\\^complete "))

	((comment) @type
	(#match? @type "\\^type "))

	((comment) @hover
	(#match? @hover "\\^hover "))

	((comment) @def
	(#match? @def "\\^def"))

	((comment) @related
	(#match? @related "\\^related "))
}

fn xml_query() -> &'static Query {
	static QUERY: OnceLock<Query> = OnceLock::new();
	const XML_QUERY: &str = r#"
		((Comment) @diag
		(#match? @diag "\\^diag "))

		((Comment) @complete
		(#match? @complete "\\^complete "))

		((Comment) @type
		(#match? @type "\\^type "))

		((Comment) @def
		(#match? @def "\\^def"))
	"#;
	QUERY.get_or_init(|| Query::new(&tree_sitter_xml::LANGUAGE_XML.into(), XML_QUERY).unwrap())
}

fn js_query() -> &'static Query {
	static QUERY: OnceLock<Query> = OnceLock::new();
	const JS_QUERY: &str = r#"
		((comment) @diag
		(#match? @diag "\\^diag "))

		((comment) @complete
		(#match? @complete "\\^complete "))

		((comment) @def
		(#match? @def "\\^def"))
	"#;
	QUERY.get_or_init(|| Query::new(&tree_sitter_javascript::LANGUAGE.into(), JS_QUERY).unwrap())
}

#[derive(Default)]
struct Expected {
	diag: Vec<(Position, String)>,
	complete: Vec<(Position, Vec<String>)>,
	/// Shared with `.complete`, but only when the cursor is pointed at an identifier
	jumpdef: Vec<Position>,
	r#type: Vec<(Position, String)>,
	hover: Vec<(Position, String)>,
	def: Vec<(Position, String)>,
	related: Vec<(Position, String)>,
}

enum TestLanguages {
	Python,
	Xml,
	JavaScript,
}

impl TestLanguages {
	fn of(path: &Path) -> Self {
		match path.extension().and_then(|extension| extension.to_str()) {
			Some("py") => TestLanguages::Python,
			Some("xml") => TestLanguages::Xml,
			Some("js") => TestLanguages::JavaScript,
			other => panic!("no marker syntax for {other:?} in {}", path.display()),
		}
	}
	/// Returns the comment prefix for this language
	fn comment_prefix(&self) -> &'static str {
		match self {
			TestLanguages::Xml => "<!--",
			TestLanguages::JavaScript => "//",
			TestLanguages::Python => "#",
		}
	}

	/// Returns the comment suffix for this language (if any)
	fn comment_suffix(&self) -> Option<&'static str> {
		match self {
			TestLanguages::Xml => Some("-->"),
			_ => None,
		}
	}

	/// Extracts the content from a comment node
	fn extract_comment_content<'a>(&self, node_text: &'a str) -> &'a str {
		let text = node_text.strip_prefix(self.comment_prefix()).unwrap_or(node_text);
		if let Some(suffix) = self.comment_suffix() {
			text.strip_suffix(suffix).unwrap_or(text).trim()
		} else {
			text.trim()
		}
	}
}

enum InspectType {}
impl request::Request for InspectType {
	const METHOD: &'static str = "odoo-lsp/inspect-type";
	type Params = TextDocumentPositionParams;
	type Result = Option<String>;
}

/// Represents a parsed assertion from test files
#[derive(Debug, Clone)]
struct ParsedAssertion {
	line: u32,
	target: u32,
	character: u32,
	kind: String,
	value: String,
	is_alphanumeric: bool,
}

impl ParsedAssertion {
	fn target_position(&self) -> Position {
		Position {
			line: self.target,
			character: self.character,
		}
	}

	fn is_stacked_with(&self, other: &ParsedAssertion) -> bool {
		self.target == other.target
	}
}

fn gather_assertions(root: &Path, lang: TestLanguages) -> HashMap<PathBuf, Expected> {
	let (glob, query, language) = match lang {
		TestLanguages::Python => ("**/*.py", PyExpected::query as fn() -> _, tree_sitter_python::LANGUAGE),
		TestLanguages::Xml => ("**/*.xml", xml_query as _, tree_sitter_xml::LANGUAGE_XML),
		TestLanguages::JavaScript => ("**/*.js", js_query as _, tree_sitter_javascript::LANGUAGE),
	};

	let path = root.join(glob).to_string_lossy().into_owned();
	let mut expected = HashMap::<_, Expected>::new();

	for file in globwalk::glob(&path).unwrap() {
		let Ok(file) = file else { continue };
		let contents = std::fs::read_to_string(file.path()).unwrap();
		let rope = Rope::from_str(&contents);
		let rope = rope.slice(..);
		let expected = expected.entry(file.into_path()).or_default();
		let mut parser = Parser::new();
		parser.set_language(&language.into()).unwrap();
		let ast = parser.parse(contents.as_bytes(), None).unwrap();
		let mut cursor = QueryCursor::new();

		// First pass: collect all assertions
		let mut assertions = Vec::new();
		let mut captures = cursor.captures(query(), ast.root_node(), contents.as_bytes());
		while let Some((match_, _)) = captures.next() {
			for capture in match_.captures {
				if let Some(assertion) = parse_assertion_from_capture(capture, &contents, &lang, rope) {
					assertions.push(assertion);
				}
			}
		}

		// Sort assertions by line number to process them in order
		assertions.sort_by_key(|a| a.line);

		// Second pass: process assertions and handle consecutive related
		process_assertions(expected, assertions);
	}

	expected
}

/// Parse a single assertion from a tree-sitter capture
fn parse_assertion_from_capture(
	capture: &tree_sitter::QueryCapture,
	contents: &str,
	lang: &TestLanguages,
	rope: RopeSlice<'_>,
) -> Option<ParsedAssertion> {
	let node_text = capture.node.utf8_text(contents.as_bytes()).ok()?;

	// Find the caret position in the original node text
	let caret_pos_in_node = node_text.find('^')?;

	// Extract comment content for parsing the assertion
	let comment_content = lang.extract_comment_content(node_text);

	// Parse the assertion - find caret in the comment content
	let caret_pos_in_content = comment_content.find('^')?;
	let assertion_text = &comment_content[caret_pos_in_content..];
	let assertion_content = assertion_text.strip_prefix("^")?.trim();

	let (kind, value) = if let Some((k, v)) = assertion_content.split_once(' ') {
		(k.to_string(), v.to_string())
	} else if assertion_content == "def" {
		("def".to_string(), String::new())
	} else {
		return None; // Skip invalid assertions
	};

	// Calculate position
	let range = capture.node.range();
	let line: u32 = range.start_point.row as _;
	// The character position is where the caret appears in the original line
	let character = (range.start_point.column + caret_pos_in_node) as u32;
	let target = target_line(lang, rope, line);

	let ByteOffset(above_caret) = rope_conv(
		tower_lsp_server::ls_types::Position {
			line: target,
			character,
		},
		rope,
	);
	let is_alphanumeric = rope.get_char(above_caret).is_ok_and(char::is_alphanumeric);

	Some(ParsedAssertion {
		line,
		target,
		character,
		kind,
		value,
		is_alphanumeric,
	})
}

fn labelled_positions(path: &Path, label: &str) -> Vec<Position> {
	let lang = TestLanguages::of(path);
	let contents =
		std::fs::read_to_string(path).unwrap_or_else(|err| panic!("Failed to read {}: {err}", path.display()));
	let rope = Rope::from_str(&contents);
	let mut positions = vec![];
	for (line_index, line) in contents.lines().enumerate() {
		if !line.trim_start().starts_with(lang.comment_prefix()) {
			continue;
		}
		for (caret, _) in line.match_indices('^') {
			let marker = line[caret + 1..]
				.trim_end()
				.trim_end_matches(lang.comment_suffix().unwrap_or(""))
				.trim_end();
			if marker != label {
				continue;
			}
			let target = target_line(&lang, rope.slice(..), line_index as u32);
			let target_width = contents
				.lines()
				.nth(target as usize)
				.map_or(0, |line| line.encode_utf16().count());
			positions.push(Position {
				line: target,
				character: line[..caret].encode_utf16().count().min(target_width) as u32,
			});
		}
	}
	positions
}

#[track_caller]
fn labelled_position(path: &Path, label: &str) -> Position {
	match labelled_positions(path, label)[..] {
		[position] => position,
		ref found => panic!("expected one ^{label} in {}, found {}", path.display(), found.len()),
	}
}

fn target_line(lang: &TestLanguages, rope: RopeSlice<'_>, line: u32) -> u32 {
	let mut target = line;
	while target > 0 && starts_a_comment(lang, rope, target - 1) {
		target -= 1;
	}
	target.saturating_sub(1)
}

fn starts_a_comment(lang: &TestLanguages, rope: RopeSlice<'_>, line: u32) -> bool {
	let Some(line) = rope.get_line(line as usize, LINE_TYPE) else {
		return false;
	};
	std::borrow::Cow::from(line)
		.trim_start()
		.starts_with(lang.comment_prefix())
}

/// Process parsed assertions and populate the Expected struct
fn process_assertions(expected: &mut Expected, assertions: Vec<ParsedAssertion>) {
	let mut i = 0;
	let mut last_non_related_position: Option<Position> = None;

	while i < assertions.len() {
		let assertion = &assertions[i];
		let position = assertion.target_position();

		match assertion.kind.as_str() {
			"complete" => {
				let completions = assertion.value.split(' ').map(String::from).collect();
				expected.complete.push((position, completions));
				if assertion.is_alphanumeric {
					expected.jumpdef.push(position);
				}
				last_non_related_position = Some(position);
				i += 1;
			}
			"diag" => {
				expected.diag.push((position, assertion.value.clone()));
				last_non_related_position = Some(position);
				i += 1;
			}
			"type" => {
				expected.r#type.push((position, assertion.value.clone()));
				last_non_related_position = Some(position);
				i += 1;
			}
			"hover" => {
				expected.hover.push((position, assertion.value.clone()));
				last_non_related_position = Some(position);
				i += 1;
			}
			"def" => {
				expected.def.push((position, assertion.value.clone()));
				last_non_related_position = Some(position);
				i += 1;
			}
			"related" => {
				// For consecutive related assertions, they should all point to the same position
				// which is the position of the last non-related assertion
				if let Some(target_pos) = last_non_related_position {
					// Collect all consecutive related assertions
					let mut related_group = vec![assertion.value.clone()];
					let mut j = i + 1;

					while j < assertions.len() && assertions[j].kind == "related" {
						if assertions[j].is_stacked_with(&assertions[j - 1]) {
							related_group.push(assertions[j].value.clone());
							j += 1;
						} else {
							break;
						}
					}

					// Add all related assertions with the same target position
					for msg in related_group {
						expected.related.push((target_pos, msg));
					}

					i = j;
				} else {
					// Standalone related without a preceding assertion
					eprintln!(
						"Warning: ^related assertion at line {} without preceding assertion",
						assertion.line
					);
					expected.related.push((position, assertion.value.clone()));
					i += 1;
				}
			}
			_ => {
				// Unknown assertion type
				eprintln!(
					"Warning: Unknown assertion type '{}' at line {}",
					assertion.kind, assertion.line
				);
				i += 1;
			}
		}
	}
}

#[rstest]
#[tokio::test(flavor = "multi_thread")]
#[timeout(Duration::from_secs(30))]
async fn completes_the_members_of_a_dotted_module() {
	init_tracing();
	let root = PathBuf::from(env!("CARGO_MANIFEST_DIR"))
		.join("fixtures")
		.join("python_auto_import");
	let mut server = server::setup_lsp_server(Some(2));
	server
		.initialize(server::initialize_params(&root))
		.await
		.expect("initialize failed");
	_ = server.notify::<notification::Initialized>(InitializedParams {});

	let path = root.join("bakery").join("models").join("colander.py");
	let uri = Url::from_file_path(&path).unwrap();
	_ = server.did_open(DidOpenTextDocumentParams {
		text_document: TextDocumentItem {
			uri: uri.clone(),
			language_id: "python".to_string(),
			version: 1,
			text: std::fs::read_to_string(&path).unwrap(),
		},
	});

	let typed = completion_items(&server, &uri, labelled_position(&path, "typed_member")).await;
	assert_eq!(
		typed.iter().map(|item| item.label.as_str()).collect::<Vec<_>>(),
		["Iterator"],
		"a typed member resolves against the dotted module"
	);
	assert_eq!(typed[0].detail.as_deref(), Some("collections.abc"));
	assert_eq!(typed[0].additional_text_edits, None);

	let dotted = completion_items(&server, &uri, labelled_position(&path, "trailing_dot")).await;
	assert!(
		dotted.iter().any(|item| item.label == "Iterable"),
		"a trailing dot offers the members of the dotted module, got {:?}",
		dotted.iter().map(|item| &item.label).collect::<Vec<_>>()
	);
	assert!(
		dotted.iter().all(|item| item.additional_text_edits.is_none()),
		"the dotted module is already imported"
	);

	let shadowed = completion_items(&server, &uri, labelled_position(&path, "shadowed_head")).await;
	assert!(
		shadowed.is_empty(),
		"a shadowed head names no module, got {:?}",
		shadowed.iter().map(|item| &item.label).collect::<Vec<_>>()
	);

	_ = server.shutdown(()).await;
	_ = server.exit(());
}

async fn completion_items(server: &async_lsp::ServerSocket, uri: &Url, position: Position) -> Vec<CompletionItem> {
	let mut server = server.clone();
	let completions = server
		.completion(CompletionParams {
			text_document_position: TextDocumentPositionParams {
				text_document: TextDocumentIdentifier { uri: uri.clone() },
				position,
			},
			work_done_progress_params: Default::default(),
			partial_result_params: Default::default(),
			context: None,
		})
		.await
		.expect("completion request failed");
	match completions {
		Some(CompletionResponse::List(list)) => list.items,
		Some(CompletionResponse::Array(items)) => items,
		None => vec![],
	}
}

#[rstest]
#[tokio::test(flavor = "multi_thread")]
#[timeout(Duration::from_secs(30))]
async fn completes_a_submodule_of_a_module() {
	init_tracing();
	let root = PathBuf::from(env!("CARGO_MANIFEST_DIR"))
		.join("fixtures")
		.join("python_auto_import");
	let mut server = server::setup_lsp_server(Some(2));
	server
		.initialize(server::initialize_params(&root))
		.await
		.expect("initialize failed");
	_ = server.notify::<notification::Initialized>(InitializedParams {});

	let models = root.join("bakery").join("models");
	let strainer = models.join("strainer.py");
	let colander = models.join("colander.py");
	let unimported = Url::from_file_path(&strainer).unwrap();
	let imported = Url::from_file_path(&colander).unwrap();
	for uri in [&unimported, &imported] {
		_ = server.did_open(DidOpenTextDocumentParams {
			text_document: TextDocumentItem {
				uri: uri.clone(),
				language_id: "python".to_string(),
				version: 1,
				text: std::fs::read_to_string(uri.to_file_path().unwrap()).unwrap(),
			},
		});
	}

	let offered = completion_items(&server, &unimported, labelled_position(&strainer, "submodule")).await;
	assert_eq!(
		offered.iter().map(|item| item.label.as_str()).collect::<Vec<_>>(),
		["abc"],
		"a submodule of the receiver is offered over the module of the same name"
	);
	assert_eq!(offered[0].kind, Some(CompletionItemKind::MODULE));
	assert_eq!(offered[0].detail.as_deref(), Some("import collections.abc"));
	assert_eq!(
		offered[0]
			.additional_text_edits
			.as_deref()
			.map(|edits| edits[0].new_text.as_str()),
		Some("import collections.abc\n"),
		"the submodule carries its own import"
	);

	let aliased = completion_items(&server, &unimported, labelled_position(&strainer, "aliased_head")).await;
	assert_eq!(
		aliased.iter().map(|item| item.label.as_str()).collect::<Vec<_>>(),
		["abc"],
		"an aliased head resolves to the module it was bound to"
	);
	assert_eq!(aliased[0].detail.as_deref(), Some("import collections.abc"));

	let already = completion_items(&server, &imported, labelled_position(&colander, "imported_submodule")).await;
	assert_eq!(
		already.iter().map(|item| item.label.as_str()).collect::<Vec<_>>(),
		["abc"]
	);
	assert_eq!(already[0].detail.as_deref(), Some("collections.abc"));
	assert_eq!(
		already[0].additional_text_edits, None,
		"the submodule is already imported"
	);

	_ = server.shutdown(()).await;
	_ = server.exit(());
}

#[rstest]
#[case::of_an_imported_module("join(", "join")]
#[case::of_a_class_constructor("date(", "date")]
#[case::of_a_method_read_off_its_class("split(\n    self: ", "split")]
#[case::of_a_class_called_directly("str(", "str")]
#[case::of_a_function_this_file_declares("knead(dough, minutes = ...) -> ...", "knead")]
#[tokio::test(flavor = "multi_thread")]
#[timeout(Duration::from_secs(30))]
async fn signs_a_module_member_call(#[case] expected: &str, #[case] label: &str) {
	init_tracing();
	let root = PathBuf::from(env!("CARGO_MANIFEST_DIR"))
		.join("fixtures")
		.join("python_stubs");
	let mut server = server::setup_lsp_server(Some(2));
	server
		.initialize(server::initialize_params(&root))
		.await
		.expect("initialize failed");
	_ = server.notify::<notification::Initialized>(InitializedParams {});

	let path = root.join("bakery").join("models").join("signatures.py");
	let uri = Url::from_file_path(&path).unwrap();
	_ = server.did_open(DidOpenTextDocumentParams {
		text_document: TextDocumentItem {
			uri: uri.clone(),
			language_id: "python".to_string(),
			version: 1,
			text: std::fs::read_to_string(&path).unwrap(),
		},
	});

	tokio::time::sleep(Duration::from_millis(500)).await;

	let help = server
		.signature_help(SignatureHelpParams {
			context: None,
			text_document_position_params: TextDocumentPositionParams {
				text_document: TextDocumentIdentifier { uri: uri.clone() },
				position: labelled_position(&path, label),
			},
			work_done_progress_params: Default::default(),
		})
		.await
		.expect("signature help request failed")
		.expect("no signature help");
	assert!(
		help.signatures[0].label.starts_with(expected),
		"a module member is signed like the name it resolves to, got {:?}",
		help.signatures[0].label
	);

	_ = server.shutdown(()).await;
	_ = server.exit(());
}

#[rstest]
#[case::a_stub_function("dumps", "(function) def dumps(")]
#[case::a_local_variable("encoded", "(variable) encoded: str")]
#[tokio::test(flavor = "multi_thread")]
#[timeout(Duration::from_secs(30))]
async fn hovers_a_file_outside_every_root(#[case] label: &str, #[case] expected: &str) {
	init_tracing();
	let root = PathBuf::from(env!("CARGO_MANIFEST_DIR"))
		.join("fixtures")
		.join("python_stubs");
	let mut server = server::setup_lsp_server(Some(2));
	server
		.initialize(server::initialize_params(&root))
		.await
		.expect("initialize failed");
	_ = server.notify::<notification::Initialized>(InitializedParams {});

	let path = PathBuf::from(env!("CARGO_MANIFEST_DIR"))
		.join("rootless")
		.join("standalone.py");
	let uri = Url::from_file_path(&path).unwrap();
	_ = server.did_open(DidOpenTextDocumentParams {
		text_document: TextDocumentItem {
			uri: uri.clone(),
			language_id: "python".to_string(),
			version: 1,
			text: std::fs::read_to_string(&path).unwrap(),
		},
	});

	tokio::time::sleep(Duration::from_millis(500)).await;

	let hover = server
		.hover(HoverParams {
			text_document_position_params: TextDocumentPositionParams {
				text_document: TextDocumentIdentifier { uri: uri.clone() },
				position: labelled_position(&path, label),
			},
			work_done_progress_params: Default::default(),
		})
		.await
		.expect("hover request failed")
		.expect("no hover outside every root");
	let HoverContents::Markup(markup) = hover.contents else {
		panic!("expected markdown hover");
	};
	assert!(
		markup.value.contains(expected),
		"a file under no root is still hovered, got {:?}",
		markup.value
	);

	_ = server.shutdown(()).await;
	_ = server.exit(());
}

#[rstest]
#[case::a_class("command", "odoo/orm/commands.py")]
#[case::an_alias_to_a_function("underscore", "odoo/tools/translate.py")]
#[case::an_alias_to_a_class("lazy_translation", "odoo/tools/translate.py")]
#[case::an_alias_to_a_literal("superuser_id", "odoo/orm/utils.py")]
#[tokio::test(flavor = "multi_thread")]
#[timeout(Duration::from_secs(30))]
async fn jumps_to_a_name_patched_onto_odoo(#[case] label: &str, #[case] declared_in: &str) {
	init_tracing();
	let root = PathBuf::from(env!("CARGO_MANIFEST_DIR"))
		.join("checkout")
		.join("odoo")
		.join("addons");
	let mut server = server::setup_lsp_server(Some(2));
	server
		.initialize(server::initialize_params(&root))
		.await
		.expect("initialize failed");
	_ = server.notify::<notification::Initialized>(InitializedParams {});

	let path = root.join("base").join("models").join("probe.py");
	let uri = Url::from_file_path(&path).unwrap();
	_ = server.did_open(DidOpenTextDocumentParams {
		text_document: TextDocumentItem {
			uri: uri.clone(),
			language_id: "python".to_string(),
			version: 1,
			text: std::fs::read_to_string(&path).unwrap(),
		},
	});

	tokio::time::sleep(Duration::from_millis(500)).await;

	let jumped = server
		.definition(GotoDefinitionParams {
			text_document_position_params: TextDocumentPositionParams {
				text_document: TextDocumentIdentifier { uri: uri.clone() },
				position: labelled_position(&path, label),
			},
			work_done_progress_params: Default::default(),
			partial_result_params: Default::default(),
		})
		.await
		.expect("definition request failed")
		.expect("no definition for a name patched onto odoo");
	let GotoDefinitionResponse::Scalar(location) = jumped else {
		panic!("expected a single location, got {jumped:?}");
	};
	assert!(
		location.uri.as_str().ends_with(declared_in),
		"a name patched onto odoo jumps to where it is declared, got {:?}",
		location.uri
	);

	_ = server.shutdown(()).await;
	_ = server.exit(());
}

#[rstest]
#[case::a_sibling_package_of_the_addon("cli_command", "(class) Command()")]
#[case::a_name_patched_onto_odoo("command", "(class) Command()")]
#[tokio::test(flavor = "multi_thread")]
#[timeout(Duration::from_secs(30))]
async fn resolves_the_package_holding_a_mounted_addon(#[case] label: &str, #[case] expected: &str) {
	init_tracing();
	let root = PathBuf::from(env!("CARGO_MANIFEST_DIR"))
		.join("checkout")
		.join("odoo")
		.join("addons");
	let mut server = server::setup_lsp_server(Some(2));
	server
		.initialize(server::initialize_params(&root))
		.await
		.expect("initialize failed");
	_ = server.notify::<notification::Initialized>(InitializedParams {});

	let path = root.join("base").join("models").join("probe.py");
	let uri = Url::from_file_path(&path).unwrap();
	_ = server.did_open(DidOpenTextDocumentParams {
		text_document: TextDocumentItem {
			uri: uri.clone(),
			language_id: "python".to_string(),
			version: 1,
			text: std::fs::read_to_string(&path).unwrap(),
		},
	});

	tokio::time::sleep(Duration::from_millis(500)).await;

	let hover = server
		.hover(HoverParams {
			text_document_position_params: TextDocumentPositionParams {
				text_document: TextDocumentIdentifier { uri: uri.clone() },
				position: labelled_position(&path, label),
			},
			work_done_progress_params: Default::default(),
		})
		.await
		.expect("hover request failed")
		.expect("no hover for a sibling of the mounted addon");
	let HoverContents::Markup(markup) = hover.contents else {
		panic!("expected markdown hover");
	};
	assert!(
		markup.value.contains(expected),
		"odoo.cli resolves from the package that holds odoo/addons, got {:?}",
		markup.value
	);

	_ = server.shutdown(()).await;
	_ = server.exit(());
}

#[rstest]
#[tokio::test(flavor = "multi_thread")]
#[timeout(Duration::from_secs(30))]
async fn hovers_a_member_after_accepting_its_completion() {
	init_tracing();
	let root = PathBuf::from(env!("CARGO_MANIFEST_DIR"))
		.join("fixtures")
		.join("python_stubs");
	let mut server = server::setup_lsp_server(Some(2));
	server
		.initialize(server::initialize_params(&root))
		.await
		.expect("initialize failed");
	_ = server.notify::<notification::Initialized>(InitializedParams {});

	let path = root.join("bakery").join("models").join("session.py");
	let uri = Url::from_file_path(&path).unwrap();
	_ = server.did_open(DidOpenTextDocumentParams {
		text_document: TextDocumentItem {
			uri: uri.clone(),
			language_id: "python".to_string(),
			version: 1,
			text: std::fs::read_to_string(&path).unwrap(),
		},
	});

	let typed = "        json.dumps";
	let line = labelled_position(&path, "typed").line;
	for (step, letter) in typed.char_indices() {
		_ = server.did_change(DidChangeTextDocumentParams {
			text_document: VersionedTextDocumentIdentifier {
				uri: uri.clone(),
				version: step as i32 + 2,
			},
			content_changes: vec![TextDocumentContentChangeEvent {
				range: Some(async_lsp::lsp_types::Range {
					start: Position {
						line,
						character: step as u32,
					},
					end: Position {
						line,
						character: step as u32,
					},
				}),
				range_length: None,
				text: letter.to_string(),
			}],
		});
	}

	let completions = server
		.completion(CompletionParams {
			text_document_position: TextDocumentPositionParams {
				text_document: TextDocumentIdentifier { uri: uri.clone() },
				position: Position {
					line,
					character: typed.len() as u32,
				},
			},
			work_done_progress_params: Default::default(),
			partial_result_params: Default::default(),
			context: None,
		})
		.await
		.expect("completion request failed");
	let items = match completions {
		Some(CompletionResponse::List(list)) => list.items,
		Some(CompletionResponse::Array(items)) => items,
		None => vec![],
	};
	let accepted = items.first().expect("nothing was offered");
	assert_eq!(accepted.label, "dumps");

	let Some(CompletionTextEdit::Edit(member)) = accepted.text_edit.clone() else {
		panic!("the member is completed without an edit")
	};
	let added_import = (accepted.additional_text_edits.clone()).expect("the member is completed without its import");

	for (version, edits) in [(100, vec![member]), (101, added_import)] {
		_ = server.did_change(DidChangeTextDocumentParams {
			text_document: VersionedTextDocumentIdentifier {
				uri: uri.clone(),
				version,
			},
			content_changes: (edits.into_iter())
				.map(|edit| TextDocumentContentChangeEvent {
					range: Some(edit.range),
					range_length: None,
					text: edit.new_text.replace("$0", ""),
				})
				.collect(),
		});
	}

	let hover = server
		.hover(HoverParams {
			text_document_position_params: TextDocumentPositionParams {
				text_document: TextDocumentIdentifier { uri },
				position: Position {
					line: line + 1,
					character: typed.find("dumps").unwrap() as u32,
				},
			},
			work_done_progress_params: Default::default(),
		})
		.await
		.expect("hover request failed");
	let hover = hover.expect("the accepted member does not hover");
	assert!(
		fenced_declaration(&hover).starts_with("(function) def dumps("),
		"got {}",
		fenced_declaration(&hover)
	);

	_ = server.shutdown(()).await;
	_ = server.exit(());
}

async fn pull_diagnostics(server: &mut async_lsp::ServerSocket, uri: &Url) -> Vec<(Position, String)> {
	let report = server
		.document_diagnostic(DocumentDiagnosticParams {
			text_document: TextDocumentIdentifier { uri: uri.clone() },
			identifier: None,
			previous_result_id: None,
			work_done_progress_params: Default::default(),
			partial_result_params: Default::default(),
		})
		.await
		.expect("diagnostic request failed");
	let DocumentDiagnosticReportResult::Report(DocumentDiagnosticReport::Full(report)) = report else {
		panic!("diagnostics came back without a full report")
	};
	(report.full_document_diagnostic_report.items.into_iter())
		.map(|diag| (diag.range.start, diag.message))
		.collect()
}

#[derive(Debug, Clone, Copy)]
enum Edit {
	Insert(&'static str, &'static str),
	Replace(&'static str, &'static str, &'static str),
	RevertLast,
}

#[derive(Debug, Clone, Copy)]
enum Pulls {
	AfterEachEdit,
	AfterTheLastEdit,
}

#[rstest]
#[case::a_statement_above_every_diagnostic("mixin_members", "ledger/tariff.py", &[Edit::Insert("imports_end", "\nimport os")])]
#[case::a_space_inside_the_class("mixin_members", "ledger/tariff.py", &[Edit::Insert("ceiling", " ")])]
#[case::a_line_inside_the_class("mixin_members", "ledger/tariff.py", &[Edit::Insert("limits_end", "\n")])]
#[case::a_space_below_the_imports(
	"python_imports",
	"derived_module/controllers/extended.py",
	&[Edit::Insert("controller_class", " ")]
)]
#[case::edits_in_two_classes(
	"mixin_members",
	"ledger/models.py",
	&[Edit::Replace("bogus", "bogus_end", "bogux"), Edit::Insert("envelope_inherit_end", " ")]
)]
#[case::a_deletion_at_the_end_of_a_class(
	"mixin_members",
	"ledger/models.py",
	&[Edit::Replace("draft_stamp", "draft_ledger_stamp", "")]
)]
#[case::a_method_of_a_named_model("mapped_check", "mapped_check/models.py", &[Edit::Insert("mapped", " ")])]
#[case::a_method_of_an_inheriting_model("array_inherit_without_name", "foo/models.py", &[Edit::Insert("mapped", " ")])]
#[case::a_syntax_error_and_its_repair("mixin_members", "ledger/models.py", &[Edit::Insert("stamped_end", "("), Edit::RevertLast])]
#[tokio::test(flavor = "multi_thread")]
#[timeout(Duration::from_secs(30))]
async fn keeps_diagnostics_in_step_with_edits(
	#[case] fixture: &str,
	#[case] file: &str,
	#[case] edits: &[Edit],
	#[values(Pulls::AfterEachEdit, Pulls::AfterTheLastEdit)] pulls: Pulls,
) {
	init_tracing();
	let root = PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("fixtures").join(fixture);
	let mut server = server::setup_lsp_server(Some(2));
	let mut pulling = server::initialize_params(&root);
	pulling.capabilities.text_document = Some(TextDocumentClientCapabilities {
		diagnostic: Some(Default::default()),
		..Default::default()
	});
	server.initialize(pulling).await.expect("initialize failed");
	_ = server.notify::<notification::Initialized>(InitializedParams {});

	let path = root.join(file);
	let uri = Url::from_file_path(&path).unwrap();
	let mut edited = std::fs::read_to_string(&path).unwrap();
	open_document(&mut server, &path);
	assert!(
		!pull_diagnostics(&mut server, &uri).await.is_empty(),
		"no diagnostics before the edits"
	);

	let mut last = None::<(Position, &str, String)>;
	for (version, edit) in edits.iter().enumerate() {
		let (start, end, text) = match *edit {
			Edit::Insert(at, text) => (
				labelled_position(&path, at),
				labelled_position(&path, at),
				text.to_string(),
			),
			Edit::Replace(start, end, text) => (
				labelled_position(&path, start),
				labelled_position(&path, end),
				text.to_string(),
			),
			Edit::RevertLast => {
				let (start, inserted, replaced) = last.take().expect("nothing to revert");
				assert!(!inserted.contains('\n'), "only a single-line edit can be reverted");
				let end = Position::new(start.line, start.character + inserted.encode_utf16().count() as u32);
				(start, end, replaced)
			}
		};
		_ = server.did_change(DidChangeTextDocumentParams {
			text_document: VersionedTextDocumentIdentifier {
				uri: uri.clone(),
				version: version as i32 + 2,
			},
			content_changes: vec![TextDocumentContentChangeEvent {
				range: Some(async_lsp::lsp_types::Range { start, end }),
				range_length: None,
				text: text.clone(),
			}],
		});
		let offset_of = |position: Position| {
			(edited.split_inclusive('\n').take(position.line as usize))
				.map(str::len)
				.sum::<usize>()
				+ position.character as usize
		};
		let replaced = offset_of(start)..offset_of(end);
		let original = edited[replaced.clone()].to_string();
		edited.replace_range(replaced, &text);
		last = match *edit {
			Edit::Insert(_, inserted) | Edit::Replace(_, _, inserted) => Some((start, inserted, original)),
			Edit::RevertLast => None,
		};
		match pulls {
			Pulls::AfterEachEdit => _ = pull_diagnostics(&mut server, &uri).await,
			Pulls::AfterTheLastEdit => {}
		}
	}
	let after_edits = pull_diagnostics(&mut server, &uri).await;

	_ = server.did_change(DidChangeTextDocumentParams {
		text_document: VersionedTextDocumentIdentifier {
			uri: uri.clone(),
			version: edits.len() as i32 + 2,
		},
		content_changes: vec![TextDocumentContentChangeEvent {
			range: None,
			range_length: None,
			text: edited,
		}],
	});
	let from_scratch = pull_diagnostics(&mut server, &uri).await;

	assert_eq!(from_scratch, after_edits);
}

const BOGUS_FIELD: &str = "\n    bogus = fields.Char()";
const BOGUS_ERROR: &str = "Model `ledger` has no property `bogus`";

fn replace_range(
	server: &mut async_lsp::ServerSocket,
	path: &Path,
	version: i32,
	start: Position,
	end: Position,
	text: &str,
) {
	_ = server.did_change(DidChangeTextDocumentParams {
		text_document: VersionedTextDocumentIdentifier {
			uri: Url::from_file_path(path).unwrap(),
			version,
		},
		content_changes: vec![TextDocumentContentChangeEvent {
			range: Some(async_lsp::lsp_types::Range { start, end }),
			range_length: None,
			text: text.to_string(),
		}],
	});
}

fn save_document(server: &mut async_lsp::ServerSocket, uri: &Url) {
	_ = server.did_save(DidSaveTextDocumentParams {
		text_document: TextDocumentIdentifier { uri: uri.clone() },
		text: None,
	});
}

async fn pulling_server(root: &Path) -> async_lsp::ServerSocket {
	let mut server = server::setup_lsp_server(Some(2));
	let mut pulling = server::initialize_params(root);
	pulling.capabilities.text_document = Some(TextDocumentClientCapabilities {
		diagnostic: Some(Default::default()),
		..Default::default()
	});
	server.initialize(pulling).await.expect("initialize failed");
	_ = server.notify::<notification::Initialized>(InitializedParams {});
	server
}

fn reports(diagnostics: &[(Position, String)], message: &str) -> bool {
	diagnostics.iter().any(|(_, reported)| reported == message)
}

#[rstest]
#[tokio::test(flavor = "multi_thread")]
#[timeout(Duration::from_secs(30))]
async fn indexes_and_drops_a_member_from_the_saved_buffer(
	#[values(Pulls::AfterEachEdit, Pulls::AfterTheLastEdit)] pulls: Pulls,
) {
	init_tracing();
	let root = PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("fixtures/mixin_members");
	let mut server = pulling_server(&root).await;
	let path = root.join("ledger/models.py");
	let uri = Url::from_file_path(&path).unwrap();
	open_document(&mut server, &path);
	assert!(reports(&pull_diagnostics(&mut server, &uri).await, BOGUS_ERROR));

	let at = labelled_position(&path, "ledger_note_end");
	replace_range(&mut server, &path, 2, at, at, BOGUS_FIELD);
	match pulls {
		Pulls::AfterEachEdit => _ = pull_diagnostics(&mut server, &uri).await,
		Pulls::AfterTheLastEdit => {}
	}
	save_document(&mut server, &uri);
	assert!(!reports(&pull_diagnostics(&mut server, &uri).await, BOGUS_ERROR));

	let field_end = Position::new(at.line + 1, BOGUS_FIELD.trim_start_matches('\n').len() as u32);
	replace_range(&mut server, &path, 3, at, field_end, "");
	match pulls {
		Pulls::AfterEachEdit => _ = pull_diagnostics(&mut server, &uri).await,
		Pulls::AfterTheLastEdit => {}
	}
	save_document(&mut server, &uri);
	assert!(reports(&pull_diagnostics(&mut server, &uri).await, BOGUS_ERROR));
}

fn copy_tree(from: &Path, to: &Path) {
	std::fs::create_dir_all(to).unwrap();
	for entry in std::fs::read_dir(from).unwrap() {
		let entry = entry.unwrap();
		let target = to.join(entry.file_name());
		match entry.path().is_dir() {
			true => copy_tree(&entry.path(), &target),
			false => _ = std::fs::copy(entry.path(), &target).unwrap(),
		}
	}
}

#[rstest]
#[tokio::test(flavor = "multi_thread")]
#[timeout(Duration::from_secs(30))]
async fn indexes_a_member_written_to_disk(#[values(true, false)] opened: bool) {
	init_tracing();
	let fixture = PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("fixtures/mixin_members");
	let root = std::env::temp_dir().join(format!("odoo-lsp-disk-{}-{opened}", std::process::id()));
	_ = std::fs::remove_dir_all(&root);
	copy_tree(&fixture, &root);
	let mut server = pulling_server(&root).await;
	let path = root.join("ledger/models.py");
	let uri = Url::from_file_path(&path).unwrap();
	let probe = root.join("ledger/tariff.py");
	let probe_uri = Url::from_file_path(&probe).unwrap();
	open_document(&mut server, &probe);
	_ = pull_diagnostics(&mut server, &probe_uri).await;
	if opened {
		open_document(&mut server, &path);
		assert!(reports(&pull_diagnostics(&mut server, &uri).await, BOGUS_ERROR));
	}

	let original = std::fs::read_to_string(&path).unwrap();
	let anchor = "    stamp_note = fields.Char()\n    #";
	assert_eq!(original.matches(anchor).count(), 1);
	let written = original.replace(anchor, &format!("    stamp_note = fields.Char(){BOGUS_FIELD}\n    #"));
	std::fs::write(&path, &written).unwrap();
	_ = server.notify::<notification::DidChangeWatchedFiles>(DidChangeWatchedFilesParams {
		changes: vec![FileEvent::new(uri.clone(), FileChangeType::CHANGED)],
	});
	if !opened {
		open_document(&mut server, &path);
	}

	let diagnostics = pull_diagnostics(&mut server, &uri).await;
	_ = std::fs::remove_dir_all(&root);
	assert!(!reports(&diagnostics, BOGUS_ERROR));
}
