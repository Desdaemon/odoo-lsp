use std::path::Path;
use std::process::Command;
use std::sync::OnceLock;
use std::time::Duration;

use async_lsp::MainLoop;
use async_lsp::lsp_types::{InitializeParams, Url, WorkspaceFolder};
use tower::ServiceBuilder;
use tower_lsp_server::{LspService, Server};

use odoo_lsp::backend::Backend;
use odoo_lsp::utils::{CatchPanic, Spawn};

pub fn setup_lsp_server(concurrency_level: Option<usize>) -> async_lsp::ServerSocket {
	let (service, socket) = LspService::build(Backend::new)
		.custom_method("odoo-lsp/inspect-type", Backend::debug_inspect_type)
		.finish();

	let service = ServiceBuilder::new()
		.layer(tower::timeout::TimeoutLayer::new(Duration::from_secs(30)))
		.layer_fn(Spawn::new)
		.layer_fn(CatchPanic)
		.service(service);

	let (server_read, server_write) = tokio::io::simplex(64);
	let (client_read, client_write) = tokio::io::simplex(64);

	let (client_read, server_write) = (
		tokio_util::compat::TokioAsyncReadCompatExt::compat(client_read),
		tokio_util::compat::TokioAsyncWriteCompatExt::compat_write(server_write),
	);

	let (ml, client) = MainLoop::new_client(|socket| socket);

	tokio::spawn(
		Server::new(server_read, client_write, socket)
			.concurrency_level(concurrency_level.unwrap_or(4))
			.serve(service),
	);
	tokio::spawn(ml.run_buffered(client_read, server_write));

	client
}

pub fn initialize_params(root: &Path) -> InitializeParams {
	InitializeParams {
		workspace_folders: Some(vec![WorkspaceFolder {
			uri: Url::from_file_path(root).expect("root is not an absolute path"),
			name: root
				.file_name()
				.map(|name| name.to_string_lossy().into_owned())
				.unwrap_or("odoo-lsp".to_string()),
		}]),
		initialization_options: test_venv()
			.map(|venv| serde_json::json!({ "python": { "venv": venv } }))
			.or_else(|| runnable_python().map(|python| serde_json::json!({ "python": { "interpreter": python } }))),
		..Default::default()
	}
}

fn test_venv() -> Option<&'static str> {
	option_env!("TEST_VENV")
}

fn runnable_python() -> Option<&'static str> {
	static FOUND: OnceLock<Option<&str>> = OnceLock::new();
	*FOUND.get_or_init(|| {
		["python3", "python"].into_iter().find(|python| {
			Command::new(python)
				.args(["-c", "pass"])
				.status()
				.is_ok_and(|status| status.success())
		})
	})
}
