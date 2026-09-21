//! Tower middleware that runs each request handler on its own tokio task.
//!
//! `tower-lsp-server`'s `Server::serve` drives every handler future on a *single*
//! task (`buffer_unordered(concurrency_level)` inside a `join!`), so it never uses
//! more than one worker thread for request handling. A handler that does a long
//! synchronous (non-yielding) stretch — e.g. the globwalk directory traversals
//! during a module load triggered by `did_open` — therefore stalls *every* other
//! pending handler, across all workspaces, until it yields.
//!
//! Wrapping the inner service with [`Spawn`] hands each handler to `tokio::spawn`,
//! so the multi-threaded runtime actually runs handlers in parallel and a heavy
//! `did_open` no longer blocks completion/hover/goto for other files.

use std::collections::HashMap;
use std::task::{Context, Poll};

use futures::FutureExt;
use futures::future::Map;
use tokio::sync::watch;
use tokio::task::{JoinError, JoinHandle};
use tower::Service;
use tower_lsp_server::jsonrpc::{Request, Response};
use tracing::error;

type HandlerResult<E> = Result<Option<Response>, E>;

/// Service wrapper that spawns each `call` onto the tokio runtime.
///
/// The inner service's future must be `Send + 'static` (it is — the `tower-lsp`
/// router hands out `BoxFuture<'static, _>` built from an `Arc<Backend>`), which
/// is exactly what `tokio::spawn` requires.
///
/// Everything naming a document is ordered against that document: a notification waits out the
/// notifications before it, and a request waits out every notification that arrived before it.
pub struct Spawn<S> {
	inner: S,
	document_tails: HashMap<Box<str>, watch::Receiver<()>>,
}

impl<S> Spawn<S> {
	pub fn new(inner: S) -> Self {
		Self {
			inner,
			document_tails: HashMap::new(),
		}
	}
}

fn document_uri_of(req: &Request) -> Option<&str> {
	req.params()?.get("textDocument")?.get("uri")?.as_str()
}

impl<S> Service<Request> for Spawn<S>
where
	S: Service<Request, Response = Option<Response>>,
	S::Future: Send + 'static,
	S::Error: Send + 'static,
{
	type Response = S::Response;
	type Error = S::Error;
	type Future = Map<
		JoinHandle<HandlerResult<S::Error>>,
		fn(Result<HandlerResult<S::Error>, JoinError>) -> HandlerResult<S::Error>,
	>;

	#[inline]
	fn poll_ready(&mut self, cx: &mut Context<'_>) -> Poll<Result<(), Self::Error>> {
		self.inner.poll_ready(cx)
	}

	fn call(&mut self, req: Request) -> Self::Future {
		let (preceding, handled) = match (document_uri_of(&req), req.id()) {
			(Some(uri), None) => {
				let (handled, tail) = watch::channel(());
				(self.document_tails.insert(uri.into(), tail), Some(handled))
			}
			(Some(uri), Some(_)) => (self.document_tails.get(uri).cloned(), None),
			(None, _) => (None, None),
		};
		let call = self.inner.call(req);
		let handler = async move {
			if let Some(mut preceding) = preceding {
				_ = preceding.changed().await;
			}
			let response = call.await;
			drop(handled);
			response
		};
		tokio::spawn(handler).map(|res| {
			res.unwrap_or_else(|join_err| {
				error!("handler task failed to join: {join_err}");
				Ok(None)
			})
		})
	}
}
