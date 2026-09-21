use core::fmt::{Debug, Display};
use core::ops::{Add, Sub};
use std::borrow::Cow;
use std::ffi::OsStr;
use std::path::Path;
use std::sync::atomic::{AtomicBool, Ordering};

use ropey::RopeSlice;
use tower_lsp_server::ls_types::*;
use tracing::warn;
use xmlparser::{StrSpan, TextPos, Token};

mod visitor;
pub use visitor::PreTravel;

mod catch_panic;
pub use catch_panic::CatchPanic;

mod spawn;
pub use spawn::Spawn;

use crate::index::PathSymbol;
use crate::prelude::*;

#[cfg(not(windows))]
pub use std::fs::canonicalize as strict_canonicalize;

/// Unwraps the option in the context of a function that returns [`Result<Option<_>>`].
#[macro_export]
macro_rules! some {
	($opt:expr) => {
		match $opt {
			Some(it) => it,
			None => {
				tracing::trace!(concat!(stringify!($opt), " = None"));
				return Ok(None);
			}
		}
	};
}

/// `dig!(node, <path>)` where `path` is either:
/// 1. an identifier that selects the first matching node: `string`, `identifier`;
/// 2. a numeric constant inside a bracket to access the n-th node: `[0]`, `[1]`, `[NTH]` where `NTH` is defined as a const;
/// 3. both of the above to access the n-th node matching the type: `string_content[1]`. (1) is a special case of this where the zeroth node is selected;
/// 4. an identifier preceded by a colon (`:`) to select a node's **named** child: `:parameters`
/// 5. a chain of the above elements separated by a dot (`.`): `list[0].string.string_content[1]`.
///
/// Consecutive n-th element accesses are valid: `dig!(node, [0].[1].[2].[NTH])`
///
/// Some common usages:
/// - `dig!(node, string_content[1])` to grab a `(string)`'s contents
#[macro_export]
macro_rules! dig {
	() => { None };
	($start:expr, $($rest:tt)+) => {
		$crate::dig!(@inner Some($start), $($rest)+)
	};
	(@inner $node:expr, $kind:ident[$idx:literal].$($rest:tt)+) => {
		$crate::dig!(
			@inner
			if let Some(node) = $node && let Some(child) = $crate::utils::NodeExt::python_nth_named_child_matching::<$idx>(node, stringify!($kind)) { Some(child) } else { None },
			$($rest)+
		)
	};
	(@inner $node:expr, $kind:ident.$($rest:tt)+) => {
		$crate::dig!(@inner $node, $kind[0].$($rest)+)
	};
	(@inner $node:expr, $kind:ident[$idx:literal]) => {
		if let Some(node) = $node && let Some(child) = $crate::utils::NodeExt::python_nth_named_child_matching::<$idx>(node, stringify!($kind)) { Some(child) } else { None }
	};
	(@inner $node:expr, $kind:ident) => {
		$crate::dig!(@inner $node, $kind[0])
	};
	(@inner $node:expr, [$idx:literal].$($rest:tt)+) => {
		$crate::dig!(
			@inner
			if let Some(node) = $node && let Some(child) = $crate::utils::NodeExt::python_nth_named_child::<$idx>(node) { Some(child) } else { None },
			$($rest)+
		)
	};
	(@inner $node:expr, [$idx:literal]) => {
		if let Some(node) = $node && let Some(child) = $crate::utils::NodeExt::python_nth_named_child::<$idx>(node) { Some(child) } else { None }
	};
	(@inner $node:expr, :$field:ident.$($rest:tt)+) => {
		$crate::dig!(
			@inner
			if let Some(node) = $node && let Some(child) = node.child_by_field_name(stringify!($field)) { Some(child) } else { None },
			$($rest)+
		)
	};
	(@inner $node:expr, :$field:ident) => {
		if let Some(node) = $node && let Some(child) = node.child_by_field_name(stringify!($field)) { Some(child) } else { None }
	}
}

/// Early return, with optional message passed to [`format_loc`](crate::format_loc!).
#[macro_export]
macro_rules! ok {
    ($res:expr $(,)?) => {
    	anyhow::Context::context($res, concat!($crate::loc!(), " ", stringify!($res)))?
    };
    ($res:expr, $($tt:tt)+) => {
		anyhow::Context::with_context($res, || $crate::format_loc!($($tt)+))?
    }
}

#[macro_export]
macro_rules! await_did_open_document {
	($self:expr, $path:expr) => {
		let mut blocker = None;
		{
			if let Some(document) = $self.documents.get_blocking($path, $crate::loc!()).await
				&& document.setup.should_wait()
			{
				blocker = Some(std::sync::Arc::clone(&document.setup));
			}
		}
		if let Some(blocker) = blocker {
			tokio::time::timeout(core::time::Duration::from_secs(5), blocker.wait($crate::loc!()))
				.await
				.unwrap();
		}
	};
}

/// FIXME: This hack is necessary to drop !Send locals before await points.
#[repr(transparent)]
#[derive(SmartDefault)]
#[cfg(false)]
struct EarlyReturn<'a, T>(
	// By default, trait objects are bound to a 'static lifetime.
	// This allows closures to capture references instead.
	// However, any referenced value must still be Send.
	#[default(None)] Option<Box<dyn FnOnce() -> BoxFuture<'a, T> + 'a + Send>>,
);

#[cfg(false)]
impl<'a, T> EarlyReturn<'a, T> {
	/// Lifts a certain async computation out of the current scope to be executed later.
	pub fn lift<F, Fut>(&mut self, closure: F)
	where
		F: FnOnce() -> Fut + 'a + Send,
		Fut: Future<Output = T> + 'a + Send,
	{
		self.0 = Some(Box::new(move || Box::pin(async move { closure().await })));
	}
	#[inline]
	pub fn is_none(&self) -> bool {
		self.0.is_none()
	}
	pub fn call(self) -> Option<BoxFuture<'a, T>> {
		Some(self.0?())
	}
}

/// A more economical version of [Location].
#[derive(Clone, Debug)]
pub struct MinLoc {
	pub path: PathSymbol,
	pub range: Range,
}

impl Display for MinLoc {
	fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
		f.write_fmt(format_args!(
			"{}:{}:{}",
			self.path,
			self.range.start.line + 1,
			self.range.start.character + 1
		))
	}
}

impl From<MinLoc> for Location {
	fn from(value: MinLoc) -> Self {
		let uri = Uri::from_file_path(value.path.to_path())
			// e.g. unix-style test paths, which are not absolute on Windows
			.unwrap_or_else(|| format!("file://{}", value.path).parse().unwrap());
		Location {
			uri,
			range: value.range,
		}
	}
}

pub struct SpanAdapter<T>(T);
pub struct RopeAdapter<'a, T>(T, RopeSlice<'a>);

/// Infallible version of [rope_conv] that doesn't require a [RopeSlice].
/// Available conversions:
/// - [xmlparser::TextPos] -> [Position]
/// - [tree_sitter::Range] -> [Range]
#[inline]
pub fn span_conv<T, U>(src: T) -> U
where
	U: From<SpanAdapter<T>>,
{
	SpanAdapter(src).into()
}

/// Specializations for conversion between several types of offsets and ranges.  
/// Available conversions:
/// - [ByteOffset] <-> [Position]
/// - [Range] -> [CharRange]
/// - [Range] <-> [ByteRange]
#[inline]
pub fn rope_conv<T, U>(src: T, rope: RopeSlice<'_>) -> U
where
	for<'a> U: From<RopeAdapter<'a, T>>,
{
	RopeAdapter(src, rope).into()
}

impl<'a> From<RopeAdapter<'a, ByteOffset>> for Position {
	fn from(value: RopeAdapter<'a, ByteOffset>) -> Self {
		let RopeAdapter(offset, rope) = value;
		let byte = offset.0.min(rope.len());
		let line = rope.byte_to_line_idx(byte, LINE_TYPE);
		let line_start_byte = rope.line_to_byte_idx(line, LINE_TYPE);
		let line_start_char = rope.byte_to_char_idx(line_start_byte);
		let char_offset = rope.byte_to_char_idx(byte);
		let column = char_offset - line_start_char;
		Position::new(line as u32, column as u32)
	}
}

impl<'a> From<RopeAdapter<'a, Position>> for ByteOffset {
	fn from(value: RopeAdapter<'a, Position>) -> Self {
		let RopeAdapter(position, rope) = value;
		let CharOffset(char_offset) = position_to_char(position, rope);
		let byte_offset = rope.char_to_byte_idx(char_offset);
		ByteOffset(byte_offset)
	}
}

impl<'a> From<RopeAdapter<'a, Range>> for CharRange {
	fn from(value: RopeAdapter<'a, Range>) -> Self {
		let RopeAdapter(range, rope) = value;
		let start = position_to_char(range.start, rope);
		let end = position_to_char(range.end, rope);
		start..end
	}
}
impl<'a> From<RopeAdapter<'a, Range>> for ByteRange {
	fn from(value: RopeAdapter<'a, Range>) -> Self {
		let RopeAdapter(range, rope) = value;
		let start = rope_conv(range.start, rope);
		let end = rope_conv(range.end, rope);
		start..end
	}
}

impl<'a> From<RopeAdapter<'a, ByteRange>> for Range {
	fn from(value: RopeAdapter<'a, ByteRange>) -> Self {
		let RopeAdapter(range, rope) = value;
		let start = rope_conv(range.start, rope);
		let end = rope_conv(range.end, rope);
		Range { start, end }
	}
}

fn position_to_char(position: Position, rope: RopeSlice<'_>) -> CharOffset {
	let line = (position.line as usize).min(rope.len_lines(LINE_TYPE));
	let line_offset_in_byte = rope.line_to_byte_idx(line, LINE_TYPE);
	let line_offset_in_char = rope.byte_to_char_idx(line_offset_in_byte);
	let char_offset = line_offset_in_char
		.saturating_add(position.character as usize)
		.min(rope.len_chars());
	CharOffset(char_offset)
}

impl From<SpanAdapter<TextPos>> for Position {
	#[inline]
	fn from(value: SpanAdapter<TextPos>) -> Self {
		let SpanAdapter(position) = value;
		Position {
			line: position.row - 1_u32,
			character: position.col - 1_u32,
		}
	}
}

impl From<SpanAdapter<tree_sitter::Range>> for Range {
	#[inline]
	fn from(value: SpanAdapter<tree_sitter::Range>) -> Self {
		let SpanAdapter(range) = value;
		Range {
			start: Position {
				line: range.start_point.row as u32,
				character: range.start_point.column as u32,
			},
			end: Position {
				line: range.end_point.row as u32,
				character: range.end_point.column as u32,
			},
		}
	}
}

pub fn token_span<'r, 't>(token: &'r Token<'t>) -> &'r StrSpan<'t> {
	match token {
		Token::Declaration { span, .. }
		| Token::ProcessingInstruction { span, .. }
		| Token::Comment { span, .. }
		| Token::DtdStart { span, .. }
		| Token::EmptyDtd { span, .. }
		| Token::EntityDeclaration { span, .. }
		| Token::DtdEnd { span, .. }
		| Token::ElementStart { span, .. }
		| Token::Attribute { span, .. }
		| Token::ElementEnd { span, .. }
		| Token::Text { text: span, .. }
		| Token::Cdata { span, .. } => span,
	}
}

/// Similar to [`str::split_once`]
///
/// Returns `src` if the string cannot be split by `sep`.
pub fn cow_split_once<'src>(
	mut src: Cow<'src, str>,
	sep: &str,
) -> Result<(Cow<'src, str>, Cow<'src, str>), Cow<'src, str>> {
	match src {
		Cow::Borrowed(inner) => inner
			.split_once(sep)
			.map(|(lhs, rhs)| (Cow::Borrowed(lhs), Cow::Borrowed(rhs)))
			.ok_or(src),
		Cow::Owned(ref mut inner) => {
			let Some(offset) = inner.find(sep) else {
				return Err(src);
			};
			let mut rhs = inner.split_off(offset);
			rhs.replace_range(0..sep.len(), "");
			Ok((Cow::Owned(core::mem::take(inner)), Cow::Owned(rhs)))
		}
	}
}

#[inline(always)]
#[cold]
pub const fn cold_path() {}

/// Copied from <https://github.com/rust-lang/hashbrown/commit/64bd7db1d1b148594edfde112cdb6d6260e2cfc3>
#[inline(always)]
pub const fn likely(cond: bool) -> bool {
	if cond {
		true
	} else {
		cold_path();
		false
	}
}

#[inline(always)]
pub const fn unlikely(cond: bool) -> bool {
	if cond {
		cold_path();
		true
	} else {
		false
	}
}

#[derive(Debug, Default, Copy, Clone, PartialEq, Eq, PartialOrd, Ord)]
#[repr(transparent)]
pub struct ByteOffset(pub usize);
pub type ByteRange = core::ops::Range<ByteOffset>;

impl From<usize> for ByteOffset {
	#[inline]
	fn from(value: usize) -> Self {
		ByteOffset(value as _)
	}
}

#[derive(Debug, Copy, Clone, PartialEq, Eq, PartialOrd, Ord)]
#[repr(transparent)]
pub struct CharOffset(pub usize);
pub type CharRange = core::ops::Range<CharOffset>;

pub trait RangeExt {
	type Unit;
	fn map_unit<F, V>(self, op: F) -> std::ops::Range<V>
	where
		F: FnMut(Self::Unit) -> V;

	fn shrink(self, value: Self::Unit) -> std::ops::Range<Self::Unit>
	where
		Self: Sized,
		Self::Unit: Add<Self::Unit, Output = Self::Unit> + Sub<Self::Unit, Output = Self::Unit> + Copy;

	fn contains_end(&self, value: Self::Unit) -> bool
	where
		Self::Unit: PartialOrd;
}

pub trait Erase {
	fn erase(&self) -> core::ops::Range<usize>;
	fn intersects(&self, other: core::ops::Range<usize>) -> bool {
		let this = self.erase();
		this.end >= other.start || this.start < other.end
	}
}

impl Erase for ByteRange {
	#[inline]
	fn erase(&self) -> core::ops::Range<usize> {
		self.clone().map_unit(|unit| unit.0)
	}
}

impl Erase for CharRange {
	#[inline]
	fn erase(&self) -> core::ops::Range<usize> {
		self.clone().map_unit(|unit| unit.0)
	}
}

impl<T> RangeExt for core::ops::Range<T> {
	type Unit = T;

	#[inline]
	fn map_unit<F, V>(self, mut op: F) -> core::ops::Range<V>
	where
		F: FnMut(Self::Unit) -> V,
	{
		op(self.start)..op(self.end)
	}

	fn shrink(self, value: Self::Unit) -> core::ops::Range<Self::Unit>
	where
		Self: Sized,
		Self::Unit: Add<Self::Unit, Output = Self::Unit> + Sub<Self::Unit, Output = Self::Unit> + Copy,
	{
		self.start + value..self.end - value
	}

	#[inline]
	fn contains_end(&self, value: Self::Unit) -> bool
	where
		Self::Unit: PartialOrd,
	{
		self.contains(&value) || self.end == value
	}
}

#[macro_export]
macro_rules! loc {
	() => {
		concat!("[", file!(), ":", line!(), ":", column!(), "]")
	};
}

#[macro_export]
macro_rules! errloc {
	($msg:literal $(, $($tt:tt)* )?) => {
		::anyhow::anyhow!(concat!($crate::loc!(), " ", $msg) $(, $($tt)* )?)
	}
}

/// [format] preceded with file location information.
/// If no arguments are passed, a string literal is returned.
#[macro_export]
macro_rules! format_loc {
	($tpl:literal) => {
		concat!($crate::loc!(), " ", $tpl)
	};
	($tpl:literal $($tt:tt)*) => {
		format!($crate::format_loc!($tpl) $($tt)*)
	};
}

#[derive(Default)]
pub struct MaxVec<T>(Vec<T>);

impl<T> MaxVec<T> {
	pub fn new(limit: usize) -> Self {
		MaxVec(Vec::with_capacity(limit))
	}
	#[inline]
	fn remaining_space(&self) -> usize {
		self.0.capacity().saturating_sub(self.0.len())
	}
	#[inline]
	pub fn has_space(&self) -> bool {
		self.remaining_space() > 0
	}
	pub fn extend(&mut self, items: impl Iterator<Item = T>) {
		self.0.extend(items.take(self.remaining_space()));
	}
	pub fn push_checked(&mut self, item: T) {
		if self.has_space() {
			self.0.push(item);
		}
	}
	#[inline]
	pub fn into_inner(self) -> Vec<T> {
		self.0
	}
}

impl<T> std::convert::AsMut<[T]> for MaxVec<T> {
	#[inline]
	fn as_mut(&mut self) -> &mut [T] {
		&mut self.0
	}
}

impl<T> std::ops::Deref for MaxVec<T> {
	type Target = Vec<T>;
	#[inline]
	fn deref(&self) -> &Self::Target {
		&self.0
	}
}

#[cfg(test)]
pub fn init_for_test() {
	use std::sync::Once;
	use tracing_subscriber::{EnvFilter, layer::SubscriberExt, util::SubscriberInitExt};

	static INIT: Once = Once::new();
	INIT.call_once(|| {
		tracing_subscriber::registry()
			.with(tracing_subscriber::fmt::layer())
			.with(EnvFilter::from("info,odoo_lsp=trace"))
			.init();
	});
}

#[derive(Default)]
pub struct Semaphore {
	should_wait: AtomicBool,
	notifier: tokio::sync::Notify,
}

impl Semaphore {
	pub fn init_semaphore() -> Self {
		Self {
			should_wait: AtomicBool::new(true),
			..Default::default()
		}
	}
}

pub struct Blocker<'a>(&'a Semaphore);

impl Semaphore {
	/// Waits until this semaphore is free, then atomically acquires it.
	#[must_use]
	pub async fn acquire(&self, context: &'static str) -> Blocker<'_> {
		loop {
			// Register for notifications BEFORE the (possibly failing) acquire, so a
			// release happening between the failed CAS and the await is not lost.
			let notified = self.notifier.notified();
			tokio::pin!(notified);
			notified.as_mut().enable();

			if self
				.should_wait
				.compare_exchange(false, true, Ordering::Acquire, Ordering::Acquire)
				.is_ok()
			{
				warn!(
					"{context} thread={:?} acquired lock on {:p}",
					std::thread::current().id(),
					self
				);
				return Blocker(self);
			}

			if tokio::time::timeout(Self::WAIT_LIMIT, notified.as_mut()).await.is_err() {
				warn!(
					"[{context}] WAIT_LIMIT elapsed while acquiring (thread={:?}, lock={self:p})",
					std::thread::current().id()
				);
			}
		}
	}

	/// ### Safety
	/// Should only be used by the initialization flow ONCE.
	#[must_use]
	pub unsafe fn block_unchecked(&self, context: &'static str) -> Blocker<'_> {
		warn!(
			"{context} thread={:?} force-acquired lock on {:p}",
			std::thread::current().id(),
			self
		);
		Blocker(self)
	}

	pub const WAIT_LIMIT: std::time::Duration = std::time::Duration::from_secs(2);

	/// Waits for a maximum of [`WAIT_LIMIT`][Self::WAIT_LIMIT] for a notification.
	pub async fn wait(&self, context: &'static str) {
		while self.should_wait.load(Ordering::Acquire) {
			// Register interest before re-checking, so a release between the check and
			// the await is not lost. `notify_waiters` wakes every waiter at once, so a
			// wakeup does not imply the semaphore is free — loop and re-check rather
			// than returning eagerly (a spurious return would let a waiter proceed
			// while a blocker is still held).
			let notified = self.notifier.notified();
			tokio::pin!(notified);
			notified.as_mut().enable();
			if !self.should_wait.load(Ordering::Acquire) {
				return;
			}
			if tokio::time::timeout(Self::WAIT_LIMIT, notified.as_mut()).await.is_err() {
				warn!(
					"[{context}] WAIT_LIMIT elapsed (thread={:?}, lock={self:p})",
					std::thread::current().id()
				);
			}
		}
	}

	#[inline]
	pub fn should_wait(&self) -> bool {
		self.should_wait.load(Ordering::Relaxed)
	}
}

impl Drop for Blocker<'_> {
	#[track_caller]
	fn drop(&mut self) {
		warn!(
			"thread={:?} releasing lock on {:p}",
			std::thread::current().id(),
			self.0
		);
		self.0.should_wait.store(false, Ordering::Release);
		self.0.notifier.notify_waiters();
	}
}

/// Custom display trait to bypass orphan rules.
/// Implemented on [`Option<_>`] to default to printing nothing.
pub trait DisplayExt {
	fn display(self) -> impl Display;
}

impl<T: Display> DisplayExt for Option<T> {
	fn display(self) -> impl Display {
		struct Adapter<T>(Option<T>);
		impl<T: Display> Display for Adapter<T> {
			fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
				match &self.0 {
					Some(value) => value.fmt(f),
					None => Ok(()),
				}
			}
		}
		Adapter(self)
	}
}

impl<T: Display> DisplayExt for &T {
	fn display(self) -> impl Display {
		self as &dyn Display
	}
}

impl DisplayExt for std::fmt::Arguments<'_> {
	fn display(self) -> impl Display {
		#[repr(transparent)]
		struct Adapter<'a>(std::fmt::Arguments<'a>);
		impl Display for Adapter<'_> {
			#[inline]
			fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
				f.write_fmt(self.0)
			}
		}
		Adapter(self)
	}
}

pub fn path_contains(path: impl AsRef<Path>, needle: impl AsRef<OsStr>) -> bool {
	path.as_ref().components().any(|c| c.as_os_str() == needle.as_ref())
}

static WSL: std::sync::LazyLock<bool> = std::sync::LazyLock::new(|| {
	#[cfg(not(unix))]
	return false;

	#[cfg(unix)]
	return rustix::system::uname()
		.release()
		.to_str()
		.is_ok_and(|release| release.contains("WSL"));
});

#[inline]
fn wsl_to_windows_path(path: impl AsRef<OsStr>) -> Option<String> {
	fn impl_(path: &OsStr) -> Result<String, String> {
		let mut out = std::process::Command::new("wslpath")
			.arg("-w")
			.arg(path)
			.output()
			.map_err(|err| format_loc!("wslpath failed: {}", err))?;
		let code = out.status.code().unwrap_or(-1);
		if code != 0 {
			return Err(format_loc!("wslpath failed with code={}", code));
		}

		Ok(String::from_utf8(core::mem::take(&mut out.stdout))
			.map_err(|err| format_loc!("wslpath returned non-utf8 path: {}", err))?
			.trim()
			.to_string())
	}
	impl_(path.as_ref()).map_err(|err| tracing::error!("{err}")).ok()
}

/// Returns a path suitable for display on code editors e.g. VSCode.
///
/// Transforms the path on WSL only.
pub fn to_display_path(path: impl AsRef<Path>) -> String {
	if *WSL {
		return wsl_to_windows_path(path.as_ref()).unwrap_or_else(|| path.as_ref().to_string_lossy().into_owned());
	}

	path.as_ref().to_string_lossy().into_owned()
}

/// On Windows, rewrites the wide path prefix `\\?\C:` to `C:`  
/// Source: https://stackoverflow.com/a/70970317
#[inline]
#[cfg(windows)]
pub fn strict_canonicalize<P: AsRef<Path>>(path: P) -> anyhow::Result<std::path::PathBuf> {
	use anyhow::Context;
	use std::path::PathBuf;

	fn impl_(path: PathBuf) -> anyhow::Result<PathBuf> {
		let head = path.components().next().context("empty path")?;
		let disk_;
		let head = if let std::path::Component::Prefix(prefix) = head {
			if let std::path::Prefix::VerbatimDisk(disk) = prefix.kind() {
				disk_ = format!("{}:", disk as char);
				Path::new(&disk_)
					.components()
					.next()
					.context("failed to parse disk component")?
			} else {
				head
			}
		} else {
			head
		};
		Ok(std::iter::once(head).chain(path.components().skip(1)).collect())
	}
	let canon = std::fs::canonicalize(path)?;
	impl_(canon)
}

/// Replacement for `collect` since tree-sitter's StreamingIterator cannot be collected
pub fn acc_vec<T>(mut acc: Vec<T>, item: &mut T) -> Vec<T>
where
	T: Default,
{
	acc.push(core::mem::take(item));
	acc
}

pub trait NodeExt
where
	Self: Sized,
{
	fn python_nth_named_child<const NTH: usize>(self) -> Option<Self>;
	fn python_next_named_sibling(self) -> Option<Self>;
	fn python_nth_named_child_matching<const NTH: usize>(self, kind: &str) -> Option<Self>;
	fn as_keyword_argument(&self) -> Option<(Self, Self)>;
}

impl NodeExt for Node<'_> {
	#[allow(clippy::disallowed_methods)]
	#[inline]
	fn python_nth_named_child<const NTH: usize>(mut self) -> Option<Self> {
		let mut idx = 0;
		self = self.named_child(0)?;
		loop {
			if likely(!self.is_extra()) {
				if idx == NTH {
					return Some(self);
				}
				idx += 1;
			}
			self = self.next_named_sibling()?;
		}
	}

	#[allow(clippy::disallowed_methods)]
	#[inline]
	fn python_next_named_sibling(mut self) -> Option<Self> {
		loop {
			self = self.next_named_sibling()?;
			if likely(self.kind() != "comment") {
				return Some(self);
			}
		}
	}

	#[allow(clippy::disallowed_methods)]
	#[inline]
	fn python_nth_named_child_matching<const NTH: usize>(mut self, kind: &str) -> Option<Self> {
		let mut idx = 0;
		self = self.named_child(0)?;
		loop {
			if idx == NTH && likely(self.kind() == kind) {
				return Some(self);
			}
			if likely(!self.is_extra()) {
				idx += 1;
			}
			self = self.next_named_sibling()?;
		}
	}

	fn as_keyword_argument(&self) -> Option<(Self, Self)> {
		if self.kind() == "keyword_argument"
			&& let Some(lhs) = self.python_nth_named_child::<0>()
			&& let Some(rhs) = lhs.python_next_named_sibling()
		{
			return Some((lhs, rhs));
		}

		None
	}
}

/// Waits out a shard held by another handler; a hold this long is a genuine deadlock.
const CONTENTION_TIMEOUT: core::time::Duration = core::time::Duration::from_secs(5);

pub trait ContendedMap<K, V> {
	fn get_mut_blocking<Q>(&self, key: &Q, ctx: &str) -> Option<dashmap::mapref::one::RefMut<'_, K, V>>
	where
		K: core::borrow::Borrow<Q>,
		Q: core::hash::Hash + Eq + ?Sized;
}

impl<K: core::hash::Hash + Eq + Clone, V> ContendedMap<K, V> for dashmap::DashMap<K, V> {
	fn get_mut_blocking<Q>(&self, key: &Q, ctx: &str) -> Option<dashmap::mapref::one::RefMut<'_, K, V>>
	where
		K: core::borrow::Borrow<Q>,
		Q: core::hash::Hash + Eq + ?Sized,
	{
		match self.try_get_mut(key) {
			dashmap::try_result::TryResult::Present(entry) => return Some(entry),
			dashmap::try_result::TryResult::Absent => return None,
			dashmap::try_result::TryResult::Locked => {}
		}
		// The holder may be a task queued on this very worker, so hand the core back before waiting.
		tokio::task::block_in_place(|| wait_out_shard(self, key, ctx))
	}
}

fn wait_out_shard<'map, K, V, Q>(
	map: &'map dashmap::DashMap<K, V>,
	key: &Q,
	ctx: &str,
) -> Option<dashmap::mapref::one::RefMut<'map, K, V>>
where
	K: core::hash::Hash + Eq + Clone + core::borrow::Borrow<Q>,
	Q: core::hash::Hash + Eq + ?Sized,
{
	let deadline = std::time::Instant::now() + CONTENTION_TIMEOUT;
	loop {
		match map.try_get_mut(key) {
			dashmap::try_result::TryResult::Present(entry) => return Some(entry),
			dashmap::try_result::TryResult::Absent => return None,
			dashmap::try_result::TryResult::Locked if std::time::Instant::now() < deadline => {
				std::thread::yield_now()
			}
			dashmap::try_result::TryResult::Locked => panic!("{ctx} deadlock"),
		}
	}
}

#[cfg(test)]
mod tests {
	use crate::{analyze::normalize, utils::NodeExt};

	use super::{WSL, to_display_path};
	use pretty_assertions::assert_eq;

	#[test]
	fn waits_out_a_shard_held_past_the_yields() {
		use super::ContendedMap;
		use dashmap::DashMap;
		use std::sync::Arc;

		let map: Arc<DashMap<u8, u8>> = Arc::new(DashMap::new());
		map.insert(1, 10);

		let held = map.clone();
		let holder = std::thread::spawn(move || {
			let mut entry = held.get_mut(&1).unwrap();
			std::thread::sleep(std::time::Duration::from_millis(200));
			*entry = 20;
		});
		std::thread::sleep(std::time::Duration::from_millis(20));

		let waited = std::time::Instant::now();
		assert_eq!(*map.get_mut_blocking(&1, "test").unwrap(), 20, "read before the writer let go");
		assert!(waited.elapsed() >= std::time::Duration::from_millis(100), "returned without waiting");
		holder.join().unwrap();

		assert!(map.get_mut_blocking(&2, "test").is_none(), "an absent key is not contention");
	}

	#[test]
	fn hands_the_worker_back_while_waiting() {
		use super::ContendedMap;
		use dashmap::DashMap;
		use std::sync::Arc;
		use std::sync::atomic::{AtomicBool, Ordering};
		use std::time::Duration;

		let runtime = tokio::runtime::Builder::new_multi_thread()
			.worker_threads(1)
			.build()
			.unwrap();
		let map: Arc<DashMap<u8, u8>> = Arc::new(DashMap::new());
		map.insert(1, 10);
		let progressed = Arc::new(AtomicBool::new(false));

		runtime.block_on(async {
			let held = map.clone();
			let holder = std::thread::spawn(move || {
				let mut entry = held.get_mut(&1).unwrap();
				std::thread::sleep(Duration::from_millis(300));
				*entry = 20;
			});
			std::thread::sleep(Duration::from_millis(30));

			let contended = map.clone();
			let waiter = tokio::spawn(async move {
				let value = *contended.get_mut_blocking(&1, "test").unwrap();
				value
			});
			let flag = progressed.clone();
			let other = tokio::spawn(async move { flag.store(true, Ordering::SeqCst) });

			std::thread::sleep(Duration::from_millis(120));
			assert!(
				progressed.load(Ordering::SeqCst),
				"the only worker was still blocked on the shard"
			);
			assert_eq!(waiter.await.unwrap(), 20);
			other.await.unwrap();
			holder.join().unwrap();
		});
	}

	#[test]
	fn position_to_byte_clamps_past_eof() {
		use crate::prelude::{ByteOffset, LINE_TYPE};
		use ropey::Rope;
		use tower_lsp_server::ls_types::Position;

		let rope = Rope::from_str("abc\ndef");
		let slice = rope.slice(..);

		let ByteOffset(byte) = super::rope_conv(Position::new(99, 0), slice);
		assert_eq!(byte, slice.len());

		let ByteOffset(byte) = super::rope_conv(Position::new(0, 99), slice);
		assert_eq!(byte, slice.len());

		let len_lines = slice.len_lines(LINE_TYPE) as u32;
		let ByteOffset(byte) = super::rope_conv(Position::new(len_lines, 5), slice);
		assert_eq!(byte, slice.len());
	}

	#[test]
	fn byte_to_position_clamps_past_eof() {
		use crate::prelude::ByteOffset;
		use ropey::Rope;
		use tower_lsp_server::ls_types::Position;

		let rope = Rope::from_str("abc\ndef");
		let slice = rope.slice(..);

		let pos: Position = super::rope_conv(ByteOffset(usize::MAX / 2), slice);
		assert_eq!(pos.line, 1);
		assert_eq!(pos.character, 3);
	}

	#[test]
	fn test_to_display_path() {
		if *WSL {
			assert_eq!(to_display_path("/mnt/c"), r"C:\");
			let unix_path = to_display_path("/usr");
			assert!(unix_path.starts_with(r"\\wsl"));
			assert!(unix_path.ends_with(r"\usr"));
		}
	}

	#[test]
	#[cfg(windows)]
	fn test_idempotent_canonicalization() {
		use super::strict_canonicalize;
		use std::path::Path;

		let lhs = strict_canonicalize(Path::new(".")).unwrap();
		let rhs = strict_canonicalize(&lhs).unwrap();
		assert_eq!(lhs, rhs);
	}

	#[test]
	fn test_python_first_nth_child_matching() {
		use tree_sitter::Parser;
		use tree_sitter_python::LANGUAGE;

		let contents = r#"[
			# A comment
			1,
			# Another comment
			2,
			3,	
		]"#;

		let mut parser = Parser::new();
		parser.set_language(&LANGUAGE.into()).unwrap();
		let tree = parser.parse(contents, None).unwrap();
		let root = tree.root_node();
		let mut list_node = root.python_nth_named_child::<0>().unwrap();
		normalize(&mut list_node);
		let first_element = list_node.python_nth_named_child::<0>().expect("first_element");
		let second_element = list_node.python_nth_named_child_matching::<0>("integer").unwrap();
		assert_eq!(
			&contents[first_element.byte_range()],
			&contents[second_element.byte_range()]
		);
	}

	#[test]
	fn test_python_nth_child() {
		use tree_sitter::Parser;
		use tree_sitter_python::LANGUAGE;

		let contents = r#"[
			# A comment
			1,
			# Another comment
			2,
			3,	
		]"#;

		let mut parser = Parser::new();
		parser.set_language(&LANGUAGE.into()).unwrap();
		let tree = parser.parse(contents, None).unwrap();
		let root = tree.root_node();
		let mut list = root.python_nth_named_child::<0>().unwrap();
		normalize(&mut list);
		assert_eq!(list.kind(), "list");

		let first_element = list.python_nth_named_child::<0>().unwrap();
		assert_eq!(&contents[first_element.byte_range()], "1");

		let second_element = list.python_nth_named_child::<1>().unwrap();
		assert_eq!(&contents[second_element.byte_range()], "2");
	}
}
