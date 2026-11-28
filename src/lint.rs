use std::borrow::Cow;
use std::fmt;

use ropey::RopeSlice;
use serde::{Deserialize, Serialize};
use tower_lsp_server::ls_types::{Diagnostic, DiagnosticSeverity, NumberOrString, Range};

use crate::model::PropertyKind;
use crate::prelude::LINE_TYPE;

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Level {
	Error,
	Warning,
	Pedantic,
}

#[derive(Clone, Copy, Debug, Default, Serialize, Deserialize)]
#[serde(rename_all = "lowercase")]
pub enum Ruleset {
	#[default]
	Default,
	Pedantic,
}

#[derive(Clone, Copy, Debug, Default)]
pub enum Deny {
	#[default]
	Errors,
	Warnings,
	Pedantic,
}

#[derive(Clone, Copy, Debug, Default)]
pub struct Strictness {
	pub ruleset: Ruleset,
	pub deny: Deny,
}

pub enum Rule<'a> {
	MissingXmlId(&'a str),
	MissingDependency {
		owner: &'a str,
		module: &'a str,
	},
	UnknownModel(&'a str),
	UnknownMember {
		model: &'a str,
		kind: PropertyKind,
		member: &'a str,
	},
	MixinMember {
		model: &'a str,
		mixin: &'a str,
		method: &'a str,
		member: &'a str,
	},
	UnresolvedImport(&'a str),
	DottedAccess,
	NonRelational(&'a str),
	UnavailableModule(&'a str),
	MappedIds,
}

impl Rule<'_> {
	pub fn code(&self) -> &'static str {
		match self {
			Rule::MissingXmlId(_) => "missing-xml-id",
			Rule::MissingDependency { .. } => "missing-dependency",
			Rule::UnknownModel(_) => "unknown-model",
			Rule::UnknownMember { .. } => "unknown-member",
			Rule::MixinMember { .. } => "mixin-member",
			Rule::UnresolvedImport(_) => "unresolved-import",
			Rule::DottedAccess => "dotted-access",
			Rule::NonRelational(_) => "non-relational",
			Rule::UnavailableModule(_) => "unavailable-module",
			Rule::MappedIds => "mapped-ids",
		}
	}

	pub fn level(&self) -> Level {
		match self {
			Rule::UnknownModel(_)
			| Rule::UnknownMember { .. }
			| Rule::MixinMember { .. }
			| Rule::UnresolvedImport(_)
			| Rule::DottedAccess
			| Rule::NonRelational(_)
			| Rule::UnavailableModule(_) => Level::Error,
			Rule::MissingXmlId(_) | Rule::MissingDependency { .. } => Level::Warning,
			Rule::MappedIds => Level::Pedantic,
		}
	}

	fn message(&self) -> String {
		match self {
			Rule::MissingXmlId(xml_id) => format!("No XML record with ID `{xml_id}` found"),
			Rule::MissingDependency { owner, module } => format!("`{owner}` is not a dependency of `{module}`"),
			Rule::UnknownModel(model) => format!("`{model}` is not a valid model name"),
			Rule::UnknownMember { model, kind, member } => {
				let noun = match kind {
					PropertyKind::Field => "field",
					PropertyKind::Method => "method",
					PropertyKind::Property => "property",
					PropertyKind::ClassAttribute => "class attribute",
				};
				format!("Model `{model}` has no {noun} `{member}`")
			}
			Rule::MixinMember {
				model,
				mixin,
				method,
				member,
			} => format!("`{mixin}.{method}` uses `{member}`, which model `{model}` lacks"),
			Rule::UnresolvedImport(name) => format!("Cannot resolve import '{name}'"),
			Rule::DottedAccess => "Dotted access is not supported in this context".to_string(),
			Rule::NonRelational(field) => format!("`{field}` is not a relational field"),
			Rule::UnavailableModule(module) => format!("Module '{module}' is not available in your path"),
			Rule::MappedIds => "Use `.ids` instead of `.mapped('id')`".to_string(),
		}
	}

	pub fn diagnostic_at(&self, range: Range) -> Diagnostic {
		Diagnostic {
			range,
			severity: Some(self.level().severity()),
			code: Some(NumberOrString::String(self.code().to_string())),
			message: self.message(),
			..Default::default()
		}
	}
}

impl Level {
	fn severity(self) -> DiagnosticSeverity {
		match self {
			Level::Error => DiagnosticSeverity::ERROR,
			Level::Warning => DiagnosticSeverity::WARNING,
			Level::Pedantic => DiagnosticSeverity::INFORMATION,
		}
	}

	pub fn from_severity(severity: DiagnosticSeverity) -> Option<Self> {
		match severity {
			DiagnosticSeverity::ERROR => Some(Level::Error),
			DiagnosticSeverity::WARNING => Some(Level::Warning),
			DiagnosticSeverity::INFORMATION => Some(Level::Pedantic),
			_ => None,
		}
	}
}

impl fmt::Display for Level {
	fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
		f.write_str(match self {
			Level::Error => "error",
			Level::Warning => "warning",
			Level::Pedantic => "pedantic",
		})
	}
}

impl Ruleset {
	fn includes_level(self, level: Level) -> bool {
		match self {
			Ruleset::Default => match level {
				Level::Error | Level::Warning => true,
				Level::Pedantic => false,
			},
			Ruleset::Pedantic => true,
		}
	}

	pub fn merge(self, incoming: Ruleset) -> Ruleset {
		match self {
			Ruleset::Default => incoming,
			Ruleset::Pedantic => Ruleset::Pedantic,
		}
	}
}

impl Deny {
	pub fn denies_level(self, level: Level) -> bool {
		match self {
			Deny::Errors => match level {
				Level::Error => true,
				Level::Warning | Level::Pedantic => false,
			},
			Deny::Warnings => match level {
				Level::Error | Level::Warning => true,
				Level::Pedantic => false,
			},
			Deny::Pedantic => true,
		}
	}
}

impl Strictness {
	pub fn retain_reported_diagnostics(self, diagnostics: &mut Vec<Diagnostic>, rope: RopeSlice<'_>) {
		diagnostics.retain(|diagnostic| self.reports_diagnostic(diagnostic, rope));
	}

	fn reports_diagnostic(self, diagnostic: &Diagnostic, rope: RopeSlice<'_>) -> bool {
		let Some(level) = diagnostic.severity.and_then(Level::from_severity) else {
			return true;
		};
		self.ruleset.includes_level(level) && (self.deny.denies_level(level) || !suppressed_by_noqa(diagnostic, rope))
	}
}

fn suppressed_by_noqa(diagnostic: &Diagnostic, rope: RopeSlice<'_>) -> bool {
	let code = match &diagnostic.code {
		Some(NumberOrString::String(code)) => code,
		Some(NumberOrString::Number(_)) | None => return false,
	};
	let Some(line) = rope.get_line(diagnostic.range.start.line as usize, LINE_TYPE) else {
		return false;
	};
	noqa_codes(&Cow::from(line)).any(|listed| listed == code)
}

fn noqa_codes(line: &str) -> impl Iterator<Item = &str> {
	let comment = line.rsplit_once('#').map_or("", |(_, comment)| comment);
	(comment.trim_start().strip_prefix("noqa:").into_iter())
		.flat_map(|codes| codes.split(','))
		.map(str::trim)
}
