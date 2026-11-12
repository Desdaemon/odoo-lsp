use std::collections::BTreeMap;
use std::io;
use std::path::Path;
use std::process::Command;
use std::sync::mpsc::{Receiver, TryRecvError};
use std::time::Duration;

use odoo_lsp::lint::{Deny, Level};
use ratatui::crossterm::event::{self, Event, KeyCode, KeyEvent, KeyEventKind, KeyModifiers};
use ratatui::crossterm::execute;
use ratatui::crossterm::terminal::{EnterAlternateScreen, enable_raw_mode};
use ratatui::layout::{Constraint, Layout, Rect};
use ratatui::style::{Color, Style, Stylize};
use ratatui::text::{Line, Span};
use ratatui::widgets::{Block, List, ListItem, ListState, Paragraph};
use ratatui::{DefaultTerminal, Frame};
use tokio::sync::mpsc::UnboundedSender;

use odoo_lsp::ok;

use super::{Finding, Progress, denied_count};

pub enum ScanEvent {
	Progress(Progress),
	Finished,
	Failed(anyhow::Error),
}

pub fn run_findings_browser(
	events: Receiver<ScanEvent>,
	rescans: UnboundedSender<()>,
	deny: Deny,
) -> anyhow::Result<usize> {
	let mut terminal = ratatui::init();
	let mut browser = Browser {
		deny,
		..Browser::default()
	};
	let browsed = browse_until_quit(&mut terminal, &mut browser, &events, &rescans);
	ratatui::restore();
	browsed?;
	match browser.verdict {
		Verdict::Pending => Ok(0),
		Verdict::Finished { denied } => Ok(denied),
		Verdict::Failed(reason) => Err(anyhow::Error::msg(reason)),
	}
}

fn browse_until_quit(
	terminal: &mut DefaultTerminal,
	browser: &mut Browser,
	events: &Receiver<ScanEvent>,
	rescans: &UnboundedSender<()>,
) -> io::Result<()> {
	loop {
		terminal.draw(|frame| browser.render(frame))?;
		loop {
			match events.try_recv() {
				Ok(event) => browser.apply_scan_event(event),
				Err(TryRecvError::Empty) => break,
				Err(TryRecvError::Disconnected) => return Ok(()),
			}
		}
		if !event::poll(Duration::from_millis(100))? {
			continue;
		}
		let Event::Key(key) = event::read()? else {
			continue;
		};
		match key.kind {
			KeyEventKind::Press => {}
			KeyEventKind::Repeat | KeyEventKind::Release => continue,
		}
		let Some(action) = action_of_key(key) else {
			continue;
		};
		browser.notice = None;
		match action {
			Action::Quit => return Ok(()),
			Action::Rescan => {
				browser.restart_scan();
				if rescans.send(()).is_err() {
					return Ok(());
				}
			}
			Action::ToggleGrouping => browser.toggle_grouping(),
			Action::SwitchPane => browser.focus = browser.focus.next_pane(),
			Action::FocusGroups => browser.focus = Pane::Groups,
			Action::FocusFindings => browser.focus = Pane::Findings,
			Action::Open => match browser.focus {
				Pane::Groups => browser.focus = Pane::Findings,
				Pane::Findings => {
					let Some(finding) = browser.selected_finding() else {
						continue;
					};
					ratatui::restore();
					let opened = open_in_editor(finding);
					enable_raw_mode()?;
					execute!(io::stdout(), EnterAlternateScreen)?;
					terminal.clear()?;
					if let Err(err) = opened {
						browser.notice = Some(err.to_string());
					}
				}
			},
			Action::Move(step) => browser.move_cursor(step),
		}
	}
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum Action {
	Quit,
	Rescan,
	ToggleGrouping,
	SwitchPane,
	FocusGroups,
	FocusFindings,
	Open,
	Move(Step),
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum Step {
	Up,
	Down,
}

fn action_of_key(key: KeyEvent) -> Option<Action> {
	if key.modifiers.contains(KeyModifiers::CONTROL) {
		return match key.code {
			KeyCode::Char('c') => Some(Action::Quit),
			_ => None,
		};
	}
	match key.code {
		KeyCode::Char('q') | KeyCode::Esc => Some(Action::Quit),
		KeyCode::Char('r') => Some(Action::Rescan),
		KeyCode::Char('g') => Some(Action::ToggleGrouping),
		KeyCode::Tab => Some(Action::SwitchPane),
		KeyCode::Left | KeyCode::Char('h') => Some(Action::FocusGroups),
		KeyCode::Right | KeyCode::Char('l') => Some(Action::FocusFindings),
		KeyCode::Enter | KeyCode::Char('o') => Some(Action::Open),
		KeyCode::Up | KeyCode::Char('k') => Some(Action::Move(Step::Up)),
		KeyCode::Down | KeyCode::Char('j') => Some(Action::Move(Step::Down)),
		_ => None,
	}
}

#[derive(Default)]
enum Verdict {
	#[default]
	Pending,
	Finished {
		denied: usize,
	},
	Failed(String),
}

#[derive(Default)]
enum Scan {
	#[default]
	Collecting,
	Linting {
		linted: usize,
		files: usize,
	},
	Finished,
	Failed(String),
}

#[derive(Clone, Copy, Default)]
enum Grouping {
	#[default]
	Module,
	Rule,
}

impl Grouping {
	fn next_grouping(self) -> Self {
		match self {
			Grouping::Module => Grouping::Rule,
			Grouping::Rule => Grouping::Module,
		}
	}

	fn grouping_noun(self) -> &'static str {
		match self {
			Grouping::Module => "module",
			Grouping::Rule => "rule",
		}
	}

	fn group_label(self, finding: &Finding) -> String {
		match self {
			Grouping::Module => finding
				.module
				.clone()
				.unwrap_or_else(|| "(outside any module)".to_string()),
			Grouping::Rule => finding.code.clone(),
		}
	}
}

#[derive(Clone, Copy, Default)]
enum Pane {
	#[default]
	Groups,
	Findings,
}

impl Pane {
	fn next_pane(self) -> Self {
		match self {
			Pane::Groups => Pane::Findings,
			Pane::Findings => Pane::Groups,
		}
	}
}

struct Group {
	label: String,
	members: Vec<usize>,
}

fn group_findings(findings: &[Finding], grouping: Grouping) -> Vec<Group> {
	let mut groups = BTreeMap::<String, Vec<usize>>::new();
	for (index, finding) in findings.iter().enumerate() {
		groups.entry(grouping.group_label(finding)).or_default().push(index);
	}
	groups
		.into_iter()
		.map(|(label, members)| Group { label, members })
		.collect()
}

#[derive(Default)]
struct Browser {
	findings: Vec<Finding>,
	grouping: Grouping,
	groups: Vec<Group>,
	focus: Pane,
	group_cursor: ListState,
	finding_cursor: ListState,
	pinned_label: Option<String>,
	scan: Scan,
	notice: Option<String>,
	deny: Deny,
	verdict: Verdict,
}

impl Browser {
	fn apply_scan_event(&mut self, event: ScanEvent) {
		match event {
			ScanEvent::Progress(Progress::Collected { files }) => {
				self.findings.clear();
				self.scan = Scan::Linting { linted: 0, files };
				self.regroup_findings();
			}
			ScanEvent::Progress(Progress::Linted(findings)) => {
				if let Scan::Linting { linted, .. } = &mut self.scan {
					*linted += 1;
				}
				if findings.is_empty() {
					return;
				}
				self.findings.extend(findings);
				self.regroup_findings();
			}
			ScanEvent::Finished => {
				self.scan = Scan::Finished;
				self.verdict = Verdict::Finished {
					denied: denied_count(&self.findings, self.deny),
				};
			}
			ScanEvent::Failed(err) => {
				self.scan = Scan::Failed(err.to_string());
				self.verdict = Verdict::Failed(err.to_string());
			}
		}
	}

	fn restart_scan(&mut self) {
		self.scan = Scan::Collecting;
	}

	fn toggle_grouping(&mut self) {
		self.grouping = self.grouping.next_grouping();
		self.pinned_label = None;
		self.regroup_findings();
	}

	fn regroup_findings(&mut self) {
		let previous_label = self.selected_group().map(|group| group.label.clone());
		self.groups = group_findings(&self.findings, self.grouping);
		let pinned =
			(self.pinned_label.as_ref()).and_then(|label| self.groups.iter().position(|group| &group.label == label));
		let first = if self.groups.is_empty() { None } else { Some(0) };
		self.group_cursor.select(pinned.or(first));
		if self.pinned_label.is_none() {
			self.pinned_label = self.selected_group().map(|group| group.label.clone());
		}
		let stayed =
			previous_label.is_some_and(|label| self.selected_group().is_some_and(|group| group.label == label));
		if !stayed {
			self.reset_finding_cursor();
		}
	}

	fn reset_finding_cursor(&mut self) {
		let first = self
			.selected_group()
			.and_then(|group| if group.members.is_empty() { None } else { Some(0) });
		self.finding_cursor.select(first);
	}

	fn selected_group(&self) -> Option<&Group> {
		self.groups.get(self.group_cursor.selected()?)
	}

	fn selected_finding(&self) -> Option<&Finding> {
		let index = *self.selected_group()?.members.get(self.finding_cursor.selected()?)?;
		self.findings.get(index)
	}

	fn move_cursor(&mut self, step: Step) {
		match self.focus {
			Pane::Groups => {
				step_cursor(&mut self.group_cursor, self.groups.len(), step);
				self.pinned_label = self.selected_group().map(|group| group.label.clone());
				self.reset_finding_cursor();
			}
			Pane::Findings => {
				let len = self.selected_group().map_or(0, |group| group.members.len());
				step_cursor(&mut self.finding_cursor, len, step);
			}
		}
	}

	fn render(&mut self, frame: &mut Frame) {
		let [header, body, footer] =
			Layout::vertical([Constraint::Length(1), Constraint::Min(0), Constraint::Length(1)]).areas(frame.area());
		let [groups, findings] =
			Layout::horizontal([Constraint::Percentage(30), Constraint::Percentage(70)]).areas(body);
		frame.render_widget(self.header_line(), header);
		self.render_groups(frame, groups);
		self.render_findings(frame, findings);
		frame.render_widget(self.footer_line(), footer);
	}

	fn header_line(&self) -> Line<'_> {
		let mut errors = 0;
		let mut warnings = 0;
		let mut pedantic = 0;
		for finding in &self.findings {
			match finding.level {
				Level::Error => errors += 1,
				Level::Warning => warnings += 1,
				Level::Pedantic => pedantic += 1,
			}
		}
		let mut spans = vec![
			Span::from("odoo-lsp check · ").bold(),
			Span::from(format!("{errors} errors")).fg(level_color(Level::Error)),
			Span::from(", "),
			Span::from(format!("{warnings} warnings")).fg(level_color(Level::Warning)),
			Span::from(", "),
			Span::from(format!("{pedantic} pedantic")).fg(level_color(Level::Pedantic)),
			Span::from(format!(" · by {}", self.grouping.grouping_noun())),
		];
		match &self.scan {
			Scan::Collecting => spans.push(Span::from(" · indexing…").yellow()),
			Scan::Linting { linted, files } => {
				spans.push(Span::from(format!(" · scanning {linted}/{files} files")).yellow())
			}
			Scan::Finished => {}
			Scan::Failed(reason) => spans.push(Span::from(format!(" · scan failed: {reason}")).red()),
		}
		Line::from(spans)
	}

	fn footer_line(&self) -> Line<'static> {
		if let Some(notice) = &self.notice {
			return Line::from(notice.clone()).red();
		}
		let toggle = match self.grouping {
			Grouping::Module => " group by rule  ",
			Grouping::Rule => " group by module  ",
		};
		Line::from(vec![
			Span::from("r").bold(),
			Span::from(" rescan  "),
			Span::from("g").bold(),
			Span::from(toggle),
			Span::from("tab").bold(),
			Span::from(" switch pane  "),
			Span::from("↑↓").bold(),
			Span::from(" move  "),
			Span::from("enter").bold(),
			Span::from(" open  "),
			Span::from("q").bold(),
			Span::from(" quit"),
		])
		.dim()
	}

	fn render_groups(&mut self, frame: &mut Frame, area: Rect) {
		let items = self.groups.iter().map(|group| {
			ListItem::new(Line::from(vec![
				Span::from(group.label.clone()),
				Span::from(format!(" ({})", group.members.len())).dim(),
			]))
		});
		let block = pane_block(format!("{}s", self.grouping.grouping_noun()), self.focus, Pane::Groups);
		let list = List::new(items).block(block).highlight_style(Style::new().reversed());
		frame.render_stateful_widget(list, area, &mut self.group_cursor);
	}

	fn render_findings(&mut self, frame: &mut Frame, area: Rect) {
		let (title, items) = match self.selected_group() {
			Some(group) => {
				let items = (group.members.iter())
					.map(|&index| finding_list_item(&self.findings[index]))
					.collect::<Vec<_>>();
				(group.label.clone(), items)
			}
			None => ("findings".to_string(), vec![]),
		};
		let block = pane_block(title, self.focus, Pane::Findings);
		let list = List::new(items).block(block).highlight_style(Style::new().reversed());
		frame.render_stateful_widget(list, area, &mut self.finding_cursor);
		if self.findings.is_empty() {
			let placeholder = match self.scan {
				Scan::Collecting | Scan::Linting { .. } => "scanning…",
				Scan::Finished => "no findings",
				Scan::Failed(_) => "no findings to show",
			};
			let inner = area.inner(ratatui::layout::Margin::new(2, 1));
			frame.render_widget(Paragraph::new(placeholder).dim(), inner);
		}
	}
}

fn open_in_editor(finding: &Finding) -> anyhow::Result<()> {
	let editor = (std::env::var("VISUAL").ok())
		.or_else(|| std::env::var("EDITOR").ok())
		.filter(|editor| !editor.trim().is_empty())
		.ok_or_else(|| anyhow::anyhow!("set $VISUAL or $EDITOR to open findings"))?;
	let (program, arguments) = ok!(
		editor_invocation(&editor, &finding.path, finding.line, finding.column),
		"$EDITOR is empty"
	);
	let status = Command::new(&program).args(&arguments).status()?;
	if !status.success() {
		anyhow::bail!("{program} exited with {status}");
	}
	Ok(())
}

enum CursorSyntax {
	PathLineColumn,
	PlusLineColumn,
	PlusLineCommaColumn,
	VimCursor,
	GotoFlag,
	PlusLine,
}

impl CursorSyntax {
	fn for_editor_program(program: &str) -> Self {
		let name = Path::new(program)
			.file_name()
			.and_then(|name| name.to_str())
			.unwrap_or(program);
		match name {
			"hx" | "helix" | "subl" | "zed" => CursorSyntax::PathLineColumn,
			"emacs" | "emacsclient" | "micro" | "kak" => CursorSyntax::PlusLineColumn,
			"nano" => CursorSyntax::PlusLineCommaColumn,
			"vi" | "vim" | "nvim" | "gvim" => CursorSyntax::VimCursor,
			"code" | "codium" | "code-insiders" => CursorSyntax::GotoFlag,
			_ => CursorSyntax::PlusLine,
		}
	}

	fn editor_arguments(&self, path: &str, line: u32, column: u32) -> Vec<String> {
		match self {
			CursorSyntax::PathLineColumn => vec![format!("{path}:{line}:{column}")],
			CursorSyntax::PlusLineColumn => vec![format!("+{line}:{column}"), path.to_string()],
			CursorSyntax::PlusLineCommaColumn => vec![format!("+{line},{column}"), path.to_string()],
			CursorSyntax::VimCursor => vec![format!("+call cursor({line}, {column})"), path.to_string()],
			CursorSyntax::GotoFlag => vec!["--goto".to_string(), format!("{path}:{line}:{column}")],
			CursorSyntax::PlusLine => vec![format!("+{line}"), path.to_string()],
		}
	}
}

fn editor_invocation(editor: &str, path: &Path, line: u32, column: u32) -> Option<(String, Vec<String>)> {
	let mut words = editor.split_whitespace();
	let program = words.next()?.to_string();
	let mut arguments = words.map(ToString::to_string).collect::<Vec<_>>();
	let path = path.to_string_lossy();
	arguments.extend(CursorSyntax::for_editor_program(&program).editor_arguments(&path, line, column));
	Some((program, arguments))
}

fn step_cursor(cursor: &mut ListState, len: usize, step: Step) {
	let Some(last) = len.checked_sub(1) else {
		cursor.select(None);
		return;
	};
	let current = cursor.selected().unwrap_or(0).min(last);
	let next = match step {
		Step::Up => current.saturating_sub(1),
		Step::Down => (current + 1).min(last),
	};
	cursor.select(Some(next));
}

fn pane_block(title: String, focus: Pane, pane: Pane) -> Block<'static> {
	let focused = match (focus, pane) {
		(Pane::Groups, Pane::Groups) | (Pane::Findings, Pane::Findings) => true,
		(Pane::Groups, Pane::Findings) | (Pane::Findings, Pane::Groups) => false,
	};
	let border = if focused {
		Style::new().cyan()
	} else {
		Style::new().dark_gray()
	};
	Block::bordered().title(format!(" {title} ")).border_style(border)
}

fn finding_list_item(finding: &Finding) -> ListItem<'static> {
	ListItem::new(Line::from(vec![
		Span::from(format!(
			"{}:{}:{} ",
			finding.path.display(),
			finding.line,
			finding.column
		))
		.dim(),
		Span::from(finding.level.to_string()).fg(level_color(finding.level)),
		Span::from(format!("[{}] ", finding.code)),
		Span::from(finding.message.clone()),
	]))
}

fn level_color(level: Level) -> Color {
	match level {
		Level::Error => Color::Red,
		Level::Warning => Color::Yellow,
		Level::Pedantic => Color::Blue,
	}
}

#[cfg(test)]
mod tests {
	use super::*;
	use ratatui::Terminal;
	use ratatui::backend::TestBackend;
	use std::path::PathBuf;

	fn sample_finding(module: Option<&str>, code: &str, level: Level) -> Finding {
		Finding {
			path: PathBuf::from("gauge/models.py"),
			module: module.map(ToString::to_string),
			line: 3,
			column: 9,
			level,
			code: code.to_string(),
			message: format!("{code} here"),
		}
	}

	fn sample_findings() -> Vec<Finding> {
		vec![
			sample_finding(Some("gauge"), "unknown-model", Level::Error),
			sample_finding(Some("dial"), "missing-xml-id", Level::Warning),
			sample_finding(None, "unknown-model", Level::Error),
			sample_finding(Some("gauge"), "mapped-ids", Level::Pedantic),
		]
	}

	fn replay_scan(browser: &mut Browser, findings: Vec<Finding>) {
		browser.apply_scan_event(ScanEvent::Progress(Progress::Collected { files: findings.len() }));
		for finding in findings {
			browser.apply_scan_event(ScanEvent::Progress(Progress::Linted(vec![finding])));
		}
		browser.apply_scan_event(ScanEvent::Finished);
	}

	fn selected_label(browser: &Browser) -> Option<&str> {
		browser.selected_group().map(|group| group.label.as_str())
	}

	fn labels_and_sizes(groups: &[Group]) -> Vec<(&str, usize)> {
		groups
			.iter()
			.map(|group| (group.label.as_str(), group.members.len()))
			.collect()
	}

	#[test]
	fn groups_by_module_with_a_bucket_for_strays() {
		let groups = group_findings(&sample_findings(), Grouping::Module);
		assert_eq!(
			labels_and_sizes(&groups),
			[("(outside any module)", 1), ("dial", 1), ("gauge", 2)]
		);
	}

	#[test]
	fn groups_by_rule_code() {
		let groups = group_findings(&sample_findings(), Grouping::Rule);
		assert_eq!(
			labels_and_sizes(&groups),
			[("mapped-ids", 1), ("missing-xml-id", 1), ("unknown-model", 2)]
		);
	}

	#[test]
	fn maps_keys_to_actions() {
		let press = |code| KeyEvent::new(code, KeyModifiers::NONE);
		assert_eq!(action_of_key(press(KeyCode::Char('r'))), Some(Action::Rescan));
		assert_eq!(action_of_key(press(KeyCode::Char('g'))), Some(Action::ToggleGrouping));
		assert_eq!(action_of_key(press(KeyCode::Char('j'))), Some(Action::Move(Step::Down)));
		assert_eq!(action_of_key(press(KeyCode::Esc)), Some(Action::Quit));
		assert_eq!(
			action_of_key(KeyEvent::new(KeyCode::Char('c'), KeyModifiers::CONTROL)),
			Some(Action::Quit)
		);
		assert_eq!(
			action_of_key(KeyEvent::new(KeyCode::Char('r'), KeyModifiers::CONTROL)),
			None
		);
	}

	#[test]
	fn rescan_keeps_the_selected_group() {
		let mut browser = Browser::default();
		replay_scan(&mut browser, sample_findings());
		browser.move_cursor(Step::Down);
		browser.move_cursor(Step::Down);
		assert_eq!(selected_label(&browser), Some("gauge"));
		browser.restart_scan();
		replay_scan(&mut browser, sample_findings().split_off(1));
		assert_eq!(selected_label(&browser), Some("gauge"));
		assert_eq!(browser.selected_group().map(|group| group.members.len()), Some(1));
		assert_eq!(browser.finding_cursor.selected(), Some(0));
	}

	#[test]
	fn streamed_groups_do_not_move_the_selection() {
		let mut browser = Browser::default();
		let mut findings = sample_findings();
		findings.rotate_left(1);
		browser.apply_scan_event(ScanEvent::Progress(Progress::Collected { files: 4 }));
		browser.apply_scan_event(ScanEvent::Progress(Progress::Linted(vec![findings.pop().unwrap()])));
		assert_eq!(selected_label(&browser), Some("gauge"));
		browser.focus = Pane::Findings;
		for finding in findings {
			browser.apply_scan_event(ScanEvent::Progress(Progress::Linted(vec![finding])));
		}
		assert_eq!(selected_label(&browser), Some("gauge"));
		browser.move_cursor(Step::Down);
		browser.apply_scan_event(ScanEvent::Progress(Progress::Linted(vec![sample_finding(
			Some("aaa"),
			"unknown-model",
			Level::Error,
		)])));
		assert_eq!(selected_label(&browser), Some("gauge"));
		assert_eq!(browser.finding_cursor.selected(), Some(1));
	}

	#[test]
	fn verdict_comes_from_the_last_finished_scan() {
		let mut browser = Browser {
			deny: Deny::Warnings,
			..Browser::default()
		};
		assert!(matches!(browser.verdict, Verdict::Pending));
		replay_scan(&mut browser, sample_findings());
		assert!(matches!(browser.verdict, Verdict::Finished { denied: 3 }));
		browser.restart_scan();
		browser.apply_scan_event(ScanEvent::Progress(Progress::Collected { files: 4 }));
		assert!(matches!(browser.verdict, Verdict::Finished { denied: 3 }));
		browser.apply_scan_event(ScanEvent::Failed(anyhow::anyhow!("gone")));
		assert!(matches!(browser.verdict, Verdict::Failed(_)));
	}

	#[test]
	fn places_the_cursor_in_each_editor_syntax() {
		let path = Path::new("gauge/models.py");
		let invocation = |editor| editor_invocation(editor, path, 12, 5).unwrap();
		let owned = |program: &str, arguments: &[&str]| {
			(
				program.to_string(),
				arguments.iter().map(ToString::to_string).collect::<Vec<_>>(),
			)
		};
		assert_eq!(invocation("helix"), owned("helix", &["gauge/models.py:12:5"]));
		assert_eq!(
			invocation("/usr/bin/hx"),
			owned("/usr/bin/hx", &["gauge/models.py:12:5"])
		);
		assert_eq!(
			invocation("nvim"),
			owned("nvim", &["+call cursor(12, 5)", "gauge/models.py"])
		);
		assert_eq!(invocation("nano"), owned("nano", &["+12,5", "gauge/models.py"]));
		assert_eq!(
			invocation("emacsclient -t"),
			owned("emacsclient", &["-t", "+12:5", "gauge/models.py"])
		);
		assert_eq!(
			invocation("code --wait"),
			owned("code", &["--wait", "--goto", "gauge/models.py:12:5"])
		);
		assert_eq!(invocation("ed"), owned("ed", &["+12", "gauge/models.py"]));
		assert_eq!(editor_invocation("  ", path, 1, 1), None);
	}

	#[test]
	fn enter_opens_the_finding_under_the_cursor() {
		assert_eq!(
			action_of_key(KeyEvent::new(KeyCode::Enter, KeyModifiers::NONE)),
			Some(Action::Open)
		);
		let mut browser = Browser::default();
		replay_scan(&mut browser, sample_findings());
		assert_eq!(
			browser.selected_finding().map(|finding| finding.code.as_str()),
			Some("unknown-model")
		);
	}

	#[test]
	fn reports_progress_while_linting() {
		let mut browser = Browser::default();
		browser.apply_scan_event(ScanEvent::Progress(Progress::Collected { files: 3 }));
		browser.apply_scan_event(ScanEvent::Progress(Progress::Linted(vec![])));
		let screen = render_screen(&mut browser);
		assert!(screen.contains("· scanning 1/3 files"), "{screen}");
	}

	#[test]
	fn cursor_stops_at_both_ends() {
		let mut browser = Browser::default();
		replay_scan(&mut browser, sample_findings());
		for _ in 0..5 {
			browser.move_cursor(Step::Up);
		}
		assert_eq!(browser.group_cursor.selected(), Some(0));
		for _ in 0..5 {
			browser.move_cursor(Step::Down);
		}
		assert_eq!(browser.group_cursor.selected(), Some(2));
	}

	#[test]
	fn failed_rescan_keeps_the_last_findings() {
		let mut browser = Browser::default();
		replay_scan(&mut browser, sample_findings());
		browser.apply_scan_event(ScanEvent::Failed(anyhow::anyhow!("no addons to index")));
		assert_eq!(browser.findings.len(), 4);
		assert!(matches!(browser.scan, Scan::Failed(_)));
	}

	fn render_screen(browser: &mut Browser) -> String {
		let mut terminal = Terminal::new(TestBackend::new(100, 8)).unwrap();
		terminal.draw(|frame| browser.render(frame)).unwrap();
		let buffer = terminal.backend().buffer();
		(0..buffer.area.height)
			.map(|row| {
				(0..buffer.area.width)
					.map(|column| buffer[(column, row)].symbol())
					.collect::<String>()
			})
			.collect::<Vec<_>>()
			.join("\n")
	}

	#[test]
	fn renders_groups_and_the_selected_findings() {
		let mut browser = Browser::default();
		replay_scan(&mut browser, sample_findings());
		browser.move_cursor(Step::Down);
		browser.move_cursor(Step::Down);
		let screen = render_screen(&mut browser);
		assert!(
			screen.contains("2 errors, 1 warnings, 1 pedantic · by module"),
			"{screen}"
		);
		assert!(screen.contains("gauge (2)"), "{screen}");
		assert!(
			screen.contains("gauge/models.py:3:9 pedantic[mapped-ids] mapped-ids here"),
			"{screen}"
		);
		assert!(screen.contains("g group by rule"), "{screen}");
	}

	#[test]
	fn renders_the_scan_in_progress() {
		let screen = render_screen(&mut Browser::default());
		assert!(screen.contains("· indexing…"), "{screen}");
	}
}
