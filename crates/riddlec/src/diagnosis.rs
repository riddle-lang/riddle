use annotate_snippets::{AnnotationKind, Group, Level, Renderer, Snippet};
use riddle_syntax::{Parse, ParseError};
use std::path::Path;
use annotate_snippets::renderer::{AnsiColor, Effects, Style};

const WARN_STYLE: Style = AnsiColor::BrightYellow.on_default().effects(Effects::BOLD);
const ERROR_STYLE: Style = AnsiColor::BrightRed.on_default().effects(Effects::BOLD);
const INFO_STYLE: Style = AnsiColor::BrightCyan.on_default().effects(Effects::BOLD);

#[derive(Debug, Copy, Clone)]
pub enum DiagnosisKind {
    Error,
    Warn,
    Info,
}

pub fn print_diagnosis(path: &Path, source: &str, parse: &Parse, kind: DiagnosisKind) {
    if parse.ok() {
        return;
    }

    let file = path.display().to_string();
    let groups: Vec<Group> = parse
        .errors()
        .iter()
        .map(|err| render_diagnosis(&file, source, err, kind))
        .collect();

    let renderer = Renderer::styled();
    eprintln!("{}", renderer.render(&groups));
}

pub fn print_text_error(text: &str, kind: DiagnosisKind) {
    let (style, name) = match kind {
        DiagnosisKind::Error => (ERROR_STYLE, "Error"),
        DiagnosisKind::Warn => (WARN_STYLE, "Warn"),
        DiagnosisKind::Info => (INFO_STYLE, "Info"),
    };
    anstream::eprintln!("{style}{name}{style:#}: {text}");
}

/// Render a single error as a Group
fn render_diagnosis<'a>(file: &'a str, source: &'a str, error: &'a ParseError, kind: DiagnosisKind) -> Group<'a> {
    let level = match kind {
        DiagnosisKind::Error => Level::ERROR,
        DiagnosisKind::Warn => Level::WARNING,
        DiagnosisKind::Info => Level::INFO,
    };
    Group::with_title(level.primary_title(&error.message)).element(
        Snippet::source(source)
            .path(file)
            .annotation(AnnotationKind::Primary.span(error.range.clone())),
    )
}
