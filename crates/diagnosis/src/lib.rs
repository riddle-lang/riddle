use annotate_snippets::{AnnotationKind, Group, Level, Renderer, Snippet};
use std::fmt::{Display, Formatter};
use std::path::PathBuf;
use annotate_snippets::renderer::{AnsiColor, Effects, Style};

const WARN_STYLE: Style = AnsiColor::BrightYellow.on_default().effects(Effects::BOLD);
const ERROR_STYLE: Style = AnsiColor::BrightRed.on_default().effects(Effects::BOLD);
const INFO_STYLE: Style = AnsiColor::BrightCyan.on_default().effects(Effects::BOLD);

#[salsa::accumulator]
#[derive(Debug, Clone, Eq, PartialEq)]
pub struct Diagnosis{
    pub message: String,
    pub path: Option<PathBuf>,
    pub range: std::ops::Range<usize>,
    pub level: DiagnosisLevel,
    pub help: Option<String>
}

#[derive(Debug, Clone, Eq, PartialEq)]
pub enum DiagnosisLevel{
    Error,
    Warn,
    Info,
}

impl Display for Diagnosis{
    fn fmt(&self, f: &mut Formatter<'_>) -> std::fmt::Result {
        f.write_str(&render(self.group()))
    }
}

impl Diagnosis{
    pub fn render(&self, source: &str) -> String {
        let mut snippet = Snippet::source(source)
            .annotation(AnnotationKind::Primary.span(self.range.clone()));
        if let Some(path) = &self.path {
            snippet = snippet.path(path.display().to_string());
        }
        render(self.group().element(snippet))
    }

    fn group(&self) -> Group<'_> {
        let level = match self.level {
            DiagnosisLevel::Error => Level::ERROR,
            DiagnosisLevel::Warn => Level::WARNING,
            DiagnosisLevel::Info => Level::INFO,
        };
        let mut group = Group::with_title(level.primary_title(self.message.as_str()));
        if let Some(help) = &self.help {
            group = group.element(Level::HELP.message(help.as_str()));
        }
        group
    }
}

fn render(group: Group<'_>) -> String {
    Renderer::styled()
        .error(ERROR_STYLE)
        .warning(WARN_STYLE)
        .info(INFO_STYLE)
        .render(&[group])
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn display_includes_message_and_help() {
        let diagnosis = Diagnosis {
            message: "unexpected token".into(),
            path: None,
            range: 0..1,
            level: DiagnosisLevel::Error,
            help: Some("remove it".into()),
        };
        let text = diagnosis.to_string();
        assert!(text.contains("unexpected token"));
        assert!(text.contains("remove it"));
    }

    #[test]
    fn render_includes_source_and_path() {
        let diagnosis = Diagnosis {
            message: "unexpected token".into(),
            path: Some("main.rid".into()),
            range: 0..1,
            level: DiagnosisLevel::Error,
            help: None,
        };
        let text = diagnosis.render("let x = ;");
        assert!(text.contains("main.rid"));
        assert!(text.contains("let x = ;"));
    }
}
