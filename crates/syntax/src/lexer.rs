use logos::Logos;
use crate::SyntaxKind;

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Token {
    pub kind: SyntaxKind,
    pub range: std::ops::Range<usize>,
}

pub fn tokenize(src: &str) -> Vec<Token> {
    SyntaxKind::lexer(src)
        .spanned()
        .map(|(res, span)| {
            let kind = res.unwrap_or(SyntaxKind::ErrorToken);
            Token { kind, range: span.start..span.end }
        })
        .collect()
}