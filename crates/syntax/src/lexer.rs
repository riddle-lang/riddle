use crate::SyntaxKind;

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Token {
    pub kind: SyntaxKind,
    pub range: std::ops::Range<usize>,
}

pub fn lex(text: &str) -> Vec<Token> {
    let mut scanner = Scanner::new(text);
    let mut tokens = Vec::new();

    while !scanner.is_at_end() {
        scanner.start = scanner.current;
        let kind = scanner.scan_token();
        tokens.push(scanner.token(kind));
    }

    tokens
}

/// A cursor over the source that only ever moves char by char.
///
/// Following the Crafting Interpreters scanner, every position movement goes
/// through `advance`, so a multi-byte character is consumed as a unit and can
/// never be split across two tokens.
struct Scanner<'a> {
    text: &'a str,
    /// Byte offset where the token currently being scanned begins.
    start: usize,
    /// Byte offset just past the next char to consume.
    current: usize,
}

impl<'a> Scanner<'a> {
    fn new(text: &'a str) -> Self {
        Self {
            text,
            start: 0,
            current: 0,
        }
    }

    fn is_at_end(&self) -> bool {
        self.current >= self.text.len()
    }

    /// Consumes one char and returns it, or `None` at end of input.
    fn advance(&mut self) -> Option<char> {
        let c = self.text[self.current..].chars().next()?;
        self.current += c.len_utf8();
        Some(c)
    }

    /// Returns the next char without consuming it.
    fn peek(&self) -> Option<char> {
        self.text[self.current..].chars().next()
    }

    /// Consumes the next char only when it equals `expected`.
    fn matches(&mut self, expected: char) -> bool {
        if self.peek() == Some(expected) {
            self.advance();
            true
        } else {
            false
        }
    }

    fn token(&self, kind: SyntaxKind) -> Token {
        Token {
            kind,
            range: self.start..self.current,
        }
    }

    /// Consumes one token. Always makes progress: the fallback arm takes a
    /// single char, so `lex` cannot loop forever on unexpected input.
    fn scan_token(&mut self) -> SyntaxKind {
        let c = self.advance().expect("scan_token called at end of input");

        match c {
            ' ' | '\t' | '\r' | '\n' => {
                while matches!(self.peek(), Some(' ' | '\t' | '\r' | '\n')) {
                    self.advance();
                }
                SyntaxKind::Whitespace
            }
            '/' if self.matches('/') => {
                while let Some(c) = self.peek() {
                    if c == '\n' {
                        break;
                    }
                    self.advance();
                }
                SyntaxKind::Comment
            }
            '0'..='9' => {
                while matches!(self.peek(), Some(c) if c.is_ascii_digit()) {
                    self.advance();
                }
                SyntaxKind::IntNumber
            }
            'a'..='z' | 'A'..='Z' | '_' => {
                while matches!(self.peek(), Some(c) if c.is_ascii_alphanumeric() || c == '_') {
                    self.advance();
                }
                match &self.text[self.start..self.current] {
                    "fun" => SyntaxKind::KwFun,
                    "let" => SyntaxKind::KwLet,
                    "i32" => SyntaxKind::I32,
                    _ => SyntaxKind::Ident,
                }
            }
            '"' => {
                while let Some(c) = self.peek() {
                    if c == '"' {
                        break;
                    }
                    self.advance();
                }
                // Consume the closing quote when the string is terminated.
                self.matches('"');
                SyntaxKind::String
            }
            '+' => SyntaxKind::Plus,
            '-' if self.matches('>') => SyntaxKind::Arrow,
            '-' => SyntaxKind::Minus,
            '*' => SyntaxKind::Star,
            '/' => SyntaxKind::Slash,
            '=' => SyntaxKind::Eq,
            '(' => SyntaxKind::LParen,
            ')' => SyntaxKind::RParen,
            '{' => SyntaxKind::LBrace,
            '}' => SyntaxKind::RBrace,
            ';' => SyntaxKind::Semicolon,
            ':' => SyntaxKind::Colon,
            ',' => SyntaxKind::Comma,
            _ => SyntaxKind::ErrorToken,
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Token ranges must tile the input exactly: no gaps, no overlaps, and
    /// every boundary must be a valid char boundary.
    #[test]
    fn tokens_tile_the_input() {
        for text in [
            "fun main() {\n  let x = 1 + 2; // hi\n}\n",
            "fun f() { let s = \"你好\"; }",
            "fun f() { 你 }",
            "fun f() { 😀 }",
            "é",
            "",
            "-->>",
            "\"unterminated",
        ] {
            let tokens = lex(text);
            let mut offset = 0;
            for token in &tokens {
                assert_eq!(token.range.start, offset, "{text:?}: gap or overlap");
                assert!(
                    text.is_char_boundary(token.range.start) && text.is_char_boundary(token.range.end),
                    "{text:?}: token range {:?} splits a char",
                    token.range
                );
                offset = token.range.end;
            }
            assert_eq!(offset, text.len(), "{text:?}: tokens do not cover input");
        }
    }

    /// Each unknown char becomes exactly one `ErrorToken`, never a partial char.
    #[test]
    fn unknown_chars_are_single_error_tokens() {
        let tokens = lex("😀你é");
        assert_eq!(tokens.len(), 3);
        assert!(tokens.iter().all(|t| t.kind == SyntaxKind::ErrorToken));
    }
}
