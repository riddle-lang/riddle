mod lexer;
mod parser;
mod syntax_kind;

pub use syntax_kind::SyntaxKind;

use crate::lexer::lex;
use rowan::{GreenNode, Language, TextRange, TextSize};

/// 语言标识
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum RiddleLang {}

impl Language for RiddleLang {
    type Kind = SyntaxKind;

    fn kind_from_raw(raw: rowan::SyntaxKind) -> Self::Kind {
        SyntaxKind::from_raw(raw)
    }

    fn kind_to_raw(kind: Self::Kind) -> rowan::SyntaxKind {
        kind.to_raw()
    }
}

pub type SyntaxNode = rowan::SyntaxNode<RiddleLang>;
pub type SyntaxToken = rowan::SyntaxToken<RiddleLang>;
pub type SyntaxElement = rowan::SyntaxElement<RiddleLang>;

#[derive(Debug, Clone)]
pub struct TextEdit {
    pub delete: std::ops::Range<usize>,
    pub insert: String,
}

impl TextEdit {
    /// Get the offset caused by the edit
    pub fn delta(&self) -> isize {
        self.insert.len() as isize - (self.delete.end - self.delete.start) as isize
    }

    pub fn range(&self) -> TextRange {
        TextRange::new(
            (self.delete.start as u32).into(),
            (self.delete.end as u32).into(),
        )
    }
}

fn byte_range(r: TextRange) -> std::ops::Range<usize> {
    u32::from(r.start()) as usize..u32::from(r.end()) as usize
}

/// Apply an edit to get new text
pub fn splice_str(text: &str, edit: &TextEdit) -> String {
    let mut out = String::with_capacity(text.len() + edit.insert.len());
    out.push_str(&text[..edit.delete.start]);
    out.push_str(&edit.insert);
    out.push_str(&text[edit.delete.end..]);
    out
}

fn shift_covered(range: TextRange, edit: &TextEdit) -> TextRange {
    debug_assert!(TextSize::from(edit.delete.start as u32) >= range.start());
    debug_assert!(TextSize::from(edit.delete.end as u32) <= range.end());
    let new_end = (u32::from(range.end()) as isize + edit.delta()) as u32;
    TextRange::new(range.start(), new_end.into())
}

/// 一次解析的结果
#[derive(Debug, Clone)]
pub struct Parse {
    green: GreenNode,
    errors: Vec<ParseError>,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ParseError {
    pub message: String,
    /// 字节偏移范围
    pub range: std::ops::Range<usize>,
}

impl Parse {
    pub fn syntax_node(&self) -> SyntaxNode {
        SyntaxNode::new_root(self.green.clone())
    }

    pub fn errors(&self) -> &[ParseError] {
        &self.errors
    }

    pub fn ok(&self) -> bool {
        self.errors.is_empty()
    }

    pub fn reparse(&self, old_text: &str, edit: &TextEdit) -> (Parse, bool) {
        if let Some(p) = self.reparse_trivia_token(edit) {
            return (p, false);
        }
        (self.reparse_subtree(old_text, edit), true)
    }

    /// If the character being edited is a trivia-token, it will have no effect on the meaning.
    fn reparse_trivia_token(&self, edit: &TextEdit) -> Option<Parse> {
        let root = self.syntax_node();
        let token = match root.covering_element(edit.range()) {
            SyntaxElement::Token(t) => t,
            SyntaxElement::Node(_) => return None,
        };
        if token.kind() != SyntaxKind::Whitespace && token.kind() != SyntaxKind::Comment {
            return None;
        }
        let t_start = byte_range(token.text_range()).start;
        let local = TextEdit {
            delete: (edit.delete.start - t_start)..(edit.delete.end - t_start),
            insert: edit.insert.clone(),
        };
        let new_text = splice_str(token.text(), &local);
        if !new_text.chars().all(char::is_whitespace) {
            return None;
        }

        // Removing the last bit of whitespace or punctuation between two tokens
        // can merge them into one (`fun` + `main` -> `funmain`), which changes
        // token boundaries and therefore needs a real re-lex. Only keep the
        // fast path when the replacement still separates its neighbors.
        if new_text.is_empty() && Self::separates_neighbours(&token) {
            return None;
        }

        // Whitespace that shrank to nothing must be removed, not kept as a
        // zero-length token: a fresh lex of the new text emits no such token,
        // so leaving one behind would make the incremental tree differ from a
        // full parse.
        let new_root = if new_text.is_empty() {
            let parent = token.parent()?;
            let idx = token.index();
            let pruned = parent.green().remove_child(idx);
            parent.replace_with(pruned)
        } else {
            token.replace_with(rowan::GreenToken::new(token.kind().to_raw(), &new_text))
        };

        Some(Parse {
            green: new_root,
            errors: self.errors.clone(),
        })
    }

    /// True when the token sits between two neighbors that would lex as a
    /// single token if the token's text were deleted.
    fn separates_neighbours(token: &SyntaxToken) -> bool {
        let attach = |kind: SyntaxKind| {
            matches!(
                kind,
                SyntaxKind::Ident
                    | SyntaxKind::IntNumber
                    | SyntaxKind::KwFun
                    | SyntaxKind::KwLet
                    | SyntaxKind::I32
            )
        };
        let prev = token.prev_token().filter(|t| !t.kind().is_trivia());
        let next = token.next_token().filter(|t| !t.kind().is_trivia());
        match (prev, next) {
            (Some(p), Some(n)) => {
                (attach(p.kind()) && attach(n.kind()))
                    || (p.kind() == SyntaxKind::Minus && n.kind() == SyntaxKind::Arrow)
            }
            _ => false,
        }
    }

    /// Try to find a safe ancestor node
    fn safe_ancestor(mut node: SyntaxNode) -> SyntaxNode {
        loop {
            match node.kind() {
                SyntaxKind::Block | SyntaxKind::Function | SyntaxKind::SourceFile => return node,
                _ => match node.parent() {
                    Some(p) => node = p,
                    None => return node,
                },
            }
        }
    }

    fn merge_errors(
        old: &[ParseError],
        new: &[ParseError],
        old_region: TextRange,
        new_region: TextRange,
    ) -> Vec<ParseError> {
        let delta = u32::from(new_region.end()) as isize - u32::from(old_region.end()) as isize;
        let mut out = vec![];

        for e in old {
            let start = TextSize::from(e.range.start as u32);
            let end = TextSize::from(e.range.end as u32);

            if start >= old_region.start() && end <= old_region.end() {
                continue;
            }

            let shift = if start >= old_region.end() { delta } else { 0 };
            out.push(ParseError {
                message: e.message.clone(),
                range: ((u32::from(start) as isize + shift) as usize)
                    ..((u32::from(end) as isize + shift) as usize),
            })
        }

        let base = u32::from(new_region.start()) as usize;

        for e in new {
            out.push(ParseError {
                message: e.message.clone(),
                range: (e.range.start + base)..(e.range.end + base),
            })
        }

        out
    }

    fn reparse_subtree(&self, old_text: &str, edit: &TextEdit) -> Parse {
        let root = self.syntax_node();
        // 定位
        let hit = match root.covering_element(edit.range()) {
            SyntaxElement::Node(n) => n,
            SyntaxElement::Token(t) => t.parent().unwrap_or_else(|| root.clone()),
        };
        let target = Self::safe_ancestor(hit);

        let new_text = splice_str(old_text, edit);

        let kind = match target.kind() {
            SyntaxKind::SourceFile => return parse(&new_text),
            SyntaxKind::Function => RegionKind::Function,
            SyntaxKind::Block => RegionKind::Block,
            _ => return parse(&new_text),
        };

        // A region may only be reparsed in isolation when the edit stays inside
        // it. An edit touching a boundary can create siblings — a new `fun`
        // before the node, or a `}` that closes the block early — which a
        // single-region parse cannot see and would misfile as trailing junk.
        let tr = target.text_range();
        let touches_boundary = edit.delete.start <= usize::from(tr.start())
            || edit.delete.end >= usize::from(tr.end());
        if touches_boundary {
            return parse(&new_text);
        }

        let new_t = shift_covered(tr, edit);
        let region = &new_text[byte_range(new_t)];

        let region_parse = region_parse(kind, region);
        let new_root = target.replace_with(region_parse.green.clone());

        let errors = Self::merge_errors(
            &self.errors,
            region_parse.errors(),
            target.text_range(),
            new_t,
        );

        Parse {
            green: new_root,
            errors,
        }
    }
}

#[derive(Debug, Clone, Copy)]
pub enum RegionKind {
    Function,
    Block,
}

impl Into<SyntaxKind> for RegionKind {
    fn into(self) -> SyntaxKind {
        match self {
            RegionKind::Function => SyntaxKind::Function,
            RegionKind::Block => SyntaxKind::Block,
        }
    }
}

#[derive(Debug, Clone)]
pub struct RegionParse {
    green: GreenNode,
    errors: Vec<ParseError>,
}

impl RegionParse {
    pub fn green(&self) -> &GreenNode {
        &self.green
    }

    pub fn syntax_node(&self) -> SyntaxNode {
        SyntaxNode::new_root(self.green.clone())
    }

    pub fn errors(&self) -> &[ParseError] {
        self.errors.as_slice()
    }
}

pub fn region_parse(kind: RegionKind, text: &str) -> RegionParse {
    let tokens = lex(text);
    parser::parse_region(kind, text, &tokens)
}

/// 解析入口
pub fn parse(text: &str) -> Parse {
    let tokens = lexer::lex(text);
    parser::parse(text, &tokens)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn parse_is_lossless() {
        let text = "fun main() {\n  let x = 1 + 2; // hi\n}\n";
        let parse = parse(text);
        assert!(parse.ok(), "{:?}", parse.errors());
        let node = parse.syntax_node();
        assert_eq!(node.text().to_string(), text);
    }

    #[test]
    fn broken_input_still_parses() {
        let parse = parse("fun ( } let =");
        assert!(!parse.ok());
        // 不应 panic，且树完整覆盖输入
        assert_eq!(parse.syntax_node().text().to_string(), "fun ( } let =");
    }
}
