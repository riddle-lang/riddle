mod lexer;
mod parser;
mod syntax_kind;

pub use syntax_kind::SyntaxKind;

use rowan::{GreenNode, Language, TextRange, TextSize};
use crate::lexer::tokenize;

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
    /// Build a single edit that turns `old` into `new`.
    /// Keeps only the common prefix and suffix, so this is not a minimal diff.
    pub fn diff(old: &str, new: &str) -> TextEdit {
        let mut prefix = old
            .bytes()
            .zip(new.bytes())
            .take_while(|(a, b)| a == b)
            .count();
        while !old.is_char_boundary(prefix) || !new.is_char_boundary(prefix) {
            prefix -= 1;
        }

        let limit = old.len().min(new.len()) - prefix;
        let mut suffix = old
            .bytes()
            .rev()
            .zip(new.bytes().rev())
            .take(limit)
            .take_while(|(a, b)| a == b)
            .count();
        while !old.is_char_boundary(old.len() - suffix) || !new.is_char_boundary(new.len() - suffix) {
            suffix -= 1;
        }

        TextEdit {
            delete: prefix..old.len() - suffix,
            insert: new[prefix..new.len() - suffix].to_string(),
        }
    }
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
    /// byte
    pub range: std::ops::Range<usize>,
}

impl Parse {
    pub fn syntax_node(&self) -> SyntaxNode {
        SyntaxNode::new_root(self.green.clone())
    }

    pub fn into_green(self) -> GreenNode{
        self.green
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

    /// Fast path when an edit stays within a single trivia token (`Whitespace`
    /// or `Comment`) and re-lexing with its immediate neighbors produces the
    /// exact same token kinds and boundaries.
    fn reparse_trivia_token(&self, edit: &TextEdit) -> Option<Parse> {
        let root = self.syntax_node();
        let token = match root.covering_element(edit.range()) {
            SyntaxElement::Token(t) => t,
            SyntaxElement::Node(_) => return None,
        };
        if !token.kind().is_trivia() {
            return None;
        }
        let t_range = byte_range(token.text_range());
        let t_start = t_range.start;
        let local = TextEdit {
            delete: (edit.delete.start - t_start)..(edit.delete.end - t_start),
            insert: edit.insert.clone(),
        };
        let new_text = splice_str(token.text(), &local);

        // Re-lex `prev + new_text + next` with the real lexer so any boundary
        // or kind change (`/` + `/` -> `//`, `fun` + `main` -> `funmain`,
        // `Comment` -> `Whitespace`, comment swallowing next line, or adjacent
        // whitespace merging) automatically falls back to a full/region parse.
        let prev = token.prev_token();
        let next = token.next_token();
        let mut combined = String::with_capacity(
            prev.as_ref().map_or(0, |t| t.text().len())
                + new_text.len()
                + next.as_ref().map_or(0, |t| t.text().len()),
        );
        let mut expected: Vec<(SyntaxKind, &str)> = Vec::with_capacity(3);
        if let Some(p) = &prev {
            combined.push_str(p.text());
            expected.push((p.kind(), p.text()));
        }
        if !new_text.is_empty() {
            combined.push_str(&new_text);
            expected.push((token.kind(), &new_text));
        }
        if let Some(n) = &next {
            combined.push_str(n.text());
            expected.push((n.kind(), n.text()));
        }

        let relexed: Vec<(SyntaxKind, &str)> = tokenize(&combined)
            .into_iter()
            .map(|t| (t.kind, &combined[t.range]))
            .collect();
        if relexed != expected {
            return None;
        }

        // If an existing parse error lies inside this trivia token, its byte
        // range may change shape when re-lexed, so fall back to full/region parse.
        let delta = edit.delta();
        let mut errors = Vec::with_capacity(self.errors.len());
        for e in &self.errors {
            if e.range.start < t_range.end
                && (e.range.end > t_range.start || e.range.start >= t_range.start)
            {
                return None;
            }
            let shift = if e.range.start >= t_range.end {
                delta
            } else {
                0
            };
            errors.push(ParseError {
                message: e.message.clone(),
                range: ((e.range.start as isize + shift) as usize)
                    ..((e.range.end as isize + shift) as usize),
            });
        }

        // Trivia that shrank to nothing must be removed, not kept as a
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
            errors,
        })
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
        if !Self::is_valid_region(kind, &region_parse) {
            return parse(&new_text);
        }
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

    fn is_valid_region(kind: RegionKind, region_parse: &RegionParse) -> bool {
        if region_parse.has_trailing_tokens {
            return false;
        }
        let root = region_parse.syntax_node();
        let mut tokens = root.descendants_with_tokens().filter_map(|el| match el {
            SyntaxElement::Token(t) if !t.kind().is_trivia() => Some(t.kind()),
            _ => None,
        });
        let first = tokens.next();
        let last = tokens.last().or(first);

        match kind {
            RegionKind::Function => {
                first == Some(SyntaxKind::KwFun) && last == Some(SyntaxKind::RBrace)
            }
            RegionKind::Block => {
                first == Some(SyntaxKind::LBrace) && last == Some(SyntaxKind::RBrace)
            }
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
    has_trailing_tokens: bool,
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
    let tokens = tokenize(text);
    parser::parse_region(kind, text, &tokens)
}

/// 解析入口
pub fn parse(text: &str) -> Parse {
    let tokens = tokenize(text);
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

    #[test]
    fn diff_round_trips() {
        for (old, new) in [
            ("", "fun main() {}"),
            ("fun main() {}", ""),
            ("let x = 1;", "let x = 42;"),
            ("fun main() {}\n", "fun main() {}"),
            ("©", "é"), // common suffix starts inside a char
            ("abc", "abc"),
        ] {
            let edit = TextEdit::diff(old, new);
            assert_eq!(splice_str(old, &edit), new, "{old:?} -> {new:?}");
        }
    }

    #[test]
    fn correct_resolution_function_body() {
        let old = "fun a(){}";
        let new = "fun a(){1+1}";
        let edit = TextEdit::diff(old, new);
        let p = parse(old);
        assert!(p.ok());

        let (reparsed, subtree) = p.reparse(old, &edit);
        assert!(subtree, "edit inside the braces should take the subtree path");
        assert!(reparsed.ok(), "{:?}", reparsed.errors());

        let full = parse(new);
        assert_eq!(
            format!("{:?}", reparsed.syntax_node()),
            format!("{:?}", full.syntax_node()),
            "incremental tree must match a full parse of the new text"
        );
    }

    fn collect_tokens(node: &SyntaxNode) -> Vec<(SyntaxKind, String)> {
        node.descendants_with_tokens()
            .filter_map(|el| match el {
                SyntaxElement::Token(t) => Some((t.kind(), t.text().to_string())),
                SyntaxElement::Node(_) => None,
            })
            .collect()
    }

    fn assert_reparse_matches_full(old: &str, new: &str) {
        let edit = TextEdit::diff(old, new);
        let p = parse(old);
        let (reparsed, _) = p.reparse(old, &edit);
        let full = parse(new);

        assert_eq!(
            collect_tokens(&reparsed.syntax_node()),
            collect_tokens(&full.syntax_node()),
            "token mismatch for {old:?} -> {new:?}"
        );
        assert_eq!(
            format!("{:?}", reparsed.syntax_node()),
            format!("{:?}", full.syntax_node()),
            "tree mismatch for {old:?} -> {new:?}"
        );
        assert_eq!(
            reparsed.errors(),
            full.errors(),
            "error mismatch for {old:?} -> {new:?}"
        );
    }

    #[test]
    fn reparse_falls_back_on_early_closing_brace() {
        assert_reparse_matches_full("fun a() { let x = 1; }", "fun a() {} let x = 1; }");
    }

    #[test]
    fn reparse_falls_back_when_fun_keyword_merges() {
        assert_reparse_matches_full("fun a(){}", "funa(){}");
    }

    #[test]
    fn reparse_trivia_shifts_subsequent_error_ranges() {
        let old = "fun a() {  @ }";
        let new = "fun a() { @ }";
        let edit = TextEdit::diff(old, new);
        let p = parse(old);
        assert_eq!(p.errors()[0].range, 11..12);
        let (reparsed, subtree) = p.reparse(old, &edit);
        assert!(!subtree, "whitespace edit should take the trivia fast path");
        assert_eq!(reparsed.errors()[0].range, 10..11);
        assert_reparse_matches_full(old, new);
    }

    #[test]
    fn reparse_trivia_falls_back_when_slashes_merge_into_comment() {
        assert_reparse_matches_full("/ /", "//");
        assert_reparse_matches_full("fun a() { / / }", "fun a() { // }");
    }

    #[test]
    fn reparse_trivia_falls_back_when_comment_becomes_whitespace() {
        assert_reparse_matches_full("//", "  ");
        assert_reparse_matches_full("fun a() { //\n}", "fun a() {   \n}");
    }

    #[test]
    fn reparse_matches_full_parse_token_by_token_on_single_edits() {
        let samples = [
            "fun a() { let x = 1 + 2; }",
            "fun main(x: i32) -> i32 { let y = x; y }",
            "fun a() { @ }",
            "// hi\nfun a() { / / }",
        ];
        let inserts = ["{", "}", ";", " ", "a", "/", "\n"];

        for old in samples {
            for (idx, _) in old.char_indices().chain(std::iter::once((old.len(), '\0'))) {
                for ins in inserts {
                    let mut new = String::with_capacity(old.len() + ins.len());
                    new.push_str(&old[..idx]);
                    new.push_str(ins);
                    new.push_str(&old[idx..]);
                    assert_reparse_matches_full(old, &new);
                }
            }
            for (idx, ch) in old.char_indices() {
                let mut new = String::with_capacity(old.len());
                new.push_str(&old[..idx]);
                new.push_str(&old[idx + ch.len_utf8()..]);
                assert_reparse_matches_full(old, &new);
            }
        }
    }
}
