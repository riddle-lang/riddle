use std::sync::Arc;
use riddle_syntax::{ParseError, SyntaxNode};
use rowan::GreenNode;
use crate::Db;
use crate::file::SourceFile;

#[derive(Debug, Clone, Eq, PartialEq)]
pub struct ParsedFile {
    pub green: GreenNode,
    pub errors: Vec<ParseError>,
}

impl ParsedFile{
    pub fn syntax(&self) -> SyntaxNode{
        SyntaxNode::new_root(self.green.clone())
    }
}

#[salsa::tracked(returns(clone))]
pub fn parse_file(db: &dyn Db, file: SourceFile) -> Arc<ParsedFile> {
    let parsed = riddle_syntax::parse(file.text(db));
    Arc::new(ParsedFile{
        green: parsed.syntax_node().green().to_owned(),
        errors: parsed.errors().to_vec(),
    })
}

#[salsa::tracked(returns(copy))]
pub fn parse_ok(db: &dyn Db, file: SourceFile) -> bool{
    parse_file(db, file).errors.is_empty()
}