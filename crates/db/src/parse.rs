use crate::Db;
use crate::file::{Diagnostic, SourceFile};
use riddle_diagnosis::{Diagnosis, DiagnosisLevel};
use riddle_syntax::{SyntaxNode, parse};
use rowan::GreenNode;
use salsa::Accumulator;
use std::path::PathBuf;

#[salsa::tracked]
pub struct ParsedFile<'db> {
    #[tracked]
    #[returns(ref)]
    pub green: GreenNode,
}

impl<'db> ParsedFile<'db> {
    pub fn syntax(&self, db: &'db dyn Db) -> SyntaxNode {
        SyntaxNode::new_root(self.green(db).clone())
    }
}

#[salsa::tracked]
pub fn parse_file<'db>(db: &'db dyn Db, file: SourceFile) -> ParsedFile<'db> {
    let text = file.text(db);
    let path = PathBuf::from(file.path(db));
    let res = parse(text);
    for err in res.errors() {
        Diagnostic(Diagnosis {
            message: err.message.clone(),
            path: Some(path.clone()),
            range: err.range.clone(),
            level: DiagnosisLevel::Error,
            help: None,
        })
        .accumulate(db);
    }
    ParsedFile::new(db, res.into_green())
}

#[salsa::tracked]
pub fn parse_ok<'db>(db: &'db dyn Db, file: SourceFile) -> bool {
    parse_file::accumulated::<Diagnostic>(db, file).is_empty()
}
