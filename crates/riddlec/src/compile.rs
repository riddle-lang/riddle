use anyhow::{Context, anyhow};
use riddle_ast::AstNode;
use riddle_ast::nodes::NodeSourceFile;
use std::fs::read;
use std::path::PathBuf;
use riddle_db::file::{Diagnostic, SourceFile};
use riddle_db::parse::parse_file;
use riddle_db::RiddleDb;
use utils::CrateType;

#[derive(Debug)]
pub struct BuildOption {
    pub crate_name: String,
    pub crate_type: CrateType,
    /// Files that require incremental compilation
    pub input: Vec<PathBuf>,
}

pub fn compile(option: BuildOption) -> anyhow::Result<()> {
    let db = RiddleDb::default();
    let mut nodes = vec![];

    for i in option.input {
        let node = read_source(&db, &i)?;
        nodes.push(node);
    }
    Ok(())
}

pub fn read_source(db: &RiddleDb, path: &PathBuf) -> anyhow::Result<NodeSourceFile> {
    let source = read(path).with_context(|| format!("Failed to read {:?}", path))?;
    let source = String::from_utf8(source)?;

    let file = SourceFile::new(db, path.display().to_string(), source);
    let parsed = parse_file(db, file);
    let diags = parse_file::accumulated::<Diagnostic>(db, file);

    if !diags.is_empty() {
        let text = file.text(db);
        for diag in diags {
            eprintln!("{}", diag.0.render(text));
        }
        return Err(anyhow!("Failed to parse source"));
    }

    let ast_node = NodeSourceFile::cast(parsed.syntax(db));
    Ok(ast_node.unwrap())
}