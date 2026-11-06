use crate::diagnosis::print_diagnosis;
use anyhow::{anyhow, Context};
use riddle_ast::AstNode;
use riddle_ast::nodes::NodeSourceFile;
use riddle_syntax::parse;
use std::fs::read;
use std::path::PathBuf;
use utils::CrateType;
use crate::diagnosis::DiagnosisKind::Error;

#[derive(Debug)]
pub struct BuildOption {
    pub crate_name: String,
    pub crate_type: CrateType,
    /// Files that require incremental compilation
    pub input: Vec<PathBuf>,
}

pub fn compile(option: BuildOption) -> anyhow::Result<()> {
    let mut nodes = vec![];

    for i in option.input {
        let node = read_source(&i)?;
        nodes.push(node);
    }



    Ok(())
}

pub fn read_source(path: &PathBuf) -> anyhow::Result<NodeSourceFile> {
    let source = read(path).with_context(|| format!("Failed to read {:?}", path))?;
    let source = String::from_utf8(source)?;
    let parse = parse(source.as_str());
    if !parse.ok() {
        print_diagnosis(path, source.as_str(), &parse, Error);
        return Err(anyhow!("Failed to parse source"));
    }
    let ast_node = NodeSourceFile::cast(parse.syntax_node());

    Ok(ast_node.unwrap())
}
