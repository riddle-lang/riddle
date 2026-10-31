use crate::diagnosis::print_diagnosis;
use anyhow::anyhow;
use riddle_ast::AstNode;
use riddle_ast::nodes::NodeSourceFile;
use riddle_syntax::parse;
use std::fs::read;
use std::path::PathBuf;
use utils::CrateType;

#[derive(Debug)]
pub struct BuildOption {
    pub crate_name: String,
    pub crate_type: CrateType,
    /// Files that require incremental compilation
    pub input: Vec<PathBuf>,
}

pub fn compile(option: BuildOption) -> anyhow::Result<()> {
    // let mut nodes = vec![];

    for i in option.input {
        let node = read_source(&i)?;
    }

    Ok(())
}

pub fn read_source(path: &PathBuf) -> anyhow::Result<NodeSourceFile> {
    let source = String::from_utf8(read(path)?)?;
    let parse = parse(source.as_str());
    if !parse.ok() {
        print_diagnosis(path, source.as_str(), &parse);
        return Err(anyhow!("Failed to parse source"));
    }
    let ast_node = NodeSourceFile::cast(parse.syntax_node());

    ast_node.ok_or_else(|| anyhow!("Failed to parse source"))
}
