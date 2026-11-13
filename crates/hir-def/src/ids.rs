use riddle_db::file::SourceFile;

#[derive(Debug, Clone, Eq, PartialEq, Hash)]
pub struct FunctionLoc {
    pub file: SourceFile,
    pub name: String,
    /// shortcut: duplicate names use source order; add container identity before modules or overloads.
    pub occurrence: u32,
}

#[salsa::interned(debug)]
pub struct FunctionId<'db>{
    #[returns(ref)]
    pub location: FunctionLoc,
}