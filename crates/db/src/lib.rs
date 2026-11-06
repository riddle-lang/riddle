use la_arena::Idx;

type FileId = Idx<usize>;

pub struct SourceFile{
    pub id: FileId,
}