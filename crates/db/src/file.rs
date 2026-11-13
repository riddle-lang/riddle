use crate::Database;
use la_arena::{Arena, ArenaMap, Idx};
use salsa::Setter;
use std::collections::HashMap;
use std::path::{Path, PathBuf};

pub type FileId = Idx<FileData>;

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct FileData {
    path: PathBuf,
}

impl FileData {
    pub fn path(&self) -> &Path {
        &self.path
    }
}

#[salsa::input(debug)]
pub struct SourceFile {
    #[returns(copy)]
    pub file_id: FileId,
    #[returns(deref)]
    pub text: String,
}

#[salsa::input(debug)]
pub struct SourceRoot {
    #[returns(ref)]
    pub files: Vec<SourceFile>,
}

pub struct AnalysisHost {
    db: Database,
    root: SourceRoot,
    /// shortcut: FileIds are never recycled; rebuild the host for long sessions with many removed files.
    files: Arena<FileData>,
    inputs: ArenaMap<FileId, SourceFile>,
    by_path: HashMap<PathBuf, FileId>,
}

impl Default for AnalysisHost {
    fn default() -> Self {
        Self::new(Database::default())
    }
}

impl AnalysisHost {
    pub fn new(db: Database) -> Self {
        let root = SourceRoot::new(&db, Vec::new());
        Self {
            db,
            root,
            files: Arena::new(),
            inputs: ArenaMap::default(),
            by_path: HashMap::new(),
        }
    }

    pub fn db(&self) -> &Database {
        &self.db
    }

    pub fn root(&self) -> SourceRoot {
        self.root
    }

    pub fn file_data(&self, id: FileId) -> Option<&FileData> {
        ((u32::from(id.into_raw()) as usize) < self.files.len()).then(|| &self.files[id])
    }

    pub fn source_file(&self, id: FileId) -> Option<SourceFile> {
        self.inputs.get(id).copied()
    }

    pub fn set_file(&mut self, path: PathBuf, text: String) -> FileId {
        let id = if let Some(id) = self.by_path.get(&path).copied() {
            id
        } else {
            let id = self.files.alloc(FileData { path: path.clone() });
            self.by_path.insert(path, id);
            self.inputs
                .insert(id, SourceFile::new(&self.db, id, String::new()));
            id
        };
        let input = self.inputs[id];
        if input.text(&self.db) != text {
            input.set_text(&mut self.db).to(text);
        }
        if !self.root.files(&self.db).contains(&input) {
            let mut files = self.root.files(&self.db).clone();
            files.push(input);
            self.root.set_files(&mut self.db).to(files);
        }
        id
    }

    pub fn remove_file(&mut self, id: FileId) -> bool {
        let Some(input) = self.source_file(id) else {
            return false;
        };
        let mut files = self.root.files(&self.db).clone();
        let old_len = files.len();
        files.retain(|file| *file != input);
        if files.len() == old_len {
            return false;
        }
        self.root.set_files(&mut self.db).to(files);
        true
    }
}
