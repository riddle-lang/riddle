use std::{
    collections::{HashMap, HashSet},
    path::PathBuf,
    sync::{
        Arc, Mutex, MutexGuard, TryLockError, Weak,
        atomic::{AtomicU64, Ordering},
    },
};

use riddlec::pipeline::CheckSession;

use crate::{analysis::DocumentAnalysis, index::ProjectIndex, server::Document};

struct CachedIndex {
    analysis: Weak<riddlec::pipeline::CompileResult>,
    index: Arc<ProjectIndex>,
}

/// Logs when an analysis session is created, under `RIDDLEC_PHASE_TIMING`.
///
/// A `CheckSession` or `ProjectSession` that is created more than once for the
/// same document or project means the incremental state behind it — including
/// the standard library's ~827 checked bodies — was thrown away.
fn trace_session(event: &str, key: &str) {
    if std::env::var_os("RIDDLEC_PHASE_TIMING").is_some() {
        let name = key.rsplit(['/', '\\']).next().unwrap_or(key);
        eprintln!("[session] {event:<30} {name}");
    }
}

#[derive(Default)]
pub struct AnalysisSessions {
    standalone: Mutex<HashMap<lsp_types::Url, Arc<Mutex<CheckSession>>>>,
    projects: Mutex<HashMap<PathBuf, Arc<Mutex<clue::ProjectSession>>>>,
    indexes: Mutex<HashMap<PathBuf, CachedIndex>>,
    /// Process-unique identity of the shared session set in latency traces.
    id: AtomicU64,
}

impl AnalysisSessions {
    pub(crate) fn lock_cancellable<'a, T>(
        lock: &'a Mutex<T>,
        cancelled: &impl Fn() -> bool,
    ) -> Option<MutexGuard<'a, T>> {
        loop {
            if cancelled() {
                return None;
            }
            match lock.try_lock() {
                Ok(guard) => return Some(guard),
                Err(TryLockError::Poisoned(error)) => return Some(error.into_inner()),
                Err(TryLockError::WouldBlock) => {
                    std::thread::sleep(std::time::Duration::from_millis(1));
                }
            }
        }
    }

    /// Assigns the process-unique identity on first use.
    fn identity(&self) -> u64 {
        if self.id.load(Ordering::Relaxed) == 0 {
            static NEXT_ID: AtomicU64 = AtomicU64::new(1);
            self.id
                .store(NEXT_ID.fetch_add(1, Ordering::Relaxed), Ordering::Relaxed);
        }
        self.id.load(Ordering::Relaxed)
    }

    pub(crate) fn standalone(&self, uri: &lsp_types::Url) -> Arc<Mutex<CheckSession>> {
        let mut standalone = self.standalone.lock().unwrap();
        if !standalone.contains_key(uri) {
            trace_session(
                &format!("analysis standalone: create (set {})", self.identity()),
                uri.as_str(),
            );
        }
        Arc::clone(standalone.entry(uri.clone()).or_default())
    }

    pub(crate) fn project(&self, root: &std::path::Path) -> Arc<Mutex<clue::ProjectSession>> {
        let mut projects = self.projects.lock().unwrap();
        if !projects.contains_key(root) {
            trace_session(
                &format!("analysis project: create (set {})", self.identity()),
                &root.display().to_string(),
            );
        }
        Arc::clone(projects.entry(root.to_path_buf()).or_default())
    }

    pub(crate) fn retain_open(&self, docs: &HashMap<lsp_types::Url, Document>) {
        self.standalone
            .lock()
            .unwrap()
            .retain(|uri, _| docs.contains_key(uri));
        let roots: HashSet<_> = docs
            .keys()
            .filter_map(|uri| uri.to_file_path().ok())
            .filter_map(|path| clue::find_project_root(&path))
            .collect();
        self.projects
            .lock()
            .unwrap()
            .retain(|root, _| roots.contains(root));
        self.indexes
            .lock()
            .unwrap()
            .retain(|root, _| roots.contains(root));
    }

    pub(crate) fn clear_projects(&self) {
        self.projects.lock().unwrap().clear();
        self.indexes.lock().unwrap().clear();
    }

    pub(crate) fn invalidate_roots<'a>(&self, roots: impl IntoIterator<Item = &'a PathBuf>) {
        let mut projects = self.projects.lock().unwrap();
        let mut indexes = self.indexes.lock().unwrap();
        for root in roots {
            projects.remove(root);
            indexes.remove(root);
        }
    }

    pub(crate) fn invalidate_project(&self, uri: &lsp_types::Url) {
        let Some(root) = uri
            .to_file_path()
            .ok()
            .and_then(|path| clue::find_project_root(&path))
        else {
            return;
        };
        self.projects.lock().unwrap().remove(&root);
        self.indexes.lock().unwrap().remove(&root);
    }

    pub(crate) fn project_index(
        &self,
        analysis: &DocumentAnalysis,
        cancelled: &impl Fn() -> bool,
    ) -> Option<Arc<ProjectIndex>> {
        if cancelled() {
            return None;
        }
        let root = analysis.project_root.as_ref()?;
        let result = Arc::downgrade(&analysis.result);
        if let Some(cached) = self.indexes.lock().unwrap().get(root)
            && cached.index.revision == analysis.project_revision
            && cached.analysis.ptr_eq(&result)
        {
            return Some(Arc::clone(&cached.index));
        }
        let index = Arc::new(ProjectIndex::from_analysis(analysis)?);
        if cancelled() {
            return None;
        }
        // Keep one snapshot per project without retaining its full analysis.
        self.indexes.lock().unwrap().insert(
            root.clone(),
            CachedIndex {
                analysis: result,
                index: Arc::clone(&index),
            },
        );
        Some(index)
    }

    pub(crate) fn current_revision(
        &self,
        uri: &lsp_types::Url,
        docs: &HashMap<lsp_types::Url, Document>,
        cancelled: &impl Fn() -> bool,
    ) -> Option<u64> {
        let Ok(path) = uri.to_file_path() else {
            return Some(0);
        };
        let Some(root) = clue::find_project_root(&path) else {
            return Some(0);
        };
        let overlays = docs
            .iter()
            .filter_map(|(uri, document)| {
                uri.to_file_path()
                    .ok()
                    .map(|path| (path, document.text.clone()))
            })
            .collect::<HashMap<_, _>>();
        let session = self.projects.lock().unwrap().get(&root).cloned()?;
        let session = Self::lock_cancellable(&session, cancelled)?;
        session
            .inputs_are_current(&overlays)
            .then(|| session.revision())
    }
}
