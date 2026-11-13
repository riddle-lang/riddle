use super::*;
use std::{future::Future, sync::mpsc, task::Context};

fn hold_lock<T: Send + 'static>(
    lock: Arc<Mutex<T>>,
) -> (mpsc::Sender<()>, std::thread::JoinHandle<bool>) {
    let (ready_tx, ready_rx) = mpsc::channel();
    let (release_tx, release_rx) = mpsc::channel();
    let holder = std::thread::spawn(move || {
        let _guard = lock.lock().unwrap();
        ready_tx.send(()).unwrap();
        release_rx.recv_timeout(Duration::from_secs(5)).is_ok()
    });
    ready_rx.recv_timeout(Duration::from_secs(5)).unwrap();
    (release_tx, holder)
}

#[tokio::test]
async fn dropped_requests_cancel_their_blocking_analysis() {
    let lock = Arc::new(Mutex::new(()));
    let (release, holder) = hold_lock(Arc::clone(&lock));
    let (started_tx, started_rx) = tokio::sync::oneshot::channel();
    let (done_tx, done_rx) = tokio::sync::oneshot::channel();
    let mut request = Box::pin(run_cancellable_analysis(move |cancelled| {
        started_tx.send(()).unwrap();
        let result = AnalysisSessions::lock_cancellable(&lock, &cancelled);
        done_tx.send(result.is_none()).unwrap();
    }));
    assert!(
        request
            .as_mut()
            .poll(&mut Context::from_waker(std::task::Waker::noop()))
            .is_pending()
    );
    tokio::time::timeout(Duration::from_secs(2), started_rx)
        .await
        .unwrap()
        .unwrap();
    drop(request);
    assert!(
        tokio::time::timeout(Duration::from_secs(2), done_rx)
            .await
            .expect("cancelled worker must exit while the lock is still held")
            .unwrap()
    );
    release.send(()).unwrap();
    assert!(holder.join().unwrap());
    assert!(
        run_cancellable_analysis(|cancelled| !cancelled())
            .await
            .unwrap()
    );
}

#[tokio::test]
async fn workspace_diagnostic_cancels_while_waiting_for_the_diagnostic_lock() {
    let (service, _socket) = tower_lsp::LspService::new(|client| {
        Backend::new(client, CompileOptions::default(), Duration::ZERO)
    });
    let backend = service.inner();
    let (release, holder) = hold_lock(Arc::clone(&backend.diagnostic_sessions));
    let mut request = Box::pin(backend.workspace_diagnostic(WorkspaceDiagnosticParams {
        identifier: None,
        previous_result_ids: Vec::new(),
        work_done_progress_params: Default::default(),
        partial_result_params: Default::default(),
    }));
    assert!(
        request
            .as_mut()
            .poll(&mut Context::from_waker(std::task::Waker::noop()))
            .is_pending()
    );
    backend.diagnostic_revision.fetch_add(1, Ordering::SeqCst);
    tokio::time::timeout(Duration::from_secs(2), request)
        .await
        .expect("stale workspace diagnostic must stop waiting for the lock")
        .unwrap();
    release.send(()).unwrap();
    assert!(holder.join().unwrap());
}

#[tokio::test]
async fn background_indexing_retries_with_current_overlays_after_an_edit() {
    let root = std::env::temp_dir().join(format!("riddle-lsp-index-edit-{}", std::process::id()));
    std::fs::create_dir_all(root.join("src")).unwrap();
    std::fs::write(root.join("Clue.toml"), "[package]\nname = \"index_edit\"\n").unwrap();
    std::fs::write(root.join("src/main.rid"), "pub fun disk_version() {}").unwrap();
    let root = crate::text::normalized_path(root);
    let uri = lsp_types::Url::from_file_path(root.join("src/main.rid")).unwrap();
    let (service, _socket) = tower_lsp::LspService::new(|client| {
        Backend::new(
            client,
            CompileOptions {
                use_std: false,
                ..Default::default()
            },
            Duration::ZERO,
        )
    });
    let backend = service.inner();
    let (release, holder) = hold_lock(backend.sessions.project(&root));
    backend.schedule_project_indexing(vec![root.clone()]);
    backend.docs.lock().unwrap().insert(
        uri.clone(),
        Document::new("pub fun before_edit() {}", Some(1)),
    );
    backend.diagnostic_revision.fetch_add(1, Ordering::SeqCst);
    tokio::time::sleep(INDEX_DEBOUNCE * 2).await;
    backend
        .docs
        .lock()
        .unwrap()
        .insert(uri, Document::new("pub fun latest_version() {}", Some(2)));
    backend.diagnostic_revision.fetch_add(1, Ordering::SeqCst);
    release.send(()).unwrap();
    assert!(holder.join().unwrap());
    let index = tokio::time::timeout(Duration::from_secs(5), async {
        loop {
            if let Some(index) = backend.workspace.snapshot(&root) {
                break index;
            }
            tokio::time::sleep(Duration::from_millis(10)).await;
        }
    })
    .await
    .expect("indexing must retry after its input becomes stale");
    assert!(
        index
            .symbols
            .iter()
            .any(|symbol| symbol.name == "latest_version")
    );
    assert!(
        !index
            .symbols
            .iter()
            .any(|symbol| matches!(symbol.name.as_str(), "disk_version" | "before_edit"))
    );
    std::fs::remove_dir_all(root).unwrap();
}

#[tokio::test]
async fn cancelled_analysis_stops_waiting_for_the_project_session_lock() {
    let root = std::env::temp_dir().join(format!("riddle-lsp-cancel-lock-{}", std::process::id()));
    let (service, _socket) = tower_lsp::LspService::new(|client| {
        Backend::new(client, CompileOptions::default(), Duration::ZERO)
    });
    let backend = service.inner();
    let lock = backend.sessions.project(&root);
    let (release, holder) = hold_lock(Arc::clone(&lock));
    let cancelled = Arc::new(std::sync::atomic::AtomicBool::new(false));
    let cancelled_for_worker = Arc::clone(&cancelled);
    let (done_tx, done_rx) = mpsc::channel();
    let workers = (0..32)
        .map(|_| {
            let lock = Arc::clone(&lock);
            let cancelled = Arc::clone(&cancelled_for_worker);
            let done = done_tx.clone();
            std::thread::spawn(move || {
                let guard =
                    AnalysisSessions::lock_cancellable(&lock, &|| cancelled.load(Ordering::SeqCst));
                done.send(guard.is_none()).unwrap();
            })
        })
        .collect::<Vec<_>>();
    drop(done_tx);
    std::thread::sleep(Duration::from_millis(15));
    cancelled.store(true, Ordering::SeqCst);
    for _ in &workers {
        assert!(done_rx.recv_timeout(Duration::from_millis(250)).unwrap());
    }
    release.send(()).unwrap();
    assert!(holder.join().unwrap());
    for worker in workers {
        worker.join().unwrap();
    }
}

#[tokio::test]
async fn semantic_tokens_yield_while_completion_holds_the_project_session() {
    let root =
        std::env::temp_dir().join(format!("riddle-lsp-session-yield-{}", std::process::id()));
    std::fs::create_dir_all(root.join("src")).unwrap();
    std::fs::write(
        root.join("Clue.toml"),
        "[package]\nname = \"session_yield\"\n",
    )
    .unwrap();
    std::fs::write(root.join("src/main.rid"), "fun main() {}").unwrap();
    let root = crate::text::normalized_path(root);
    let uri = lsp_types::Url::from_file_path(root.join("src/main.rid")).unwrap();
    let (service, _socket) = tower_lsp::LspService::new(|client| {
        Backend::new(
            client,
            CompileOptions {
                use_std: false,
                ..Default::default()
            },
            Duration::ZERO,
        )
    });
    let backend = service.inner();
    backend
        .docs
        .lock()
        .unwrap()
        .insert(uri.clone(), Document::new("fun main() {}", Some(1)));
    let (release, holder) = hold_lock(backend.sessions.project(&root));
    let mut request = std::pin::pin!(backend.semantic_tokens_full(SemanticTokensParams {
        text_document: lsp_types::TextDocumentIdentifier { uri },
        work_done_progress_params: Default::default(),
        partial_result_params: Default::default(),
    }));

    // Poll like tower-lsp's single request driver: waiting here stalls every request.
    let first_poll = request
        .as_mut()
        .poll(&mut Context::from_waker(std::task::Waker::noop()));
    let released = release.send(()).is_ok();
    let result = request.await;
    let yielded = holder.join().unwrap();
    std::fs::remove_dir_all(root).unwrap();
    assert!(first_poll.is_pending());
    assert!(
        released && yielded,
        "the request driver waited for the project lock"
    );
    assert!(matches!(
        result.unwrap(),
        Some(SemanticTokensResult::Tokens(_))
    ));
}

#[tokio::test]
async fn watched_files_yield_while_diagnostics_are_running() {
    let (service, _socket) = tower_lsp::LspService::new(|client| {
        Backend::new(client, CompileOptions::default(), Duration::ZERO)
    });
    let backend = service.inner();
    let revision = backend.diagnostic_revision.load(Ordering::SeqCst);
    let (release, holder) = hold_lock(Arc::clone(&backend.diagnostic_sessions));
    let mut request = std::pin::pin!(backend.did_change_watched_files(
        DidChangeWatchedFilesParams {
            changes: vec![lsp_types::FileEvent {
                uri: lsp_types::Url::parse("file:///watched.rid").unwrap(),
                typ: lsp_types::FileChangeType::CHANGED,
            }],
        }
    ));
    let first_poll = request
        .as_mut()
        .poll(&mut Context::from_waker(std::task::Waker::noop()));
    let cancelled = backend.diagnostic_revision.load(Ordering::SeqCst) != revision;
    let released = release.send(()).is_ok();
    if first_poll.is_pending() {
        request.await;
    }
    let yielded = holder.join().unwrap();
    assert!(first_poll.is_pending());
    assert!(
        cancelled,
        "the running diagnostic check must be cancelled before waiting for its lock"
    );
    assert!(
        released && yielded,
        "the request driver waited for the diagnostics lock"
    );
}

#[tokio::test]
async fn semantic_tokens_discard_the_cache_after_a_project_session_is_rebuilt() {
    let root =
        std::env::temp_dir().join(format!("riddle-lsp-token-rebuild-{}", std::process::id()));
    std::fs::create_dir_all(root.join("src")).unwrap();
    std::fs::write(
        root.join("Clue.toml"),
        "[package]\nname = \"token_rebuild\"\n",
    )
    .unwrap();
    let source = "mod util;\nfun main() { util::target(); }\n";
    std::fs::write(root.join("src/main.rid"), source).unwrap();
    std::fs::write(root.join("src/util.rid"), "pub fun target() -> i32 { 1 }\n").unwrap();
    let root = crate::text::normalized_path(root);
    let uri = lsp_types::Url::from_file_path(root.join("src/main.rid")).unwrap();
    let (service, _socket) = tower_lsp::LspService::new(|client| {
        Backend::new(
            client,
            CompileOptions {
                use_std: false,
                ..Default::default()
            },
            Duration::ZERO,
        )
    });
    let backend = service.inner();
    backend
        .docs
        .lock()
        .unwrap()
        .insert(uri.clone(), Document::new(source, Some(1)));
    let params = || SemanticTokensParams {
        text_document: lsp_types::TextDocumentIdentifier { uri: uri.clone() },
        work_done_progress_params: Default::default(),
        partial_result_params: Default::default(),
    };
    let before = backend
        .semantic_tokens_full(params())
        .await
        .unwrap()
        .unwrap();
    assert_eq!(
        backend.semantic_tokens_full(params()).await.unwrap(),
        Some(before.clone())
    );
    std::fs::write(root.join("src/util.rid"), "pub const target: i32 = 1;\n").unwrap();
    backend
        .did_change_watched_files(DidChangeWatchedFilesParams {
            changes: vec![lsp_types::FileEvent {
                uri: lsp_types::Url::from_file_path(root.join("src/util.rid")).unwrap(),
                typ: lsp_types::FileChangeType::CHANGED,
            }],
        })
        .await;
    // Background indexing can fill a replacement session before the next token request.
    project_index_for_root_cancellable(
        &root,
        &HashMap::from([(root.join("src/main.rid"), source.to_string())]),
        backend.compile_options,
        &backend.sessions,
        &|| false,
    )
    .unwrap()
    .unwrap();
    let after = backend
        .semantic_tokens_full(params())
        .await
        .unwrap()
        .unwrap();
    std::fs::remove_dir_all(root).unwrap();
    let (SemanticTokensResult::Tokens(before), SemanticTokensResult::Tokens(after)) =
        (before, after)
    else {
        panic!("expected full semantic tokens");
    };
    assert_ne!(
        before.result_id, after.result_id,
        "a replacement session reused the old revision number"
    );
    assert_ne!(
        before.data, after.data,
        "the function must now be highlighted as a constant"
    );
}
