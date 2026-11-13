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
