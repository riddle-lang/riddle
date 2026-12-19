use clue::{ProjectSession, resolve_project_with_session};
use riddlec::pipeline::CompileOptions;
use std::{
    collections::HashMap,
    ffi::OsString,
    fs,
    path::{Path, PathBuf},
    process::Command,
    sync::Arc,
    time::{SystemTime, UNIX_EPOCH},
};

fn has_c_compiler() -> bool {
    std::env::var_os("CC")
        .into_iter()
        .chain(
            ["cc", "gcc", "clang", "clang-cl", "cl"]
                .into_iter()
                .map(OsString::from),
        )
        .any(|compiler| {
            let is_msvc = Path::new(&compiler)
                .file_stem()
                .is_some_and(|name| name == "cl" || name == "clang-cl");
            Command::new(&compiler)
                .arg(if is_msvc { "/?" } else { "--version" })
                .output()
                .is_ok_and(|output| output.status.success())
        })
}

#[test]
fn failed_checks_do_not_hide_recovered_editor_analysis() {
    let root = temp_root("recovered-analysis-cache");
    fs::create_dir_all(root.join("src")).unwrap();
    fs::write(root.join("Clue.toml"), "[package]\nname = \"app\"\n").unwrap();
    let main = root.join("src/main.rid");
    let source = "struct Value { field: i32 } fun main() { let pending = ; }";
    fs::write(&main, source).unwrap();
    let options = CompileOptions {
        use_std: false,
        ..Default::default()
    };
    for revisit in [false, true] {
        let mut session = ProjectSession::default();
        let overlays = HashMap::from([(main.clone(), source.to_string())]);
        let checked =
            clue::check_project_with_session(&root, &overlays, options, &mut session).unwrap();
        assert!(checked.result.hir.is_none());
        if revisit {
            resolve_project_with_session(
                &root,
                &HashMap::from([(main.clone(), "fun main() {}".to_string())]),
                options,
                &mut session,
            )
            .unwrap();
        }
        let inferred = clue::infer_project_with_session_cancellable(
            &root,
            &overlays,
            options,
            &mut session,
            || false,
        )
        .unwrap()
        .unwrap();
        assert!(inferred.result.hir.is_some(), "revisit: {revisit}");
        assert!(!inferred.result.parse_errors.is_empty());
        let checked =
            clue::check_project_with_session(&root, &overlays, options, &mut session).unwrap();
        assert!(checked.result.hir.is_none());
        let resolved =
            resolve_project_with_session(&root, &overlays, options, &mut session).unwrap();
        assert!(resolved.result.hir.is_some());
        assert!(!resolved.result.parse_errors.is_empty());
    }
    let _ = fs::remove_dir_all(root);
}

#[test]
fn project_session_reuses_analysis_for_unchanged_inputs() {
    let root = temp_root("analysis-cache");
    fs::create_dir_all(root.join("src")).unwrap();
    fs::write(
        root.join("Clue.toml"),
        "[package]\nname = \"analysis-cache\"\n\n[dependencies]\n",
    )
    .unwrap();
    fs::write(root.join("src/main.rid"), "fun main() -> i32 { 1 }\n").unwrap();

    let mut session = ProjectSession::default();
    let first = resolve_project_with_session(
        &root,
        &HashMap::new(),
        CompileOptions::default(),
        &mut session,
    )
    .unwrap();
    let second = resolve_project_with_session(
        &root,
        &HashMap::new(),
        CompileOptions::default(),
        &mut session,
    )
    .unwrap();

    assert!(Arc::ptr_eq(&first.result, &second.result));
    let checked = clue::check_project_with_session(
        &root,
        &HashMap::new(),
        CompileOptions::default(),
        &mut session,
    )
    .unwrap();
    let resolved_after_check = resolve_project_with_session(
        &root,
        &HashMap::new(),
        CompileOptions::default(),
        &mut session,
    )
    .unwrap();
    assert!(Arc::ptr_eq(&checked.result, &resolved_after_check.result));
    let _ = fs::remove_dir_all(root);
}

#[test]
fn opening_and_closing_overlays_preserve_unchanged_body_caches() {
    let root = temp_root("overlay-body-cache");
    fs::create_dir_all(root.join("src")).unwrap();
    fs::write(root.join("Clue.toml"), "[package]\nname = \"app\"\n").unwrap();
    let main = root.join("src/main.rid");
    let source = "fun first() -> i32 { 1 } fun second() -> i32 { 2 } fun main() -> i32 { 3 }";
    fs::write(&main, source).unwrap();
    let options = CompileOptions {
        use_std: false,
        ..Default::default()
    };
    let mut session = ProjectSession::default();
    clue::check_project_with_session(&root, &HashMap::new(), options, &mut session).unwrap();
    let overlays = HashMap::from([(main.clone(), source.replace("{ 3 }", "{ 4 }"))]);
    let opened = clue::check_project_with_session(&root, &overlays, options, &mut session).unwrap();
    assert!(opened.result.success());
    assert_eq!(session.last_check_stats().checked_bodies, 1);
    assert_eq!(session.last_check_stats().reused_bodies, 2);

    fs::write(&main, source.replace("{ 3 }", "{ 5 }")).unwrap();
    let closed =
        clue::check_project_with_session(&root, &HashMap::new(), options, &mut session).unwrap();
    assert!(closed.result.success());
    assert!(closed.source.source.contains("{ 5 }"));
    assert_eq!(session.last_check_stats().checked_bodies, 1);
    assert_eq!(session.last_check_stats().reused_bodies, 2);
    let _ = fs::remove_dir_all(root);
}

#[test]
fn a_one_character_edit_rechecks_only_the_edited_body() {
    // The editor's warm path: a project is already analysed, the user types one
    // character, and the project is checked again. Only the function that
    // changed may be re-type-checked — everything else, above all the standard
    // library's ~827 bodies, has to come from the incremental cache.
    let root = temp_root("keystroke-reuse");
    fs::create_dir_all(root.join("src")).unwrap();
    fs::write(
        root.join("Clue.toml"),
        "[package]\nname = \"keystroke-reuse\"\n\n[dependencies]\n",
    )
    .unwrap();
    let main = root.join("src/main.rid");
    fs::write(&main, "fun main() -> i32 { 1 }\n").unwrap();

    let mut session = ProjectSession::default();
    let mut overlays = HashMap::from([(main.clone(), "fun main() -> i32 { 1 }\n".to_string())]);
    clue::check_project_with_session(&root, &overlays, CompileOptions::default(), &mut session)
        .unwrap();

    let cold = session.last_check_stats();
    assert!(
        cold.checked_bodies > 100,
        "the first check has to build the standard library's cache, got {cold:?}"
    );

    // One character longer, inside the body only.
    overlays.insert(main, "fun main() -> i32 { 100 }\n".to_string());
    clue::check_project_with_session(&root, &overlays, CompileOptions::default(), &mut session)
        .unwrap();

    let warm = session.last_check_stats();
    assert_eq!(
        warm.checked_bodies, 1,
        "one edited body must re-check one body, not {}: {warm:?}",
        warm.checked_bodies
    );
    assert_eq!(
        warm.missed_context, 0,
        "the type context must not move: {warm:?}"
    );
    assert_eq!(
        warm.missed_body, 1,
        "only the edited body changed: {warm:?}"
    );
    assert!(!warm.rebuilt_globals, "globals must be reused: {warm:?}");

    let _ = fs::remove_dir_all(root);
}

fn temp_root(name: &str) -> PathBuf {
    std::env::temp_dir().join(format!(
        "clue-{name}-{}-{}",
        std::process::id(),
        SystemTime::now()
            .duration_since(UNIX_EPOCH)
            .unwrap()
            .as_nanos()
    ))
}

#[test]
fn project_session_drops_removed_overlays() {
    let root = temp_root("removed-overlay");
    fs::create_dir_all(root.join("src")).unwrap();
    fs::write(
        root.join("Clue.toml"),
        "[package]\nname = \"cached\"\n\n[dependencies]\n",
    )
    .unwrap();
    fs::write(
        root.join("src/main.rid"),
        "mod util; fun main() -> i32 { util::value() }\n",
    )
    .unwrap();
    let util = root.join("src/util.rid");
    fs::write(&util, "pub fun value() -> i32 { 1 }\n").unwrap();
    let mut session = ProjectSession::default();
    let stale = HashMap::from([(util, "pub fun other() -> i32 { 1 }\n".to_string())]);

    let first =
        resolve_project_with_session(&root, &stale, CompileOptions::default(), &mut session)
            .unwrap();
    assert!(first.result.hir_diagnostics.iter().any(|diagnostic| {
        diagnostic
            .message
            .contains("unresolved name: `util::value`")
    }));

    let second = resolve_project_with_session(
        &root,
        &HashMap::new(),
        CompileOptions::default(),
        &mut session,
    )
    .unwrap();
    assert!(second.result.hir_diagnostics.iter().all(|diagnostic| {
        !diagnostic
            .message
            .contains("unresolved name: `util::value`")
    }));
    let _ = fs::remove_dir_all(root);
}

#[test]
fn project_accepts_an_unsaved_module_overlay() {
    let root = temp_root("unsaved-module");
    fs::create_dir_all(root.join("src")).unwrap();
    fs::write(
        root.join("Clue.toml"),
        "[package]\nname = \"overlay\"\n\n[dependencies]\n",
    )
    .unwrap();
    fs::write(
        root.join("src/main.rid"),
        "mod fresh; fun main() -> i32 { fresh::value() }\n",
    )
    .unwrap();
    let fresh = root.join("src/fresh.rid");
    let overlays = HashMap::from([(fresh, "pub fun value() -> i32 { 7 }\n".to_string())]);

    let analysis = resolve_project_with_session(
        &root,
        &overlays,
        CompileOptions::default(),
        &mut ProjectSession::default(),
    )
    .unwrap();

    assert!(
        analysis.result.success(),
        "{:#?}",
        analysis.result.hir_diagnostics
    );
    let _ = fs::remove_dir_all(root);
}

#[test]
fn project_session_invalidates_proc_macro_overlays() {
    if !has_c_compiler() {
        eprintln!("skipping proc-macro overlay test: no C compiler found");
        return;
    }
    let root = temp_root("proc-macro-overlay");
    fs::create_dir_all(root.join("macros/src")).unwrap();
    fs::create_dir_all(root.join("app/src")).unwrap();
    fs::write(
        root.join("macros/Clue.toml"),
        "[package]\nname = \"macros\"\n\n[lib]\nproc-macro = true\n\n[dependencies]\n",
    )
    .unwrap();
    let macro_source = root.join("macros/src/lib.rid");
    fs::write(
        &macro_source,
        "#[proc_macro_derive(Value)]\npub fun derive(_input: TokenStream) -> TokenStream { TokenStream::new() }\n",
    )
    .unwrap();
    fs::write(
        root.join("app/Clue.toml"),
        "[package]\nname = \"app\"\n\n[[bin]]\npath = \"src/main.rid\"\n\n[dependencies]\nmacros = { path = \"../macros\" }\n",
    )
    .unwrap();
    fs::write(
        root.join("app/src/main.rid"),
        "#[derive(macros::Value)]\nstruct Value {}\nfun main() -> i32 { generated() }\n",
    )
    .unwrap();

    let macro_version = |value| {
        format!(
            "#[proc_macro_derive(Value)]\npub fun derive(_input: TokenStream) -> TokenStream {{ TokenStream::from_str(\"fun generated() -> i32 {{ {value} }}\").unwrap_or(TokenStream::new()) }}\n"
        )
    };
    let mut session = ProjectSession::default();
    let first = resolve_project_with_session(
        &root.join("app"),
        &HashMap::from([(macro_source.clone(), macro_version(1))]),
        CompileOptions::default(),
        &mut session,
    )
    .unwrap();
    let first_revision = session.revision();
    assert!(first.source.source.contains("generated () -> i32 {1}"));

    let second = resolve_project_with_session(
        &root.join("app"),
        &HashMap::from([(macro_source, macro_version(2))]),
        CompileOptions::default(),
        &mut session,
    )
    .unwrap();
    assert!(session.revision() > first_revision);
    assert!(second.source.source.contains("generated () -> i32 {2}"));
    let _ = fs::remove_dir_all(root);
}

#[test]
fn session_tracks_manifest_width_and_invalidates_cached_diagnostics() {
    let root = temp_root("target-width");
    fs::create_dir_all(root.join("src")).unwrap();
    fs::write(
        root.join("src/main.rid"),
        "fun main() { let value = 4294967296usize; }",
    )
    .unwrap();
    let mut session = ProjectSession::default();
    for (target, narrow) in [("i686", true), ("x86_64", false), ("i686", true)] {
        fs::write(
            root.join("Clue.toml"),
            format!("[package]\nname = \"app\"\n[build]\ntarget = \"{target}-pc-windows-msvc\"\n"),
        )
        .unwrap();
        let check = |session: &mut ProjectSession| {
            clue::check_project_with_session(
                &root,
                &HashMap::new(),
                CompileOptions {
                    use_std: false,
                    pointer_width_bits: if narrow { 64 } else { 32 },
                },
                session,
            )
            .unwrap()
        };
        let first = check(&mut session);
        assert_eq!(
            first
                .result
                .type_result
                .diagnostics
                .iter()
                .any(|d| d.code == "E0011"),
            narrow,
            "{target}: {:?}",
            first.result.type_result.diagnostics
        );
        let cached = check(&mut session);
        assert!(Arc::ptr_eq(&first.result, &cached.result));
    }
    let _ = fs::remove_dir_all(root);
}
