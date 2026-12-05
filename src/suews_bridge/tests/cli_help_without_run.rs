//! `suews-engine --help` in a build without `run` says what the build lacks (gh#2645).
#![cfg(not(all(feature = "physics", feature = "arrow-output")))]
// contract: C-TOOLING

use std::process::Command;

#[test]
fn help_without_run_names_the_features_run_needs() {
    let out = Command::new(env!("CARGO_BIN_EXE_suews-engine"))
        .arg("--help")
        .output()
        .expect("invoke suews-engine binary");

    assert!(out.status.success(), "--help should exit 0");
    let stdout = String::from_utf8_lossy(&out.stdout);
    assert!(
        stdout.contains("no `run` command"),
        "help should say this build has no run command:\n{stdout}"
    );
    // clap may re-wrap long help text, so compare with whitespace collapsed.
    let text = stdout.split_whitespace().collect::<Vec<_>>().join(" ");
    // The kernel has to be built before the engine, so the steps must appear
    // in that order.
    let mut last = 0;
    for expected in [
        "make -C src/suews all",
        "cargo build --manifest-path src/suews_bridge/Cargo.toml --features physics,arrow-output",
        "suews run <config>",
    ] {
        let pos = text[last..].find(expected).unwrap_or_else(|| {
            panic!("help should contain `{expected}` after the previous step:\n{stdout}")
        });
        last += pos + expected.len();
    }
}
