// Copyright 2026 Maximilian Huber <oss@maximilian-huber.de>
// SPDX-License-Identifier: MIT
//! `mysbx watch egress` — tail-and-pretty-print the egress broker's
//! decision lines live (bd myconfig-whpt, docs/design/cli.md D33,
//! docs/design/egress.md E4/E7).
//!
//! A `tail -f` with the reader's line model: the same sources
//! `mysbx diagnose egress` reads — the surviving per-run
//! `<sidecar>/egress/<pid>/decisions.jsonl` files plus the durable
//! `<sidecar>/egress/log.jsonl` — but followed until interrupted
//! instead of summarized. The live per-run files show a running
//! brokered run's decisions as the broker appends them; the durable
//! log reads finished runs (the sweep consolidates there, E7).
//!
//! The verb only READS. It creates nothing and starts no process
//! beyond itself: no daemon, no listener, no poll of the broker —
//! the broker's own flush-per-line (E4) is what makes tailing work.
//! A line that does not parse is skipped, exactly like the diagnose
//! reader's (a broker killed mid-write leaves one); a PARTIAL line
//! (the write still in flight) waits for its rest instead of being
//! consumed half. An interrupt (Ctrl-C, SIGTERM) ends the verb the
//! way it ends `tail -f` — the signal's own exit, never a loop that
//! outlives its terminal.
//!
//! ## What it prints
//!
//! One line per decision: `<ts> <pid> <event>  <why>` — the raw
//! fields of E4's line format, unparsed `why` and all, prefixed with
//! the file the line came from on the first line of each source. A
//! per-run source prints its EXISTING lines when it joins (a live
//! run's log is bounded and current — the watcher that joins a
//! moment late still sees its `listen` line); the durable `log.jsonl`
//! is tailed from its END (the tail's own rule: history is
//! `diagnose egress`'s job). A source that disappears (its run's
//! directory swept) is dropped from the follow set; a source that
//! appears later (a new broker starting) joins it, so a long-lived
//! watch sees run after run.

use std::io::Write;
use std::path::PathBuf;
use std::time::Duration;

/// The poll interval of the follow loop: the broker flushes every
/// line (E4), so a quarter-second poll shows decisions as they
/// happen without a busy loop.
const POLL: Duration = Duration::from_millis(250);

/// The usage the verb prints on a bad command line.
pub const USAGE: &str = "usage: mysbx watch egress [--run <pid>] [--verbose] [--dry-run]";

pub fn run(args: &[String], verbose_flag: bool) -> i32 {
    let mut only: Option<u32> = None;
    // `--verbose` is a GLOBAL flag: the global parser stops at the
    // verb, so `mysbx watch egress --verbose` arrives here while
    // `mysbx --verbose watch egress` arrives as the flag (D29's
    // position rule, inherited). It widens the report to the raw
    // JSONL line beside the pretty one.
    let mut verbose = verbose_flag;
    let mut i = 0;
    while i < args.len() {
        match args[i].as_str() {
            "--verbose" => {
                verbose = true;
                i += 1;
            }
            // `--dry-run` is accepted and ignored: the verb has no
            // side effects, so there is nothing to preview (the
            // `status`/`diagnose egress` precedent).
            "--dry-run" => i += 1,
            "--run" => {
                let raw = match args.get(i + 1) {
                    Some(raw) => raw,
                    None => {
                        eprintln!("mysbx watch egress: `--run` needs a pid");
                        return 2;
                    }
                };
                match raw.parse::<u32>() {
                    Ok(pid) => only = Some(pid),
                    Err(e) => {
                        eprintln!("mysbx watch egress: `--run {raw}` is not a pid: {e}");
                        return 2;
                    }
                }
                i += 2;
            }
            other => {
                eprintln!("mysbx watch egress: unexpected argument: {other}");
                eprintln!("{USAGE}");
                return 2;
            }
        }
    }
    let repo = match crate::repo::resolve_cwd() {
        Ok(repo) => repo,
        Err(e) => {
            eprintln!("mysbx: {e}");
            return crate::EXIT_INFRASTRUCTURE;
        }
    };
    let log_root = repo.sidecar.join("egress");
    follow(&log_root, only, verbose)
}

/// One followed file: its path, how many bytes were already printed,
/// and whether it was announced on stdout.
struct Tailed {
    path: PathBuf,
    offset: usize,
    announced: bool,
    /// Whether this source's EXISTING lines print when it joins: a
    /// per-run `decisions.jsonl` (a live run's own log) prints from
    /// its START — a watcher that joined 50ms after the broker
    /// bound still sees the `listen` line, the context every later
    /// decision of that run reads against — while the durable
    /// `log.jsonl` (the never-pruned history, E7) is tailed from
    /// its END, the tail's own rule: history is `diagnose egress`'s
    /// job, this verb shows what happens from now on.
    from_start: bool,
}

/// Follow the egress root's decision sources, printing every NEW
/// line that parses. The set is re-listed every poll so a broker
/// that starts later joins the watch; a pid filter narrows the
/// per-run sources but not the durable log (its lines carry their
/// own pids, so the filter applies per line there).
fn follow(root: &std::path::Path, only: Option<u32>, verbose: bool) -> i32 {
    let mut sources: Vec<Tailed> = Vec::new();
    let durable = root.join("log.jsonl");
    loop {
        // Re-discover the run directories every poll: a new broker
        // binds a new `<pid>/decisions.jsonl`, and a swept one is
        // gone. `read_logs`'s sources are exactly the diagnose
        // reader's.
        let mut candidates: Vec<PathBuf> = Vec::new();
        if let Ok(entries) = std::fs::read_dir(root) {
            for entry in entries.flatten() {
                let name = entry.file_name().to_string_lossy().into_owned();
                let Ok(pid) = name.parse::<u32>() else {
                    continue;
                };
                if only.map(|want| pid != want).unwrap_or(false) {
                    continue;
                }
                candidates.push(entry.path().join("decisions.jsonl"));
            }
        }
        candidates.push(durable.clone());
        for path in candidates {
            let tailed = match sources.iter_mut().find(|t| t.path == path) {
                Some(t) => t,
                None => {
                    sources.push(Tailed {
                        path: path.clone(),
                        offset: 0,
                        announced: false,
                        from_start: path != durable,
                    });
                    sources.last_mut().expect("just pushed")
                }
            };
            let text = match std::fs::read_to_string(&tailed.path) {
                Ok(text) => text,
                // Not there yet, or swept mid-poll: nothing new.
                Err(_) => continue,
            };
            if !tailed.announced {
                tailed.offset = if tailed.from_start { 0 } else { text.len() };
                tailed.announced = true;
                println!("## watching {}", tailed.path.display());
                let _ = std::io::stdout().flush();
                if !tailed.from_start {
                    continue;
                }
                // A from-start source falls through: its existing
                // lines print below.
            }
            if text.len() < tailed.offset {
                // The file shrank (truncated, replaced): re-tail
                // from the end rather than printing a partial line.
                tailed.offset = text.len();
                continue;
            }
            // Advance only past the last COMPLETE line: a write
            // still in flight (E4 flushes per line, but the read can
            // land mid-`write_all`) leaves a partial tail that stays
            // for the next poll instead of being consumed half — a
            // consumed half-line would never print complete.
            let Some(last_nl) = text[tailed.offset..].rfind('\n') else {
                continue;
            };
            let consumed = tailed.offset + last_nl + 1;
            let fresh = &text[tailed.offset..consumed];
            tailed.offset = consumed;
            for line in fresh.split('\n') {
                if line.is_empty() {
                    continue;
                }
                // The pid filter for durable lines: the per-run
                // files were filtered at discovery, the durable
                // log's lines carry their own pids.
                if let Some(decision) = crate::diagnose::parse_line(line) {
                    if only.is_some_and(|want| decision.pid != Some(want)) {
                        continue;
                    }
                    println!(
                        "{} {} {}  {}",
                        decision
                            .ts
                            .map(|ts| ts.to_string())
                            .unwrap_or_else(|| "-".to_owned()),
                        decision
                            .pid
                            .map(|p| p.to_string())
                            .unwrap_or_else(|| "-".to_owned()),
                        decision.event,
                        decision.why
                    );
                    if verbose {
                        println!("  raw: {line}");
                    }
                }
            }
            let _ = std::io::stdout().flush();
        }
        std::thread::sleep(POLL);
    }
}
