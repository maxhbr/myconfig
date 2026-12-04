// Copyright 2026 Maximilian Huber <oss@maximilian-huber.de>
// SPDX-License-Identifier: MIT
//! `mysbx watch egress` — tail-and-pretty-print the egress broker's
//! decision lines live (bd myconfig-whpt, docs/design/cli.md D33,
//! docs/design/egress.md E4/E7).
//!
//! A `tail -f` with the reader's line model: the same sources
//! `mysbx diagnose egress` reads — by construction, both verbs
//! enumerate them through [`crate::diagnose::sources`] (bd
//! myconfig-urlf): the surviving per-run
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
//! directory swept) is dropped from the follow set — handle CLOSED
//! (PR-119 round-2 I), not merely skipped: a held handle pins the
//! deleted inode (one leaked descriptor per swept run) and a later
//! run reusing the pid would append to a new file the stale handle
//! never sees; each poll also compares the on-disk `(dev, inode)`
//! with the handle's and re-tails when they differ. A source that
//! appears later (a new broker starting) joins it, so a long-lived
//! watch sees run after run. A line the sweep consolidated into
//! `log.jsonl` after the watcher printed it from the live source
//! prints ONCE, never twice (PR-119 finding 13) — the dedupe
//! consults ONLY durable-log lines (round-2 H: two identical
//! CONNECTs of a live run within one second are two decisions,
//! not one), and each poll reads only the bytes beyond its offset,
//! never the never-pruned history again. The `--run` filter names
//! the LAUNCHER's pid — the run directory's name, `diagnose`'s
//! key; the per-run sources are filtered by directory, the durable
//! log per line (its lines carry the BROKER's pid, a different
//! process's, PR-119 finding 12).

use std::io::{Read as _, Seek as _, SeekFrom, Write};
use std::path::PathBuf;
use std::time::Duration;

/// The poll interval of the follow loop: the broker flushes every
/// line (E4), so a quarter-second poll shows decisions as they
/// happen without a busy loop.
const POLL: Duration = Duration::from_millis(250);

/// How many printed lines the watcher remembers for the
/// consolidation dedupe (PR-119 finding 13, bd myconfig-z5we): a
/// swept per-run source's lines reappear in `log.jsonl` moments
/// later (the sweep's E7 consolidation), and a watcher that
/// printed them from the live file must not print them again. The
/// sweep dedupes the same way — by exact line bytes — so the same
/// key works. Bounded because the memory is the watcher's own: a
/// run's log is a handful of lines, and a `deny` storm is capped by
/// the broker's per-connection rate, not by this set.
const DEDUPE_CAPACITY: usize = 4096;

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
            return crate::hints::refuse(e, crate::hints::REPO_UNUSABLE);
        }
    };
    let log_root = repo.sidecar.join("egress");
    follow(&log_root, only, verbose)
}

/// One followed file: its path, the open handle the loop seeks (the
/// PR-119 finding 13 rule: read only the bytes BEYOND the offset,
/// never the whole never-pruned history every 250 ms), how many
/// bytes were already printed, and whether it was announced on
/// stdout.
struct Tailed {
    path: PathBuf,
    file: Option<std::fs::File>,
    /// The identity (`(dev, inode)`) of the file `file` reads — the
    /// replaced-file detector of PR-119 round-2 I: a swept run's
    /// directory can be REUSED by a later run (pids cycle), and the
    /// old handle stays on the deleted inode, showing nothing of
    /// the new file. Each poll compares the identity and re-opens
    /// when it changed (the truncate case the old shrink guard
    /// covered is the same re-tail, minus the leak).
    id: Option<(u64, u64)>,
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

/// The watcher's dedupe memory (PR-119 finding 13): the exact line
/// bytes of the last [`DEDUPE_CAPACITY`] lines printed from the
/// PER-RUN sources, so a line the sweep later consolidated into
/// `log.jsonl` — after the watcher printed it from the live file —
/// is recognized when the durable log re-feeds it, and prints
/// once, never twice. The CHECK runs only for durable-log lines
/// (PR-119 round-2 H): two identical CONNECTs of a live run
/// within one second are separate decisions, and a per-run check
/// ate the second one. Same membership key the sweep's own
/// consolidation uses.
fn dedupe_remember(seen: &mut std::collections::HashSet<String>, line: &str) {
    if seen.len() >= DEDUPE_CAPACITY {
        // Over capacity: drop the memory, not the oldest entry —
        // a hash set has no order to evict by. A watcher that
        // followed 4096 distinct lines has left the realistic
        // window where a sweep re-feeds a just-printed line; the
        // worst case after the reset is one duplicate, not a loop.
        seen.clear();
    }
    seen.insert(line.to_owned());
}

/// Follow the egress root's decision sources, printing every NEW
/// line that parses. The set is re-listed every poll so a broker
/// that starts later joins the watch; a pid filter narrows the
/// per-run sources by their DIRECTORY (the launcher's pid — the
/// directory's name, `diagnose`'s key) and the durable log PER
/// LINE (its lines interleave every run's). The line-level filter
/// must NOT run on the per-run sources (PR-119 finding 12): a
/// decision line's `pid` field is the BROKER's pid (E4), never the
/// directory-naming launcher pid, so a per-run line filter
/// compared the two against each other and rejected every line of
/// the very run `--run` asked for.
fn follow(root: &std::path::Path, only: Option<u32>, verbose: bool) -> i32 {
    use std::os::unix::fs::MetadataExt as _;
    let mut sources: Vec<Tailed> = Vec::new();
    // The dedupe memory (finding 13): lines already printed from a
    // per-run source, keyed by exact line bytes — recorded on the
    // per-run prints, consulted ONLY for lines read from
    // `log.jsonl` (round-2 H), the one source the sweep re-feeds.
    let mut seen: std::collections::HashSet<String> = std::collections::HashSet::new();
    loop {
        // Re-discover the run directories every poll: a new broker
        // binds a new `<pid>/decisions.jsonl`, and a swept one is
        // gone. The discovery IS `diagnose::sources` (bd
        // myconfig-urlf) — the same helper `read_logs` summarizes
        // from, so the two verbs cannot drift on what counts as a
        // source. A poll that cannot list the root retries next
        // cycle (the diagnose verb is the one that reports an
        // unreadable sidecar; the watcher's `follow` loop must keep
        // tailing what it can).
        let (runs, durable) = crate::diagnose::sources(root, only)
            .unwrap_or_else(|_| (Vec::new(), crate::diagnose::durable_path(root)));
        let mut candidates: Vec<PathBuf> = runs.into_iter().map(|(_, path)| path).collect();
        // PR-119 round-2 I: a source that is no longer a candidate —
        // its run swept, or the `--run` filter changed nothing but
        // the directory vanished — is DROPPED, handle and all: the
        // handle held a deleted inode open (one leaked descriptor
        // per swept run) and a later run reusing the pid would have
        // appended to a NEW file the stale handle never saw.
        candidates.push(durable.clone());
        sources.retain(|t| candidates.contains(&t.path));
        for path in candidates {
            let tailed = match sources.iter_mut().find(|t| t.path == path) {
                Some(t) => t,
                None => {
                    sources.push(Tailed {
                        path: path.clone(),
                        file: None,
                        id: None,
                        offset: 0,
                        announced: false,
                        from_start: path != durable,
                    });
                    sources.last_mut().expect("just pushed")
                }
            };
            // The identity check (round-2 I): compare the file on
            // DISK with the one the handle reads — a replaced file
            // (the pid directory removed and recreated) means the
            // handle is stale and the offset belongs to another
            // inode: re-open and re-tail. This is also the
            // truncate/rename detector the old shrink guard was.
            // `metadata` follows symlinks like the `File::open` that
            // recorded `tailed.id`, so a symlinked log compares the
            // same inode on both sides.
            let disk_id = std::fs::metadata(&tailed.path)
                .ok()
                .map(|md| (md.dev(), md.ino()));
            let stale = tailed.file.is_some() && disk_id != tailed.id;
            if stale {
                tailed.file = None;
                tailed.announced = false;
                tailed.offset = 0;
            }
            // Read only the bytes beyond the offset (finding 13): a
            // `log.jsonl` of months never shrinks the watcher's cost —
            // every poll seeks and reads what the brokers wrote since
            // the last one. The handle is opened lazily and kept
            // between polls; the identity check above is what keeps
            // it honest.
            let file = match &mut tailed.file {
                Some(f) => f,
                None => match std::fs::File::open(&tailed.path) {
                    Ok(f) => {
                        let md = f.metadata().ok();
                        tailed.id = md.map(|m| (m.dev(), m.ino()));
                        tailed.file = Some(f);
                        tailed.file.as_mut().expect("just set")
                    }
                    // Not there yet, or swept mid-poll: nothing new.
                    Err(_) => continue,
                },
            };
            let end = match file.seek(SeekFrom::End(0)) {
                Ok(end) => end as usize,
                Err(_) => continue,
            };
            if !tailed.announced {
                tailed.offset = if tailed.from_start { 0 } else { end };
                tailed.announced = true;
                println!("## watching {}", tailed.path.display());
                let _ = std::io::stdout().flush();
                if !tailed.from_start {
                    continue;
                }
                // A from-start source falls through: its existing
                // lines print below.
            }
            if end < tailed.offset {
                // The file shrank under the same identity (truncated
                // in place): re-tail from the end.
                tailed.offset = end;
                continue;
            }
            if end == tailed.offset {
                continue; // nothing new this poll
            }
            if file.seek(SeekFrom::Start(tailed.offset as u64)).is_err() {
                continue;
            }
            // Read only the new region, and advance only past the
            // last COMPLETE line: a write still in flight (E4
            // flushes per line, but the read can land mid-`write_all`)
            // leaves a partial tail that stays for the next poll
            // instead of being consumed half — a consumed half-line
            // would never print complete.
            let mut fresh = String::new();
            if file
                .take((end - tailed.offset) as u64)
                .read_to_string(&mut fresh)
                .is_err()
            {
                continue; // not valid UTF-8 (yet): try again next poll
            }
            let Some(last_nl) = fresh.rfind('\n') else {
                continue;
            };
            let consumed = tailed.offset + last_nl + 1;
            tailed.offset = consumed;
            let is_durable = tailed.path == durable;
            for line in fresh[..last_nl].split('\n') {
                if line.is_empty() {
                    continue;
                }
                // The consolidation dedupe (finding 13, scoped by
                // round-2 H): only a DURABLE-LOG line is checked —
                // that is the one place a re-feed can come from
                // (the sweep's E7 consolidation). A line from a
                // per-run file is ALWAYS a decision of this moment:
                // two identical CONNECTs within one second
                // (whole-second timestamps, short `why`) are two
                // decisions, and the old check-on-every-source ate
                // the second one.
                if is_durable && seen.contains(line) {
                    continue;
                }
                // The pid filter: the per-run sources were filtered
                // at discovery (their directory IS the launcher's
                // pid); the durable log interleaves every run's
                // lines, so its filter is per line — on the line's
                // OWN pid field (the broker's, E4), the same key
                // `diagnose`'s history grouping uses (finding 12:
                // never on the per-run sources, where the two pid
                // spellings differ).
                if let Some(decision) = crate::diagnose::parse_line(line) {
                    if is_durable && only.is_some_and(|want| decision.pid != Some(want)) {
                        continue;
                    }
                    // The `why` is the one field that can carry
                    // payload-controlled bytes (a CONNECT target
                    // inside a deny), so the live line renders through
                    // the same terminal boundary the summarizing verb
                    // uses (bd myconfig-70zp); the `raw:` print below
                    // needs nothing — the broker's JSON writer already
                    // escapes every control byte.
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
                        crate::diagnose::terminal_safe(&decision.why)
                    );
                    if verbose {
                        println!("  raw: {line}");
                    }
                    // The memory holds the PER-RUN prints (the
                    // lines a consolidation will re-feed); the
                    // durable prints need no memory — a duplicate
                    // written INTO log.jsonl by the broker stream
                    // itself is the history's own content, shown as
                    // it comes.
                    if !is_durable {
                        dedupe_remember(&mut seen, line);
                    }
                }
            }
            let _ = std::io::stdout().flush();
        }
        std::thread::sleep(POLL);
    }
}
