// Copyright 2026 Maximilian Huber <oss@maximilian-huber.de>
// SPDX-License-Identifier: MIT
//! `mysbx diagnose egress` — read the `network = "proxy-only"` broker's
//! decision log back (docs/design/egress.md E1/E4, bd myconfig-n8kv.1.4).
//!
//! The broker writes one JSON object per decision to
//! `<sidecar>/egress/<pid>/decisions.jsonl`; the payload cannot reach
//! that file (it is outside the directory the sandbox binds). The sweep
//! merges each gone run's file into the durable
//! `<sidecar>/egress/log.jsonl` before removing its directory
//! (docs/design/egress.md E7), so this verb reads BOTH: the surviving
//! `<pid>/` directories and `log.jsonl` grouped by pid. This verb is
//! the other half of that design: what the broker recorded must be
//! readable afterwards, or the log is a write-only artefact.
//!
//! The verb only READS. It starts no sandbox, mutates nothing and needs no
//! pins, so it works on a host where the forwarder is stopped — which is
//! exactly when someone runs it.
//!
//! ## What it reports
//!
//! Per run (newest first): the pid, the first `listen` line (the channel
//! it opened), how many connections were admitted, how many hit an
//! unreachable upstream or an I/O failure, and — with `--verbose` — the
//! last few lines verbatim. `--json` prints the same as one JSON object
//! per run, so a script can consume it.
//!
//! The exit code is `0` whether or not there is anything to report: like
//! `status`, this verb reports, it does not judge. A missing sidecar is
//! `0` with a line saying so; a sidecar whose log directory cannot be read
//! is exit `70` (a real I/O failure, not an empty answer).

use std::path::{Path, PathBuf};

/// How many trailing decision lines `--verbose` shows per run.
const TRAILING_LINES: usize = 10;

/// The marker every teaching line opens with — the ONE spelling both
/// halves of the vocabulary share (bd myconfig-urlf): the broker's
/// deny path BUILDS the sentence from it, and [`deny_guidance`]
/// FINDS the sentence by it. Rewording it moves both sides together.
pub const DENY_MARKER: &str = "mysbx: egress denied: ";

/// The teaching line of a denial (bd myconfig-whpt, docs/design/
/// egress.md E4's `why` vocabulary): the ONE sentence the payload
/// and the operator both see, naming the refused target and where
/// the policy lives. The broker's deny path answers the payload's
/// CONNECT with this line as the HTTP body, and the log's `deny`
/// `why` carries it, so `mysbx diagnose egress` renders the same
/// guidance for a past denial — one vocabulary, two readers. It
/// names the operator's two edit surfaces (the sidecar `config.toml`
/// keys) and the read-back verb; it is DATA, never a dialog (the
/// non-interactive doctrine), and nothing about it grants anything.
pub fn teaching_hint(host: &str, port: u16) -> String {
    format!(
        "{DENY_MARKER}{host}:{port} is not in the broker's CONNECT lane. \
         The operator allows a target with the `allow-domains`/`connect-ports` or \
         `[[host-services]]` keys of the sidecar config.toml (`mysbx edit`), and \
         `mysbx diagnose egress` reads past decisions back."
    )
}

/// One parsed decision line.
#[derive(Debug, PartialEq, Eq)]
pub struct Decision {
    pub ts: Option<u64>,
    pub pid: Option<u32>,
    pub event: String,
    pub why: String,
}

/// One run's log.
#[derive(Debug, PartialEq, Eq)]
pub struct RunLog {
    pub pid: u32,
    pub path: PathBuf,
    pub decisions: Vec<Decision>,
}

impl RunLog {
    fn count(&self, event: &str) -> usize {
        self.decisions.iter().filter(|d| d.event == event).count()
    }

    /// The channel the run opened, from its first `listen` line.
    fn channel(&self) -> Option<&str> {
        self.decisions
            .iter()
            .find(|d| d.event == "listen")
            .map(|d| d.why.as_str())
    }
}

pub fn run(args: &[String], verbose_flag: bool) -> i32 {
    let mut json = false;
    let mut only: Option<u32> = None;
    // `--verbose` is a GLOBAL flag: the global parser stops at the verb, so
    // `mysbx diagnose egress --verbose` arrives here in the sub-verb's own
    // argv while `mysbx --verbose diagnose egress` arrives as the flag.
    let mut verbose = verbose_flag;
    let mut i = 0;
    while i < args.len() {
        match args[i].as_str() {
            "--json" => {
                json = true;
                i += 1;
            }
            "--verbose" => {
                verbose = true;
                i += 1;
            }
            // `--dry-run` is accepted and ignored: the verb has no side
            // effects, so there is nothing to preview (the `status`
            // precedent). Refusing it would suggest a side effect that
            // does not exist.
            "--dry-run" => i += 1,
            "--run" => {
                let raw = match args.get(i + 1) {
                    Some(raw) => raw,
                    None => {
                        eprintln!("mysbx diagnose egress: `--run` needs a pid");
                        return 2;
                    }
                };
                match raw.parse::<u32>() {
                    Ok(pid) => only = Some(pid),
                    Err(e) => {
                        eprintln!("mysbx diagnose egress: `--run {raw}` is not a pid: {e}");
                        return 2;
                    }
                }
                i += 2;
            }
            other => {
                eprintln!("mysbx diagnose egress: unexpected argument: {other}");
                eprintln!("{USAGE}");
                return 2;
            }
        }
    }
    let repo = match crate::repo::resolve_cwd() {
        Ok(repo) => repo,
        Err(e) => {
            eprintln!("mysbx: {e}");
            crate::hints::print(crate::hints::REPO_UNUSABLE);
            return crate::EXIT_INFRASTRUCTURE;
        }
    };
    let log_root = repo.sidecar.join("egress");
    let logs = match read_logs(&log_root) {
        Ok(logs) => logs,
        Err(e) => {
            eprintln!("mysbx diagnose egress: {e}");
            crate::hints::print(crate::hints::INFRASTRUCTURE);
            return crate::EXIT_INFRASTRUCTURE;
        }
    };
    let selected: Vec<&RunLog> = logs
        .iter()
        .filter(|log| only.map(|pid| log.pid == pid).unwrap_or(true))
        .collect();
    if json {
        for log in &selected {
            println!("{}", render_json(log));
        }
        return 0;
    }
    if selected.is_empty() {
        match only {
            Some(pid) => println!(
                "no egress decisions recorded for run {pid} (nothing at {}/ — a \
                 network = \"proxy-only\" run with a broker writes there)",
                log_root.display()
            ),
            None => println!(
                "no egress decisions recorded (nothing at {}); a network = \
                 \"proxy-only\" run with the per-run broker writes its decisions \
                 there",
                log_root.display()
            ),
        }
        return 0;
    }
    for (index, log) in selected.iter().enumerate() {
        if index > 0 {
            println!();
        }
        print_run(log, verbose);
    }
    0
}

/// The usage the verb prints on a bad command line.
pub const USAGE: &str =
    "usage: mysbx diagnose egress [--run <pid>] [--json] [--verbose] [--dry-run]";

fn print_run(log: &RunLog, verbose: bool) {
    println!(
        "run {pid}  ({path})",
        pid = log.pid,
        path = log.path.display()
    );
    match log.channel() {
        Some(channel) => println!("  channel:      {channel}"),
        None => println!("  channel:      (the log carries no listen line)"),
    }
    println!(
        "  decisions:    {total} ({allow} admissions, {deny} denials, {unreachable} unreachable, {io} io, {fatal} fatal)",
        total = log.decisions.len(),
        allow = log.count("allow"),
        deny = log.count("deny"),
        unreachable = log.count("unreachable"),
        io = log.count("io"),
        fatal = log.count("fatal"),
    );
    if log.count("unreachable") > 0 {
        println!(
            "  note:         the upstream could not be reached — the model proxy \
             (litellm.service) or the forwarder may be down"
        );
    }
    // A denial carries its teaching line (bd myconfig-whpt, egress.md
    // E4's `why` vocabulary): the broker's deny ANSWER and the log's
    // `deny` reason say the same thing, and so does the report — the
    // operator reading a past denial sees the same guidance the
    // payload saw live. ONE line PER DENIAL, not per run: the hint
    // names its own target, so a multi-denial run whose second target
    // was hidden under `--verbose` (bd myconfig-urlf) now shows every
    // refused target's guidance (a deny without the marker — an
    // older broker's line — renders nothing rather than a fabricated
    // hint).
    for decision in log.decisions.iter().filter(|d| d.event == "deny") {
        if let Some(hint) = deny_guidance(&decision.why) {
            println!("  guidance:     {hint}");
        }
    }
    if !verbose {
        return;
    }
    let start = log.decisions.len().saturating_sub(TRAILING_LINES);
    for decision in &log.decisions[start..] {
        println!(
            "  {ts} {event}  {why}",
            ts = decision
                .ts
                .map(|ts| ts.to_string())
                .unwrap_or_else(|| "-".to_owned()),
            event = decision.event,
            why = decision.why,
        );
    }
}

/// The teaching line a broker `deny` records in its `why`, or
/// `None` when the line carries no marker: the deny `why` ends with
/// the shared hint (`…; <marker><target> is not in the broker's
/// CONNECT lane. …`, bd myconfig-whpt), so the marker
/// ([`DENY_MARKER`]) to the end of the string IS the hint —
/// extracted, never re-worded, so the report and the live answer
/// cannot drift.
fn deny_guidance(why: &str) -> Option<&str> {
    deny_guidance_by(why, DENY_MARKER)
}

/// The extraction half, against an explicit marker — the shape the
/// `rewording_the_marker_cannot_break_extraction` test drives with
/// hypothetical spellings, so it exercises THIS function rather than
/// a copy of its body.
fn deny_guidance_by<'a>(why: &'a str, marker: &str) -> Option<&'a str> {
    why.find(marker).map(|at| &why[at..])
}

/// One run as a single JSON object: what `--json` prints.
fn render_json(log: &RunLog) -> String {
    format!(
        "{{\"pid\":{pid},\"log\":{log_path},\"channel\":{channel},\
         \"decisions\":{total},\"allow\":{allow},\"deny\":{deny},\"unreachable\":{unreachable},\
         \"io\":{io},\"fatal\":{fatal}}}",
        pid = log.pid,
        log_path = crate::result::quote(&log.path.to_string_lossy()),
        channel = match log.channel() {
            Some(channel) => crate::result::quote(channel),
            None => "null".to_owned(),
        },
        total = log.decisions.len(),
        allow = log.count("allow"),
        deny = log.count("deny"),
        unreachable = log.count("unreachable"),
        io = log.count("io"),
        fatal = log.count("fatal"),
    )
}

/// The durable consolidation log's path under an egress root.
pub fn durable_path(root: &Path) -> PathBuf {
    root.join("log.jsonl")
}

/// The decision sources of an egress root (docs/design/egress.md E4/
/// E7): the surviving per-run `<pid>/decisions.jsonl` files plus the
/// durable `log.jsonl`. SHARED by `diagnose egress` (as the runs it
/// summarizes) and `watch egress` (as the files it tails) so the
/// asserted equivalence — "the same sources `mysbx diagnose egress`
/// reads" — is a compiler-checked fact, not prose (bd
/// myconfig-urlf).
///
/// Returns the per-run paths with the pid each directory names (a
/// missing root is an empty list, not an error — a tail of a sidecar
/// that has never seen a brokered run starts with just the durable
/// path, and `read_logs` reads its own missing file as empty too).
/// Any OTHER read failure of the root is an error the caller reports
/// — `read_logs` refuses with it (the verb's exit-70 contract for a
/// sidecar it cannot read) while the watcher maps it to an empty set
/// (a poll that cannot list retries next cycle). `only` narrows the
/// per-run paths to one launcher pid — `watch --run`'s directory
/// filter (PR-119 finding 12); `None` keeps every run.
pub fn sources(root: &Path, only: Option<u32>) -> Result<(Vec<(u32, PathBuf)>, PathBuf), String> {
    let entries = match std::fs::read_dir(root) {
        Ok(entries) => entries,
        Err(e) if e.kind() == std::io::ErrorKind::NotFound => {
            return Ok((Vec::new(), durable_path(root)));
        }
        Err(e) => return Err(format!("cannot read {}: {e}", root.display())),
    };
    let mut runs = Vec::new();
    for entry in entries.flatten() {
        let name = entry.file_name().to_string_lossy().into_owned();
        let Ok(pid) = name.parse::<u32>() else {
            continue;
        };
        if only.is_some_and(|want| pid != want) {
            continue;
        }
        runs.push((pid, entry.path().join("decisions.jsonl")));
    }
    runs.sort_by_key(|(pid, _)| *pid);
    Ok((runs, durable_path(root)))
}

/// Read every run the egress root still knows about, newest pid first:
/// each surviving `<pid>/decisions.jsonl` directory, plus the runs the
/// sweep already reclaimed, reconstructed from the durable `log.jsonl`
/// grouped on the `pid` field (docs/design/egress.md E7). A pid that
/// has both is reported from the directory — the live record wins over
/// the consolidated history. A missing root is an empty list (no run
/// has written one yet); any other read failure is an error the caller
/// reports.
fn read_logs(root: &Path) -> Result<Vec<RunLog>, String> {
    // The surviving per-run directories, newest pid first (the final
    // sort is global).
    let mut logs = Vec::new();
    for (pid, path) in sources(root, None)?.0 {
        let text = match std::fs::read_to_string(&path) {
            Ok(text) => text,
            // A run directory whose log was never written (the broker
            // refused before it opened one) carries no decisions.
            Err(e) if e.kind() == std::io::ErrorKind::NotFound => continue,
            Err(e) => return Err(format!("cannot read {}: {e}", path.display())),
        };
        logs.push(RunLog {
            pid,
            decisions: text.lines().filter_map(parse_line).collect(),
            path,
        });
    }
    // `log.jsonl` carries the runs the sweep already reclaimed; its
    // lines carry the run's pid (E4), so grouping on the `pid` field
    // reconstructs the same per-run summary a live directory holds
    // (E7). A surviving directory is the live record, so its pid wins
    // over the history on overlap.
    let durable = durable_path(root);
    let text = match std::fs::read_to_string(&durable) {
        Ok(text) => text,
        // No sweep has consolidated under this sidecar yet: no run was
        // reclaimed, so there is no history to add.
        Err(e) if e.kind() == std::io::ErrorKind::NotFound => String::new(),
        Err(e) => return Err(format!("cannot read {}: {e}", durable.display())),
    };
    let mut history: Vec<RunLog> = Vec::new();
    for decision in text.lines().filter_map(parse_line) {
        let Some(pid) = decision.pid else {
            continue;
        };
        match history.iter_mut().find(|log| log.pid == pid) {
            Some(log) => log.decisions.push(decision),
            None if logs.iter().any(|log| log.pid == pid) => {}
            None => history.push(RunLog {
                pid,
                decisions: vec![decision],
                path: durable.clone(),
            }),
        }
    }
    logs.extend(history);
    logs.sort_by(|a, b| b.pid.cmp(&a.pid));
    Ok(logs)
}

/// Parse one JSONL line. The broker writes a flat object of scalars, so a
/// full JSON parser is not needed; a line that does not parse is SKIPPED
/// rather than failing the verb (a truncated final line from a killed
/// broker is expected).
pub fn parse_line(line: &str) -> Option<Decision> {
    let body = line.trim().strip_prefix('{')?.strip_suffix('}')?;
    let mut ts = None;
    let mut pid = None;
    let mut event = None;
    let mut why = None;
    for field in split_fields(body) {
        let (key, value) = field.split_once(':')?;
        let key = key.trim();
        let value = value.trim();
        match key {
            "\"ts\"" => ts = value.parse::<u64>().ok(),
            "\"pid\"" => pid = value.parse::<u32>().ok(),
            "\"event\"" => event = unquote(value),
            "\"why\"" => why = unquote(value),
            _ => {}
        }
    }
    Some(Decision {
        ts,
        pid,
        event: event?,
        why: why.unwrap_or_default(),
    })
}

/// Split a flat JSON object body at the commas that are NOT inside a
/// string, so a `why` containing a comma survives.
fn split_fields(body: &str) -> Vec<&str> {
    let mut fields = Vec::new();
    let mut start = 0;
    let mut in_string = false;
    let mut escaped = false;
    for (index, byte) in body.bytes().enumerate() {
        if escaped {
            escaped = false;
            continue;
        }
        match byte {
            b'\\' if in_string => escaped = true,
            b'"' => in_string = !in_string,
            b',' if !in_string => {
                fields.push(&body[start..index]);
                start = index + 1;
            }
            _ => {}
        }
    }
    fields.push(&body[start..]);
    fields
}

/// A JSON string value with its escapes resolved. Anything that is not a
/// quoted string yields `None`, which the caller treats as absent.
fn unquote(value: &str) -> Option<String> {
    let inner = value.strip_prefix('"')?.strip_suffix('"')?;
    let mut out = String::with_capacity(inner.len());
    let mut chars = inner.chars();
    while let Some(ch) = chars.next() {
        if ch != '\\' {
            out.push(ch);
            continue;
        }
        match chars.next()? {
            '"' => out.push('"'),
            '\\' => out.push('\\'),
            'n' => out.push('\n'),
            'r' => out.push('\r'),
            't' => out.push('\t'),
            'u' => {
                let hex: String = chars.by_ref().take(4).collect();
                let code = u32::from_str_radix(&hex, 16).ok()?;
                out.push(char::from_u32(code)?);
            }
            other => out.push(other),
        }
    }
    Some(out)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn the_teaching_hint_names_target_keys_and_verb() {
        // bd myconfig-whpt: the hint is the ONE sentence the payload
        // (in the deny answer's body) and the operator (in the report's
        // guidance line) both see — name the target, the two sidecar
        // keys, and the read-back verb, in one line.
        let hint = teaching_hint("example.com", 443);
        assert!(hint.contains("example.com:443"), "{hint}");
        assert!(hint.contains("allow-domains"), "{hint}");
        assert!(hint.contains("[[host-services]]"), "{hint}");
        assert!(hint.contains("mysbx diagnose egress"), "{hint}");
        assert_eq!(hint.lines().count(), 1, "one line: {hint}");
    }

    #[test]
    fn a_deny_guidance_line_is_extracted_verbatim_and_only_with_the_marker() {
        // The report re-renders the hint the broker recorded — the
        // marker to the end of the `why`, extracted, never re-worded,
        // so the report and the live answer cannot drift. A deny
        // from an older broker (no marker) renders no guidance rather
        // than a fabricated one.
        let hint = teaching_hint("example.com", 443);
        let why = format!(
            "pid 9 uid 0 -> example.com:443: host example.com is not in the allowed domains; {hint}"
        );
        assert_eq!(deny_guidance(&why), Some(hint.as_str()));
        assert_eq!(deny_guidance("pid 9 uid 0 -> x:1: old broker deny"), None);
        assert_eq!(deny_guidance(""), None);
    }

    #[test]
    fn rewording_the_marker_cannot_break_extraction() {
        // bd myconfig-urlf: the builder and the finder share one
        // constant, so a rewording moves both sides together. The
        // loop drives the real extraction against hypothetical
        // markers: a why carrying the marker it was built with
        // extracts, and the shipped pair stays coupled whatever the
        // marker says.
        for marker in [
            "mysbx: egress denied: ",
            "mysbx: egress refused: ",
            "a completely different spelling: ",
        ] {
            let expected = format!("{marker}x:1 is not in the lane");
            let why = format!(
                "pid 9 uid 0 -> x:1: the rule that refused; {marker}x:1 is not in the lane"
            );
            assert_eq!(
                deny_guidance_by(&why, marker),
                Some(expected.as_str()),
                "extraction finds the marker it was built with: {why}"
            );
            // The shipped pair: the produced hint always starts with
            // the searched marker, and the shipped extraction is
            // EXACT — a why carrying only a hypothetical spelling
            // extracts nothing.
            assert!(teaching_hint("example.com", 443).starts_with(DENY_MARKER));
            if marker != DENY_MARKER {
                assert_eq!(deny_guidance(&why), None, "extraction is exact: {why}");
            }
        }
    }

    #[test]
    fn the_teaching_hint_carries_the_marker_exactly_once() {
        // The sentence OPENS with the marker and never repeats it:
        // extraction takes the marker to the END of the `why`, so a
        // second occurrence inside the hint body would swallow the
        // rest of a `why` that continues after it.
        let hint = teaching_hint("example.com", 443);
        assert!(hint.starts_with(DENY_MARKER), "{hint}");
        assert_eq!(hint.matches(DENY_MARKER).count(), 1, "{hint}");
    }

    #[test]
    fn sources_enumerates_the_run_dirs_with_their_pids_and_the_durable_path() {
        // The per-run directories appear as `<pid>/decisions.jsonl`
        // with the pid each directory names (the key `read_logs`
        // groups by and `watch --run` filters on), newest pid first,
        // the durable path beside them; `only` narrows the per-run
        // set.
        let root =
            std::env::temp_dir().join(format!("mysbx-diagnose-sources-{}", std::process::id()));
        let _ = std::fs::remove_dir_all(&root);
        for name in ["11", "99", "notapid"] {
            let dir = root.join(name);
            std::fs::create_dir_all(&dir).unwrap();
        }
        let (runs, durable) = sources(&root, None).unwrap();
        let _ = std::fs::remove_dir_all(&root);
        assert_eq!(
            runs,
            vec![
                (11, root.join("11").join("decisions.jsonl")),
                (99, root.join("99").join("decisions.jsonl"))
            ]
        );
        assert_eq!(durable, root.join("log.jsonl"));
        // The `--run` filter: only that run's directory survives.
        let root =
            std::env::temp_dir().join(format!("mysbx-diagnose-sources-{}", std::process::id()));
        for name in ["11", "99"] {
            std::fs::create_dir_all(root.join(name)).unwrap();
        }
        let (runs, durable) = sources(&root, Some(99)).unwrap();
        let _ = std::fs::remove_dir_all(&root);
        assert_eq!(runs, vec![(99, root.join("99").join("decisions.jsonl"))]);
        assert_eq!(durable, root.join("log.jsonl"));
        // A missing root is an empty source list, never an error.
        let (runs, durable) = sources(&root, None).unwrap();
        assert!(runs.is_empty());
        assert_eq!(durable, root.join("log.jsonl"));
    }

    #[test]
    fn a_listen_line_parses() {
        let line = r#"{"ts":1794583068,"pid":9671,"event":"listen","why":"/run/user/1000/mysbx-egress/9669/litellm.sock -> 127.0.0.1:4777, confined by Landlock to that one port"}"#;
        let decision = parse_line(line).expect("parses");
        assert_eq!(decision.ts, Some(1794583068));
        assert_eq!(decision.pid, Some(9671));
        assert_eq!(decision.event, "listen");
        assert!(decision.why.contains("-> 127.0.0.1:4777"));
    }

    #[test]
    fn a_comma_inside_the_reason_survives() {
        let line =
            r#"{"ts":1,"pid":2,"event":"io","why":"pid 3 uid 0: cannot split the client, twice"}"#;
        let decision = parse_line(line).expect("parses");
        assert_eq!(decision.event, "io");
        assert_eq!(decision.why, "pid 3 uid 0: cannot split the client, twice");
    }

    #[test]
    fn escaped_quotes_and_newlines_round_trip() {
        let line = r#"{"ts":1,"pid":2,"event":"deny","why":"said \"no\"\nthen left"}"#;
        let decision = parse_line(line).expect("parses");
        assert_eq!(decision.why, "said \"no\"\nthen left");
    }

    #[test]
    fn a_truncated_or_foreign_line_is_skipped_not_fatal() {
        // The shape a broker killed mid-write leaves behind.
        assert!(parse_line(r#"{"ts":1,"pid":2,"event":"all"#).is_none());
        assert!(parse_line("not json at all").is_none());
        assert!(parse_line("{}").is_none());
    }

    #[test]
    fn the_counts_and_the_channel_come_from_the_lines() {
        let log = RunLog {
            pid: 7,
            path: PathBuf::from("/x/decisions.jsonl"),
            decisions: vec![
                Decision {
                    ts: Some(1),
                    pid: Some(7),
                    event: "listen".to_owned(),
                    why: "/run/user/1000/mysbx-egress/7/litellm.sock -> 127.0.0.1:4000".to_owned(),
                },
                Decision {
                    ts: Some(2),
                    pid: Some(7),
                    event: "allow".to_owned(),
                    why: "pid 9 uid 0 -> 127.0.0.1:4000".to_owned(),
                },
                Decision {
                    ts: Some(3),
                    pid: Some(7),
                    event: "allow".to_owned(),
                    why: "pid 10 uid 0 -> 127.0.0.1:4000".to_owned(),
                },
                Decision {
                    ts: Some(4),
                    pid: Some(7),
                    event: "unreachable".to_owned(),
                    why: "pid 11 uid 0 -> 127.0.0.1:4000: cannot connect".to_owned(),
                },
            ],
        };
        assert_eq!(log.count("allow"), 2);
        assert_eq!(log.count("unreachable"), 1);
        assert_eq!(log.count("deny"), 0);
        assert_eq!(
            log.channel(),
            Some("/run/user/1000/mysbx-egress/7/litellm.sock -> 127.0.0.1:4000")
        );
        let json = render_json(&log);
        assert!(json.starts_with("{\"pid\":7,"), "{json}");
        assert!(json.contains("\"allow\":2"), "{json}");
        // The `deny` event joins the vocabulary (bd myconfig-ew9s,
        // egress-connect.md E9): always counted, 0 here.
        assert!(json.contains("\"deny\":0"), "{json}");
        assert!(json.contains("\"unreachable\":1"), "{json}");
        assert!(json.ends_with('}'), "{json}");
    }

    #[test]
    fn a_missing_log_root_is_an_empty_list_not_an_error() {
        let root = std::env::temp_dir().join(format!("mysbx-diagnose-{}", std::process::id()));
        let _ = std::fs::remove_dir_all(&root);
        assert_eq!(read_logs(&root).unwrap(), Vec::new());
    }

    #[test]
    fn runs_are_listed_newest_first_and_bad_names_skipped() {
        let root = std::env::temp_dir().join(format!("mysbx-diagnose-runs-{}", std::process::id()));
        let _ = std::fs::remove_dir_all(&root);
        for name in ["11", "99", "notapid"] {
            let dir = root.join(name);
            std::fs::create_dir_all(&dir).unwrap();
            std::fs::write(
                dir.join("decisions.jsonl"),
                r#"{"ts":1,"pid":1,"event":"listen","why":"x"}"#,
            )
            .unwrap();
        }
        // A pid directory whose broker refused before opening a log.
        std::fs::create_dir_all(root.join("50")).unwrap();
        let logs = read_logs(&root).unwrap();
        let _ = std::fs::remove_dir_all(&root);
        assert_eq!(
            logs.iter().map(|log| log.pid).collect::<Vec<_>>(),
            vec![99, 11]
        );
    }

    #[test]
    fn a_missing_log_jsonl_leaves_the_per_run_dirs_unchanged() {
        // The old shape: no `log.jsonl` was ever consolidated (E7).
        let root =
            std::env::temp_dir().join(format!("mysbx-diagnose-durable-{}", std::process::id()));
        let _ = std::fs::remove_dir_all(&root);
        let dir = root.join("7");
        std::fs::create_dir_all(&dir).unwrap();
        std::fs::write(
            dir.join("decisions.jsonl"),
            r#"{"ts":1,"pid":7,"event":"listen","why":"dir only"}"#,
        )
        .unwrap();
        let logs = read_logs(&root).unwrap();
        let _ = std::fs::remove_dir_all(&root);
        assert_eq!(logs.len(), 1);
        assert_eq!(logs[0].pid, 7);
        assert_eq!(logs[0].channel(), Some("dir only"));
        assert_eq!(logs[0].path, dir.join("decisions.jsonl"));
    }

    #[test]
    fn gone_pids_come_from_log_jsonl_grouped_by_pid() {
        // Only `log.jsonl` survives: the sweep reclaimed both directories.
        let root = std::env::temp_dir().join(format!("mysbx-diagnose-hist-{}", std::process::id()));
        let _ = std::fs::remove_dir_all(&root);
        std::fs::create_dir_all(&root).unwrap();
        std::fs::write(
            root.join("log.jsonl"),
            concat!(
                r#"{"ts":1,"pid":5,"event":"listen","why":"a -> 127.0.0.1:1"}"#,
                "\n",
                r#"{"ts":2,"pid":5,"event":"allow","why":"pid 6 -> 127.0.0.1:1"}"#,
                "\n",
                r#"{"ts":3,"pid":9,"event":"listen","why":"b -> 127.0.0.1:2"}"#,
                "\n",
            ),
        )
        .unwrap();
        let logs = read_logs(&root).unwrap();
        let _ = std::fs::remove_dir_all(&root);
        assert_eq!(
            logs.iter().map(|log| log.pid).collect::<Vec<_>>(),
            vec![9, 5]
        );
        assert_eq!(logs[0].channel(), Some("b -> 127.0.0.1:2"));
        assert_eq!(logs[1].count("allow"), 1);
        // The reconstructed run names the durable file as its source.
        assert_eq!(logs[1].path, root.join("log.jsonl"));
    }

    #[test]
    fn a_surviving_dir_wins_over_log_jsonl_for_the_same_pid() {
        // The dir is the live record; its pid's history lines are ignored.
        let root =
            std::env::temp_dir().join(format!("mysbx-diagnose-overlap-{}", std::process::id()));
        let _ = std::fs::remove_dir_all(&root);
        let dir = root.join("5");
        std::fs::create_dir_all(&dir).unwrap();
        std::fs::write(
            dir.join("decisions.jsonl"),
            r#"{"ts":9,"pid":5,"event":"listen","why":"from the dir"}"#,
        )
        .unwrap();
        std::fs::write(
            root.join("log.jsonl"),
            concat!(
                r#"{"ts":1,"pid":5,"event":"listen","why":"stale history"}"#,
                "\n",
                r#"{"ts":2,"pid":5,"event":"allow","why":"stale too"}"#,
                "\n",
                r#"{"ts":3,"pid":9,"event":"listen","why":"b -> 127.0.0.1:2"}"#,
                "\n",
            ),
        )
        .unwrap();
        let logs = read_logs(&root).unwrap();
        let _ = std::fs::remove_dir_all(&root);
        assert_eq!(
            logs.iter().map(|log| log.pid).collect::<Vec<_>>(),
            vec![9, 5]
        );
        // pid 5 comes from the dir alone.
        assert_eq!(logs[1].decisions.len(), 1);
        assert_eq!(logs[1].channel(), Some("from the dir"));
        // pid 9 still appears from the history.
        assert_eq!(logs[0].path, root.join("log.jsonl"));
    }

    #[test]
    fn foreign_lines_in_log_jsonl_are_skipped_not_fatal() {
        let root = std::env::temp_dir().join(format!("mysbx-diagnose-bad-{}", std::process::id()));
        let _ = std::fs::remove_dir_all(&root);
        std::fs::create_dir_all(&root).unwrap();
        std::fs::write(
            root.join("log.jsonl"),
            concat!(
                "not json at all\n",
                r#"{"ts":1,"pid":5,"event":"all"#,
                "\n",
                // A line without a parsable pid cannot be grouped.
                r#"{"ts":1,"event":"allow","why":"no pid"}"#,
                "\n",
                r#"{"ts":2,"pid":5,"event":"allow","why":"pid 6 -> 127.0.0.1:1"}"#,
                "\n",
            ),
        )
        .unwrap();
        let logs = read_logs(&root).unwrap();
        let _ = std::fs::remove_dir_all(&root);
        assert_eq!(logs.len(), 1);
        assert_eq!(logs[0].pid, 5);
        assert_eq!(logs[0].count("allow"), 1);
    }
}
