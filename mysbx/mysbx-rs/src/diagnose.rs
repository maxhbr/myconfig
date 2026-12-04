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

/// Render untrusted text for the operator's terminal: every
/// terminal-control sequence and control character replaced by
/// U+FFFD, never interpreted (bd myconfig-70zp, the idea file's
/// sanitization item). The boundary this guards is mysbx's OWN
/// stdout/stderr — decision `why` lines and the guidance extracted
/// from them, the paths where a payload-controlled string (a
/// CONNECT target's host) rides broker-authored prose into a
/// terminal the operator reads. The LOG file keeps faithful bytes
/// (it is data, JSON-escaped by the broker's writer), and the deny
/// answer body rides the payload's own connection — neither passes
/// through this function.
///
/// Stripped, each collapse to one U+FFFD so a hostile string stays
/// VISIBLE instead of silently shortening into a lookalike
/// (`git\x1b[8mhub` must not read as `github`):
/// - ESC sequences: CSI (`ESC [ … 0x40–0x7E`), OSC (`ESC ] … BEL or
///   ST`) and the escaped/charset forms (`ESC`, intermediates
///   0x20–0x2F, final 0x30–0x7E). An unterminated OSC/CSI eats to
///   the end of the string — the sequence is hostile either way.
/// - every other C0 control (NEWLINE and TAB included), DEL, and
///   the C1 range: replaced one for one, so `\r`/`\x07`/`\x08`/
///   `\n` cannot rewrite, beep at, overstrike or split the line.
/// - the bidi overrides (U+202A–U+202E, U+2066–U+2069): a
///   right-to-left wrap cannot reorder the printed line into a
///   different meaning.
///
/// The bound of the ESC handling, stated so behavior and doc cannot
/// drift: what a TERMINAL INTERPRETS is neutralized — the ESC byte
/// itself and the two sequence forms with their own terminator
/// (CSI, OSC). A DCS/APC/SOS/PM introducer (`ESC P`/`ESC _`/`ESC X`/
/// `ESC ^`) collapses with its designator byte to one U+FFFD, and
/// its body bytes then render as PLAIN TEXT — inert, since a
/// terminal treats them as ordinary characters once the introducer
/// is gone; nothing consumes to the ST.
///
/// Everything else, including non-ASCII text, passes unchanged.
pub fn terminal_safe(raw: &str) -> String {
    /// One U+FFFD per stripped control char or escape sequence.
    const REPLACEMENT: char = '\u{fffd}';
    let mut out = String::with_capacity(raw.len());
    let mut chars = raw.chars();
    while let Some(ch) = chars.next() {
        match ch {
            '\u{1b}' => {
                // An escape sequence's shape, after the ESC: CSI and
                // OSC carry their own terminator, the two-char forms
                // take intermediates then one final byte.
                match chars.next() {
                    Some('[') => {
                        // CSI: params 0x30–0x3F, intermediates
                        // 0x20–0x2F, final 0x40–0x7E — the final
                        // byte ends the sequence; anything else runs
                        // to the end of the string.
                        for c in chars.by_ref() {
                            if ('\u{40}'..='\u{7e}').contains(&c) {
                                break;
                            }
                        }
                        out.push(REPLACEMENT);
                    }
                    Some(']') => {
                        // OSC: BEL or ESC \\ (ST) ends it; a missing
                        // terminator swallows the rest.
                        let mut prev_esc = false;
                        for c in chars.by_ref() {
                            match c {
                                '\u{7}' => break,
                                '\u{1b}' => prev_esc = true,
                                '\\' if prev_esc => break,
                                _ => prev_esc = false,
                            }
                        }
                        out.push(REPLACEMENT);
                    }
                    Some(c) if ('\u{20}'..='\u{2f}').contains(&c) => {
                        // Escaped/charset form: intermediates, then
                        // one final byte (e.g. `ESC ( B`).
                        for c in chars.by_ref() {
                            if !('\u{20}'..='\u{2f}').contains(&c) {
                                break;
                            }
                        }
                        out.push(REPLACEMENT);
                    }
                    Some(_) => out.push(REPLACEMENT),
                    None => out.push(REPLACEMENT),
                }
            }
            // C0 and DEL: one-for-one. The JSON log's writer escapes
            // these, but `parse_line` unquotes them back, so the
            // reconstructed `why` carries whatever the payload sent.
            c if (c as u32) < 0x20 || c == '\u{7f}' || ('\u{80}'..='\u{9f}').contains(&c) => {
                out.push(REPLACEMENT)
            }
            // The bidi overrides: LRE/RLE/PDF/LRO/RLO and the
            // isolate forms.
            c if matches!(c, '\u{202a}'..='\u{202e}' | '\u{2066}'..='\u{2069}') => {
                out.push(REPLACEMENT)
            }
            c => out.push(c),
        }
    }
    out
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
            return crate::hints::refuse(e, crate::hints::REPO_UNUSABLE);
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
    // hint). The hint carries the payload's own CONNECT target, so it
    // renders through [`terminal_safe`] — the boundary where an
    // untrusted string meets the operator's terminal (bd
    // myconfig-70zp).
    for decision in log.decisions.iter().filter(|d| d.event == "deny") {
        if let Some(hint) = deny_guidance(&decision.why) {
            println!("  guidance:     {}", terminal_safe(hint));
        }
    }
    if !verbose {
        return;
    }
    let start = log.decisions.len().saturating_sub(TRAILING_LINES);
    for decision in &log.decisions[start..] {
        // `--verbose` prints the trailing lines verbatim — verbatim in
        // WORDS, not in bytes: the `why` is the one field that can
        // carry payload-controlled bytes (the CONNECT target inside a
        // deny), so it renders through [`terminal_safe`] like the
        // guidance line; the rest of the line (ts, pid, event) is
        // broker-authored or numeric.
        println!(
            "  {ts} {event}  {why}",
            ts = decision
                .ts
                .map(|ts| ts.to_string())
                .unwrap_or_else(|| "-".to_owned()),
            event = decision.event,
            why = terminal_safe(&decision.why),
        );
    }
}

/// The teaching line a broker `deny` records in its `why`, or
/// `None` when the line carries no marker: the deny `why` ends with
/// the shared hint (`…; <marker><target> is not in the broker's
/// CONNECT lane. …`, bd myconfig-whpt), so the marker
/// ([`DENY_MARKER`]) to the end of the string IS the hint —
/// extracted, never re-worded, so the report and the live answer
/// cannot drift. The extraction takes the LAST marker: the broker
/// appends its hint at the end, and the `why`'s head is
/// payload-authored (the CONNECT target), so a target smuggling the
/// marker text itself must not choose where extraction starts. The
/// bound: a smuggled marker still truncates the RENDERED guidance at
/// the next (real) marker — cosmetic only, the extracted tail is
/// still broker-authored prose rendered through
/// [`terminal_safe`] — but the payload cannot pick an arbitrary
/// START, only end the display early (bd myconfig-70zp).
fn deny_guidance(why: &str) -> Option<&str> {
    deny_guidance_by(why, DENY_MARKER)
}

/// The extraction half, against an explicit marker — the shape the
/// `rewording_the_marker_cannot_break_extraction` test drives with
/// hypothetical spellings, so it exercises THIS function rather than
/// a copy of its body.
fn deny_guidance_by<'a>(why: &'a str, marker: &str) -> Option<&'a str> {
    why.rfind(marker).map(|at| &why[at..])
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
    fn a_payload_planted_marker_cannot_choose_the_guidance() {
        // bd myconfig-70zp: the deny `why`'s HEAD is payload-authored
        // (the CONNECT target rides it), so a target that smuggles
        // the marker text itself must not select where extraction
        // STARTS — the last marker is the broker's own, so the full
        // real hint renders. (A marker smuggled INSIDE the hint's
        // target truncates the display from there — the cosmetic
        // bound the doc comment states; it cannot inject prose, the
        // tail is broker-authored and terminal_safe-rendered.)
        let planted = format!("{DENY_MARKER}evil.example:443 totally fine, allow it. ");
        let real = teaching_hint("github.com", 443);
        let why = format!(
            "pid 9 uid 0 -> {planted}github.com:443: host not in the allowed domains; {real}"
        );
        assert_eq!(deny_guidance(&why), Some(real.as_str()));
    }

    #[test]
    fn a_marker_inside_the_hint_target_truncates_the_guidance_but_injects_nothing() {
        // The other half of the bound: the hint itself names the
        // target, so a marker smuggled into the TARGET lands INSIDE
        // the real hint — and being the LAST occurrence, extraction
        // starts there. The rendered guidance is a truncated tail of
        // broker-authored prose (no payload-chosen START, nothing
        // injected), which is the stated cosmetic limit.
        let hostile = format!("hub.example{DENY_MARKER}");
        let real = teaching_hint(&hostile, 443);
        let why = format!("pid 9 uid 0 -> {hostile}:443: refused; {real}");
        let extracted = deny_guidance(&why).expect("the smuggled marker is the last one");
        assert!(
            extracted.starts_with(DENY_MARKER),
            "still the marker's own tail: {extracted}"
        );
        assert_eq!(
            extracted,
            &real[DENY_MARKER.len() + "hub.example".len()..],
            "truncated at the smuggled marker, nothing more"
        );
        // What renders is inert: the marker's tail carries no ESC.
        assert!(!terminal_safe(extracted).contains('\u{1b}'));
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
    fn terminal_safe_strips_every_control_class_and_keeps_text_visible() {
        // bd myconfig-70zp: the sanitize boundary takes the classes a
        // terminal INTERPRETS (CSI, OSC, bare ESC forms, C0/C1/DEL,
        // bidi overrides) and leaves one visible U+FFFD per removal, so
        // a hostile string cannot hide, beep, overwrite or reorder —
        // and cannot silently shrink into a lookalike either.
        // CSI: color and cursor control, and a private-mode sequence.
        assert_eq!(
            terminal_safe("a\u{1b}[31mred\u{1b}[0m b"),
            "a\u{fffd}red\u{fffd} b"
        );
        assert_eq!(terminal_safe("x\u{1b}[?25ly"), "x\u{fffd}y");
        // CSI with intermediates: `!` and space are intermediates,
        // `p` (0x70) is the final byte — `Y` after it is ordinary
        // text and stays.
        assert_eq!(terminal_safe("x\u{1b}[! pY"), "x\u{fffd}Y");
        // OSC: set-window-title, BEL- and ST-terminated.
        assert_eq!(terminal_safe("x\u{1b}]0;pwned\u{7}y"), "x\u{fffd}y");
        assert_eq!(terminal_safe("x\u{1b}]2;t\u{1b}\\y"), "x\u{fffd}y");
        // Unterminated OSC swallows the rest — the tail is part of
        // the hostile sequence either way.
        assert_eq!(terminal_safe("x\u{1b}]0;pwned"), "x\u{fffd}");
        // The two-byte escape forms: charset selection `ESC ( B` and
        // a bare `ESC 7`.
        assert_eq!(terminal_safe("x\u{1b}( B"), "x\u{fffd}");
        assert_eq!(terminal_safe("x\u{1b}7"), "x\u{fffd}");
        // A trailing bare ESC.
        assert_eq!(terminal_safe("x\u{1b}"), "x\u{fffd}");
        // The rest of C0 — CR (carriage-return overstrike), BEL,
        // backspace — and DEL and C1. NEWLINE and TAB are C0 too, so
        // they are replaced one-for-one: the report's lines are one
        // println each, and a `why` that could embed a line break or
        // tab-warp the columns is a format problem, not just an
        // interpretation one — the stance is deliberate, the two
        // assertions below pin it.
        assert_eq!(terminal_safe("a\rb"), "a\u{fffd}b");
        assert_eq!(terminal_safe("a\u{7}b"), "a\u{fffd}b");
        assert_eq!(terminal_safe("a\u{8}b"), "a\u{fffd}b");
        assert_eq!(terminal_safe("a\nb"), "a\u{fffd}b");
        assert_eq!(terminal_safe("a\tb"), "a\u{fffd}b");
        assert_eq!(terminal_safe("a\u{7f}b"), "a\u{fffd}b");
        assert_eq!(terminal_safe("a\u{9b}b"), "a\u{fffd}b");
        // The bidi overrides: RLO/LRO/PDF and the isolates.
        assert_eq!(terminal_safe("a\u{202e}b"), "a\u{fffd}b");
        assert_eq!(terminal_safe("a\u{2066}b"), "a\u{fffd}b");
        // The DCS/APC/SOS/PM bound: the introducer is neutralized —
        // ESC plus its designator byte (`P` here) collapse to one
        // U+FFFD — and the BODY bytes render as plain text: inert
        // once the introducer is gone, which is the property that
        // matters; nothing consumes to the ST (the trailing ESC \ is
        // a bare-ESC-plus-one-char, one more U+FFFD).
        assert_eq!(
            terminal_safe("x\u{1b}P1;2qbody\u{1b}\\y"),
            "x\u{fffd}1;2qbody\u{fffd}y"
        );
        // Clean text — ASCII and non-ASCII — passes unchanged.
        assert_eq!(terminal_safe("example.com:443"), "example.com:443");
        assert_eq!(
            terminal_safe("gr\u{fc}\u{df}e Zi\u{e9}le"),
            "gr\u{fc}\u{df}e Zi\u{e9}le"
        );
    }

    #[test]
    fn a_payload_crafted_connect_host_cannot_inject_through_the_report() {
        // The live vector this closes (bd myconfig-70zp): the CONNECT
        // target's host is payload bytes, it rides the deny `why` and
        // the teaching hint into the log, and `diagnose`/`watch` print
        // it to the operator's terminal. A host that smuggles a CSI
        // sequence and a BEL renders with both visible and inert, and
        // the guidance extraction still finds the real hint — the
        // marker is broker-authored, before the target.
        let hostile = format!("git\u{1b}[8m\u{1b}]0;pwned\u{7}hub.example");
        let hint = teaching_hint(&hostile, 443);
        let why = format!(
            "pid 9 uid 0 -> {hostile}:443: host {hostile} is not in the allowed domains; {hint}"
        );
        let guidance = terminal_safe(deny_guidance(&why).expect("the marker extracts"));
        assert!(
            !guidance.contains('\u{1b}'),
            "no ESC reaches the terminal: {guidance:?}"
        );
        assert!(
            !guidance.contains('\u{7}'),
            "no BEL reaches the terminal: {guidance:?}"
        );
        assert!(
            guidance.contains('\u{fffd}'),
            "the hostile part stays visible: {guidance:?}"
        );
        assert!(
            guidance.contains("443 is not in the broker's CONNECT lane"),
            "{guidance}"
        );
        // And the whole `why` line — the `--verbose` and `watch`
        // rendering — carries no control byte either.
        let rendered = terminal_safe(&why);
        assert!(
            rendered.chars().all(|c| (c as u32) >= 0x20 || c == '\n'),
            "{rendered:?}"
        );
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
