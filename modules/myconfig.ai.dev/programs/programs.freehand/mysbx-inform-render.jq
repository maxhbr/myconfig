# Copyright 2026 Maximilian Huber <oss@maximilian-huber.de>
# SPDX-License-Identifier: MIT
#
# Renders the freehand `/mysbx-inform` skill from the shared fragments
# (the mysbx flake's `lib.mysbxInformFragments`, passed in below):
# `{{key}}` placeholders in the template are substituted with this
# run's MYSBX_* environment. The semantics mirror pi's renderer
# (programs.pi-coding-agent/mysbx-inform-extension.ts): known keys get
# their value, unknown keys render empty.
# Inputs: --arg backend, --arg network, --slurpfile
# backends backends.json, --slurpfile networks networks.json,
# --rawfile text template.md.
$backends[0] as $backends
| $networks[0] as $networks
| def vars: {
    backend: $backend,
    host: ($ENV.MYSBX_HOST // "unknown (MYSBX_HOST unset)"),
    multiplexer_line: (
      if ($ENV.MYSBX_MULTIPLEXER // "") != "" and $ENV.MYSBX_MULTIPLEXER != "none"
      then "- **Multiplexer payload**: `\($ENV.MYSBX_MULTIPLEXER)` — the interactive payload the sandbox started."
      else "" end),
    session_line: (
      if ($ENV.MYSBX_SESSION_NAME // "") != ""
      then "- **Session**: `\($ENV.MYSBX_SESSION_NAME)`"
      else "" end),
    backend_description: ($backends[$backend] //
      "This backend is not in the rendered capability table; consult the design docs below."),
    network: $network,
    network_description: ($networks[$network] //
      "Unknown policy; consult the design docs below before making network assumptions."),
    egress_section: (
      if ($ENV.MYSBX_EGRESS_PROXY // "") != ""
      then "**Egress endpoint** (use this for ALL model requests): `\($ENV.MYSBX_EGRESS_PROXY)` — the in-sandbox relay (`MYSBX_EGRESS_PROXY`). A paired run (allowlist keys under the profile) additionally sets `HTTP(S)_PROXY`/`NO_PROXY` pointing at the same relay for proxy-honoring tools."
      else "" end),
    persistence_note: (
      if ($ENV.MYSBX_SESSION_NAME // "") != ""
      then "**This is a clone session (`\($ENV.MYSBX_SESSION_NAME)`)**, not a live run: the repo path you see is the session's clone under the sidecar, the `__worktrees` sibling is the session's own — both persist between runs of this session but are `session destroy`'s to remove, and host repo and host worktrees are not mounted at all. No state-dirs are bound in a session: everything outside the clone and its worktrees is ephemeral. Bring work back to the host repo through the handoff verbs (`mysbx session fetch` / `session merge` / `session push` from the host), not through shared state."
      else "" end),
    env_var_lines: (
      ["MYSBX_MULTIPLEXER", "MYSBX_HOST", "MYSBX_EGRESS_PROXY",
       "MYSBX_SESSION_NAME", "MYSBX_MICROVM_NESTED_VIRT"]
      | map(select(($ENV[.] // "") != ""))
      | map("- `\(.)` — `\(if (($ENV[.] | length) > 120) or ($ENV[.] | contains("\n"))
          then "<set, \($ENV[.] | length) chars>"
          else $ENV[.] end)`")
      | join("\n"))
  };
$text
| gsub("\\{\\{(?<key>[a-zA-Z0-9_]+)\\}\\}"; (vars[.key] // "") | tostring)
