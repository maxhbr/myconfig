<!--
Copyright 2026 Maximilian Huber <oss@maximilian-huber.de>
SPDX-License-Identifier: MIT
-->

# Related work: other sandboxing tools for AI coding agents

Status: **pointers, not evaluations**. Landscape and activity data
checked 2026-12-03
via GitHub search and API (`sandbox AI coding agent`, `bubblewrap agent`,
`landlock sandbox agent`, `microsandbox`, …). Star counts are a snapshot,
not a ranking; treat sub-100 numbers as "exists, small".
Corrections belong here, not in [`feature-comparison.md`](./feature-comparison.md),
which covers only the legacy tiers inside this repository.

Legend for the status column (judged from the last push to the default
branch at snapshot time): **active** ≤ 1 month, **dormant** ≤ 6 months,
**stale** > 6 months, **archived** = repository archived.

A 2026-12-03 distillation of what is worth learning from these projects
lives in [`ideas/`](./ideas/) — one self-contained file per candidate
workstream, with backend matrices and open questions.

## Local sandboxing CLIs (direct peers of mysbx)

| Tool | Mechanism | Status | Notes |
| --- | --- | --- | --- |
| [OpenShell](https://github.com/ai-openshell/openshell) | kernel-level FS/syscall/network enforcement per declared policy; gateway + supervisor + sandbox; Docker/Podman/VM backends | ★ 22k, active | Rust, CNCF-hosted (NVIDIA docs). Agents never see credentials; they are injected only into requests to approved endpoints (cf. the LiteLLM egress lane). Formally verified policy diffs before a change takes effect. Linux/macOS/WSL2 |
| [oh-my-agentic-coder (omac)](https://github.com/TNG/oh-my-agentic-coder) | Seatbelt (macOS), bubblewrap + Landlock (Linux) | ★ 61, active | Go, TNG. Harness-agnostic wrapper for OpenCode, Claude Code, Copilot, Codex, Pi, CodeWhale: harness can *use* skills/secrets without having direct access; omac bridges and audits |
| [greywall](https://github.com/GreyhavenHQ/greywall) | bubblewrap + Landlock + seccomp + eBPF monitoring + TUN capture; no containers | ★ 318, dormant | deny-by-default; egress via greyproxy with a live dashboard (closest analogue to the egress broker) |
| [cplt](https://github.com/navikt/cplt) | per-agent wrappers (Copilot CLI, Claude Code, OpenCode, Gemini CLI, Pi, goose, …) | ★ 154, active | Rust CLI by navikt |
| [box](https://github.com/strands-agents/box) | OS sandbox plus a policy layer checking every agent action (files, commands, network, MCP) | ★ 695, active | part of the strands agent stack |
| [hazmat](https://github.com/dredozubov/hazmat) | user isolation, sandboxed execution, network controls, backup/rollback | ★ 183, active | Go; claims TLA+ verified containment |
| [agent-jail](https://github.com/Michaelliv/agent-jail) | strongest available backend per platform: Landlock (Linux), Seatbelt (macOS), container fallback | ★ 15, dormant | one static binary; portable FS sandbox for untrusted subprocesses |
| [temenos](https://github.com/tta-lab/temenos) | Seatbelt / bubblewrap | ★ 11, dormant | small, YAGNI-oriented |
| [sbh](https://github.com/lionkor/sbh) | bubblewrap convenience script | ★ 12, active | |
| [devsandbox](https://github.com/zekker6/devsandbox) | per-project sandbox that keeps the real dev environment (mise-managed tools) | ★ 16, active | Go |
| [ai-bwrap](https://github.com/didvc/ai-bwrap) | bubblewrap | ★ 34, dormant | one wrapper, any agent |
| [bubblewrap-ai](https://github.com/umago/bubblewrap-ai) | bubblewrap | ★ 28, dormant | Go |
| [opencode-sandbox](https://github.com/Hamza-Abili/opencode-sandbox) | bubblewrap (Linux) / Seatbelt (macOS), as an OpenCode plugin | ★ 9, active | shifts the boundary: agent shell commands run sandboxed *by default* |
| [ClaudeCage](https://github.com/PACHAKUTlQ/ClaudeCage) | bubblewrap, packaged as one portable executable | ★ 157, **archived** | Claude Code only |
| [claude-desktop-hardened-linux](https://github.com/techtoboggan/claude-desktop-hardened-linux) | bubblewrap packaging of Claude Desktop | ★ 13, active | |

## microVM-based (peers of the `krun` / `microvm-qemu` backends)

| Tool | Mechanism | Status | Notes |
| --- | --- | --- | --- |
| [microsandbox](https://github.com/superradcompany/microsandbox) | libkrun microVMs | ★ 9.3k, active | the most prominent project on the same primitive the direct `krun` backend uses; library + CLI + MCP server |
| [monkeybox](https://github.com/vbuterin/monkeybox) | microsandbox + libkrun wrapped in a nix flake | ★ 13, active | explicit-grant environments, KVM, no Docker |
| [agents-sandbox](https://github.com/inoio/agents-sandbox) | one microVM per project | ★ 93, active | host-side secret injection for Claude Code, opencode, pi |
| [clawk](https://github.com/clawkwork/clawk) | disposable Linux VM per agent | ★ 1.1k, dormant | "a VM, not your laptop" |
| [claude-code-devcontainer](https://github.com/trailofbits/claude-code-devcontainer) | devcontainer | ★ 981, **archived** | by Trail of Bits, for audits / untrusted code review (bypass mode) |

## Container-based

| Tool | Mechanism | Status | Notes |
| --- | --- | --- | --- |
| [clampdown](https://github.com/89luca89/clampdown) | hardened container sandbox, ~150 seccomp syscalls blocked, Landlock net policy (TCP 443/53 only) | ★ 132, active | documents its per-profile seccomp/Landlock matrix |
| [celesto](https://github.com/CelestoAI/celesto) | sandboxes for coding agents, CI runners, RL training | ★ 2.2k, active | |
| [SPACE](https://github.com/perplexityai/SPACE) | pluggable-runtime sandboxes | ★ 2.2k, active | by Perplexity, Rust |
| [arrakis](https://github.com/abshkbh/arrakis) | self-hosted sandbox for agent code execution / computer use | ★ 900, stale | Go, Docker-based |

## Harness-native sandboxes (the built-in competition)

- **Claude Code**: sandboxed bash with read-only shell snapshots —
  bubblewrap on Linux, Seatbelt on macOS (see the sandboxing docs page).
- **OpenAI Codex CLI**: Landlock/Seatbelt sandbox with approval-based
  escalation; `danger-full-access` as the explicit opt-out.
- **Gemini CLI**: container-based sandboxing (`--sandbox`).

These bind the sandbox to one harness; mysbx and the peers above are
harness-agnostic by design (the agent-kind registry).

| Harness | Repository | Status |
| --- | --- | --- |
| Claude Code | [anthropics/claude-code](https://github.com/anthropics/claude-code) | ★ 158k, active |
| Codex CLI | [openai/codex](https://github.com/openai/codex) | ★ 137k, active |
| Gemini CLI | [google-gemini/gemini-cli](https://github.com/google-gemini/gemini-cli) | ★ 110k, active |

## Cloud sandbox SDKs (not local, for completeness)

| Tool | Status | Notes |
| --- | --- | --- |
| [E2B](https://github.com/e2b-dev/E2B) | ★ 15k, active | |
| [Daytona](https://github.com/daytonaio/daytona) | ★ 71k, **archived** | core development moved to a private codebase in mid-2026; the public repo stays as a forkable artifact |
| [Cloudflare sandbox-sdk](https://github.com/cloudflare/sandbox-sdk) | ★ 1.2k, active | |
| [vibekit](https://github.com/superagent-ai/vibekit) | ★ 1.9k, stale | |
| [sandcastle](https://github.com/mattpocock/sandcastle) | ★ 9.4k, active | |
| [sandbox-sdk](https://github.com/opencoredev/sandbox-sdk) | ★ 122, active | one API over several providers |

Remote fleet execution rather than confining a process
on the host you are standing in.
