<!--
Copyright 2026 Maximilian Huber <oss@maximilian-huber.de>
SPDX-License-Identifier: MIT
-->

# Idea: destination-scoped credential injection at the broker (n8kv.3)

Status: **idea — design work only; implementation blocked** on the
recorded decision chain. Distilled from a related-work study
(2026-12-03); sources: OpenShell (providers — credentials injected
only into requests to approved endpoints; refusal of uninspected
traffic to credentialed endpoints), box (phantom credentials at the
gateway: placeholder swap per destination route, response redaction,
refuse-to-start-if-CA-file-has-private-key), agents-sandbox
(destination-scoped `env.secret` with per-secret host allowlists and
`header_fields`; `allow-placeholder-for` for the model host), omac
(keychain-bridged sidecar — validates the pattern generalizes),
greywall (placeholder substitution — divergent lane, documented not
adopted). Five projects converge on the same feature from five
angles; that is the strongest cross-validation in the whole study.

## The problem

D28 already gives `network = "proxy-only"` the no-key property for
*the model credential*: the host LiteLLM proxy holds it, the sandbox
reaches only the proxy (D28's rules narrow the environment and refuse
credential-shaped names). But it is a one-endpoint solution:

- every *other* credential the agent legitimately needs — the D22
  git-over-SSH key, a GitHub token for the harness's MCP servers
  (D33), a registry token — either enters the sandbox (and is
  readable, exfiltrable through any admitted channel and through
  the prompts the agent sends) or is absent (and the workflow
  breaks);
- the recorded residual in D28 says it plainly: "the agent can read
  the bound D22 private key, and that key could leave through the
  prompts the agent sends via LiteLLM";
- the broker is *already* the single host-side channel of a brokered
  run, already resolves host-side, already pins addresses — it is
  the natural injection point, and n8kv.3 has named "credential
  injection and TLS interception" as its one planned item since the
  2026-11-19 grooming.

The reference designs agree on the shape: **the payload holds a
placeholder; a host-side process holds the real secret and
substitutes it only into traffic bound for the secret's own
allowlisted destinations.**

## Why it is useful

- **Use without possession, generalized.** D28's property ("no
  credential in the sandbox") extended from the model endpoint to
  arbitrary hosts — without giving the agent a dialog, a sidecar
  process, or a new trust channel. The broker is per-run,
  user-owned, Landlock-fenced and already logged; it is the
  lowest-risk injection point any peer has.
- **Prompt-leak resistance.** A placeholder that leaks into the
  conversation transcript is inert (box and agents-sandbox both
  document the failure mode where a *real* token in the transcript
  poisons every later completion); `allow-placeholder-for` the model
  host keeps even the placeholder out of the prompts.
- **Echo-back closure.** `header_fields`-style scoping (substitute
  only into named headers) blocks the exfil route where an upstream
  response echoes the credential back into sandbox-readable content.

## The pieces

1. **Design record `docs/design/egress-credentials.md`** (M — the
   adoptable step *now*): the decision record for destination-scoped
   injection at the broker:
   - a `[secrets]`-style table in the **sidecar only** (never a
     repo-readable layer — D3/D7): per-secret `hosts` allowlist
     (agents-sandbox's refinement: per-secret, not global
     inject-or-not), placeholder scheme, `header-fields` scoping,
     `allow-placeholder-for` for the model host;
   - response redaction (box): strip the secret from upstream
     response bodies before they cross back into the sandbox;
   - refusal rule (OpenShell): a policy that would allow
     *uninspected* traffic to a credentialed endpoint refuses the
     run — the credential never rides a lane the broker cannot see;
   - CA-per-run, with box's guard: refuse to start if the CA file
     carries a private key that outlives the run;
   - cross-reference `doc/TODOs/litellm-master-key-hardening.md`
     (triaged 2026-10-31 as a contingency, condition not met) as the
     *upstream* gate for the model-lane half.
2. **Implementation** (L, blocked): TLS termination in
   `mysbx-egress-broker.rs` — the bulk is not the substitution, it
   is the trust plumbing: CA distribution into the sandbox for
   every runtime (`SSL_CERT_FILE`, `NODE_EXTRA_CA_CERTS`, …; the
   E8/E13 proxy-variable injection is the precedent), the std-only
   crate rule (D5-adjacent: TLS is the crate's first dependency —
   a recorded decision), and the D14 CA-pin infrastructure
   interaction (the sandbox's CA bundle is already a pinned store
   path; a per-run CA must compose with it).

## Backend matrix

Injection happens at the broker, so the matrix is the broker's:

| Backend | credential injection |
| --- | --- |
| bubblewrap | ✓ (the profile's native lane; plain-HTTP rows and the model lane first) |
| nono | ✓ (broker lane; nono's own proxy stays its only allowlist lane — bd myconfig-zzmj is permanent) |
| podman-gvisor | ✓ (broker lane, bd myconfig-ger7) |
| podman-krun | — (no broker lane; refused by design) |
| krun | ✓ (explicit-vsock lane) |
| microvm-qemu | ✓ (guestfwd lane) |
| microvm-ch | ✓ (hybrid-vsock lane) |

Honest limitation to record: CONNECT tunnels are opaque — the broker
can inject only where it terminates (plain-HTTP rows and the model
lane). A TLS row *without* broker termination admits the connection
but cannot carry a credential; the schema must **refuse a credential
on a TLS row rather than pretend**, exactly the per-backend honesty
rule the allowlist table already uses.

## Blocked on (the recorded chain)

1. **bd myconfig-n8kv.3** — the parked phase-D bead: "credential
   injection/TLS interception remains blocked on the decision
   record". This idea *is* that record's draft; reopening the bead
   (or a fresh one per its close reason) is the first commit.
2. **`doc/TODOs/litellm-master-key-hardening.md`** — the model-lane
   half is only worth doing *together with* that hardening (without
   a LiteLLM master key there is nothing to inject; the TODO is the
   missing half's other half), and its condition (thing's exposure
   growing beyond wg0) is not met.
3. **D14's CA-pin infrastructure** (config.md) — the per-run CA
   composes with (or amends) the pinned-CA-bundle design; needs its
   own paragraph in the record.
4. **The zero-dependency crate rule** — TLS in the std-only broker
   is the first third-party dependency; a cli.md/config.md
   decision record (rustls vs. a helper process) precedes any code.

## What this deliberately is NOT

- **Not omac's sidecar/facade model.** Host-side processes
  executing agent requests with the user's rights are a new trust
  channel and an interactive approval surface; D4's spirit and the
  non-interactive doctrine both refuse. The broker substitutes
  bytes on a channel it already owns; it never executes anything.
- **Not greywall/microsandbox's global substitution.** Per-secret
  destination scoping is the difference between "the proxy holds
  all secrets for all approved traffic" and "this secret rides only
  to the hosts that need it".
- **Not a reason to harden LiteLLM early.** The TODO's triage stands:
   the exposure condition, not this idea, sets that schedule.

## Open questions

- Placeholder syntax: env-style (`$MYSBX_SECRET_…`) vs. cplt/box-style
  opaque tokens — what do agent toolchains tolerate without
  breaking?
- Does the decision log record substitution events (host, secret
  *name* — never the value) so `diagnose egress` shows which
  credentials were used per run?
- Per-binary scoping (OpenShell has it) is dropped as unachievable
  without a supervisor proxy — confirm that drop in the record.

## References

- config.md D28 (the no-key property being generalized), D14 (CA
  pins), D20 (profile order), D33 (MCP secrets today ride
  `forward-env-vars` — the gap)
- egress.md / egress-connect.md (the broker lanes per backend)
- `doc/TODOs/litellm-master-key-hardening.md` (the upstream gate)
- bd myconfig-n8kv.3 (the parked bead whose record this drafts)
- OpenShell providers docs; box credentials/egress docs;
  agents-sandbox `docs/configuration/secrets.md` (related-work.md
  rows)
