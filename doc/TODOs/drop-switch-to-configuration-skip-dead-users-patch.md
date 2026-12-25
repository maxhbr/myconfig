# Patch switch-to-configuration-ng to skip users without a session bus

Upstream bug: `switch-to-configuration-ng`
(`pkgs/by-name/sw/switch-to-configuration-ng/src/main.rs`, "Reload user units"
loop) decides whether to run per-user activation by stat()ing
`/run/user/<uid>`, assuming the directory exists iff `user@<uid>.service`
is active (BindsTo=). That assumption breaks for:

- the greetd `greeter` user (uid 990): the runtime dir lingers from an
  earlier greetd session while no user manager / session bus runs;
- linger users (`users.users.<name>.linger = true`, e.g. `agent` uid 31000
  from `modules/myconfig.agentUsers.nix`) whose
  `user-runtime-dir@<uid>.service` is up but `user@<uid>.service` (and
  its dbus-broker) is not.

The per-user child then fails with
`Failed to connect to socket /run/user/<uid>/bus: Connection refused` and the
whole `nixos-rebuild switch` exits 4 even though nothing that matters failed
(no such user has user units worth reloading).

The local patch connects to the session bus socket (`/run/user/<uid>/bus`)
before spawning the per-user child and skips the user when the connect fails
with `ENOENT` or `ECONNREFUSED`. A `stat()` check is not enough: the observed
failure is `Connection refused`, i.e. the socket file still exists but nobody
listens on it. Ideally this becomes an upstream fix — the issue has
NOT yet been filed (no GitHub credentials available while writing this);
file it against NixOS/nixpkgs with the reproduction notes above and record
the link here:
  <link-to-nixpkgs-issue>

## What to remove once upstream is fixed

- `modules/system.switch/skip-users-without-session-bus.patch`
- the overlay that applies it: `modules/system.switch/overlay.nix`
  (then `modules/system.switch/default.nix` only sets an empty
  `nixpkgs.overlays` list — simplify or drop the whole
  `modules/system.switch/` directory if nothing else lands there).

## How to verify upstream is fixed

- The pinned nixpkgs `pkgs/by-name/sw/switch-to-configuration-ng/src/main.rs`
  no longer relies solely on the `/run/user/<uid>` stat in the
  "Reload user units" loop, or probes the session bus / user manager state
  before spawning the per-user child.
- A `nixos-rebuild switch` on `workstation` with `user@31000.service`
  inactive and `/run/user/31000` present exits 0 and prints
  `skipping user agent: ... (user manager not running)` (or equivalent)
  instead of `warning: user activation for agent failed`.

## Triage 2026-12-25

- Checked the pinned nixpkgs (rev `9ae611a455b90cf061d8f332b977e387bda8e1ca`,
  nixos-unstable, current `flake.lock`): upstream has restructured the
  "Reload user units" loop — it now iterates over `logind.list_users()`
  (ListUsers) and reads each user's `RuntimePath` via DBus instead of
  stat()ing `/run/user/<uid>`, but it still spawns the per-user child
  for EVERY listed user without probing whether the user manager /
  session bus is actually up. Condition NOT met.
- PR nixpkgs#575744 "switch-to-configuration-ng: add check for active
  user service manager" is still open and unmerged (re-checked via the
  GitHub API this triage).
- Consequence of the restructure for the local patch: the old patch
  still applied with fuzz 2, but inserted `runtime_path.join("bus")`
  where `runtime_path` is now a `String` — a guaranteed compile error
  (E0599, verified with `cargo check`). The patch was therefore
  REWRITTEN against the new pinned source: probe socket is now
  `Path::new(&runtime_path).join("bus")`, and the hunk context follows
  the logind DBus lookup. Verified with `cargo check` against the
  pinned source (compiles clean); `cargo clippy` reports only two
  pre-existing upstream lints (swap handling, lines ~2002/2004)
  unrelated to the patch. Filing the upstream issue remains blocked —
  no GitHub credentials from this sandbox either.
- Result: still BLOCKED, patch + overlay stay (patch refreshed).
  Next check: after the next flake.lock bump, re-fetch `main.rs` at the
  new pinned rev and look for the merge of #575744 (or any other
  explicit user-manager probe); then drop the patch per "What to remove
  once upstream is fixed".

## Triage 2026-10-31

- Checked the pinned nixpkgs (rev `1c89083e451e891152365b799595cf7790a43325`,
  nixos-unstable): `curl raw.githubusercontent.com/.../pkgs/by-name/sw/switch-to-configuration-ng/src/main.rs` — the "Reload user units" loop still relies
  solely on the `/run/user/<uid>` stat; no session-bus or user-manager
  probe. Condition NOT met.
- The local patch still applies to that pinned source (verified: every
  context/removed line of the patch is present in the pinned `main.rs`).
- Searched github.com/NixOS/nixpkgs issues for this symptom (stale
  `/run/user/<uid>` + `Connection refused` on the session bus for greeter
  / linger users): no matching issue found, so `<link-to-nixpkgs-issue>`
  above stays empty. Filing it remains blocked — no GitHub credentials
  from this sandbox either.
- Closest upstream activity (both open, unmerged, NOT in the pinned rev):
  - PR nixpkgs#575744 "switch-to-configuration-ng: add check for active
    user service manager" (opened 2026-10-18) replaces the stat() with an
    explicit `user@<uid>.service`-active check — would fix the greeter and
    linger cases; motivated by run0 light sessions. Watch this PR.
  - PR nixpkgs#569623 "switch-to-configuration-ng: derive active users
    from utmp" — different motivation (logindless systems), tangential.
- Result: BLOCKED, patch + overlay stay. Next check: after the next
  flake.lock bump, re-fetch `main.rs` at the new pinned rev and look for
  the merge of #575744 (or any other explicit user-manager probe); then
  drop the patch per "What to remove once upstream is fixed".

## Reference

Introduced by the "Stop switch-to-configuration exiting 4 on stale
/run/user/<uid>" task (worktree `stale-runtime-dir-user-activation`); see
`git log modules/system.switch/` for the commit.
