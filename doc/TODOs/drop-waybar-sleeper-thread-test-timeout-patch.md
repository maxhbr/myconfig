# Drop the waybar sleeper-thread test timeout patch

The overlay in `flake.pkgs_overrides.nix` (attribute `waybar`) appends
`modules/myconfig.desktop.wayland/programs.waybar/patches/fix-sleeper-thread-test-timeout.patch`
to the nixpkgs waybar derivation.

## Why the patch exists

Waybar 0.16.0's `test/utils/sleeper_thread.cpp` arms `alarm(5)` around
each test subprocess. The `SleeperThread control flags are stable under
concurrent wake and stop` case runs 200 rounds of a 2ms sleep, a
SleeperThread create/stop/join, a waker thread create/join and 100
`wake_up()` + `yield()` calls — 400 thread create/join pairs and 20,000
`sched_yield()` calls. On an idle machine that takes well under a second,
but under a fully loaded build host (f13 builds at `-j24`) it exceeds 5s
and the child is killed by SIGALRM. `run_in_subprocess()` then returns
`-1`, and Catch2 reports `REQUIRE(... == 0) with expansion: -1 == 0`,
failing the whole waybar build (observed in
`../_logs/2026-12-18-myconfig-f13-105731.log`, test `waybar:utils`).

The patch is the upstream fix
<https://github.com/Alexays/Waybar/commit/7edd207e443916aa99a89446e201c4eeddae3a54>
("test(sleeper_thread): raise the subprocess watchdog from 5s to 60s"),
which raises the watchdog to 60s without changing test logic.

## What to do

1. Once a waybar release includes `7edd207e` and the pinned nixpkgs input
   ships it, remove:
   - the `fix-sleeper-thread-test-timeout.patch` entry from the `waybar`
     override in `flake.pkgs_overrides.nix` (and its table row),
   - `modules/myconfig.desktop.wayland/programs.waybar/patches/fix-sleeper-thread-test-timeout.patch`.
2. Verify with `nix build .#nixosConfigurations.test-f13.pkgs.waybar` on a
   loaded build host (or in the mysbx build sandbox), and confirm
   `waybar:utils` passes.
