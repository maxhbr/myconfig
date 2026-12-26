# Drop the Kolibri-1.1 llama.cpp fork pin once the PR lands in mainline

## What to do

Remove `hosts/host.thing/nixpkgs.overlays.llama-cpp-kolibri.nix` (file,
import in `hosts/host.thing/default.nix`, and the `llama-cpp-kolibri`
handover in `hosts/host.thing/myconfig.ai.llmops.llama-cpp/default.nix`)
once Kolibri-1.1 support is in the mainline build the host pins:

1. PR ggml-org/llama.cpp#32891 ("model : add Bienenelfe-1.1 support",
   after the upstream Kolibri→Bienenelfe rename in #34301) must be
   merged (pinned fork: hirschsn/llama.cpp @ `5f4d2228`, pre-rename
   branch head).
2. The pinned nixpkgs (the former `nixpkgs.overlays.llama-cpp.nix`
   v1.1.1 pin was dropped in 8246ecee5e; the mainline build is now
   whatever the flake.lock nixpkgs provides, currently v1.2.0) must
   move past the merge — then the stock `pkgs.llama-cpp-rocm` loads
   Kolibri-1.1 and the model entry can drop `serverPackage` (and its
   ROCm0-only restriction can stay: Vulkan needs a round-nvfp4 SPIR-V
   kernel, which the PR does not add).
3. Delete the `serverPackage` from
   `hosts/host.thing/myconfig.ai.llmops.llama-cpp/Kolibri-1.1.nix`
   (keep `devices = [ "ROCm0" ]`), remove the `llama-cpp-kolibri`
   argument and the filter exclusions for `Kolibri-1.1-Q8_0` in
   `default.nix` (the entries rejoin the plain amdModels maps).

## Triage 2026-12-25

- Still BLOCKED on the upstream merge: PR #32891 is open (retitled
  "model : add Bienenelfe-1.1 support" after the #34301 rename; head
  `d7461c9a3e`, last updated 2026-12-25, active review with third-party
  gfx1151 Vulkan/ROCm testing in the comments — the same APU as this
  host). No successor landed under either name.
- Mainline verified 1.0-only at both the nixpkgs v1.2.0 tag and master:
  `src/models/bienenelfe1.cpp` has no indexer hparams, no
  `kv_source_map`, no `GGML_OP_ROUND_NVFP4`.
- All affected-code paths still exist as described and the wiring is
  unchanged (fork pin + `serverPackage`, ROCm0-only, both Vulkan
  device-forcing filters by name).
- Condition 2's wording was stale (the v1.1.1 overlay file is gone);
  corrected above — the mainline pin now moves via routine flake.lock
  bumps, so only condition 1 remains a real gate.
- The pinned fork rev `5f4d2228` predates the rename; if the pin is
  touched before the merge, re-pin to the PR head (the GGUF still
  declares `general.architecture=kolibri1`, the legacy alias kept for
  old GGUFs, but `npmDepsHash` and the disabled-tests set may drift
  near the head).
- Next check: re-query the PR state and the bienenelfe1 loader after
  the next flake.lock bump.

## Verification

- `nix eval --raw .#nixosConfigurations.test-thing.config.system.build.toplevel.drvPath`
  evaluates; the container's llama-swap lists `Kolibri-1.1-Q8_0` with a
  cmd that execs the mainline-pinned `llama-cpp-rocm`.
- `llama-server_ROCm0_Kolibri-1.1-Q8_0` reaches "model loaded" on the
  gfx1151 iGPU (not just a known arch name — see the d74bae2cd2 lesson).

## Affected code

- `hosts/host.thing/nixpkgs.overlays.llama-cpp-kolibri.nix` (the pin)
- `hosts/host.thing/default.nix` (import)
- `hosts/host.thing/myconfig.ai.llmops.llama-cpp/default.nix`
  (`llama-cpp-kolibri` argument, two `Kolibri-1.1-Q8_0` exclusions from
  the Vulkan0/Vulkan1 device-forcing maps)
- `hosts/host.thing/myconfig.ai.llmops.llama-cpp/Kolibri-1.1.nix`
  (`serverPackage`, `devices`)
- see also `doc/TODOs/serve-kolibri-1.1-llama-cpp-pr-32891.md` (the
  original re-enable checklist, kept for the runtime-validation steps)
