# Re-enable Kolibri-1.1 once llama.cpp PR #32891 lands

## Status

**Re-enabled on 2026-11-24** via the ROCm route: fork pin
(`nixpkgs.overlays.llama-cpp-kolibri.nix`, PR head `5f4d2228`) +
`serverPackage`, ROCm0 only. Vulkan stays excluded (no round-nvfp4
SPIR-V kernel); the eventual mainline-merge cleanup lives in
`doc/TODOs/drop-llama-cpp-kolibri-fork-pin.md`, the fork's upstream
test-fixture bug in
`doc/TODOs/fix-llama-cpp-kolibri-test-fixtures.md`. Remaining open
item: the on-GPU load of the real 74.4 GiB Q8_0 file.

## What to do

Re-enable the Kolibri-1.1 model entries disabled in
`hosts/host.thing/myconfig.ai.llmops.llama-cpp/Kolibri-1.1.nix`
(`amdModels` is empty; the entry is kept commented). Steps:

1. Drop the pin: mainline llama.cpp must contain the Kolibri-1.1
   loader (PR ggml-org/llama.cpp#32891, "model : add Bienenelfe-1.1
   support" after the upstream Kolibri→Bienenelfe rename in #34301,
   hirschsn). The former mainline pin overlay
   `hosts/host.thing/nixpkgs.overlays.llama-cpp.nix` (tag v1.1.1) was
   dropped in 8246ecee5e — the mainline build is now the flake.lock
   nixpkgs itself (currently llama-cpp v1.2.0), which moves past any
   future merge via routine flake.lock bumps, so only the PR merge
   remains a real gate.
2. ~~Uncomment the entry in `Kolibri-1.1.nix`~~ Done: live with
   `devices = [ "ROCm0" ]` and
   `serverPackage = llama-cpp-kolibri`; the two Vulkan device-forcing
   maps in `default.nix` exclude it by name.
3. Validate the load, not just the arch name:
   `llama-server_ROCm0_Kolibri-1.1-Q8_0` must reach
   "model loaded" (the original deploy validated only that the
   `kolibri1` arch is known — Kolibri-**1** — and shipped a model
   whose tensors no mainline build loads). The fork's loader reaches
   the tensor stage on a converter-produced GGUF (verified 2026-11-24
   with a tiny converted model); the on-GPU validation on the real
   file is still pending.

## Preconditions

- PR #32891 (or successor) merged into ggml-org/llama.cpp master.
- The **Vulkan** backend implements `GGML_OP_ROUND_NVFP4`
  (`ggml_round_nvfp4`). As of the PR, kernels exist for CPU, CUDA
  and Metal only; without a Vulkan kernel (`vulkan-shaders/`) the
  gfx1151 Vulkan0/Vulkan1 serving path cannot run the 1.1
  sparse-indexer graph. Alternative: serve via `ROCm0` with a
  `serverPackage` pin of the merged fork (the HIP backend compiles
  the CUDA sources, so `round-nvfp4.cu`'s fallback path builds;
  runtime on gfx1151 unverified).

## Affected code

- `hosts/host.thing/myconfig.ai.llmops.llama-cpp/Kolibri-1.1.nix`
  — disabled entry + pull spec
  (`Aleph-Alpha/Kolibri-1.1-GGUF/Kolibri-1.1-Q8_0.gguf`)
- `hosts/host.thing/myconfig.ai.llmops.llama-cpp/default.nix`
  — `kolibri1_1` import and the `amdModels` wiring
- introduced by commit 789282477a ("thing: serve Kolibri-1.1-Q8_0 on
  the AMD llama-cpp backend"); disabled after the load failure
  `tensor 'blk.0.ffn_gate_inp.weight' not found`
  (llama.cpp `load_arch_tensors` for `kolibri1` assumes every layer
  is MoE — `src/models/kolibri1.cpp` — while 1.1 has a 2-block
  dense-FFN prefix, `kolibri1.leading_dense_block_count = 2`, plus a
  sparse attention indexer and inter-layer K/V sharing).

Tracked in bd as `myconfig-fssp`.

## Triage 2026-12-26

- Still BLOCKED on the upstream merge: PR #32891 is open (retitled
  "model : add Bienenelfe-1.1 support" after #34301; head
  `d7461c9a3e`, last updated 2026-12-25, active review with
  third-party gfx1151 Vulkan/ROCm tests in the comments — the same
  APU as host.thing). No successor landed under either name:
  `src/models/bienenelfe1.cpp` at master is still 1.0-only (no
  indexer hparams, no `kv_source_map`, no `GGML_OP_ROUND_NVFP4`).
- Step 1's wording was stale (the v1.1.1 overlay file is gone);
  corrected above — see also bd myconfig-1uqq for the same premise in
  the sibling TODO.
- The re-enable (step 2) is done and verified against the tree: the
  entry in `Kolibri-1.1.nix` is live (ROCm0-only,
  `serverPackage = llama-cpp-kolibri`), the fork pin overlay
  (`5f4d2228`) and the two Vulkan device-forcing filters in
  `default.nix` are unchanged.
- The fork pin predates the rename; the PR head has moved to
  `d7461c9a3e`. If the pin is touched before the merge, re-pin to
  the head (`npmDepsHash` and the disabled-tests set may have
  drifted). The GGUF still declares
  `general.architecture = kolibri1` — the legacy alias kept for old
  GGUFs — so the old pin keeps loading.
- Remaining open item: the on-GPU load of the real 74.4 GiB Q8_0
  file on gfx1151 (step 3) needs physical access to host.thing; not
  verifiable from a sandbox.
- Next check: re-query the PR state and the bienenelfe1 loader after
  the next flake.lock bump.
