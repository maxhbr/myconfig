# Drop the NemoChonk llama.cpp pin once a release past #35028 reaches nixpkgs

## What to do

Remove `hosts/host.thing/nixpkgs.overlays.llama-cpp-nemochonk.nix`
(file, import in `hosts/host.thing/default.nix`, and the
`llama-cpp-nemochonk` handover in
`hosts/host.thing/myconfig.ai.llmops.llama-cpp/default.nix`) once the
mainline build the locked nixpkgs provides loads the `nemochonk`
architecture:

1. `nemochonk` support (Mistral 5 Nano / NemoChonk, PR
   ggml-org/llama.cpp#35028) merged 2026-12-17 — one day after the
   v1.2.0 tag. The first *versioned* release carrying it (v1.2.1 or
   later; watch <https://github.com/ggml-org/llama.cpp/releases> for
   the next non-`b` tag) must be shipped by the locked nixpkgs
   (`pkgs.llama-cpp.version`, currently 1.2.0).
2. Then drop `serverPackage` from
   `hosts/host.thing/myconfig.ai.llmops.llama-cpp/NemoChonk-Nano-95B.nix`
   and decide the device set: with a mainline build the entry can
   rejoin the plain amdModels map (the gfx config's
   `["Vulkan0" "ROCm0"]`-forcing map) instead of staying
   Vulkan0-only — re-validate the graph on ROCm0 first (the Vulkan
   run must already be stable by then).

## Verification

- `nix eval --raw .#nixosConfigurations.test-thing.config.system.build.toplevel.drvPath`
  evaluates.
- `llama-server_Vulkan0_NemoChonk-Nano-95B-UD-Q8_K_XL` reaches
  "model loaded" on the gfx1151 iGPU and serves a chat completion
  with reasoning_effort high — not just a known arch name (the
  d74bae2cd2 lesson from the Kolibri deploy).

## Affected code

- `hosts/host.thing/nixpkgs.overlays.llama-cpp-nemochonk.nix` (the pin)
- `hosts/host.thing/default.nix` (import)
- `hosts/host.thing/myconfig.ai.llmops.llama-cpp/default.nix`
  (`llama-cpp-nemochonk` argument, amdModels wiring, gfx config
  append, pull-models explicit list)
- `hosts/host.thing/myconfig.ai.llmops.llama-cpp/NemoChonk-Nano-95B.nix`
  (`serverPackage`, `devices`)

## Context

- Upstream AMD (gfx1151) runtime was unvalidated at deploy time: PR
  #35028's test matrix covered Metal and CUDA only. The Vulkan backend
  at the pinned rev (b13836) implements every op the graph needs
  (LIGHTNING_INDEXER, TOP_K, GATED_DELTA_NET, GATED_LINEAR_ATTN,
  MXFP4 MUL_MAT_ID), so serving is expected to work; treat the first
  weeks as a candidate deployment (group `NemoChonk`, tag `candidate`).
- Known open upstream items that may matter for follow-ups:
  - #36149 (merged): `--moe-cache-fit` for iGPUs when the model does
    not fit RAM — not needed at Q8_K_XL (54 GiB fits the 124 GiB GTT).
  - #35176 (open): indexer_top_k as n_kv_max — may matter for
    deep-context serving.
  - MTP draft GGUF (`mtp-NemoChonk-...-Q8_0.gguf`) exists in the repo;
    not served until the MTP path is validated on this backend.
