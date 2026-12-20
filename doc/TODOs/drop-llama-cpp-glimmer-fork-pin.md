# Drop the llama-cpp glimmer fork pin

## What to remove

- `hosts/host.thing/nixpkgs.overlays.llama-cpp-glimmer.nix` — the whole
  overlay file (pins llama.cpp to ggml-org/llama.cpp commit `b4db4eb`
  = merge of PR ggml-org/llama.cpp#35153, "model : support Glimmer 1.5
  vision and video").
- The `serverPackage = pkgs.llama-cpp-glimmer-cuda` /
  `glimmerForkVulkan` wiring in
  `hosts/host.thing/myconfig.ai.llmops.llama-cpp/Muse-Glimmer-1.5-30B.nix`
  (drop the `serverPackage` arguments; the `mmproj` variants then load on
  the device-default builds).
- The `./nixpkgs.overlays.llama-cpp-glimmer.nix` import in
  `hosts/host.thing/default.nix`.
- The `glimmer` specialization in `hosts/host.thing/specialisation.nix`
  (sets `services.llama-cpp.package` to
  `pkgs.llama-cpp-glimmer-cuda`).
- The `glimmerFork` / `glimmerForkVulkan` parameters of the
  `import ./Muse-Glimmer-1.5-30B.nix` call in
  `hosts/host.thing/myconfig.ai.llmops.llama-cpp/default.nix`
  (the conditional `if config.services.llama-cpp.package ==
  pkgs.llama-cpp-glimmer-cuda then null else …` that special-cases
  the glimmer specialisation — once mainline can load the mmproj,
  every entry is served fine on the device-default build and the
  conditional, the parameters and the specialisation itself all go).
- In the same file: the `rtx-llama-cpp-config` block forcing the
  Muse-Glimmer rtx models' devices — after the drop, entries without
  a `serverPackage` can go through the regular `devices =
  ["Vulkan0" "CUDA0"]` map like the other rtx models.

## When

The pin exists only for `PROJECTOR_TYPE_MUSE_GLIMMER_1_5` (the
`muse-glimmer-1.5` mmproj type), merged upstream in #35153 (2026-12-18),
*after* the nixpkgs llama.cpp pin (tag v1.1.1, 2026-12-04). Remove once
the nixpkgs llama.cpp pin (nixos-unstable `llama-cpp`) moves past
`b4db4ebf88c515e9d525c4065748741e0912e829`.

Verify with:

```bash
nix eval --json .#nixosConfigurations.test-thing.config.myconfig.ai.llmops.llama-cpp.backendVersions \
  --apply 'b: builtins.mapAttrs (k: v: v.srcRev) b'
# must show a tag newer than v1.1.1, then:
nix eval --raw .#nixosConfigurations.test-thing.pkgs.llama-cpp.src.rev
```

and confirm `llama-server --version` reports a version ≥ the first
release containing #35153, and that the mmproj loads:

```bash
llama-server -m /models/meta-models-Muse-Glimmer-1.5-30B-GGUF/Muse-Glimmer-1.5-30B-INT4-Q4_K.gguf \
  --mmproj /models/meta-models-Muse-Glimmer-1.5-30B-GGUF/mmproj-Muse-Glimmer-1.5-30B-INT4.gguf \
  -ngl 999 -fa on --port 8080
# POST an image to /v1/chat/completions and expect a vision answer
```

## Related

- ggml-org/llama.cpp#35154 (`--cache-type-k-swa` / `--cache-type-v-swa`,
  hybrid per-SWA KV quantisation) is still open upstream; the model
  entries quantise the whole KV cache uniformly until it lands. Once it
  merges AND the mainline pin moves past it, add
  `-ctk q4_1 -ctv q4_1 --cache-type-k-swa f16 --cache-type-v-swa f16`
  (per the model card) to the Muse-Glimmer entries' `params`.
- Introduced by the Muse-Glimmer-1.5-30B deployment
  (llama-cpp + vLLM), December 2026.
