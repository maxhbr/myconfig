# Benchmark and prune the Hyperflare Muse-Glimmer candidates

## What to do

The NVIDIA Hyperflare backend and its HF0–HF5 profiles are implemented in
source only — no image has been built, no runtime core exported and no
server started. Validate the image build and export on the RTX 5090, run
the benchmark sequence below, then promote the adopted configuration and
remove the candidates that lost.

Relevant code and documentation:

- `hosts/host.thing/myconfig.ai.vllm/docker.vllm.hyperflare.nix` — module,
  `museGlimmerHyperflareBase`, `museGlimmerHyperflareProfiles` (HF0–HF5),
  alias/localModels/aichat wiring (commit `5c48189013`).
- `hosts/host.thing/myconfig.ai.vllm/hyperflare/` — `Containerfile`,
  `common.nix`, `hyperflare.sh`, `export.py`, `README.md`.
- `tests/benchmark_muse.py` — shared benchmark runner with
  `--backend {vllm,hyperflare}` (commit `6f9d639ef4`).

### 1. Preflight (on the RTX 5090 host `thing`)

- [ ] Build/activate the host config so `hyperflare`,
      `hyperflare-build-images`, the per-profile launchers and
      `benchmark-hyperflare` are installed:
      `nix build .#nixosConfigurations.thing.config.system.build.toplevel`.
- [ ] Inspect without side effects:
      `hyperflare --dry-run --profile exl3-plain`,
      `hyperflare list-profiles`, `hyperflare show-profile exl3-dflash-nvfp4`.
- [ ] Stop anything holding the RTX 5090 or port 22550; `benchmark-muse`
      refuses to run while production ports (22545/22546/22549/22550) or
      production containers are in use.
- [ ] Build the locally-built Podman images (not previously built):
      `hyperflare-build-images` (or `hyperflare build-images --force`).
      Confirm the CUDA base tags, `uv sync` and `cargo build -p flare-cli`
      succeed; record build times. NOTE from the first attempts
      (2026-12-21, `../_logs/2026-12-21-hyperflare-muse-glimmer-*.log`):
      `uv sync` pulls `ignition[prepare]` → `flare-heliopause` (pyo3/maturin,
      building heliopause + flare-selene from hyperflare-inference main) and
      builds it with cargo; two build tools were missing from the
      `hyperflare-builder` stage, fixed in `hyperflare/Containerfile`:
      1. `openssl-sys` failed (no `libssl-dev` for pkg-config);
      2. `flare-selene` build.rs failed (no `protoc`; needs `protobuf-compiler`,
         matching upstream's own Dockerfile which installs build-essential,
         cmake, nasm, pkg-config, protobuf-compiler).
      Rebuild images after pulling that change. Also note `uv sync` resolved
      Ignition deps from `main` (`305cd673`), not the pinned runtime revision
      `fa06ae29d`; the Containerfile's `uv pip install --reinstall --no-deps`
      of the pinned runtime repo happens only after `uv sync`, so the
      heliopause/selene wheels may still come from an unpinned revision.
- [ ] Download checkpoints for each profile under test:
      `hyperflare download exl3-plain`,
      `hyperflare download exl3-dflash-nvfp4` (assistant is pulled only
      for profiles that need it).
- [ ] Export the runtime cores (one-time, GPU, potentially slow) and record
      export time + `du -sh` of each core separately:
      `hyperflare export exl3-plain`, `hyperflare export exl3-dflash-nvfp4`.
      Confirm `hyperflare status <profile>` reports `ready`.
- [ ] For HF2/HF3: determine the verified `install.sh --drafter mxfp8`
      preparation and export flags; export only with
      `HYPERFLARE_ALLOW_UNVERIFIED_DRAFTER=1 HYPERFLARE_EXPORT_EXTRA_ARGS_JSON='[...]'`.
- [ ] For HF4/HF5: confirm the upstream native-NVFP4 recipe (PR #571)
      works on SM120; export only with `HYPERFLARE_ALLOW_EXPERIMENTAL=1`
      plus verified recipe/runtime revision overrides.

### 2. Run the benchmark sequence

Use `benchmark-hyperflare` (same workloads/result format as
`benchmark-muse`; records `core-not-exported` if a core is missing, so
export time is never part of server startup).

- [ ] Hyperflare baseline: `benchmark-hyperflare --profile exl3-plain --suite quick`
      then `--suite standard` and `--suite agentic`.
- [ ] DFlash NVFP4: `benchmark-hyperflare --profile exl3-dflash-nvfp4 --suite standard`
- [ ] DFlash MXFP8: `benchmark-hyperflare --profile exl3-dflash-mxfp8 --suite standard`
      (guarded; see preflight).
- [ ] 256K context: `benchmark-hyperflare --profile exl3-dflash-mxfp8-256k --suite extended`
- [ ] Group run (excludes experimental HF4/HF5):
      `benchmark-hyperflare --group hyperflare --suite standard`
- [ ] Explicit experimental runs once unblocked:
      `benchmark-hyperflare --profile nvfp4-plain --suite standard` and
      `--profile nvfp4-dflash`.
- [ ] Equivalent vLLM runs for engine comparison:
      `benchmark-muse --profiles baseline,dflash-15,dflash-hybrid --suite standard`
      (V0 = baseline, V1 = dflash-15, V2 = dflash-hybrid).
- [ ] Record separately: image build time, model download time, runtime
      core export time and core disk usage (not inside startup — the
      runner already separates export from startup).
- [ ] Compare EXL3 (HF0–HF3) against NVFP4 (HF4/HF5) only as full-stack
      differences; use HF4/HF5 vs V0–V2 for engine-only differences.

Results are written under `~/benchmarks/muse-glimmer/<backend>/<timestamp>/`
(`results.json`, `results.jsonl`, `comparison.csv`, `summary.md`). Do not
commit measurements; do not copy the upstream reference tok/s figures into
result files.

### 3. Decide and promote the winner

- [ ] Pick the adopted Hyperflare profile from the summary table.
- [ ] Promote it in
      `hosts/host.thing/myconfig.ai.vllm/docker.vllm.hyperflare.nix`:
      set `defaultProfile = "<winner>";` (or fold its settings into
      `museGlimmerHyperflareBase` for it to become the base). The vLLM
      deployment on port 22545 stays unchanged unless a separate decision
      moves traffic.

### 4. Clean up the undesired variants

- [ ] Remove losing entries from `museGlimmerHyperflareProfiles`; update
      the profile table in `hyperflare/README.md`. Keep `exl3-plain` as
      the reference unless explicitly dropped.
- [ ] If no profile uses DFlash, remove the assistant wiring
      (`assistantHostPath`/`assistantHfRepo`, DFlash flags) from the base
      and docs; delete
      `/models/meta-models-Muse-Glimmer-1.5-30B-NVFP4-assistant` only
      after confirming vLLM no longer uses it (the vLLM profile
      `dflash-*` candidates reference the same weights).
- [ ] If the EXL3 model is dropped, remove
      `aktor-lab-Muse-Glimmer-1.5-30B-EXL3-4.0bpw` from `/models` and
      `/home/mhuber/models`; keep the shared NVFP4 weights while vLLM
      uses them.
- [ ] If no Hyperflare profile remains, remove
      `docker.vllm.hyperflare.nix`, the `./hyperflare/` directory, the
      `./docker.vllm.hyperflare.nix` import in
      `hosts/host.thing/myconfig.ai.vllm/default.nix`, and the
      Hyperflare rows/pointers in `hosts/host.thing/README.md` and
      `hosts/host.thing/myconfig.ai.vllm/README.md`. Keep the
      `--backend` support in `tests/benchmark_muse.py` if vLLM
      benchmarking still uses it.
- [ ] Optional experiment artifacts outside the repo: leftover containers
      (`podman ps -a --format '{{.Names}}' | grep -E '^benchmark-muse-hyperflare-|^hyperflare-dockerized-'`
      then `podman rm -f ...`), unused local images
      (`podman images | grep myconfig-hyperflare` then `podman rmi ...`),
      runtime cores/manifests (`$HOME/.cache/hyperflare/cores`,
      `manifests`), caches, and benchmark result dirs
      (`~/benchmarks/muse-glimmer/hyperflare`). Remove only what is no
      longer needed — nothing in the launcher deletes cores or caches
      automatically.

### 5. Verify the cleanup

- [ ] `nix eval --raw .#nixosConfigurations.thing.config.system.build.toplevel.drvPath`
      still evaluates after the pruning edits.
- [ ] `hyperflare list-profiles` shows only the retained profiles and
      `hyperflare --dry-run` for the default profile shows the intended
      final configuration.
- [ ] `grep -rn "museGlimmerHyperflare\|hyperflare"` under `hosts/ modules/ tests/ doc/`
      finds no stale references.
- [ ] `git status` shows no benchmark result files in the repository.

## When

Once the RTX 5090, the locally built Hyperflare images and the model
weights are available to run the sequence above. Remove this note when the
Hyperflare profile table has been pruned to the adopted configuration(s).
