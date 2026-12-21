# Benchmark and prune the Muse-Glimmer vLLM candidates

## What to do

The Muse-Glimmer-1.5-30B-NVFP4 candidate profiles (and the supporting
launcher/benchmark tooling) are proposals — none have been run on the
RTX 5090. Execute the benchmark sequence below, then promote the winning
profile to the default and delete the candidates that lost.

Relevant code and documentation:

- `hosts/host.thing/myconfig.ai.vllm/common.nix` — shared launcher factory:
  profile resolution, DFlash assistant, persistent caches, bind address
  (introduced by commit `c6a86c6a97`).
- `hosts/host.thing/myconfig.ai.vllm/docker.vllm.cuda.nix` —
  `museGlimmerBase`, `museGlimmerProfiles` (A0–A4, B1–B2, C1, D1–D3,
  E1–E3, F1–F4, G1–G4, H1–H3, `balanced`/`coding`/`long-context`), and
  `vllmMuseGlimmer15_30B_NVFP4` (introduced by commit `3fa213bd45`).
- `tests/benchmark_muse.py` + `hosts/host.thing/myconfig.ai.vllm/benchmark-muse.nix`
  — the `benchmark-muse` runner (commit `688fb8d550`).
- `hosts/host.thing/myconfig.ai.vllm/README.md` — candidate table,
  environment reference, DFlash/hybrid-KV/cache caveats, result
  interpretation (commit `4b24287581`).

### 1. Preflight (on the RTX 5090 host `thing`)

- [ ] Build/activate the host config so the launcher and
      `benchmark-muse` are installed:
      `nix build .#nixosConfigurations.thing.config.system.build.toplevel`
      (or `switch.sh`).
- [ ] Confirm profiles and no side effects:
      `vllm-dockerized-Muse-Glimmer-1.5-30B-NVFP4 --list-profiles` and
      `benchmark-muse --dry-run --profile baseline`.
- [ ] Stop any production inference service that holds the RTX 5090:
      `benchmark-muse` refuses to run while production ports
      (22545/22546/22549) or production containers
      (`vllm-dockerized-*`/`ninfer-dockerized-*`/`sglang-*`) are in use.
- [ ] Ensure the model is present at
      `/models/meta-models-Muse-Glimmer-1.5-30B-NVFP4`; the DFlash
      assistant checkpoint is fetched on demand by the launcher for
      DFlash profiles.

### 2. Run the benchmark sequence

Use `benchmark-muse` (isolated benchmark port 22547, container prefix
`benchmark-muse-`); it never stops production containers and records
failures as results.

- [ ] Establish the reference baseline: `benchmark-muse --profile baseline --suite quick`
      then `--suite standard` and `--suite agentic`.
- [ ] Prefill batch sizes: `benchmark-muse --group prefill --suite standard`
- [ ] Prefix caching: `benchmark-muse --profiles prefix-cache-on,prefix-cache-off --suite agentic`
- [ ] Hybrid KV: `benchmark-muse --group hybrid --suite standard`
      (confirm the unverified `flashinfer-cubin` dependency in
      `muse-glimmer-15`; a startup failure is a recorded result).
- [ ] DFlash-2: `benchmark-muse --group dflash --suite standard`
      (official default is 15 tokens; 7 is experimental).
- [ ] Text-only: `benchmark-muse --group text-only --suite standard`
- [ ] Concurrency/memory: `benchmark-muse --group concurrency --suite standard`
- [ ] Long context: `benchmark-muse --group long-context --suite extended`
      (G4 1M is experimental and may not fit 32 GiB; skip workloads
      exceeding the candidate's `MAX_MODEL_LEN`, which the runner does
      automatically).
- [ ] Runtime knobs: `benchmark-muse --profiles generation-auto,eager,native-model-loading --suite standard`
- [ ] Practical profiles: `benchmark-muse --group practical --suite extended`
      and `--suite agentic`.
- [ ] Optional warm/cold cache comparison:
      `benchmark-muse --profile baseline --enable-cache` (and inspect
      `CACHE_DIR_HOST` / `startup_kind` in the results).

Results are written under `~/benchmarks/muse-glimmer/<timestamp>/`
(`results.json`, `results.jsonl`, `comparison.csv`, `summary.md`,
`startup-*.log`), outside the tracked repository. Do not commit
measurements.

### 3. Decide and promote the winner

- [ ] Compare candidates against `baseline` using the summary table and
      the README's result-interpretation guidance (client timings are
      approximations; failed candidates are valid results).
- [ ] Promote the winning configuration in
      `hosts/host.thing/myconfig.ai.vllm/docker.vllm.cuda.nix`:
      either set `defaultProfile = "<winner>";` on
      `vllmMuseGlimmer15_30B_NVFP4` (keeps all profiles for comparison),
      or fold the winner's settings into `museGlimmerBase` to make them
      the new model defaults.

### 4. Clean up the undesired variants

After the decision is recorded:

- [ ] Delete every losing profile entry from `museGlimmerProfiles` in
      `hosts/host.thing/myconfig.ai.vllm/docker.vllm.cuda.nix`; keep
      `baseline` (reference) unless explicitly dropping it. Update the
      candidate table in
      `hosts/host.thing/myconfig.ai.vllm/README.md` to match the
      remaining profiles.
- [ ] If no remaining profile uses DFlash, remove the assistant wiring:
      `draftModelHostPath`, `draftModelHfRepo`, `enableDflash` from
      `museGlimmerBase` and the DFlash section of the README; the
      assistant checkpoint is not in `pull_models`, so also delete
      `/models/meta-models-Muse-Glimmer-1.5-30B-NVFP4-assistant` (and
      `/home/mhuber/models/meta-models-Muse-Glimmer-1.5-30B-NVFP4-assistant`)
      only after confirming it is unused.
- [ ] If no remaining launcher uses persistent caches, drop `enableCache`/
      `cacheDirHost`/`cacheDirContainer` from the factory and its wrappers
      (`grep -rn "enableCache\|cacheDirHost\|CACHE_DIR_HOST" hosts/ modules/`).
      If no host variant uses `hostBindAddress`, drop it likewise.
      Keep shared factory knobs that other variants use.
- [ ] If the candidate experiment is over and `benchmark-muse` is no longer
      wanted, remove `tests/benchmark_muse.py`,
      `hosts/host.thing/myconfig.ai.vllm/benchmark-muse.nix`, and the
      `./benchmark-muse.nix` import in
      `hosts/host.thing/myconfig.ai.vllm/default.nix`; otherwise keep it
      for future comparisons.
- [ ] Remove experiment-only artifacts outside the repo when desired:
      leftover benchmark containers (`podman ps -a --format '{{.Names}}' | grep '^benchmark-muse-'`
      then `podman rm -f ...`), benchmark result directories
      (`~/benchmarks/muse-glimmer`), and cache directories
      (`~/.cache/vllm-dockerized/...`). These are user data — only delete
      what is no longer needed.

### 5. Verify the cleanup

- [ ] `nix eval --raw .#nixosConfigurations.thing.config.system.build.toplevel.drvPath`
      still evaluates after the pruning edits.
- [ ] `vllm-dockerized-Muse-Glimmer-1.5-30B-NVFP4 --list-profiles` shows
      only the retained profiles, and `--dry-run` for the default profile
      shows the intended final configuration.
- [ ] `grep -rn "museGlimmerProfiles\|museGlimmerBase\|draftModelHostPath\|benchmark-muse"`
      under `hosts/ modules/ tests/ doc/` finds no stale references.
- [ ] `git status` shows no benchmark result files in the repository.

## When

Once the RTX 5090 hardware, the `muse-glimmer-15` image and the model
weights are available to run the sequence above. Remove this note when the
candidate table has been pruned to the adopted configuration(s).
