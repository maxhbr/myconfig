# Hyperflare Muse-Glimmer benchmark runbook

Executable companion to
`doc/TODOs/benchmark-and-prune-hyperflare-muse-glimmer.md` (steps 1–2 of
the TODO; the promotion/pruning steps 3–5 are repo edits, not scripted).

The runbook is split by backend; both share the scaffolding in
`run.common.sh` (argument parsing, logging, tool resolution, per-step
timings):

- **`run.hyperflare.sh`** — the hyperflare pipeline: tool build, preflight
  (image build, checkpoint download, runtime core export) and the
  benchmark-hyperflare sequence (HF0–HF5, `--group hyperflare`).
- **`run.vllm.sh`** — the vLLM comparison runs (V0–V2: `baseline`,
  `dflash-15`, `dflash-hybrid`; the `dflash-hybrid-2seq` serving probe;
  plus the practical profiles `coding`, `long-context` — via
  `benchmark-muse`).

## How to test the building

The host build is step `01-host-build`: it builds the tools fresh from
the working tree with **`./build-pkg-for-host.sh`** — the per-host, per-package
helper that evaluates the requested entry of `home.packages` (user mhuber)
against the public flake's `test-thing` key:

```bash
./build-pkg-for-host.sh hyperflare thing            # build only
./build-pkg-for-host.sh hyperflare thing -- list-profiles   # build + run
./build-pkg-for-host.sh benchmark-muse thing
```

No priv flake and no system rebuild are involved — module edits in the
working tree are picked up immediately (the helper evaluates impure), which
is the intended iteration loop for the hyperflare tooling. The hyperflare
step builds `hyperflare`, `hyperflare-build-images`, `benchmark-hyperflare`
and `benchmark-muse` this way, then smoke-runs `hyperflare list-profiles`
from the built store path; the vLLM step builds `benchmark-muse` and the
`vllm-dockerized-Muse-Glimmer-1.5-30B-NVFP4` launcher, and passes the
fresh launcher to the runner via `--launcher` (the installed launcher
lags behind module edits until the next switch, and a benchmark against
it silently measures the stale config). Deploying
the config to the host itself remains a separate `upg` run — only needed
when the *installed* system should carry the tools.

From a sandbox/other machine, `--dry-run` checks the equivalent
public-flake evaluation instead
(`nixosConfigurations.test-thing…toplevel.drvPath`).

## Usage (on `thing` as mhuber)

```bash
./run.hyperflare.sh             # build + preflight + hyperflare benchmarks
./run.vllm.sh                   # build + port check + vLLM comparison runs
./run.hyperflare.sh --dry-run   # no side effects: profile inspection, planned
                                # podman commands, benchmark dry runs, eval check
./run.hyperflare.sh --skip-build          # tools already built
./run.hyperflare.sh --skip-preflight      # benchmarks only
./run.hyperflare.sh --skip-benchmarks     # build + preflight only
./run.hyperflare.sh --only-step 05-build-images
./run.hyperflare.sh --only-step 06b-export
./run.vllm.sh --only-step 10-benchmarks
./run.hyperflare.sh --suite quick         # quick | standard | extended | agentic
```

Steps (hyperflare script; the vLLM script supports `01-host-build`,
`03-port-check`, `10-benchmarks`):

| Step | What it does |
|---|---|
| `01-host-build` | `./build-pkg-for-host.sh` per tool (public-flake `home.packages` build, then a `list-profiles` smoke run) |
| `02-preflight-inspect` | `hyperflare list-profiles`, `show-profile` HF0/HF1, `--dry-run` |
| `03-port-check` | warn if production/benchmark ports 22545–22550 are occupied |
| `05-build-images` | `hyperflare build-images --all` (CUDA base, `uv sync`, `cargo build`) |
| `06a-download` | `hyperflare download` for `exl3-plain` and `exl3-dflash-nvfp4` |
| `06b-export` | `hyperflare export` per profile, timing + `du -sh` per core, `status` |
| `10-benchmarks` | hyperflare script: `benchmark-hyperflare` sequence (HF0–HF5, `--group hyperflare`); vLLM script: `benchmark-muse` V0–V2 comparison + serving probe + practical profiles (`coding`, `long-context`) |

Guarded profiles (HF2/HF3 unverified MXFP8 drafter, HF4/HF5 experimental
native NVFP4) are attempted; the launcher refuses them (exit 3) unless the
operator exports `HYPERFLARE_ALLOW_UNVERIFIED_DRAFTER=1` (+ verified
`HYPERFLARE_EXPORT_EXTRA_ARGS_JSON`) or `HYPERFLARE_ALLOW_EXPERIMENTAL=1`
(+ verified recipe/runtime revisions) — the runner then records
`core-not-exported`/the refusal as a result instead of crashing the step.

## Logs

- `$BENCH_LOG_DIR` (default `~/benchmarks/muse-glimmer`):
  `run.<backend>.sh.<date>-<time>.log` — the combined run log, kept next
  to the benchmark results so a results tree always has its matching run
  log; plus a `run.<backend>.sh.latest.log` symlink. Override with
  `BENCH_LOG_DIR`.
- `logs/<backend>-<step>.log` — one log per step.
- `timings.<backend>.tsv` — wall-clock seconds per step and per core export
  (`export-<profile>` rows).
- Benchmark results: `~/benchmarks/muse-glimmer/<backend>/<timestamp>/`
  (written by `benchmark-muse` itself; do not commit measurements).

Nothing in this directory is tracked by git (scratch/runbook space, like
`_misc`/`_inWork`); measurement files must stay out of the repository.
