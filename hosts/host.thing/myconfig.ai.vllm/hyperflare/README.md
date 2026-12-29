# NVIDIA Hyperflare on the RTX 5090 (Muse Glimmer 1.5)

Status: **implemented in source, not yet built, exported or benchmarked.**
No container image has been built, no runtime core exported, and no server
started from this repository checkout. Everything below is a prepared
procedure; performance claims are third-party references only.

`hosts/host.thing/myconfig.ai.vllm/docker.vllm.hyperflare.nix` adds NVIDIA
Hyperflare as a separate inference backend alongside the existing vLLM
variants (port 22545, unchanged). It uses rootless Podman + NVIDIA CDI.

## What Hyperflare is

- **Ignition** — model preparation and compilation. Loads a checkpoint
  (plus an optional DFlash-2 assistant), prepares quantisation, compiles
  kernels / CUDA graphs, and exports a **runtime core** directory.
- **Helios** — the Rust inference runtime that loads an exported core.
- **flare** — the serving CLI (`flare run <CORE_DIR> ...`); it exposes an
  OpenAI-compatible endpoint. The current EXL3 Muse Glimmer recipe is
  text-only and does not document a vision flag.

Upstream references:

- https://github.com/NVIDIA/hyperflare-inference (Helios, flare-cli)
- https://github.com/local-inference-lab/hyperflare-recipes
- https://github.com/aktor-lab/hyperflare-recipes (fork, branch
  `feat/muse-glimmer-1p5-exl3-unified`, recipe revision `e9ca40c4`)
- https://github.com/aktor-lab/Muse-Glimmer-1.5-30B-Hyperflare
- https://github.com/local-inference-lab/hyperflare-recipes/pull/571
  (experimental native NVFP4 + DFlash-2, unverified on SM120)
- Runtime pinned at `fa06ae29d` in `NVIDIA/hyperflare-inference`

## Container architecture

One multi-stage `Containerfile` (in this directory) builds two images:

| Target | Image | Contents |
|---|---|---|
| `hyperflare-export` | `localhost/myconfig-hyperflare-export:<tag>` | CUDA **devel** base, Python + uv, cloned recipe repo at `RECIPE_REVISION` with its Ignition source redirected to the pinned `hyperflare-inference` checkout at `RUNTIME_REVISION`, `export.py`. Needs the GPU at **run** time only. |
| `hyperflare-runtime` | `localhost/myconfig-hyperflare-runtime:<tag>` | CUDA **runtime** base + the `flare` binary built from `RUNTIME_REVISION` (no root Cargo workspace: `cargo build --release` inside `flare-cli/`, binary at `flare-cli/target/release/flare`). No Python, no toolchain. |

Because the recipe repository has no `uv.lock` and its Ignition
dependency tracks `main`, the export image checks out
`hyperflare-inference` at `RUNTIME_REVISION` and rewrites the recipe's
Ignition source to that checkout before `uv sync`: ignition and its
built-from-source extras (`flare-heliopause`, which compiles the
`flare-selene` crate) all resolve from the pinned revision, and the build
fails if they did not (and `UV_NO_SYNC=1` prevents `uv run` from
re-syncing it at export time). The tag encodes both revisions, the GPU
architecture, hashes of every build input (repos, CUDA base images, CUDA
arch list) and of the container definition:
`r<recipe>-h<runtime>-<gpu-arch>-b<buildHash>`.
Using the same build inputs reuses the image; changing a revision, base
image or definition changes the tag. `HYPERFLARE_IMAGE_TAG` can override
the tag explicitly.

Build args (overridable via `--build-arg` or the `HYPERFLARE_*` env vars):

- `CUDA_DEVEL_IMAGE`, `CUDA_RUNTIME_IMAGE` (defaults:
  `nvidia/cuda:13.2.0-devel-ubuntu24.04` / `...runtime-ubuntu24.04`)
- `RECIPE_REPO`, `RECIPE_BRANCH`, `RECIPE_REVISION`
- `RUNTIME_REPO`, `RUNTIME_REVISION`
- `TORCH_CUDA_ARCH_LIST` (default `12.0` for SM120/RX 5090)

**Assumptions to verify before the first build**: the exact CUDA base
image tags available, whether `cargo build -p flare-cli` needs extra
system packages (e.g. OpenSSL headers, which are installed), and whether
upstream PyTorch/FlashInfer builds support the chosen CUDA version.

## Storage layout

Models live in the existing read-only `/models` mount (downloaded through
the writable `/home/mhuber/models` mirror):

```
/models/aktor-lab-Muse-Glimmer-1.5-30B-EXL3-4.0bpw/
/models/meta-models-Muse-Glimmer-1.5-30B-NVFP4/            (reused from vLLM)
/models/meta-models-Muse-Glimmer-1.5-30B-NVFP4-assistant/  (reused from vLLM)
```

Persistent runtime state lives under `${HYPERFLARE_STORAGE_DIR}`, default
`$HOME/.cache/hyperflare` (persisted on thing through
`myconfig.persistence.cache-directories = [ ".cache/hyperflare/" ]`):

```
$HOME/.cache/hyperflare/
  cores/         exported runtime cores (+ .work/, .locks/)
  cache/         ignition/ torch/ triton/ flashinfer/ uv/
  manifests/     <coreKey>.json and by-profile/<profile>.json
  logs/          export-<profile>-<core>-<timestamp>.log
  benchmarks/    (reserved; benchmark-muse writes to ~/benchmarks by default)
```

Container mounts:

| Container path | Host path | Mode |
|---|---|---|
| `/model` | main checkpoint (`MODEL_HOST_PATH`) | ro |
| `/assistant` | assistant checkpoint (`ASSISTANT_HOST_PATH`, only when needed) | ro |
| `/cores` | `$STORAGE/cores` | rw during export |
| `/core` | one exported core directory | ro during serving |
| `/cache` | `$STORAGE/cache` | rw during export |
| `/manifests` | `$STORAGE/manifests` | rw during export |

**Assistant directory convention.** The EXL3 recipe expects assistant
weights under the target checkpoint's `assistant/` directory. The export
container builds a temporary symlink view at `/tmp/hf-model-view/model`
(every `/model` entry plus `assistant -> /assistant`) and passes that view
to Ignition, so neither original read-only mount is modified and no
weights are copied. If `/model/assistant/config.json` already exists it is
used directly.

Exported cores never live in container layers: removing a container does
not lose a core. Export working files (`HOME`, `XDG_CACHE_HOME`,
`HF_HOME`) live under `/cores/.work/...`; heavy caches go to `/cache`.
Ignition's default core cache (`$HOME/.cache/flare/cores`, also honoured
under `XDG_CACHE_HOME`) is detected and the newly exported core is moved
to a persistent top-level `/cores/<profile>-<coreKey[:12]>` directory
before the manifest is written (an existing directory is never
overwritten).

## First-run guide

```bash
# 1. Build images (export + runtime for all profiles; reuses existing tags)
hyperflare-build-images

# 2. Download weights for a profile (assistant only if the profile needs it)
hyperflare download exl3-plain

# 3. Export the runtime core (GPU, potentially slow; one-time per config)
hyperflare export exl3-plain

# 4. Start inference
hyperflare serve exl3-plain
# or use the generated per-profile launcher (see `hyperflare list-profiles` / packages)

# One-shot convenience: download + build + export + serve
hyperflare run exl3-dflash-nvfp4
```

`serve` never recompiles; it only uses an existing compatible core.
`run` only does missing work (existing images/weights/cores are reused).

## Profiles

| Profile | HF | Model | Assistant / drafter | Draft tokens | Graph budget | Context | Concurrency | KV | Export mode | Status |
|---|---|---|---|---|---|---|---|---|---|---|
| `exl3-plain` | HF0 | `aktor-lab/...-EXL3-4.0bpw` | none | 0 | 0 | 131072 | 8 | fp8 | `--no-mtp` | reference baseline (measured: 87.4 decode / 86.7 e2e tok/s) |
| `exl3-dflash-nvfp4` | HF1 | EXL3 4.0 bpw | official NVFP4 assistant, `W4A16_NVFP4` | 15 | 16 | 524288 | 8 | fp8 | MTP | **adopted default** (measured at 128K: 182.6 decode / 104.6 e2e tok/s; 512K shared KV unmeasured) |
| `exl3-dflash-nvfp4-256k` | HF1-256k | EXL3 4.0 bpw | official NVFP4 assistant, `W4A16_NVFP4` | 15 | 16 | 262144 | 8 | fp8 | MTP | intermediate-KV variant of HF1: only `--kv-cache-limit` differs, same exported core (unmeasured) |

HF2/HF3 (unverifiable `online_mxfp8` drafter) and HF4/HF5 (experimental
native NVFP4, upstream PR #571) were pruned after the 2026-12-22
measurement run: neither guard could be lifted with in-repo information,
so they never produced local numbers.

Third-party RTX 5090 reference measurements from the Aktor Lab project
(EXL3 plain ~74 tok/s, EXL3+NVFP4 DFlash ~181 tok/s, EXL3+MXFP8
~212 tok/s) are **not** local measurements and must not be copied into
benchmark results.

## Exact commands

```bash
hyperflare --help
hyperflare list-profiles
hyperflare show-profile exl3-dflash-nvfp4

# Flag-style inspection (same interface as the vLLM launchers)
hyperflare --list-profiles
hyperflare --show-profile exl3-dflash-nvfp4
hyperflare --dump-profiles-json
HYPERFLARE_PROFILE=exl3-plain hyperflare --effective-config-json
HYPERFLARE_PROFILE=exl3-plain hyperflare --dry-run

# Explicit lifecycle operations
hyperflare build-images [--all] [--force] [profile]
hyperflare download exl3-dflash-nvfp4
hyperflare export [--force] exl3-dflash-nvfp4
hyperflare serve [profile] [port]
hyperflare run [profile] [port]
hyperflare status [profile]
hyperflare dry-run [profile]

# Per-profile launchers installed on the host
hyperflare-hyperflare-dockerized-Muse-Glimmer-exl3-plain --dry-run
```

Aliases registered for the llama-swap/selector model config:
`hyperflare:muse-glimmer`, `hyperflare:glimmer`, `hyperflare:glimmer-plain`,
`hyperflare:glimmer-nvfp4`. The endpoint is also published as provider
`hyperflare` (port 22545) in `myconfig.ai.llmops.localModels`.

### API endpoint

```bash
# default localhost-only binding on port 22545
curl -s http://127.0.0.1:22545/v1/models | jq .
curl -s http://127.0.0.1:22545/v1/chat/completions \
  -H 'Content-Type: application/json' \
  -d '{"model":"Muse-Glimmer-1.5-30B-EXL3","messages":[{"role":"user","content":"hi"}],"max_tokens":32}'
```

Checkpoint downloads pass `--revision <rev>` to `hf download` and record a
stamp under `$STORAGE_DIR/checkpoints/`; when `HYPERFLARE_MODEL_REVISION` /
`HYPERFLARE_ASSISTANT_REVISION` is pinned to a non-`main` revision, existing
checkpoint directories are verified against the commit in the line-based
Hugging Face `.metadata` files (first line is the bare commit hash; legacy
`commit_hash: <sha>` is also accepted) or a download stamp before an
export/serve proceeds. Mixed commits across a directory's metadata are
rejected, as are mismatching or unverified weights without a known commit
(a revision stamp alone never bypasses the commit check). `flare` does not support vLLM's `--served-model-name`; use the model
identity Hyperflare exposes (the launcher records it as
`served_model_name` in `--effective-config-json`). Bind change:
`HOST_BIND_ADDRESS=0.0.0.0` for LAN access (default is `127.0.0.1`).

## Environment variables

| Variable | Meaning | Default |
|---|---|---|
| `HYPERFLARE_PROFILE` | Profile selection | `exl3-plain` |
| `HOST_PORT` / positional port | Host port | `22545` |
| `HOST_BIND_ADDRESS` | Bind address for `-p` | `127.0.0.1` |
| `CONTAINER_NAME` | Container name override | per-profile |
| `HYPERFLARE_GPU` | `--gpus` index (flare) | `0` |
| `HYPERFLARE_GPU_ARCH` | Image tag arch + `TORCH_CUDA_ARCH_LIST` default | `sm120` |
| `HYPERFLARE_CONTEXT` | Nominal context length (not passed to `ignition export`; see `HYPERFLARE_SERVE_CONTEXT`) | per profile |
| `HYPERFLARE_KV_CACHE_LIMIT` | Shared KV capacity passed as `flare run --kv-cache-limit` (defaults to the context; `0` omits the flag) | per profile (= context) |
| `HYPERFLARE_MAX_CONCURRENCY` | `--max-concurrency` | `8` |
| `HYPERFLARE_KV_CACHE_DTYPE` | `--kv-cache-dtype` | `fp8` |
| `HYPERFLARE_DRAFTER` | `none` / `nvfp4` | per profile |
| `HYPERFLARE_DRAFT_TOKENS` | `--mtp-draft-tokens` | `15` (DFlash) |
| `HYPERFLARE_GRAPH_BUDGET` | `--speculative-graph-budget` | `16` |
| `HYPERFLARE_ADAPTIVE_VERIFICATION` | `1` omits `--no-mtp-adaptive-verification` | `0` |
| `HYPERFLARE_SERVE_CONTEXT` | `1` passes `--context "$CONTEXT"` to `flare run` (the pinned flare CLI has no `--context` flag, so this is off by default) | `0` |
| `HYPERFLARE_EXPORT_MODE` | `no-mtp` / `mtp` | per profile |
| `HYPERFLARE_QUANTIZATION` | Quantization identity tag | per profile |
| `HYPERFLARE_EXPORT_EXTRA_ARGS_JSON` | Extra Ignition args (JSON string array) | `[]` |
| `HYPERFLARE_RUNTIME_EXTRA_ARGS_JSON` | Extra `flare run` args (JSON array) | `[]` |
| `HYPERFLARE_RECIPE_REPO` / `_BRANCH` / `_REVISION` | Recipe source pin | aktor fork / branch / `e9ca40c4` |
| `HYPERFLARE_RUNTIME_REPO` / `_REVISION` | Runtime source pin | NVIDIA repo / `fa06ae29d` |
| `HYPERFLARE_MODEL_REVISION` / `HYPERFLARE_ASSISTANT_REVISION` | Checkpoint revision identity | `main` |
| `HYPERFLARE_CUDA_DEVEL_IMAGE` / `_RUNTIME_IMAGE` | CUDA base images | CUDA 13.2.0 tags |
| `HYPERFLARE_TORCH_CUDA_ARCH_LIST` | Build-arg arch list | `12.0` |
| `HYPERFLARE_IMAGE_TAG` | Override the derived image tag | derived |
| `HYPERFLARE_EXPORT_IMAGE` / `HYPERFLARE_RUNTIME_IMAGE` | Image overrides | localhost build |
| `HYPERFLARE_STORAGE_DIR` | Persistent storage root | `$HOME/.cache/hyperflare` |
| `HYPERFLARE_CORES_DIR` / `_CACHE_DIR` / `_MANIFESTS_DIR` / `_LOGS_DIR` | Per-subdir overrides | under storage |
| `HYPERFLARE_CORE_DIR` / `HYPERFLARE_CORE_PATH` | Serve an explicit core | from manifest |
| `HYPERFLARE_FORCE_EXPORT` / `--force` | Force a new export | off |
| `HYPERFLARE_FORCE_BUILD` / `--force` | Rebuild images | off |
| `HYPERFLARE_ALLOW_EXPERIMENTAL` | Acknowledge the experimental guard (no experimental profile retained) | `0` |
| `HYPERFLARE_ALLOW_UNVERIFIED_DRAFTER` | Acknowledge the unverified-drafter guard (no such profile retained) | `0` |
| `MODEL_HOST_PATH` / `ASSISTANT_HOST_PATH` | Checkpoint path overrides | per profile |
| `HYPERFLARE_SHM_SIZE` | `--shm-size` (unused under `--ipc=host`) | `16g` |
| `REMOVE_EXISTING_CONTAINER` | Remove same-named container first | `1` |

### Context length and KV capacity

The pinned Ignition parser/recipes expose no `--context` flag, and the pinned
`flare` CLI accepts no `--context` flag either. Per-request context is
therefore **nominal** (`context_limit_enforced: "0"`, `max_model_len: null`).
The pinned CLI does provide `--kv-cache-limit <tokens>`, which bounds the
shared KV capacity (not a per-request limit). The launcher passes
`--kv-cache-limit "$HYPERFLARE_KV_CACHE_LIMIT"`, defaulting to the profile's
context (131072 for `exl3-plain`, 524288 for `exl3-dflash-nvfp4`,
262144 for `exl3-dflash-nvfp4-256k`)
unless `HYPERFLARE_KV_CACHE_LIMIT=0` or the user supplied the flag via
`HYPERFLARE_RUNTIME_EXTRA_ARGS_JSON` (a user flag wins). Effective-config
reports the effective `kv_cache_limit` (plus `kv_cache_limit_profile` for the
profile-derived value), `kv_cache_limit_enforced` and
`context_flag_enforced`; the benchmark sizes workloads from `kv_cache_limit`. `HYPERFLARE_SERVE_CONTEXT=1` remains
available for a flare build that accepts `--context`.

## Runtime core cache and manifests

An export is keyed by a salted SHA-256 (`coreKey`) of the settings that
can affect the exported artefact: model/assistant repo + path + revision,
quantization, drafter mode, draft tokens, speculative graph budget,
adaptive verification, export mode, max concurrency, KV cache dtype, extra
export args, runtime revision, recipe repo/branch/revision, export image,
GPU architecture and container-definition hash. Serving-only knobs (context
length) are not in the key, so profiles differing only in context share one
exported core.

- Export writes a manifest atomically only on success. The published core
  entry is preserved exactly as reported (Ignition's `models/<key>/<version>`
  snapshot or a top-level `/cores/<dir>`), validated to contain its files
  directly, and never reduced to a parent container; multiple candidates
  refuse the export rather than guessing. A cache-resident entry is moved to
  a persistent top-level `/cores/<profile>-<coreKey[:12]>` directory
  (`manifests/<coreKey>.json` and `manifests/by-profile/<profile>.json`)
  with `status: ready`. A failed export leaves previous cores/manifests
  untouched.
- `serve` refuses a missing or stale manifest (a manifest whose identity
  no longer matches the effective settings), and refuses to use the
  original model directory as a core.
- Exports lock `cores/.locks/<coreKey>.lock` to prevent concurrent
  corruption.
- Cores exported without a `[publishing]` config are signed with a
  per-export development key. The exporter copies the matching publisher
  profile to `manifests/<coreKey>.publisher.json` (plus its fingerprint in
  `manifests/<coreKey>.publisher.meta.json`), and `serve` passes it to
  `flare run` via `--publisher-keys --dangerously-approve-key
  --dangerously-accept-publisher` when present — development cores would
  otherwise be refused with "core signer is not a configured publisher".
  Production-signed cores (a `[publishing]` signing key in the export
  container) need none of this and serve without the flags.
- Force a fresh export: `hyperflare export --force <profile>` or
  `HYPERFLARE_FORCE_EXPORT=1`.
- Inspect existing cores: `hyperflare status <profile>` and
  `ls "$HOME/.cache/hyperflare/manifests"`.
- Remove a selected core manually (nothing is deleted automatically):
  read `corePath` from the manifest, `rm -rf` that directory and its
  manifest, then re-export. Old unused cores can be removed the same way.

## Benchmark integration

`benchmark-muse --backend hyperflare` (or the `benchmark-hyperflare`
wrapper, which sets `--backend hyperflare`) runs the **same** workloads
and result format as the vLLM runner. Hyperflare profiles must already
have an exported core (the runner records `core-not-exported` otherwise,
so export time is never mixed into server startup).

```bash
benchmark-hyperflare --list
benchmark-hyperflare --profile exl3-plain --suite quick
benchmark-hyperflare --group hyperflare --suite standard
benchmark-hyperflare --profiles exl3-plain,exl3-dflash-nvfp4 --suite standard
benchmark-hyperflare --all --suite standard                # explicit; includes any future experimental profiles
benchmark-hyperflare --dry-run --profile exl3-plain

# vLLM side (unchanged)
benchmark-muse --profile baseline --suite standard
benchmark-muse --profile dflash-15 --suite standard
```

Results are written to `~/benchmarks/muse-glimmer/<backend>/<timestamp>/`
(`results.json`, `results.jsonl`, `comparison.csv`, `summary.md`). Each
record carries backend, model, effective config, metadata (recipe/runtime
revision, drafter, export mode, image tag, core key), timings, GPU
samples and failure status. Ignition export time is measured separately
(by timing `hyperflare export`), not inside server startup.

Planned cross-backend comparison:

| ID | Backend | Model | Draft mode | Context |
|----|---------|-------|------------|---------|
| V0 | vLLM | NVFP4 | off | 128K |
| V1 | vLLM | NVFP4 | DFlash | 128K |
| V2 | vLLM | NVFP4 | DFlash + hybrid KV | 128K |
| HF0 | Hyperflare | EXL3 4.0 | off | 128K |
| HF1 | Hyperflare | EXL3 4.0 | NVFP4 | 128K |

Note: EXL3 vs NVFP4 target differences are not pure inference-engine
differences; the pruned HF4/HF5 (native NVFP4) would have been the
engine-only comparison against V0–V2.

## Storage expectations

Unverified: EXL3 4.0 bpw target weights are expected in the ~16–20 GB
range, the official assistant ~1.9 GB. Exported runtime cores and
`cache/` add an unknown amount (report from `du -sh` after export).
`/persistent/cache` on thing is the btrfs cache subvolume (not backed up).

## Rootless Podman and CUDA notes

- Rootless Podman maps container root to the invoking user; all mounted
  host dirs must be writable by that user (the launcher `mkdir -p`s them).
- GPU access is via CDI `--device nvidia.com/gpu=all` (never `--gpus all`
  for Podman). `flare`'s `--gpus 0` is independent of CDI selection.
- No `--privileged`, no host filesystem beyond models/cores/cache.
- CUDA version compatibility between the CUDA base images, the recipe's
  PyTorch/FlashInfer wheels and SM120 is **unverified**.
- The EXL3 Muse Glimmer recipe is text-only (no vision flag exists).

## Troubleshooting

| Symptom | Check |
|---|---|
| Image build fails at `uv sync` | recipe repo revision; `HYPERFLARE_RECIPE_BRANCH`/`_REVISION`; a changed runtime revision must exist as a checkoutable revision in `RUNTIME_REPO` |
| `cargo build -p flare-cli` fails | runtime revision; missing system libs in `Containerfile` |
| Export produces no manifest | inspect `logs/export-*.log`; `export.py` requires the core under `/cores` |
| Export cannot determine core dir | run with `HYPERFLARE_EXPORT_EXTRA_ARGS_JSON` or check Ignition output; no manifest is written on ambiguity |
| `serve` says stale/incompatible | settings affecting the core changed; run `hyperflare export <profile>` |
| Explicit guard refusal (exit 3) | no guarded profiles are retained; the guards stay for future experimental profiles |
| `core-not-exported` from benchmark | run `hyperflare export <profile>` before benchmarking |
| Port 22545 already in use | stop the other Hyperflare profile/container (or the vllm/ninfer/sglang container sharing the port) or set `HOST_PORT` |
| Model download repeated | check `/models/.../config.json` + weights exist; `hyperflare download <profile>` |

## Related repository files

- `hosts/host.thing/myconfig.ai.vllm/docker.vllm.hyperflare.nix` — module,
  base config, profiles HF0/HF1, alias/localModels/aichat wiring
- `hosts/host.thing/myconfig.ai.vllm/hyperflare/common.nix` — Nix factory
- `hosts/host.thing/myconfig.ai.vllm/hyperflare/Containerfile` — images
- `hosts/host.thing/myconfig.ai.vllm/hyperflare/export.py` — Ignition driver
- `hosts/host.thing/myconfig.ai.vllm/hyperflare/hyperflare.sh` — CLI
- `tests/benchmark_muse.py` — shared benchmark runner (`--backend vllm|hyperflare`)
- `hosts/host.thing/myconfig.ai.vllm/README.md` — vLLM Muse Glimmer docs
