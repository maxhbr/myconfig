# Pin heliopause/selene wheels to the runtime revision

## What to remove / change

`hosts/host.thing/myconfig.ai.vllm/hyperflare/Containerfile` (uv sync /
cargo build steps): the recipe repo's `uv sync` resolves the Ignition
extras (`flare-heliopause`, `flare-selene`, built from source via
pyo3/maturin with cargo) from the hyperflare-inference default branch,
not from the pinned `RUNTIME_REVISION` (`fa06ae29d`). The subsequent
`uv pip install --reinstall --no-deps` of the runtime repo reinstalls
only the Ignition package itself; heliopause/selene stay at whatever
commit `uv sync` picked. Observed during the 2026-12-22 image build:
`uv sync` resolved `93e36488` while the pin is `fa06ae29d`.

## What to do

Make the export image build reproduce against `RUNTIME_REVISION` exactly,
e.g. by exporting the runtime repo to `uv` as a path/source override for
those two packages (or building them from the already-cloned
`/opt/hyperflare-inference` checkout) before/instead of letting
`uv sync` fetch them from the remote default branch.

## How to verify

- Rebuild with `hyperflare build-images --force` and confirm the build
  log shows heliopause/selene being taken from the checked-out
  `fa06ae29d` tree (grep the build output for the resolved revision).
- The resulting image tag changes (defsHash covers the Containerfile),
  so re-export both retained cores and confirm
  `benchmark-hyperflare --profile exl3-dflash-nvfp4 --suite quick`
  still reports status `ok` with unchanged throughput.

## When

Unblocked whenever the recipe repo gains a lockfile pinning its Ignition
extras, or once the Containerfile builds them from the pinned runtime
checkout.
