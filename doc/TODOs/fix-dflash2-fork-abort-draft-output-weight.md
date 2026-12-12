# Fix DFlash2 candidate: draft-context abort on op-NONE `output.weight`

Introduced by commit `023c756634` ("Qwen3.8-27B: add Vulkan DFlash2 + ROCm
MTP/ngram candidate profiles"); candidate lives in
`hosts/host.thing/myconfig.ai.llama-cpp/Qwen3.8-27B.nix`
(`candidateModels`, entry `Qwen3.8-27B-DFlash2-Q6_K_XL`), engine
`pkgs.llama-cpp-strix-halo` (Nathanw1014 strix-halo-vulkan fork,
pinned `0eb5280`) from `hosts/host.thing/nixpkgs.overlays.llama-cpp.nix`.

## Symptom

`llama-server` aborts with SIGABRT while creating the DFlash2 *draft*
context (after the target model loaded fine):

```
ggml-backend.cpp:930: pre-allocated tensor (output.weight) in a buffer
(Vulkan1) that cannot run the operation (NONE)
```

Stack: `common_speculative_init_result` → `llama_context` ctor →
`sched_reserve` → `resolve_fused_ops` → `graph_reserve` →
`ggml_backend_sched_split_graph`. The draft's `output.weight` is
pre-allocated in the Vulkan weights buffer but the draft-dflash draft
graph never runs an op on it, and the scheduler validation rejects the
op-NONE leaf. The earlier `dflash requires ctx_other to be set`
memory-fitting warning is benign and unrelated.

## Root cause (identified 2026-09-03, upstream — NOT fork-specific)

`ggml_backend_sched_backend_from_buffer()` calls `supports_op()` for
every pre-allocated tensor. In the Vulkan backend, `supports_op`
returns `true` for `GGML_OP_NONE` — the switch case exists in every rev
listed below; the original 2026-09-03 wording claimed otherwise,
corrected 2026-10-31 — but a tensor-size precheck *before* the switch
rejects any tensor larger than `max_buffer_size`, or larger than
`maxStorageBufferRange` on devices without `shader_64b_indexing`,
regardless of op (the CPU backend returns true for `GGML_OP_NONE`).
The large pre-allocated draft `output.weight` trips that precheck, so
no backend is found for the unused draft lm_head leaf → `GGML_ABORT`
in `ggml_backend_sched_backend_id_from_cur()`. PR #27906's description
names the same precheck; open PR #31114 reproduces the identical abort
through it.

The identical abort site is present in **every build this host pins or
could pin today** (verified by source inspection):

- upstream master (as of 2026-09-03, `d30500b`),
- upstream `b10549` (the host's pinned release tag),
- upstream `v0.3.0`, and the nixpkgs pin as of 2026-10-31
  (`v0.7.0`, tagged 2026-10-15) — identical abort code there
  (verified 2026-10-31: scheduler and Vulkan precheck unchanged),
- fork `0eb5280` (the pinned `llama-cpp-strix-halo`),
- fork tip `df1671a` (2026-08-31, +74 commits past `0eb5280`) — so
  bumping the fork pin does NOT fix this.

Upstream PR **#27906** ("ggml : skip backend supports_op check for
GGML_OP_NONE", head `2eeed91e67bbb64c9065e6e13b9039ad587b7eee`) is the
exact one-line fix: skip the `supports_op` check when `op->op ==
GGML_OP_NONE` in `ggml_backend_sched_backend_from_buffer()`
(`ggml/src/ggml-backend.cpp`). It reproduces our abort with the same
DFlash2 draft setup (their log names `token_embd.weight` instead of
`output.weight` — same op-NONE leaf class). It was **closed unmerged
by its author on 2026-08-31**; no fix has landed in master as of
2026-10-31. A second, Vulkan-side fix is open PR **#31114** (opened
2026-10-24: skip the size precheck for the non-compute ops
`GGML_OP_NONE`/`GGML_OP_VIEW`; fixes #30697) — also unmerged. Related
upstream issues (open): #26636, #27833.

Because the abort can name *any* unused pre-allocated draft tensor, the
`output.weight=CPU` override only patches one instance of the class —
do not rely on "minimal working flag subset" pruning (see checklist).

## Applied mitigation

Both workaround flags are in the candidate's `params` in
`Qwen3.8-27B.nix` (applied in commit `523136e430`, following
`023c756634`):

- `--override-tensor-draft output.weight=CPU` — keeps the unused draft
  lm_head out of the Vulkan weights buffer (targets the aborting
  tensor directly).
- `--no-op-offload` — disables the op-offload / fused-op resolution
  path (`resolve_fused_ops`) shown in the abort trace.

Both flags exist in the pinned fork source (`common/arg.cpp`: 2903 /
4049). They were applied blind (no gfx1151 hardware in the authoring
environment); the per-flag mechanism remains unconfirmed. Note the
inline comment in `Qwen3.8-27B.nix` and the `profiles.md` row still
call this a "fork bug" — per the root-cause section above, that
attribution is wrong; the abort is an upstream scheduler bug.

## Checklist

- [ ] **Preferred fix: carry PR #27906 locally.** Add its one-line
      patch (`skip_op_none` in `ggml_backend_sched_backend_from_buffer`)
      to the `llama-cpp-strix-halo` override — the old dedicated overlay
      file `hosts/host.thing/nixpkgs.overlays.llama-cpp.nix` is gone;
      add the override via a host overlay/host config instead
      (`patches = [ ./pr27906-skip-op-none.patch ];` — composes with
      nixpkgs `package.nix`, which passes `inherit (finalAttrs) src
      patches` to `fetchNpmDeps`). Then drop BOTH workaround flags
      from the candidate's `params` in `Qwen3.8-27B.nix`, fix the
      stale "fork bug" comment there and the Workaround row in
      `doc/qwen38-gfx1151/profiles.md`, re-run
      `nix eval --raw
      .#nixosConfigurations.test-thing.config.system.build.toplevel.drvPath`
      (the flake exposes hosts as `test-<name>`; the plain
      `nixosConfigurations.thing` path used elsewhere in
      `doc/qwen38-gfx1151/` does not exist),
      and delete this file.
- [ ] **Validate on gfx1151 hardware** (either with the patch, or with
      the flags until then): swap in
      `Qwen3.8-27B-DFlash2-Q6_K_XL` via llama-swap (gfx container,
      `Vulkan0`) or run the wrapper manually on the host
      (`Vulkan1`); confirm the server starts and speculation works.
- [ ] **Upstream tracking**: watch for a merged fix for the op-NONE
      pre-allocated-tensor abort (PR #27906 was closed unmerged;
      issues #26636 / #27833 are open). Once a merged fix is in a
      release tag, update the pinned nixpkgs (it now provides
      `llama-cpp` directly — the old dedicated overlay file is gone)
      and drop the local patch instead.
- [ ] ~~Bisect fork vs upstream~~ — **obsolete**: both abort
      identically (see Root cause). If reporting upstream, reference
      PR #27906 / issue #26636 with our `output.weight` log; a fork
      report to Nathanw1014 is not warranted.
- [ ] **If nothing works on hardware**: remove or comment out the
      DFlash2 candidate from `candidateModels` so llama-swap stops
      attempting swap-ins that load 25 GB before crashing, and delete
      `llama-cpp-strix-halo` from whichever overlay/host config defines
      it if nothing else uses it (check that overlay's consumers first;
      the old dedicated `nixpkgs.overlays.llama-cpp.nix` file is gone).

## Triage 2026-09-03

- Workaround flags still present (`Qwen3.8-27B.nix`, commit
  `523136e430`); note not stale.
- Root cause identified upstream (see above); "fork bug" premise
  corrected. Fork tip `df1671a` checked: no fix there either.
- No gfx1151 hardware available → no code change made; flags kept.
- Stale command corrected: `nixosConfigurations.thing` does not exist
  as a flake output; `nixosConfigurations.test-thing` evaluates fine
  (verified 2026-09-03). `doc/qwen38-gfx1151/README.md` and
  `recommendation.md` still carry the broken `nixosConfigurations.thing`
  path — fix them when that doc set is next touched.
- Method: source inspection of pinned revs via raw.githubusercontent /
  GitHub API / git clone; PR #27906 state confirmed via HTML + API +
  `git merge-base --is-ancestor` against upstream master.

## Update 2026-09-12

The last checklist item ("if nothing works on hardware, remove or
comment out the DFlash2 candidate … and delete `llama-cpp-strix-halo`
from the overlay") was executed preemptively:

- the `Qwen3.8-27B-DFlash2-Q6_K_XL` candidate is commented out in
  `candidateModels` in `hosts/host.thing/myconfig.ai.llama-cpp/Qwen3.8-27B.nix`
  (keep the code, do not serve it);
- the `llama-cpp-strix-halo` derivation and the whole
  `hosts/host.thing/nixpkgs.overlays.llama-cpp.nix` overlay were deleted
  in `7c701bd595` (recover the fork block from `7c701bd595^`), and
  `forkPkg` is no longer passed to the `Qwen3.8-27B.nix` import —
  nothing builds the fork anymore.

Re-enabling requires: uncomment the candidate + `forkPkg` passthrough,
restore the fork overlay block from git history, re-fetch `forkRev`/`forkHash` (the
fork has diverged further: 213 ahead / 467 behind upstream master as of
2026-09-12), and re-check whether the op-NONE abort is fixed upstream
by then (watch issues #26636 / #27833). If it is, prefer the fixed
upstream build over the fork.

## Triage 2026-10-31

- **Upstream still unfixed.** PR #27906 remains closed, `merged_at: null`
  (GitHub API, checked 2026-10-31). Master
  `ggml/src/ggml-backend.cpp` has no `GGML_OP_NONE` skip in
  `ggml_backend_sched_backend_from_buffer()` — the only `GGML_OP_NONE`
  hit there is inside an `#if 0` debug block — and the
  `GGML_ABORT("pre-allocated tensor ...")` path is unchanged.
- **New pointer: PR #31114** (open, 2026-10-24, "vulkan: skip
  maxStorageBufferRange pre-check for non-compute tensors"). It fixes
  the same abort *class* on the Vulkan side by skipping the tensor-size
  precheck for `GGML_OP_NONE`/`GGML_OP_VIEW`, reproducing the identical
  `pre-allocated tensor (...) in a buffer (Vulkan0) that cannot run the
  operation (NONE)` abort (fixes #30697). Watch this as the likely
  merge vehicle; the scheduler-side skip (#27906) stays dead.
- Issues **#26636 and #27833 still open**, with fresh confirms: a
  2026-10-21 report on #27833 hits `GGML_ASSERT` in
  `ggml-backend-meta.cpp` with `draft-dflash` + `--split-mode tensor`
  at `d454a20`; a 2026-10-09 comment pins the mechanism down (axis-1
  split of `output.weight` + `ggml_top_k` in `src/models/dflash.cpp`).
- Pinned releases re-verified 2026-10-31: nixpkgs (rev `1c89083e`) now
  pins llama.cpp **v0.7.0** (2026-10-15) — scheduler and Vulkan
  supports_op/precheck identical to the aborting code; fork
  `strix-halo-vulkan` tip is now `629d2f7b` (2026-10-25), precheck
  still present.
- **Root-cause section corrected**: the "no `GGML_OP_NONE` case in
  Vulkan `supports_op`" claim was wrong at every cited rev (b10549,
  v0.3.0, `d30500b`, fork `0eb5280`/`df1671a` all have
  `case GGML_OP_NONE: return true`); the actual reject is the
  tensor-size precheck before the switch (as PR #27906's own body
  describes). Consequences unchanged: the abort is upstream, not
  fork-specific, and `output.weight=CPU` only patches one instance.
- Local state re-verified: candidate still commented out,
  `forkPkg` import still commented, overlay file absent
  (`hosts/host.thing/nixpkgs.overlays.llama-cpp.nix` deleted in
  `7c701bd595`). No related beads in the shared DB.
- Eval check *not* runnable in this sandbox:
  `nix eval --raw
  .#nixosConfigurations.test-thing.config.system.build.toplevel.drvPath`
  fails with `error: remounting "/nix/store" writable: Invalid
  argument` — `/nix` is a read-only EROFS mount here and no nix daemon
  socket is present. No `*.nix` files changed, so no eval regression
  is possible from this triage; re-run the eval in the main checkout
  before the next thing rebuild.
- Next check: PR #31114 merge state + issues #26636/#27833; if #31114
  lands in a tag the nixpkgs pin could adopt, re-evaluate whether the
  DFlash2 candidate can run on *upstream* llama.cpp (Vulkan backend,
  `--split-mode layer`) instead of re-enabling the fork.

## Update 2026-12-12

- Checklist items re-pointed away from
  `hosts/host.thing/nixpkgs.overlays.llama-cpp.nix`: the file was
  removed again (the v1.1.1 pin overlay re-added in `5432617d1f` was
  redundant with the pinned nixpkgs). Future overrides go through a
  host overlay/host config; version bumps go through the pinned
  nixpkgs itself.
