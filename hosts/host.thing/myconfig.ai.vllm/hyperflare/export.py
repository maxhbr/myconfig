#!/usr/bin/env python3
# Copyright 2026 Maximilian Huber <oss@maximilian-huber.de>
# SPDX-License-Identifier: MIT
"""In-container Hyperflare Ignition exporter.

Runs inside the GPU-enabled `hyperflare-export` image. It:

  * stages the optional assistant checkpoint under the target checkpoint's
    `assistant/` directory via a symlink view (no weight duplication, the
    original model mount stays read-only and unmodified),
  * runs `ignition export` with the argument list supplied by the host CLI,
  * discovers and validates the exported runtime core directory (it must be
    inside the persistent /cores mount; it is never the original /model),
  * writes an atomic machine-readable manifest to /manifests/<core-key>.json.

A failed export never writes a manifest, so a previously successful export
stays valid. The script does not delete any existing core or cache.
"""

from __future__ import annotations

import datetime as _dt
import json
import os
import re
import shutil
import subprocess
import sys
from pathlib import Path

CORES = Path(os.environ.get("HF_CORES_DIR", "/cores"))
MANIFESTS = Path(os.environ.get("HF_MANIFESTS_DIR", "/manifests"))
MODEL = Path(os.environ.get("HF_MODEL_DIR", "/model"))
ASSISTANT = Path(os.environ.get("HF_ASSISTANT_DIR", "/assistant"))
IGNITION_DIR = os.environ.get("HF_IGNITION_DIR", "/opt/hyperflare-recipes")
STAGING = Path(os.environ.get("HF_STAGING_DIR", "/hyperflare-model-view"))


def log(msg: str) -> None:
    print(f"[hyperflare-export] {msg}", file=sys.stderr, flush=True)


def dir_has_files(path: Path) -> bool:
    if not path.is_dir():
        return False
    try:
        for _root, _dirs, files in os.walk(path):
            if files:
                return True
    except OSError:
        return False
    return False


def top_level_core_dirs(root: Path) -> set[Path]:
    """Persistent top-level core directories under /cores (dot-entries are
    internal scaffolding such as .work/.locks/.cache/.hf)."""
    found: set[Path] = set()
    if not root.is_dir():
        return found
    try:
        for entry in root.iterdir():
            if entry.name.startswith("."):
                continue
            if entry.is_dir():
                found.add(entry)
    except OSError:
        pass
    return found


def ignition_cache_roots(home_dir: Path) -> list[Path]:
    """Directories Ignition may use for its core cache by default. The
    pinned Ignition defaults to `$HOME/.cache/flare/cores`; also honour
    XDG_CACHE_HOME if set (our launcher sets it under /cores/.cache)."""
    roots = [home_dir / ".cache" / "flare" / "cores"]
    xdg = os.environ.get("XDG_CACHE_HOME")
    if xdg:
        roots.append(Path(xdg) / "flare" / "cores")
    return roots


def ignition_cache_entries(home_dir: Path) -> set[Path]:
    found: set[Path] = set()
    for root in ignition_cache_roots(home_dir):
        if not root.is_dir():
            continue
        try:
            for entry in root.iterdir():
                if entry.is_dir():
                    found.add(entry)
        except OSError:
            pass
    return found


def cache_root_for(path: Path, home_dir: Path) -> Path | None:
    rp = path.resolve()
    for root in ignition_cache_roots(home_dir):
        try:
            rr = root.resolve()
        except OSError:
            continue
        if rr in rp.parents:
            rel = rp.relative_to(rr)
            if rel.parts:
                return rr / rel.parts[0]
    return None


def stage_model_with_assistant() -> Path:
    """Return the checkpoint path handed to ignition.

    If no assistant is mounted, this is /model. Otherwise build a symlink
    view at STAGING/model containing every entry of /model plus
    `assistant -> /assistant`. The upstream EXL3 recipe expects the
    assistant weights under the target checkpoint's `assistant/` directory;
    symlinking keeps both original mounts read-only and avoids copying.
    """
    assistant_ok = (ASSISTANT / "config.json").is_file()
    if not assistant_ok:
        if any(ASSISTANT.iterdir()) if ASSISTANT.is_dir() else False:
            log("assistant mount has no config.json; ignoring assistant")
        return MODEL

    if (MODEL / "assistant" / "config.json").is_file():
        log("assistant already present under /model/assistant; using it directly")
        return MODEL

    view = STAGING / "model"
    if view.exists():
        shutil.rmtree(view)
    view.mkdir(parents=True, exist_ok=True)
    for entry in MODEL.iterdir():
        if entry.name == "assistant":
            raise SystemExit(
                "[hyperflare-export] model already has an 'assistant' entry that is not "
                "a usable assistant checkpoint; refusing to override it"
            )
        os.symlink(entry, view / entry.name)
    os.symlink(ASSISTANT, view / "assistant")
    log(f"staged assistant via symlink view: {view}")
    return view


def parse_candidate_paths(output: str) -> list[Path]:
    candidates: list[Path] = []
    seen: set[str] = set()

    def add(raw: str) -> None:
        raw = raw.strip().strip("'\"`")
        if not raw.startswith("/"):
            return
        raw = raw.rstrip(".,;:")
        if raw in seen:
            return
        p = Path(raw)
        if p.is_dir():
            seen.add(raw)
            candidates.append(p)

    # JSON-ish objects/lines: {"path": "/cores/..."} etc.
    path_keys = (
        "core_path", "corePath", "exported_path", "exportedPath",
        "output_dir", "outputDir", "cache_entry", "cacheEntry",
        "path", "output",
    )
    for line in output.splitlines():
        line = line.strip()
        if not line:
            continue
        obj = None
        try:
            obj = json.loads(line)
        except Exception:  # noqa: BLE001
            start = line.find("{")
            end = line.rfind("}")
            if start != -1 and end > start:
                try:
                    obj = json.loads(line[start:end + 1])
                except Exception:  # noqa: BLE001
                    obj = None
        if isinstance(obj, dict):
            for key in path_keys:
                val = obj.get(key)
                if isinstance(val, str):
                    add(val)
            for nested in ("result", "core", "export"):
                sub = obj.get(nested)
                if isinstance(sub, dict):
                    for key in path_keys:
                        val = sub.get(key)
                        if isinstance(val, str):
                            add(val)

    # Free-form lines mentioning an existing absolute path.
    for line in output.splitlines():
        for m in re.finditer(r"(/[A-Za-z0-9._/\-]+)", line):
            add(m.group(1))
    return candidates


def choose_core_path(
    output: str,
    before_top: set[Path],
    before_cache: set[Path],
    home_dir: Path,
) -> Path:
    cores_real = CORES.resolve()
    model_real = MODEL.resolve()

    def is_top_candidate(p: Path) -> bool:
        try:
            rp = p.resolve()
        except OSError:
            return False
        if rp == cores_real or cores_real not in rp.parents:
            return False
        rel = rp.relative_to(cores_real)
        # Persistent cores are top-level non-dot directories under /cores.
        if len(rel.parts) != 1 or rel.parts[0].startswith("."):
            return False
        if rp == model_real or model_real in rp.parents:
            return False
        if not rp.is_dir() or not dir_has_files(rp):
            return False
        return True

    def is_cache_candidate(p: Path) -> bool:
        if cache_root_for(p, home_dir) is None:
            return False
        try:
            rp = p.resolve()
        except OSError:
            return False
        return rp.is_dir() and dir_has_files(rp)

    top_found: set[Path] = set()
    cache_found: set[Path] = set()
    for p in parse_candidate_paths(output):
        cached = cache_root_for(p, home_dir)
        if cached is not None and is_cache_candidate(cached):
            cache_found.add(cached.resolve())
            continue
        try:
            rp = p.resolve()
        except OSError:
            continue
        if cores_real in rp.parents:
            rel = rp.relative_to(cores_real)
            if rel.parts and not rel.parts[0].startswith("."):
                top = cores_real / rel.parts[0]
                if is_top_candidate(top):
                    top_found.add(top)

    if len(top_found) > 1:
        raise SystemExit(
            "[hyperflare-export] ignition output named multiple top-level core "
            "directories: " + ", ".join(str(p) for p in sorted(top_found))
        )
    if len(top_found) == 1:
        return next(iter(top_found))
    if len(cache_found) > 1:
        raise SystemExit(
            "[hyperflare-export] ignition output named multiple cached core "
            "directories: " + ", ".join(str(p) for p in sorted(cache_found))
        )
    if len(cache_found) == 1:
        return next(iter(cache_found))

    # Fallback 1: newly created persistent top-level directories under /cores.
    new_top = sorted(
        (p for p in top_level_core_dirs(CORES) - before_top if is_top_candidate(p)),
        key=lambda p: str(p),
    )
    if len(new_top) == 1:
        return new_top[0].resolve()
    if len(new_top) > 1:
        raise SystemExit(
            "[hyperflare-export] could not unambiguously determine the exported core "
            "directory (multiple new top-level dirs under /cores): "
            + ", ".join(str(p) for p in new_top)
        )

    # Fallback 2: newly created entries in Ignition's default core cache
    # ($HOME/.cache/flare/cores or XDG_CACHE_HOME/flare/cores).
    new_cache = sorted(
        (p for p in ignition_cache_entries(home_dir) - before_cache if is_cache_candidate(p)),
        key=lambda p: str(p),
    )
    if len(new_cache) == 1:
        return new_cache[0].resolve()
    if len(new_cache) > 1:
        raise SystemExit(
            "[hyperflare-export] could not unambiguously determine the exported core "
            "directory (multiple new entries in the Ignition core cache): "
            + ", ".join(str(p) for p in new_cache)
        )

    raise SystemExit(
        "[hyperflare-export] ignition succeeded but no exported core directory was "
        "found under /cores or the Ignition core cache (output parsing and directory "
        "diff both empty)"
    )


def relocate_core_if_cached(core_path: Path, profile: str, core_key: str, home_dir: Path) -> Path:
    """Move a core that landed in Ignition's work/cache area to a persistent
    top-level directory under /cores. Never deletes an existing core."""
    rp = core_path.resolve()
    cores_real = CORES.resolve()
    try:
        rel = rp.relative_to(cores_real)
    except ValueError:
        raise SystemExit(f"[hyperflare-export] core outside /cores: {rp}")
    if len(rel.parts) == 1 and not rel.parts[0].startswith("."):
        return rp
    if cache_root_for(rp, home_dir) is None and not any(
        part.startswith(".") for part in rel.parts
    ):
        return rp
    safe_profile = re.sub(r"[^A-Za-z0-9_.-]+", "-", profile) or "profile"
    base = f"{safe_profile}-{core_key[:12]}"
    dest = cores_real / base
    if dest.exists():
        base = f"{base}-{_dt.datetime.now(_dt.timezone.utc).strftime('%Y%m%d-%H%M%S')}"
        dest = cores_real / base
        counter = 1
        while dest.exists():
            dest = cores_real / f"{base}-{counter}"
            counter += 1
    try:
        shutil.move(str(rp), str(dest))
    except OSError as exc:
        raise SystemExit(
            f"[hyperflare-export] could not move cached core {rp} to persistent {dest}: {exc}"
        )
    log(f"relocated exported core from {rp} to {dest}")
    return dest.resolve()


def write_manifest(manifest: dict) -> Path:
    MANIFESTS.mkdir(parents=True, exist_ok=True)
    tmp = MANIFESTS / f".{manifest['coreKey']}.json.tmp"
    target = MANIFESTS / f"{manifest['coreKey']}.json"
    tmp.write_text(json.dumps(manifest, indent=2, sort_keys=True) + "\n")
    os.replace(tmp, target)
    return target


def main() -> int:
    profile = os.environ.get("HF_PROFILE", "")
    core_key = os.environ.get("HF_CORE_KEY", "")
    identity_raw = os.environ.get("HF_IDENTITY_JSON", "{}")
    export_args_raw = os.environ.get("HF_EXPORT_ARGS_JSON", "[]")
    home_raw = os.environ.get("HF_HOME_DIR", "")
    export_log = os.environ.get("HF_EXPORT_LOG", "")

    if not profile or not core_key or not home_raw:
        log("missing HF_PROFILE / HF_CORE_KEY / HF_HOME_DIR")
        return 2
    try:
        identity = json.loads(identity_raw)
        export_args = json.loads(export_args_raw)
    except json.JSONDecodeError as exc:
        log(f"invalid JSON in environment: {exc}")
        return 2
    if not isinstance(export_args, list) or not all(isinstance(a, str) for a in export_args):
        log("HF_EXPORT_ARGS_JSON must be a JSON list of strings")
        return 2

    model_dir = stage_model_with_assistant()
    home_dir = Path(home_raw)
    home_dir.mkdir(parents=True, exist_ok=True)

    before_top = top_level_core_dirs(CORES)
    before_cache = ignition_cache_entries(home_dir)
    cmd = ["uv", "run", "--directory", IGNITION_DIR, "ignition", "export", str(model_dir), *export_args]
    log("running: " + " ".join(cmd))
    env = os.environ.copy()
    env["HOME"] = str(home_dir)
    env.setdefault("PYTORCH_CUDA_ALLOC_CONF", "expandable_segments:True")
    # The recipe repo has no lockfile and its Ignition dependency is not
    # pinned; the image already installed ignition from RUNTIME_REVISION.
    # Prevent `uv run` from re-syncing over that pinned install.
    env["UV_NO_SYNC"] = "1"

    log_lines: list[str] = []
    logf = open(export_log, "w") if export_log else None
    try:
        proc = subprocess.Popen(
            cmd,
            cwd=str(home_dir),
            env=env,
            stdout=subprocess.PIPE,
            stderr=subprocess.STDOUT,
            text=True,
            bufsize=1,
        )
        assert proc.stdout is not None
        for line in proc.stdout:
            sys.stdout.write(line)
            sys.stdout.flush()
            log_lines.append(line)
            if logf:
                logf.write(line)
            if len(log_lines) > 20000:
                log_lines = log_lines[-10000:]
        rc = proc.wait()
    finally:
        if logf:
            logf.close()
    output = "".join(log_lines)
    if rc != 0:
        log(f"ignition export failed with exit code {rc}; no manifest written")
        return rc

    core_path = choose_core_path(output, before_top, before_cache, home_dir)
    core_path = relocate_core_if_cached(core_path, profile, core_key, home_dir)
    core_rel = core_path.relative_to(CORES.resolve())
    manifest = {
        "status": "ready",
        "profile": profile,
        "coreKey": core_key,
        "identity": identity,
        "corePath": str(core_path),
        "coreRelative": str(core_rel),
        "homeRelative": str(home_dir.resolve().relative_to(CORES.resolve())),
        "exportedAt": _dt.datetime.now(_dt.timezone.utc).strftime("%Y-%m-%dT%H:%M:%SZ"),
        "exportImage": os.environ.get("HF_EXPORT_IMAGE", ""),
        "exportLog": export_log,
    }
    target = write_manifest(manifest)
    log(f"exported core: {core_path}")
    log(f"manifest written: {target}")
    return 0


if __name__ == "__main__":
    sys.exit(main())
