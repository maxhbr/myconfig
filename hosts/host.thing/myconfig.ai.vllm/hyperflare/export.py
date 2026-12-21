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


def snapshot_dirs(root: Path, max_depth: int = 4) -> set[Path]:
    found: set[Path] = set()
    if not root.is_dir():
        return found
    base_depth = len(root.parts)
    for cur, dirs, _files in os.walk(root):
        cur_path = Path(cur)
        if len(cur_path.parts) - base_depth >= max_depth:
            dirs[:] = []
            continue
        for d in dirs:
            found.add(cur_path / d)
    return found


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
    before_cores: set[Path],
    home_dir: Path,
) -> Path:
    cores_real = CORES.resolve()
    model_real = MODEL.resolve()

    def acceptable(p: Path) -> bool:
        try:
            rp = p.resolve()
        except OSError:
            return False
        if rp == cores_real or cores_real not in rp.parents:
            return False
        if rp == model_real or model_real in rp.parents:
            return False
        home_real = home_dir.resolve()
        if rp == home_real or home_real in rp.parents:
            return False
        if any(part in (".work", ".locks", ".cache", ".hf") for part in rp.parts):
            return False
        if not rp.is_dir():
            return False
        if not dir_has_files(rp):
            return False
        return True

    parsed = [p for p in parse_candidate_paths(output) if acceptable(p)]
    if parsed:
        # A core is always a direct child directory of /cores. Ignition may
        # log a nested file/dir (e.g. /cores/core/weights); map every logged
        # path to its top-level /cores/<entry> root so a nested mention can
        # never be recorded as the core itself.
        roots: set[Path] = set()
        for p in parsed:
            rp = p.resolve()
            rel = rp.relative_to(cores_real)
            if not rel.parts:
                continue
            top = cores_real / rel.parts[0]
            if acceptable(top):
                roots.add(top)
            elif len(rel.parts) == 1:
                roots.add(rp)
        if len(roots) == 1:
            return next(iter(roots))
        if len(roots) > 1:
            raise SystemExit(
                "[hyperflare-export] ignition output named multiple possible core "
                "directories: " + ", ".join(str(p) for p in sorted(roots))
            )

    after_cores = snapshot_dirs(CORES)
    new_dirs = sorted(
        (p for p in after_cores - before_cores if acceptable(p)),
        key=lambda p: len(p.parts),
    )
    # Take the SHALLOWEST newly-created directory under /cores (never a
    # nested subdirectory like core/weights). If several sibling roots were
    # created, the export is ambiguous and no manifest is written.
    roots = [
        p for p in new_dirs
        if not any(q != p and q in p.parents for q in new_dirs)
    ]
    if len(roots) == 1:
        return roots[0].resolve()
    if len(roots) > 1:
        raise SystemExit(
            "[hyperflare-export] could not unambiguously determine the exported core "
            "directory (multiple new roots under /cores): "
            + ", ".join(str(p) for p in roots)
        )
    raise SystemExit(
        "[hyperflare-export] ignition succeeded but no exported core directory was "
        "found under /cores (output parsing and directory diff both empty)"
    )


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

    cores_before = snapshot_dirs(CORES)
    cmd = ["uv", "run", "--directory", IGNITION_DIR, "ignition", "export", str(model_dir), *export_args]
    log("running: " + " ".join(cmd))
    env = os.environ.copy()
    env["HOME"] = str(home_dir)
    env.setdefault("PYTORCH_CUDA_ALLOC_CONF", "expandable_segments:True")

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

    core_path = choose_core_path(output, cores_before, home_dir)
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
