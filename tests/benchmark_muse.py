#!/usr/bin/env python3
# Copyright 2026 Maximilian Huber <oss@maximilian-huber.de>
# SPDX-License-Identifier: MIT
"""benchmark-muse — benchmark runner for the Muse-Glimmer-1.5-30B-NVFP4
vLLM candidates on the RTX 5090.

This tool is executed manually on the RTX 5090 host (host.thing). It is NOT
run during configuration changes. It selects a Muse Glimmer profile, starts
the vLLM container launcher on an isolated benchmark port with an isolated
container name/cache, measures startup, runs deterministic workloads against
the OpenAI-compatible API, samples nvidia-smi / Prometheus metrics, and writes
structured results (JSON, JSONL, CSV, Markdown summary).

Design constraints:
  * never touches the production container on port 22545 (benchmark default
    port is 22547, benchmark container name is prefixed `benchmark-`);
  * --all must be requested explicitly;
  * a failed candidate is a recorded result, not a silent skip;
  * no invented measurements: unavailable metrics are recorded as null and
    flagged in the record.

Usage:
  benchmark-muse --list
  benchmark-muse --profile baseline
  benchmark-muse --profiles baseline,prefill-4096,prefill-8192
  benchmark-muse --group prefill
  benchmark-muse --group dflash
  benchmark-muse --all
  benchmark-muse --dry-run --profile coding

Environment/arg overrides:
  --launcher PATH    path to the generated Muse launcher binary
                     (default: `vllm-dockerized-Muse-Glimmer-1.5-30B-NVFP4`)
  --port N           isolated benchmark port (default 22547)
  --outdir DIR       result directory (default $HOME/benchmarks/muse-glimmer)
  --suite {quick,standard,extended,agentic}  workload suite
  --timeout N        readiness timeout in seconds (default 900)
  --no-stop          do not stop a pre-existing benchmark container

The runner requires: the generated launcher on PATH, podman, curl, jq
(via the launcher itself), nvidia-smi (optional), and network access to the
benchmark port only.
"""

from __future__ import annotations

import argparse
import concurrent.futures
import datetime as _dt
import json
import os
import re
import shutil
import signal
import socket
import statistics
import subprocess
import sys
import threading
import time
import urllib.error
import urllib.request
from pathlib import Path
from typing import Any

LAUNCHER_DEFAULT = "vllm-dockerized-Muse-Glimmer-1.5-30B-NVFP4"
BENCH_PORT_DEFAULT = 22547
BENCH_CONTAINER_PREFIX = "benchmark-muse-"
PROD_PORTS = (22545, 22546, 22549, 22550)
PROD_CONTAINER_PREFIXES = (
    "vllm-dockerized-",
    "ninfer-dockerized-",
    "sglang-",
    "hyperflare-dockerized-",
)

# Environment variables the launchers treat as overrides on top of the
# selected profile. A benchmark must measure the profile, not inherited
# shell state: e.g. an exported GPU_MEMORY_UTILIZATION=0.92 (left over in
# the operator's session) silently re-broke the fixed museGlimmerBase
# and re-produced the zero-KV-blocks startup failure (bd myconfig-ro2v),
# so candidates run with these scrubbed from their environment.
ENV_OVERRIDES_VLLM = (
    "GPU_MEMORY_UTILIZATION",
    "MAX_MODEL_LEN",
    "MAX_NUM_SEQS",
    "MAX_NUM_BATCHED_TOKENS",
    "KV_CACHE_DTYPE",
    "REASONING_PARSER",
    "COMPILATION_CONFIG",
    "SPECULATIVE_CONFIG",
    "ENABLE_DFLASH",
    "NUM_SPECULATIVE_TOKENS",
    "GENERATION_CONFIG",
    "TOOL_CALL_PARSER",
    "QUANTIZATION",
    "ENABLE_PREFIX_CACHING",
    "LANGUAGE_MODEL_ONLY",
    "ENFORCE_EAGER",
    "TRUST_REMOTE_CODE",
    "DTYPE",
    "DOCKER_IMAGE",
)
ENV_OVERRIDES_HYPERFLARE = (
    "HYPERFLARE_EXTRA_ARGS",
)

# Per-backend configuration. `profile_env` is the variable the launcher uses
# to select a profile; `default_launcher` is the binary used when --launcher
# is not given. Both backends share the --dump-profiles-json /
# --effective-config-json / --dry-run interface.
BACKENDS = {
    "vllm": {
        "default_launcher": "vllm-dockerized-Muse-Glimmer-1.5-30B-NVFP4",
        "profile_env": "VLLM_PROFILE",
        "env_passthrough": ("CACHE_DIR_HOST", "ENABLE_CACHE"),
        "env_overrides": ENV_OVERRIDES_VLLM,
        "description": "vLLM Muse Glimmer candidates",
    },
    "hyperflare": {
        "default_launcher": "hyperflare",
        "profile_env": "HYPERFLARE_PROFILE",
        "env_passthrough": (
            "HYPERFLARE_STORAGE_DIR",
            "HYPERFLARE_FORCE_EXPORT",
            "HYPERFLARE_ALLOW_EXPERIMENTAL",
            "HYPERFLARE_ALLOW_UNVERIFIED_DRAFTER",
            "HYPERFLARE_EXPORT_EXTRA_ARGS_JSON",
            "HYPERFLARE_RUNTIME_EXTRA_ARGS_JSON",
        ),
        "env_overrides": ENV_OVERRIDES_HYPERFLARE,
        "description": "Hyperflare Muse Glimmer candidates",
    },
}


# Workload suites: deterministic prompts built from repeated text so the
# tokenizer/content is stable. Each entry: (name, input_tokens_target,
# max_output_tokens, concurrency, repeats, shared_prefix).
QUICK_SUITE = [
    ("quick-short", 32, 128, 1, 2, False),
    ("quick-4k", 4096, 128, 1, 2, False),
]

STANDARD_SUITE = [
    ("std-512", 512, 128, 1, 2, False),
    ("std-4k", 4096, 512, 1, 2, False),
    ("std-16k", 16384, 512, 1, 1, False),
    ("std-64k", 65536, 128, 1, 1, False),
    ("std-4k-c2", 4096, 512, 2, 1, False),
    ("std-4k-c4", 4096, 512, 4, 1, False),
]

EXTENDED_SUITE = STANDARD_SUITE + [
    ("ext-128k", 120000, 128, 1, 1, False),
    ("ext-256k", 240000, 128, 1, 1, False),
    ("ext-512k", 480000, 128, 1, 1, False),
    ("ext-1m", 900000, 64, 1, 1, False),
]

# Agentic workloads: each tuple is (name, input_tokens, max_output, concurrency,
# repeats, shared_prefix). The cached turns share the same prefix but change
# the user message per turn (variant index below); the uncached turn changes
# the prefix as well.
AGENTIC_SUITE = [
    ("agent-cached-1", 8192, 256, 1, 1, True),
    ("agent-cached-2", 8192, 256, 1, 1, True),
    ("agent-cached-3", 8192, 256, 1, 1, True),
    ("agent-uncached", 8192, 256, 1, 1, False),
]
AGENTIC_VARIANT_OFFSET = {
    "agent-cached-1": 1,
    "agent-cached-2": 2,
    "agent-cached-3": 3,
}

SUITES = {
    "quick": QUICK_SUITE,
    "standard": STANDARD_SUITE,
    "extended": EXTENDED_SUITE,
    "agentic": AGENTIC_SUITE,
}

# Token approximations for deterministic prompt generation. One repeated
# sentence is ~11 words / ~16 tokens; pad by repeated words to approximate
# the requested input token count (confirmed against usage.prompt_tokens in
# the response and recorded).
_WORD = "token "


def now_iso() -> str:
    return _dt.datetime.now(_dt.timezone.utc).strftime("%Y-%m-%dT%H:%M:%SZ")


def run(cmd: list[str], *, check: bool = False, timeout: int | None = None,
        env: dict | None = None) -> subprocess.CompletedProcess:
    return subprocess.run(cmd, capture_output=True, text=True, check=check,
                          timeout=timeout, env=env)


def candidate_env(backend: str = "vllm") -> dict[str, str]:
    """Environment for launcher invocations: the operator's environment
    minus the launcher's profile-override variables, so a candidate is
    measured exactly as its profile defines it (see ENV_OVERRIDES_*)."""
    env = {k: v for k, v in os.environ.items()
           if k not in BACKENDS[backend]["env_overrides"]}
    return env


def launcher_path(explicit: str | None, backend: str = "vllm") -> str:
    if explicit:
        return explicit
    default = BACKENDS[backend]["default_launcher"]
    found = shutil.which(default)
    if not found:
        raise SystemExit(
            f"benchmark-muse: launcher '{default}' not found on PATH; "
            "build/activate host.thing or pass --launcher"
        )
    return found


def load_profiles(launcher: str) -> dict:
    res = run([launcher, "--dump-profiles-json"])
    if res.returncode != 0:
        raise SystemExit(f"benchmark-muse: could not read profiles from {launcher}: {res.stderr.strip()}")
    return json.loads(res.stdout)


def effective_config(launcher: str, profile: str, port: int, container: str,
                     cache_dir: str | None, enable_cache: bool = False,
                     backend: str = "vllm") -> dict:
    env = candidate_env(backend)
    env[BACKENDS[backend]["profile_env"]] = profile
    env["HOST_PORT"] = str(port)
    env["CONTAINER_NAME"] = container
    if cache_dir is not None and backend == "vllm":
        env["CACHE_DIR_HOST"] = cache_dir
    if enable_cache and backend == "vllm":
        env["ENABLE_CACHE"] = "1"
    res = subprocess.run([launcher, "--effective-config-json"], capture_output=True, text=True, env=env)
    if res.returncode != 0:
        raise RuntimeError(f"effective-config failed for {profile}: {res.stderr.strip()}")
    return json.loads(res.stdout)


def port_in_use(port: int) -> bool:
    with socket.socket(socket.AF_INET, socket.SOCK_STREAM) as s:
        s.settimeout(1.0)
        return s.connect_ex(("127.0.0.1", port)) == 0


def container_exists(name: str) -> bool:
    try:
        res = run(["podman", "ps", "-a", "--format", "{{.Names}}"])
        return name in res.stdout.splitlines()
    except FileNotFoundError:
        return False


def running_containers() -> list[str]:
    try:
        res = run(["podman", "ps", "--format", "{{.Names}}"])
        return [n for n in res.stdout.splitlines() if n.strip()]
    except FileNotFoundError:
        return []


def git_revision() -> str | None:
    env_rev = os.environ.get("MYCONFIG_GIT_REV")
    if env_rev:
        return env_rev
    candidates = [Path.cwd(), Path("/home/mhuber/myconfig/myconfig")]
    for cwd in candidates:
        try:
            res = run(["git", "-C", str(cwd), "rev-parse", "HEAD"], timeout=5)
            if res.returncode == 0 and res.stdout.strip():
                return res.stdout.strip()
        except Exception:  # noqa: BLE001
            continue
    return None


def image_digest(container: str, image: str) -> str | None:
    try:
        res = run(["podman", "inspect", "--format", "{{.ImageDigest}}", container], timeout=10)
        if res.returncode == 0 and res.stdout.strip():
            return res.stdout.strip()
    except Exception:  # noqa: BLE001
        pass
    try:
        res = run(["podman", "image", "inspect", "--format", "{{.Digest}}", image], timeout=10)
        if res.returncode == 0 and res.stdout.strip():
            return res.stdout.strip()
    except Exception:  # noqa: BLE001
        pass
    return None


def server_version(base: str) -> dict:
    try:
        with urllib.request.urlopen(f"{base}/version", timeout=3) as resp:
            return {"available": True, **json.loads(resp.read().decode("utf-8", "replace"))}
    except Exception:  # noqa: BLE001
        return {"available": False}


def metric_highlights(metrics: dict) -> dict:
    """Extract metrics whose names mention common vLLM concepts. Names vary
    across vLLM versions; we report only keys actually present (never invent)."""
    out: dict[str, float] = {}
    patterns = ("prefix_cache", "kv_cache", "gpu_cache", "spec_decode", "accept",
                "num_requests", "request_success", "prompt_tokens", "generation_tokens")
    for k, v in metrics.items():
        if any(p in k.lower() for p in patterns):
            out[k] = v
    return out


def log_tail(path: Path, limit: int = 4096) -> str:
    try:
        data = path.read_text(errors="replace")
        return data[-limit:]
    except Exception:  # noqa: BLE001
        return ""


def gpu_info() -> dict:
    info: dict[str, Any] = {"available": False}
    nvidia_smi = shutil.which("nvidia-smi")
    if not nvidia_smi:
        return info
    try:
        res = run([
            nvidia_smi,
            "--query-gpu=name,driver_version,memory.total,memory.used,utilization.gpu,power.draw",
            "--format=csv,noheader,nounits",
        ])
        if res.returncode == 0 and res.stdout.strip():
            parts = [p.strip() for p in res.stdout.strip().splitlines()[0].split(",")]
            info = {
                "available": True,
                "name": parts[0],
                "driver_version": parts[1],
                "memory_total_mib": _to_float(parts[2]),
                "memory_used_mib": _to_float(parts[3]),
                "utilization_gpu_pct": _to_float(parts[4]),
                "power_draw_w": _to_float(parts[5]),
            }
    except Exception as exc:  # noqa: BLE001
        info["error"] = str(exc)
    return info


def _to_float(x: str) -> float | None:
    try:
        return float(x)
    except (TypeError, ValueError):
        return None


def sample_nvidia_smi() -> dict:
    return gpu_info()


class GpuSampler:
    """Background nvidia-smi poller used during workload execution."""

    def __init__(self, interval: float = 1.0):
        self.interval = interval
        self.samples: list[dict] = []
        self._stop = threading.Event()
        self._thread = threading.Thread(target=self._run, daemon=True)

    def start(self) -> "GpuSampler":
        self._thread.start()
        return self

    def _run(self) -> None:
        while not self._stop.is_set():
            info = gpu_info()
            if info.get("available"):
                self.samples.append(info)
            self._stop.wait(self.interval)

    def stop(self) -> dict:
        self._stop.set()
        self._thread.join(timeout=5)
        def _vals(key):
            return [s[key] for s in self.samples if s.get(key) is not None]
        mem = _vals("memory_used_mib")
        util = _vals("utilization_gpu_pct")
        pwr = _vals("power_draw_w")
        return {
            "sample_count": len(self.samples),
            "memory_used_mib_max": max(mem) if mem else None,
            "memory_used_mib_mean": (sum(mem) / len(mem)) if mem else None,
            "utilization_gpu_pct_max": max(util) if util else None,
            "utilization_gpu_pct_mean": (sum(util) / len(util)) if util else None,
            "power_draw_w_max": max(pwr) if pwr else None,
            "power_draw_w_mean": (sum(pwr) / len(pwr)) if pwr else None,
        }


def prometheus_sample(base: str) -> dict:
    try:
        with urllib.request.urlopen(f"{base}/metrics", timeout=2) as resp:
            text = resp.read().decode("utf-8", "replace")
    except Exception:  # noqa: BLE001
        return {"available": False}
    metrics = {}
    for line in text.splitlines():
        if line.startswith("#") or not line.strip():
            continue
        m = re.match(r"([a-zA-Z_:][a-zA-Z0-9_:]*)(?:\{[^}]*\})?\s+([-+eE0-9.]+)", line)
        if m:
            try:
                metrics[m.group(1)] = float(m.group(2))
            except ValueError:
                pass
    return {"available": True, "metrics": metrics}


def wait_ready(base: str, timeout: int, proc) -> tuple[bool, float, str]:
    t0 = time.time()
    deadline = t0 + timeout
    last_err = ""
    while time.time() < deadline:
        if proc is not None and proc.poll() is not None:
            return False, time.time() - t0, f"launcher exited with code {proc.returncode}"
        try:
            req = urllib.request.Request(f"{base}/v1/models", method="GET")
            with urllib.request.urlopen(req, timeout=3) as resp:
                if resp.status == 200:
                    return True, time.time() - t0, ""
        except Exception as exc:  # noqa: BLE001
            last_err = str(exc)
        time.sleep(3)
    return False, time.time() - t0, last_err


def make_prompt(target_tokens: int, shared_prefix: bool, name: str = "", variant: int = 0) -> str:
    """Build a deterministic prompt. Token counts are approximate; the
    server's usage.prompt_tokens is recorded alongside each request."""
    n_words = max(8, target_tokens)
    body = (_WORD * n_words).strip()
    if name.startswith("agent-"):
        # Agentic workload: reusable long system prompt + repeated tool
        # definitions + shared conversation prefix + incrementally changing
        # user message. Variants 0..n share the exact prefix so prefix
        # caching can hit; the uncached workload uses a different prefix.
        shared_prefix_text = (
            "SYSTEM: You are a coding agent operating in a repository.\n"
            "TOOLS:\n"
            "  read_file(path) - read a file\n"
            "  write_file(path, content) - write a file\n"
            "  grep(pattern, path) - search text\n"
            "  run_shell(cmd) - run a command\n"
            "  apply_patch(diff) - apply a patch\n"
            "CONVERSATION PREFIX:\n"
        )
        if shared_prefix and body:
            prefix_pad = body[: int(len(body) * 0.8)]
            tail = body[int(len(body) * 0.8):]
        else:
            prefix_pad = f"[uncached-{variant}] " + body[: int(len(body) * 0.7)]
            tail = body[int(len(body) * 0.7):]
        return (
            shared_prefix_text
            + prefix_pad
            + "\nUSER (incremental): implement a Python function f"
            + str(variant)
            + " that parses JSON; change request " + str(variant) + "\n"
            + tail
            + "\nReply with the code and a short explanation."
        )
    if shared_prefix:
        return (
            "You are a coding agent. Tool definitions:\n"
            "[read_file, write_file, run_shell, search]\n" + body[: max(0, len(body) - 200)] + "\nUser: reply briefly."
        )
    return body + "\nReply briefly."


def stream_request(base: str, model: str, prompt: str, max_tokens: int, timeout: int = 600) -> dict:
    """Perform one streaming chat completion and measure client-side timings.

    Returns a dict with success, timings (client-side), usage, and errors.
    The client-side TTFT/itl are labelled as client approximations.
    """
    payload = {
        "model": model,
        "messages": [{"role": "user", "content": prompt}],
        "max_tokens": max_tokens,
        "temperature": 0,
        "stream": True,
        "stream_options": {"include_usage": True},
    }
    data = json.dumps(payload).encode()
    req = urllib.request.Request(
        f"{base}/v1/chat/completions",
        data=data,
        headers={"Content-Type": "application/json"},
        method="POST",
    )
    t0 = time.perf_counter()
    ttft = None
    token_times: list[float] = []
    completion_tokens = None
    prompt_tokens = None
    finish_reason = None
    error = None
    saw_done = False
    try:
        with urllib.request.urlopen(req, timeout=timeout) as resp:
            if getattr(resp, "status", 200) != 200:
                error = f"HTTP {getattr(resp, 'status', 'unknown')}"
            for raw in resp:
                line = raw.decode("utf-8", "replace").strip()
                if not line:
                    continue
                # Non-SSE JSON error body (some backends return this instead
                # of an SSE error event).
                if line.startswith("{") and not line.startswith("data:"):
                    try:
                        obj = json.loads(line)
                    except json.JSONDecodeError:
                        obj = None
                    if isinstance(obj, dict) and obj.get("error"):
                        error = f"server error: {json.dumps(obj.get('error'))[:500]}"
                        break
                    continue
                if not line.startswith("data:"):
                    continue
                data_str = line[len("data:"):].strip()
                if data_str == "[DONE]":
                    saw_done = True
                    break
                try:
                    chunk = json.loads(data_str)
                except json.JSONDecodeError:
                    continue
                if isinstance(chunk, dict) and chunk.get("error"):
                    error = f"SSE error event: {json.dumps(chunk.get('error'))[:500]}"
                    break
                usage = chunk.get("usage") or {}
                if usage:
                    completion_tokens = usage.get("completion_tokens", completion_tokens)
                    prompt_tokens = usage.get("prompt_tokens", prompt_tokens)
                choices = chunk.get("choices") or []
                if choices:
                    delta = choices[0].get("delta") or {}
                    if choices[0].get("finish_reason"):
                        finish_reason = choices[0].get("finish_reason")
                    if delta.get("content") is not None:
                        now = time.perf_counter()
                        if ttft is None:
                            ttft = now - t0
                        token_times.append(now)
    except Exception as exc:  # noqa: BLE001
        error = str(exc)
    t_end = time.perf_counter()
    total = t_end - t0
    if error is None and not saw_done and finish_reason is None:
        error = "stream ended before [DONE] or finish_reason (truncated/failed response)"
    if error is None and finish_reason is None and completion_tokens in (None, 0):
        # e.g. an SSE response containing only `[DONE]`: no completion and
        # no finish_reason means the request did not produce a response.
        error = "stream completed without finish_reason and without completion tokens"
    if error is None and not token_times and completion_tokens not in (None, 0):
        error = "stream reported completion tokens but yielded no content chunks"
    itls = []
    for a, b in zip(token_times, token_times[1:]):
        itls.append((b - a) * 1000.0)
    # Decode throughput excluding prefill: time from first token to last.
    decode_s = None
    if ttft is not None and token_times:
        decode_s = token_times[-1] - (t0 + ttft)
    # Only server-reported token usage counts; SSE content chunks are not
    # guaranteed to be one token each, so never fabricate a token count from
    # them. Without usage, decode throughput stays unavailable (null).
    decode_tokens = None
    if completion_tokens is not None:
        decode_tokens = max(0, completion_tokens - 1)
    decode_tps = None
    if decode_tokens is not None and decode_tokens > 0 and decode_s is not None and decode_s > 0:
        decode_tps = decode_tokens / decode_s
    return {
        "success": error is None,
        "error": error,
        "client_total_s": total,
        "client_ttft_s": ttft,
        "client_decode_s": decode_s,
        "client_itl_ms_mean": (sum(itls) / len(itls)) if itls else None,
        "client_itl_ms_p95": (sorted(itls)[int(len(itls) * 0.95)] if itls else None),
        "client_output_chunks": len(token_times),
        "prompt_tokens": prompt_tokens,
        "completion_tokens": completion_tokens,
        "finish_reason": finish_reason,
        "saw_done": saw_done,
        "hit_max_tokens": (finish_reason == "length"),
        "client_output_tps": decode_tps,
        "client_marks": "client-side approximation; decode tps excludes prefill (first token to last)",
    }


def start_candidate(launcher: str, profile: str, port: int, container: str,
                    cache_dir: str | None, log_path: Path, enable_cache: bool = False,
                    backend: str = "vllm") -> dict:
    env = candidate_env(backend)
    env[BACKENDS[backend]["profile_env"]] = profile
    env["HOST_PORT"] = str(port)
    env["CONTAINER_NAME"] = container
    env["HOST_BIND_ADDRESS"] = "127.0.0.1"
    if backend == "vllm":
        if cache_dir is not None:
            env["CACHE_DIR_HOST"] = cache_dir
        if enable_cache:
            env["ENABLE_CACHE"] = "1"
    logf = open(log_path, "w")
    t0 = time.perf_counter()
    cmd = [launcher]
    if backend == "hyperflare":
        cmd.append("serve")
    proc = subprocess.Popen(cmd, stdout=logf, stderr=subprocess.STDOUT, env=env)
    return {"proc": proc, "log_file": logf, "t0": t0, "log_path": log_path}


def stop_candidate(ctx: dict, container: str) -> None:
    proc = ctx.get("proc")
    try:
        if proc and proc.poll() is None:
            proc.terminate()
            try:
                proc.wait(timeout=10)
            except subprocess.TimeoutExpired:
                proc.kill()
    finally:
        try:
            ctx["log_file"].close()
        except Exception:  # noqa: BLE001
            pass
        if container_exists(container):
            run(["podman", "stop", container], timeout=60)
            run(["podman", "rm", "-f", container], timeout=60)


def run_candidate(args: argparse.Namespace, launcher: str, profile: str, profiles: dict,
                  results: list[dict], jsonl, outdir: Path) -> dict:
    backend = args.backend
    profile_env = BACKENDS[backend]["profile_env"]
    container = f"{BENCH_CONTAINER_PREFIX}{backend}-{os.getpid()}-{args.port}-{profile.replace('/', '-')}"
    base = f"http://127.0.0.1:{args.port}"
    rec: dict[str, Any] = {
        "timestamp": now_iso(),
        "candidate": profile,
        "backend": backend,
        "status": "pending",
        "error": None,
        "suite": args.suite,
        "benchmark_port": args.port,
        "container_name": container,
        "git_revision": git_revision(),
        "workload_parameters": [
            {"workload": n, "input_tokens_target": it, "max_output_tokens": mt,
             "concurrency": c, "repeats": r, "shared_prefix": sp}
            for (n, it, mt, c, r, sp) in SUITES[args.suite]
        ],
    }
    metadata_fields = ("recipe_revision", "runtime_revision", "drafter", "drafter_mode",
                       "draft_tokens", "speculative_graph_budget", "export_mode",
                       "quantization", "gpu_architecture", "image_tag", "core_key")
    try:
        cfg = effective_config(launcher, profile, args.port, container, args.cache_dir,
                               args.enable_cache, backend)
    except Exception as exc:  # noqa: BLE001
        rec["status"] = "config-error"
        rec["error"] = str(exc)
        return rec
    rec["effective_config"] = cfg
    rec["metadata"] = {k: cfg.get(k) for k in metadata_fields if k in cfg}
    rec["gpu_before"] = gpu_info()

    if args.dry_run:
        rec["status"] = "dry-run"
        dry_env = {
            **candidate_env(backend),
            profile_env: profile,
            "HOST_PORT": str(args.port),
            "CONTAINER_NAME": container,
            "HOST_BIND_ADDRESS": "127.0.0.1",
        }
        if backend == "vllm":
            if args.cache_dir:
                dry_env["CACHE_DIR_HOST"] = args.cache_dir
            if args.enable_cache:
                dry_env["ENABLE_CACHE"] = "1"
        dry_cmd = [launcher, "--dry-run"] if backend == "vllm" else [launcher, "dry-run", profile]
        dry_res = run(dry_cmd, env=dry_env)
        rec["argv_dry_run"] = (dry_res.stdout + dry_res.stderr).splitlines()
        return rec

    # Conflict checks. Never stop a production inference service; record a
    # conflict as the candidate result instead.
    conflicts: list[str] = []
    if port_in_use(args.port):
        conflicts.append(f"benchmark port {args.port} already in use")
    for p in PROD_PORTS:
        if port_in_use(p):
            conflicts.append(f"production port {p} appears in use (a production service may be running)")
    for name in running_containers():
        if name.startswith(BENCH_CONTAINER_PREFIX):
            continue
        if name.startswith(PROD_CONTAINER_PREFIXES):
            conflicts.append(f"production container running: {name}")
    if conflicts:
        rec["status"] = "conflict"
        rec["error"] = "; ".join(conflicts)
        return rec
    if container_exists(container):
        if args.no_stop:
            rec["status"] = "container-exists"
            rec["error"] = f"benchmark container {container} already exists and --no-stop was given"
            return rec
        run(["podman", "stop", container], timeout=60)
        run(["podman", "rm", "-f", container], timeout=60)

    if backend == "hyperflare" and str(cfg.get("core_ready")) != "1":
        rec["status"] = "core-not-exported"
        rec["error"] = (
            "no compatible exported runtime core for this profile; run "
            "'hyperflare export <profile>' first (export time is recorded separately and "
            "is not part of server startup)"
        )
        return rec

    cache_dir = args.cache_dir or cfg.get("cache_dir_host") or None
    if cache_dir:
        rec["cache_preexisting"] = Path(cache_dir).exists() and any(Path(cache_dir).iterdir())
        rec["cache_dir"] = cache_dir
    rec["startup_kind"] = "warm" if (cache_dir and rec.get("cache_preexisting")) else "cold"

    log_path = outdir / f"startup-{profile}-{_dt.datetime.now().strftime('%Y%m%d-%H%M%S')}.log"
    rec["startup_log"] = str(log_path)
    ctx = None
    ctx = start_candidate(launcher, profile, args.port, container, args.cache_dir, log_path,
                          args.enable_cache, backend)
    rec["enable_cache"] = args.enable_cache or (cfg.get("enable_cache") == "1")
    try:
        ready, wait_s, last_err = wait_ready(base, args.timeout, ctx.get("proc"))
        rec["startup_seconds"] = wait_s
        rec["ready"] = ready
        if not ready:
            rec["status"] = "startup-failed"
            rec["error"] = last_err or "readiness timeout"
            rec["startup_log_tail"] = log_tail(log_path)
            return rec
        rec["gpu_after_start"] = sample_nvidia_smi()
        rec["prometheus_after_start"] = prometheus_sample(base)
        rec["server_version"] = server_version(base)
        rec["container_image_digest"] = image_digest(container, cfg["docker_image"])

        # warm-up requests (short, not recorded as measurements)
        for _ in range(2):
            stream_request(base, cfg["served_model_name"], "Warm up. Reply with OK.", 8, timeout=120)

        sampler = GpuSampler(interval=1.0).start()
        workload_results = []
        # Hyperflare enforces shared KV capacity via `--kv-cache-limit`
        # (reported as kv_cache_limit); the context is nominal. Use the
        # enforced capacity when present, else the declared context.
        raw_max_len = cfg.get("kv_cache_limit")
        if raw_max_len in (None, "", "null", "0"):
            raw_max_len = cfg.get("max_model_len")
        if raw_max_len in (None, "", "null", "0"):
            raw_max_len = cfg.get("context")
        max_len = int(raw_max_len) if raw_max_len not in (None, "", "null", "0") else 0
        max_seqs = int(cfg["max_num_seqs"])
        for name, itoks, maxtok, conc, repeats, shared in SUITES[args.suite]:
            # Skip workloads that exceed this candidate's context budget.
            if max_len and itoks + maxtok + 256 > max_len:
                workload_results.append({
                    "workload": name, "skipped": True,
                    "reason": f"input+output ~{itoks + maxtok} exceeds context {max_len}",
                })
                continue
            base_variant = AGENTIC_VARIANT_OFFSET.get(name, 0)
            for rep in range(repeats):
                def one(idx: int, base_variant: int = base_variant, rep: int = rep) -> dict:
                    variant = base_variant + (idx if conc > 1 else rep)
                    prompt = make_prompt(itoks, shared, name=name, variant=variant)
                    res = stream_request(base, cfg["served_model_name"], prompt, maxtok, timeout=args.request_timeout)
                    if res["success"] and res["client_total_s"] > 0 and res["completion_tokens"]:
                        # End-to-end rate (prefill included), kept distinct
                        # from the decode rate computed in stream_request.
                        res["client_e2e_output_tps"] = res["completion_tokens"] / res["client_total_s"]
                    if res["success"] and res["prompt_tokens"] and res["client_ttft_s"]:
                        res["client_prompt_tps"] = res["prompt_tokens"] / res["client_ttft_s"]
                    return res
                if conc <= 1:
                    results = [one(rep)]
                else:
                    with concurrent.futures.ThreadPoolExecutor(max_workers=conc) as pool:
                        results = list(pool.map(one, range(conc)))
                for idx, res in enumerate(results):
                    entry = {"workload": name, "repeat": rep, "concurrency": conc, "request_index": idx, **res}
                    if name.startswith("agent-cached") and not shared:
                        entry["warning"] = "agentic cached workload without shared prefix"
                    if conc > max_seqs:
                        entry["warning"] = f"concurrency {conc} exceeds max_num_seqs {max_seqs}; requests may queue"
                    workload_results.append(entry)
        rec["workloads"] = workload_results
        rec["gpu_during_workload"] = sampler.stop()
        rec["gpu_after_workload"] = sample_nvidia_smi()
        prom = prometheus_sample(base)
        rec["prometheus_after_workload"] = prom
        if prom.get("available"):
            rec["metric_highlights"] = metric_highlights(prom.get("metrics", {}))
        else:
            rec["metric_highlights"] = None
        rec["requests_succeeded"] = sum(1 for w in workload_results if w.get("success"))
        rec["requests_failed"] = sum(1 for w in workload_results if not w.get("success") and not w.get("skipped"))
        rec["requests_skipped"] = sum(1 for w in workload_results if w.get("skipped"))
        rec["status"] = "ok" if any(w.get("success") for w in workload_results) else "all-requests-failed"
        if rec["status"] != "ok":
            rec["error"] = "no successful requests"
        return rec
    except KeyboardInterrupt:
        rec["status"] = "interrupted"
        rec["error"] = "user interruption"
        raise
    except Exception as exc:  # noqa: BLE001
        rec["status"] = "error"
        rec["error"] = str(exc)
        return rec
    finally:
        if ctx is not None:
            if not args.keep_running:
                stop_candidate(ctx, container)
            else:
                rec["kept_running"] = True


def write_summary(outdir: Path, records: list[dict]) -> None:
    md = outdir / "summary.md"
    lines = [
        "# Muse Glimmer benchmark summary",
        "",
        f"Generated: {now_iso()}",
        "",
        "| Candidate | Backend | Startup (s) | TTFT (s) | Prefill tok/s | Decode tok/s (post-TTFT) | E2E tok/s | VRAM (MiB) | Status |",
        "|-----------|---------|-------------|----------|---------------|--------------------------|------------|------------|--------|",
    ]
    for r in records:
        works = [w for w in r.get("workloads", []) if w.get("success")]
        ttfts = [w["client_ttft_s"] for w in works if w.get("client_ttft_s")]
        ptps = [w["client_prompt_tps"] for w in works if w.get("client_prompt_tps")]
        dtps = [w["client_output_tps"] for w in works if w.get("client_output_tps")]
        e2e = [w["client_e2e_output_tps"] for w in works if w.get("client_e2e_output_tps")]
        vram = (r.get("gpu_during_workload") or {}).get("memory_used_mib_max") or (
            (r.get("gpu_after_workload") or {}).get("memory_used_mib")) or (
            (r.get("gpu_after_start") or {}).get("memory_used_mib"))
        lines.append(
            f"| {r.get('candidate')} | {r.get('backend', 'vllm')} | {_fmt(r.get('startup_seconds'))} | "
            f"{_fmt(_median(ttfts))} | {_fmt(_median(ptps))} | {_fmt(_median(dtps))} | {_fmt(_median(e2e))} | "
            f"{_fmt(vram)} | {r.get('status')} |"
        )
    md.write_text("\n".join(lines) + "\n")


def _median(xs):
    return statistics.median(xs) if xs else None


def _fmt(x) -> str:
    if x is None:
        return ""
    if isinstance(x, float):
        return f"{x:.2f}"
    return str(x)


def select_profiles(args: argparse.Namespace, profiles: dict) -> list[str]:
    all_profiles = profiles.get("profiles", {})
    if args.all:
        return sorted(all_profiles.keys())
    selected: list[str] = []
    if args.profile:
        selected.append(args.profile)
    if args.profiles:
        selected.extend([p.strip() for p in args.profiles.split(",") if p.strip()])
    if args.group:
        g = args.group
        for name, p in all_profiles.items():
            if p.get("experimental") and args.backend == "hyperflare" and not args.include_experimental:
                continue
            if p.get("group") == g or g in name or g in (p.get("group") or ""):
                selected.append(name)
        selected = sorted(set(selected))
    if not selected:
        raise SystemExit("benchmark-muse: select --profile/--profiles/--group/--all (or --list)")
    # validate
    unknown = [p for p in selected if p not in all_profiles]
    if unknown:
        raise SystemExit(f"benchmark-muse: unknown profile(s): {', '.join(unknown)}; see --list")
    return selected


def main(argv: list[str] | None = None) -> int:
    ap = argparse.ArgumentParser(description="Benchmark Muse Glimmer inference candidates")
    ap.add_argument("--backend", choices=sorted(BACKENDS.keys()), default=os.environ.get("BENCHMARK_MUSE_BACKEND", "vllm"),
                    help="inference backend to benchmark (vllm or hyperflare)")
    ap.add_argument("--launcher", default=None)
    ap.add_argument("--list", action="store_true")
    ap.add_argument("--profile", default=None)
    ap.add_argument("--profiles", default=None)
    ap.add_argument("--group", default=None)
    ap.add_argument("--all", action="store_true")
    ap.add_argument("--include-experimental", action="store_true",
                    help="include experimental profiles in --group selection (they are always selectable by name)")
    ap.add_argument("--dry-run", action="store_true")
    ap.add_argument("--suite", choices=sorted(SUITES.keys()), default="quick")
    ap.add_argument("--port", type=int, default=BENCH_PORT_DEFAULT)
    ap.add_argument("--outdir", default=os.environ.get("BENCHMARK_MUSE_OUTDIR") or str(Path.home() / "benchmarks" / "muse-glimmer"))
    ap.add_argument("--timeout", type=int, default=900)
    ap.add_argument("--request-timeout", type=int, default=900)
    ap.add_argument("--cache-dir", default=None)
    ap.add_argument("--enable-cache", action="store_true",
                    help="enable persistent compilation caches for the candidates")
    ap.add_argument("--keep-running", action="store_true")
    ap.add_argument("--no-stop", action="store_true")
    args = ap.parse_args(argv)

    if args.port in PROD_PORTS:
        raise SystemExit(f"benchmark-muse: refusing production port {args.port}; use the benchmark port (default {BENCH_PORT_DEFAULT})")

    launcher = launcher_path(args.launcher, args.backend)
    profiles = load_profiles(launcher)
    pmap = profiles.get("profiles", {})

    if args.list:
        print(f"Available {args.backend} Muse Glimmer profiles for {profiles.get('servedModelName', profiles.get('containerName'))}:")
        for name in sorted(pmap):
            p = pmap[name]
            print(f"  {name:28s} [{p.get('group','')}] {p.get('description','')}")
        return 0

    selected = select_profiles(args, profiles)
    if not args.dry_run and not shutil.which("podman"):
        raise SystemExit("benchmark-muse: podman not found on PATH; cannot start containers")
    outdir = Path(args.outdir) / args.backend / _dt.datetime.now().strftime("%Y%m%d-%H%M%S")
    outdir.mkdir(parents=True, exist_ok=True)
    jsonl_path = outdir / "results.jsonl"
    records: list[dict] = []
    print(f"benchmark-muse: {len(selected)} candidate(s), suite={args.suite}, port={args.port}, outdir={outdir}")
    interrupted = False
    with open(jsonl_path, "w") as jsonl:
        for profile in selected:
            print(f"=== {profile} ===")
            try:
                rec = run_candidate(args, launcher, profile, profiles, records, jsonl, outdir)
            except KeyboardInterrupt:
                interrupted = True
                rec = {
                    "timestamp": now_iso(),
                    "candidate": profile,
                    "status": "interrupted",
                    "error": "user interruption",
                    "suite": args.suite,
                }
                records.append(rec)
                jsonl.write(json.dumps(rec) + "\n")
                jsonl.flush()
                print(f"  status=interrupted (stopped cleanly)")
                break
            records.append(rec)
            jsonl.write(json.dumps(rec) + "\n")
            jsonl.flush()
            print(f"  status={rec.get('status')} startup={rec.get('startup_seconds')}")
    (outdir / "results.json").write_text(json.dumps(records, indent=2))
    # CSV comparison
    csv_path = outdir / "comparison.csv"
    with open(csv_path, "w") as f:
        f.write("candidate,backend,status,startup_s,ttft_s,prompt_tps,decode_tps,e2e_tps,vram_mib,error\n")
        for r in records:
            works = [w for w in r.get("workloads", []) if w.get("success")]
            ttfts = [w["client_ttft_s"] for w in works if w.get("client_ttft_s")]
            ptps = [w["client_prompt_tps"] for w in works if w.get("client_prompt_tps")]
            dtps = [w["client_output_tps"] for w in works if w.get("client_output_tps")]
            e2e = [w["client_e2e_output_tps"] for w in works if w.get("client_e2e_output_tps")]
            vram = (r.get("gpu_during_workload") or {}).get("memory_used_mib_max") or (
                (r.get("gpu_after_workload") or {}).get("memory_used_mib"))
            f.write(f"{r.get('candidate')},{r.get('backend', 'vllm')},{r.get('status')},{_fmt(r.get('startup_seconds'))},{_fmt(_median(ttfts))},{_fmt(_median(ptps))},{_fmt(_median(dtps))},{_fmt(_median(e2e))},{_fmt(vram)},\"{str(r.get('error') or '').replace(chr(34), chr(39))}\"\n")
    write_summary(outdir, records)
    print(f"Results: {outdir}")
    return 130 if interrupted else 0


if __name__ == "__main__":
    signal.signal(signal.SIGINT, signal.default_int_handler)
    sys.exit(main())
