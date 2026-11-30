#!/usr/bin/env python3
# Copyright 2026 Maximilian Huber <oss@maximilian-huber.de>
# SPDX-License-Identifier: MIT
"""Read-only CO2 relay for the ESP32-C6 display.

Polls the local VictoriaMetrics instant-query API for the latest
`air_co2{room=...}` sample per room, caches the values, and serves a
tiny LAN-reachable HTTP interface:

    GET /co2?room=Arbeitszimmer     -> JSON with ppm, level, hint, staleness
    GET /co2.txt?room=Arbeitszimmer -> "<ppm>\\n" (minimal firmware parser)
    GET /rooms                      -> JSON list of known rooms
    GET /healthz                    -> 200 while the last successful poll is
                                       recent, 503 otherwise

Configuration comes from environment variables (so the script contains no
Nix interpolations), matching the llama-server exporter pattern:

    CO2_RELAY_BIND          listen address, default "0.0.0.0"
    CO2_RELAY_PORT          listen port (required)
    CO2_RELAY_VM_URL        VictoriaMetrics base URL (required)
    CO2_RELAY_VM_USER       basic-auth username (required)
    CO2_RELAY_VM_PASSWORD   basic-auth password (required; systemd
                            materialises the password file into the unit's
                            credentials dir, which the wrapper exports)
    CO2_RELAY_POLL_SECONDS  poll interval, default 20
    CO2_RELAY_STALE_SECONDS cache age above which data counts as stale,
                            default 120

On source failure the last cached value is served with "stale": true
(rooms that never yielded a value answer 503); /healthz reports 503 once
no poll has succeeded within the staleness window.
"""

import base64
import json
import os
import threading
import time
import urllib.error
import urllib.parse
import urllib.request
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer

BIND = os.environ.get("CO2_RELAY_BIND", "0.0.0.0")
PORT = int(os.environ["CO2_RELAY_PORT"])
VM_URL = os.environ["CO2_RELAY_VM_URL"].rstrip("/")
VM_USER = os.environ["CO2_RELAY_VM_USER"]
VM_PASSWORD = os.environ["CO2_RELAY_VM_PASSWORD"]
POLL_SECONDS = float(os.environ.get("CO2_RELAY_POLL_SECONDS", "20"))
STALE_SECONDS = float(os.environ.get("CO2_RELAY_STALE_SECONDS", "120"))

# ppm thresholds -> (level, hint); see TODO_implement_grafana_relay.md
LEVELS = [
    (800, "good", ""),
    (1000, "fair", ""),
    (1400, "poor", "LÜFTEN"),
]


def classify(ppm):
    for threshold, level, hint in LEVELS:
        if ppm < threshold:
            return level, hint
    return "bad", "FENSTER AUF"


class Cache:
    """Latest sample per room; rooms with no room label are keyed by host."""

    def __init__(self):
        self.lock = threading.Lock()
        # room -> {"ppm": float, "ts": unix seconds of the *sample*}
        self.rooms = {}
        # unix time of the last poll that reached the source at all
        self.last_ok = 0.0

    def update(self, rooms):
        with self.lock:
            self.rooms = rooms
            self.last_ok = time.time()

    def get(self, room):
        with self.lock:
            return self.rooms.get(room)

    def fresh(self):
        with self.lock:
            return (time.time() - self.last_ok) < STALE_SECONDS


CACHE = Cache()


def poll_once():
    """Query VictoriaMetrics for every air_co2 series; return room -> sample.

    An instant query without a room selector returns all rooms at once, so
    /rooms and /co2 share a single request per poll cycle.
    """
    url = VM_URL + "/api/v1/query?" + urllib.parse.urlencode(
        {"query": "air_co2"}
    )
    request = urllib.request.Request(url)
    # Basic-auth header built explicitly (not embedded in the URL) so the
    # password can never leak into a log line or an exception repr.
    token = base64.b64encode(f"{VM_USER}:{VM_PASSWORD}".encode()).decode()
    request.add_header("Authorization", "Basic " + token)
    with urllib.request.urlopen(request, timeout=10) as response:
        payload = json.load(response)
    if payload.get("status") != "success":
        raise ValueError(f"unexpected VM status: {payload.get('status')!r}")
    rooms = {}
    for result in payload["data"]["result"]:
        metric = result["metric"]
        room = metric.get("room") or metric.get("host")
        if room is None:
            continue
        # result: [{"metric": {...}, "value": [unix_ts, "980"]}, ...]
        sample_ts, sample_value = result["value"]
        rooms[room] = {"ppm": float(sample_value), "ts": float(sample_ts)}
    return rooms


def poll_loop():
    while True:
        try:
            rooms = poll_once()
            if rooms:
                CACHE.update(rooms)
        except Exception as exc:  # serve stale data, never crash the relay
            print(f"co2-relay: poll failed: {exc}", flush=True)
        time.sleep(POLL_SECONDS)


class Handler(BaseHTTPRequestHandler):
    server_version = "co2-relay/1"

    def send_body(self, code, body, content_type="application/json"):
        data = body.encode("utf-8")
        self.send_response(code)
        self.send_header("Content-Type", content_type)
        self.send_header("Content-Length", str(len(data)))
        self.send_header("Cache-Control", "no-store")
        self.end_headers()
        self.wfile.write(data)

    def error(self, code, message):
        self.send_body(code, json.dumps({"error": message}))

    def sample_json(self, room):
        cached = CACHE.get(room)
        if cached is None:
            return None
        age_s = max(0.0, time.time() - cached["ts"])
        level, hint = classify(cached["ppm"])
        return {
            "room": room,
            "ppm": int(cached["ppm"]),
            "level": level,
            "hint": hint,
            "ts": time.strftime(
                "%Y-%m-%dT%H:%M:%SZ", time.gmtime(cached["ts"])
            ),
            "age_s": int(age_s),
            "stale": age_s > STALE_SECONDS,
        }

    def do_GET(self):
        parsed = urllib.parse.urlparse(self.path)
        query = urllib.parse.parse_qs(parsed.query)
        room = (query.get("room") or [None])[0]

        if parsed.path == "/rooms":
            self.send_body(200, json.dumps(sorted(CACHE.rooms.keys())))
        elif parsed.path == "/healthz":
            if CACHE.fresh():
                self.send_body(200, '{"status":"ok"}')
            else:
                self.send_body(503, '{"status":"stale"}')
        elif parsed.path in ("/co2", "/co2.txt"):
            if not room:
                self.error(400, "missing room parameter")
                return
            data = self.sample_json(room)
            if data is None:
                self.error(503, "no data")
                return
            if parsed.path == "/co2.txt":
                self.send_body(
                    200, f"{data['ppm']}\n", content_type="text/plain"
                )
            else:
                self.send_body(200, json.dumps(data))
        else:
            self.error(404, "not found")

    def log_message(self, fmt, *args):
        # One line per request is plenty; BaseHTTPRequestHandler's default
        # wants to log the client address, which is not interesting here.
        print(f"co2-relay: {self.command} {self.path}", flush=True)


def main():
    threading.Thread(target=poll_loop, daemon=True).start()
    server = ThreadingHTTPServer((BIND, PORT), Handler)
    print(f"co2-relay: listening on {BIND}:{PORT}", flush=True)
    server.serve_forever()


if __name__ == "__main__":
    main()
