#!/usr/bin/env python3
# Copyright 2026 Maximilian Huber <oss@maximilian-huber.de>
# SPDX-License-Identifier: MIT
"""Read-only CO2 relay for the ESP32-C6 display.

Polls the local VictoriaMetrics instant-query API for the latest
`air_co2{room=...}` sample per room, caches the values, and serves a
tiny LAN-reachable HTTP interface:

    GET /co2?room=Arbeitszimmer     -> JSON with ppm, level, hint, staleness
    GET /co2.txt?room=Arbeitszimmer -> "<ppm>\\n" (minimal firmware parser)
    GET /air?room=Arbeitszimmer     -> combined JSON: CO2 plus indoor and
                                       outdoor temperature (one request for
                                       the whole display)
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
    """Latest samples: CO2 and indoor temp per room, outdoor weather
    per location. Rooms with no room label are keyed by host."""

    def __init__(self):
        self.lock = threading.Lock()
        # room -> {"ppm": float, "ts": unix seconds of the *sample*}
        self.rooms = {}
        # room -> {"temp_c": float, "ts": ...} (AirCO2NTROL probe)
        self.indoor = {}
        # location -> {"temp_c": ..., "humidity": ..., "ts": ...}
        self.outdoor = {}
        # unix time of the last poll that reached the source at all
        self.last_ok = 0.0

    def update(self, rooms, indoor, outdoor):
        with self.lock:
            self.rooms = rooms
            self.indoor = indoor
            self.outdoor = outdoor
            self.last_ok = time.time()

    def get(self, room):
        with self.lock:
            return self.rooms.get(room)

    def get_indoor(self, room):
        with self.lock:
            return self.indoor.get(room)

    def get_outdoor(self, location):
        with self.lock:
            return self.outdoor.get(location)

    def fresh(self):
        with self.lock:
            return (time.time() - self.last_ok) < STALE_SECONDS


CACHE = Cache()


def vm_query(query):
    """One VictoriaMetrics instant query; returns the result vector."""
    url = VM_URL + "/api/v1/query?" + urllib.parse.urlencode(
        {"query": query}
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
    return payload["data"]["result"]


def poll_once():
    """Query VictoriaMetrics for every series the display needs.

    One instant query per metric, each without a selector so all
    rooms/locations come back at once: air_co2 and air_temp per room,
    outdoor temperature and humidity per location. Separate requests
    (not one big `or` query) so a missing metric degrades to an empty
    dict instead of failing the whole poll.
    Returns (rooms, indoor, outdoor).
    """
    rooms = {}
    for result in vm_query("air_co2"):
        metric = result["metric"]
        room = metric.get("room") or metric.get("host")
        if room is None:
            continue
        # result: [{"metric": {...}, "value": [unix_ts, "980"]}, ...]
        sample_ts, sample_value = result["value"]
        rooms[room] = {"ppm": float(sample_value), "ts": float(sample_ts)}

    indoor = {}
    for result in vm_query("air_temp"):
        metric = result["metric"]
        room = metric.get("room") or metric.get("host")
        if room is None:
            continue
        sample_ts, sample_value = result["value"]
        indoor[room] = {"temp_c": float(sample_value), "ts": float(sample_ts)}

    outdoor = {}
    for result in vm_query(
        "weather_temperature_celsius or weather_humidity_percent"
    ):
        metric = result["metric"]
        location = metric.get("location")
        if location is None:
            continue
        entry = outdoor.setdefault(location, {})
        name = metric["__name__"]
        sample_ts, sample_value = result["value"]
        if name == "weather_temperature_celsius":
            entry["temp_c"] = float(sample_value)
        elif name == "weather_humidity_percent":
            entry["humidity"] = float(sample_value)
        if "ts" not in entry or sample_ts > entry["ts"]:
            entry["ts"] = float(sample_ts)

    return rooms, indoor, outdoor


def poll_loop():
    while True:
        try:
            rooms, indoor, outdoor = poll_once()
            if rooms or indoor or outdoor:
                CACHE.update(rooms, indoor, outdoor)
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
        elif parsed.path == "/air":
            if not room:
                self.error(400, "missing room parameter")
                return
            data = self.sample_json(room)
            if data is None:
                self.error(503, "no data")
                return
            # indoor probe temperature for the same room (may be absent)
            indoor = CACHE.get_indoor(room)
            if indoor is not None:
                age_s = max(0.0, time.time() - indoor["ts"])
                data["indoor_c"] = round(indoor["temp_c"], 1)
                data["indoor_stale"] = age_s > STALE_SECONDS
            else:
                data["indoor_c"] = None
                data["indoor_stale"] = True
            # outdoor weather (first location found; the firmware has
            # no way to choose, and there is only one scrape target)
            locations = sorted(CACHE.outdoor.keys())
            if locations:
                outdoor = CACHE.get_outdoor(locations[0])
                age_s = max(0.0, time.time() - outdoor["ts"])
                data["outdoor_c"] = (
                    round(outdoor["temp_c"], 1)
                    if "temp_c" in outdoor else None
                )
                data["outdoor_humidity"] = (
                    round(outdoor["humidity"])
                    if "humidity" in outdoor else None
                )
                data["outdoor_stale"] = age_s > STALE_SECONDS
            else:
                data["outdoor_c"] = None
                data["outdoor_humidity"] = None
                data["outdoor_stale"] = True
            self.send_body(200, json.dumps(data))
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
