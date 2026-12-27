"""Exercise the installed-style CLI and an interactive stdio MCP session."""

import json
import math
from pathlib import Path
from queue import Queue
import subprocess
import sys
from threading import Thread


ROOT = Path(__file__).resolve().parent.parent
LITTLE_TORUS = {"form": "torus", "strands": 1, "beads": 1}
SCORE = "examples/passage-score.json"
RUNNER = "examples/passage-runner.json"
SEARCH = "examples/passage-search.json"
RETIME_SCORE = "examples/retime-score.json"
RETIME = "examples/retime-paths.json"


def assert_near(actual, expected):
    assert math.isclose(actual, expected, rel_tol=1e-10, abs_tol=1e-10), (actual, expected)


def test_cli(exe):
    def run(*args, payload=None, valid=True):
        response = subprocess.run(
            [exe, *args], input=payload, capture_output=True, cwd=ROOT, timeout=15
        )
        if valid:
            assert response.returncode == 0, response.stderr
            assert response.stderr == b"", response.stderr
            return json.loads(response.stdout)
        assert response.returncode != 0, response.stdout
        assert response.stdout == b"", response.stdout
        return response.stderr.decode("utf-8")

    def as_input(value):
        return json.dumps(value).encode("utf-8")

    petals = run("preset", "bloom")
    assert petals == run("validate", "-", payload=b'{"form":"bloom"}')
    assert run("validate", "examples/staggered-bloom.json")["offsets"] == [[1, 0.35], [3, 0.7]]
    assert "duplicate key" in run("validate", "-", payload=b'{"form":"helix","form":"bloom"}', valid=False)
    assert "only one input" in run("sweep", "-", "-", valid=False)
    assert "strand" in run("delay-bead", SCORE, "1", "0", "0", valid=False)

    strand = run("delay-strand", "-", "0", "0.5", payload=as_input(petals))
    pinned = run("delay-bead", "-", "0", "5", "0.25", payload=as_input(strand))
    assert pinned["offsets"] == [[0, 0.5]]
    assert pinned["pins"] == [[0, 5, 0.25]]
    at_original_time = run("sample", "-", "1", "0", "5", payload=as_input(petals))
    at_new_time = run("sample", "-", "1.75", "0", "5", payload=as_input(pinned))
    for actual, expected in zip(at_new_time["beads"][0]["center"], at_original_time["beads"][0]["center"]):
        assert_near(actual, expected)
    cleared = run("delay-bead", "-", "0", "5", "0", payload=as_input(pinned))
    assert cleared["pins"] == []

    large = {"form": "bloom", "strands": 65536, "beads": 1, "offsets": [[65535, 0.125]]}
    last = run("sample", "-", "1", "65535", "0", payload=as_input(large))["beads"]
    assert len(last) == 1 and last[0]["key"] == [65535, 0]

    placement = run("sample", SCORE, "0.1")["beads"][0]
    trail = run("trail", SCORE, "0", "0", "0", "0.1", "5")
    assert trail["key"] == [0, 0]
    assert trail["radius"] == placement["radius"]
    assert trail["samples"][0]["position"] == [5, 0, 0]
    assert trail["samples"][-1] == {"beat": 0.1, "position": placement["center"], "velocity": placement["velocity"]}
    assert_near(trail["samples"][2]["beat"], 0.05)

    events = run("events", "scale-wake")["events"]
    assert events and {event["action"] for event in events} >= {"born", "released", "ended"}
    assert all(isinstance(event["id"], list) and event["id"] for event in events)
    assert events == sorted(events, key=lambda event: event["beat"])
    assert run("events", "scale-wake", "0.25", "1.75")["events"] == [
        event for event in events if 0.25 <= event["beat"] <= 1.75
    ]

    blocked = run("sweep", SCORE, RUNNER)
    assert blocked["verdict"] == "blocked"
    assert 0 < blocked["witness"]["beat"] < 0.1
    assert blocked["witness"]["key"] == [0, 0]
    assert blocked["lowerBound"] <= blocked["witness"]["gap"] <= blocked["upperBound"] < 0
    configured = run("sweep", SCORE, RUNNER, "-", payload=b'{"maxSplits":0}')
    assert configured["verdict"] == "blocked" and configured["splits"] == 0
    waypoints = json.loads((ROOT / RUNNER).read_text(encoding="utf-8"))["waypoints"]
    for point in waypoints:
        endpoint = run("sweep", SCORE, "-", payload=as_input({"radius": 0.12, "waypoints": [point]}))
        assert endpoint["verdict"] == "clear"
    reversed_runner = as_input({"radius": 0.12, "waypoints": waypoints[::-1]})
    assert "waypoints[1].beat" in run("sweep", SCORE, "-", payload=reversed_runner, valid=False)

    search = run("search", SCORE, SEARCH)
    assert [entry["clearance"]["verdict"] for entry in search["candidates"]] == ["blocked", "clear"]
    assert search["score"]["phase"] == search["best"]["phase"] == 6
    assert run("sweep", "-", RUNNER, payload=as_input(search["score"])) == search["best"]["clearance"]

    bands = run("windows", SCORE, RUNNER, "0", "12", "8")["bands"]
    assert bands[0]["startBeat"] == 0 and bands[-1]["endBeat"] == 12
    assert {band["verdict"] for band in bands} == {"clear", "blocked", "unresolved"}
    assert all(left["endBeat"] == right["startBeat"] for left, right in zip(bands, bands[1:]))
    assert all(band["lowerGap"] > 0 for band in bands if band["verdict"] == "clear")
    assert all(band["upperGap"] <= 0 for band in bands if band["verdict"] == "blocked")

    original = run("validate", RETIME_SCORE)
    retimed = run("retime", RETIME_SCORE, RETIME)
    check_retimed(original, retimed)
    again = run("retime", "-", RETIME, payload=as_input(retimed["plan"]["score"]))
    assert again["status"] == "already-clear" and again["plan"]["changes"] == []
    request = json.loads((ROOT / RETIME).read_text(encoding="utf-8"))
    locked = run("retime", RETIME_SCORE, "-", payload=as_input({**request, "protected": [0, 2]}))
    assert locked["status"] == "impossible" and locked["plan"] is None
    frozen = next(row for row in locked["strands"] if row["strand"] == 0)
    assert not frozen["editable"] and frozen["trials"][0]["clearance"]["verdict"] == "blocked"
    assert "paths" in run("retime", RETIME_SCORE, "-", payload=as_input({**request, "paths": []}), valid=False)


def check_retimed(original, report):
    assert report["status"] == "retimed", report
    assert [path["verdict"] for path in report["baseline"]] == ["blocked", "blocked"]
    assert [path["verdict"] for path in report["verification"]] == ["clear", "clear"]
    assert report["plan"]["changes"] == [
        {"strand": 0, "from": 0.015625, "to": 0.265625},
        {"strand": 1, "from": 0, "to": 0.25},
    ]
    new_score = report["plan"]["score"]
    assert dict(new_score["offsets"])[2] == 0.125
    assert new_score["pins"] == original["pins"]
    assert new_score["phase"] == original.get("phase", 0)


def test_mcp(exe, protocol_version):
    launch = subprocess.Popen(
        [exe, "mcp"], stdin=subprocess.PIPE, stdout=subprocess.PIPE, stderr=subprocess.PIPE, cwd=ROOT
    )
    stdout = Queue()

    def collect():
        for line in launch.stdout:
            stdout.put(line)
        stdout.put(b"")

    reader = Thread(target=collect, daemon=True)
    reader.start()

    def send(message):
        launch.stdin.write(json.dumps(message, ensure_ascii=False).encode("utf-8") + b"\n")
        launch.stdin.flush()

    def receive():
        return json.loads(stdout.get(timeout=15))

    def request(number, method, params=None):
        message = {"jsonrpc": "2.0", "id": number, "method": method}
        if params is not None:
            message["params"] = params
        send(message)
        response = receive()
        assert response["jsonrpc"] == "2.0" and response["id"] == number, response
        return response

    def call(number, name, arguments):
        return request(number, "tools/call", {"name": name, "arguments": arguments})

    try:
        assert request(1, "tools/list")["error"]["code"] == -32000
        initialized = request(2, "initialize", {
            "protocolVersion": protocol_version, "capabilities": {}, "clientInfo": {"name": "smoke", "version": "1"}
        })["result"]
        assert initialized["protocolVersion"] == protocol_version
        assert "tools" in initialized["capabilities"]
        assert initialized["serverInfo"]["name"] == "utsuroi"
        send({"jsonrpc": "2.0", "method": "notifications/initialized"})
        assert request("echo 夏", "ping")["result"] == {}
        tools = request(3, "tools/list")["result"]["tools"]
        named = {tool["name"]: tool for tool in tools}
        assert named["utsuroi_sample"]["inputSchema"]["required"] == ["score", "beat"]
        assert named["utsuroi_search"]["inputSchema"]["required"] == ["score", "runner", "candidates"]
        assert named["utsuroi_retime"]["inputSchema"]["required"] == ["score", "paths", "edits"]
        score_input = named["utsuroi_validate"]["inputSchema"]["properties"]["score"]["properties"]
        assert score_input["strands"]["maximum"] == score_input["offsets"]["maxItems"] == 65536
        assert not any("path" in tool["inputSchema"]["properties"] for tool in tools)
        frame = call(4, "utsuroi_sample", {"score": LITTLE_TORUS, "beat": 0})["result"]
        assert not frame["isError"]
        assert frame["structuredContent"] == json.loads(frame["content"][0]["text"])
        assert frame["structuredContent"]["beads"][0]["center"] == [5, 0, 0]
        assert call(5, "utsuroi_validate", {"path": SCORE})["result"]["isError"]
        assert call(6, "unknown", {})["error"]["code"] == -32602
        options = json.loads((ROOT / SEARCH).read_text(encoding="utf-8"))
        search = call(7, "utsuroi_search", {"score": LITTLE_TORUS, **options})["result"]["structuredContent"]
        assert search["best"]["clearance"]["verdict"] == "clear"
        blocked = call(8, "utsuroi_sweep", {
            "score": LITTLE_TORUS, "runner": options["runner"], "options": {"maxSplits": 0}
        })["result"]["structuredContent"]
        assert blocked["verdict"] == "blocked"
        oversized = call(9, "utsuroi_sample", {"score": {"form": "bloom", "strands": 5, "beads": 1000}, "beat": 0})
        assert oversized["result"]["isError"]
        original = json.loads((ROOT / RETIME_SCORE).read_text(encoding="utf-8"))
        retiming = json.loads((ROOT / RETIME).read_text(encoding="utf-8"))
        solved = call(11, "utsuroi_retime", {"score": original, **retiming})["result"]["structuredContent"]
        check_retimed(original, solved)
        too_much = call(12, "utsuroi_retime", {
            "score": {"form": "bloom", "strands": 65536, "beads": 1},
            "paths": retiming["paths"], "edits": [], "options": {"maxSplits": 10000},
        })["result"]
        assert too_much["isError"] and "work exceeds" in too_much["content"][0]["text"]
        launch.stdin.write(b"x" * (8 * 1024 * 1024 + 1) + b"\n")
        launch.stdin.flush()
        assert receive()["error"]["code"] == -32700
        assert request(10, "ping")["result"] == {}
        launch.stdin.close()
        assert launch.wait(timeout=15) == 0
        assert stdout.get(timeout=15) == b""
        assert launch.stderr.read() == b""
    finally:
        if launch.poll() is None:
            launch.kill()
            launch.wait(timeout=15)
        reader.join(timeout=15)


if __name__ == "__main__":
    if len(sys.argv) != 2:
        sys.exit("Usage: python test/cli_smoke.py /absolute/path/to/utsuroi")
    executable = str(Path(sys.argv[1]).resolve())
    test_cli(executable)
    for version in ("2025-11-25", "2025-06-18"):
        test_mcp(executable, version)
    print("CLI and interactive MCP smoke tests passed.")
