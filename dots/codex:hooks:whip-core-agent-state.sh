#!/bin/sh
# Reports the current Codex conversation to Whip through Herdr Core labels.

set -eu

[ "${1:-}" = "session" ] || exit 0
[ -n "${HC_TERMINAL_ID:-}" ] || exit 0
[ -n "${HC_TERMINAL_SOCKET:-}" ] || exit 0
command -v python3 >/dev/null 2>&1 || exit 0

input_file=$(mktemp "${TMPDIR:-/tmp}/whip-core-codex-hook.XXXXXX") || exit 0
trap 'rm -f "$input_file"' EXIT HUP INT TERM
cat >"$input_file" 2>/dev/null || true

WHIP_HOOK_INPUT_FILE="$input_file" python3 - <<'PY'
import json
import os
import socket
import sys

terminal = os.environ.get("HC_TERMINAL_ID", "")
socket_path = os.environ.get("HC_TERMINAL_SOCKET", "")
input_path = os.environ.get("WHIP_HOOK_INPUT_FILE", "")
if not terminal or not socket_path or not input_path:
    raise SystemExit(0)

try:
    with open(input_path, encoding="utf-8") as handle:
        payload = json.load(handle)
except Exception:
    raise SystemExit(0)

event = str(payload.get("hook_event_name") or "")
session_id = payload.get("session_id")
transcript_path = payload.get("transcript_path")
if event and event != "SessionStart":
    raise SystemExit(0)
if not isinstance(session_id, str) or not session_id.strip():
    raise SystemExit(0)
if not isinstance(transcript_path, str) or not transcript_path.strip():
    raise SystemExit(0)
def call(method, params, request_id):
    client = socket.socket(socket.AF_UNIX, socket.SOCK_STREAM)
    client.settimeout(1.0)
    try:
        client.connect(socket_path)
        stream = client.makefile("rwb", buffering=0)
        hello = {"jsonrpc": "2.0", "id": "hello", "method": "hello",
                 "params": {"generation": 1}}
        stream.write((json.dumps(hello) + "\n").encode())
        response = json.loads(stream.readline())
        if response.get("error") or response.get("result", {}).get("generation") != 1:
            return None
        request = {"jsonrpc": "2.0", "id": request_id, "method": method, "params": params}
        stream.write((json.dumps(request) + "\n").encode())
        response = json.loads(stream.readline())
        if response.get("id") != request_id or response.get("error"):
            return None
        return response.get("result")
    finally:
        client.close()

record = call("terminal.get", {"terminal": terminal}, "get")
if not isinstance(record, dict):
    raise SystemExit(0)
foreground = record.get("foreground")
if not isinstance(foreground, dict):
    raise SystemExit(0)
foreground_pid = foreground.get("pid")
if not isinstance(foreground_pid, int) or foreground_pid <= 1:
    raise SystemExit(0)

child = os.getpid()
owned = False
for _ in range(64):
    try:
        with open(f"/proc/{child}/stat", encoding="ascii") as handle:
            fields = handle.read().rsplit(")", 1)[1].split()
        parent = int(fields[1])
    except Exception:
        break
    if parent == foreground_pid:
        owned = True
        break
    if parent <= 1 or parent == child:
        break
    child = parent
if not owned:
    raise SystemExit(0)

labels = {
    "whip.transcript.agent": "codex",
    "whip.transcript.kind": "id",
    "whip.transcript.value": session_id,
    "whip.transcript.pid": str(foreground_pid),
}
call("terminal.label", {"terminal": terminal, "labels": labels}, "label")
PY
