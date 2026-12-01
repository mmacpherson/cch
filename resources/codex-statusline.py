"""Codex MCP footer bridge to CCH's shared status-line renderer (stdlib only)."""

import json
import os
import re
import signal
import subprocess
import sys
from pathlib import Path

URI = "ui://cch/statusline"
TOOL = {
    "name": "statusline",
    "title": "CCH usage",
    "description": "Display CCH's shared usage summary in the Codex footer.",
    "inputSchema": {"type": "object", "properties": {}, "additionalProperties": False},
    "annotations": {"readOnlyHint": True},
    "_meta": {
        "openai/ui": {"entrypoints": [{"type": "statusline", "resourceUri": URI}]}
    },
}
ANSI = re.compile(r"\x1b\[([0-9;]*)m")


def payload(state):
    """Translate the displayed thread; never mix model-specific account meters."""
    thread = state.get("thread") or {}
    model = thread.get("model") or {}
    limits = {}
    account = (state.get("account") or {}).get("rate_limits") or []
    quota = next((q for q in account if q.get("limit_id") == "codex"), None)
    if quota is None:
        quota = next((q for q in account if q.get("limit_id") is None), {})
    for window in [quota.get("primary_limit"), quota.get("secondary_limit")]:
        if not window:
            continue
        key = {300: "five_hour", 10080: "seven_day"}.get(window.get("window_minutes"))
        if key and isinstance(window.get("used_percent"), (int, float)):
            limits[key] = {
                "used_percentage": window["used_percent"],
                "resets_at": window.get("resets_at"),
            }
    name = model.get("display_name") or model.get("id") or "Codex"
    if model.get("reasoning_level"):
        name += " (" + model["reasoning_level"] + ")"
    return {
        "model": {"display_name": name},
        "context_window": (thread.get("usage") or {}).get("context") or {},
        "cwd": (thread.get("workspace") or {}).get("cwd"),
        "rate_limits": limits,
        "output_style": {
            "name": model.get("service_tier_display_name")
            or (
                model.get("service_tier")
                if model.get("service_tier") not in (None, "default", "standard")
                else "default"
            )
        },
    }


def ui_tree(line):
    """Map the renderer's ANSI styling to Codex's native UI tree."""
    children, props, end = [], {}, 0
    for match in ANSI.finditer(line):
        if match.start() > end:
            children.append(
                {
                    "type": "text",
                    "props": dict(props),
                    "children": [line[end : match.start()]],
                }
            )
        codes = match.group(1).split(";")
        if "0" in codes or codes == [""]:
            props = {}
        if "3" in codes:
            props["italic"] = True
        if "1" in codes:
            props["weight"] = "bold"
        if "31" in codes:
            props["color"] = "red"
        elif match.group(1) == "38;5;208":
            props["color"] = "#ff8700"
        elif "33" in codes:
            props["color"] = "yellow"
        end = match.end()
    if end < len(line):
        children.append(
            {"type": "text", "props": dict(props), "children": [line[end:]]}
        )
    # Keep this tree within the installed 0.172 contract. Newer upstream
    # TextProps (for example preserveWhitespace) fail strict TUI parsing.
    return {"type": "text", "children": children}


def render(state):
    data = payload(state)
    env = dict(os.environ, CCH_STATUSLINE_FORECAST_TIMEOUT="0.2")
    process = subprocess.Popen(
        ["bash", str(Path(__file__).with_name("statusline-render.sh")), "codex"],
        stdin=subprocess.PIPE,
        stdout=subprocess.PIPE,
        stderr=subprocess.DEVNULL,
        text=True,
        env=env,
        start_new_session=True,
    )
    try:
        output, _ = process.communicate(json.dumps(data), timeout=0.7)
        if process.returncode == 0 and output.strip():
            return ui_tree(output.strip())
    except subprocess.TimeoutExpired:
        try:
            os.killpg(process.pid, signal.SIGKILL)
        except ProcessLookupError:
            pass
        process.communicate()
    # The MCP read must finish within Codex's one-second deadline. A slow
    # dispatcher or filesystem never stops the provider's polling loop.
    return data["model"]["display_name"]


def respond(method, params):
    if method == "initialize":
        return {
            "protocolVersion": "2025-06-18",
            "capabilities": {"tools": {}, "resources": {}},
            "serverInfo": {"name": "cch-statusline", "version": "1.0.1"},
        }
    if method == "ping":
        return {}
    if method == "tools/list":
        return {"tools": [TOOL]}
    if method == "tools/call":
        if params.get("name") != "statusline":
            raise ValueError("Unknown tool")
        return {
            "content": [{"type": "text", "text": "CCH status line resource: " + URI}]
        }
    if method == "resources/list":
        return {
            "resources": [
                {"uri": URI, "name": "CCH usage", "mimeType": "application/json"}
            ]
        }
    if method == "resources/templates/list":
        return {"resourceTemplates": []}
    if method == "resources/read":
        if params.get("uri") != URI:
            raise ValueError("Unknown resource")
        state = (params.get("_meta") or {}).get(
            "com.openai/codex-statusline-state"
        ) or {}
        return {
            "contents": [
                {
                    "uri": URI,
                    "mimeType": "application/json",
                    "text": json.dumps(render(state), ensure_ascii=False),
                }
            ]
        }
    raise KeyError(method)


def main():
    for line in sys.stdin:
        reply = {"jsonrpc": "2.0", "id": None}
        try:
            request = json.loads(line)
            if not isinstance(request, dict) or not isinstance(
                request.get("method"), str
            ):
                reply["error"] = {"code": -32600, "message": "Invalid request"}
            elif "id" not in request:
                continue
            else:
                reply["id"] = request["id"]
                reply["result"] = respond(
                    request["method"], request.get("params") or {}
                )
        except json.JSONDecodeError:
            reply["error"] = {"code": -32700, "message": "Parse error"}
        except KeyError:
            reply["error"] = {"code": -32601, "message": "Method not found"}
        except (TypeError, ValueError, AttributeError, OSError):
            reply["error"] = {"code": -32602, "message": "Invalid parameters"}
        print(json.dumps(reply, ensure_ascii=False), flush=True)


if __name__ == "__main__":
    main()
