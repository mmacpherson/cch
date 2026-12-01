"""Codex MCP footer bridge to CCH's shared status-line renderer (stdlib only)."""

import hashlib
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


class ProtocolError(ValueError):
    """Explicit validation error, recognizable across freshly loaded modules."""

    def __init__(self, message, code=-32602):
        super().__init__(message)
        self.cch_protocol_code = code


def protocol_code(error):
    code = getattr(error, "cch_protocol_code", None)
    return code if code in (-32601, -32602) else None


def object_or_empty(value):
    if value is None:
        return {}
    if not isinstance(value, dict):
        raise ProtocolError("Expected an object")
    return value


def validate_state(state):
    state = object_or_empty(state)
    thread = object_or_empty(state.get("thread"))
    model = object_or_empty(thread.get("model"))
    for key in (
        "display_name",
        "id",
        "reasoning_level",
        "service_tier_display_name",
        "service_tier",
    ):
        if model.get(key) is not None and not isinstance(model[key], str):
            raise ProtocolError("Expected model text")
    usage = object_or_empty(thread.get("usage"))
    object_or_empty(usage.get("context"))
    object_or_empty(thread.get("workspace"))
    account = object_or_empty(state.get("account"))
    limits = account.get("rate_limits")
    if limits is not None:
        if not isinstance(limits, list):
            raise ProtocolError("Expected rate limit array")
        for limit in limits:
            if not isinstance(limit, dict):
                raise ProtocolError("Expected rate limit object")
            limit = object_or_empty(limit)
            for key in ("primary_limit", "secondary_limit"):
                window = object_or_empty(limit.get(key))
                minutes = window.get("window_minutes")
                if minutes is not None and not isinstance(minutes, (int, float)):
                    raise ProtocolError("Expected numeric window length")
    return state


def respond(method, params):
    params = object_or_empty(params)
    if method == "initialize":
        return {
            "protocolVersion": "2025-06-18",
            "capabilities": {"tools": {}, "resources": {}},
            "serverInfo": {"name": "cch-statusline", "version": "1.1.0"},
        }
    if method == "ping":
        return {}
    if method == "tools/list":
        return {"tools": [TOOL]}
    if method == "tools/call":
        if params.get("name") != "statusline":
            raise ProtocolError("Unknown tool")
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
            raise ProtocolError("Unknown resource")
        state = validate_state(
            object_or_empty(params.get("_meta")).get(
                "com.openai/codex-statusline-state"
            )
        )
        return {
            "contents": [
                {
                    "uri": URI,
                    "mimeType": "application/json",
                    "text": json.dumps(render(state), ensure_ascii=False),
                }
            ]
        }
    raise ProtocolError("Method not found", -32601)


class LiveProvider:
    """Refresh implementation between requests without replacing Codex's transport.

    Codex retains stdio workers for existing threads. Read source bytes instead
    of import caches (mtime/size can be unchanged), and only publish a complete,
    successfully loaded revision. The MCP wire loop remains stable for the life
    of this worker; provider/UI behavior comes from the installed revision.
    """

    def __init__(self, path):
        self.path = Path(path)
        self.digest = None
        self.respond = respond
        self.previous = respond

    def __call__(self, method, params):
        candidate, digest = self.respond, self.digest
        try:
            source = self.path.read_bytes()
            digest = hashlib.sha256(source).digest()
            if digest != self.digest:
                namespace = {
                    "__file__": str(self.path),
                    "__name__": "cch_statusline_live",
                }
                exec(compile(source, str(self.path), "exec"), namespace)  # noqa: S102 - Reload owner-installed source, never request data.
                candidate = namespace["respond"]
                if not callable(candidate):
                    raise TypeError("provider respond must be callable")
        except (Exception, SystemExit) as error:  # noqa: BLE001 - Isolate a failed optional implementation update.
            # A failed/removed update must not strand the footer polling loop.
            # Never emit diagnostics on the JSON-RPC stdout channel.
            print(
                "CCH footer update unavailable: " + type(error).__name__,
                file=sys.stderr,
            )
            candidate, digest = self.respond, self.digest

        # All provider methods are read-only, so a failed update can safely be
        # retried against the retained implementation. Validate by invocation
        # before promotion; keep the preceding revision for failures discovered
        # only after another method (for example ping) succeeded.
        attempted = []
        for handler in (candidate, self.respond, self.previous, respond):
            if any(handler is previous for previous in attempted):
                continue
            attempted.append(handler)
            try:
                result = handler(method, params)
            except (Exception, SystemExit) as error:
                # Built-in exception types can also be implementation bugs.
                # Only deliberately marked validation errors cross the wire.
                if protocol_code(error) is not None:
                    raise
                print(
                    "CCH footer update unavailable: " + type(error).__name__,
                    file=sys.stderr,
                )
                continue
            if handler is candidate and candidate is not self.respond:
                self.previous, self.respond = self.respond, candidate
                self.digest = digest
            elif handler is not self.respond:
                self.respond, self.digest = handler, None
            return result
        raise RuntimeError("No working CCH footer implementation")


def main():
    live = LiveProvider(__file__)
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
                reply["result"] = live(request["method"], request.get("params", {}))
        except json.JSONDecodeError:
            reply["error"] = {"code": -32700, "message": "Parse error"}
        except Exception as error:  # noqa: BLE001 - JSON-RPC fault boundary preserves the transport.
            code = protocol_code(error) or -32603
            message = {
                -32601: "Method not found",
                -32602: "Invalid parameters",
                -32603: "Footer implementation unavailable",
            }[code]
            reply["error"] = {"code": code, "message": message}
        print(json.dumps(reply, ensure_ascii=False), flush=True)


if __name__ == "__main__":
    main()
