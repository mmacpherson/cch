"""Wire and renderer checks for the stdlib Codex footer provider."""

import importlib.util
import json
import os
import subprocess
import tempfile
import time
import unittest
from pathlib import Path
from unittest.mock import patch

SCRIPT = Path("resources/codex-statusline.py").resolve()
spec = importlib.util.spec_from_file_location("provider", SCRIPT)
provider = importlib.util.module_from_spec(spec)
spec.loader.exec_module(provider)


def text(tree):
    if isinstance(tree, str):
        return tree
    return "".join(text(c) for c in tree.get("children", []))


def state(pct=44):
    return {
        "thread": {
            "model": {"display_name": "Example", "reasoning_level": "medium"},
            "usage": {"context": {"used_percentage": 22}},
        },
        "account": {
            "rate_limits": [
                {
                    "limit_id": "codex_model_specific",
                    "primary_limit": {
                        "window_minutes": 300,
                        "used_percent": 99,
                        "resets_at": 2000000000,
                    },
                },
                {
                    "limit_id": "codex",
                    "secondary_limit": {
                        "window_minutes": 300,
                        "used_percent": pct,
                        "resets_at": 2000000000,
                    },
                    "primary_limit": {
                        "window_minutes": 10080,
                        "used_percent": 55,
                        "resets_at": 2000100000,
                    },
                },
            ]
        },
    }


class ProviderTest(unittest.TestCase):
    def test_account_and_window_selection(self):
        p = provider.payload(state())
        self.assertEqual(p["rate_limits"]["five_hour"]["used_percentage"], 44)
        self.assertEqual(p["rate_limits"]["seven_day"]["used_percentage"], 55)
        self.assertEqual(p["context_window"]["used_percentage"], 22)
        self.assertEqual(
            provider.payload(state(12))["rate_limits"]["five_hour"]["used_percentage"],
            12,
        )
        self.assertEqual(
            provider.payload(
                {"account": {"rate_limits": [state()["account"]["rate_limits"][0]]}}
            )["rate_limits"],
            {},
        )

    def test_native_ui_styles(self):
        tree = provider.ui_tree("5h: 44% · \x1b[33m\x1b[3m~80%\x1b[0m · 1h")
        self.assertEqual(text(tree), "5h: 44% · ~80% · 1h")
        self.assertEqual(
            tree["children"][1]["props"], {"color": "yellow", "italic": True}
        )

    def test_tree_matches_codex_0172_text_contract(self):
        # Release contract, not main:
        # codex/rust-v0.172.0/.../create-statusline/references/statusline.d.ts
        allowed_props = {"color", "weight", "italic", "underline"}

        def validate(node):
            if isinstance(node, str):
                return
            self.assertEqual(node["type"], "text")
            self.assertLessEqual(set(node), {"type", "props", "children"})
            self.assertLessEqual(set(node.get("props", {})), allowed_props)
            for child in node["children"]:
                validate(child)

        for line in ["Codex | 7d: 64%", "5h: 44% · \x1b[33m\x1b[3m~80%\x1b[0m"]:
            validate(provider.ui_tree(line))

    def test_shared_renderer_and_stdio_protocol(self):
        with tempfile.TemporaryDirectory() as d:
            curl = Path(d, "curl")
            curl.write_text("""#!/usr/bin/env bash
case "$*" in
  */context-snapshot*) printf bad > "$CCH_TEST_POST_MARKER"; exit 42 ;;
  *agent=codex*) printf '%s' '{"five_hour":{"current_pct":10,"projected_pct":80,"computed_at":1999996400,"secs_left":3600},"seven_day":{"projected_pct":90,"computed_at":1999920000,"secs_left":180000,"local_rate_phr":1.5}}' ;;
  *) exit 43 ;;
esac
""")
            curl.chmod(0o755)
            env = dict(
                os.environ,
                PATH=d + ":" + os.environ["PATH"],
                CCH_TEST_POST_MARKER=str(Path(d, "unexpected-post")),
            )
            with patch.dict(os.environ, env, clear=True):
                tree = provider.render(state())
            line = text(tree)
            self.assertFalse(Path(d, "unexpected-post").exists())
            self.assertIn("Ctx: 22%", line)
            self.assertIn("1.5%/h", line)
            self.assertIn("5h: 44% · ~80% · 1h0m", line)
            self.assertIn("7d: 55% · ~90% · 2d2h", line)
            requests = [
                {"id": 1, "method": "initialize"},
                {"method": "notifications/initialized"},
                {"id": 2, "method": "tools/list"},
                {
                    "id": 3,
                    "method": "resources/read",
                    "params": {
                        "uri": provider.URI,
                        "_meta": {"com.openai/codex-statusline-state": state(12)},
                    },
                },
                {
                    "id": 4,
                    "method": "resources/read",
                    "params": {"uri": "ui://unknown"},
                },
            ]
            run = subprocess.run(
                ["python3", str(SCRIPT)],
                env=env,
                text=True,
                input="\n".join(map(json.dumps, requests)) + "\n",
                capture_output=True,
                timeout=5,
                check=True,
            )
            replies = list(map(json.loads, run.stdout.splitlines()))
            self.assertEqual([r["id"] for r in replies], [1, 2, 3, 4])
            entry = replies[1]["result"]["tools"][0]["_meta"]["openai/ui"][
                "entrypoints"
            ][0]
            self.assertEqual(entry, {"type": "statusline", "resourceUri": provider.URI})
            self.assertIn(
                "5h: 12%", text(json.loads(replies[2]["result"]["contents"][0]["text"]))
            )
            self.assertEqual(replies[3]["error"]["code"], -32602)

    def test_running_worker_loads_replaced_source_without_transport_restart(self):
        with tempfile.TemporaryDirectory() as d:
            script = Path(d, "codex-statusline.py")
            source = SCRIPT.read_text().replace(
                'if method == "ping":\n        return {}',
                'if method == "ping":\n        return {"revision": 1}',
            )
            script.write_text(source)
            with subprocess.Popen(
                ["python3", str(script)],
                stdin=subprocess.PIPE,
                stdout=subprocess.PIPE,
                stderr=subprocess.PIPE,
                text=True,
            ) as process:

                def request(request_id, method="ping", params=None):
                    process.stdin.write(
                        json.dumps(
                            {
                                "id": request_id,
                                "method": method,
                                "params": {} if params is None else params,
                            }
                        )
                        + "\n"
                    )
                    process.stdin.flush()
                    return json.loads(process.stdout.readline())

                try:
                    self.assertEqual(
                        request(1),
                        {"jsonrpc": "2.0", "id": 1, "result": {"revision": 1}},
                    )
                    original_pid = process.pid
                    before = script.stat()
                    updated = source.replace(
                        'return {"revision": 1}', 'return {"revision": 2}'
                    )
                    self.assertEqual(len(updated), len(source))
                    replacement = Path(d, "replacement.py")
                    replacement.write_text(updated)
                    replacement.replace(script)
                    # Do not rely on a new mtime or importlib bytecode caches.
                    os.utime(script, ns=(before.st_atime_ns, before.st_mtime_ns))
                    self.assertEqual(request(2)["result"], {"revision": 2})
                    self.assertEqual(process.pid, original_pid)
                    self.assertIsNone(process.poll())
                    script.write_text("invalid Python update !!")
                    self.assertEqual(request(3)["result"], {"revision": 2})
                    script.unlink()
                    self.assertEqual(request(4)["result"], {"revision": 2})
                    # Syntactically valid updates can fail only on invocation.
                    for request_id, failure in [
                        (5, "missing_revision"),
                        (6, '(_ for _ in ()).throw(RuntimeError("broken"))'),
                        (60, "(_ for _ in ()).throw(SystemExit(9))"),
                        (61, 'getattr(None, "missing_helper")'),
                        (62, '(_ for _ in ()).throw(OSError("broken renderer"))'),
                        (63, '(_ for _ in ()).throw(ValueError("internal bug"))'),
                        (64, '(_ for _ in ()).throw(TypeError("internal bug"))'),
                        (65, '{}["missing_helper"]'),
                    ]:
                        script.write_text(
                            updated.replace(
                                'return {"revision": 2}', "return " + failure
                            )
                        )
                        self.assertEqual(request(request_id)["result"], {"revision": 2})
                    script.write_text(updated + "\nraise SystemExit(7)\n")
                    self.assertEqual(request(7)["result"], {"revision": 2})
                    # A revision may pass ping before failing on another method.
                    broken_later = updated.replace(
                        'if method == "tools/list":\n        return {"tools": [TOOL]}',
                        'if method == "tools/list":\n        raise RuntimeError("broken catalog")',
                    )
                    script.write_text(broken_later)
                    self.assertEqual(request(8)["result"], {"revision": 2})
                    self.assertEqual(
                        request(9, "tools/list")["result"]["tools"][0]["name"],
                        "statusline",
                    )
                    # Legitimate validation errors must retain wire semantics.
                    self.assertEqual(request(10, "unknown")["error"]["code"], -32601)
                    self.assertEqual(
                        request(11, "resources/read", {"uri": "ui://unknown"})["error"][
                            "code"
                        ],
                        -32602,
                    )
                    self.assertEqual(
                        request(110, "tools/call", "invalid params")["error"]["code"],
                        -32602,
                    )
                    for request_id, invalid in enumerate(
                        [
                            [],
                            {"uri": provider.URI, "_meta": []},
                            {
                                "uri": provider.URI,
                                "_meta": {
                                    "com.openai/codex-statusline-state": {"thread": []}
                                },
                            },
                            {
                                "uri": provider.URI,
                                "_meta": {
                                    "com.openai/codex-statusline-state": {
                                        "account": {"rate_limits": "invalid"}
                                    }
                                },
                            },
                        ],
                        start=111,
                    ):
                        self.assertEqual(
                            request(request_id, "resources/read", invalid)["error"][
                                "code"
                            ],
                            -32602,
                        )
                    script.write_text(source)
                    self.assertEqual(request(12)["result"], {"revision": 1})
                    self.assertEqual(process.pid, original_pid)
                    self.assertIsNone(process.poll())
                finally:
                    process.stdin.close()
                    process.wait(timeout=5)
                self.assertEqual(process.returncode, 0)
                diagnostics = process.stderr.read()
                for failure in [
                    "SyntaxError",
                    "NameError",
                    "RuntimeError",
                    "SystemExit",
                    "AttributeError",
                    "OSError",
                    "ValueError",
                    "TypeError",
                    "KeyError",
                ]:
                    self.assertIn(failure, diagnostics)

    def test_refresh_does_not_suppress_keyboard_interrupt(self):
        with tempfile.TemporaryDirectory() as d:
            script = Path(d, "codex-statusline.py")
            script.write_text("raise KeyboardInterrupt()")
            with self.assertRaises(KeyboardInterrupt):
                provider.LiveProvider(script)("ping", {})

    def test_missing_snapshot_and_bounded_slow_renderer(self):
        self.assertEqual(provider.payload({})["model"]["display_name"], "Codex")
        with tempfile.TemporaryDirectory() as d:
            Path(d, "statusline-render.sh").write_text("#!/bin/bash\nsleep 5\n")
            start = time.monotonic()
            with patch.object(
                provider, "__file__", str(Path(d, "codex-statusline.py"))
            ):
                result = provider.render(state())
            self.assertEqual(result, "Example (medium)")
            self.assertLess(time.monotonic() - start, 1.2)


if __name__ == "__main__":
    unittest.main()
