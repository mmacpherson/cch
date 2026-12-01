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
