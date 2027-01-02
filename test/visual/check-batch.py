#!/usr/bin/env python3
"""Exercise the real batch launcher against a local, deterministic stream."""

# SPDX-License-Identifier: AGPL-3.0-or-later

import json
import os
import subprocess
import tempfile
import threading
import unittest
from http.server import BaseHTTPRequestHandler, HTTPServer
from pathlib import Path


class Stream(BaseHTTPRequestHandler):
    """Serve one deterministic completion without a real provider or key."""

    def do_POST(self):
        """Record the requested route and model, then stream a reply with usage."""
        body = json.loads(self.rfile.read(int(self.headers["Content-Length"])))
        self.server.requests.append((self.path, body["model"]))
        self.send_response(200)
        self.send_header("Content-Type", "text/event-stream")
        self.end_headers()
        self.wfile.write(
            b'data: {"choices":[{"delta":{"content":"fixture reply"},"finish_reason":"stop"}],'
            b'"usage":{"prompt_tokens":12,"completion_tokens":2}}\n\ndata: [DONE]\n\n'
        )


class BatchCLI(unittest.TestCase):
    """Run the actual launcher with only the test dependencies in its environment."""

    def setUp(self):
        """Give each test a temporary profile with no external kernel or secrets."""
        scratch = tempfile.TemporaryDirectory()
        self.addCleanup(scratch.cleanup)
        self.home = Path(scratch.name)
        keep = ("PATH", "EMACS", "UI_LISP", "AUTH_LISP", "KERNEL_LISP", "LISPM_ACP",
                "LISPM_PACKAGE_USER_DIR")
        self.env = {k: os.environ[k] for k in keep if k in os.environ}
        self.env.update(HOME=scratch.name, TMPDIR=scratch.name, LANG="C.UTF-8",
                        LISPM_KERNEL_PROGRAM=str(self.home / "no-kernel"))

    def cli(self, *args, status=0):
        """Invoke the CLI without stdin and check its exit status before parsing."""
        result = subprocess.run(["bin/lispm-batch", *args], env=self.env, timeout=30,
                                stdin=subprocess.DEVNULL, capture_output=True, text=True)
        self.assertEqual(result.returncode, status, result.stderr)
        return result

    def test_usage(self):
        """Verify help and distinguish absent input from an unsupported option."""
        self.assertIn("Usage: lispm-batch", self.cli("--help").stdout)
        self.assertIn("No prompt given", self.cli(status=1).stderr)
        self.assertIn("Unknown option: --invalid", self.cli("--invalid", status=1).stderr)

    def test_json_turn(self):
        """Check one local request against stdout, saved results and telemetry."""
        root, output = self.home / "project", self.home / "output"
        root.mkdir()
        with HTTPServer(("127.0.0.1", 0), Stream) as server:
            server.requests = []
            threading.Thread(target=server.serve_forever, daemon=True).start()
            try:
                reply = self.cli("--json", "--cwd", root, "--output-dir", output,
                                 "--url", f"http://127.0.0.1:{server.server_port}/v1",
                                 "--api", "openai", "--model", "fixture", "--timeout", "10",
                                 "--prompt", "CLI smoke check")
            finally:
                server.shutdown()
        self.assertEqual(server.requests, [("/v1/chat/completions", "fixture")])
        result = json.loads(reply.stdout)
        self.assertEqual(result, json.loads((output / "result.json").read_text()))
        self.assertEqual(result["status"], "completed")
        self.assertEqual(result["reply"], "fixture reply")
        self.assertEqual(result["calls"], 1)
        self.assertEqual(json.loads((output / "lispm-usage.json").read_text())["input_tokens"], 12)
        self.assertEqual(json.loads((output / "lispm-calls.jsonl").read_text())["output_tokens"], 2)
        self.assertIn("fixture reply", (output / "session.org").read_text())


if __name__ == "__main__":
    unittest.main()
