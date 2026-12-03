"""Exercise the real worker and command adapter with a local HTTP backend."""
import http.server
import importlib.util
import json
from pathlib import Path
import subprocess
import sys
import tempfile
import threading
import time
import unittest

HERE = Path(__file__).resolve().parent
spec = importlib.util.spec_from_file_location("bridge", HERE / "bridge.py")
bridge = importlib.util.module_from_spec(spec)
spec.loader.exec_module(bridge)


class Backend(http.server.BaseHTTPRequestHandler):
    protocol_version = "HTTP/1.1"

    def log_message(self, *_):
        pass

    def do_POST(self):
        raw = self.rfile.read(int(self.headers["Content-Length"]))
        self.server.requests.append((self.client_address, dict(self.headers), raw))
        payload = {} if self.headers.get("Content-Encoding") == "zstd" else json.loads(raw)
        if payload.get("block"):
            self.server.blocked.set()
            self.server.release.wait(5)
        status = payload.get("mock_status", 200)
        number = len(self.server.requests)
        response = {"id": f"resp_test_{number}", "model": "mock", "output": [
            {"type": "message", "role": "assistant", "content": [{"type": "output_text", "text": "ä answer"}]}],
            "usage": {"input_tokens": 4096, "input_tokens_details": {"cached_tokens": 0 if number == 2 else 2048}}}
        self.server.responses.append(response)
        event = {"type": "response.completed", "response": response}
        data = ("data: " + json.dumps(event, ensure_ascii=False) + "\n\n").encode()
        self.send_response(status)
        self.send_header("Content-Type", "text/event-stream" if status == 200 else "application/json")
        self.send_header("Content-Length", str(len(data)))
        self.send_header("x-codex-turn-state", "private-first-route" if number == 1 else "private-rotated-route")
        self.send_header("Set-Cookie", "__oailb=private-route-cookie; Path=/; Secure")
        self.end_headers()
        try:
            # Split within Unicode and JSON tokens to exercise real streaming.
            for start in range(0, len(data), 7):
                self.wfile.write(data[start:start + 7])
                self.wfile.flush()
        except (BrokenPipeError, ConnectionResetError):
            pass


class BridgeTest(unittest.TestCase):
    def setUp(self):
        self.temp = tempfile.TemporaryDirectory(prefix="ende-codex-http-test-")
        self.directory = Path(self.temp.name)
        self.server = http.server.ThreadingHTTPServer(("127.0.0.1", 0), Backend)
        self.server.daemon_threads = True
        self.server.requests = []
        self.server.responses = []
        self.server.blocked = threading.Event()
        self.server.release = threading.Event()
        threading.Thread(target=self.server.serve_forever, daemon=True).start()
        self.worker = subprocess.Popen([str(HERE / ".build/target/debug/ende-codex-http"),
            str(self.directory / "worker.sock"), str(self.directory / "metrics.jsonl"), "--test-loopback"],
            stdout=subprocess.PIPE, stderr=subprocess.PIPE)
        self.assertEqual(self.worker.stdout.readline(), b"ready\n")
        self.input = [{"role": "user", "content": "private-prompt-text"}]

    def tearDown(self):
        self.server.release.set()
        self.worker.terminate()
        self.worker.communicate(timeout=5)
        self.server.shutdown()
        self.server.server_close()
        self.temp.cleanup()

    def command(self, turn="job1", mode="codex", auth="private-credential", extra=()):
        config = self.directory / "request.conf"
        config.write_text(f'header = "Authorization: Bearer {auth}"\nheader = "session-id: session1"\n')
        return [sys.executable, str(HERE / "bridge.py"), "--socket", str(self.directory / "worker.sock"),
                "--turn", turn, "--mode", mode, *extra, "--", "--disable", "--globoff", "--silent",
                "--show-error", "--no-buffer", "--proto", "=http,https", "--proto-redir", "=https",
                "--max-redirs", "0", "--request", "POST", "--header", "Content-Type: application/json",
                "--header", "Accept: text/event-stream", "--config", str(config), "--noproxy", "*",
                "--data-binary", "@-", "--dump-header", str(self.directory / "headers"),
                "--connect-timeout", "5", "--max-time", "10", "--max-filesize", "1000000", "--url",
                f"http://127.0.0.1:{self.server.server_port}/responses"]

    def send(self, turn="job1", mode="codex", auth="private-credential", extra=(), **fields):
        payload = {"model": "mock", "input": self.input, "stream": True, **fields}
        result = subprocess.run(self.command(turn, mode, auth, extra), input=json.dumps(payload).encode(),
                                capture_output=True, timeout=10)
        self.assertEqual(result.returncode, 0, result.stderr)
        return result

    def metrics(self):
        return [json.loads(line) for line in (self.directory / "metrics.jsonl").read_text().splitlines()]

    def test_pool_turn_lifetime_continuity_and_zero_usage(self):
        self.send()
        self.input += self.server.responses[-1]["output"] + [{"role": "user", "content": "next"}]
        self.send()
        self.input += self.server.responses[-1]["output"] + [{"role": "user", "content": "next again"}]
        self.send()
        requests = self.server.requests
        self.assertEqual(requests[0][0], requests[1][0])
        self.assertIsNone(requests[0][1].get("x-codex-turn-state"))
        self.assertEqual(requests[1][1]["x-codex-turn-state"], "private-first-route")
        self.assertEqual(requests[2][1]["x-codex-turn-state"], "private-first-route")
        self.send(turn="job2")
        self.assertIsNone(self.server.requests[-1][1].get("x-codex-turn-state"))
        self.send(auth="different-owner")
        self.assertIsNone(self.server.requests[-1][1].get("x-codex-turn-state"))
        finished = [r for r in self.metrics() if r["event"] == "finished"]
        self.assertTrue(finished[1]["previous_input_preserved"])
        self.assertTrue(finished[1]["previous_response_replayed"])
        self.assertEqual(finished[1]["usage"]["input_tokens_details"]["cached_tokens"], 0)
        log = (self.directory / "metrics.jsonl").read_text()
        for secret in ("private-credential", "private-first-route", "private-route-cookie", "private-prompt-text"):
            self.assertNotIn(secret, log)

    def test_transport_only_never_replays_turn_state(self):
        self.send(mode="transport")
        self.send(mode="transport")
        self.assertNotIn("x-codex-turn-state", self.server.requests[-1][1])
        self.assertEqual(self.server.requests[0][0], self.server.requests[1][0])

    def test_http_error_reaches_ende_with_status_and_body(self):
        self.send(mock_status=429)
        self.assertTrue((self.directory / "headers").read_text().startswith("HTTP/1.1 429"))
        self.assertTrue(any(r["event"] == "http_error" for r in self.metrics()))

    def test_compression_and_optional_identity(self):
        self.send(extra=("--compress", "--codex-headers"))
        _, headers, data = self.server.requests[-1]
        self.assertEqual(headers["content-encoding"], "zstd")
        self.assertTrue(data.startswith(b"\x28\xb5\x2f\xfd"))
        self.assertEqual(headers["originator"], "codex_cli_rs")
        self.assertEqual(headers["x-client-request-id"], "session1")

    def test_disconnect_cancels_inflight_request(self):
        adapter = subprocess.Popen(self.command(), stdin=subprocess.PIPE, stdout=subprocess.PIPE, stderr=subprocess.PIPE)
        adapter.stdin.write(json.dumps({"model": "mock", "input": self.input, "block": True}).encode())
        adapter.stdin.close()
        self.assertTrue(self.server.blocked.wait(3))
        adapter.terminate()
        adapter.wait(timeout=3)
        adapter.stdout.close()
        adapter.stderr.close()
        deadline = time.monotonic() + 2
        while time.monotonic() < deadline and not any(r["event"] == "cancelled" for r in self.metrics()):
            time.sleep(0.02)
        self.assertTrue(any(r["event"] == "cancelled" for r in self.metrics()))

    def test_adapter_rejects_unknown_curl_flags(self):
        with self.assertRaises(ValueError):
            bridge.curl_request(["--location"])


if __name__ == "__main__":
    unittest.main()
