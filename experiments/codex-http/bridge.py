#!/usr/bin/env python3
"""A curl-command adapter; all HTTP is performed by the persistent Codex worker."""
import argparse
import json
from pathlib import Path
import socket
import struct
import sys

MAX_FRAME = 128 * 1024 * 1024
MODES = ("transport", "cookies", "turn-state", "codex")


def curl_request(args):
    """Accept only the flags produced by ende-curl-command; reject unknown flags."""
    headers = {}
    values = {}
    flags = {"--disable", "--globoff", "--silent", "--show-error", "--no-buffer"}
    valued = {"--user-agent", "--proto", "--proto-redir", "--max-redirs", "--resolve",
              "--noproxy", "--request", "--header", "--data-binary", "--config",
              "--dump-header", "--connect-timeout", "--max-time", "--max-filesize", "--url"}
    it = iter(args)
    for flag in it:
        if flag in flags:
            continue
        if flag not in valued:
            raise ValueError("Unsupported curl option")
        value = next(it)
        if flag == "--header":
            name, text = value.split(":", 1)
            headers[name.lower()] = text.strip()
        else:
            values[flag] = value
    if "--config" in values:
        for line in Path(values["--config"]).read_text().splitlines():
            if not line.startswith('header = "'):
                raise ValueError("Unsupported curl config entry")
            # Ende's escaping is curl quoting, not JSON quoting (literal tabs allowed).
            quoted = line[len('header = "'):-1]
            text = ""
            it = iter(quoted)
            for char in it:
                text += next(it) if char == "\\" else char
            name, value = text.split(":", 1)
            headers[name.lower()] = value.strip()
    headers.setdefault("user-agent", values.get("--user-agent", "ende"))
    if values.get("--request") != "POST" or values.get("--proto-redir") != "=https":
        raise ValueError("Expected Ende inference POST")
    if values.get("--max-redirs") != "0":
        raise ValueError("Redirects must remain disabled")
    body_source = values["--data-binary"]
    if not body_source.startswith("@"):
        raise ValueError("Expected body on stdin or in a file")
    body = sys.stdin.buffer.read() if body_source == "@-" else Path(body_source[1:]).read_bytes()
    return {
        "url": values["--url"], "headers": list(headers.items()),
        "body": body.decode("utf-8"),
        "direct": values.get("--noproxy") == "*",
        "connect_timeout": float(values.get("--connect-timeout", 30)),
        "timeout": float(values["--max-time"]) if "--max-time" in values else None,
        "max_response": int(values["--max-filesize"]) if "--max-filesize" in values else None,
    }, Path(values["--dump-header"])


def read_exact(stream, count):
    data = bytearray()
    while len(data) < count:
        part = stream.recv(count - len(data))
        if not part:
            raise ConnectionError("Codex worker disconnected")
        data.extend(part)
    return bytes(data)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--socket", required=True)
    parser.add_argument("--turn", required=True)
    parser.add_argument("--mode", choices=MODES, required=True)
    parser.add_argument("--compress", action="store_true")
    parser.add_argument("--codex-headers", action="store_true")
    parser.add_argument("curl_args", nargs=argparse.REMAINDER)
    args = parser.parse_args()
    request, header_file = curl_request(args.curl_args[1:] if args.curl_args[:1] == ["--"] else args.curl_args)
    request.update(turn=args.turn, mode=args.mode, compress=args.compress, codex_headers=args.codex_headers)
    encoded = json.dumps(request, ensure_ascii=False).encode()
    if len(encoded) > MAX_FRAME:
        raise ValueError("Request exceeds experiment size limit")
    with socket.socket(socket.AF_UNIX) as stream:
        stream.connect(args.socket)
        stream.sendall(struct.pack("!I", len(encoded)) + encoded)
        while True:
            tag = read_exact(stream, 1)
            size, = struct.unpack("!I", read_exact(stream, 4))
            if size > MAX_FRAME:
                raise ValueError("Worker frame exceeds experiment size limit")
            data = read_exact(stream, size)
            if tag == b"H":
                response = json.loads(data)
                text = f'HTTP/1.1 {response["status"]}\r\n'
                text += "".join(f"{k}: {v}\r\n" for k, v in response["headers"])
                header_file.write_bytes((text + "\r\n").encode())
            elif tag == b"D":
                sys.stdout.buffer.write(data)
                sys.stdout.buffer.flush()
            elif tag == b"F":
                return
            elif tag == b"E":
                raise RuntimeError("Codex HTTP worker request failed; see experiment metrics")
            else:
                raise ValueError("Invalid worker frame")


if __name__ == "__main__":
    try:
        main()
    except (Exception, KeyboardInterrupt) as error:
        # Avoid echoing a config entry, request, header, or provider error body.
        print("Ende Codex HTTP bridge failed: " + type(error).__name__, file=sys.stderr)
        sys.exit(1)
