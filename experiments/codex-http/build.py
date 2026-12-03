#!/usr/bin/env python3
"""Build a small bridge against unmodified, release-pinned Codex HTTP sources."""
import argparse
import hashlib
import json
from pathlib import Path
import re
import subprocess
try:
    import tomllib
except ImportError:
    import tomli as tomllib

HERE = Path(__file__).resolve().parent


def toml_value(value):
    if isinstance(value, dict):
        return "{ " + ", ".join(f"{json.dumps(k)} = {toml_value(v)}" for k, v in value.items()) + " }"
    if isinstance(value, list):
        return "[" + ", ".join(map(toml_value, value)) + "]"
    return json.dumps(value)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("codex", type=Path, help="Local Codex repository (read only)")
    parser.add_argument("--ref", default="rust-v0.166.0")
    parser.add_argument("--online", action="store_true", help="Allow Cargo to download missing dependencies")
    args = parser.parse_args()

    def git(*parts):
        return subprocess.check_output(["git", "-C", str(args.codex), *parts])

    commit = git("rev-parse", args.ref + "^{commit}").decode().strip()
    build = HERE / ".build"
    build.mkdir(exist_ok=True)
    prefixes = ("codex-rs/http-client/", "codex-rs/utils/rustls-provider/")
    paths = git("ls-tree", "-r", "--name-only", commit, *prefixes).decode().splitlines()
    hashes = {}
    for path in paths:
        contents = git("show", commit + ":" + path)
        hashes[path] = hashlib.sha256(contents).hexdigest()
        target = build / path
        target.parent.mkdir(parents=True, exist_ok=True)
        # Only manifest dev-dependencies are omitted to keep the build isolated.
        # All production Rust sources are verbatim from the recorded commit.
        if target.name == "Cargo.toml":
            contents = re.sub(rb"(?ms)^\[dev-dependencies\]\n.*?(?=^\[|\Z)", b"", contents)
        target.write_bytes(contents)
    (build / "CODEX-LICENSE").write_bytes(git("show", commit + ":LICENSE"))

    original = tomllib.loads(git("show", commit + ":codex-rs/Cargo.toml").decode())
    names = set()
    for path in paths:
        if path.endswith("/Cargo.toml"):
            manifest = tomllib.loads((build / path).read_text())
            tables = [manifest.get("dependencies", {})]
            tables += [t.get("dependencies", {}) for t in manifest.get("target", {}).values()]
            names.update(k for table in tables for k, v in table.items()
                         if isinstance(v, dict) and v.get("workspace"))
    names.update(("bytes", "futures", "http", "serde", "serde_json", "sha2", "tokio"))
    lines = ['[workspace]', 'resolver = "2"',
             'members = ["bridge", "codex-rs/http-client", "codex-rs/utils/rustls-provider"]',
             '[workspace.package]']
    lines += [f"{k} = {toml_value(v)}" for k, v in original["workspace"]["package"].items()]
    lines += ['[workspace.lints]', '[workspace.dependencies]']
    for name in sorted(names):
        value = original["workspace"]["dependencies"][name]
        if isinstance(value, dict) and "path" in value:
            value = dict(value, path="codex-rs/" + value["path"])
        lines.append(f"{name} = {toml_value(value)}")
    (build / "Cargo.toml").write_text("\n".join(lines) + "\n")
    bridge = build / "bridge"
    (bridge / "src").mkdir(parents=True, exist_ok=True)
    (bridge / "src/main.rs").write_bytes((HERE / "main.rs").read_bytes())
    (bridge / "Cargo.toml").write_text('''[package]
name = "ende-codex-http"
version = "0.1.0"
edition = "2024"
[dependencies]
codex-http-client = { path = "../codex-rs/http-client" }
bytes.workspace = true
futures.workspace = true
http.workspace = true
serde = { workspace = true, features = ["derive"] }
serde_json.workspace = true
sha2.workspace = true
tokio = { workspace = true, features = ["macros", "rt-multi-thread", "io-util", "net", "sync"] }
''')
    # Start with the release lockfile so compatible dependencies keep its versions.
    if not (build / "Cargo.lock").exists():
        (build / "Cargo.lock").write_bytes(git("show", commit + ":codex-rs/Cargo.lock"))
    subprocess.run(["cargo", "build", "--manifest-path", str(build / "Cargo.toml"),
                    "-p", "ende-codex-http", *([] if args.online else ["--offline"])], check=True)
    provenance = {"ref": args.ref, "commit": commit, "source_sha256": hashes,
                  "experiment_sha256": {name: hashlib.sha256((HERE / name).read_bytes()).hexdigest()
                                        for name in ("main.rs", "bridge.py", "build.py")},
                  "cargo_lock_sha256": hashlib.sha256((build / "Cargo.lock").read_bytes()).hexdigest(),
                  "rustc": subprocess.check_output(["rustc", "--version"]).decode().strip()}
    (build / "source.json").write_text(json.dumps(provenance, indent=2) + "\n")
    print(build / "target/debug/ende-codex-http")


if __name__ == "__main__":
    main()
