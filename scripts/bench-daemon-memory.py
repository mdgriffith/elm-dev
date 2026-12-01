#!/usr/bin/env python3
"""Measure a disposable daemon against a private copy of an Elm application.

Requires only Python 3. Leaves results, fixture, RTS heap census, and daemon log
in --output. Never connects to or stops the user's existing daemon.
"""
import argparse
import json
import os
from pathlib import Path
import re
import shutil
import socket
import subprocess
import time
import urllib.parse
import urllib.request


class Rpc:
    def __init__(self, port):
        self.socket = socket.create_connection(("127.0.0.1", port), timeout=900)
        self.reader = self.socket.makefile("rb")
        self.counter = 0

    def send(self, message):
        body = json.dumps(message).encode()
        self.socket.sendall(f"Content-Length: {len(body)}\r\n\r\n".encode() + body)

    def notify(self, method, params):
        self.send(dict(jsonrpc="2.0", method=method, params=params))

    def request(self, method, params):
        self.counter += 1
        self.send(dict(jsonrpc="2.0", id=self.counter, method=method, params=params))
        while True:
            headers = {}
            while True:
                line = self.reader.readline()
                if not line:
                    raise RuntimeError("Daemon closed RPC connection")
                if line == b"\r\n":
                    break
                key, value = line.decode().split(":", 1)
                headers[key.lower()] = value.strip()
            response = json.loads(self.reader.read(int(headers["content-length"])))
            if "method" in response and "id" in response:
                self.send(dict(jsonrpc="2.0", id=response["id"], result=None))
                continue
            if response.get("id") == self.counter:
                if "error" in response:
                    raise RuntimeError(response["error"])
                return response["result"]

    def tool(self, name, arguments):
        result = self.request("tools/call", dict(name=name, arguments=arguments))
        text = "\n".join(item.get("text", "") for item in result.get("content", []))
        print(f"{name}: {len(text)} response characters", flush=True)
        if result.get("isError") or re.search(r'<docs\b[^>]*status="error"', text):
            raise RuntimeError(text)
        return result


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--binary", type=Path, required=True)
    parser.add_argument("--project", type=Path, required=True)
    parser.add_argument("--output", type=Path, required=True)
    parser.add_argument("--rounds", type=int, default=5)
    parser.add_argument("--entrypoint", default="src/app/Main.elm")
    parser.add_argument("--heap-limit", default="4G")
    parser.add_argument("--phase", choices=["all", "compile", "docs", "lsp"], default="all")
    parser.add_argument("--rts-option", action="append", default=[],
                        help="Extra RTS option, e.g. --rts-option=--disable-delayed-os-memory-return")
    parser.add_argument("--idle-seconds", type=float, default=12,
                        help="Measure heap and RSS again after this idle interval")
    parser.add_argument("--include-tests", action="store_true")
    parser.add_argument("--docs-file", action="append",
                        help="Project-relative file to query (repeatable; defaults to entrypoint)")
    parser.add_argument("--probe-test", action="store_true",
                        help="Add a test-only module importing Main to exercise a large test context")
    parser.add_argument("--no-heap-profile", action="store_true",
                        help="Disable closure census for a non-profiled control run")
    parser.add_argument("--vmmap", action="store_true",
                        help="Save macOS vmmap summaries after cold compilation and idle")
    args = parser.parse_args()
    if args.rounds < 1:
        parser.error("--rounds must be positive")
    output = args.output.resolve()
    output.mkdir(parents=True, exist_ok=False)
    original = args.project.resolve()
    project = output / "fixture" / original.name
    project.mkdir(parents=True)
    (output / "config.json").write_text(json.dumps(vars(args), default=str, indent=2))
    outline = json.loads((original / "elm.json").read_text())
    for index, relative in enumerate(outline["source-directories"]):
        source = (original / relative).resolve()
        # Preserve the original workspace-relative layout where possible.
        try:
            target = output / "fixture" / source.relative_to(original.parent)
        except ValueError:
            target = output / "external" / str(index)
        if source.exists() and not target.exists():
            shutil.copytree(source, target)
        outline["source-directories"][index] = os.path.relpath(target, project)
    (project / "elm.json").write_text(json.dumps(outline, indent=4))
    if args.include_tests:
        for name in ["tests", "elm-stuff/generated-tests"]:
            if (original / name).exists():
                shutil.copytree(original / name, project / name,
                                ignore=shutil.ignore_patterns("node_modules", "build", "dist"))
    if args.probe_test:
        (project / "tests").mkdir(exist_ok=True)
        (project / "tests/MemoryProbe.elm").write_text(
            "module MemoryProbe exposing (main)\nimport Main\nmain = Main.main\n")
    for name in ["elm.dev.json"]:
        if (original / name).exists():
            shutil.copy2(original / name, project / name)
    # Assets need only exist for code generation; they are not compiled here.
    (project / "public").mkdir(exist_ok=True)
    elm_home = output / "elm-home"
    package_source = Path(os.environ.get("ELM_DEV_HOME", Path.home() / ".elm-dev")) / "0.19.1" / "packages"
    shutil.copytree(package_source, elm_home / "0.19.1" / "packages")
    env = dict(os.environ, ELM_DEV_HOME=str(elm_home))
    env.pop("GHCRTS", None)
    env.pop("ELM_DEV_TRACE_DB", None)
    entrypoint = project / args.entrypoint
    original_source = entrypoint.read_text()
    for file in args.docs_file or []:
        if not (project / file).is_file():
            raise RuntimeError(f"Documentation target does not exist: {project / file}")
    with (output / "daemon.log").open("w") as log:
        process = subprocess.Popen(
            [str(args.binary.resolve()), "dev", "serve", "--silent", "+RTS",
             "-T", *([] if args.no_heap_profile else ["-hT", "-i2"]), f"-M{args.heap_limit}",
             *args.rts_option, "-RTS"],
            cwd=output, env=env, stdout=log, stderr=log,
            start_new_session=True)
        try:
            state_path = elm_home / "daemon" / "state.json"
            deadline = time.monotonic() + 30
            while not state_path.exists():
                if process.poll() is not None or time.monotonic() > deadline:
                    raise RuntimeError(f"Daemon startup failed; see {output / 'daemon.log'}")
                time.sleep(0.1)
            state = json.loads(state_path.read_text())
            (output / "state.json").write_text(json.dumps(state, indent=2))
            base = f"http://127.0.0.1:{state['httpPort']}"

            def http(path, params=None):
                url = base + path
                if params:
                    url += "?" + urllib.parse.urlencode(params)
                with urllib.request.urlopen(url, timeout=900) as response:
                    return json.load(response)

            previous_sample = time.monotonic()

            def sample(label):
                nonlocal previous_sample
                stats = http("/dev/memory", {"gc": "true"})
                stats["label"] = label
                now = time.monotonic()
                stats["elapsed_since_sample_seconds"] = now - previous_sample
                previous_sample = now
                stats["rss_mb"] = int(subprocess.check_output(
                    ["ps", "-o", "rss=", "-p", str(process.pid)])) / 1024
                with (output / "samples.jsonl").open("a") as samples:
                    samples.write(json.dumps(stats) + "\n")
                gc = stats["rts"].get("gc", {})
                print(f"{label}: live={gc.get('live_mb', 0):.1f} MiB "
                      f"heap={gc.get('mem_in_use_mb', 0):.1f} MiB "
                      f"RSS={stats['rss_mb']:.1f} MiB "
                      f"VFS={stats['vfs']['mb']:.1f} MiB "
                      f"elapsed={stats['elapsed_since_sample_seconds']:.2f}s",
                      flush=True)
                if args.vmmap and label in ["cold_compile", "idle"]:
                    with (output / f"vmmap-{label}.txt").open("w") as report:
                        subprocess.run(["vmmap", "-summary", str(process.pid)],
                                       stdout=report, stderr=subprocess.STDOUT, check=True)

            sample("empty")
            rpc = Rpc(state["mcpPort"])
            rpc.request("initialize", dict(protocolVersion="2024-11-05",
                        capabilities={}, clientInfo=dict(name="memory-bench", version="1")))
            rpc.tool("check", {"dir": str(project), "targets": {
                "kind": "only", "targets": [{"kind": "project"}]}})
            sample("cold_compile")
            if args.phase in ["all", "compile"]:
                for round_ in range(args.rounds):
                    entrypoint.write_text(original_source + f"\n-- memory bench {round_}\n")
                    result = http("/dev/fileChanged", {"path": str(entrypoint)})
                    print(f"fileChanged: {result}", flush=True)
                    sample(f"compile_{round_ + 1}")
            if args.phase in ["all", "docs"]:
                for round_ in range(args.rounds):
                    rpc.tool("docs", {"dir": str(project), "queries": [
                        {"kind": "file", "file": str(project / file)}
                        for file in (args.docs_file or [args.entrypoint])]})
                    sample(f"docs_{round_ + 1}")
            if args.phase in ["all", "lsp"]:
                lsp = Rpc(state["lspPort"])
                lsp.request("initialize", dict(processId=None, rootUri=project.as_uri(),
                            capabilities={}, workspaceFolders=[
                                dict(uri=project.as_uri(), name=project.name)]))
                lsp.notify("initialized", {})
                sample("lsp_initialized")
                lsp.notify("textDocument/didOpen", dict(textDocument=dict(
                    uri=entrypoint.as_uri(), languageId="elm", version=1,
                    text=entrypoint.read_text())))
                for round_ in range(args.rounds):
                    hover_line = next((index for index, line in enumerate(original_source.splitlines())
                                       if re.match(r"^main\s*=", line)), 0)
                    result = lsp.request("textDocument/hover", dict(
                        textDocument=dict(uri=entrypoint.as_uri()),
                        position=dict(line=hover_line, character=1)))
                    print(f"hover: {str(result)[:150]}", flush=True)
                    lsp.request("textDocument/diagnostic", dict(
                        textDocument=dict(uri=entrypoint.as_uri())))
                    sample(f"lsp_{round_ + 1}")
            time.sleep(args.idle_seconds)
            sample("idle")
        finally:
            # Stop only the process started above. SIGINT lets the RTS finish
            # its heap census and leaves the files available for inspection.
            if process.poll() is None:
                process.send_signal(2)
                try:
                    process.wait(timeout=15)
                except subprocess.TimeoutExpired:
                    process.kill()
                    process.wait()


if __name__ == "__main__":
    main()
