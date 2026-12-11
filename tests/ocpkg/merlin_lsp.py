"""Ask a real OCaml-LSP server for the type at a workspace source location."""

import json
import signal
import subprocess
import sys
from pathlib import Path


def send(server, message):
    payload = json.dumps({"jsonrpc": "2.0", **message}).encode()
    server.stdin.write(f"Content-Length: {len(payload)}\r\n\r\n".encode() + payload)
    server.stdin.flush()


def receive(server, request):
    while True:
        headers = {}
        while (line := server.stdout.readline()) != b"\r\n":
            if not line:
                raise RuntimeError("OCaml-LSP closed its output")
            key, value = line.decode().split(":", 1)
            headers[key.lower()] = value.strip()
        reply = json.loads(server.stdout.read(int(headers["content-length"])))
        if reply.get("id") == request:
            if "error" in reply:
                raise RuntimeError(reply)
            return reply.get("result")


def check(root, source, line, column, expected):
    uri = source.as_uri()
    with subprocess.Popen(
        ["ocamllsp", "--fallback-read-dot-merlin"], cwd=root,
        stdin=subprocess.PIPE, stdout=subprocess.PIPE,
    ) as server:
        try:
            send(server, {"id": 1, "method": "initialize",
                          "params": {"processId": None, "rootUri": root.as_uri(), "capabilities": {}}})
            receive(server, 1)
            send(server, {"method": "initialized", "params": {}})
            send(server, {"method": "textDocument/didOpen", "params": {
                "textDocument": {"uri": uri, "languageId": "ocaml", "version": 1,
                                 "text": source.read_text()},
            }})
            send(server, {"id": 2, "method": "textDocument/hover", "params": {
                "textDocument": {"uri": uri}, "position": {"line": line, "character": column},
            }})
            hover = receive(server, 2)
            assert expected in json.dumps(hover), (expected, hover)
            send(server, {"id": 3, "method": "shutdown"})
            receive(server, 3)
            send(server, {"method": "exit"})
            assert server.wait(timeout=5) == 0
            print(f"OCaml-LSP hover {source.name}: {expected}")
        finally:
            if server.poll() is None:
                server.kill()


if __name__ == "__main__":
    _, directory, file, line, column, expected = sys.argv
    root = Path(directory).resolve()
    def timed_out(_signal, _frame):
        raise TimeoutError("OCaml-LSP probe exceeded 20 seconds")

    signal.signal(signal.SIGALRM, timed_out)
    signal.alarm(20)
    check(root, root / file, int(line), int(column), expected)
