#!/usr/bin/env python3
"""Minimal mock LSP server for the S3 Eglot adapter integration test."""
import socket, os, sys, json

sock_path = sys.argv[1]
log_path = sys.argv[2]
if os.path.exists(sock_path): os.unlink(sock_path)
ln = socket.socket(socket.AF_UNIX, socket.SOCK_STREAM)
ln.bind(sock_path)
ln.listen(5)
log = open(log_path, "a", buffering=1)

def send(conn, obj):
    b = json.dumps(obj, ensure_ascii=False).encode()
    conn.sendall(b"Content-Length: %d\r\n\r\n" % len(b) + b)

def logmsg(obj):
    log.write(json.dumps(obj, ensure_ascii=False) + "\n")

conn, _ = ln.accept()
buf = b""
tokens = {}
token_seq = 0
while True:
    while b"\r\n\r\n" not in buf:
        chunk = conn.recv(65536)
        if not chunk:
            sys.exit(0)
        buf += chunk
    head, rest = buf.split(b"\r\n\r\n", 1)
    n = 0
    for line in head.split(b"\r\n"):
        if line.lower().startswith(b"content-length:"):
            n = int(line.split(b":", 1)[1].strip())
    while len(rest) < n:
        rest += conn.recv(65536)
    body, buf = rest[:n], rest[n:]
    msg = json.loads(body.decode())
    method = msg.get("method")
    mid = msg.get("id")
    params = msg.get("params")
    logmsg({"dir": "recv", "method": method, "id": mid, "params": params})
    if method == "initialize":
        send(conn, {"jsonrpc": "2.0", "id": mid, "result": {
            "capabilities": {"positionEncoding": "utf-32",
                             "textDocumentSync": {"openClose": True, "change": 2, "save": True}},
            "serverInfo": {"name": "mock", "version": "1"}}})
    elif method == "shutdown":
        send(conn, {"jsonrpc": "2.0", "id": mid, "result": None})
    elif method == "exit":
        sys.exit(0)
    elif method == "textDocument/didOpen":
        token_seq += 1
        uri = params["textDocument"]["uri"]
        tok = "tok-%d" % token_seq
        tokens[uri] = tok
        send(conn, {"jsonrpc": "2.0", "method": "memo/documentSession",
                    "params": {"textDocument": {"uri": uri}, "session": tok}})
        logmsg({"dir": "send", "method": "memo/documentSession", "session": tok, "uri": uri})
    elif method == "textDocument/didClose":
        uri = params["textDocument"]["uri"]
        tokens.pop(uri, None)
