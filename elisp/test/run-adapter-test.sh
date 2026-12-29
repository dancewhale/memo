#!/usr/bin/env bash
set -euo pipefail
here="$(cd "$(dirname "$0")" && pwd)"
tmp="$(mktemp -d)"
trap 'kill "${mock_pid:-}" 2>/dev/null || true; rm -rf "$tmp"' EXIT
sock="$tmp/mock-lsp.sock"
log="$tmp/mock-lsp.log"
python3 "$here/mock_lsp.py" "$sock" "$log" >"$tmp/mock.out" 2>&1 &
mock_pid=$!
for _ in $(seq 1 50); do [ -S "$sock" ] && break; sleep 0.05; done
mkdir -p "$tmp/home/.emacs.d"
HOME="$tmp/home" MEMO_TEST_LSP_SOCKET="$sock" \
  emacs -Q --batch -l "$here/memo-eglot-adapter-test.el"
wait "$mock_pid" 2>/dev/null || true
python3 - "$log" <<'PY'
import json, sys
methods = []
changes = []
for line in open(sys.argv[1]):
    m = json.loads(line)
    if m.get("dir") != "recv":
        continue
    method = m.get("method")
    methods.append(method)
    if method == "textDocument/didChange":
        p = m.get("params") or {}
        cc = p.get("contentChanges") or []
        changes.append(("full" if cc and "range" not in cc[0] else "incr",
                        (p.get("textDocument") or {}).get("version")))
assert "memo/documentSession" not in methods
assert methods.count("textDocument/didOpen") == 1
assert methods.count("textDocument/didClose") == 0  # only indirect clone was killed
assert changes, "no didChange received"
assert any(kind == "full" for kind, _ in changes), changes
assert any(kind == "incr" for kind, _ in changes), changes
print("mock log checks passed:", changes)
PY
