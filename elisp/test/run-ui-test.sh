#!/usr/bin/env bash
set -euo pipefail
here="$(cd "$(dirname "$0")" && pwd)"
root="$(cd "$here/../.." && pwd)"
tmp="$(mktemp -d)"
server_pid=""
cleanup() {
  kill "$server_pid" 2>/dev/null || true
  wait "$server_pid" 2>/dev/null || true
  rm -rf "$tmp"
}
trap cleanup EXIT
mkdir -p "$tmp/run" "$tmp/data" "$tmp/index" "$tmp/org" "$tmp/home/.emacs.d"
chmod 700 "$tmp/run"
org="$tmp/org/work.org"
cat >"$org" <<'ORG'
* 项目一
:PROPERTIES:
:ID: proj-1
:KIND: project
:END:
** TODO 搜索服务
SCHEDULED: <2026-12-23 Wed> DEADLINE: <2026-12-25 Fri 18:00>
:PROPERTIES:
:ID: task-1
:KIND: task
:END:
正文
** 实验日志 :exp:
:PROPERTIES:
:ID: log-1
:KIND: worklog
:TARGET_ID: task-1
:OCCURRED: <2026-12-20 Sun>
:END:
日志正文
** 问题一
:PROPERTIES:
:ID: q-001
:KIND: question
:END:
问题正文
** TODO 候选任务
:PROPERTIES:
:ID: cand-1
:END:
候选正文
** PROJ 候选项目
:PROPERTIES:
:ID: cand-proj-1
:END:
候选项目正文
** TODO 无ID候选
无ID正文
** DOING 第三个任务
:PROPERTIES:
:ID: task-3
:KIND: task
:NEXT: t
:END:
转换正文
** TODO 第四个任务
:PROPERTIES:
:ID: task-4
:KIND: task
:END:
任务四正文
** TODO 第五个任务
:PROPERTIES:
:ID: task-5
:KIND: task
:END:
任务五正文
** PROJ 冲突任务
:PROPERTIES:
:ID: conflict-1
:KIND: task
:END:
冲突正文
ORG
mkdir -p "$tmp/data/records/sessions"
python3 - "$tmp/data/records/sessions/sess-ui.json" <<'PY'
import base64, json, sys
entries = [
    {"seq": 1, "submissionId": "sub-ui", "type": "user-input", "text": "请比较材料",
     "materials": [{"order": 1, "blobHash": "abc123", "sourcePath": "/a.org", "range": "Direct"}]},
    {"seq": 2, "submissionId": "sub-ui", "type": "raw-reply", "text": "模型原始回复"},
]
data = "".join(json.dumps(e, ensure_ascii=False) + "\n" for e in entries).encode()
env = {"version": 2, "data": base64.b64encode(data).decode()}
open(sys.argv[1], "w").write(json.dumps(env))
PY
(cd "$root" && go build -o "$tmp/memo-bin" ./cmd/memo)
XDG_RUNTIME_DIR="$tmp/run" "$tmp/memo-bin" \
  --data-dir "$tmp/data" --index-dir "$tmp/index" \
  --org-root "$tmp/org" --raw-domain sessions \
  --scan-interval 1s --reconcile-interval 1s \
  >"$tmp/server.log" 2>&1 &
server_pid=$!
for _ in $(seq 1 100); do
  [ -S "$tmp/run/memo/memo.sock" ] && [ -S "$tmp/run/memo/lsp.sock" ] && break
  sleep 0.05
done
HOME="$tmp/home" XDG_RUNTIME_DIR="$tmp/run" \
  MEMO_RPC_SOCKET="$tmp/run/memo/memo.sock" \
  MEMO_TEST_ORG_FILE="$org" \
  MEMO_TEST_LOG_FILE="$tmp/server.log" \
  timeout 40 emacs -Q --batch -l "$here/memo-ui-test.el"
