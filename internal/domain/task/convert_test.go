package task

import (
	"encoding/json"
	"testing"

	"memo/internal/domain/op"
	"memo/internal/org"
)

func convertReq(expected string) op.Request {
	pre, _ := json.Marshal(map[string]string{"expectedState": expected})
	return op.Request{Target: op.Target{Kind: "node", OrgID: "task-1"}, Preconditions: pre}
}

func applyEdits(content string, edits []struct {
	start, end int
	repl       string
}) string {
	out := content
	// apply from last to first using edits sorted ascending
	for i := len(edits) - 1; i >= 0; i-- {
		e := edits[i]
		out = out[:e.start] + e.repl + out[e.end:]
	}
	return out
}

func TestConvertToProjectPlanAndCheck(t *testing.T) {
	content := `* DOING [#A] 文档服务 :work:
:PROPERTIES:
:ID: task-1
:KIND: task
:NEXT: t
:AVAILABLE_FROM: [2026-12-21 Mon]
:CREATED: [2026-12-18 Fri 09:00]
:END:
SCHEDULED: <2026-12-23 Wed>
正文
`
	doc, err := org.Parse("work.org", []byte(content))
	if err != nil {
		t.Fatal(err)
	}
	opc := ConvertToProjectOperation{}
	req := convertReq("DOING")
	if r := opc.Check(doc, req); r.Status != op.CheckOK {
		t.Fatalf("check = %+v", r)
	}
	// Missing precondition rejected.
	noPre := convertReq("DOING")
	noPre.Preconditions = nil
	if r := opc.Check(doc, noPre); r.Status != op.CheckPreconditionMismatch {
		t.Fatalf("missing precondition = %+v", r)
	}
	// Precondition mismatch rejected.
	if r := opc.Check(doc, convertReq("TODO")); r.Status != op.CheckPreconditionMismatch {
		t.Fatalf("state mismatch = %+v", r)
	}
	plan, err := opc.Plan(doc, req)
	if err != nil {
		t.Fatal(err)
	}
	if len(plan.Edits) != 3 {
		t.Fatalf("edits = %+v", plan.Edits)
	}
	var es []struct {
		start, end int
		repl       string
	}
	for _, e := range plan.Edits {
		es = append(es, struct {
			start, end int
			repl       string
		}{e.StartByte, e.EndByte, string(e.Replacement)})
	}
	got := applyEdits(content, es)
	for _, want := range []string{
		"* PROJ [#A] 文档服务 :work:",
		":KIND: project",
		":CREATED: [2026-12-18 Fri 09:00]",
		"SCHEDULED: <2026-12-23 Wed>",
		"正文",
	} {
		if !contains(got, want) {
			t.Fatalf("missing %q in promoted content:\n%s", want, got)
		}
	}
	if contains(got, "NEXT") {
		t.Fatalf("NEXT not removed:\n%s", got)
	}
	if !contains(got, "AVAILABLE_FROM") {
		t.Fatalf("AVAILABLE_FROM unexpectedly removed:\n%s", got)
	}
	doc2, err := org.Parse("work.org", []byte(got))
	if err != nil {
		t.Fatal(err)
	}
	node, st := op.FindUniqueNode(doc2, "task-1")
	if st != op.CheckOK || node.Kind != "project" || node.TodoKeyword != "PROJ" || node.OrgID != "task-1" {
		t.Fatalf("converted node = %+v", node)
	}
	// Converting again reports already-done.
	if r := opc.Check(doc2, req); r.Status != op.CheckAlreadyDone {
		t.Fatalf("already done = %+v", r)
	}
}

func TestConvertToProjectHierarchyChecks(t *testing.T) {
	// Task ancestor rejects conversion (D53).
	content := `* TODO 父任务
:PROPERTIES:
:ID: parent-1
:KIND: task
:END:
** DOING 子任务
:PROPERTIES:
:ID: task-1
:KIND: task
:END:
`
	doc, err := org.Parse("work.org", []byte(content))
	if err != nil {
		t.Fatal(err)
	}
	req := op.Request{Target: op.Target{Kind: "node", OrgID: "task-1"},
		Preconditions: json.RawMessage(`{"expectedState":"DOING"}`)}
	if r := (ConvertToProjectOperation{}).Check(doc, req); r.Status != op.CheckPreconditionMismatch || r.Field != "ancestor" {
		t.Fatalf("task ancestor check = %+v", r)
	}
	// Project descendant rejects conversion.
	content2 := `* DOING 任务
:PROPERTIES:
:ID: task-1
:KIND: task
:END:
** PROJ 子项目
:PROPERTIES:
:ID: proj-bad
:KIND: project
:END:
`
	doc2, _ := org.Parse("work.org", []byte(content2))
	req2 := op.Request{Target: op.Target{Kind: "node", OrgID: "task-1"},
		Preconditions: json.RawMessage(`{"expectedState":"DOING"}`)}
	if r := (ConvertToProjectOperation{}).Check(doc2, req2); r.Status != op.CheckPreconditionMismatch || r.Field != "descendant" {
		t.Fatalf("project descendant check = %+v", r)
	}
	// Non-task KIND rejected.
	content3 := `* TODO 日志
:PROPERTIES:
:ID: task-1
:KIND: worklog
:END:
`
	doc3, _ := org.Parse("work.org", []byte(content3))
	if r := (ConvertToProjectOperation{}).Check(doc3, convertReq("TODO")); r.Status != op.CheckPreconditionMismatch || r.Field != "KIND" {
		t.Fatalf("non-task kind = %+v", r)
	}
}
