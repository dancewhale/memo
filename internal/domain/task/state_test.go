package task

import (
	"encoding/json"
	"testing"

	"memo/internal/domain/op"
	"memo/internal/org"
)

func setStateReq(state, expected string) op.Request {
	params, _ := json.Marshal(map[string]string{"state": state})
	pre, _ := json.Marshal(map[string]string{"expectedState": expected})
	return op.Request{Target: op.Target{Kind: "node", OrgID: "task-1"}, Params: params, Preconditions: pre}
}

func TestSetStateCheckAndPlan(t *testing.T) {
	content := `* TODO [#B] 文档服务 :work:
:PROPERTIES:
:ID: task-1
:KIND: task
:END:
正文
`
	doc, err := org.Parse("work.org", []byte(content))
	if err != nil {
		t.Fatal(err)
	}
	opx := SetStateOperation{}
	req := setStateReq("DOING", "TODO")
	if r := opx.Check(doc, req); r.Status != op.CheckOK {
		t.Fatalf("check = %+v", r)
	}
	noPre := setStateReq("DOING", "TODO")
	noPre.Preconditions = nil
	if r := opx.Check(doc, noPre); r.Status != op.CheckPreconditionMismatch {
		t.Fatalf("missing precondition = %+v", r)
	}
	if r := opx.Check(doc, setStateReq("DOING", "WAITING")); r.Status != op.CheckPreconditionMismatch {
		t.Fatalf("state mismatch = %+v", r)
	}
	if r := opx.Check(doc, setStateReq("PROJ", "TODO")); r.Status != op.CheckPreconditionMismatch {
		t.Fatalf("PROJ state should be rejected: %+v", r)
	}
	if r := opx.Check(doc, setStateReq("BOGUS", "TODO")); r.Status != op.CheckPreconditionMismatch {
		t.Fatalf("bogus state should be rejected: %+v", r)
	}
	if r := opx.Check(doc, setStateReq("TODO", "TODO")); r.Status != op.CheckAlreadyDone {
		t.Fatalf("same state = %+v", r)
	}
	plan, err := opx.Plan(doc, req)
	if err != nil || len(plan.Edits) != 1 {
		t.Fatalf("plan = %+v err=%v", plan, err)
	}
	e := plan.Edits[0]
	got := content[:e.StartByte] + string(e.Replacement) + content[e.EndByte:]
	if !contains(got, "* DOING [#B] 文档服务 :work:") {
		t.Fatalf("content = %q", got)
	}
	doc2, _ := org.Parse("work.org", []byte(got))
	node, _ := op.FindUniqueNode(doc2, "task-1")
	if node.TodoKeyword != "DOING" || node.Priority != "B" || !contains(got, "正文") {
		t.Fatalf("node = %+v", node)
	}
	// Non-task KIND rejected.
	other := "* TODO 日志\n:PROPERTIES:\n:ID: task-1\n:KIND: worklog\n:END:\n"
	doc3, _ := org.Parse("work.org", []byte(other))
	if r := opx.Check(doc3, setStateReq("DOING", "TODO")); r.Status != op.CheckPreconditionMismatch {
		t.Fatalf("non-task = %+v", r)
	}
}
