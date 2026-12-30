package task

import (
	"encoding/json"
	"testing"

	"memo/internal/domain/op"
	"memo/internal/org"
)

func applyToString(content string, edits []struct {
	start, end int
	repl       string
}) string {
	out := []byte(content)
	for i := len(edits) - 1; i >= 0; i-- {
		e := edits[i]
		out = append(append(append([]byte{}, out[:e.start]...), []byte(e.repl)...), out[e.end:]...)
	}
	return string(out)
}

func promoteCheck(t *testing.T, doc *org.Document, req op.Request) op.CheckResult {
	t.Helper()
	return (PromoteOperation{}).Check(doc, req)
}

func promoteReq(kind, expected string) op.Request {
	p, _ := json.Marshal(map[string]string{"kind": kind})
	pre, _ := json.Marshal(map[string]string{"expectedState": expected})
	return op.Request{Target: op.Target{Kind: "node", OrgID: "cand-1"}, Params: p, Preconditions: pre}
}

func TestPromoteCheckAndPlanExistingDrawer(t *testing.T) {
	content := `* TODO 候选任务
:PROPERTIES:
:ID: cand-1
:CREATED: [2026-12-20 Sun 10:00]
:END:
正文
`
	doc, err := org.Parse("work.org", []byte(content))
	if err != nil {
		t.Fatal(err)
	}
	// Missing precondition is rejected.
	req := promoteReq("task", "TODO")
	req.Preconditions = nil
	if r := promoteCheck(t, doc, req); r.Status != op.CheckPreconditionMismatch {
		t.Fatalf("missing precondition = %+v", r)
	}
	// Wrong precondition state is rejected.
	if r := promoteCheck(t, doc, promoteReq("task", "DOING")); r.Status != op.CheckPreconditionMismatch {
		t.Fatalf("state mismatch = %+v", r)
	}
	// Project kind on a TODO candidate is rejected; invalid kind is rejected.
	if r := promoteCheck(t, doc, promoteReq("project", "TODO")); r.Status != op.CheckPreconditionMismatch {
		t.Fatalf("project on task state = %+v", r)
	}
	if r := promoteCheck(t, doc, promoteReq("other", "TODO")); r.Status != op.CheckPreconditionMismatch {
		t.Fatalf("invalid kind = %+v", r)
	}
	req = promoteReq("task", "TODO")
	if r := promoteCheck(t, doc, req); r.Status != op.CheckOK {
		t.Fatalf("check = %+v", r)
	}
	plan, err := (PromoteOperation{}).Plan(doc, req)
	if err != nil {
		t.Fatal(err)
	}
	if len(plan.Edits) != 1 {
		t.Fatalf("edits = %+v", plan.Edits)
	}
	e := plan.Edits[0]
	got := applyToString(content, []struct {
		start, end int
		repl       string
	}{{e.StartByte, e.EndByte, string(e.Replacement)}})
	if !contains(got, ":KIND: task") {
		t.Fatalf("promoted content = %q", got)
	}
	doc2, err := org.Parse("work.org", []byte(got))
	if err != nil {
		t.Fatal(err)
	}
	node, st := op.FindUniqueNode(doc2, "cand-1")
	if st != op.CheckOK || node.Kind != "task" || node.TodoKeyword != "TODO" || !contains(got, "CREATED") {
		t.Fatalf("parsed promoted node = %+v\n%s", node, got)
	}
	// Already promoted same kind reports already-done; different kind mismatch.
	if r := (PromoteOperation{}).Check(doc2, req); r.Status != op.CheckAlreadyDone {
		t.Fatalf("already done = %+v", r)
	}
	if r := (PromoteOperation{}).Check(doc2, promoteReq("project", "TODO")); r.Status != op.CheckPreconditionMismatch {
		t.Fatalf("different kind = %+v", r)
	}
}

func TestPromotePlanNoDrawerAndPlanningLine(t *testing.T) {
	content := "* TODO 候选任务\nSCHEDULED: <2026-12-23 Wed>\n正文\n"
	doc, err := org.Parse("work.org", []byte(content))
	if err != nil {
		t.Fatal(err)
	}
	// Add ID via an initial fixture parse? Target requires org ID; construct a
	// document with ID property after planning line instead.
	content = "* TODO 候选任务\nSCHEDULED: <2026-12-23 Wed>\n:PROPERTIES:\n:ID: cand-1\n:END:\n正文\n"
	doc, err = org.Parse("work.org", []byte(content))
	if err != nil {
		t.Fatal(err)
	}
	req := promoteReq("task", "TODO")
	if r := promoteCheck(t, doc, req); r.Status != op.CheckOK {
		t.Fatalf("check = %+v", r)
	}
	plan, err := (PromoteOperation{}).Plan(doc, req)
	if err != nil {
		t.Fatal(err)
	}
	e := plan.Edits[0]
	got := applyToString(content, []struct {
		start, end int
		repl       string
	}{{e.StartByte, e.EndByte, string(e.Replacement)}})
	doc2, err := org.Parse("work.org", []byte(got))
	if err != nil {
		t.Fatal(err)
	}
	node, st := op.FindUniqueNode(doc2, "cand-1")
	if st != op.CheckOK || node.Kind != "task" || !contains(got, "SCHEDULED") {
		t.Fatalf("node = %+v content=\n%s", node, got)
	}
}

func TestPromotePlanCreatesDrawer(t *testing.T) {
	// Candidate with an ID cannot exist without a property drawer; simulate a
	// drawer with only whitespace/other drawer layout where the existing empty
	// KIND property is replaced.
	content := "* TODO 候选任务\n:PROPERTIES:\n:ID: cand-1\n:KIND:\n:END:\n正文\n"
	doc, err := org.Parse("work.org", []byte(content))
	if err != nil {
		t.Fatal(err)
	}
	req := promoteReq("task", "TODO")
	if r := promoteCheck(t, doc, req); r.Status != op.CheckOK {
		t.Fatalf("check = %+v", r)
	}
	plan, err := (PromoteOperation{}).Plan(doc, req)
	if err != nil {
		t.Fatal(err)
	}
	e := plan.Edits[0]
	got := applyToString(content, []struct {
		start, end int
		repl       string
	}{{e.StartByte, e.EndByte, string(e.Replacement)}})
	doc2, err := org.Parse("work.org", []byte(got))
	if err != nil {
		t.Fatal(err)
	}
	node, _ := op.FindUniqueNode(doc2, "cand-1")
	if node.Kind != "task" || !contains(got, ":ID: cand-1") {
		t.Fatalf("node = %+v\n%s", node, got)
	}
}

func TestPromoteProjectCandidate(t *testing.T) {
	content := "* PROJ 候选项目\n:PROPERTIES:\n:ID: cand-1\n:END:\n"
	doc, err := org.Parse("work.org", []byte(content))
	if err != nil {
		t.Fatal(err)
	}
	req := promoteReq("project", "PROJ")
	if r := promoteCheck(t, doc, req); r.Status != op.CheckOK {
		t.Fatalf("check = %+v", r)
	}
	plan, err := (PromoteOperation{}).Plan(doc, req)
	if err != nil {
		t.Fatal(err)
	}
	e := plan.Edits[0]
	got := applyToString(content, []struct {
		start, end int
		repl       string
	}{{e.StartByte, e.EndByte, string(e.Replacement)}})
	doc2, err := org.Parse("work.org", []byte(got))
	if err != nil {
		t.Fatal(err)
	}
	node, _ := op.FindUniqueNode(doc2, "cand-1")
	if node.Kind != "project" || node.TodoKeyword != "PROJ" {
		t.Fatalf("node = %+v", node)
	}
}

func contains(s, sub string) bool {
	for i := 0; i+len(sub) <= len(s); i++ {
		if s[i:i+len(sub)] == sub {
			return true
		}
	}
	return false
}

func TestPromoteMissingIDGeneratesUUIDAndDrawer(t *testing.T) {
	content := "* TODO 无 ID 候选\nSCHEDULED: <2026-12-23 Wed>\n正文\n"
	doc, err := org.Parse("work.org", []byte(content))
	if err != nil {
		t.Fatal(err)
	}
	seq := 0
	params, _ := json.Marshal(map[string]string{"kind": "task"})
	pre, _ := json.Marshal(map[string]string{"expectedState": "TODO"})
	req := op.Request{
		Target:        op.Target{Kind: "node", NodeSeq: &seq},
		Params:        params,
		Preconditions: pre,
	}
	if r := promoteCheck(t, doc, req); r.Status != op.CheckOK {
		t.Fatalf("check missing id = %+v", r)
	}
	plan, err := (PromoteOperation{}).Plan(doc, req)
	if err != nil {
		t.Fatal(err)
	}
	if len(plan.Edits) != 1 {
		t.Fatalf("edits = %+v", plan.Edits)
	}
	e := plan.Edits[0]
	got := applyToString(content, []struct {
		start, end int
		repl       string
	}{{e.StartByte, e.EndByte, string(e.Replacement)}})
	doc2, err := org.Parse("work.org", []byte(got))
	if err != nil {
		t.Fatal(err)
	}
	node := doc2.Nodes[0]
	if node.Kind != "task" || node.OrgID == "" || !contains(got, ":KIND: task") ||
		!contains(got, "SCHEDULED: <2026-12-23 Wed>") || !contains(got, "正文") {
		t.Fatalf("promoted missing-id node = %+v\n%s", node, got)
	}
	if !contains(got, ":ID: "+node.OrgID) {
		t.Fatalf("missing generated ID property:\n%s", got)
	}
	// UUID shape: 8-4-4-4-12 hex.
	if len(node.OrgID) != 36 || node.OrgID[8] != '-' || node.OrgID[13] != '-' || node.OrgID[18] != '-' || node.OrgID[23] != '-' {
		t.Fatalf("generated ID is not UUID: %q", node.OrgID)
	}
}

func TestPromoteMissingIDExistingEmptyProperties(t *testing.T) {
	content := "* TODO 候选\n:PROPERTIES:\n:ID:\n:END:\n正文\n"
	doc, err := org.Parse("work.org", []byte(content))
	if err != nil {
		t.Fatal(err)
	}
	seq := 0
	params, _ := json.Marshal(map[string]string{"kind": "project"})
	pre, _ := json.Marshal(map[string]string{"expectedState": "TODO"})
	req := op.Request{Target: op.Target{Kind: "node", NodeSeq: &seq}, Params: params, Preconditions: pre}
	// TODO state is invalid for project candidate; use a PROJ fixture instead.
	if r := promoteCheck(t, doc, req); r.Status != op.CheckPreconditionMismatch {
		t.Fatalf("project on TODO should reject: %+v", r)
	}
	content = "* PROJ 候选\n:PROPERTIES:\n:ID:\n:END:\n正文\n"
	doc, _ = org.Parse("work.org", []byte(content))
	params, _ = json.Marshal(map[string]string{"kind": "project"})
	pre, _ = json.Marshal(map[string]string{"expectedState": "PROJ"})
	req = op.Request{Target: op.Target{Kind: "node", NodeSeq: &seq}, Params: params, Preconditions: pre}
	if r := promoteCheck(t, doc, req); r.Status != op.CheckOK {
		t.Fatalf("check = %+v", r)
	}
	plan, err := (PromoteOperation{}).Plan(doc, req)
	if err != nil {
		t.Fatal(err)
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
	got := applyToString(content, es)
	doc2, err := org.Parse("work.org", []byte(got))
	if err != nil {
		t.Fatal(err)
	}
	node := doc2.Nodes[0]
	if node.Kind != "project" || node.OrgID == "" || !contains(got, ":KIND: project") || !contains(got, "正文") {
		t.Fatalf("node = %+v content:\n%s", node, got)
	}
}
