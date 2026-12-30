package task_test

import (
	"context"
	"strings"
	"testing"

	"memo/internal/domain/op"
	"memo/internal/domain/task"
	"memo/internal/domain/timeline"
	"memo/internal/index"
	"memo/internal/org"
)

func applyEditList(content string, edits []struct {
	start, end int
	repl       string
}) string {
	out := content
	for i := len(edits) - 1; i >= 0; i-- {
		e := edits[i]
		out = out[:e.start] + e.repl + out[e.end:]
	}
	return out
}

func TestCompleteWritesCompletionOccurrenceIDToLogbook(t *testing.T) {
	content := `* TODO 完成任务
:PROPERTIES:
:ID: task-1
:KIND: task
:END:
正文内容
`
	doc, err := org.Parse("work.org", []byte(content))
	if err != nil {
		t.Fatal(err)
	}
	req := op.Request{
		Target:        op.Target{Kind: "node", OrgID: "task-1"},
		Preconditions: []byte(`{"expectedState":"TODO"}`),
	}
	plan, err := (task.CompleteOperation{}).Plan(doc, req)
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
	got := applyEditList(content, es)
	if !strings.Contains(got, "* DONE 完成任务") {
		t.Fatalf("state not changed:\n%s", got)
	}
	if !strings.Contains(got, `- State "DONE" from "TODO"`) || !strings.Contains(got, ":MEMO_COMPLETION_ID: ") {
		t.Fatalf("logbook completion id missing:\n%s", got)
	}
	if !strings.Contains(got, "正文内容") {
		t.Fatalf("body lost:\n%s", got)
	}
	doc2, err := org.Parse("work.org", []byte(got))
	if err != nil {
		t.Fatal(err)
	}
	n2 := doc2.Nodes[0]
	if n2.TodoKeyword != "DONE" || len(n2.LogEvents) == 0 || n2.LogEvents[len(n2.LogEvents)-1].OccurrenceID == "" {
		t.Fatalf("parsed node log events = %+v", n2.LogEvents)
	}
	occurrenceID := n2.LogEvents[len(n2.LogEvents)-1].OccurrenceID

	// Timeline exposes the stored occurrence ID and uses it as the dedup key.
	svc := index.NewService(index.NewMemoryStore())
	if _, err := svc.Update(context.Background(), index.SourceInput{RealPath: "/work.org", Content: []byte(got)}); err != nil {
		t.Fatal(err)
	}
	ds, err := svc.Dataset(context.Background())
	if err != nil {
		t.Fatal(err)
	}
	ix := timeline.Build(ds, nil)
	if len(ix.Completions) != 1 {
		t.Fatalf("completions = %+v", ix.Completions)
	}
	ce := ix.Completions[0]
	if ce.OccurrenceID != occurrenceID || ce.Key != occurrenceID || ce.Synthetic {
		t.Fatalf("completion event = %+v", ce)
	}
}

func TestSetStateDONEAlsoWritesOccurrenceID(t *testing.T) {
	content := "* DOING 任务\n:PROPERTIES:\n:ID: task-1\n:KIND: task\n:END:\n"
	doc, _ := org.Parse("work.org", []byte(content))
	req := op.Request{
		Target:        op.Target{Kind: "node", OrgID: "task-1"},
		Params:        []byte(`{"state":"DONE"}`),
		Preconditions: []byte(`{"expectedState":"DOING"}`),
	}
	plan, err := (task.SetStateOperation{}).Plan(doc, req)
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
	got := applyEditList(content, es)
	if !strings.Contains(got, `- State "DONE" from "DOING"`) || !strings.Contains(got, ":MEMO_COMPLETION_ID: ") {
		t.Fatalf("set-state DONE log missing:\n%s", got)
	}
}
