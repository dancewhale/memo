package task

import (
	"encoding/json"
	"errors"
	"sort"
	"strings"

	"memo/internal/document"
	"memo/internal/domain/op"
	"memo/internal/org"
)

// SetStateOpID changes a formal task's Org TODO state to another allowed
// task state (TODO, DOING, WAITING, DONE, CANCELLED).
const SetStateOpID = "task.set-state"

// SetStateOperation implements generic task state transitions.
type SetStateOperation struct{}

func (SetStateOperation) ID() string { return SetStateOpID }

type setStateParams struct {
	State string `json:"state"`
}

func parseSetStateParams(req op.Request) string {
	var p setStateParams
	if len(req.Params) > 0 {
		_ = json.Unmarshal(req.Params, &p)
	}
	return strings.ToUpper(strings.TrimSpace(p.State))
}

func setStateExpected(req op.Request) string {
	var p struct {
		ExpectedState string `json:"expectedState"`
	}
	if len(req.Preconditions) > 0 {
		if json.Unmarshal(req.Preconditions, &p) == nil && p.ExpectedState != "" {
			return strings.ToUpper(strings.TrimSpace(p.ExpectedState))
		}
	}
	p = struct {
		ExpectedState string `json:"expectedState"`
	}{}
	if len(req.Params) > 0 {
		_ = json.Unmarshal(req.Params, &p)
	}
	return strings.ToUpper(strings.TrimSpace(p.ExpectedState))
}

func validTaskState(s string) bool {
	switch s {
	case "TODO", "DOING", "WAITING", "DONE", "CANCELLED":
		return true
	}
	return false
}

func (SetStateOperation) Check(doc *org.Document, req op.Request) op.CheckResult {
	node, st := op.FindUniqueNode(doc, req.Target.OrgID)
	if st != op.CheckOK {
		return op.CheckResult{Status: st}
	}
	kind := strings.ToLower(strings.TrimSpace(node.Kind))
	if kind != "task" {
		return op.CheckResult{
			Status: op.CheckPreconditionMismatch, Field: "KIND", Expected: "task", Actual: node.Kind,
		}
	}
	want := parseSetStateParams(req)
	if !validTaskState(want) {
		return op.CheckResult{
			Status: op.CheckPreconditionMismatch, Field: "state",
			Expected: "TODO|DOING|WAITING|DONE|CANCELLED", Actual: want,
		}
	}
	state := node.TodoKeyword
	expected := setStateExpected(req)
	if expected == "" {
		return op.CheckResult{
			Status: op.CheckPreconditionMismatch, Field: "expectedState",
			Expected: "non-empty TODO state", Actual: "",
		}
	}
	if state != expected {
		return op.CheckResult{
			Status: op.CheckPreconditionMismatch, Field: "TODO", Expected: expected, Actual: state,
		}
	}
	if state == "" || state == "PROJ" {
		return op.CheckResult{
			Status: op.CheckPreconditionMismatch, Field: "TODO", Expected: expected, Actual: state,
		}
	}
	if state == want {
		return op.CheckResult{Status: op.CheckAlreadyDone}
	}
	return op.CheckResult{Status: op.CheckOK}
}

func (SetStateOperation) Compare(orig, cur *org.Document, req op.Request) op.CompareResult {
	return op.CompareByFields(orig, cur, req, []string{"title", "kind", "todoKeyword"})
}

func (SetStateOperation) Plan(doc *org.Document, req op.Request) (op.PlanResult, error) {
	node, st := op.FindUniqueNode(doc, req.Target.OrgID)
	if st != op.CheckOK {
		return op.PlanResult{}, errors.New("task set-state: " + string(st))
	}
	want := parseSetStateParams(req)
	if !validTaskState(want) {
		return op.PlanResult{}, errors.New("task set-state: invalid state")
	}
	content := doc.Content
	if node.TodoRange.End <= node.TodoRange.Start || node.TodoRange.End > len(content) ||
		string(content[node.TodoRange.Start:node.TodoRange.End]) != node.TodoKeyword {
		return op.PlanResult{}, errors.New("task set-state: missing TODO keyword range")
	}
	edits := []document.Edit{{
		StartByte:   node.TodoRange.Start,
		EndByte:     node.TodoRange.End,
		Replacement: []byte(want),
	}}
	if want == "DONE" {
		logEdit, err := completionLogEdit(doc, node, node.TodoKeyword, "DONE")
		if err != nil {
			return op.PlanResult{}, err
		}
		edits = append(edits, logEdit)
	}
	sort.Slice(edits, func(i, j int) bool {
		if edits[i].StartByte != edits[j].StartByte {
			return edits[i].StartByte < edits[j].StartByte
		}
		return edits[i].EndByte < edits[j].EndByte
	})
	return op.PlanResult{Edits: edits, Description: "state-set"}, nil
}
