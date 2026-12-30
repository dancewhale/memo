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

// CompleteOpID is the prototype task completion operation identifier.
const CompleteOpID = "task.complete"

// CompleteOperation changes a formal task's TODO keyword to DONE (D88, D128).
type CompleteOperation struct{}

func (CompleteOperation) ID() string { return CompleteOpID }

type completeParams struct {
	ExpectedState string `json:"expectedState"`
}

func completeExpectedState(req op.Request) string {
	var p completeParams
	if len(req.Preconditions) > 0 {
		if json.Unmarshal(req.Preconditions, &p) == nil && p.ExpectedState != "" {
			return p.ExpectedState
		}
	}
	p = completeParams{}
	if len(req.Params) > 0 {
		_ = json.Unmarshal(req.Params, &p)
	}
	return p.ExpectedState
}

func (CompleteOperation) Check(doc *org.Document, req op.Request) op.CheckResult {
	node, st := op.FindUniqueNode(doc, req.Target.OrgID)
	if st != op.CheckOK {
		return op.CheckResult{Status: st}
	}
	kind := strings.ToLower(strings.TrimSpace(node.Kind))
	if kind != "task" {
		return op.CheckResult{
			Status:   op.CheckPreconditionMismatch,
			Field:    "KIND",
			Expected: "task",
			Actual:   node.Kind,
		}
	}
	state := node.TodoKeyword
	if state == "DONE" {
		return op.CheckResult{Status: op.CheckAlreadyDone}
	}
	expected := completeExpectedState(req)
	if expected == "" {
		// D88/D131: expectedState is a required precondition for task.complete.
		return op.CheckResult{
			Status:   op.CheckPreconditionMismatch,
			Field:    "expectedState",
			Expected: "non-empty TODO state",
			Actual:   "",
		}
	}
	if state != expected {
		return op.CheckResult{
			Status:   op.CheckPreconditionMismatch,
			Field:    "TODO",
			Expected: expected,
			Actual:   state,
		}
	}
	if state == "" || state == "PROJ" {
		return op.CheckResult{
			Status:   op.CheckPreconditionMismatch,
			Field:    "TODO",
			Expected: expected,
			Actual:   state,
		}
	}
	return op.CheckResult{Status: op.CheckOK}
}

func (CompleteOperation) Compare(orig, cur *org.Document, req op.Request) op.CompareResult {
	return op.CompareByFields(orig, cur, req, []string{"title", "kind", "todoKeyword"})
}

func (CompleteOperation) Plan(doc *org.Document, req op.Request) (op.PlanResult, error) {
	node, st := op.FindUniqueNode(doc, req.Target.OrgID)
	if st != op.CheckOK {
		return op.PlanResult{}, errors.New("task complete: " + string(st))
	}
	if node.TodoRange.End <= node.TodoRange.Start || node.TodoRange.End > len(doc.Content) {
		return op.PlanResult{}, errors.New("task complete: missing TODO keyword range")
	}
	if string(doc.Content[node.TodoRange.Start:node.TodoRange.End]) != node.TodoKeyword {
		return op.PlanResult{}, errors.New("task complete: TODO keyword range mismatch")
	}
	edits := []document.Edit{{
		StartByte:   node.TodoRange.Start,
		EndByte:     node.TodoRange.End,
		Replacement: []byte("DONE"),
	}}
	logEdit, err := completionLogEdit(doc, node, node.TodoKeyword, "DONE")
	if err != nil {
		return op.PlanResult{}, err
	}
	edits = append(edits, logEdit)
	sort.Slice(edits, func(i, j int) bool {
		if edits[i].StartByte != edits[j].StartByte {
			return edits[i].StartByte < edits[j].StartByte
		}
		return edits[i].EndByte < edits[j].EndByte
	})
	return op.PlanResult{Edits: edits, Description: "done"}, nil
}
