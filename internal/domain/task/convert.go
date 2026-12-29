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

// ConvertToProjectOpID converts a formal task in place to a formal project
// (D53, D54, D55): KIND task -> project, TODO state -> PROJ, clear NEXT.
const ConvertToProjectOpID = "task.convert-project"

// ConvertToProjectOperation implements task-to-project conversion.
type ConvertToProjectOperation struct{}

func (ConvertToProjectOperation) ID() string { return ConvertToProjectOpID }

func convertExpectedState(req op.Request) string {
	var p struct {
		ExpectedState string `json:"expectedState"`
	}
	if len(req.Preconditions) > 0 {
		if json.Unmarshal(req.Preconditions, &p) == nil && p.ExpectedState != "" {
			return p.ExpectedState
		}
	}
	p = struct {
		ExpectedState string `json:"expectedState"`
	}{}
	if len(req.Params) > 0 {
		_ = json.Unmarshal(req.Params, &p)
	}
	return p.ExpectedState
}

func (ConvertToProjectOperation) Check(doc *org.Document, req op.Request) op.CheckResult {
	node, st := op.FindUniqueNode(doc, req.Target.OrgID)
	if st != op.CheckOK {
		return op.CheckResult{Status: st}
	}
	kind := strings.ToLower(strings.TrimSpace(node.Kind))
	if kind == "project" {
		return op.CheckResult{Status: op.CheckAlreadyDone}
	}
	if kind != "task" {
		return op.CheckResult{
			Status:   op.CheckPreconditionMismatch,
			Field:    "KIND",
			Expected: "task",
			Actual:   node.Kind,
		}
	}
	state := node.TodoKeyword
	expected := convertExpectedState(req)
	if expected == "" {
		return op.CheckResult{
			Status:   op.CheckPreconditionMismatch,
			Field:    "expectedState",
			Expected: "non-empty TODO state",
			Actual:   "",
		}
	}
	if state != expected || state == "PROJ" {
		return op.CheckResult{
			Status:   op.CheckPreconditionMismatch,
			Field:    "TODO",
			Expected: expected,
			Actual:   state,
		}
	}
	// D53: a formal task ancestor would be violated after conversion.
	for cur := node; cur.ParentSeq >= 0; {
		parent := doc.Nodes[cur.ParentSeq]
		if strings.ToLower(strings.TrimSpace(parent.Kind)) == "task" {
			return op.CheckResult{
				Status:   op.CheckPreconditionMismatch,
				Field:    "ancestor",
				Expected: "no formal task ancestor",
				Actual:   parent.OrgID,
			}
		}
		cur = parent
	}
	// Reject conversion if a formal project already exists below this task
	// (invalid hierarchy that conversion must not deepen).
	for i := range doc.Nodes {
		d := doc.Nodes[i]
		if d.Seq == node.Seq {
			continue
		}
		if strings.ToLower(strings.TrimSpace(d.Kind)) == "project" && isDescendant(doc, d.Seq, node.Seq) {
			return op.CheckResult{
				Status:   op.CheckPreconditionMismatch,
				Field:    "descendant",
				Expected: "no formal project descendant",
				Actual:   d.OrgID,
			}
		}
	}
	return op.CheckResult{Status: op.CheckOK}
}

func isDescendant(doc *org.Document, seq, ancestor int) bool {
	for seq >= 0 && seq < len(doc.Nodes) {
		if doc.Nodes[seq].ParentSeq == ancestor {
			return true
		}
		seq = doc.Nodes[seq].ParentSeq
	}
	return false
}

func (ConvertToProjectOperation) Compare(orig, cur *org.Document, req op.Request) op.CompareResult {
	return op.CompareByFields(orig, cur, req, []string{"title", "kind", "todoKeyword"})
}

func (ConvertToProjectOperation) Plan(doc *org.Document, req op.Request) (op.PlanResult, error) {
	node, st := op.FindUniqueNode(doc, req.Target.OrgID)
	if st != op.CheckOK {
		return op.PlanResult{}, errors.New("task convert: " + string(st))
	}
	content := doc.Content
	if node.TodoRange.End <= node.TodoRange.Start || node.TodoRange.End > len(content) ||
		string(content[node.TodoRange.Start:node.TodoRange.End]) != node.TodoKeyword {
		return op.PlanResult{}, errors.New("task convert: missing TODO keyword range")
	}
	var edits []document.Edit
	edits = append(edits, document.Edit{
		StartByte:   node.TodoRange.Start,
		EndByte:     node.TodoRange.End,
		Replacement: []byte("PROJ"),
	})
	kindFound := false
	for _, p := range node.Properties {
		if strings.EqualFold(p.Key, "KIND") {
			kindFound = true
			start, end := p.Range.Start, p.Range.End
			if start < 0 || end > len(content) || start > end {
				return op.PlanResult{}, errors.New("task convert: invalid KIND range")
			}
			line := string(content[start:end])
			indent := ""
			if colon := strings.IndexByte(line, ':'); colon > 0 {
				indent = line[:colon]
			}
			edits = append(edits, document.Edit{
				StartByte:   start,
				EndByte:     end,
				Replacement: []byte(indent + ":" + p.Key + ": project"),
			})
		}
		if strings.EqualFold(p.Key, "NEXT") {
			start, end := p.Range.Start, p.Range.End
			// Remove the whole NEXT line including its line ending.
			for end < len(content) && (content[end] == '\r' || content[end] == '\n') {
				end++
			}
			edits = append(edits, document.Edit{StartByte: start, EndByte: end})
		}
	}
	if !kindFound {
		return op.PlanResult{}, errors.New("task convert: KIND property not found")
	}
	// AVAILABLE_FROM cleanup remains open (D54 open question); it is left in
	// place and is no longer a valid project attribute.
	sort.Slice(edits, func(i, j int) bool {
		if edits[i].StartByte != edits[j].StartByte {
			return edits[i].StartByte < edits[j].StartByte
		}
		return edits[i].EndByte < edits[j].EndByte
	})
	return op.PlanResult{Edits: edits, Description: "converted"}, nil
}
