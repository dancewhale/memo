package task

import (
	"encoding/json"
	"errors"
	"strings"

	"memo/internal/document"
	"memo/internal/domain/op"
	"memo/internal/org"
)

// PromoteOpID promotes a task or project candidate by writing KIND (D50, D55).
const PromoteOpID = "node.promote"

// PromoteOperation writes KIND: task or KIND: project into a candidate node
// with an existing stable Org ID (D46, D50, D55). ID generation for candidates
// without an ID awaits the final Org ID format decision.
type PromoteOperation struct{}

func (PromoteOperation) ID() string { return PromoteOpID }

type promoteParams struct {
	Kind string `json:"kind"` // "task" or "project"
}

func parsePromoteParams(req op.Request) promoteParams {
	var p promoteParams
	if len(req.Params) > 0 {
		_ = json.Unmarshal(req.Params, &p)
	}
	return p
}

func promoteExpectedState(req op.Request) string {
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

func (PromoteOperation) Check(doc *org.Document, req op.Request) op.CheckResult {
	node, st := op.FindUniqueNode(doc, req.Target.OrgID)
	if st != op.CheckOK {
		return op.CheckResult{Status: st}
	}
	want := strings.ToLower(strings.TrimSpace(parsePromoteParams(req).Kind))
	if want != "task" && want != "project" {
		return op.CheckResult{
			Status:   op.CheckPreconditionMismatch,
			Field:    "kind",
			Expected: "task or project",
			Actual:   want,
		}
	}
	existing := strings.ToLower(strings.TrimSpace(node.Kind))
	if existing != "" {
		if existing == want {
			return op.CheckResult{Status: op.CheckAlreadyDone}
		}
		return op.CheckResult{
			Status:   op.CheckPreconditionMismatch,
			Field:    "KIND",
			Expected: "",
			Actual:   node.Kind,
		}
	}
	state := node.TodoKeyword
	expected := promoteExpectedState(req)
	if expected == "" {
		return op.CheckResult{
			Status:   op.CheckPreconditionMismatch,
			Field:    "expectedState",
			Expected: "non-empty Org state",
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
	switch want {
	case "task":
		if !isTaskState(state) {
			return op.CheckResult{
				Status:   op.CheckPreconditionMismatch,
				Field:    "TODO",
				Expected: "task TODO state",
				Actual:   state,
			}
		}
	case "project":
		if state != "PROJ" {
			return op.CheckResult{
				Status:   op.CheckPreconditionMismatch,
				Field:    "TODO",
				Expected: "PROJ",
				Actual:   state,
			}
		}
	}
	return op.CheckResult{Status: op.CheckOK}
}

func (PromoteOperation) Compare(orig, cur *org.Document, req op.Request) op.CompareResult {
	return op.CompareByFields(orig, cur, req, []string{"title", "kind", "todoKeyword"})
}

func (PromoteOperation) Plan(doc *org.Document, req op.Request) (op.PlanResult, error) {
	node, st := op.FindUniqueNode(doc, req.Target.OrgID)
	if st != op.CheckOK {
		return op.PlanResult{}, errors.New("node promote: " + string(st))
	}
	want := strings.ToLower(strings.TrimSpace(parsePromoteParams(req).Kind))
	if want != "task" && want != "project" {
		return op.PlanResult{}, errors.New("node promote: invalid kind")
	}
	content := doc.Content
	// If an empty KIND property already exists, replace its line value.
	for _, p := range node.Properties {
		if strings.EqualFold(p.Key, "KIND") {
			start, end := p.Range.Start, p.Range.End
			if start < 0 || end > len(content) || start > end {
				return op.PlanResult{}, errors.New("node promote: invalid property range")
			}
			line := string(content[start:end])
			colon := strings.IndexByte(line, ':')
			indent := ""
			if colon > 0 {
				indent = line[:colon]
			}
			replacement := indent + ":" + p.Key + ": " + want
			return op.PlanResult{
				Edits: []document.Edit{{
					StartByte: start, EndByte: end, Replacement: []byte(replacement),
				}},
				Description: "promoted",
			}, nil
		}
	}
	// Append to an existing non-empty property drawer before :END:.
	if len(node.Properties) > 0 {
		last := node.Properties[len(node.Properties)-1]
		pos := last.Range.End
		if pos < 0 || pos > len(content) {
			return op.PlanResult{}, errors.New("node promote: invalid property position")
		}
		return op.PlanResult{
			Edits: []document.Edit{{
				StartByte: pos, EndByte: pos,
				Replacement: []byte("\n:KIND: " + want),
			}},
			Description: "promoted",
		}, nil
	}
	// Find an empty PROPERTIES drawer in the node direct section.
	headingNext := nextLineOffset(content, node.HeadingRange.End)
	directLimit := node.DirectBodyRange.Start
	if directLimit < headingNext {
		directLimit = node.SubtreeRange.End
	}
	if pos, ok := findDrawerStart(content, headingNext, directLimit); ok {
		insertAt := nextLineOffset(content, pos)
		return op.PlanResult{
			Edits: []document.Edit{{
				StartByte: insertAt, EndByte: insertAt,
				Replacement: []byte(":KIND: " + want + "\n"),
			}},
			Description: "promoted",
		}, nil
	}
	// No property drawer: insert one after the heading and optional planning line.
	insertAt := headingNext
	if insertAt > len(content) {
		insertAt = len(content)
	}
	// Skip a planning line directly after the heading.
	if p, ok := planningLineAt(content, insertAt); ok {
		insertAt = p
	}
	text := ":PROPERTIES:\n:KIND: " + want + "\n:END:\n"
	if insertAt > 0 && insertAt <= len(content) && content[insertAt-1] != '\n' {
		text = "\n" + text
	}
	return op.PlanResult{
		Edits: []document.Edit{{
			StartByte: insertAt, EndByte: insertAt, Replacement: []byte(text),
		}},
		Description: "promoted",
	}, nil
}

// nextLineOffset returns the byte offset of the next line after the line
// containing pos (exclusive of the line's content), or len(content).
func nextLineOffset(content []byte, pos int) int {
	if pos < 0 {
		pos = 0
	}
	if pos > len(content) {
		return len(content)
	}
	for i := pos; i < len(content); i++ {
		if content[i] == '\n' {
			return i + 1
		}
	}
	return len(content)
}

func findDrawerStart(content []byte, start, end int) (int, bool) {
	if start < 0 || end > len(content) || start > end {
		return 0, false
	}
	i := start
	for i < end {
		lineEnd := i
		for lineEnd < end && content[lineEnd] != '\n' {
			lineEnd++
		}
		line := strings.TrimSpace(string(content[i:lineEnd]))
		if strings.EqualFold(line, ":PROPERTIES:") {
			return i, true
		}
		if lineEnd >= end {
			break
		}
		i = lineEnd + 1
	}
	return 0, false
}

func planningLineAt(content []byte, pos int) (int, bool) {
	if pos < 0 || pos >= len(content) {
		return 0, false
	}
	end := pos
	for end < len(content) && content[end] != '\n' {
		end++
	}
	line := strings.ToUpper(strings.TrimSpace(string(content[pos:end])))
	if strings.HasPrefix(line, "SCHEDULED:") || strings.HasPrefix(line, "DEADLINE:") ||
		strings.HasPrefix(line, "CLOSED:") {
		return nextLineOffset(content, end), true
	}
	return 0, false
}
