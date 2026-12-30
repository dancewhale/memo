package task

import (
	"crypto/rand"
	"encoding/hex"
	"encoding/json"
	"errors"
	"fmt"
	"strings"

	"memo/internal/document"
	"memo/internal/domain/op"
	"memo/internal/org"
)

// PromoteOpID promotes a task or project candidate by writing KIND (D50, D55).
const PromoteOpID = "node.promote"

// PromoteOperation writes KIND: task or KIND: project into a candidate node
// (D46, D50, D55, D134). A candidate without an Org ID is targeted by its
// bounded NodeSeq and receives a newly generated UUID plus KIND in the same
// source-preserving edit.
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
	node, st := op.FindNode(doc, req.Target)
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
	node, st := op.FindNode(doc, req.Target)
	if st != op.CheckOK {
		return op.PlanResult{}, errors.New("node promote: " + string(st))
	}
	want := strings.ToLower(strings.TrimSpace(parsePromoteParams(req).Kind))
	if want != "task" && want != "project" {
		return op.PlanResult{}, errors.New("node promote: invalid kind")
	}
	content := doc.Content
	if strings.TrimSpace(node.OrgID) == "" {
		id, err := generateUniqueUUID(doc)
		if err != nil {
			return op.PlanResult{}, err
		}
		edits, err := planPromoteWithID(content, node, want, id)
		if err != nil {
			return op.PlanResult{}, err
		}
		return op.PlanResult{Edits: edits, Description: "promoted"}, nil
	}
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

// generateUniqueUUID returns a random RFC 4122 version 4 UUID that does not
// collide with any Org ID in the parsed document (D134).
func generateUniqueUUID(doc *org.Document) (string, error) {
	existing := make(map[string]bool, len(doc.Nodes))
	for _, n := range doc.Nodes {
		if n.OrgID != "" {
			existing[n.OrgID] = true
		}
		for _, ev := range n.LogEvents {
			if ev.OccurrenceID != "" {
				existing[ev.OccurrenceID] = true
			}
		}
	}
	for attempt := 0; attempt < 16; attempt++ {
		var b [16]byte
		if _, err := rand.Read(b[:]); err != nil {
			return "", fmt.Errorf("node promote: generate id: %w", err)
		}
		b[6] = (b[6] & 0x0f) | 0x40
		b[8] = (b[8] & 0x3f) | 0x80
		h := hex.EncodeToString(b[:])
		id := h[0:8] + "-" + h[8:12] + "-" + h[12:16] + "-" + h[16:20] + "-" + h[20:32]
		if !existing[id] {
			return id, nil
		}
	}
	return "", errors.New("node promote: unable to allocate unique id")
}

// propertyLineEdit replaces an existing property line with key/value,
// preserving indentation and the original key spelling.
func propertyLineEdit(content []byte, p org.Property, value string) (document.Edit, error) {
	start, end := p.Range.Start, p.Range.End
	if start < 0 || end > len(content) || start > end {
		return document.Edit{}, errors.New("node promote: invalid property range")
	}
	line := string(content[start:end])
	indent := ""
	if colon := strings.IndexByte(line, ':'); colon > 0 {
		indent = line[:colon]
	}
	return document.Edit{
		StartByte: start, EndByte: end,
		Replacement: []byte(indent + ":" + p.Key + ": " + value),
	}, nil
}

// planPromoteWithID adds a missing Org ID and KIND property in one plan.
func planPromoteWithID(content []byte, node org.Node, want, id string) ([]document.Edit, error) {
	var edits []document.Edit
	var pending []string
	var idProp, kindProp *org.Property
	for i := range node.Properties {
		p := &node.Properties[i]
		switch strings.ToUpper(strings.TrimSpace(p.Key)) {
		case "ID":
			if idProp == nil {
				idProp = p
			}
		case "KIND":
			if kindProp == nil {
				kindProp = p
			}
		}
	}
	if idProp != nil {
		e, err := propertyLineEdit(content, *idProp, id)
		if err != nil {
			return nil, err
		}
		edits = append(edits, e)
	} else {
		pending = append(pending, ":ID: "+id)
	}
	if kindProp != nil {
		e, err := propertyLineEdit(content, *kindProp, want)
		if err != nil {
			return nil, err
		}
		edits = append(edits, e)
	} else {
		pending = append(pending, ":KIND: "+want)
	}
	if len(pending) == 0 {
		return edits, nil
	}
	headingNext := nextLineOffset(content, node.HeadingRange.End)
	directLimit := node.DirectBodyRange.Start
	if directLimit < headingNext {
		directLimit = node.SubtreeRange.End
	}
	if len(node.Properties) > 0 {
		last := node.Properties[len(node.Properties)-1]
		pos := last.Range.End
		if pos < 0 || pos > len(content) {
			return nil, errors.New("node promote: invalid property position")
		}
		edits = append(edits, document.Edit{
			StartByte: pos, EndByte: pos,
			Replacement: []byte("\n" + strings.Join(pending, "\n")),
		})
		return edits, nil
	}
	if pos, ok := findDrawerStart(content, headingNext, directLimit); ok {
		insertAt := nextLineOffset(content, pos)
		edits = append(edits, document.Edit{
			StartByte: insertAt, EndByte: insertAt,
			Replacement: []byte(strings.Join(pending, "\n") + "\n"),
		})
		return edits, nil
	}
	insertAt := headingNext
	if insertAt > len(content) {
		insertAt = len(content)
	}
	if p, ok := planningLineAt(content, insertAt); ok {
		insertAt = p
	}
	text := ":PROPERTIES:\n" + strings.Join(pending, "\n") + "\n:END:\n"
	if insertAt > 0 && insertAt <= len(content) && content[insertAt-1] != '\n' {
		text = "\n" + text
	}
	edits = append(edits, document.Edit{
		StartByte: insertAt, EndByte: insertAt, Replacement: []byte(text),
	})
	return edits, nil
}
