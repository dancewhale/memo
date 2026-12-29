// Package relation implements relation link operations (D59–D66, D128).
package relation

import (
	"encoding/json"
	"errors"
	"strings"

	"memo/internal/document"
	"memo/internal/domain/op"
	"memo/internal/org"
)

// AddLinkOpID is the prototype relation link addition operation.
const AddLinkOpID = "relation.add"

// KnownRelations are the registered semantic relation link types (D62, D64, D66).
var KnownRelations = map[string]bool{
	"memo-material-for": true,
	"memo-supports":     true,
	"memo-counters":     true,
	"memo-judgment-for": true,
}

// AddLinkOperation appends a `[[memo-<relation>:id:<target>]]` link to a
// source node's direct body (D64, D66).
type AddLinkOperation struct{}

func (AddLinkOperation) ID() string { return AddLinkOpID }

type addLinkParams struct {
	Relation    string `json:"relation"`
	TargetOrgID string `json:"targetOrgId"`
	Description string `json:"description,omitempty"`
}

func parseAddLinkParams(req op.Request) addLinkParams {
	var p addLinkParams
	if len(req.Params) > 0 {
		_ = json.Unmarshal(req.Params, &p)
	}
	return p
}

func validParams(p addLinkParams) bool {
	return KnownRelations[p.Relation] && strings.TrimSpace(p.TargetOrgID) != "" &&
		!strings.ContainsAny(p.Description, "[]")
}

func (AddLinkOperation) Check(doc *org.Document, req op.Request) op.CheckResult {
	node, st := op.FindUniqueNode(doc, req.Target.OrgID)
	if st != op.CheckOK {
		return op.CheckResult{Status: st}
	}
	p := parseAddLinkParams(req)
	if !validParams(p) {
		return op.CheckResult{
			Status:   op.CheckPreconditionMismatch,
			Field:    "params",
			Expected: "known relation and targetOrgId",
			Actual:   p.Relation,
		}
	}
	for _, l := range doc.Links {
		if l.NodeSeq == node.Seq && l.Protocol == p.Relation &&
			l.TargetSource == "id" && l.TargetID == p.TargetOrgID {
			return op.CheckResult{Status: op.CheckDuplicate}
		}
	}
	return op.CheckResult{Status: op.CheckOK}
}

func (AddLinkOperation) Compare(orig, cur *org.Document, req op.Request) op.CompareResult {
	return op.CompareByFields(orig, cur, req, []string{"title", "kind"})
}

func (AddLinkOperation) Plan(doc *org.Document, req op.Request) (op.PlanResult, error) {
	node, st := op.FindUniqueNode(doc, req.Target.OrgID)
	if st != op.CheckOK {
		return op.PlanResult{}, errors.New("relation add: " + string(st))
	}
	p := parseAddLinkParams(req)
	if !validParams(p) {
		return op.PlanResult{}, errors.New("relation add: invalid params")
	}
	link := "[[" + p.Relation + ":id:" + p.TargetOrgID + "]]"
	if p.Description != "" {
		link = "[[" + p.Relation + ":id:" + p.TargetOrgID + "][" + p.Description + "]]"
	}
	content := doc.Content
	pos := node.DirectBodyRange.End
	if pos < 0 || pos > len(content) {
		return op.PlanResult{}, errors.New("relation add: invalid insertion offset")
	}
	var sb strings.Builder
	if pos > 0 && content[pos-1] != '\n' {
		sb.WriteByte('\n')
	}
	sb.WriteString(link)
	sb.WriteByte('\n')
	return op.PlanResult{
		Edits: []document.Edit{{
			StartByte:   pos,
			EndByte:     pos,
			Replacement: []byte(sb.String()),
		}},
		Description: "linked",
	}, nil
}
