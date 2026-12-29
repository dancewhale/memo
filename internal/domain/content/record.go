// Package content computes Direct, Record and Subtree content ranges for a
// node according to the business Kind boundaries (D56–D58, D67).
package content

import (
	"errors"
	"sort"
	"strings"

	"memo/internal/org"
)

// independentRecordKinds define independent Record boundaries (D57, D58, D67).
// Unknown KIND values are treated as ordinary for now; the default policy for
// unknown kinds remains an open question.
var independentRecordKinds = map[string]bool{
	"project":  true,
	"task":     true,
	"worklog":  true,
	"journal":  true,
	"question": true,
	"judgment": true,
	"note":     true,
}

// ExcludedRecord describes an independent descendant record excluded from a
// parent's Record range.
type ExcludedRecord struct {
	NodeSeq int           `json:"nodeSeq"`
	OrgID   string        `json:"orgId,omitempty"`
	Kind    string        `json:"kind"`
	Title   string        `json:"title"`
	Range   org.ByteRange `json:"range"`
}

// Result holds the three content views for a node.
type Result struct {
	NodeSeq  int              `json:"nodeSeq"`
	Direct   org.ByteRange    `json:"direct"`
	Record   []org.ByteRange  `json:"record"`
	Subtree  org.ByteRange    `json:"subtree"`
	Excluded []ExcludedRecord `json:"excluded,omitempty"`
}

func isIndependent(n org.Node) bool {
	return independentRecordKinds[strings.ToLower(strings.TrimSpace(n.Kind))]
}

// ComputeRange returns the content ranges for the node identified by its
// document sequence number.
func ComputeRange(doc *org.Document, targetSeq int) (Result, error) {
	if doc == nil || targetSeq < 0 || targetSeq >= len(doc.Nodes) {
		return Result{}, errors.New("content: node not found")
	}
	target := doc.Nodes[targetSeq]
	res := Result{
		NodeSeq: targetSeq,
		Direct:  target.DirectBodyRange,
		Subtree: target.SubtreeRange,
	}
	var intervals []org.ByteRange
	var excluded []ExcludedRecord

	var walk func(node org.Node, includeSelfHeading bool)
	walk = func(node org.Node, includeSelfHeading bool) {
		if includeSelfHeading {
			start := node.HeadingRange.Start
			end := node.DirectBodyRange.End
			if end < start {
				end = start
			}
			intervals = append(intervals, org.ByteRange{Start: start, End: end})
		} else if node.DirectBodyRange.Start < node.DirectBodyRange.End {
			intervals = append(intervals, node.DirectBodyRange)
		}
		for _, childSeq := range node.ChildSeqs {
			if childSeq < 0 || childSeq >= len(doc.Nodes) {
				continue
			}
			child := doc.Nodes[childSeq]
			if isIndependent(child) {
				excluded = append(excluded, ExcludedRecord{
					NodeSeq: child.Seq,
					OrgID:   child.OrgID,
					Kind:    strings.ToLower(strings.TrimSpace(child.Kind)),
					Title:   child.Title,
					Range:   child.SubtreeRange,
				})
				continue
			}
			// Ordinary subsection (including no-KIND candidates and nodes with
			// only an Org ID): include its heading and body, then recurse.
			walk(child, true)
		}
	}
	walk(target, false)
	// Merge adjacent/overlapping intervals and sort.
	sort.Slice(intervals, func(i, j int) bool {
		if intervals[i].Start != intervals[j].Start {
			return intervals[i].Start < intervals[j].Start
		}
		return intervals[i].End < intervals[j].End
	})
	merged := make([]org.ByteRange, 0, len(intervals))
	for _, iv := range intervals {
		if iv.Start == iv.End && len(merged) == 0 {
			// Keep empty direct body only when there is no other content.
			merged = append(merged, iv)
			continue
		}
		if iv.Start == iv.End {
			continue
		}
		if n := len(merged); n > 0 && iv.Start <= merged[n-1].End {
			if iv.End > merged[n-1].End {
				merged[n-1].End = iv.End
			}
			continue
		}
		merged = append(merged, iv)
	}
	if merged == nil {
		merged = []org.ByteRange{}
	}
	sort.Slice(excluded, func(i, j int) bool { return excluded[i].Range.Start < excluded[j].Range.Start })
	res.Record = merged
	res.Excluded = excluded
	return res, nil
}
