package task_test

import (
	"testing"

	"memo/internal/domain/task"
)

func TestDuplicateOrgIDAndUnknownKindDiagnostics(t *testing.T) {
	gtd := `* 项目一
:PROPERTIES:
:ID: dup-1
:KIND: project
:END:
** TODO 任务一
:PROPERTIES:
:ID: dup-1
:KIND: task
:END:
** 未知类型节点
:PROPERTIES:
:ID: weird-1
:KIND: weird
:END:
** 普通节点
:PROPERTIES:
:ID: normal-1
:END:
`
	ds := buildDataset(t, map[string]string{"/gtd.org": gtd})
	ix := task.Build(ds)
	var dupCount, unknownCount int
	var dupSeqs []int
	for _, d := range ix.Diagnostics {
		switch d.Code {
		case "duplicate-org-id":
			dupCount++
			if d.OrgID != "dup-1" || d.RealPath != "/gtd.org" {
				t.Fatalf("duplicate diagnostic = %+v", d)
			}
			dupSeqs = append(dupSeqs, d.NodeSeq)
		case "unknown-kind":
			unknownCount++
			if d.OrgID != "weird-1" || d.NodeSeq != 2 {
				t.Fatalf("unknown kind diagnostic = %+v", d)
			}
		}
	}
	if dupCount != 2 || len(dupSeqs) != 2 || dupSeqs[0] != 0 || dupSeqs[1] != 1 {
		t.Fatalf("duplicate diagnostics = %+v", ix.Diagnostics)
	}
	if unknownCount != 1 {
		t.Fatalf("unknown kind diagnostics = %+v", ix.Diagnostics)
	}
}
