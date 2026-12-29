package relation

import (
	"context"
	"testing"

	"memo/internal/index"
)

const relFixture = `* 问题一
:PROPERTIES:
:ID: q-001
:KIND: question
:END:
* 实验日志
:PROPERTIES:
:ID: log-1
:KIND: worklog
:END:
[[memo-material-for:id:q-001][问题一]] 与 [[memo-supports:id:q-001]]
[[memo-material-for:id:missing-id]] [[id:q-001][普通引用]]
`

func buildRelDataset(t *testing.T, extra string) *index.Service {
	t.Helper()
	ctx := context.Background()
	svc := index.NewService(index.NewMemoryStore())
	if _, err := svc.Update(ctx, index.SourceInput{RealPath: "/a.org", Content: []byte(relFixture + extra)}); err != nil {
		t.Fatal(err)
	}
	return svc
}

func TestRelationQueryIncomingOutgoingAndFilter(t *testing.T) {
	svc := buildRelDataset(t, "")
	ds, err := svc.Dataset(context.Background())
	if err != nil {
		t.Fatal(err)
	}
	in := Query(ds, QueryParams{OrgID: "q-001", Direction: "incoming"})
	if len(in) != 2 {
		t.Fatalf("incoming = %+v", in)
	}
	for _, it := range in {
		if it.Direction != "incoming" || it.Source.OrgID != "log-1" || it.TargetStatus != "ok" || it.Target == nil || it.Target.OrgID != "q-001" {
			t.Fatalf("incoming item = %+v", it)
		}
	}
	if len(Query(ds, QueryParams{OrgID: "q-001", Direction: "incoming", Relation: "memo-material-for"})) != 1 {
		t.Fatal("relation filter failed")
	}
	out := Query(ds, QueryParams{OrgID: "log-1", Direction: "outgoing"})
	if len(out) != 3 {
		t.Fatalf("outgoing = %+v", out)
	}
	// Find missing target item and plain id ignored.
	foundMissing := false
	materialCount := 0
	for _, it := range out {
		if it.TargetOrgID == "missing-id" && it.TargetStatus == "missing" {
			foundMissing = true
		}
		if it.Relation == "memo-material-for" && it.TargetOrgID == "q-001" {
			materialCount++
		}
		if it.Relation == "id" {
			t.Fatal("plain id link must not be treated as semantic relation")
		}
	}
	if !foundMissing || materialCount != 1 {
		t.Fatalf("outgoing items = %+v", out)
	}
	// Unknown memo- type is not a confirmed relation (D62).
	extra := "* 其他\n:PROPERTIES:\n:ID: n-1\n:KIND: note\n:END:\n[[memo-unknown:id:q-001]]\n"
	svc2 := index.NewService(index.NewMemoryStore())
	ctx := context.Background()
	if _, err := svc2.Update(ctx, index.SourceInput{RealPath: "/b.org", Content: []byte(relFixture + extra)}); err != nil {
		t.Fatal(err)
	}
	ds2, _ := svc2.Dataset(ctx)
	if got := Query(ds2, QueryParams{OrgID: "q-001", Direction: "incoming"}); len(got) != 2 {
		t.Fatalf("unknown memo relation counted: %+v", got)
	}
}

func TestRelationQueryAmbiguousTargetAndEmpty(t *testing.T) {
	extra := "* 重复问题\n:PROPERTIES:\n:ID: q-001\n:KIND: question\n:END:\n"
	svc := buildRelDataset(t, extra)
	ds, _ := svc.Dataset(context.Background())
	in := Query(ds, QueryParams{OrgID: "q-001", Direction: "incoming"})
	if len(in) == 0 || in[0].TargetStatus != "ambiguous" || in[0].Target != nil {
		t.Fatalf("ambiguous incoming = %+v", in)
	}
	if got := Query(ds, QueryParams{OrgID: ""}); len(got) != 0 {
		t.Fatalf("empty query = %+v", got)
	}
	if got := Query(ds, QueryParams{OrgID: "none", Direction: "both"}); got == nil || len(got) != 0 {
		t.Fatalf("no result = %+v", got)
	}
}
