package index_test

import (
	"context"
	"path/filepath"
	"reflect"
	"sort"
	"testing"

	"memo/internal/index"
	"memo/internal/model"
)

func forEachStore(t *testing.T, fn func(t *testing.T, store index.Store)) {
	t.Helper()
	t.Run("memory", func(t *testing.T) {
		fn(t, index.NewMemoryStore())
	})
	t.Run("sqlite", func(t *testing.T) {
		store, err := index.NewSQLiteStore(context.Background(), filepath.Join(t.TempDir(), "index.sqlite"))
		if err != nil {
			t.Fatal(err)
		}
		defer store.Close()
		fn(t, store)
	})
}

const docV1 = `* P1
:PROPERTIES:
:ID: p1
:KIND: project
:END:
** TODO [#A] Task :work:
:PROPERTIES:
:ID: t1
:KIND: task
:END:
SCHEDULED: <2026-12-23 Wed> DEADLINE: <2026-12-25 Fri 18:00>
:LOGBOOK:
- State "DONE" from "TODO" [2026-12-20 Sun 16:30] :MEMO_COMPLETION_ID: occ-1
CLOCK: [2026-12-20 Sun 14:00]--[2026-12-20 Sun 15:00] =>  1:00
:END:
正文 [[memo-material-for:id:q-1][问题一]] 和 [[id:x][X]]
`

const docV2 = `* P1
:PROPERTIES:
:ID: p1
:KIND: project
:END:
** DONE Task renamed
:PROPERTIES:
:ID: t1
:KIND: task
:END:
正文已改
`

func TestApplyReplaceStaleDelete(t *testing.T) {
	forEachStore(t, func(t *testing.T, store index.Store) {
		ctx := context.Background()
		svc := index.NewService(store)

		// Empty index reports not ready.
		cov, err := svc.Coverage(ctx, nil)
		if err != nil {
			t.Fatal(err)
		}
		if cov.State != model.CoverageNotReady {
			t.Fatalf("empty coverage = %+v", cov)
		}

		f, err := svc.Update(ctx, index.SourceInput{AccessPath: "/link/doc.org", RealPath: "/tmp/doc.org", Content: []byte(docV1)})
		if err != nil {
			t.Fatal(err)
		}
		if f.Status != model.StatusIndexed || f.IndexVersion != 1 || f.ContentHash == "" || f.AccessPath != "/link/doc.org" {
			t.Fatalf("file = %+v", f)
		}
		ds, err := svc.Dataset(ctx)
		if err != nil {
			t.Fatal(err)
		}
		if len(ds.Files) != 1 || len(ds.Nodes) != 2 || len(ds.Links) != 2 {
			t.Fatalf("dataset counts: files=%d nodes=%d links=%d", len(ds.Files), len(ds.Nodes), len(ds.Links))
		}
		taskNode := ds.Nodes[1]
		if taskNode.Title != "Task" || taskNode.Priority != "A" || len(taskNode.Tags) != 1 || taskNode.Tags[0] != "work" {
			t.Fatalf("task node = %+v", taskNode)
		}
		if len(taskNode.Planning.Scheduled) != 1 || len(taskNode.Planning.Deadline) != 1 || !taskNode.Planning.Deadline[0].HasTime {
			t.Fatalf("planning = %+v", taskNode.Planning)
		}
		if len(taskNode.LogEvents) != 2 || taskNode.LogEvents[1].Duration != "1:00" || taskNode.LogEvents[1].EndTimestamp == nil {
			t.Fatalf("log events = %+v", taskNode.LogEvents)
		}
		if taskNode.LogEvents[0].OccurrenceID != "occ-1" {
			t.Fatalf("occurrence id = %+v", taskNode.LogEvents[0])
		}
		if len(taskNode.Properties) != 2 || taskNode.Kind != "task" || taskNode.OrgID != "t1" {
			t.Fatalf("properties = %+v", taskNode.Properties)
		}
		if ds.Links[0].Protocol != "memo-material-for" || ds.Links[0].TargetSource != "id" || ds.Links[0].TargetID != "q-1" {
			t.Fatalf("link = %+v", ds.Links[0])
		}
		cov, _ = svc.Coverage(ctx, nil)
		if cov.State != model.CoverageComplete {
			t.Fatalf("coverage = %+v", cov)
		}

		// Replace with V2: old node/link records removed.
		f2, err := svc.Update(ctx, index.SourceInput{AccessPath: "/link/doc.org", RealPath: "/tmp/doc.org", Content: []byte(docV2)})
		if err != nil {
			t.Fatal(err)
		}
		if f2.IndexVersion != 2 || f2.ID != f.ID {
			t.Fatalf("file v2 = %+v", f2)
		}
		ds, _ = svc.Dataset(ctx)
		if len(ds.Nodes) != 2 || len(ds.Links) != 0 {
			t.Fatalf("v2 counts: nodes=%d links=%d", len(ds.Nodes), len(ds.Links))
		}
		if ds.Nodes[1].Title != "Task renamed" || ds.Nodes[1].TodoKeyword != "DONE" {
			t.Fatalf("v2 task = %+v", ds.Nodes[1])
		}

		// Parse failure retains last successful data and marks stale.
		if _, err := svc.Update(ctx, index.SourceInput{AccessPath: "/link/doc.org", RealPath: "/tmp/doc.org", Content: []byte{0xff, 0xfe}}); err == nil {
			t.Fatal("expected parse error")
		}
		file, ok, err := store.GetFile(ctx, "/tmp/doc.org")
		if err != nil || !ok {
			t.Fatal(err)
		}
		if file.Status != model.StatusStale || file.StaleReason == "" || file.ContentHash != f2.ContentHash || file.IndexVersion != 2 {
			t.Fatalf("stale file = %+v", file)
		}
		ds, _ = svc.Dataset(ctx)
		if len(ds.Nodes) != 2 || ds.Nodes[1].Title != "Task renamed" {
			t.Fatalf("stale update lost data: %+v", ds.Nodes)
		}
		cov, _ = svc.Coverage(ctx, nil)
		if cov.State != model.CoveragePartial || len(cov.IncompleteSources) != 1 || cov.IncompleteSources[0].Status != model.StatusStale {
			t.Fatalf("stale coverage = %+v", cov)
		}

		// Recovery clears stale state.
		f3, err := svc.Update(ctx, index.SourceInput{AccessPath: "/link/doc.org", RealPath: "/tmp/doc.org", Content: []byte(docV1)})
		if err != nil {
			t.Fatal(err)
		}
		if f3.Status != model.StatusIndexed || f3.IndexVersion != 3 || f3.StaleReason != "" {
			t.Fatalf("recovered file = %+v", f3)
		}

		// Confirmed deletion removes all records.
		if err := svc.Remove(ctx, "/tmp/doc.org"); err != nil {
			t.Fatal(err)
		}
		ds, _ = svc.Dataset(ctx)
		if len(ds.Files) != 0 || len(ds.Nodes) != 0 || len(ds.Links) != 0 {
			t.Fatalf("after delete: %+v", ds)
		}
		cov, _ = svc.Coverage(ctx, nil)
		if cov.State != model.CoverageNotReady {
			t.Fatalf("after delete coverage = %+v", cov)
		}
	})
}

func TestCoverageScope(t *testing.T) {
	forEachStore(t, func(t *testing.T, store index.Store) {
		ctx := context.Background()
		svc := index.NewService(store)
		if _, err := svc.Update(ctx, index.SourceInput{RealPath: "/a.org", Content: []byte(docV1)}); err != nil {
			t.Fatal(err)
		}
		// Create a stale source with no prior success.
		if err := store.MarkStale(ctx, "/b.org", "/b.org", "hash", "parse failed"); err != nil {
			t.Fatal(err)
		}
		cov, _ := svc.Coverage(ctx, nil)
		if cov.State != model.CoveragePartial || len(cov.IncompleteSources) != 1 || cov.IncompleteSources[0].RealPath != "/b.org" {
			t.Fatalf("global coverage = %+v", cov)
		}
		cov, _ = svc.Coverage(ctx, []string{"/a.org"})
		if cov.State != model.CoverageComplete {
			t.Fatalf("scoped complete = %+v", cov)
		}
		cov, _ = svc.Coverage(ctx, []string{"/a.org", "/b.org"})
		if cov.State != model.CoveragePartial || len(cov.IncompleteSources) != 1 {
			t.Fatalf("scoped partial = %+v", cov)
		}
		cov, _ = svc.Coverage(ctx, []string{"/a.org", "/missing.org"})
		if cov.State != model.CoveragePartial || len(cov.IncompleteSources) != 1 || cov.IncompleteSources[0].RealPath != "/missing.org" {
			t.Fatalf("scoped missing = %+v", cov)
		}
	})
}

func TestIncrementalEqualsFullRebuild(t *testing.T) {
	ctx := context.Background()
	incremental := index.NewService(index.NewMemoryStore())
	// Initial files.
	if _, err := incremental.Update(ctx, index.SourceInput{RealPath: "/a.org", Content: []byte(docV1)}); err != nil {
		t.Fatal(err)
	}
	if _, err := incremental.Update(ctx, index.SourceInput{RealPath: "/b.org", Content: []byte(docV2)}); err != nil {
		t.Fatal(err)
	}
	// Update a, move a node to b (remove from a + add to b), delete nothing.
	if _, err := incremental.Update(ctx, index.SourceInput{RealPath: "/a.org", Content: []byte(docV2)}); err != nil {
		t.Fatal(err)
	}
	if _, err := incremental.Update(ctx, index.SourceInput{RealPath: "/b.org", Content: []byte(docV1)}); err != nil {
		t.Fatal(err)
	}
	// Parse failure then delete and re-add.
	if _, err := incremental.Update(ctx, index.SourceInput{RealPath: "/a.org", Content: []byte{0xff}}); err == nil {
		t.Fatal("expected error")
	}
	if err := incremental.Remove(ctx, "/a.org"); err != nil {
		t.Fatal(err)
	}

	rebuiltStore, err := index.NewSQLiteStore(ctx, ":memory:")
	if err != nil {
		t.Fatal(err)
	}
	defer rebuiltStore.Close()
	rebuilt := index.NewService(rebuiltStore)
	if _, err := rebuilt.Update(ctx, index.SourceInput{RealPath: "/b.org", Content: []byte(docV1)}); err != nil {
		t.Fatal(err)
	}

	dsInc, _ := incremental.Dataset(ctx)
	dsReb, _ := rebuilt.Dataset(ctx)
	if !reflect.DeepEqual(normalize(dsInc), normalize(dsReb)) {
		t.Fatalf("incremental and rebuild differ:\ninc=%+v\nreb=%+v", normalize(dsInc), normalize(dsReb))
	}
}

func normalize(ds *model.Dataset) *model.Dataset {
	out := &model.Dataset{}
	pathsByOldID := make(map[int64]string)
	for _, f := range ds.Files {
		pathsByOldID[f.ID] = f.RealPath
	}
	files := append([]model.File(nil), ds.Files...)
	sort.Slice(files, func(i, j int) bool { return files[i].RealPath < files[j].RealPath })
	pathToNewID := make(map[string]int64)
	for i, f := range files {
		pathToNewID[f.RealPath] = int64(i)
		f.ID = 0
		f.IndexVersion = 0
		out.Files = append(out.Files, f)
	}
	for _, n := range ds.Nodes {
		n.ID = 0
		n.FileID = pathToNewID[pathsByOldID[n.FileID]]
		out.Nodes = append(out.Nodes, n)
	}
	sort.Slice(out.Nodes, func(i, j int) bool {
		if out.Nodes[i].FileID != out.Nodes[j].FileID {
			return out.Nodes[i].FileID < out.Nodes[j].FileID
		}
		return out.Nodes[i].Seq < out.Nodes[j].Seq
	})
	for _, l := range ds.Links {
		l.ID = 0
		l.FileID = pathToNewID[pathsByOldID[l.FileID]]
		out.Links = append(out.Links, l)
	}
	sort.Slice(out.Links, func(i, j int) bool {
		a, b := out.Links[i], out.Links[j]
		if a.FileID != b.FileID {
			return a.FileID < b.FileID
		}
		if a.NodeSeq != b.NodeSeq {
			return a.NodeSeq < b.NodeSeq
		}
		return a.Range.Start < b.Range.Start
	})
	return out
}

func TestSQLitePersistsAcrossReopen(t *testing.T) {
	ctx := context.Background()
	path := filepath.Join(t.TempDir(), "index.sqlite")
	s1, err := index.NewSQLiteStore(ctx, path)
	if err != nil {
		t.Fatal(err)
	}
	if _, err := index.NewService(s1).Update(ctx, index.SourceInput{RealPath: "/a.org", Content: []byte(docV1)}); err != nil {
		t.Fatal(err)
	}
	if err := s1.Close(); err != nil {
		t.Fatal(err)
	}
	s2, err := index.NewSQLiteStore(ctx, path)
	if err != nil {
		t.Fatal(err)
	}
	defer s2.Close()
	ds, err := s2.LoadDataset(ctx)
	if err != nil {
		t.Fatal(err)
	}
	if len(ds.Files) != 1 || len(ds.Nodes) != 2 || len(ds.Links) != 2 || ds.Nodes[1].Kind != "task" {
		t.Fatalf("reopened dataset: %+v", ds)
	}
}
