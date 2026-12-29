package app_test

import (
	"context"
	"encoding/json"
	"strings"
	"testing"
	"time"

	"memo/internal/app"
	"memo/internal/document"
)

func relItem(path, savedHash, sourceOrgID, targetOrgID string) app.Bind {
	p, _ := json.Marshal(map[string]string{"relation": "memo-material-for", "targetOrgId": targetOrgID})
	return app.Bind{
		Operation:  "relation.add",
		Target:     opTarget(sourceOrgID),
		RealPath:   path,
		AccessPath: path,
		ReadMode:   app.ReadModeSaved,
		SavedHash:  savedHash,
		Params:     p,
	}
}

const logsA = `* L1
:PROPERTIES:
:ID: log-1
:KIND: worklog
:END:
body1 [[memo-material-for:id:q-old]]
* L2
:PROPERTIES:
:ID: log-2
:KIND: worklog
:END:
body2
* L3
:PROPERTIES:
:ID: log-3
:KIND: worklog
:END:
body3
`

const logsB = `* B1
:PROPERTIES:
:ID: log-b
:KIND: worklog
:END:
bodyb
`

func TestBatchClosedPartialSuccessMergedApplyAndReport(t *testing.T) {
	dir := t.TempDir()
	pathA, hA := writeFile(t, dir, "a.org", logsA)
	pathB, hB := writeFile(t, dir, "b.org", logsB)
	docs := document.NewService()
	editor := &fakeEditor{}
	a := newTestApp(docs, editor, 0)
	saves := docs.SubscribeSaves(8)

	req := app.BatchRequest{Items: []app.Bind{
		relItem(pathA, hA, "log-1", "q-old"),     // duplicate -> skipped
		relItem(pathA, hA, "log-2", "q-001"),     // applied
		relItem(pathA, hA, "log-3", "q-002"),     // applied
		relItem(pathA, hA, "log-missing", "q-1"), // target-missing
		relItem(pathB, hB, "log-b", "q-003"),     // applied
	}}
	res := a.ModifyBatch(context.Background(), req)
	if len(res.Items) != 5 {
		t.Fatalf("items = %d", len(res.Items))
	}
	if r := res.Items[0]; r.Category != app.CategorySkipped || r.Reason != app.ReasonDuplicate {
		t.Fatalf("item0 = %+v", r)
	}
	for _, i := range []int{1, 2, 4} {
		if r := res.Items[i]; r.Category != app.CategoryApplied || r.Persistence != app.PersistencePersisted {
			t.Fatalf("item%d = %+v", i, r)
		}
	}
	if r := res.Items[3]; r.Category != app.CategoryRejected || r.Reason != app.ReasonTargetMissing {
		t.Fatalf("item3 = %+v", r)
	}
	if editor.callCount() != 0 {
		t.Fatal("unopened batch should not call applyEdit")
	}
	contentA := readFileT(t, pathA)
	if strings.Count(contentA, "[[memo-material-for:id:q-001]]") != 1 ||
		strings.Count(contentA, "[[memo-material-for:id:q-002]]") != 1 ||
		strings.Count(contentA, "q-old") != 1 {
		t.Fatalf("fileA content = %q", contentA)
	}
	contentB := readFileT(t, pathB)
	if !strings.Contains(contentB, "[[memo-material-for:id:q-003]]") {
		t.Fatalf("fileB content = %q", contentB)
	}
	// One saved event per document group.
	if len(saves) != 2 {
		t.Fatalf("saved events = %d", len(saves))
	}
	repA, repB := findReport(res.Documents, pathA), findReport(res.Documents, pathB)
	if repA.Status != app.PersistencePersisted || repA.AppliedItems != 2 {
		t.Fatalf("report A = %+v", repA)
	}
	if repB.Status != app.PersistencePersisted || repB.AppliedItems != 1 {
		t.Fatalf("report B = %+v", repB)
	}
}

func findReport(reports []app.DocumentReport, path string) app.DocumentReport {
	for _, r := range reports {
		if r.RealPath == path {
			return r
		}
	}
	return app.DocumentReport{}
}

func TestBatchStaleGroupDoesNotBlockOtherDocuments(t *testing.T) {
	dir := t.TempDir()
	pathA, _ := writeFile(t, dir, "a.org", logsA)
	pathB, hB := writeFile(t, dir, "b.org", logsB)
	docs := document.NewService()
	a := newTestApp(docs, &fakeEditor{}, 0)
	res := a.ModifyBatch(context.Background(), app.BatchRequest{Items: []app.Bind{
		relItem(pathA, "stale-hash", "log-2", "q-001"),
		relItem(pathB, hB, "log-b", "q-1"),
	}})
	if r := res.Items[0]; r.Category != app.CategoryRejected || r.Reason != app.ReasonVersionConflict {
		t.Fatalf("item0 = %+v", r)
	}
	if r := res.Items[1]; r.Category != app.CategoryApplied || r.Persistence != app.PersistencePersisted {
		t.Fatalf("item1 = %+v", r)
	}
	if got := readFileT(t, pathA); got != logsA {
		t.Fatal("stale document was modified")
	}
	if got := readFileT(t, pathB); !strings.Contains(got, "q-1") {
		t.Fatal("independent document was not written")
	}
	repA := findReport(res.Documents, pathA)
	if repA.Status != "rejected" || repA.Reason != app.ReasonVersionConflict {
		t.Fatalf("report A = %+v", repA)
	}
	repB := findReport(res.Documents, pathB)
	if repB.Status != app.PersistencePersisted || repB.AppliedItems != 1 {
		t.Fatalf("report B = %+v", repB)
	}
}

func TestBatchLiveVersionIsolationAndApplyFailureContinue(t *testing.T) {
	dir := t.TempDir()
	pathA, _ := writeFile(t, dir, "a.org", logsA)
	pathB, hB := writeFile(t, dir, "b.org", logsB)
	docs := document.NewService()
	editor := &fakeEditor{}
	editor.setHandler(func(ctx context.Context, connID document.ConnID, params document.ApplyEditParams) (document.ApplyEditResult, error) {
		return document.ApplyEditResult{Applied: false, FailureReason: "apply-failed"}, nil
	})
	a := newTestApp(docs, editor, 100*time.Millisecond)
	tok, _ := openLive(t, docs, 1, pathA, 5, logsA)
	// Use actual node IDs log-2/log-3 in live text.
	live1 := relItem(pathA, "", "log-2", "q-1")
	live1.ReadMode = app.ReadModeLive
	live1.Session = &document.SessionRef{Token: tok, Version: 5}
	live2 := relItem(pathA, "", "log-3", "q-2")
	live2.ReadMode = app.ReadModeLive
	live2.Session = &document.SessionRef{Token: tok, Version: 4}
	res := a.ModifyBatch(context.Background(), app.BatchRequest{Items: []app.Bind{
		live1,
		live2,
		relItem(pathB, hB, "log-b", "q-3"),
	}})
	if r := res.Items[0]; r.Category != app.CategoryFailed || r.Reason != app.ReasonApplyFailed {
		t.Fatalf("item0 = %+v", r)
	}
	if r := res.Items[1]; r.Category != app.CategoryRejected || r.Reason != app.ReasonVersionConflict {
		t.Fatalf("item1 = %+v", r)
	}
	if r := res.Items[2]; r.Category != app.CategoryApplied || r.Persistence != app.PersistencePersisted {
		t.Fatalf("item2 = %+v", r)
	}
	// Only one applyEdit call for the whole document group (version 5).
	if editor.callCount() != 1 || editor.lastCall().Edit.DocumentChanges[0].TextDocument.Version != 5 {
		t.Fatalf("apply calls = %d last=%+v", editor.callCount(), editor.lastCall())
	}
	if len(editor.lastCall().Edit.DocumentChanges[0].Edits) != 1 {
		t.Fatalf("expected only item0 edit in merged apply: %+v", editor.lastCall())
	}
	repA := findReport(res.Documents, pathA)
	if repA.Status != "failed" || repA.Reason != app.ReasonApplyFailed {
		t.Fatalf("report A = %+v", repA)
	}
	repB := findReport(res.Documents, pathB)
	if repB.Status != app.PersistencePersisted || repB.AppliedItems != 1 {
		t.Fatalf("report B = %+v", repB)
	}
	cur, _ := docs.Current(tok)
	if !cur.RestorePending() {
		t.Fatal("apply-failed should set restorePending on that session")
	}
}

func TestBatchSaveFailedAndBufferOnlyPersistence(t *testing.T) {
	dir := t.TempDir()
	path, _ := writeFile(t, dir, "a.org", logsA)
	docs := document.NewService()
	editor := &fakeEditor{}
	editor.setHandler(func(ctx context.Context, connID document.ConnID, params document.ApplyEditParams) (document.ApplyEditResult, error) {
		return document.ApplyEditResult{Applied: true, Persistence: "save-failed"}, nil
	})
	a := newTestApp(docs, editor, 100*time.Millisecond)
	tok, _ := openLive(t, docs, 1, path, 2, logsA)
	item1 := relItem(path, "", "log-2", "q-1")
	item1.ReadMode = app.ReadModeLive
	item1.Session = &document.SessionRef{Token: tok, Version: 2}
	item2 := relItem(path, "", "log-3", "q-2")
	item2.ReadMode = app.ReadModeLive
	item2.Session = &document.SessionRef{Token: tok, Version: 2}
	res := a.ModifyBatch(context.Background(), app.BatchRequest{Items: []app.Bind{item1, item2}})
	for i, r := range res.Items {
		if r.Category != app.CategoryApplied || r.Persistence != app.PersistenceSaveFailed {
			t.Fatalf("item%d = %+v", i, r)
		}
	}
	if editor.callCount() != 1 || len(editor.lastCall().Edit.DocumentChanges[0].Edits) != 2 {
		t.Fatalf("merged apply = %d %+v", editor.callCount(), editor.lastCall())
	}
	rep := findReport(res.Documents, path)
	if rep.Status != app.PersistenceSaveFailed || rep.AppliedItems != 2 {
		t.Fatalf("report = %+v", rep)
	}
}

func TestBatchSavedToLiveMixedResults(t *testing.T) {
	dir := t.TempDir()
	original := `* LogA
:PROPERTIES:
:ID: log-a
:KIND: worklog
:END:
a
* LogB
:PROPERTIES:
:ID: log-b
:KIND: worklog
:END:
b
* LogC
:PROPERTIES:
:ID: log-c
:KIND: worklog
:END:
c
`
	path, h10 := writeFile(t, dir, "work.org", original)
	docs := document.NewService()
	editor := &fakeEditor{}
	editor.setHandler(func(ctx context.Context, connID document.ConnID, params document.ApplyEditParams) (document.ApplyEditResult, error) {
		return document.ApplyEditResult{Applied: true, Persistence: "buffer-only"}, nil
	})
	a := newTestApp(docs, editor, 100*time.Millisecond)
	// Build Live text explicitly.
	liveText := `* LogA
:PROPERTIES:
:ID: log-a
:KIND: worklog
:END:
a
* LogB改
:PROPERTIES:
:ID: log-b
:KIND: worklog
:END:
b改
* LogC
:PROPERTIES:
:ID: log-c
:KIND: worklog
:END:
c
[[memo-material-for:id:q-1]]
`
	openLive(t, docs, 1, path, 13, liveText)
	res := a.ModifyBatch(context.Background(), app.BatchRequest{Items: []app.Bind{
		relItem(path, h10, "log-a", "q-1"),
		relItem(path, h10, "log-b", "q-1"),
		relItem(path, h10, "log-c", "q-1"),
		relItem(path, h10, "log-missing", "q-1"),
	}})
	if r := res.Items[0]; r.Category != app.CategoryApplied || r.Persistence != app.PersistenceBufferOnly {
		t.Fatalf("item0 = %+v", r)
	}
	if r := res.Items[1]; r.Category != app.CategoryNeedsConfirmation || r.Reason != app.ReasonRelatedChange {
		t.Fatalf("item1 = %+v", r)
	}
	if r := res.Items[2]; r.Category != app.CategorySkipped || r.Reason != app.ReasonDuplicate {
		t.Fatalf("item2 = %+v", r)
	}
	if r := res.Items[3]; r.Category != app.CategoryRejected || r.Reason != app.ReasonTargetMissing {
		t.Fatalf("item3 = %+v", r)
	}
	if editor.callCount() != 1 {
		t.Fatalf("expected one merged apply, got %d", editor.callCount())
	}
	call := editor.lastCall()
	if call.Edit.DocumentChanges[0].TextDocument.Version != 13 || len(call.Edit.DocumentChanges[0].Edits) != 1 {
		t.Fatalf("apply call = %+v", call)
	}
	rep := findReport(res.Documents, path)
	if rep.Status != app.PersistenceBufferOnly || rep.AppliedItems != 1 {
		t.Fatalf("report = %+v", rep)
	}
	// Related change confirmation carries the live basis.
	if res.Items[1].Confirmation == nil || res.Items[1].Confirmation.CurrentBasis.Version != 13 {
		t.Fatalf("confirmation = %+v", res.Items[1].Confirmation)
	}
}
