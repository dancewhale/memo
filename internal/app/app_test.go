package app_test

import (
	"context"
	"crypto/sha256"
	"encoding/hex"
	"encoding/json"
	"os"
	"path/filepath"
	"strings"
	"sync"
	"testing"
	"time"

	"memo/internal/app"
	"memo/internal/document"
	"memo/internal/domain/op"
	"memo/internal/domain/relation"
	"memo/internal/domain/task"
)

func hashBytes(b []byte) string {
	sum := sha256.Sum256(b)
	return hex.EncodeToString(sum[:])
}

func writeFile(t *testing.T, dir, name, content string) (string, string) {
	t.Helper()
	path := filepath.Join(dir, name)
	if err := os.WriteFile(path, []byte(content), 0o640); err != nil {
		t.Fatal(err)
	}
	return path, hashBytes([]byte(content))
}

func readFileT(t *testing.T, path string) string {
	t.Helper()
	b, err := os.ReadFile(path)
	if err != nil {
		t.Fatal(err)
	}
	return string(b)
}

func rawJSON(t *testing.T, v interface{}) json.RawMessage {
	t.Helper()
	b, err := json.Marshal(v)
	if err != nil {
		t.Fatal(err)
	}
	return b
}

type fakeEditor struct {
	mu    sync.Mutex
	calls []document.ApplyEditParams
	conns []document.ConnID
	fn    func(ctx context.Context, connID document.ConnID, params document.ApplyEditParams) (document.ApplyEditResult, error)
}

func (f *fakeEditor) ApplyEdit(ctx context.Context, connID document.ConnID, params document.ApplyEditParams) (document.ApplyEditResult, error) {
	f.mu.Lock()
	f.calls = append(f.calls, params)
	f.conns = append(f.conns, connID)
	fn := f.fn
	f.mu.Unlock()
	if fn != nil {
		return fn(ctx, connID, params)
	}
	return document.ApplyEditResult{Applied: true, Persistence: "persisted"}, nil
}

func (f *fakeEditor) setHandler(fn func(ctx context.Context, connID document.ConnID, params document.ApplyEditParams) (document.ApplyEditResult, error)) {
	f.mu.Lock()
	f.fn = fn
	f.mu.Unlock()
}

func (f *fakeEditor) callCount() int {
	f.mu.Lock()
	defer f.mu.Unlock()
	return len(f.calls)
}

func (f *fakeEditor) lastCall() document.ApplyEditParams {
	f.mu.Lock()
	defer f.mu.Unlock()
	return f.calls[len(f.calls)-1]
}

func newTestApp(docs *document.Service, editor *fakeEditor, wait time.Duration) *app.App {
	if docs == nil {
		docs = document.NewService()
	}
	if editor != nil {
		docs.SetEditorClient(editor)
	}
	a := app.New(docs, app.Options{WaitTimeout: wait})
	a.Register(task.CompleteOperation{})
	a.Register(task.PromoteOperation{})
	a.Register(task.ConvertToProjectOperation{})
	a.Register(task.SetStateOperation{})
	a.Register(relation.AddLinkOperation{})
	return a
}

func completeBind(path, savedHash, orgID string) app.Bind {
	return app.Bind{
		Operation:     task.CompleteOpID,
		Target:        opTarget(orgID),
		RealPath:      path,
		AccessPath:    path,
		ReadMode:      app.ReadModeSaved,
		SavedHash:     savedHash,
		Preconditions: json.RawMessage(`{"expectedState":"TODO"}`),
	}
}

func opTarget(orgID string) op.Target { return op.Target{Kind: "node", OrgID: orgID} }

func openLive(t *testing.T, docs *document.Service, connID document.ConnID, path string, version int, text string) (document.SessionToken, document.SessionRef) {
	t.Helper()
	uri := "file://" + filepath.ToSlash(path)
	tok, err := docs.Open(connID, uri, version, text)
	if err != nil {
		t.Fatal(err)
	}
	return tok, document.SessionRef{Token: tok, Version: version}
}

func TestSingleSavedUnopenedCompleteAndSavedEvent(t *testing.T) {
	dir := t.TempDir()
	content := "* TODO [#A] 任务 :tag:\n:PROPERTIES:\n:ID: task-1\n:KIND: task\n:END:\n正文\n"
	path, h := writeFile(t, dir, "work.org", content)
	docs := document.NewService()
	editor := &fakeEditor{}
	saves := docs.SubscribeSaves(4)
	a := newTestApp(docs, editor, 0)

	res := a.Modify(context.Background(), completeBind(path, h, "task-1"))
	if res.Category != app.CategoryApplied || res.Persistence != app.PersistencePersisted {
		t.Fatalf("result = %+v", res)
	}
	if editor.callCount() != 0 {
		t.Fatal("unopened write should not call Emacs applyEdit")
	}
	got := readFileT(t, path)
	if !strings.Contains(got, "* DONE [#A] 任务 :tag:") || strings.Contains(got, "* TODO") {
		t.Fatalf("file content = %q", got)
	}
	if !strings.Contains(got, `- State "DONE" from "TODO"`) || !strings.Contains(got, ":MEMO_COMPLETION_ID: ") {
		t.Fatalf("completion logbook missing: %q", got)
	}
	// SavedEvent published with new hash and go-write trigger.
	select {
	case ev := <-saves:
		newHash := hashBytes([]byte(got))
		if ev.RealPath != path || ev.ContentHash != newHash || ev.Trigger != "go-write" {
			t.Fatalf("saved event = %+v", ev)
		}
	case <-time.After(time.Second):
		t.Fatal("missing saved event")
	}
	// Old saved version is rejected; new version reports already-done.
	if r := a.Modify(context.Background(), completeBind(path, h, "task-1")); r.Category != app.CategoryRejected || r.Reason != app.ReasonVersionConflict {
		t.Fatalf("stale request = %+v", r)
	}
	newHash := hashBytes([]byte(got))
	if r := a.Modify(context.Background(), completeBind(path, newHash, "task-1")); r.Category != app.CategoryRejected || r.Reason != app.ReasonAlreadyDone {
		t.Fatalf("already done = %+v", r)
	}
}

func TestSingleSavedUnopenedErrorsAndRelation(t *testing.T) {
	dir := t.TempDir()
	// Precondition mismatch (no KIND).
	path, h := writeFile(t, dir, "cand.org", "* TODO 候选\n:PROPERTIES:\n:ID: cand-1\n:END:\n")
	docs := document.NewService()
	a := newTestApp(docs, nil, 0)
	if r := a.Modify(context.Background(), completeBind(path, h, "cand-1")); r.Category != app.CategoryRejected || r.Reason != app.ReasonPreconditionMismatch {
		t.Fatalf("precondition mismatch = %+v", r)
	}
	if got := readFileT(t, path); !strings.Contains(got, "TODO") {
		t.Fatalf("file changed: %q", got)
	}
	// Wrong saved hash.
	if r := a.Modify(context.Background(), completeBind(path, "deadbeef", "cand-1")); r.Category != app.CategoryRejected || r.Reason != app.ReasonVersionConflict {
		t.Fatalf("version conflict = %+v", r)
	}
	// Missing required precondition (D88/D131) is rejected without writing.
	missingPre := completeBind(path, h, "cand-1")
	missingPre.Preconditions = nil
	if r := a.Modify(context.Background(), missingPre); r.Category != app.CategoryRejected || r.Reason != app.ReasonPreconditionMismatch {
		t.Fatalf("missing precondition = %+v", r)
	}
	// Deleted target file is not recreated.
	missing := filepath.Join(dir, "deleted.org")
	if r := a.Modify(context.Background(), completeBind(missing, "abc", "x")); r.Category != app.CategoryRejected || r.Reason != app.ReasonPathError {
		t.Fatalf("deleted target = %+v", r)
	}
	if _, err := os.Stat(missing); !os.IsNotExist(err) {
		t.Fatal("deleted file was recreated")
	}

	// Relation add on unopened worklog; duplicate skipped.
	logContent := "* 实验日志\n:PROPERTIES:\n:ID: log-1\n:KIND: worklog\n:END:\n正文\n"
	logPath, logHash := writeFile(t, dir, "logs.org", logContent)
	add := app.Bind{
		Operation:  relation.AddLinkOpID,
		Target:     opTarget("log-1"),
		RealPath:   logPath,
		AccessPath: logPath,
		ReadMode:   app.ReadModeSaved,
		SavedHash:  logHash,
		Params:     rawJSON(t, map[string]string{"relation": "memo-material-for", "targetOrgId": "q-001"}),
	}
	if r := a.Modify(context.Background(), add); r.Category != app.CategoryApplied || r.Persistence != app.PersistencePersisted {
		t.Fatalf("relation add = %+v", r)
	}
	newContent := readFileT(t, logPath)
	if !strings.Contains(newContent, "[[memo-material-for:id:q-001]]") {
		t.Fatalf("link missing: %q", newContent)
	}
	add.SavedHash = hashBytes([]byte(newContent))
	if r := a.Modify(context.Background(), add); r.Category != app.CategorySkipped || r.Reason != app.ReasonDuplicate {
		t.Fatalf("duplicate = %+v", r)
	}
	// Invalid relation params rejected.
	add.Params = rawJSON(t, map[string]string{"relation": "unknown", "targetOrgId": "q-001"})
	if r := a.Modify(context.Background(), add); r.Category != app.CategoryRejected || r.Reason != app.ReasonPreconditionMismatch {
		t.Fatalf("invalid params = %+v", r)
	}
}

const taskV10 = `* TODO 任务A
:PROPERTIES:
:ID: task-a
:KIND: task
:END:
正文
* 其他日志
:PROPERTIES:
:ID: log-x
:KIND: worklog
:END:
原内容
`

func TestSingleSavedToLiveAutoRetryAndConfirmation(t *testing.T) {
	dir := t.TempDir()
	path, h10 := writeFile(t, dir, "work.org", taskV10)
	docs := document.NewService()
	editor := &fakeEditor{}
	editor.setHandler(func(ctx context.Context, connID document.ConnID, params document.ApplyEditParams) (document.ApplyEditResult, error) {
		return document.ApplyEditResult{Applied: true, Persistence: "buffer-only"}, nil
	})
	a := newTestApp(docs, editor, 100*time.Millisecond)

	// Unrelated body change in Live V13: automatic Live retry succeeds once.
	liveText := strings.Replace(taskV10, "原内容", "新的无关内容", 1)
	tok, _ := openLive(t, docs, 1, path, 13, liveText)
	res := a.Modify(context.Background(), completeBind(path, h10, "task-a"))
	if res.Category != app.CategoryApplied || res.Persistence != app.PersistenceBufferOnly {
		t.Fatalf("auto retry result = %+v", res)
	}
	if editor.callCount() != 1 {
		t.Fatalf("applyEdit calls = %d", editor.callCount())
	}
	call := editor.lastCall()
	if call.Session != string(tok) || len(call.Edit.DocumentChanges) != 1 {
		t.Fatalf("apply params = %+v", call)
	}
	docEdit := call.Edit.DocumentChanges[0]
	if docEdit.TextDocument.Version != 13 || docEdit.TextDocument.URI != "file://"+filepath.ToSlash(path) || len(docEdit.Edits) != 2 {
		t.Fatalf("text document edit = %+v", docEdit)
	}
	if docEdit.Edits[0].NewText != "DONE" || docEdit.Edits[0].Range.Start.Line != 0 || docEdit.Edits[0].Range.Start.Character != 2 || docEdit.Edits[0].Range.End.Character != 6 {
		t.Fatalf("edit = %+v", docEdit.Edits[0])
	}
	if !strings.Contains(docEdit.Edits[1].NewText, ":LOGBOOK:") || !strings.Contains(docEdit.Edits[1].NewText, ":MEMO_COMPLETION_ID: ") {
		t.Fatalf("logbook edit = %+v", docEdit.Edits[1])
	}
	if res.ReadBasis == nil || res.ReadBasis.Version != 13 || res.ReadBasis.ReadMode != app.ReadModeLive {
		t.Fatalf("basis = %+v", res.ReadBasis)
	}

	// Related change (title changed): needs confirmation, no apply.
	relatedText := strings.Replace(taskV10, "任务A", "任务A改名", 1)
	tok2, _ := openLive(t, docs, 1, path, 13, relatedText)
	_ = tok2
	editor.setHandler(nil)
	res = a.Modify(context.Background(), completeBind(path, h10, "task-a"))
	if res.Category != app.CategoryNeedsConfirmation || res.Reason != app.ReasonRelatedChange {
		t.Fatalf("related change = %+v", res)
	}
	if res.Confirmation == nil || !res.Confirmation.Comparable || len(res.Confirmation.Changes) == 0 {
		t.Fatalf("confirmation = %+v", res.Confirmation)
	}
	foundTitle := false
	for _, c := range res.Confirmation.Changes {
		if c.Field == "title" && c.Old == "任务A" && c.New == "任务A改名" {
			foundTitle = true
		}
	}
	if !foundTitle {
		t.Fatalf("changes = %+v", res.Confirmation.Changes)
	}
	if res.Confirmation.CurrentBasis.Version != 13 || res.Confirmation.CurrentBasis.Session == nil {
		t.Fatalf("confirmation basis = %+v", res.Confirmation.CurrentBasis)
	}

	// Already done in Live: rejected already-done.
	doneText := strings.Replace(taskV10, "* TODO 任务A", "* DONE 任务A", 1)
	openLive(t, docs, 1, path, 13, doneText)
	res = a.Modify(context.Background(), completeBind(path, h10, "task-a"))
	if res.Category != app.CategoryRejected || res.Reason != app.ReasonAlreadyDone {
		t.Fatalf("already done live = %+v", res)
	}

	// Target deleted in Live: rejected target-missing.
	missingText := `* 其他日志
:PROPERTIES:
:ID: log-x
:KIND: worklog
:END:
原内容
`
	openLive(t, docs, 1, path, 13, missingText)
	res = a.Modify(context.Background(), completeBind(path, h10, "task-a"))
	if res.Category != app.CategoryRejected || res.Reason != app.ReasonTargetMissing {
		t.Fatalf("missing live = %+v", res)
	}

	// Auto retry hits a version conflict: stop immediately, no second retry.
	openLive(t, docs, 1, path, 13, liveText)
	editor.setHandler(func(ctx context.Context, connID document.ConnID, params document.ApplyEditParams) (document.ApplyEditResult, error) {
		return document.ApplyEditResult{Applied: false, FailureReason: "version-mismatch"}, nil
	})
	before := editor.callCount()
	res = a.Modify(context.Background(), completeBind(path, h10, "task-a"))
	if res.Category != app.CategoryRejected || res.Reason != app.ReasonVersionConflict {
		t.Fatalf("retry conflict = %+v", res)
	}
	if editor.callCount() != before+1 {
		t.Fatalf("expected exactly one retry call, calls=%d", editor.callCount()-before)
	}
}

func TestSingleSavedToLiveOriginalVersionHandling(t *testing.T) {
	dir := t.TempDir()
	path, h10 := writeFile(t, dir, "work.org", taskV10)
	docs := document.NewService()
	editor := &fakeEditor{}
	a := newTestApp(docs, editor, 100*time.Millisecond)

	// Disk advanced to V12, cache has V10, Live is V13 with related change:
	// D91 must use cached V10 and report the related change, not unavailable.
	_, h10FromRead, err := docs.ReadSaved(context.Background(), path)
	if err != nil || h10FromRead != h10 {
		t.Fatal(err)
	}
	v12 := strings.Replace(taskV10, "原内容", "V12磁盘", 1)
	if err := os.WriteFile(path, []byte(v12), 0o640); err != nil {
		t.Fatal(err)
	}
	v13related := strings.Replace(taskV10, "* TODO 任务A", "* WAITING 任务A", 1)
	openLive(t, docs, 1, path, 13, v13related)
	res := a.Modify(context.Background(), completeBind(path, h10, "task-a"))
	if res.Category != app.CategoryNeedsConfirmation || res.Reason != app.ReasonRelatedChange {
		t.Fatalf("cached original compare = %+v", res)
	}
	if res.Confirmation == nil || !res.Confirmation.Comparable {
		t.Fatalf("confirmation = %+v", res.Confirmation)
	}

	// Fresh service: disk V12, cache empty, Live V13 -> original unavailable.
	docs2 := document.NewService()
	a2 := newTestApp(docs2, editor, 100*time.Millisecond)
	openLive(t, docs2, 1, path, 13, v13related)
	res = a2.Modify(context.Background(), completeBind(path, h10, "task-a"))
	if res.Category != app.CategoryNeedsConfirmation || res.Reason != app.ReasonOriginalUnavailable {
		t.Fatalf("original unavailable = %+v", res)
	}
	if res.Confirmation == nil || res.Confirmation.Comparable {
		t.Fatalf("confirmation = %+v", res.Confirmation)
	}
	if !strings.Contains(res.Confirmation.CurrentContent, "正文") {
		t.Fatalf("current content = %q", res.Confirmation.CurrentContent)
	}
}

func TestSingleLiveDirectConfirmationAheadAndFailures(t *testing.T) {
	dir := t.TempDir()
	path, _ := writeFile(t, dir, "work.org", taskV10)
	docs := document.NewService()
	editor := &fakeEditor{}
	a := newTestApp(docs, editor, 60*time.Millisecond)

	tok, ref := openLive(t, docs, 1, path, 13, taskV10)
	liveBind := completeBind(path, "", "task-a")
	liveBind.ReadMode = app.ReadModeLive
	liveBind.Session = &ref

	// Normal Live success.
	res := a.Modify(context.Background(), liveBind)
	if res.Category != app.CategoryApplied || res.Persistence != app.PersistencePersisted {
		t.Fatalf("live success = %+v", res)
	}
	if editor.lastCall().Edit.DocumentChanges[0].TextDocument.Version != 13 {
		t.Fatalf("version = %+v", editor.lastCall())
	}

	// Save-failed persistence is still applied category.
	editor.setHandler(func(ctx context.Context, connID document.ConnID, params document.ApplyEditParams) (document.ApplyEditResult, error) {
		return document.ApplyEditResult{Applied: true, Persistence: "save-failed"}, nil
	})
	res = a.Modify(context.Background(), liveBind)
	if res.Category != app.CategoryApplied || res.Persistence != app.PersistenceSaveFailed {
		t.Fatalf("save failed = %+v", res)
	}

	// Version ahead for non-confirmed request rejects.
	ahead := liveBind
	ahead.Session = &document.SessionRef{Token: tok, Version: 12}
	res = a.Modify(context.Background(), ahead)
	if res.Category != app.CategoryRejected || res.Reason != app.ReasonVersionConflict {
		t.Fatalf("version ahead = %+v", res)
	}

	// Wait timeout -> sync-not-ready.
	future := liveBind
	future.Session = &document.SessionRef{Token: tok, Version: 20}
	res = a.Modify(context.Background(), future)
	if res.Category != app.CategoryRejected || res.Reason != app.ReasonSyncNotReady {
		t.Fatalf("sync timeout = %+v", res)
	}

	// Unknown token -> session-changed.
	bad := liveBind
	bad.Session = &document.SessionRef{Token: "no-such-token", Version: 13}
	res = a.Modify(context.Background(), bad)
	if res.Category != app.CategoryRejected || res.Reason != app.ReasonSessionChanged {
		t.Fatalf("session changed = %+v", res)
	}

	// Editor failure reason mapping.
	for _, tc := range []struct {
		fr       string
		category string
		reason   string
	}{
		{"stale-session", app.CategoryRejected, app.ReasonSessionChanged},
		{"version-mismatch", app.CategoryRejected, app.ReasonVersionConflict},
		{"not-open", app.CategoryRejected, app.ReasonOpenStateUnknown},
		{"invalid-edit", app.CategoryFailed, app.ReasonApplyFailed},
		{"apply-failed", app.CategoryFailed, app.ReasonApplyFailed},
	} {
		// Fresh session for apply-failed restore state isolation.
		tk, rf := openLive(t, docs, 1, path, 13, taskV10)
		b := liveBind
		b.Session = &rf
		editor.setHandler(func(ctx context.Context, connID document.ConnID, params document.ApplyEditParams) (document.ApplyEditResult, error) {
			return document.ApplyEditResult{Applied: false, FailureReason: tc.fr}, nil
		})
		r := a.Modify(context.Background(), b)
		if r.Category != tc.category || r.Reason != tc.reason {
			t.Fatalf("failure %s -> %+v", tc.fr, r)
		}
		snap, _ := docs.Current(tk)
		if tc.fr == "apply-failed" {
			if !snap.RestorePending() {
				t.Fatal("apply-failed should set restorePending")
			}
		} else if snap.RestorePending() {
			t.Fatalf("validation failure %s must not set restorePending", tc.fr)
		}
	}

	// D94 confirmed request with version ahead and unrelated change auto-retries.
	editor.setHandler(func(ctx context.Context, connID document.ConnID, params document.ApplyEditParams) (document.ApplyEditResult, error) {
		return document.ApplyEditResult{Applied: true, Persistence: "buffer-only"}, nil
	})
	tk2, rf13 := openLive(t, docs, 2, path, 13, taskV10)
	snap13, _ := docs.Current(tk2)
	basishash := snap13.Hash()
	v14 := strings.Replace(taskV10, "原内容", "V14无关", 1)
	uri := "file://" + filepath.ToSlash(path)
	if err := docs.Change(2, uri, 14, []document.ContentChange{{Text: v14}}); err != nil {
		t.Fatal(err)
	}
	confBind := completeBind(path, "", "task-a")
	confBind.ReadMode = app.ReadModeLive
	confBind.Session = &rf13
	confBind.Confirm = true
	confBind.BasisHash = basishash
	before := editor.callCount()
	res = a.Modify(context.Background(), confBind)
	if res.Category != app.CategoryApplied {
		t.Fatalf("confirmed ahead = %+v", res)
	}
	if editor.callCount() != before+1 || editor.lastCall().Edit.DocumentChanges[0].TextDocument.Version != 14 {
		t.Fatalf("confirmed ahead apply = %+v calls=%d", editor.lastCall(), editor.callCount()-before)
	}

	// Confirmed related change between shown and current -> re-confirmation.
	tk3, rf13b := openLive(t, docs, 3, path, 13, taskV10)
	snap13b, _ := docs.Current(tk3)
	basis3 := snap13b.Hash()
	v14rel := strings.Replace(taskV10, "任务A", "任务A新", 1)
	uri3 := "file://" + filepath.ToSlash(path)
	if err := docs.Change(3, uri3, 14, []document.ContentChange{{Text: v14rel}}); err != nil {
		t.Fatal(err)
	}
	b3 := completeBind(path, "", "task-a")
	b3.ReadMode = app.ReadModeLive
	b3.Session = &rf13b
	b3.Confirm = true
	b3.BasisHash = basis3
	res = a.Modify(context.Background(), b3)
	if res.Category != app.CategoryNeedsConfirmation || res.Reason != app.ReasonRelatedChange {
		t.Fatalf("confirmed related = %+v", res)
	}

	// Confirmed basis unavailable -> original-unavailable.
	tk4, _ := openLive(t, docs, 4, path, 14, taskV10)
	_ = tk4
	b4 := completeBind(path, "", "task-a")
	b4.ReadMode = app.ReadModeLive
	b4.Session = &document.SessionRef{Token: tk4, Version: 13}
	b4.Confirm = true
	b4.BasisHash = "deadbeef"
	res = a.Modify(context.Background(), b4)
	if res.Category != app.CategoryNeedsConfirmation || res.Reason != app.ReasonOriginalUnavailable {
		t.Fatalf("confirmed unavailable = %+v", res)
	}
}

func TestApplyToSessionInFlightGate(t *testing.T) {
	dir := t.TempDir()
	path, _ := writeFile(t, dir, "gate.org", taskV10)
	docs := document.NewService()
	entered := make(chan struct{})
	release := make(chan document.ApplyEditResult, 1)
	editor := &fakeEditor{}
	editor.setHandler(func(ctx context.Context, connID document.ConnID, params document.ApplyEditParams) (document.ApplyEditResult, error) {
		close(entered)
		return <-release, nil
	})
	a := newTestApp(docs, editor, 100*time.Millisecond)
	_, ref := openLive(t, docs, 1, path, 1, taskV10)
	uri := "file://" + filepath.ToSlash(path)

	// Start an apply that blocks; simultaneously deliver an incremental update.
	resCh := make(chan app.Result, 1)
	go func() {
		b := completeBind(path, "", "task-a")
		b.ReadMode = app.ReadModeLive
		b.Session = &ref
		resCh <- a.Modify(context.Background(), b)
	}()
	<-entered
	// Emacs applied partial change and sends an incremental change at v2.
	if err := docs.Change(1, uri, 2, []document.ContentChange{{Range: &document.Range{Start: document.Position{Line: 1, Character: 0}, End: document.Position{Line: 1, Character: 0}}, Text: "x"}}); err != nil {
		t.Fatal(err)
	}
	// Wait for the intermediate version must be blocked while apply is in flight.
	if _, err := docs.Wait(context.Background(), document.SessionRef{Token: ref.Token, Version: 2}, 40*time.Millisecond); err != document.ErrSyncTimeout {
		t.Fatalf("intermediate snapshot should not be ready during apply, err=%v", err)
	}
	// Apply fails (Emacs rolled back and will send full restore).
	release <- document.ApplyEditResult{Applied: false, FailureReason: "apply-failed"}
	res := <-resCh
	if res.Category != app.CategoryFailed || res.Reason != app.ReasonApplyFailed {
		t.Fatalf("apply failed result = %+v", res)
	}
	cur, _ := docs.Current(ref.Token)
	if !cur.RestorePending() {
		t.Fatal("restorePending not set after apply-failed")
	}
	// Intermediate v2 stays blocked until full text restore arrives.
	if _, err := docs.Wait(context.Background(), document.SessionRef{Token: ref.Token, Version: 2}, 40*time.Millisecond); err != document.ErrSyncTimeout {
		t.Fatalf("pending snapshot should block, err=%v", err)
	}
	// Full-text higher version clears restorePending; old target rejected.
	if err := docs.Change(1, uri, 3, []document.ContentChange{{Text: taskV10}}); err != nil {
		t.Fatal(err)
	}
	if _, err := docs.Wait(context.Background(), document.SessionRef{Token: ref.Token, Version: 2}, 50*time.Millisecond); err != document.ErrVersionAhead {
		t.Fatalf("old version should be rejected, err=%v", err)
	}
	snap, err := docs.Wait(context.Background(), document.SessionRef{Token: ref.Token, Version: 3}, 50*time.Millisecond)
	if err != nil || snap.Version() != 3 || snap.RestorePending() {
		t.Fatalf("restored snapshot = %+v err=%v", snap, err)
	}

	// Successful apply releases the gate and intermediate versions become ready.
	editor.setHandler(func(ctx context.Context, connID document.ConnID, params document.ApplyEditParams) (document.ApplyEditResult, error) {
		if err := docs.Change(1, uri, 4, []document.ContentChange{{Text: taskV10}}); err != nil {
			return document.ApplyEditResult{}, err
		}
		return document.ApplyEditResult{Applied: true, Persistence: "persisted"}, nil
	})
	ref4 := document.SessionRef{Token: ref.Token, Version: 3}
	b := completeBind(path, "", "task-a")
	b.ReadMode = app.ReadModeLive
	b.Session = &ref4
	r := a.Modify(context.Background(), b)
	if r.Category != app.CategoryApplied {
		t.Fatalf("apply after restore = %+v", r)
	}
	cur4, _ := docs.Current(ref.Token)
	if cur4.Version() != 4 || cur4.RestorePending() {
		t.Fatalf("after success = v%d pending=%v", cur4.Version(), cur4.RestorePending())
	}
	if _, err := docs.Wait(context.Background(), document.SessionRef{Token: ref.Token, Version: 4}, 50*time.Millisecond); err != nil {
		t.Fatalf("v4 should be ready after successful apply: %v", err)
	}
}

func TestVersionDiffRules(t *testing.T) {
	dir := t.TempDir()
	contentA := "* A\n"
	path, hashA := writeFile(t, dir, "diff.org", contentA)
	docs := document.NewService()
	a := newTestApp(docs, &fakeEditor{}, 0)
	_, ref := openLive(t, docs, 1, path, 10, contentA)
	uri := "file://" + filepath.ToSlash(path)
	contentB := "* B\n"
	if err := docs.Change(1, uri, 11, []document.ContentChange{{Text: contentB}}); err != nil {
		t.Fatal(err)
	}
	hashB := hashBytes([]byte(contentB))
	_ = ref
	d := a.VersionDiff(path, hashA, hashB)
	if !d.OriginalAvailable || !d.ConfirmAvailable || d.CurrentChanged {
		t.Fatalf("diff A/B = %+v", d)
	}
	if !strings.Contains(d.Diff, "-* A") || !strings.Contains(d.Diff, "+* B") {
		t.Fatalf("diff text = %q", d.Diff)
	}
	if d.ConfirmContent != contentB {
		t.Fatalf("confirm content = %q", d.ConfirmContent)
	}
	// As current moves to C, diff between A and B still shows A/B and flags current changed.
	contentC := "* C\n"
	if err := docs.Change(1, uri, 12, []document.ContentChange{{Text: contentC}}); err != nil {
		t.Fatal(err)
	}
	d = a.VersionDiff(path, hashA, hashB)
	if !d.CurrentChanged || d.Diff == "" || !d.OriginalAvailable || !d.ConfirmAvailable {
		t.Fatalf("diff after current change = %+v", d)
	}
	// Confirm version missing: no substitute diff.
	d = a.VersionDiff(path, hashA, "unknown-confirm")
	if d.ConfirmAvailable || d.Reason != "confirm-unavailable" || d.Diff != "" {
		t.Fatalf("confirm unavailable = %+v", d)
	}
	// Original version missing but confirm available: report original-unavailable, allow confirm content.
	docs2 := document.NewService()
	a2 := newTestApp(docs2, &fakeEditor{}, 0)
	openLive(t, docs2, 1, path, 13, contentC)
	d = a2.VersionDiff(path, "unknown-orig", hashBytes([]byte(contentC)))
	if d.OriginalAvailable || !d.ConfirmAvailable || d.Reason != "original-unavailable" || d.Diff != "" || d.ConfirmContent != contentC {
		t.Fatalf("original unavailable = %+v", d)
	}
}

func TestSingleSavedRejectedWhenFileReportedOpen(t *testing.T) {
	dir := t.TempDir()
	content := "* TODO [#A] 任务\n:PROPERTIES:\n:ID: task-1\n:KIND: task\n:END:\n正文\n"
	path, h := writeFile(t, dir, "work.org", content)
	docs := document.NewService()
	docs.ReportOpenFiles("rpc:1", []string{path})
	a := newTestApp(docs, &fakeEditor{}, 0)
	res := a.Modify(context.Background(), completeBind(path, h, "task-1"))
	if res.Category != app.CategoryRejected || res.Reason != app.ReasonOpenStateUnknown {
		t.Fatalf("reported open write = %+v", res)
	}
	if got := readFileT(t, path); got != content {
		t.Fatalf("file modified while reported open: %q", got)
	}
	docs.ClearOpenFiles("rpc:1")
	if r := a.Modify(context.Background(), completeBind(path, h, "task-1")); r.Category != app.CategoryApplied {
		t.Fatalf("write after clear = %+v", r)
	}
}
