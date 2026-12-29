package document

import (
	"context"
	"errors"
	"os"
	"path/filepath"
	"testing"
	"time"
)

func fileURI(path string) string { return "file://" + filepath.ToSlash(path) }

func rng(line, c1, c2 int) *Range {
	return &Range{
		Start: Position{Line: line, Character: c1},
		End:   Position{Line: line, Character: c2},
	}
}

func TestOpenChangeSnapshotsAndUTF32(t *testing.T) {
	dir := t.TempDir()
	path := filepath.Join(dir, "work.org")
	if err := os.WriteFile(path, []byte("* TODO 任务😀\n正文"), 0o600); err != nil {
		t.Fatal(err)
	}
	svc := NewService()
	uri := fileURI(path)
	token, err := svc.Open(1, uri, 1, "* TODO 任务😀\n正文")
	if err != nil {
		t.Fatal(err)
	}
	snap1, err := svc.Current(token)
	if err != nil {
		t.Fatal(err)
	}
	if snap1.Version() != 1 || string(snap1.Text()) != "* TODO 任务😀\n正文" || snap1.AccessPath() != path || snap1.RealPath() != path || snap1.Hash() == "" {
		t.Fatalf("snapshot v1 = %+v", snap1)
	}
	if got, err := svc.Wait(context.Background(), SessionRef{Token: token, Version: 1}, time.Second); err != nil || got != snap1 {
		t.Fatalf("wait v1 = %v err=%v", got, err)
	}

	// Incremental change using UTF-32 character offsets (emoji is one code point).
	if err := svc.Change(1, uri, 3, []ContentChange{{Range: rng(0, 9, 10), Text: "🚀"}}); err != nil {
		t.Fatal(err)
	}
	snap3, _ := svc.Current(token)
	if snap3.Version() != 3 || string(snap3.Text()) != "* TODO 任务🚀\n正文" {
		t.Fatalf("snapshot v3 = v%d %q", snap3.Version(), snap3.Text())
	}
	// Old snapshot is immutable.
	if string(snap1.Text()) != "* TODO 任务😀\n正文" || snap1.Version() != 1 {
		t.Fatalf("old snapshot mutated: v%d %q", snap1.Version(), snap1.Text())
	}
	if snap3.Hash() == snap1.Hash() {
		t.Fatal("hash not updated")
	}

	// Non-increasing versions are rejected and leave state unchanged.
	if err := svc.Change(1, uri, 3, []ContentChange{{Range: rng(0, 0, 1), Text: "X"}}); !errors.Is(err, ErrVersionNotIncreasing) {
		t.Fatalf("expected ErrVersionNotIncreasing, got %v", err)
	}
	if err := svc.Change(1, uri, 2, []ContentChange{{Range: rng(0, 0, 1), Text: "X"}}); !errors.Is(err, ErrVersionNotIncreasing) {
		t.Fatalf("expected ErrVersionNotIncreasing for old version, got %v", err)
	}
	// Invalid range leaves snapshot and version unchanged.
	if err := svc.Change(1, uri, 4, []ContentChange{{Range: rng(0, 0, 99), Text: "X"}}); !errors.Is(err, ErrInvalidRange) {
		t.Fatalf("expected ErrInvalidRange, got %v", err)
	}
	cur, _ := svc.Current(token)
	if cur.Version() != 3 || string(cur.Text()) != "* TODO 任务🚀\n正文" {
		t.Fatalf("state changed after invalid change: v%d %q", cur.Version(), cur.Text())
	}

	// Full text update.
	if err := svc.Change(1, uri, 4, []ContentChange{{Text: "全新内容😀\n第二行"}}); err != nil {
		t.Fatal(err)
	}
	snap4, _ := svc.Current(token)
	if snap4.Version() != 4 || string(snap4.Text()) != "全新内容😀\n第二行" {
		t.Fatalf("snapshot v4 = v%d %q", snap4.Version(), snap4.Text())
	}

	// Close invalidates token and waiters.
	if err := svc.Close(1, uri); err != nil {
		t.Fatal(err)
	}
	if _, err := svc.Current(token); !errors.Is(err, ErrSessionChanged) {
		t.Fatalf("closed token err = %v", err)
	}
	if _, err := svc.Wait(context.Background(), SessionRef{Token: token, Version: 4}, time.Second); !errors.Is(err, ErrSessionChanged) {
		t.Fatalf("wait closed token err = %v", err)
	}
}

func TestSymlinkResolutionAndReopen(t *testing.T) {
	dir := t.TempDir()
	target := filepath.Join(dir, "real.org")
	link := filepath.Join(dir, "link.org")
	if err := os.WriteFile(target, []byte("* A\n"), 0o600); err != nil {
		t.Fatal(err)
	}
	if err := os.Symlink(target, link); err != nil {
		t.Skipf("symlink unavailable: %v", err)
	}
	svc := NewService()
	tokLink, err := svc.Open(1, fileURI(link), 1, "* A\n")
	if err != nil {
		t.Fatal(err)
	}
	snap, _ := svc.Current(tokLink)
	if snap.AccessPath() != link || snap.RealPath() != target {
		t.Fatalf("paths: access=%q real=%q", snap.AccessPath(), snap.RealPath())
	}
	// Opening the real path on the same connection replaces the same real-path batch.
	tokReal, err := svc.Open(1, fileURI(target), 1, "* B\n")
	if err != nil {
		t.Fatal(err)
	}
	if tokReal == tokLink {
		t.Fatal("reopen reused token")
	}
	if _, err := svc.Current(tokLink); !errors.Is(err, ErrSessionChanged) {
		t.Fatalf("old symlink token still valid: %v", err)
	}
	if snap2, err := svc.Current(tokReal); err != nil || snap2.AccessPath() != target || snap2.RealPath() != target {
		t.Fatalf("real open snapshot: %+v err=%v", snap2, err)
	}
}

func TestTokenIsolationAcrossConnections(t *testing.T) {
	path := filepath.Join(t.TempDir(), "a.org")
	_ = os.WriteFile(path, []byte("x"), 0o600)
	uri := fileURI(path)
	svc := NewService()
	t1, err := svc.Open(1, uri, 1, "one")
	if err != nil {
		t.Fatal(err)
	}
	t2, err := svc.Open(1, uri, 1, "one-reopen")
	if err != nil {
		t.Fatal(err)
	}
	if t1 == t2 {
		t.Fatal("reopen token collision")
	}
	if _, err := svc.Current(t1); !errors.Is(err, ErrSessionChanged) {
		t.Fatalf("old token should be invalid: %v", err)
	}
	t3, err := svc.Open(2, uri, 1, "conn2")
	if err != nil {
		t.Fatal(err)
	}
	if t3 == t2 {
		t.Fatal("different connections got same token")
	}
	// Closing connection 1 leaves connection 2 untouched.
	if err := svc.Close(1, uri); err != nil {
		t.Fatal(err)
	}
	if _, err := svc.Current(t2); !errors.Is(err, ErrSessionChanged) {
		t.Fatalf("conn1 token still valid: %v", err)
	}
	if snap, err := svc.Current(t3); err != nil || string(snap.Text()) != "conn2" {
		t.Fatalf("conn2 token affected: %v", err)
	}
	// CloseConnection closes all sessions for that connection only.
	otherPath := filepath.Join(t.TempDir(), "b.org")
	_ = os.WriteFile(otherPath, []byte("y"), 0o600)
	t4, err := svc.Open(2, fileURI(otherPath), 1, "other")
	if err != nil {
		t.Fatal(err)
	}
	svc.CloseConnection(2)
	if _, err := svc.Current(t3); !errors.Is(err, ErrSessionChanged) {
		t.Fatal("t3 not closed by CloseConnection")
	}
	if _, err := svc.Current(t4); !errors.Is(err, ErrSessionChanged) {
		t.Fatal("t4 not closed by CloseConnection")
	}
}

func TestWaitAheadCancelTimeoutAndClose(t *testing.T) {
	path := filepath.Join(t.TempDir(), "wait.org")
	_ = os.WriteFile(path, []byte("x"), 0o600)
	uri := fileURI(path)
	svc := NewService()
	token, err := svc.Open(1, uri, 5, "base")
	if err != nil {
		t.Fatal(err)
	}

	// Version ahead returns immediately.
	if _, err := svc.Wait(context.Background(), SessionRef{Token: token, Version: 3}, time.Second); !errors.Is(err, ErrVersionAhead) {
		t.Fatalf("expected ErrVersionAhead, got %v", err)
	}

	// Waiting for a future version resolves when the version arrives.
	done := make(chan *Snapshot, 1)
	errCh := make(chan error, 1)
	go func() {
		snap, err := svc.Wait(context.Background(), SessionRef{Token: token, Version: 7}, time.Second)
		if err != nil {
			errCh <- err
			return
		}
		done <- snap
	}()
	select {
	case <-done:
		t.Fatal("Wait returned before version arrived")
	case err := <-errCh:
		t.Fatalf("Wait errored early: %v", err)
	case <-time.After(40 * time.Millisecond):
	}
	if err := svc.Change(1, uri, 7, []ContentChange{{Text: "v7"}}); err != nil {
		t.Fatal(err)
	}
	select {
	case snap := <-done:
		if snap.Version() != 7 || string(snap.Text()) != "v7" {
			t.Fatalf("resolved snapshot = v%d %q", snap.Version(), snap.Text())
		}
	case err := <-errCh:
		t.Fatalf("Wait failed: %v", err)
	case <-time.After(time.Second):
		t.Fatal("Wait did not wake after Change")
	}

	// Context cancellation.
	ctx, cancel := context.WithCancel(context.Background())
	cancelErr := make(chan error, 1)
	go func() {
		_, err := svc.Wait(ctx, SessionRef{Token: token, Version: 8}, time.Second)
		cancelErr <- err
	}()
	time.Sleep(20 * time.Millisecond)
	cancel()
	select {
	case err := <-cancelErr:
		if !errors.Is(err, context.Canceled) {
			t.Fatalf("cancel err = %v", err)
		}
	case <-time.After(time.Second):
		t.Fatal("Wait did not stop on cancel")
	}

	// Timeout.
	if _, err := svc.Wait(context.Background(), SessionRef{Token: token, Version: 9}, 30*time.Millisecond); !errors.Is(err, ErrSyncTimeout) {
		t.Fatalf("timeout err = %v", err)
	}

	// Close wakes a waiter with ErrSessionChanged.
	closedErr := make(chan error, 1)
	go func() {
		_, err := svc.Wait(context.Background(), SessionRef{Token: token, Version: 10}, time.Second)
		closedErr <- err
	}()
	time.Sleep(20 * time.Millisecond)
	if err := svc.Close(1, uri); err != nil {
		t.Fatal(err)
	}
	select {
	case err := <-closedErr:
		if !errors.Is(err, ErrSessionChanged) {
			t.Fatalf("close wake err = %v", err)
		}
	case <-time.After(time.Second):
		t.Fatal("Wait not woken by Close")
	}
}

func TestRestorePendingBlocksUntilFullText(t *testing.T) {
	path := filepath.Join(t.TempDir(), "restore.org")
	_ = os.WriteFile(path, []byte("x"), 0o600)
	uri := fileURI(path)
	svc := NewService()
	token, err := svc.Open(1, uri, 1, "abc")
	if err != nil {
		t.Fatal(err)
	}
	if err := svc.MarkRestorePending(token, 1); err != nil {
		t.Fatal(err)
	}
	cur, _ := svc.Current(token)
	if !cur.RestorePending() || cur.Version() != 1 {
		t.Fatalf("pending snapshot = %+v", cur)
	}
	if err := svc.MarkRestorePending("missing", 1); !errors.Is(err, ErrSessionChanged) {
		t.Fatalf("mark missing token err = %v", err)
	}

	waitErr := make(chan error, 1)
	go func() {
		_, err := svc.Wait(context.Background(), SessionRef{Token: token, Version: 1}, time.Second)
		waitErr <- err
	}()
	select {
	case err := <-waitErr:
		t.Fatalf("Wait returned while restorePending: %v", err)
	case <-time.After(30 * time.Millisecond):
	}

	// Incremental update advances version but does not clear restorePending.
	if err := svc.Change(1, uri, 2, []ContentChange{{Range: rng(0, 0, 1), Text: "A"}}); err != nil {
		t.Fatal(err)
	}
	cur, _ = svc.Current(token)
	if !cur.RestorePending() || cur.Version() != 2 || string(cur.Text()) != "Abc" {
		t.Fatalf("after incremental: pending=%v v%d %q", cur.RestorePending(), cur.Version(), cur.Text())
	}
	select {
	case err := <-waitErr:
		if !errors.Is(err, ErrVersionAhead) {
			t.Fatalf("old waiter should be rejected after version advanced, got %v", err)
		}
	case <-time.After(time.Second):
		t.Fatal("old waiter not released")
	}
	// Waiting for the current version is still blocked while pending.
	wait2 := make(chan error, 1)
	go func() {
		_, err := svc.Wait(context.Background(), SessionRef{Token: token, Version: 2}, time.Second)
		wait2 <- err
	}()
	select {
	case err := <-wait2:
		t.Fatalf("Wait v2 returned while pending: %v", err)
	case <-time.After(30 * time.Millisecond):
	}

	// Full text update clears restorePending and makes higher version ready.
	if err := svc.Change(1, uri, 3, []ContentChange{{Text: "restored"}}); err != nil {
		t.Fatal(err)
	}
	cur, _ = svc.Current(token)
	if cur.RestorePending() || cur.Version() != 3 || string(cur.Text()) != "restored" {
		t.Fatalf("after full update: pending=%v v%d %q", cur.RestorePending(), cur.Version(), cur.Text())
	}
	snap, err := svc.Wait(context.Background(), SessionRef{Token: token, Version: 3}, time.Second)
	if err != nil || snap.Version() != 3 {
		t.Fatalf("Wait v3 = %v err=%v", snap, err)
	}
	// Old version request remains rejected.
	if _, err := svc.Wait(context.Background(), SessionRef{Token: token, Version: 2}, time.Second); !errors.Is(err, ErrVersionAhead) {
		t.Fatalf("old version accepted: %v", err)
	}
}

func TestParseCacheAndFailure(t *testing.T) {
	dir := t.TempDir()
	path := filepath.Join(dir, "parse.org")
	_ = os.WriteFile(path, []byte("x"), 0o600)
	uri := fileURI(path)
	svc := NewService()
	// Invalid UTF-8 makes Parse fail without modifying the snapshot.
	bad, err := svc.Open(1, uri, 1, string([]byte{0xff, 0xfe}))
	if err != nil {
		t.Fatal(err)
	}
	badSnap, _ := svc.Current(bad)
	if _, err := badSnap.Parse(); err == nil {
		t.Fatal("expected parse failure for invalid UTF-8")
	}
	if _, err := badSnap.Parse(); err == nil {
		t.Fatal("expected parse failure again")
	}
	if string(badSnap.Text()) != string([]byte{0xff, 0xfe}) || badSnap.Version() != 1 {
		t.Fatalf("bad snapshot modified: %q", badSnap.Text())
	}

	// Successful parse is cached on the snapshot; new version re-parses.
	token, err := svc.Open(2, uri, 1, "* A\n")
	if err != nil {
		t.Fatal(err)
	}
	snap1, _ := svc.Current(token)
	doc1, err := snap1.Parse()
	if err != nil {
		t.Fatal(err)
	}
	doc1b, _ := snap1.Parse()
	if doc1 != doc1b {
		t.Fatal("Parse did not return cached document")
	}
	// Restore-pending mark at same version reuses cache.
	if err := svc.MarkRestorePending(token, 1); err != nil {
		t.Fatal(err)
	}
	pendingSnap, _ := svc.Current(token)
	docPending, _ := pendingSnap.Parse()
	if docPending != doc1 {
		t.Fatal("same version/hash did not reuse parse cache")
	}
	if err := svc.Change(2, uri, 2, []ContentChange{{Text: "* B\n"}}); err != nil {
		t.Fatal(err)
	}
	snap2, _ := svc.Current(token)
	doc2, err := snap2.Parse()
	if err != nil {
		t.Fatal(err)
	}
	if doc2 == doc1 || doc2.ContentHash == doc1.ContentHash || len(doc2.Nodes) != 1 || doc2.Nodes[0].Title != "B" {
		t.Fatalf("new version parse wrong: %+v", doc2)
	}
	// Old snapshot still returns its own cached document.
	if old, _ := snap1.Parse(); old != doc1 {
		t.Fatal("old snapshot cache lost")
	}
}

func TestSavedEvents(t *testing.T) {
	path := filepath.Join(t.TempDir(), "save.org")
	_ = os.WriteFile(path, []byte("x"), 0o600)
	uri := fileURI(path)
	svc := NewService()
	sub1 := svc.SubscribeSaves(4)
	sub2 := svc.SubscribeSaves(4)
	token, err := svc.Open(1, uri, 2, "* X\n")
	if err != nil {
		t.Fatal(err)
	}
	snap, _ := svc.Current(token)
	if err := svc.NotifySaved(1, uri, "lsp:didSave"); err != nil {
		t.Fatal(err)
	}
	for i, ch := range []<-chan SavedEvent{sub1, sub2} {
		select {
		case ev := <-ch:
			if ev.AccessPath != path || ev.RealPath != path || ev.ContentHash != snap.Hash() || ev.Trigger != "lsp:didSave" || ev.Version != 2 {
				t.Fatalf("sub%d event = %+v", i+1, ev)
			}
		case <-time.After(time.Second):
			t.Fatalf("sub%d did not receive event", i+1)
		}
	}
	if err := svc.NotifySaved(9, uri, "x"); !errors.Is(err, ErrSessionChanged) {
		t.Fatalf("unknown connection save err = %v", err)
	}
	// Full subscriber must not block save notification.
	full := svc.SubscribeSaves(0)
	svc.publishSave(SavedEvent{RealPath: "drop"})
	done := make(chan struct{})
	go func() {
		svc.NotifySaved(1, uri, "again")
		close(done)
	}()
	select {
	case <-done:
	case <-time.After(time.Second):
		t.Fatal("NotifySaved blocked on full subscriber")
	}
	svc.UnsubscribeSaves(full)
	svc.UnsubscribeSaves(sub1)
	svc.UnsubscribeSaves(sub2)
}
