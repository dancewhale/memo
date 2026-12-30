package document

import (
	"context"
	"errors"
	"os"
	"path/filepath"
	"strings"
	"sync"
	"testing"
	"time"
)

func uriOf(path string) string { return "file://" + filepath.ToSlash(path) }

func TestApplyUnopenedAtomicModeAndErrors(t *testing.T) {
	dir := t.TempDir()
	path := filepath.Join(dir, "doc.org")
	content := []byte("* 任务\n正文\n")
	if err := os.WriteFile(path, content, 0o640); err != nil {
		t.Fatal(err)
	}
	baseHash := contentHash(content)
	svc := NewService()
	sub := svc.SubscribeSaves(4)

	// Open document is refused; multiple sessions report ambiguity.
	tok1, err := svc.Open(1, uriOf(path), 1, string(content))
	if err != nil {
		t.Fatal(err)
	}
	if _, err := svc.ApplyUnopened(context.Background(), path, path, baseHash, []Edit{}); !errors.Is(err, ErrOpenDocument) {
		t.Fatalf("open doc err = %v", err)
	}
	if _, err := svc.Open(2, uriOf(path), 1, string(content)); err != nil {
		t.Fatal(err)
	}
	if _, err := svc.ApplyUnopened(context.Background(), path, path, baseHash, []Edit{}); !errors.Is(err, ErrMultiSessionAmbiguous) {
		t.Fatalf("multi session err = %v", err)
	}
	_ = tok1
	svc.CloseConnection(1)
	svc.CloseConnection(2)

	// Version conflict leaves the file untouched and leaves no temp files.
	if _, err := svc.ApplyUnopened(context.Background(), path, path, "wrong", []Edit{{StartByte: 0, EndByte: 1, Replacement: []byte("X")}}); !errors.Is(err, ErrVersionConflict) {
		t.Fatalf("version conflict err = %v", err)
	}
	got, _ := os.ReadFile(path)
	if string(got) != string(content) {
		t.Fatalf("file changed on conflict: %q", got)
	}

	// Invalid edits and invalid UTF-8 replacement are rejected without changes.
	if _, err := svc.ApplyUnopened(context.Background(), path, path, baseHash, []Edit{{StartByte: 0, EndByte: 999, Replacement: []byte("X")}}); !errors.Is(err, ErrInvalidEdit) {
		t.Fatalf("range err = %v", err)
	}
	if _, err := svc.ApplyUnopened(context.Background(), path, path, baseHash, []Edit{{StartByte: 0, EndByte: 1, Replacement: []byte{0xff}}}); !errors.Is(err, ErrInvalidEdit) {
		t.Fatalf("utf8 err = %v", err)
	}

	// Successful atomic replace.
	start := strings.Index(string(content), "任务")
	res, err := svc.ApplyUnopened(context.Background(), "/link/doc.org", path, baseHash, []Edit{{
		StartByte: start, EndByte: start + len("任务"), Replacement: []byte("完成"),
	}})
	if err != nil {
		t.Fatal(err)
	}
	if res.Persistence != "persisted" || res.ContentHash != contentHash([]byte("* 完成\n正文\n")) {
		t.Fatalf("result = %+v", res)
	}
	got, _ = os.ReadFile(path)
	if string(got) != "* 完成\n正文\n" {
		t.Fatalf("content = %q", got)
	}
	info, _ := os.Stat(path)
	if info.Mode().Perm() != 0o640 {
		t.Fatalf("mode = %v", info.Mode().Perm())
	}
	entries, _ := os.ReadDir(dir)
	if len(entries) != 1 {
		t.Fatalf("temp files left behind: %+v", entries)
	}
	select {
	case ev := <-sub:
		if ev.AccessPath != "/link/doc.org" || ev.RealPath != path || ev.ContentHash != res.ContentHash || ev.Trigger != "go-write" {
			t.Fatalf("event = %+v", ev)
		}
	case <-time.After(time.Second):
		t.Fatal("missing saved event")
	}

	// Deleted target is not recreated.
	missing := filepath.Join(dir, "gone.org")
	if _, err := svc.ApplyUnopened(context.Background(), missing, missing, "abc", nil); !errors.Is(err, ErrFileNotFound) {
		t.Fatalf("deleted err = %v", err)
	}
	if _, err := os.Stat(missing); !os.IsNotExist(err) {
		t.Fatal("deleted file recreated")
	}
}

func TestEditsToTextEditsUTF32(t *testing.T) {
	text := []byte("* 标题😀\n第二行\n")
	emojiIdx := strings.Index(string(text), "😀")
	edits := []Edit{
		{StartByte: emojiIdx, EndByte: emojiIdx + len("😀"), Replacement: []byte("X")},
	}
	teds, err := EditsToTextEdits(text, edits)
	if err != nil {
		t.Fatal(err)
	}
	if len(teds) != 1 {
		t.Fatalf("text edits = %+v", teds)
	}
	r := teds[0].Range
	if r.Start.Line != 0 || r.Start.Character != 4 || r.End.Line != 0 || r.End.Character != 5 || teds[0].NewText != "X" {
		t.Fatalf("range = %+v new=%q", r, teds[0].NewText)
	}
	// Second line, first two Chinese characters.
	line2 := strings.Index(string(text), "第二")
	teds, err = EditsToTextEdits(text, []Edit{{StartByte: line2, EndByte: line2 + len("第二"), Replacement: []byte("一")}})
	if err != nil {
		t.Fatal(err)
	}
	r = teds[0].Range
	if r.Start.Line != 1 || r.Start.Character != 0 || r.End.Line != 1 || r.End.Character != 2 {
		t.Fatalf("line2 range = %+v", r)
	}
	// Overlapping edits and mid-rune offsets are invalid.
	if _, err := EditsToTextEdits(text, []Edit{
		{StartByte: 0, EndByte: 3, Replacement: []byte("a")},
		{StartByte: 2, EndByte: 4, Replacement: []byte("b")},
	}); !errors.Is(err, ErrInvalidEdit) {
		t.Fatalf("overlap err = %v", err)
	}
	if _, err := EditsToTextEdits(text, []Edit{{StartByte: emojiIdx + 1, EndByte: emojiIdx + 2, Replacement: []byte("x")}}); !errors.Is(err, ErrInvalidEdit) {
		t.Fatalf("mid-rune err = %v", err)
	}
}

type recEditor struct {
	mu    sync.Mutex
	calls []ApplyEditParams
	fn    func(ctx context.Context, connID ConnID, params ApplyEditParams) (ApplyEditResult, error)
}

func (r *recEditor) ApplyEdit(ctx context.Context, connID ConnID, params ApplyEditParams) (ApplyEditResult, error) {
	r.mu.Lock()
	r.calls = append(r.calls, params)
	fn := r.fn
	r.mu.Unlock()
	if fn != nil {
		return fn(ctx, connID, params)
	}
	return ApplyEditResult{Applied: true, Persistence: "buffer-only"}, nil
}

func TestApplyToSessionValidationAndInFlight(t *testing.T) {
	path := filepath.Join(t.TempDir(), "live.org")
	_ = os.WriteFile(path, []byte("x"), 0o600)
	svc := NewService()
	tok, err := svc.Open(7, uriOf(path), 3, "* TODO 任务\n")
	if err != nil {
		t.Fatal(err)
	}
	ed := &recEditor{}
	svc.SetEditorClient(ed)
	edits := []Edit{{StartByte: 2, EndByte: 6, Replacement: []byte("DONE")}}
	res, err := svc.ApplyToSession(context.Background(), SessionRef{Token: tok, Version: 3}, edits)
	if err != nil {
		t.Fatal(err)
	}
	if !res.Applied || res.Persistence != "buffer-only" {
		t.Fatalf("res = %+v", res)
	}
	if len(ed.calls) != 1 {
		t.Fatalf("calls = %d", len(ed.calls))
	}
	call := ed.calls[0]
	if call.Session != string(tok) || len(call.Edit.DocumentChanges) != 1 || call.Edit.DocumentChanges[0].TextDocument.Version != 3 ||
		call.Edit.DocumentChanges[0].TextDocument.URI != uriOf(path) || call.Edit.DocumentChanges[0].Edits[0].NewText != "DONE" {
		t.Fatalf("call = %+v", call)
	}

	// Version/mode/invalid edit errors do not invoke the editor.
	if _, err := svc.ApplyToSession(context.Background(), SessionRef{Token: tok, Version: 2}, edits); !errors.Is(err, ErrVersionConflict) {
		t.Fatalf("version err = %v", err)
	}
	if _, err := svc.ApplyToSession(context.Background(), SessionRef{Token: "bad", Version: 3}, edits); !errors.Is(err, ErrSessionChanged) {
		t.Fatalf("session err = %v", err)
	}
	if _, err := svc.ApplyToSession(context.Background(), SessionRef{Token: tok, Version: 3}, []Edit{{StartByte: 0, EndByte: 99}}); !errors.Is(err, ErrInvalidEdit) {
		t.Fatalf("invalid edit err = %v", err)
	}
	if len(ed.calls) != 1 {
		t.Fatalf("editor called on invalid request")
	}

	// Restore-pending blocks modifications.
	if err := svc.MarkRestorePending(tok, 3); err != nil {
		t.Fatal(err)
	}
	if _, err := svc.ApplyToSession(context.Background(), SessionRef{Token: tok, Version: 3}, edits); !errors.Is(err, ErrRestorePending) {
		t.Fatalf("pending err = %v", err)
	}
	if err := svc.Change(7, uriOf(path), 4, []ContentChange{{Text: "* TODO 任务\n"}}); err != nil {
		t.Fatal(err)
	}

	// Concurrent in-flight apply is rejected; result releases the gate.
	entered := make(chan struct{})
	release := make(chan ApplyEditResult, 1)
	ed.fn = func(ctx context.Context, connID ConnID, params ApplyEditParams) (ApplyEditResult, error) {
		close(entered)
		return <-release, nil
	}
	ref4 := SessionRef{Token: tok, Version: 4}
	done := make(chan error, 1)
	go func() {
		_, err := svc.ApplyToSession(context.Background(), ref4, edits)
		done <- err
	}()
	<-entered
	if _, err := svc.ApplyToSession(context.Background(), ref4, edits); !errors.Is(err, ErrApplyInFlight) {
		t.Fatalf("in flight err = %v", err)
	}
	release <- ApplyEditResult{Applied: true, Persistence: "persisted"}
	if err := <-done; err != nil {
		t.Fatal(err)
	}
	ed.mu.Lock()
	ed.fn = nil
	ed.mu.Unlock()
	if _, err := svc.ApplyToSession(context.Background(), ref4, edits); err != nil {
		t.Fatalf("after release apply err = %v", err)
	}

	// No editor configured.
	svc2 := NewService()
	tok2, _ := svc2.Open(1, uriOf(path), 1, "abc")
	if _, err := svc2.ApplyToSession(context.Background(), SessionRef{Token: tok2, Version: 1}, []Edit{}); !errors.Is(err, ErrNoEditor) {
		t.Fatalf("no editor err = %v", err)
	}
}

func TestOriginalContentSources(t *testing.T) {
	dir := t.TempDir()
	path := filepath.Join(dir, "orig.org")
	if err := os.WriteFile(path, []byte("V1"), 0o600); err != nil {
		t.Fatal(err)
	}
	svc := NewService()
	_, h1, err := svc.ReadSaved(context.Background(), path)
	if err != nil {
		t.Fatal(err)
	}
	// Disk advances to V2; V1 remains available from the recent cache.
	if err := os.WriteFile(path, []byte("V2"), 0o600); err != nil {
		t.Fatal(err)
	}
	got, ok := svc.OriginalContent(path, h1)
	if !ok || string(got) != "V1" {
		t.Fatalf("cached original = %q ok=%v", got, ok)
	}
	if _, ok := svc.OriginalContent(path, "missing"); ok {
		t.Fatal("unknown hash must not resolve")
	}
	// Current disk version resolves directly.
	h2 := contentHash([]byte("V2"))
	if got, ok := svc.OriginalContent(path, h2); !ok || string(got) != "V2" {
		t.Fatalf("disk original = %q ok=%v", got, ok)
	}
	// Active snapshot content resolves even if disk/cache differ.
	tok, err := svc.Open(1, uriOf(path), 5, "V3")
	if err != nil {
		t.Fatal(err)
	}
	h3 := contentHash([]byte("V3"))
	if got, ok := svc.OriginalContent(path, h3); !ok || string(got) != "V3" {
		t.Fatalf("snapshot original = %q ok=%v", got, ok)
	}
	_ = tok
}

func TestReportedOpenFilesProtection(t *testing.T) {
	dir := t.TempDir()
	path := filepath.Join(dir, "open.org")
	content := []byte("* TODO 任务\n")
	if err := os.WriteFile(path, content, 0o600); err != nil {
		t.Fatal(err)
	}
	baseHash := contentHash(content)
	svc := NewService()
	svc.ReportOpenFiles("rpc:1", []string{path})
	if !svc.ReportedOpen(path) {
		t.Fatal("reported open file not protected")
	}
	if _, err := svc.ApplyUnopened(context.Background(), path, path, baseHash, []Edit{}); !errors.Is(err, ErrOpenDocument) {
		t.Fatalf("reported open write err = %v", err)
	}
	// Other client still protecting keeps file protected after one clears.
	svc.ReportOpenFiles("rpc:2", []string{path})
	svc.ClearOpenFiles("rpc:1")
	if !svc.ReportedOpen(path) {
		t.Fatal("second client protection lost")
	}
	// Symlink report resolves to the real target.
	link := filepath.Join(dir, "link.org")
	if err := os.Symlink(path, link); err != nil {
		t.Skipf("symlink unavailable: %v", err)
	}
	svc.ClearOpenFiles("rpc:2")
	svc.ReportOpenFiles("rpc:3", []string{link})
	if !svc.ReportedOpen(path) {
		t.Fatal("symlink report did not protect real path")
	}
	// New report replaces previous list for that connection.
	svc.ReportOpenFiles("rpc:3", []string{filepath.Join(dir, "other.org")})
	if svc.ReportedOpen(path) {
		t.Fatal("old report not replaced")
	}
	svc.ClearOpenFiles("rpc:3")
	if svc.ReportedOpen(path) {
		t.Fatal("protection not cleared")
	}
	if _, err := svc.ApplyUnopened(context.Background(), path, path, baseHash, nil); err != nil {
		t.Fatalf("write after clear err = %v", err)
	}
}

type fakeEmacsProbe struct {
	reachable bool
	unknown   bool
	files     []string
	filesErr  error
}

func (f fakeEmacsProbe) Probe(ctx context.Context) (bool, bool, error) {
	return f.reachable, f.unknown, nil
}

func (f fakeEmacsProbe) NativeOpenFiles(ctx context.Context) ([]string, error) {
	return f.files, f.filesErr
}

func TestEmacsProbeProtectsOpenFiles(t *testing.T) {
	dir := t.TempDir()
	path := filepath.Join(dir, "native.org")
	other := filepath.Join(dir, "other.org")
	content := []byte("* TODO 任务\n")
	if err := os.WriteFile(path, content, 0o600); err != nil {
		t.Fatal(err)
	}
	if err := os.WriteFile(other, content, 0o600); err != nil {
		t.Fatal(err)
	}
	hash := contentHash(content)
	svc := NewService()

	// Reachable Emacs with the file open protects it.
	svc.SetEmacsProbe(fakeEmacsProbe{reachable: true, files: []string{path}})
	if _, err := svc.ApplyUnopened(context.Background(), path, path, hash, nil); !errors.Is(err, ErrOpenDocument) {
		t.Fatalf("native open protection err = %v", err)
	}
	// A different open file does not block the target.
	if _, err := svc.ApplyUnopened(context.Background(), other, other, hash, nil); err != nil {
		t.Fatalf("unrelated native file blocked write: %v", err)
	}
	// Symlinked native path resolves to real path.
	link := filepath.Join(dir, "link.org")
	if err := os.Symlink(path, link); err != nil {
		t.Skipf("symlink unavailable: %v", err)
	}
	svc.SetEmacsProbe(fakeEmacsProbe{reachable: true, files: []string{link}})
	if _, err := svc.ApplyUnopened(context.Background(), path, path, hash, []Edit{}); !errors.Is(err, ErrOpenDocument) {
		t.Fatalf("symlink native open err = %v", err)
	}
	// Probe unknown/failure allows independently validated write (D110).
	svc.SetEmacsProbe(fakeEmacsProbe{unknown: true})
	if _, err := svc.ApplyUnopened(context.Background(), path, path, hash, []Edit{}); err != nil {
		t.Fatalf("unknown probe blocked write: %v", err)
	}
	svc.SetEmacsProbe(fakeEmacsProbe{reachable: true, filesErr: errors.New("native failed")})
	if _, err := svc.ApplyUnopened(context.Background(), path, path, hash, []Edit{}); err != nil {
		t.Fatalf("native failure blocked write: %v", err)
	}
	// Ambiguous native path resolution is conservative.
	svc.SetEmacsProbe(fakeEmacsProbe{reachable: true, files: []string{filepath.Join(dir, "missing-link.org")}})
	// missing path resolves to cleaned absolute path (not target), so allowed.
	if _, err := svc.ApplyUnopened(context.Background(), path, path, hash, []Edit{}); err != nil {
		t.Fatalf("missing unrelated native path blocked write: %v", err)
	}
	// When an RPC client reports open files (even empty), native probe is skipped.
	svc.SetEmacsProbe(fakeEmacsProbe{reachable: true, files: []string{path}})
	svc.ReportOpenFiles("rpc:1", nil)
	if _, err := svc.ApplyUnopened(context.Background(), path, path, hash, []Edit{}); err != nil {
		t.Fatalf("reporter present should skip native probe: %v", err)
	}
}

func TestLSPDisconnectUnknownStateProtection(t *testing.T) {
	dir := t.TempDir()
	path := filepath.Join(dir, "lost.org")
	content := []byte("* TODO 任务\n")
	if err := os.WriteFile(path, content, 0o600); err != nil {
		t.Fatal(err)
	}
	hash := contentHash(content)
	svc := NewService()
	if _, err := svc.Open(1, uriOf(path), 1, string(content)); err != nil {
		t.Fatal(err)
	}
	svc.CloseConnection(1)

	// RPC collaboration still present -> unknown document remains protected (D106).
	svc.ReportOpenFiles("rpc:1", []string{filepath.Join(dir, "other.org")})
	if _, err := svc.ApplyUnopened(context.Background(), path, path, hash, []Edit{}); !errors.Is(err, ErrOpenDocument) {
		t.Fatalf("unknown with reporter err = %v", err)
	}
	// No reporter and no probe -> D110 allows independently validated write.
	svc.ClearOpenFiles("rpc:1")
	if _, err := svc.ApplyUnopened(context.Background(), path, path, hash, []Edit{}); err != nil {
		t.Fatalf("D110 lost collaboration err = %v", err)
	}

	// Reopen/close explicit clears unknown.
	svc2 := NewService()
	if _, err := svc2.Open(1, uriOf(path), 1, string(content)); err != nil {
		t.Fatal(err)
	}
	svc2.CloseConnection(1)
	if err := svc2.Close(2, uriOf(path)); err != nil {
		t.Fatal(err)
	}
	svc2.ReportOpenFiles("rpc:1", nil)
	if _, err := svc2.ApplyUnopened(context.Background(), path, path, hash, []Edit{}); err != nil {
		t.Fatalf("explicit close should clear unknown: %v", err)
	}

	// Reachable Emacs confirms file closed via native detection, clears unknown.
	svc3 := NewService()
	svc3.SetEmacsProbe(fakeEmacsProbe{reachable: true, files: []string{filepath.Join(dir, "other.org")}})
	if _, err := svc3.Open(1, uriOf(path), 1, string(content)); err != nil {
		t.Fatal(err)
	}
	svc3.CloseConnection(1)
	if _, err := svc3.ApplyUnopened(context.Background(), path, path, hash, []Edit{}); err != nil {
		t.Fatalf("native confirmation write err = %v", err)
	}
	// Native detection still listing file keeps protection.
	svc4 := NewService()
	svc4.SetEmacsProbe(fakeEmacsProbe{reachable: true, files: []string{path}})
	if _, err := svc4.Open(1, uriOf(path), 1, string(content)); err != nil {
		t.Fatal(err)
	}
	svc4.CloseConnection(1)
	if _, err := svc4.ApplyUnopened(context.Background(), path, path, hash, []Edit{}); !errors.Is(err, ErrOpenDocument) {
		t.Fatalf("native open should protect: %v", err)
	}
}
