package adapter

import (
	"context"
	"errors"
	"os"
	"path/filepath"
	"testing"
	"time"
)

func TestWalkOrgScanner(t *testing.T) {
	dir := t.TempDir()
	if err := os.MkdirAll(filepath.Join(dir, "sub"), 0o700); err != nil {
		t.Fatal(err)
	}
	for _, p := range []string{"a.org", "sub/b.org", "ignore.txt"} {
		if err := os.WriteFile(filepath.Join(dir, p), []byte("* x\n"), 0o600); err != nil {
			t.Fatal(err)
		}
	}
	sc := NewWalkOrgScanner()
	paths, complete, err := sc.Scan(context.Background(), []string{dir})
	if err != nil || !complete || len(paths) != 2 {
		t.Fatalf("paths=%v complete=%v err=%v", paths, complete, err)
	}
	// Missing root makes scan incomplete rather than silently complete.
	_, complete, err = sc.Scan(context.Background(), []string{filepath.Join(dir, "missing")})
	if err != nil || complete {
		t.Fatalf("missing root complete=%v err=%v", complete, err)
	}
}

func TestEmacsclientProbeFailureIsUnknown(t *testing.T) {
	p := NewEmacsclientProbe("emacsclient", 10*time.Millisecond)
	p.Run = func(ctx context.Context, args ...string) ([]byte, error) {
		<-ctx.Done()
		return nil, ctx.Err()
	}
	res, err := p.Probe(context.Background())
	if err != nil || !res.Unknown || res.Reachable {
		t.Fatalf("timeout probe = %+v err=%v", res, err)
	}
	// Successful probe reports Memo availability.
	p.Run = func(ctx context.Context, args ...string) ([]byte, error) {
		if len(args) == 2 && args[0] == "--eval" {
			return []byte("(:emacs t :memo t)"), nil
		}
		return nil, errors.New("unexpected")
	}
	res, _ = p.Probe(context.Background())
	if !res.Reachable || !res.MemoAvailable || res.Unknown {
		t.Fatalf("success probe = %+v", res)
	}
	// Native open files list parsing.
	p.Run = func(ctx context.Context, args ...string) ([]byte, error) {
		return []byte(`["/tmp/a.org","/tmp/b.org"]`), nil
	}
	files, err := p.NativeOpenFiles(context.Background())
	if err != nil || len(files) != 2 || files[0] != "/tmp/a.org" {
		t.Fatalf("files = %v err=%v", files, err)
	}
	p.Run = func(ctx context.Context, args ...string) ([]byte, error) {
		return nil, errors.New("connection refused")
	}
	if _, err := p.NativeOpenFiles(context.Background()); err == nil {
		t.Fatal("native open files failure must be reported")
	}
}

func TestAISubmissionAuthorization(t *testing.T) {
	sub := AISubmission{
		SessionID: "s1", UserInput: "hi",
		Materials:    []Material{{SourcePath: "/tmp/a.org", Content: []byte("材料")}},
		UserSelected: true,
	}
	if err := sub.Validate(); err != nil {
		t.Fatalf("explicit selection rejected: %v", err)
	}
	sub.UserSelected = false
	if err := sub.Validate(); !errors.Is(err, ErrUnauthorized) {
		t.Fatalf("automatic selection err = %v", err)
	}
	sub.UserSelected = true
	sub.Materials = []Material{{SourcePath: "/tmp/a.org"}}
	if err := sub.Validate(); err == nil {
		t.Fatal("material without snapshot should be rejected")
	}
}
