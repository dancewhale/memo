// Package adapter defines external adaptation boundaries (D109–D115, D129):
// filesystem scanning, emacsclient probing, and AI/material services. Concrete
// adapters are minimal and test doubles cover failure modes.
package adapter

import (
	"context"
	"encoding/json"
	"errors"
	"os"
	"os/exec"
	"path/filepath"
	"sort"
	"strings"
	"time"
)

// OrgScanner enumerates managed Org files. Complete is false when a directory
// could not be read completely; callers must retain old index data and report
// an incomplete scan in that case (D79).
type OrgScanner interface {
	Scan(ctx context.Context, roots []string) (paths []string, complete bool, err error)
}

// WalkOrgScanner scans roots for regular .org files without following
// directory symlink loops.
type WalkOrgScanner struct{}

// NewWalkOrgScanner returns a filesystem scanner.
func NewWalkOrgScanner() *WalkOrgScanner { return &WalkOrgScanner{} }

// Scan implements OrgScanner.
func (s *WalkOrgScanner) Scan(ctx context.Context, roots []string) ([]string, bool, error) {
	complete := true
	seen := make(map[string]bool)
	var paths []string
	for _, root := range roots {
		if ctx.Err() != nil {
			return nil, false, ctx.Err()
		}
		abs, err := filepath.Abs(root)
		if err != nil {
			complete = false
			continue
		}
		info, err := os.Stat(abs)
		if err != nil {
			complete = false
			continue
		}
		if !info.IsDir() {
			if strings.HasSuffix(abs, ".org") && !seen[abs] {
				seen[abs] = true
				paths = append(paths, abs)
			}
			continue
		}
		err = filepath.WalkDir(abs, func(path string, d os.DirEntry, walkErr error) error {
			if walkErr != nil {
				complete = false
				if d != nil && d.IsDir() {
					return filepath.SkipDir
				}
				return nil
			}
			if ctx.Err() != nil {
				return ctx.Err()
			}
			if d.IsDir() {
				return nil
			}
			if d.Type()&os.ModeSymlink != 0 {
				return nil
			}
			if !strings.HasSuffix(d.Name(), ".org") {
				return nil
			}
			real, err := filepath.EvalSymlinks(path)
			if err == nil {
				path = real
			}
			if !seen[path] {
				seen[path] = true
				paths = append(paths, path)
			}
			return nil
		})
		if err != nil {
			if errors.Is(err, context.Canceled) || errors.Is(err, context.DeadlineExceeded) {
				return nil, false, err
			}
			complete = false
		}
	}
	sort.Strings(paths)
	return paths, complete, nil
}

// EmacsProbeResult reports an emacsclient detection attempt (D109).
type EmacsProbeResult struct {
	Reachable     bool   `json:"reachable"`
	MemoAvailable bool   `json:"memoAvailable"`
	Unknown       bool   `json:"unknown"`
	Output        string `json:"output,omitempty"`
}

// EmacsProbe queries the running Emacs instance through emacsclient. A failed
// probe is reported as Unknown and must not be treated as proof that Emacs is
// not running (D109). It never starts Emacs.
type EmacsProbe interface {
	Probe(ctx context.Context) (EmacsProbeResult, error)
	// NativeOpenFiles enumerates file-visiting base buffers (D111, D112).
	NativeOpenFiles(ctx context.Context) ([]string, error)
}

// fixed expressions executed via emacsclient --eval.
const (
	probeExpr = `(progn (require 'memo nil t) (list :emacs t :memo (fboundp 'memo-health-check)))`
	filesExpr = `(json-encode (delq nil (mapcar (lambda (b) (let ((f (buffer-file-name b))) (and f (null (buffer-base-buffer b)) (expand-file-name f)))) (buffer-list))))`
)

// EmacsclientProbe runs emacsclient with a fixed Elisp expression and a
// bounded timeout.
type EmacsclientProbe struct {
	Binary  string
	Timeout time.Duration
	// Run allows tests to substitute the process invocation.
	Run func(ctx context.Context, args ...string) ([]byte, error)
}

// NewEmacsclientProbe creates a probe using emacsclient with timeout.
func NewEmacsclientProbe(binary string, timeout time.Duration) *EmacsclientProbe {
	if binary == "" {
		binary = "emacsclient"
	}
	if timeout <= 0 {
		timeout = 2 * time.Second
	}
	return &EmacsclientProbe{Binary: binary, Timeout: timeout}
}

func (p *EmacsclientProbe) run(ctx context.Context, args ...string) ([]byte, error) {
	cctx, cancel := context.WithTimeout(ctx, p.Timeout)
	defer cancel()
	if p.Run != nil {
		return p.Run(cctx, args...)
	}
	cmd := exec.CommandContext(cctx, p.Binary, args...)
	return cmd.Output()
}

// Probe checks emacsclient reachability and Memo availability.
func (p *EmacsclientProbe) Probe(ctx context.Context) (EmacsProbeResult, error) {
	out, err := p.run(ctx, "--eval", probeExpr)
	if err != nil {
		// Failure (including timeout) cannot prove Emacs is not running.
		return EmacsProbeResult{Unknown: true}, nil
	}
	res := EmacsProbeResult{Reachable: true, Output: strings.TrimSpace(string(out))}
	if strings.Contains(res.Output, ":memo t") {
		res.MemoAvailable = true
	}
	return res, nil
}

// NativeOpenFiles queries Emacs native buffer file-visiting state (D111/D112).
func (p *EmacsclientProbe) NativeOpenFiles(ctx context.Context) ([]string, error) {
	out, err := p.run(ctx, "--eval", filesExpr)
	if err != nil {
		return nil, err
	}
	var files []string
	trimmed := strings.TrimSpace(string(out))
	if trimmed == "" || trimmed == "nil" {
		return nil, nil
	}
	if err := json.Unmarshal([]byte(trimmed), &files); err != nil {
		return nil, err
	}
	return files, nil
}

// Material is a piece of content explicitly selected by the user for an AI
// session, with provenance and optional immutable blob hash (D76, D129).
type Material struct {
	SourcePath string `json:"sourcePath,omitempty"`
	Range      string `json:"range,omitempty"`
	Content    []byte `json:"content"`
	BlobHash   string `json:"blobHash,omitempty"`
}

// ErrUnauthorized is returned when an AI/material operation is not explicitly
// authorized by the user (A1–A3, D129).
var ErrUnauthorized = errors.New("adapter: operation requires explicit user authorization")

// AISubmission is an explicit AI request. Before A1–A3 are decided only
// user-selected materials and manually saved sessions are allowed; automatic
// full-library queries, unauthorized outbound content and external commands
// must not be exposed.
type AISubmission struct {
	SessionID    string     `json:"sessionId"`
	UserInput    string     `json:"userInput"`
	Materials    []Material `json:"materials"`
	UserSelected bool       `json:"userSelected"`
}

// Validate checks the minimum authorization boundary for S5.
func (s AISubmission) Validate() error {
	if !s.UserSelected {
		return ErrUnauthorized
	}
	for _, m := range s.Materials {
		if len(m.Content) == 0 && m.BlobHash == "" {
			return errors.New("adapter: empty material without snapshot")
		}
	}
	return nil
}

// AIAdapter sends explicitly selected material to an AI service and returns a
// raw reply. Concrete integrations are deferred; tests use stubs.
type AIAdapter interface {
	Submit(ctx context.Context, submission AISubmission) (reply string, err error)
}

// MaterialService is a placeholder interface for external material services
// such as Foliole MCP; concrete integration awaits version verification.
type MaterialService interface {
	NextMaterial(ctx context.Context) (Material, error)
	SubmitRating(ctx context.Context, materialID string, rating int) error
}
