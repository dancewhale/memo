package document

import (
	"context"
	"crypto/sha256"
	"encoding/hex"
	"errors"
	"os"
	"path/filepath"
	"unicode/utf8"
)

// ApplyUnopenedResult is returned after an independent file write.
type ApplyUnopenedResult struct {
	ContentHash string
	Persistence string // always "persisted" on success
}

// ApplyUnopened applies byte edits to a confirmed-unopened file and replaces
// it atomically (D128):
//   - the base content hash must match the current file (else version conflict)
//   - the new content is built in memory and written to a temp file in the
//     same directory, synced, and renamed after re-verifying the base hash
//   - a confirmed open document is refused
//   - a deleted/missing target is not recreated
func (s *Service) ApplyUnopened(ctx context.Context, accessPath, realPath, baseHash string, edits []Edit) (ApplyUnopenedResult, error) {
	if err := ctx.Err(); err != nil {
		return ApplyUnopenedResult{}, err
	}
	if realPath == "" {
		realPath = accessPath
	}
	if accessPath == "" {
		accessPath = realPath
	}
	rp, err := resolveFSPath(realPath)
	if err != nil {
		return ApplyUnopenedResult{}, ErrPathError
	}
	realPath = rp

	if baseHash == "" {
		return ApplyUnopenedResult{}, ErrVersionConflict
	}

	// Refuse independent writes while any live session holds this file.
	s.mu.Lock()
	var openTokens int
	for _, sess := range s.sessions {
		if sess.realPath == realPath {
			openTokens++
		}
	}
	reported := false
	for _, set := range s.reportedOpen {
		if set[realPath] {
			reported = true
			break
		}
	}
	hasReporter := len(s.reportedOpen) > 0
	isUnknown := s.unknown[realPath]
	probe := s.emacsProbe
	s.mu.Unlock()
	if openTokens > 1 {
		return ApplyUnopenedResult{}, ErrMultiSessionAmbiguous
	}
	if openTokens == 1 || reported {
		return ApplyUnopenedResult{}, ErrOpenDocument
	}
	if hasReporter {
		// D106: RPC collaboration is present but LSP lost this document's
		// session; keep it unknown/protected until reopened or closed.
		if isUnknown {
			return ApplyUnopenedResult{}, ErrOpenDocument
		}
	} else if probe != nil && !isUnknown {
		// When no collaboration source reports open files, consult emacsclient
		// native detection (D109-D111); probe failures fall back to D110.
		reachable, unknown, err := probe.Probe(ctx)
		if err == nil && !unknown && reachable {
			files, ferr := probe.NativeOpenFiles(ctx)
			if ferr == nil {
				for _, f := range files {
					rp, rerr := resolveFSPath(f)
					if rerr != nil {
						// Cannot rule out that this ambiguous path refers to the target.
						return ApplyUnopenedResult{}, ErrOpenDocument
					}
					if rp == realPath {
						return ApplyUnopenedResult{}, ErrOpenDocument
					}
				}
			}
		}
	} else if !hasReporter && isUnknown && probe != nil {
		// Completely lost collaboration with a reachable Emacs: use native
		// detection to confirm the file is no longer open before writing.
		reachable, unknown, err := probe.Probe(ctx)
		if err == nil && !unknown && reachable {
			files, ferr := probe.NativeOpenFiles(ctx)
			if ferr == nil {
				for _, f := range files {
					rp, rerr := resolveFSPath(f)
					if rerr != nil {
						return ApplyUnopenedResult{}, ErrOpenDocument
					}
					if rp == realPath {
						return ApplyUnopenedResult{}, ErrOpenDocument
					}
				}
				s.ClearUnknown(realPath)
			}
		}
	}
	// If isUnknown and no reporter and probe nil/unknown/failure: D110 permits
	// an independently validated write when collaboration is completely lost.

	content, err := os.ReadFile(realPath)
	if err != nil {
		if errors.Is(err, os.ErrNotExist) {
			return ApplyUnopenedResult{}, ErrFileNotFound
		}
		return ApplyUnopenedResult{}, ErrPathError
	}
	if contentHash(content) != baseHash {
		return ApplyUnopenedResult{}, ErrVersionConflict
	}
	newContent, err := applyEditsBytes(content, edits)
	if err != nil {
		return ApplyUnopenedResult{}, err
	}
	if !utf8.Valid(newContent) {
		return ApplyUnopenedResult{}, ErrInvalidEdit
	}

	info, err := os.Stat(realPath)
	if err != nil {
		return ApplyUnopenedResult{}, ErrPathError
	}
	dir := filepath.Dir(realPath)
	tmp, err := os.CreateTemp(dir, ".memo-*.tmp")
	if err != nil {
		return ApplyUnopenedResult{}, ErrPathError
	}
	tmpName := tmp.Name()
	cleanup := func() {
		tmp.Close()
		os.Remove(tmpName)
	}
	if err := tmp.Chmod(info.Mode().Perm()); err != nil {
		cleanup()
		return ApplyUnopenedResult{}, ErrPathError
	}
	if _, err := tmp.Write(newContent); err != nil {
		cleanup()
		return ApplyUnopenedResult{}, ErrPathError
	}
	if err := tmp.Sync(); err != nil {
		cleanup()
		return ApplyUnopenedResult{}, ErrPathError
	}
	if err := tmp.Close(); err != nil {
		os.Remove(tmpName)
		return ApplyUnopenedResult{}, ErrPathError
	}

	// Re-verify the disk content immediately before replacing it.
	check, err := os.ReadFile(realPath)
	if err != nil {
		os.Remove(tmpName)
		return ApplyUnopenedResult{}, ErrPathError
	}
	if contentHash(check) != baseHash {
		os.Remove(tmpName)
		return ApplyUnopenedResult{}, ErrVersionConflict
	}
	if err := os.Rename(tmpName, realPath); err != nil {
		os.Remove(tmpName)
		return ApplyUnopenedResult{}, ErrPathError
	}
	if d, err := os.Open(dir); err == nil {
		_ = d.Sync()
		_ = d.Close()
	}

	newHash := contentHash(newContent)
	s.cacheStore(realPath, newHash, newContent)
	s.publishSave(SavedEvent{
		AccessPath:  accessPath,
		RealPath:    realPath,
		ContentHash: newHash,
		Trigger:     "go-write",
		Version:     0,
	})
	return ApplyUnopenedResult{ContentHash: newHash, Persistence: "persisted"}, nil
}

func contentHash(b []byte) string {
	sum := sha256.Sum256(b)
	return hex.EncodeToString(sum[:])
}

// resolveFSPath resolves symlinks when possible (D113).
func resolveFSPath(path string) (string, error) {
	abs, err := filepath.Abs(path)
	if err != nil {
		return "", err
	}
	if resolved, err := filepath.EvalSymlinks(abs); err == nil {
		return resolved, nil
	} else if errors.Is(err, os.ErrNotExist) {
		return abs, nil
	} else {
		return "", err
	}
}
