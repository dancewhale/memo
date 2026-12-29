// Package document implements the S3 document service (D127): token-isolated
// document sessions, immutable Live snapshots, version waiting/cancellation,
// restore-pending state after D101 rollback, lazy parse caching and save
// events.
package document

import (
	"context"
	"crypto/sha256"
	"encoding/hex"
	"errors"
	"sync"

	"memo/internal/org"
)

// ErrSessionChanged is returned when a token no longer names a current open
// batch (closed, reopened, or connection closed).
var ErrSessionChanged = errors.New("document: session changed")

// ErrVersionAhead is returned when the current snapshot version is greater
// than the requested version.
var ErrVersionAhead = errors.New("document: version ahead")

// ErrVersionNotIncreasing is returned when a change does not strictly
// increase the document version.
var ErrVersionNotIncreasing = errors.New("document: version must strictly increase")

// ErrSyncTimeout is returned when Wait exceeds its timeout.
var ErrSyncTimeout = errors.New("document: sync not ready")

// ErrInvalidURI is returned for a non-file or unresolvable URI.
var ErrInvalidURI = errors.New("document: invalid file URI")

// ErrInvalidRange is returned for an out-of-range UTF-32 change position.
var ErrInvalidRange = errors.New("document: invalid change range")

// ErrInvalidVersion is returned for a negative Open version.
var ErrInvalidVersion = errors.New("document: invalid version")

// ErrInvalidText is returned when incremental editing receives invalid UTF-8.
var ErrInvalidText = errors.New("document: invalid UTF-8 text")

// ConnID identifies an LSP connection.
type ConnID uint64

// SessionToken is an opaque per-didOpen document session token.
type SessionToken string

// SessionKey identifies the current open batch for a connection and path.
type SessionKey struct {
	ConnID   ConnID
	RealPath string
}

// SessionRef binds a Live request to a document session token and version.
type SessionRef struct {
	Token   SessionToken `json:"session"`
	Version int          `json:"version"`
}

// Position is an LSP UTF-32 position (code points per line).
type Position struct {
	Line      int `json:"line"`
	Character int `json:"character"`
}

// Range is an LSP range.
type Range struct {
	Start Position `json:"start"`
	End   Position `json:"end"`
}

// ContentChange is one LSP didChange content change. A nil Range replaces the
// whole document (full-text update).
type ContentChange struct {
	Range *Range `json:"range,omitempty"`
	Text  string `json:"text"`
}

// Snapshot is an immutable published document state. After publication its
// fields never change; a new version publishes a new Snapshot.
type Snapshot struct {
	token          SessionToken
	accessPath     string
	realPath       string
	version        int
	hash           string
	text           []byte
	restorePending bool

	cache *parseCache
}

type parseCache struct {
	mu  sync.Mutex
	doc *org.Document
}

func newSnapshot(token SessionToken, accessPath, realPath string, version int, text []byte, restorePending bool) *Snapshot {
	cp := make([]byte, len(text))
	copy(cp, text)
	sum := sha256.Sum256(cp)
	return &Snapshot{
		token:          token,
		accessPath:     accessPath,
		realPath:       realPath,
		version:        version,
		hash:           hex.EncodeToString(sum[:]),
		text:           cp,
		restorePending: restorePending,
		cache:          &parseCache{},
	}
}

// Token returns the session token this snapshot belongs to.
func (s *Snapshot) Token() SessionToken { return s.token }

// AccessPath returns the original access path from the LSP URI.
func (s *Snapshot) AccessPath() string { return s.accessPath }

// RealPath returns the path after resolving symlinks.
func (s *Snapshot) RealPath() string { return s.realPath }

// Version returns the LSP document version.
func (s *Snapshot) Version() int { return s.version }

// Hash returns the SHA-256 hex digest of the snapshot content.
func (s *Snapshot) Hash() string { return s.hash }

// RestorePending reports whether D101 full-text restoration is awaited.
func (s *Snapshot) RestorePending() bool { return s.restorePending }

// Text returns a copy of the UTF-8 content bytes.
func (s *Snapshot) Text() []byte {
	cp := make([]byte, len(s.text))
	copy(cp, s.text)
	return cp
}

// bytes returns the immutable internal content slice (read-only use).
func (s *Snapshot) bytes() []byte { return s.text }

// Parse lazily parses this snapshot with the Org subset parser. A successful
// result is cached on this snapshot (which corresponds to one version and
// content hash); a parse failure is not cached and does not modify the
// snapshot.
func (s *Snapshot) Parse() (*org.Document, error) {
	s.cache.mu.Lock()
	defer s.cache.mu.Unlock()
	if s.cache.doc != nil {
		return s.cache.doc, nil
	}
	doc, err := org.Parse(s.realPath, s.text)
	if err != nil {
		return nil, err
	}
	s.cache.doc = doc
	return doc, nil
}

// SavedEvent is published after a successful save (D127).
type SavedEvent struct {
	AccessPath  string `json:"accessPath"`
	RealPath    string `json:"realPath"`
	ContentHash string `json:"contentHash"`
	Trigger     string `json:"trigger"`
	Version     int    `json:"version"`
}

// ContextCause returns a concise reason for a canceled wait.
func ContextCause(ctx context.Context) error {
	if ctx == nil {
		return nil
	}
	return ctx.Err()
}
