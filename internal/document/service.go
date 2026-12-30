package document

import (
	"context"
	"crypto/rand"
	"encoding/hex"
	"errors"
	"net/url"
	"os"
	"path/filepath"
	"sync"
	"time"
)

// Service manages document sessions and snapshots.
type Service struct {
	mu       sync.Mutex
	sessions map[SessionToken]*session
	byKey    map[SessionKey]SessionToken

	subsMu sync.Mutex
	subs   map[chan SavedEvent]struct{}

	tokenGen func() string

	editor EditorClient

	cacheMu sync.Mutex
	cache   map[string]*originalCache

	reportedOpen map[string]map[string]bool // source -> real paths
	unknown      map[string]bool            // files from abnormally closed LSP sessions (D106)
	emacsProbe   EmacsProbe
}

// EmacsProbe detects whether Emacs is reachable and which base buffers visit
// files (D109, D111). Unknown probe failures must not block independent writes
// when collaboration is completely lost (D110).
type EmacsProbe interface {
	Probe(ctx context.Context) (reachable bool, unknown bool, err error)
	NativeOpenFiles(ctx context.Context) ([]string, error)
}

type originalCache struct {
	entries map[string][]byte
	order   []string
}

const originalCacheLimit = 8

type session struct {
	token            SessionToken
	key              SessionKey
	uri              string
	accessPath       string
	realPath         string
	current          *Snapshot
	restorePending   bool
	applyInFlight    bool
	applyBaseVersion int
	waitCh           chan struct{}
}

// NewService creates an empty document service.
func NewService() *Service {
	return &Service{
		sessions:     make(map[SessionToken]*session),
		byKey:        make(map[SessionKey]SessionToken),
		subs:         make(map[chan SavedEvent]struct{}),
		tokenGen:     randomToken,
		cache:        make(map[string]*originalCache),
		reportedOpen: make(map[string]map[string]bool),
		unknown:      make(map[string]bool),
	}
}

// SetEditorClient configures the LSP transport used for memo/applyEdit.
func (s *Service) SetEditorClient(e EditorClient) {
	s.mu.Lock()
	s.editor = e
	s.mu.Unlock()
}

// SetEmacsProbe configures emacsclient-based native open-file detection.
func (s *Service) SetEmacsProbe(p EmacsProbe) {
	s.mu.Lock()
	s.emacsProbe = p
	s.mu.Unlock()
}

func randomToken() string {
	var b [16]byte
	if _, err := rand.Read(b[:]); err != nil {
		// crypto/rand failure is practically unreachable; fall back to a
		// time-derived value rather than returning an error.
		return "tok-" + time.Now().Format("20060102150405.000000000")
	}
	return hex.EncodeToString(b[:])
}

func (s *Service) nextTokenLocked() SessionToken {
	for {
		tok := SessionToken(s.tokenGen())
		if _, exists := s.sessions[tok]; !exists {
			return tok
		}
	}
}

// Open starts a new open batch and session token for connID+URI. Any previous
// batch for the same connection and URI is invalidated immediately.
func (s *Service) Open(connID ConnID, uri string, version int, text string) (SessionToken, error) {
	accessPath, realPath, err := resolveURI(uri)
	if err != nil {
		return "", err
	}
	if version < 0 {
		return "", ErrInvalidVersion
	}
	s.mu.Lock()
	defer s.mu.Unlock()

	key := SessionKey{ConnID: connID, RealPath: realPath}
	if oldToken, ok := s.byKey[key]; ok {
		s.invalidateLocked(oldToken)
	}
	delete(s.unknown, realPath)
	token := s.nextTokenLocked()
	snap := newSnapshot(token, accessPath, realPath, version, []byte(text), false)
	sess := &session{
		token:      token,
		key:        key,
		uri:        uri,
		accessPath: accessPath,
		realPath:   realPath,
		current:    snap,
		waitCh:     make(chan struct{}),
	}
	s.sessions[token] = sess
	s.byKey[key] = token
	return token, nil
}

func (s *Service) invalidateLocked(token SessionToken) {
	sess, ok := s.sessions[token]
	if !ok {
		return
	}
	delete(s.sessions, token)
	if s.byKey[sess.key] == token {
		delete(s.byKey, sess.key)
	}
	close(sess.waitCh)
	sess.waitCh = make(chan struct{})
}

func wakeLocked(sess *session) {
	close(sess.waitCh)
	sess.waitCh = make(chan struct{})
}

// Change applies an incremental or full-text update. The version must strictly
// increase over the current batch version (gaps are allowed). A full-text
// update is the only way to clear restorePending.
func (s *Service) Change(connID ConnID, uri string, version int, changes []ContentChange) error {
	_, realPath, err := resolveURI(uri)
	if err != nil {
		return err
	}
	s.mu.Lock()
	defer s.mu.Unlock()
	key := SessionKey{ConnID: connID, RealPath: realPath}
	token, ok := s.byKey[key]
	if !ok {
		return ErrSessionChanged
	}
	sess := s.sessions[token]
	if version <= sess.current.version {
		return ErrVersionNotIncreasing
	}
	oldSnap := sess.current
	newText, full, err := applyContentChanges(oldSnap.bytes(), changes)
	if err != nil {
		return err
	}
	s.cacheStore(sess.realPath, oldSnap.hash, oldSnap.bytes())
	restore := sess.restorePending
	if full && restore {
		restore = false
		sess.restorePending = false
	}
	sess.current = newSnapshot(sess.token, sess.accessPath, sess.realPath, version, newText, restore)
	wakeLocked(sess)
	return nil
}

// Close ends the current batch for connID+URI and wakes waiters.
func (s *Service) Close(connID ConnID, uri string) error {
	_, realPath, err := resolveURI(uri)
	if err != nil {
		return err
	}
	s.mu.Lock()
	defer s.mu.Unlock()
	key := SessionKey{ConnID: connID, RealPath: realPath}
	delete(s.unknown, realPath)
	if token, ok := s.byKey[key]; ok {
		s.invalidateLocked(token)
	}
	return nil
}

// CloseConnection ends all batches opened on connID.
func (s *Service) CloseConnection(connID ConnID) {
	s.mu.Lock()
	defer s.mu.Unlock()
	var tokens []SessionToken
	for token, sess := range s.sessions {
		if sess.key.ConnID == connID {
			tokens = append(tokens, token)
			// D106: documents left open on an abnormally closed LSP connection
			// become unknown until confirmed closed or reopened.
			s.unknown[sess.realPath] = true
		}
	}
	for _, token := range tokens {
		s.invalidateLocked(token)
	}
}

// ClearUnknown marks a file as confirmed closed/reopened (for example after
// explicit native detection).
func (s *Service) ClearUnknown(realPath string) {
	if rp, err := resolveFSPath(realPath); err == nil {
		realPath = rp
	}
	s.mu.Lock()
	delete(s.unknown, realPath)
	s.mu.Unlock()
}

// MarkRestorePending marks a session as waiting for full-text restoration
// after a D100 rollback (D101). Until a full-text update arrives, Wait does
// not publish the snapshot as ready.
func (s *Service) MarkRestorePending(token SessionToken, failedVersion int) error {
	s.mu.Lock()
	defer s.mu.Unlock()
	sess, ok := s.sessions[token]
	if !ok {
		return ErrSessionChanged
	}
	sess.restorePending = true
	cur := sess.current
	next := newSnapshot(cur.token, cur.accessPath, cur.realPath, cur.version, cur.bytes(), true)
	next.cache = cur.cache // same version and content hash reuse parsed result
	sess.current = next
	wakeLocked(sess)
	return nil
}

// Wait waits until the snapshot for ref.Token reaches exactly ref.Version and
// is ready (not restorePending). It returns immediately with:
//   - ErrSessionChanged when the token is missing/replaced
//   - ErrVersionAhead when the current version is greater than ref.Version
//   - ctx.Err() on cancel, ErrSyncTimeout on timeout
func (s *Service) Wait(ctx context.Context, ref SessionRef, timeout time.Duration) (*Snapshot, error) {
	if ctx == nil {
		ctx = context.Background()
	}
	var timer *time.Timer
	var timeoutCh <-chan time.Time
	if timeout > 0 {
		timer = time.NewTimer(timeout)
		defer timer.Stop()
		timeoutCh = timer.C
	}
	for {
		s.mu.Lock()
		sess, ok := s.sessions[ref.Token]
		if !ok {
			s.mu.Unlock()
			return nil, ErrSessionChanged
		}
		cur := sess.current
		// D128 in-flight gate: versions above the apply base version are not
		// ready until the applyEdit response arrives.
		if sess.applyInFlight && cur.version > sess.applyBaseVersion {
			waitCh := sess.waitCh
			s.mu.Unlock()
			select {
			case <-waitCh:
				continue
			case <-ctx.Done():
				return nil, ctx.Err()
			case <-timeoutCh:
				return nil, ErrSyncTimeout
			}
		}
		if cur.version > ref.Version {
			s.mu.Unlock()
			return nil, ErrVersionAhead
		}
		if cur.version == ref.Version && !sess.restorePending {
			s.mu.Unlock()
			return cur, nil
		}
		waitCh := sess.waitCh
		s.mu.Unlock()

		select {
		case <-waitCh:
			continue
		case <-ctx.Done():
			return nil, ctx.Err()
		case <-timeoutCh:
			return nil, ErrSyncTimeout
		}
	}
}

// Current returns the current snapshot for token without waiting.
func (s *Service) Current(token SessionToken) (*Snapshot, error) {
	s.mu.Lock()
	defer s.mu.Unlock()
	sess, ok := s.sessions[token]
	if !ok {
		return nil, ErrSessionChanged
	}
	return sess.current, nil
}

// SubscribeSaves registers a subscriber for SavedEvent notifications. Events
// are delivered without blocking the save confirmation; if the buffer is full
// the event is dropped (scan/reconcile covers omissions, D79).
func (s *Service) SubscribeSaves(buffer int) <-chan SavedEvent {
	if buffer < 0 {
		buffer = 0
	}
	ch := make(chan SavedEvent, buffer)
	s.subsMu.Lock()
	s.subs[ch] = struct{}{}
	s.subsMu.Unlock()
	return ch
}

// UnsubscribeSaves removes a subscriber and closes its channel.
func (s *Service) UnsubscribeSaves(ch <-chan SavedEvent) {
	s.subsMu.Lock()
	defer s.subsMu.Unlock()
	for sub := range s.subs {
		if sub == ch {
			delete(s.subs, sub)
			close(sub)
			return
		}
	}
}

// NotifySaved publishes a SavedEvent for the current snapshot of the open
// batch for connID+URI.
func (s *Service) NotifySaved(connID ConnID, uri, trigger string) error {
	ev, err := s.saveEventFor(connID, uri, trigger)
	if err != nil {
		return err
	}
	s.publishSave(ev)
	return nil
}

// PublishSaved publishes an externally constructed save event (used by
// independent file writes in later slices).
func (s *Service) PublishSaved(ev SavedEvent) {
	s.publishSave(ev)
}

func (s *Service) saveEventFor(connID ConnID, uri, trigger string) (SavedEvent, error) {
	_, realPath, err := resolveURI(uri)
	if err != nil {
		return SavedEvent{}, err
	}
	s.mu.Lock()
	defer s.mu.Unlock()
	token, ok := s.byKey[SessionKey{ConnID: connID, RealPath: realPath}]
	if !ok {
		return SavedEvent{}, ErrSessionChanged
	}
	sess := s.sessions[token]
	return SavedEvent{
		AccessPath:  sess.accessPath,
		RealPath:    sess.realPath,
		ContentHash: sess.current.hash,
		Trigger:     trigger,
		Version:     sess.current.version,
	}, nil
}

func (s *Service) publishSave(ev SavedEvent) {
	s.subsMu.Lock()
	defer s.subsMu.Unlock()
	for ch := range s.subs {
		select {
		case ch <- ev:
		default:
		}
	}
}

func resolveURI(uri string) (accessPath, realPath string, err error) {
	u, err := url.Parse(uri)
	if err != nil || u.Scheme != "file" || u.Path == "" {
		return "", "", ErrInvalidURI
	}
	if u.Host != "" && u.Host != "localhost" {
		return "", "", ErrInvalidURI
	}
	accessPath = filepath.Clean(filepath.FromSlash(u.Path))
	if !filepath.IsAbs(accessPath) {
		return "", "", ErrInvalidURI
	}
	realPath = accessPath
	if resolved, err := filepath.EvalSymlinks(accessPath); err == nil {
		realPath = resolved
	} else if !errors.Is(err, os.ErrNotExist) {
		return "", "", err
	}
	return accessPath, realPath, nil
}

// ActiveSession reports whether exactly one active Live session exists for
// realPath. Zero sessions means the file is confirmed closed for this service;
// more than one returns ErrMultiSessionAmbiguous (D128).
func (s *Service) ActiveSession(realPath string) (SessionToken, bool, error) {
	rp, err := resolveFSPath(realPath)
	if err == nil {
		realPath = rp
	}
	s.mu.Lock()
	defer s.mu.Unlock()
	var tokens []SessionToken
	for token, sess := range s.sessions {
		if sess.realPath == realPath {
			tokens = append(tokens, token)
		}
	}
	switch len(tokens) {
	case 0:
		return "", false, nil
	case 1:
		return tokens[0], true, nil
	default:
		return "", true, ErrMultiSessionAmbiguous
	}
}

// ReadSaved reads the current saved file content, caches it by content hash
// (bounded recent cache) and returns the content and SHA-256 hex digest.
func (s *Service) ReadSaved(ctx context.Context, realPath string) ([]byte, string, error) {
	if err := ctx.Err(); err != nil {
		return nil, "", err
	}
	rp, err := resolveFSPath(realPath)
	if err != nil {
		return nil, "", ErrPathError
	}
	content, err := os.ReadFile(rp)
	if err != nil {
		if errors.Is(err, os.ErrNotExist) {
			return nil, "", ErrFileNotFound
		}
		return nil, "", ErrPathError
	}
	cp := make([]byte, len(content))
	copy(cp, content)
	hash := contentHash(cp)
	s.cacheStore(rp, hash, cp)
	return cp, hash, nil
}

// OriginalContent returns content for a specific realPath+hash from, in order:
// matching disk content, the recent saved/snapshot cache, or active Live
// snapshots (D91, D128). It never substitutes another version.
func (s *Service) OriginalContent(realPath, hash string) ([]byte, bool) {
	if hash == "" {
		return nil, false
	}
	rp, err := resolveFSPath(realPath)
	if err == nil {
		realPath = rp
	}
	// 1. Disk content if it matches the requested hash.
	if content, err := os.ReadFile(realPath); err == nil && contentHash(content) == hash {
		cp := make([]byte, len(content))
		copy(cp, content)
		return cp, true
	}
	// 2. Recent saved/snapshot cache.
	if content, ok := s.cacheGet(realPath, hash); ok {
		return content, true
	}
	// 3. Active Live snapshots.
	s.mu.Lock()
	defer s.mu.Unlock()
	for _, sess := range s.sessions {
		if sess.realPath == realPath && sess.current.hash == hash {
			return sess.current.Text(), true
		}
	}
	return nil, false
}

func (s *Service) cacheStore(realPath, hash string, content []byte) {
	if hash == "" || content == nil {
		return
	}
	cp := make([]byte, len(content))
	copy(cp, content)
	s.cacheMu.Lock()
	defer s.cacheMu.Unlock()
	c := s.cache[realPath]
	if c == nil {
		c = &originalCache{entries: make(map[string][]byte)}
		s.cache[realPath] = c
	}
	if _, exists := c.entries[hash]; exists {
		return
	}
	c.entries[hash] = cp
	c.order = append(c.order, hash)
	if len(c.order) > originalCacheLimit {
		old := c.order[0]
		c.order = c.order[1:]
		delete(c.entries, old)
	}
}

func (s *Service) cacheGet(realPath, hash string) ([]byte, bool) {
	s.cacheMu.Lock()
	defer s.cacheMu.Unlock()
	c := s.cache[realPath]
	if c == nil {
		return nil, false
	}
	content, ok := c.entries[hash]
	if !ok {
		return nil, false
	}
	cp := make([]byte, len(content))
	copy(cp, content)
	return cp, true
}

// ReportOpenFiles records the base-buffer file paths reported by an RPC
// client connection (D107, D112–D115). Paths are resolved to real paths when
// possible and treated as protected from independent disk writes until the
// source reports again or disconnects.
func (s *Service) ReportOpenFiles(source string, paths []string) {
	protected := make(map[string]bool, len(paths))
	for _, p := range paths {
		if rp, err := resolveFSPath(p); err == nil {
			protected[rp] = true
		} else {
			protected[filepath.Clean(p)] = true
		}
	}
	s.mu.Lock()
	s.reportedOpen[source] = protected
	s.mu.Unlock()
}

// ClearOpenFiles removes a client's reported open-file protection (D107).
func (s *Service) ClearOpenFiles(source string) {
	s.mu.Lock()
	delete(s.reportedOpen, source)
	s.mu.Unlock()
}

// ReportedOpen reports whether any RPC client currently protects realPath.
func (s *Service) ReportedOpen(realPath string) bool {
	rp, err := resolveFSPath(realPath)
	if err == nil {
		realPath = rp
	} else {
		realPath = filepath.Clean(realPath)
	}
	s.mu.Lock()
	defer s.mu.Unlock()
	for _, set := range s.reportedOpen {
		if set[realPath] {
			return true
		}
	}
	return false
}
