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
}

type session struct {
	token          SessionToken
	key            SessionKey
	accessPath     string
	realPath       string
	current        *Snapshot
	restorePending bool
	waitCh         chan struct{}
}

// NewService creates an empty document service.
func NewService() *Service {
	return &Service{
		sessions: make(map[SessionToken]*session),
		byKey:    make(map[SessionKey]SessionToken),
		subs:     make(map[chan SavedEvent]struct{}),
		tokenGen: randomToken,
	}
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
	token := s.nextTokenLocked()
	snap := newSnapshot(token, accessPath, realPath, version, []byte(text), false)
	sess := &session{
		token:      token,
		key:        key,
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
	newText, full, err := applyContentChanges(sess.current.bytes(), changes)
	if err != nil {
		return err
	}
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
		}
	}
	for _, token := range tokens {
		s.invalidateLocked(token)
	}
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
