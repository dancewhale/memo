package index

import (
	"context"
	"crypto/sha256"
	"encoding/hex"
	"encoding/json"
	"errors"
	"fmt"
	"os"
	"path/filepath"
	"strconv"
	"strings"
	"sync"
	"time"

	"memo/internal/model"
	"memo/internal/org"
	"memo/internal/storage/raw"
)

// S5 index errors.
var (
	ErrIndexNotReady     = errors.New("index: index is not ready")
	ErrRebuildInProgress = errors.New("index: rebuild already in progress")
	ErrManagerClosed     = errors.New("index: manager closed")
)

const schemaVersion = 1

// SourceKind distinguishes Org files and independent raw records.
type SourceKind string

const (
	SourceOrg    SourceKind = "org"
	SourceRecord SourceKind = "record"
)

// Observation is a source update or confirmed deletion (D86, D129).
type Observation struct {
	Kind    SourceKind `json:"kind"`
	Path    string     `json:"path,omitempty"` // Org real path
	Domain  string     `json:"domain,omitempty"`
	ID      string     `json:"id,omitempty"`
	Version string     `json:"version"` // Org SHA-256 hash; record version decimal
	Delete  bool       `json:"delete,omitempty"`
}

type sourceKey struct {
	kind SourceKind
	key  string
}

func (o Observation) key() sourceKey {
	if o.Kind == SourceOrg {
		return sourceKey{kind: SourceOrg, key: filepath.Clean(o.Path)}
	}
	return sourceKey{kind: SourceRecord, key: o.Domain + "\x00" + o.ID}
}

func (o Observation) token() string {
	change := "u"
	if o.Delete {
		change = "d"
	}
	return o.Version + "|" + change
}

// ManagerOptions configures the S5 index manager.
type ManagerOptions struct {
	IndexDir      string
	Raw           raw.Store
	ReadFile      func(path string) ([]byte, error)
	ParserVersion int
	RetryBase     time.Duration
	RetryMax      time.Duration
}

type generation struct {
	id       string
	store    Store
	dbPath   string
	metaPath string
	refs     int
	retired  bool
}

type retryInfo struct {
	attempts int
	next     time.Time
}

// Manager coordinates observation-driven updates, retries, generation
// switching and query views over the derived index (D129, D78–D83).
type Manager struct {
	opts ManagerOptions

	mu               sync.Mutex
	active           *generation
	building         *generation
	buildingScanDone bool
	gens             map[string]*generation
	desired          map[sourceKey]Observation
	indexed          map[string]map[sourceKey]string
	queue            map[sourceKey]bool
	retries          map[sourceKey]*retryInfo
	recordIssues     map[sourceKey]model.SourceIssue
	domainIssues     map[string]model.SourceIssue
	orgScanIssue     *model.SourceIssue
	closed           bool
	genSeq           uint64

	ctx       context.Context
	cancel    context.CancelFunc
	wake      chan struct{}
	rebuildCh chan struct{}
	wg        sync.WaitGroup
}

type generationMeta struct {
	ParserVersion int `json:"parserVersion"`
	SchemaVersion int `json:"schemaVersion"`
}

// OpenManager opens the index directory and the active generation if valid.
// It starts the background worker; call Close when done.
func OpenManager(ctx context.Context, opts ManagerOptions) (*Manager, error) {
	if opts.IndexDir == "" {
		return nil, errors.New("index: empty index directory")
	}
	if err := os.MkdirAll(opts.IndexDir, 0o700); err != nil {
		return nil, err
	}
	if opts.ReadFile == nil {
		opts.ReadFile = os.ReadFile
	}
	if opts.ParserVersion == 0 {
		opts.ParserVersion = org.ParserVersion
	}
	if opts.RetryBase <= 0 {
		opts.RetryBase = time.Second
	}
	if opts.RetryMax <= 0 {
		opts.RetryMax = 60 * time.Second
	}
	if opts.RetryMax < opts.RetryBase {
		opts.RetryMax = opts.RetryBase
	}
	mctx, cancel := context.WithCancel(context.Background())
	m := &Manager{
		opts:         opts,
		gens:         make(map[string]*generation),
		desired:      make(map[sourceKey]Observation),
		indexed:      make(map[string]map[sourceKey]string),
		queue:        make(map[sourceKey]bool),
		retries:      make(map[sourceKey]*retryInfo),
		recordIssues: make(map[sourceKey]model.SourceIssue),
		domainIssues: make(map[string]model.SourceIssue),
		ctx:          mctx,
		cancel:       cancel,
		wake:         make(chan struct{}),
		rebuildCh:    make(chan struct{}),
	}
	if err := m.loadActiveLocked(ctx); err != nil {
		// Invalid/mismatched active index is treated as no usable index.
		m.active = nil
	}
	m.wg.Add(1)
	go m.workerLoop()
	return m, nil
}

func (m *Manager) loadActiveLocked(ctx context.Context) error {
	data, err := os.ReadFile(filepath.Join(m.opts.IndexDir, "active"))
	if err != nil {
		return err
	}
	id := strings.TrimSpace(string(data))
	if !validGenID(id) {
		return errors.New("index: invalid active pointer")
	}
	metaPath := m.metaPath(id)
	metaBytes, err := os.ReadFile(metaPath)
	if err != nil {
		return err
	}
	var meta generationMeta
	if err := json.Unmarshal(metaBytes, &meta); err != nil {
		return err
	}
	if meta.ParserVersion != m.opts.ParserVersion || meta.SchemaVersion != schemaVersion {
		return errors.New("index: generation metadata mismatch")
	}
	dbPath := m.dbPath(id)
	if _, err := os.Stat(dbPath); err != nil {
		return err
	}
	store, err := NewSQLiteStore(ctx, dbPath)
	if err != nil {
		return err
	}
	gen := &generation{id: id, store: store, dbPath: dbPath, metaPath: metaPath}
	m.gens[id] = gen
	m.active = gen
	m.indexed[id] = make(map[sourceKey]string)
	m.seedIndexedFromStore(ctx, gen)
	return nil
}

func (m *Manager) seedIndexedFromStore(ctx context.Context, gen *generation) {
	files, err := gen.store.Files(ctx)
	if err == nil {
		for _, f := range files {
			if f.Status != model.StatusStale && f.Status != model.StatusError {
				obs := Observation{Kind: SourceOrg, Path: f.RealPath, Version: f.ContentHash}
				m.indexed[gen.id][obs.key()] = obs.token()
			}
		}
	}
	ds, err := gen.store.LoadDataset(ctx)
	if err == nil {
		for _, rec := range ds.Records {
			obs := Observation{Kind: SourceRecord, Domain: rec.Domain, ID: rec.ID, Version: strconv.FormatInt(rec.Version, 10)}
			m.indexed[gen.id][obs.key()] = obs.token()
		}
	}
}

func validGenID(id string) bool {
	if id == "" || strings.ContainsAny(id, "/\\\x00") || strings.Contains(id, "..") {
		return false
	}
	return true
}

func removeSQLiteFiles(path string) {
	if path == "" {
		return
	}
	_ = os.Remove(path)
	_ = os.Remove(path + "-wal")
	_ = os.Remove(path + "-shm")
}

func (m *Manager) dbPath(id string) string {
	return filepath.Join(m.opts.IndexDir, fmt.Sprintf("index-%s.sqlite", id))
}

func (m *Manager) metaPath(id string) string {
	return filepath.Join(m.opts.IndexDir, fmt.Sprintf("index-%s.meta.json", id))
}

func (m *Manager) newGenIDLocked() string {
	m.genSeq++
	return fmt.Sprintf("g%d-%d", time.Now().UnixNano(), m.genSeq)
}

func (m *Manager) writeFileAtomic(path string, data []byte) error {
	dir := filepath.Dir(path)
	tmp, err := os.CreateTemp(dir, ".tmp-*")
	if err != nil {
		return err
	}
	name := tmp.Name()
	if _, err := tmp.Write(data); err != nil {
		tmp.Close()
		os.Remove(name)
		return err
	}
	if err := tmp.Sync(); err != nil {
		tmp.Close()
		os.Remove(name)
		return err
	}
	if err := tmp.Close(); err != nil {
		os.Remove(name)
		return err
	}
	if err := os.Rename(name, path); err != nil {
		os.Remove(name)
		return err
	}
	return nil
}

func (m *Manager) wakeLocked() {
	close(m.wake)
	m.wake = make(chan struct{})
}

func (m *Manager) broadcastRebuildLocked() {
	close(m.rebuildCh)
	m.rebuildCh = make(chan struct{})
}

// Observe records the latest desired version for a source and schedules an
// update (or deletion). A newer observation resets retry backoff (D129).
func normalizeObservation(obs Observation) (Observation, error) {
	if obs.Kind != SourceOrg && obs.Kind != SourceRecord {
		return Observation{}, errors.New("index: invalid observation kind")
	}
	if obs.Kind == SourceOrg {
		if obs.Path == "" {
			return Observation{}, errors.New("index: org observation requires path")
		}
		obs.Path = filepath.Clean(obs.Path)
		if !obs.Delete && obs.Version == "" {
			return Observation{}, errors.New("index: org observation requires version")
		}
	} else {
		if obs.Domain == "" || obs.ID == "" {
			return Observation{}, errors.New("index: record observation requires domain and id")
		}
		if !obs.Delete && obs.Version == "" {
			return Observation{}, errors.New("index: record observation requires version")
		}
	}
	if obs.Delete && obs.Version == "" {
		obs.Version = "deleted"
	}
	return obs, nil
}

func (m *Manager) setDesiredLocked(obs Observation) {
	key := obs.key()
	m.desired[key] = obs
	delete(m.retries, key)
	m.queue[key] = true
	m.wakeLocked()
}

func (m *Manager) Observe(obs Observation) error {
	obs, err := normalizeObservation(obs)
	if err != nil {
		return err
	}
	m.mu.Lock()
	if m.closed {
		m.mu.Unlock()
		return ErrManagerClosed
	}
	m.setDesiredLocked(obs)
	m.mu.Unlock()
	return nil
}

// observeIfChanged submits an observation only when the desired token differs
// from what all live generations have already indexed. Scanners use this to
// avoid reprocessing unchanged sources on every scan.
func (m *Manager) observeIfChanged(obs Observation) error {
	obs, err := normalizeObservation(obs)
	if err != nil {
		return err
	}
	m.mu.Lock()
	if m.closed {
		m.mu.Unlock()
		return ErrManagerClosed
	}
	key := obs.key()
	token := obs.token()
	if existing, ok := m.desired[key]; ok && existing.token() == token &&
		m.active != nil && m.indexed[m.active.id][key] == token &&
		(m.building == nil || m.indexed[m.building.id][key] == token) {
		m.mu.Unlock()
		return nil
	}
	m.setDesiredLocked(obs)
	m.mu.Unlock()
	return nil
}

// SyncOrgPaths reconciles Org sources against a complete file listing from
// the scanner. Missing files are observed for deletion only when complete is
// true; incomplete scans retain old index data and report a coverage issue.
func (m *Manager) SyncOrgPaths(ctx context.Context, paths []string, complete bool) error {
	if err := ctx.Err(); err != nil {
		return err
	}
	seen := make(map[string]bool, len(paths))
	for _, path := range paths {
		clean := filepath.Clean(path)
		seen[clean] = true
		content, err := m.opts.ReadFile(clean)
		if err != nil {
			m.mu.Lock()
			issue := model.SourceIssue{Kind: string(SourceOrg), RealPath: clean, Status: model.StatusError, Reason: err.Error()}
			m.orgScanIssue = &issue
			m.mu.Unlock()
			continue
		}
		if err := m.observeIfChanged(Observation{Kind: SourceOrg, Path: clean, Version: hashContent(content)}); err != nil {
			return err
		}
	}
	var deletes []Observation
	m.mu.Lock()
	if !complete {
		issue := model.SourceIssue{Kind: string(SourceOrg), Status: model.StatusError, Reason: "org scan incomplete"}
		m.orgScanIssue = &issue
	} else {
		m.orgScanIssue = nil
		for key, obs := range m.desired {
			if key.kind == SourceOrg && !obs.Delete && !seen[key.key] {
				deletes = append(deletes, Observation{Kind: SourceOrg, Path: obs.Path, Version: obs.Version, Delete: true})
			}
		}
	}
	m.mu.Unlock()
	for _, obs := range deletes {
		if err := m.observeIfChanged(obs); err != nil {
			return err
		}
	}
	return nil
}

// SyncRawDomain enumerates one raw record domain and reconciles observations.
// Deletions are observed only after a complete successful enumeration (D80).
func (m *Manager) SyncRawDomain(ctx context.Context, domain string) error {
	if err := ctx.Err(); err != nil {
		return err
	}
	if m.opts.Raw == nil {
		return errors.New("index: raw store not configured")
	}
	metas, err := m.opts.Raw.Enumerate(raw.Domain(domain))
	if err != nil {
		m.mu.Lock()
		m.domainIssues[domain] = model.SourceIssue{Kind: string(SourceRecord), Domain: domain, Status: model.StatusError, Reason: err.Error()}
		m.mu.Unlock()
		return err
	}
	m.mu.Lock()
	delete(m.domainIssues, domain)
	m.mu.Unlock()
	seen := make(map[string]bool, len(metas))
	for _, meta := range metas {
		id := string(meta.ID)
		seen[id] = true
		if err := m.observeIfChanged(Observation{Kind: SourceRecord, Domain: domain, ID: id, Version: strconv.FormatInt(int64(meta.Version), 10)}); err != nil {
			return err
		}
	}
	var deletes []Observation
	m.mu.Lock()
	for key, obs := range m.desired {
		if key.kind == SourceRecord && obs.Domain == domain && !obs.Delete && !seen[obs.ID] {
			deletes = append(deletes, Observation{Kind: SourceRecord, Domain: domain, ID: obs.ID, Version: obs.Version, Delete: true})
		}
	}
	m.mu.Unlock()
	for _, obs := range deletes {
		if err := m.observeIfChanged(obs); err != nil {
			return err
		}
	}
	return nil
}

// Rebuild starts a new generation and scans the given sources into it. Old
// generations continue to serve queries until the new generation catches up
// and switches atomically (D82, D83, D129).
func (m *Manager) Rebuild(ctx context.Context, orgPaths []string, rawDomains []string, orgScanComplete bool) error {
	if err := ctx.Err(); err != nil {
		return err
	}
	m.mu.Lock()
	if m.closed {
		m.mu.Unlock()
		return ErrManagerClosed
	}
	if m.building != nil {
		m.mu.Unlock()
		return ErrRebuildInProgress
	}
	genID := m.newGenIDLocked()
	store, err := NewSQLiteStore(ctx, m.dbPath(genID))
	if err != nil {
		m.mu.Unlock()
		return err
	}
	metaBytes, _ := json.Marshal(generationMeta{ParserVersion: m.opts.ParserVersion, SchemaVersion: schemaVersion})
	if err := m.writeFileAtomic(m.metaPath(genID), metaBytes); err != nil {
		store.Close()
		os.Remove(m.dbPath(genID))
		m.mu.Unlock()
		return err
	}
	gen := &generation{id: genID, store: store, dbPath: m.dbPath(genID), metaPath: m.metaPath(genID)}
	m.gens[genID] = gen
	m.building = gen
	m.buildingScanDone = false
	m.indexed[genID] = make(map[sourceKey]string)

	// Seed desired from the old active generation so absent sources become
	// confirmed deletions once a complete scan confirms they are gone.
	if m.active != nil {
		files, _ := m.active.store.Files(ctx)
		for _, f := range files {
			key := (Observation{Kind: SourceOrg, Path: f.RealPath}).key()
			if _, ok := m.desired[key]; !ok {
				obs := Observation{Kind: SourceOrg, Path: f.RealPath, Version: f.ContentHash}
				m.desired[key] = obs
				m.queue[key] = true
			}
		}
		ds, _ := m.active.store.LoadDataset(ctx)
		for _, rec := range ds.Records {
			key := (Observation{Kind: SourceRecord, Domain: rec.Domain, ID: rec.ID}).key()
			if _, ok := m.desired[key]; !ok {
				obs := Observation{Kind: SourceRecord, Domain: rec.Domain, ID: rec.ID, Version: strconv.FormatInt(rec.Version, 10)}
				m.desired[key] = obs
				m.queue[key] = true
			}
		}
		m.wakeLocked()
	}
	m.mu.Unlock()

	var syncErr error
	if err := m.SyncOrgPaths(ctx, orgPaths, orgScanComplete); err != nil {
		syncErr = err
	}
	if syncErr == nil {
		for _, domain := range rawDomains {
			if err := m.SyncRawDomain(ctx, domain); err != nil {
				syncErr = err
				break
			}
		}
	}
	if syncErr != nil {
		m.mu.Lock()
		if m.building == gen {
			m.building = nil
			m.buildingScanDone = false
			delete(m.gens, genID)
			delete(m.indexed, genID)
			// Remove any queued work only targeting this gen (shared queue is
			// harmless; active may still need it).
			gen.store.Close()
			removeSQLiteFiles(gen.dbPath)
			os.Remove(gen.metaPath)
			m.broadcastRebuildLocked()
		}
		m.mu.Unlock()
		return syncErr
	}
	m.mu.Lock()
	if m.building == gen {
		m.buildingScanDone = true
		m.wakeLocked()
		m.attemptSwitchLocked()
	}
	m.mu.Unlock()
	return nil
}

// WaitRebuild waits until no rebuild is in progress.
func (m *Manager) WaitRebuild(ctx context.Context) error {
	for {
		m.mu.Lock()
		if m.building == nil {
			m.mu.Unlock()
			return nil
		}
		ch := m.rebuildCh
		m.mu.Unlock()
		select {
		case <-ch:
		case <-ctx.Done():
			return ctx.Err()
		}
	}
}

func (m *Manager) attemptSwitchLocked() bool {
	if m.building == nil || !m.buildingScanDone {
		return false
	}
	idx := m.indexed[m.building.id]
	for key, obs := range m.desired {
		if idx[key] != obs.token() {
			return false
		}
	}
	if err := m.writeFileAtomic(filepath.Join(m.opts.IndexDir, "active"), []byte(m.building.id+"\n")); err != nil {
		return false
	}
	old := m.active
	m.active = m.building
	m.building = nil
	m.buildingScanDone = false
	if old != nil {
		old.retired = true
		if old.refs == 0 {
			m.retireLocked(old)
		}
	}
	m.broadcastRebuildLocked()
	return true
}

func (m *Manager) retireLocked(gen *generation) {
	if gen == nil {
		return
	}
	if gen.store != nil {
		_ = gen.store.Close()
		gen.store = nil
	}
	delete(m.gens, gen.id)
	delete(m.indexed, gen.id)
	if gen.dbPath != "" {
		removeSQLiteFiles(gen.dbPath)
	}
	if gen.metaPath != "" {
		_ = os.Remove(gen.metaPath)
	}
}

func (m *Manager) workerLoop() {
	defer m.wg.Done()
	for {
		m.mu.Lock()
		if m.closed {
			m.mu.Unlock()
			return
		}
		now := time.Now()
		var due []sourceKey
		var next time.Time
		for key := range m.queue {
			if ri := m.retries[key]; ri != nil && ri.next.After(now) {
				if next.IsZero() || ri.next.Before(next) {
					next = ri.next
				}
				continue
			}
			due = append(due, key)
		}
		wake := m.wake
		ctxDone := m.ctx.Done()
		if len(due) == 0 {
			m.mu.Unlock()
			if next.IsZero() {
				select {
				case <-wake:
				case <-ctxDone:
					return
				}
			} else {
				timer := time.NewTimer(time.Until(next))
				select {
				case <-timer.C:
				case <-wake:
					timer.Stop()
				case <-ctxDone:
					timer.Stop()
					return
				}
			}
			continue
		}
		m.mu.Unlock()
		for _, key := range due {
			if m.ctx.Err() != nil {
				return
			}
			m.processKey(key)
		}
	}
}

type targetGen struct {
	id    string
	store Store
}

func (m *Manager) genLiveLocked(tg targetGen) bool {
	g := m.gens[tg.id]
	return g != nil && !g.retired && g.store == tg.store
}

func (m *Manager) processKey(key sourceKey) {
	m.mu.Lock()
	if m.closed {
		m.mu.Unlock()
		return
	}
	obs, ok := m.desired[key]
	if !ok {
		delete(m.queue, key)
		m.mu.Unlock()
		return
	}
	delete(m.queue, key)
	var targets []targetGen
	if m.active != nil {
		targets = append(targets, targetGen{id: m.active.id, store: m.active.store})
	}
	if m.building != nil {
		targets = append(targets, targetGen{id: m.building.id, store: m.building.store})
	}
	m.mu.Unlock()

	if obs.Kind == SourceOrg {
		m.processOrg(obs, targets)
	} else {
		m.processRecord(obs, targets)
	}
}

func (m *Manager) processOrg(obs Observation, targets []targetGen) {
	key := obs.key()
	if obs.Delete {
		m.commitOrgDelete(obs, targets)
		return
	}
	content, err := m.opts.ReadFile(obs.Path)
	if err != nil {
		m.handleFailure(key, obs, "", err, targets)
		return
	}
	hash := hashContent(content)
	if hash != obs.Version {
		// Source changed since the observation; never commit the stale version.
		_ = m.Observe(Observation{Kind: SourceOrg, Path: obs.Path, Version: hash})
		return
	}
	doc, err := org.Parse(obs.Path, content)
	if err != nil {
		m.handleFailure(key, obs, hash, err, targets)
		return
	}
	data := convertDocument(obs.Path, obs.Path, doc)

	m.mu.Lock()
	defer m.mu.Unlock()
	if m.closed {
		return
	}
	cur, ok := m.desired[key]
	if !ok || cur.token() != obs.token() {
		return
	}
	for _, tg := range targets {
		if !m.genLiveLocked(tg) {
			continue
		}
		if _, err := tg.store.ApplyFile(m.ctx, data); err != nil {
			m.queue[key] = true
			m.scheduleRetryLocked(key, err)
			return
		}
		m.indexed[tg.id][key] = obs.token()
	}
	delete(m.retries, key)
	delete(m.queue, key)
	m.attemptSwitchLocked()
}

func (m *Manager) commitOrgDelete(obs Observation, targets []targetGen) {
	key := obs.key()
	m.mu.Lock()
	defer m.mu.Unlock()
	if m.closed {
		return
	}
	cur, ok := m.desired[key]
	if !ok || cur.token() != obs.token() {
		return
	}
	for _, tg := range targets {
		if !m.genLiveLocked(tg) {
			continue
		}
		if err := tg.store.DeleteFile(m.ctx, obs.Path); err != nil {
			m.queue[key] = true
			m.scheduleRetryLocked(key, err)
			return
		}
		m.indexed[tg.id][key] = obs.token()
	}
	delete(m.retries, key)
	delete(m.queue, key)
	m.attemptSwitchLocked()
}

func (m *Manager) processRecord(obs Observation, targets []targetGen) {
	key := obs.key()
	if obs.Delete {
		m.commitRecordDelete(obs, targets)
		return
	}
	if m.opts.Raw == nil {
		m.handleFailure(key, obs, "", errors.New("raw store not configured"), targets)
		return
	}
	rec, err := m.opts.Raw.Get(raw.Domain(obs.Domain), raw.RecordID(obs.ID))
	if err != nil {
		m.handleFailure(key, obs, "", err, targets)
		return
	}
	verStr := strconv.FormatInt(int64(rec.Version), 10)
	if verStr != obs.Version {
		_ = m.Observe(Observation{Kind: SourceRecord, Domain: obs.Domain, ID: obs.ID, Version: verStr})
		return
	}
	sum := sha256.Sum256(rec.Data)
	modelRec := model.Record{
		Domain:      obs.Domain,
		ID:          obs.ID,
		Version:     int64(rec.Version),
		ContentHash: hex.EncodeToString(sum[:]),
		Data:        rec.Data,
	}

	m.mu.Lock()
	defer m.mu.Unlock()
	if m.closed {
		return
	}
	cur, ok := m.desired[key]
	if !ok || cur.token() != obs.token() {
		return
	}
	for _, tg := range targets {
		if !m.genLiveLocked(tg) {
			continue
		}
		if err := tg.store.ApplyRecord(m.ctx, modelRec); err != nil {
			m.queue[key] = true
			m.scheduleRetryLocked(key, err)
			return
		}
		m.indexed[tg.id][key] = obs.token()
	}
	delete(m.retries, key)
	delete(m.recordIssues, key)
	delete(m.queue, key)
	m.attemptSwitchLocked()
}

func (m *Manager) commitRecordDelete(obs Observation, targets []targetGen) {
	key := obs.key()
	m.mu.Lock()
	defer m.mu.Unlock()
	if m.closed {
		return
	}
	cur, ok := m.desired[key]
	if !ok || cur.token() != obs.token() {
		return
	}
	for _, tg := range targets {
		if !m.genLiveLocked(tg) {
			continue
		}
		if err := tg.store.DeleteRecord(m.ctx, obs.Domain, obs.ID); err != nil {
			m.queue[key] = true
			m.scheduleRetryLocked(key, err)
			return
		}
		m.indexed[tg.id][key] = obs.token()
	}
	delete(m.retries, key)
	delete(m.recordIssues, key)
	delete(m.queue, key)
	m.attemptSwitchLocked()
}

func (m *Manager) handleFailure(key sourceKey, obs Observation, hash string, cause error, targets []targetGen) {
	m.mu.Lock()
	defer m.mu.Unlock()
	if m.closed {
		return
	}
	if cur, ok := m.desired[key]; !ok || cur.token() != obs.token() {
		return
	}
	if obs.Kind == SourceOrg {
		for _, tg := range targets {
			if !m.genLiveLocked(tg) {
				continue
			}
			_ = tg.store.MarkStale(m.ctx, obs.Path, obs.Path, hash, cause.Error())
		}
	} else {
		m.recordIssues[key] = model.SourceIssue{
			Kind:     string(SourceRecord),
			Domain:   obs.Domain,
			RecordID: obs.ID,
			Status:   model.StatusError,
			Reason:   cause.Error(),
		}
	}
	m.queue[key] = true
	m.scheduleRetryLocked(key, cause)
}

func (m *Manager) scheduleRetryLocked(key sourceKey, _ error) {
	ri := m.retries[key]
	if ri == nil {
		ri = &retryInfo{}
	}
	delay := m.opts.RetryBase
	for i := 0; i < ri.attempts; i++ {
		delay *= 2
		if delay >= m.opts.RetryMax {
			delay = m.opts.RetryMax
			break
		}
	}
	if delay > m.opts.RetryMax {
		delay = m.opts.RetryMax
	}
	ri.attempts++
	ri.next = time.Now().Add(delay)
	m.retries[key] = ri
}

func hashContent(b []byte) string {
	sum := sha256.Sum256(b)
	return hex.EncodeToString(sum[:])
}

// View holds a reference to a generation so in-flight queries keep reading it
// even if a rebuild switches the active generation.
type View struct {
	m        *Manager
	gen      *generation
	released bool
}

// Acquire returns a query view of the active generation.
func (m *Manager) Acquire() (*View, error) {
	m.mu.Lock()
	defer m.mu.Unlock()
	if m.closed {
		return nil, ErrManagerClosed
	}
	if m.active == nil {
		return nil, ErrIndexNotReady
	}
	m.active.refs++
	return &View{m: m, gen: m.active}, nil
}

// Dataset loads the dataset from the view's generation.
func (v *View) Dataset(ctx context.Context) (*model.Dataset, error) {
	return v.gen.store.LoadDataset(ctx)
}

// Coverage computes coverage for the view's generation.
func (v *View) Coverage(ctx context.Context, scope []string) (model.Coverage, error) {
	return v.m.coverageFor(ctx, v.gen, scope)
}

// Release drops the view reference; retired generations are closed and their
// files removed after the last reader releases.
func (v *View) Release() {
	if v == nil || v.released {
		return
	}
	v.released = true
	m := v.m
	m.mu.Lock()
	defer m.mu.Unlock()
	v.gen.refs--
	if v.gen.retired && v.gen.refs == 0 {
		m.retireLocked(v.gen)
	}
}

// Dataset is a convenience query over the active generation.
func (m *Manager) Dataset(ctx context.Context) (*model.Dataset, error) {
	v, err := m.Acquire()
	if err != nil {
		return nil, err
	}
	defer v.Release()
	return v.Dataset(ctx)
}

// Coverage summarizes index freshness including rebuilding state and pending
// source updates.
func (m *Manager) Coverage(ctx context.Context, scope []string) (model.Coverage, error) {
	m.mu.Lock()
	if m.closed {
		m.mu.Unlock()
		return model.Coverage{}, ErrManagerClosed
	}
	if m.active == nil {
		rebuilding := m.building != nil
		m.mu.Unlock()
		return model.Coverage{State: model.CoverageNotReady, Rebuilding: rebuilding}, nil
	}
	m.active.refs++
	gen := m.active
	m.mu.Unlock()
	defer func() {
		m.mu.Lock()
		gen.refs--
		if gen.retired && gen.refs == 0 {
			m.retireLocked(gen)
		}
		m.mu.Unlock()
	}()
	return m.coverageFor(ctx, gen, scope)
}

func (m *Manager) coverageFor(ctx context.Context, gen *generation, scope []string) (model.Coverage, error) {
	m.mu.Lock()
	rebuilding := m.building != nil
	issues := make(map[string]model.SourceIssue)
	for _, issue := range m.recordIssues {
		issues[issueKey(issue)] = issue
	}
	for _, issue := range m.domainIssues {
		issues["domain:"+issue.Domain] = issue
	}
	if m.orgScanIssue != nil {
		issues["scan:org"] = *m.orgScanIssue
	}
	idx := m.indexed[gen.id]
	desired := make(map[sourceKey]Observation, len(m.desired))
	for k, v := range m.desired {
		desired[k] = v
	}
	activeID := m.active != nil && m.active.id == gen.id
	m.mu.Unlock()

	// Pending desired updates vs what this generation has indexed.
	for key, obs := range desired {
		if idx == nil || idx[key] == obs.token() {
			continue
		}
		if obs.Kind == SourceOrg {
			issues["org:"+key.key] = model.SourceIssue{
				Kind: string(SourceOrg), RealPath: key.key, Status: model.StatusStale, Reason: "index is not current",
			}
		} else {
			issues["record:"+key.key] = model.SourceIssue{
				Kind: string(SourceRecord), Domain: obs.Domain, RecordID: obs.ID, Status: model.StatusStale, Reason: "index is not current",
			}
		}
	}
	_ = activeID

	// Stale/error file records stored in this generation.
	if scope == nil || len(scope) == 0 {
		files, err := gen.store.Files(ctx)
		if err != nil {
			return model.Coverage{}, err
		}
		for _, f := range files {
			if f.Status != model.StatusIndexed && f.RealPath != "" {
				reason := f.StaleReason
				if reason == "" {
					reason = "index is not current"
				}
				issues["org:"+filepath.Clean(f.RealPath)] = model.SourceIssue{
					Kind: string(SourceOrg), RealPath: f.RealPath, Status: f.Status, Reason: reason,
				}
			}
		}
		cov := model.Coverage{IncompleteSources: sortedIssues(issues)}
		switch {
		case rebuilding:
			cov.State = model.CoverageRebuilding
			cov.Rebuilding = true
		case len(cov.IncompleteSources) > 0:
			cov.State = model.CoveragePartial
		default:
			cov.State = model.CoverageComplete
		}
		return cov, nil
	}

	// Scoped coverage only reports issues inside the requested scope.
	scopeIssues := make(map[string]model.SourceIssue)
	for _, s := range scope {
		if strings.HasPrefix(s, "record:") {
			rest := strings.TrimPrefix(s, "record:")
			parts := strings.SplitN(rest, "/", 2)
			if len(parts) != 2 {
				scopeIssues["scope:"+s] = model.SourceIssue{Kind: string(SourceRecord), Status: model.StatusError, Reason: "invalid record scope"}
				continue
			}
			key := (Observation{Kind: SourceRecord, Domain: parts[0], ID: parts[1]}).key()
			if obs, ok := desired[key]; ok {
				if idx == nil || idx[key] != obs.token() {
					scopeIssues["record:"+key.key] = model.SourceIssue{Kind: string(SourceRecord), Domain: parts[0], RecordID: parts[1], Status: model.StatusStale, Reason: "index is not current"}
				}
			} else if rec, ok, err := gen.store.GetRecord(ctx, parts[0], parts[1]); err != nil {
				return model.Coverage{}, err
			} else if !ok {
				scopeIssues["scope:"+s] = model.SourceIssue{Kind: string(SourceRecord), Domain: parts[0], RecordID: parts[1], Status: model.StatusError, Reason: "not indexed"}
			} else {
				_ = rec
			}
			continue
		}
		clean := filepath.Clean(s)
		f, ok, err := gen.store.GetFile(ctx, clean)
		if err != nil {
			return model.Coverage{}, err
		}
		if !ok {
			scopeIssues["scope:"+clean] = model.SourceIssue{Kind: string(SourceOrg), RealPath: clean, Status: model.StatusError, Reason: "not indexed"}
			continue
		}
		if f.Status != model.StatusIndexed {
			reason := f.StaleReason
			if reason == "" {
				reason = "index is not current"
			}
			scopeIssues["org:"+clean] = model.SourceIssue{Kind: string(SourceOrg), RealPath: clean, Status: f.Status, Reason: reason}
			continue
		}
		obs, ok := desired[(Observation{Kind: SourceOrg, Path: clean}).key()]
		if ok && (idx == nil || idx[(Observation{Kind: SourceOrg, Path: clean}).key()] != obs.token()) {
			scopeIssues["org:"+clean] = model.SourceIssue{Kind: string(SourceOrg), RealPath: clean, Status: model.StatusStale, Reason: "index is not current"}
		}
	}
	cov := model.Coverage{IncompleteSources: sortedIssues(scopeIssues)}
	switch {
	case rebuilding:
		cov.State = model.CoverageRebuilding
		cov.Rebuilding = true
	case len(cov.IncompleteSources) > 0:
		cov.State = model.CoveragePartial
	default:
		cov.State = model.CoverageComplete
	}
	return cov, nil
}

func issueKey(issue model.SourceIssue) string {
	if issue.Kind == string(SourceRecord) {
		return "record:" + issue.Domain + "\x00" + issue.RecordID
	}
	return "org:" + issue.RealPath
}

func sortedIssues(m map[string]model.SourceIssue) []model.SourceIssue {
	if len(m) == 0 {
		return nil
	}
	keys := make([]string, 0, len(m))
	for k := range m {
		keys = append(keys, k)
	}
	// deterministic order without importing sort in hot path? use sort.
	sortStrings(keys)
	out := make([]model.SourceIssue, 0, len(keys))
	for _, k := range keys {
		out = append(out, m[k])
	}
	return out
}

func sortStrings(s []string) {
	for i := 1; i < len(s); i++ {
		for j := i; j > 0 && s[j] < s[j-1]; j-- {
			s[j], s[j-1] = s[j-1], s[j]
		}
	}
}

// Close stops the worker and closes all generation stores.
func (m *Manager) Close() error {
	m.mu.Lock()
	if m.closed {
		m.mu.Unlock()
		return nil
	}
	m.closed = true
	m.cancel()
	m.wakeLocked()
	m.broadcastRebuildLocked()
	m.mu.Unlock()
	m.wg.Wait()
	m.mu.Lock()
	defer m.mu.Unlock()
	for id, gen := range m.gens {
		if gen.store != nil {
			_ = gen.store.Close()
			gen.store = nil
		}
		if gen.retired {
			removeSQLiteFiles(gen.dbPath)
			_ = os.Remove(gen.metaPath)
		}
		delete(m.gens, id)
	}
	return nil
}
