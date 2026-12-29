package index_test

import (
	"context"
	"crypto/sha256"
	"encoding/hex"
	"errors"
	"os"
	"path/filepath"
	"reflect"
	"strings"
	"sync"
	"testing"
	"time"

	"memo/internal/domain/task"
	"memo/internal/domain/timeline"
	"memo/internal/index"
	"memo/internal/model"
	"memo/internal/storage/raw"
)

func hashBytes(b []byte) string {
	sum := sha256.Sum256(b)
	return hex.EncodeToString(sum[:])
}

func waitFor(t *testing.T, timeout time.Duration, desc string, cond func() bool) {
	t.Helper()
	deadline := time.Now().Add(timeout)
	for time.Now().Before(deadline) {
		if cond() {
			return
		}
		time.Sleep(10 * time.Millisecond)
	}
	t.Fatalf("timeout waiting for %s", desc)
}

func openTestManager(t *testing.T, indexDir string, rawStore raw.Store, readFile func(string) ([]byte, error)) *index.Manager {
	t.Helper()
	m, err := index.OpenManager(context.Background(), index.ManagerOptions{
		IndexDir:  indexDir,
		Raw:       rawStore,
		ReadFile:  readFile,
		RetryBase: 10 * time.Millisecond,
		RetryMax:  40 * time.Millisecond,
	})
	if err != nil {
		t.Fatal(err)
	}
	t.Cleanup(func() { _ = m.Close() })
	return m
}

const orgV1 = `* 项目一
:PROPERTIES:
:ID: proj-1
:KIND: project
:END:
** DOING 搜索服务
:PROPERTIES:
:ID: task-1
:KIND: task
:END:
:LOGBOOK:
- State "DONE" from "DOING" [2026-12-20 Sun 16:30]
:END:
** 实验日志
:PROPERTIES:
:ID: log-1
:KIND: worklog
:TARGET_ID: task-1
:OCCURRED: <2026-12-20 Sun>
:END:
正文
`

func TestManagerRebuildStorageIsolationAndRestore(t *testing.T) {
	ctx := context.Background()
	base := t.TempDir()
	dataDir := filepath.Join(base, "data")
	indexDir := filepath.Join(base, "index")
	rawStore, err := raw.OpenFileStore(dataDir)
	if err != nil {
		t.Fatal(err)
	}
	// Raw session record + immutable material blob live under dataDir.
	blobData := []byte("实验材料快照")
	blobHash, err := rawStore.PutBlob(blobData)
	if err != nil {
		t.Fatal(err)
	}
	sessionData := []byte(`{"role":"user","text":"如何改进检索？"}` + "\n" + `{"role":"assistant","text":"先验证双字索引"}` + "\n")
	v, err := rawStore.Put("sessions", "sess-1", nil, sessionData)
	if err != nil || v != 1 {
		t.Fatalf("raw put = %d err=%v", v, err)
	}
	orgPath := filepath.Join(base, "notes", "work.org")
	if err := os.MkdirAll(filepath.Dir(orgPath), 0o700); err != nil {
		t.Fatal(err)
	}
	if err := os.WriteFile(orgPath, []byte(orgV1), 0o600); err != nil {
		t.Fatal(err)
	}

	m := openTestManager(t, indexDir, rawStore, nil)
	// Before any generation exists, queries report not ready.
	if _, err := m.Dataset(ctx); !errors.Is(err, index.ErrIndexNotReady) {
		t.Fatalf("dataset before rebuild err = %v", err)
	}
	cov, err := m.Coverage(ctx, nil)
	if err != nil || cov.State != model.CoverageNotReady || cov.Rebuilding {
		t.Fatalf("coverage before rebuild = %+v err=%v", cov, err)
	}
	if err := m.Rebuild(ctx, []string{orgPath}, []string{"sessions"}, true); err != nil {
		t.Fatal(err)
	}
	if err := m.WaitRebuild(ctx); err != nil {
		t.Fatal(err)
	}
	cov, _ = m.Coverage(ctx, nil)
	if cov.State != model.CoverageComplete || cov.Rebuilding {
		t.Fatalf("coverage after rebuild = %+v", cov)
	}
	ds1, err := m.Dataset(ctx)
	if err != nil {
		t.Fatal(err)
	}
	if len(ds1.Files) != 1 || len(ds1.Nodes) < 3 || len(ds1.Records) != 1 {
		t.Fatalf("dataset counts: files=%d nodes=%d records=%d", len(ds1.Files), len(ds1.Nodes), len(ds1.Records))
	}
	if ds1.Records[0].Domain != "sessions" || ds1.Records[0].ID != "sess-1" || ds1.Records[0].Version != 1 || string(ds1.Records[0].Data) != string(sessionData) {
		t.Fatalf("record = %+v", ds1.Records[0])
	}
	// Structured queries over the rebuilt index.
	tix := task.Build(ds1)
	if len(tix.Tasks) != 1 || tix.Tasks[0].Node.OrgID != "task-1" {
		t.Fatalf("tasks = %+v", tix.Tasks)
	}
	tl := timeline.Build(ds1, tix)
	if len(tl.Worklogs) != 1 || len(tl.Completions) != 1 {
		t.Fatalf("timeline: worklogs=%d completions=%d", len(tl.Worklogs), len(tl.Completions))
	}
	// Active pointer and generation files live in indexDir, separate from dataDir.
	if _, err := os.Stat(filepath.Join(indexDir, "active")); err != nil {
		t.Fatal(err)
	}
	// Blob and raw record are independent of index.
	if got, err := rawStore.GetBlob(blobHash); err != nil || string(got) != string(blobData) {
		t.Fatalf("blob = %q err=%v", got, err)
	}

	// Simulate clearing the derived index directory and rebuilding from raw + Org.
	if err := m.Close(); err != nil {
		t.Fatal(err)
	}
	entries, _ := os.ReadDir(indexDir)
	for _, e := range entries {
		_ = os.RemoveAll(filepath.Join(indexDir, e.Name()))
	}
	m2 := openTestManager(t, indexDir, rawStore, nil)
	cov, _ = m2.Coverage(ctx, nil)
	if cov.State != model.CoverageNotReady {
		t.Fatalf("after index clear coverage = %+v", cov)
	}
	if err := m2.Rebuild(ctx, []string{orgPath}, []string{"sessions"}, true); err != nil {
		t.Fatal(err)
	}
	if err := m2.WaitRebuild(ctx); err != nil {
		t.Fatal(err)
	}
	ds2, err := m2.Dataset(ctx)
	if err != nil {
		t.Fatal(err)
	}
	if !reflect.DeepEqual(normalize(ds1), normalize(ds2)) {
		t.Fatalf("rebuilt index differs after clearing:\n%+v\n%+v", normalize(ds1), normalize(ds2))
	}
	// Raw data and Org file bytes unchanged by rebuild.
	if got, _ := os.ReadFile(orgPath); string(got) != orgV1 {
		t.Fatal("Org source modified by rebuild")
	}
	if rec, err := rawStore.Get("sessions", "sess-1"); err != nil || rec.Version != 1 || string(rec.Data) != string(sessionData) {
		t.Fatalf("raw record changed by rebuild: %+v err=%v", rec, err)
	}
}

func TestManagerObserveRetryStaleAndReconcile(t *testing.T) {
	ctx := context.Background()
	base := t.TempDir()
	dataDir := filepath.Join(base, "data")
	indexDir := filepath.Join(base, "index")
	rawStore, err := raw.OpenFileStore(dataDir)
	if err != nil {
		t.Fatal(err)
	}
	orgPath := filepath.Join(base, "work.org")
	if err := os.WriteFile(orgPath, []byte(orgV1), 0o600); err != nil {
		t.Fatal(err)
	}
	var mu sync.Mutex
	readCalls := 0
	failOnCall := 0
	readFile := func(path string) ([]byte, error) {
		mu.Lock()
		readCalls++
		call := readCalls
		fail := failOnCall
		mu.Unlock()
		if fail > 0 && call == fail {
			return nil, errors.New("simulated read error")
		}
		return os.ReadFile(path)
	}
	m := openTestManager(t, indexDir, rawStore, readFile)
	if err := m.Rebuild(ctx, []string{orgPath}, []string{"sessions"}, true); err != nil {
		t.Fatal(err)
	}
	if err := m.WaitRebuild(ctx); err != nil {
		t.Fatal(err)
	}

	// Update raw record and reconcile the domain.
	_, err = rawStore.Put("sessions", "s1", nil, []byte(`{"n":1}`))
	if err != nil {
		t.Fatal(err)
	}
	if err := m.SyncRawDomain(ctx, "sessions"); err != nil {
		t.Fatal(err)
	}
	waitFor(t, time.Second, "record indexed", func() bool {
		ds, err := m.Dataset(ctx)
		return err == nil && len(ds.Records) == 1 && string(ds.Records[0].Data) == `{"n":1}`
	})
	// Updating the record to version 2 and syncing updates the index.
	exp := raw.Version(1)
	if _, err := rawStore.Put("sessions", "s1", &exp, []byte(`{"n":2}`)); err != nil {
		t.Fatal(err)
	}
	if err := m.SyncRawDomain(ctx, "sessions"); err != nil {
		t.Fatal(err)
	}
	waitFor(t, time.Second, "record v2 indexed", func() bool {
		ds, _ := m.Dataset(ctx)
		return len(ds.Records) == 1 && ds.Records[0].Version == 2 && string(ds.Records[0].Data) == `{"n":2}`
	})
	// Removing a raw record file and reconciling deletes its index entry.
	if err := os.Remove(filepath.Join(dataDir, "records", "sessions", "s1.json")); err != nil {
		t.Fatal(err)
	}
	if err := m.SyncRawDomain(ctx, "sessions"); err != nil {
		t.Fatal(err)
	}
	waitFor(t, time.Second, "record removed", func() bool {
		ds, _ := m.Dataset(ctx)
		return len(ds.Records) == 0
	})
	// Corrupt raw record: enumeration fails, old index retained, coverage reports issue.
	badPath := filepath.Join(dataDir, "records", "sessions", "bad.json")
	if err := os.WriteFile(badPath, []byte("{broken"), 0o600); err != nil {
		t.Fatal(err)
	}
	if err := m.SyncRawDomain(ctx, "sessions"); err == nil {
		t.Fatal("expected enumerate failure")
	}
	cov, _ := m.Coverage(ctx, nil)
	if cov.State != model.CoveragePartial {
		t.Fatalf("coverage after raw enum failure = %+v", cov)
	}
	_ = os.Remove(badPath)
	if err := m.SyncRawDomain(ctx, "sessions"); err != nil {
		t.Fatal(err)
	}
	cov, _ = m.Coverage(ctx, nil)
	if cov.State != model.CoverageComplete {
		t.Fatalf("coverage after recovery = %+v", cov)
	}

	// Parse failure retains the last successful Org index and reports stale.
	invalid := []byte{0xff, 0xfe}
	if err := os.WriteFile(orgPath, invalid, 0o600); err != nil {
		t.Fatal(err)
	}
	if err := m.SyncOrgPaths(ctx, []string{orgPath}, true); err != nil {
		t.Fatal(err)
	}
	waitFor(t, time.Second, "org stale", func() bool {
		ds, _ := m.Dataset(ctx)
		if len(ds.Nodes) < 3 {
			return false
		}
		cov, _ := m.Coverage(ctx, nil)
		return cov.State == model.CoveragePartial
	})
	ds, _ := m.Dataset(ctx)
	if len(ds.Nodes) < 3 {
		t.Fatal("stale parse lost previous successful index")
	}
	// Fix the file and sync: indexed becomes current again.
	v2 := strings.Replace(orgV1, "DOING 搜索服务", "DONE 搜索服务", 1)
	if err := os.WriteFile(orgPath, []byte(v2), 0o600); err != nil {
		t.Fatal(err)
	}
	if err := m.SyncOrgPaths(ctx, []string{orgPath}, true); err != nil {
		t.Fatal(err)
	}
	waitFor(t, time.Second, "org recovered", func() bool {
		ds, _ := m.Dataset(ctx)
		if len(ds.Nodes) < 2 {
			return false
		}
		for _, n := range ds.Nodes {
			if n.OrgID == "task-1" && n.TodoKeyword == "DONE" {
				cov, _ := m.Coverage(ctx, nil)
				return cov.State == model.CoverageComplete
			}
		}
		return false
	})

	// Background retry after a transient read failure without a new observation.
	mu.Lock()
	readCalls = 0
	failOnCall = 2 // call 1 from Sync, call 2 from worker fails once
	mu.Unlock()
	v3 := strings.Replace(v2, "正文", "新正文", 1)
	if err := os.WriteFile(orgPath, []byte(v3), 0o600); err != nil {
		t.Fatal(err)
	}
	if err := m.SyncOrgPaths(ctx, []string{orgPath}, true); err != nil {
		t.Fatal(err)
	}
	waitFor(t, 2*time.Second, "retry success", func() bool {
		ds, _ := m.Dataset(ctx)
		if len(ds.Files) != 1 || ds.Files[0].Status != model.StatusIndexed {
			return false
		}
		content, _ := os.ReadFile(orgPath)
		return ds.Files[0].ContentHash == hashBytes(content)
	})

	// Observation with an outdated hash must not commit stale content.
	oldHash := hashBytes([]byte(orgV1))
	if err := m.Observe(index.Observation{Kind: index.SourceOrg, Path: orgPath, Version: oldHash}); err != nil {
		t.Fatal(err)
	}
	waitFor(t, time.Second, "re-observed latest version", func() bool {
		ds, _ := m.Dataset(ctx)
		if len(ds.Files) != 1 {
			return false
		}
		content, _ := os.ReadFile(orgPath)
		return ds.Files[0].ContentHash == hashBytes(content)
	})
}

type blockingRaw struct {
	*raw.FileStore
	mu      sync.Mutex
	block   bool
	entered chan struct{}
	release chan struct{}
}

func (b *blockingRaw) Get(domain raw.Domain, id raw.RecordID) (raw.Record, error) {
	b.mu.Lock()
	block := b.block
	entered := b.entered
	release := b.release
	b.mu.Unlock()
	if block {
		select {
		case entered <- struct{}{}:
		default:
		}
		<-release
	}
	return b.FileStore.Get(domain, id)
}

func TestManagerRebuildOldServesInFlightAndSwitchCleanup(t *testing.T) {
	ctx := context.Background()
	base := t.TempDir()
	dataDir := filepath.Join(base, "data")
	indexDir := filepath.Join(base, "index")
	fs, err := raw.OpenFileStore(dataDir)
	if err != nil {
		t.Fatal(err)
	}
	if _, err := fs.Put("sessions", "s1", nil, []byte("v1")); err != nil {
		t.Fatal(err)
	}
	blocking := &blockingRaw{FileStore: fs, entered: make(chan struct{}, 1), release: make(chan struct{})}
	var releaseOnce sync.Once
	releaseBlocking := func() { releaseOnce.Do(func() { close(blocking.release) }) }
	defer releaseBlocking()
	orgPath := filepath.Join(base, "work.org")
	if err := os.WriteFile(orgPath, []byte(orgV1), 0o600); err != nil {
		t.Fatal(err)
	}
	m := openTestManager(t, indexDir, blocking, nil)
	if err := m.Rebuild(ctx, []string{orgPath}, []string{"sessions"}, true); err != nil {
		t.Fatal(err)
	}
	if err := m.WaitRebuild(ctx); err != nil {
		t.Fatal(err)
	}
	gen1Files, _ := filepath.Glob(filepath.Join(indexDir, "index-*.sqlite"))
	if len(gen1Files) != 1 {
		t.Fatalf("gen1 files = %v", gen1Files)
	}
	// Acquire a reader on generation 1 and keep it during rebuild/switch.
	oldView, err := m.Acquire()
	if err != nil {
		t.Fatal(err)
	}
	oldDS, _ := oldView.Dataset(ctx)
	if len(oldDS.Files) != 1 || oldDS.Files[0].ContentHash != hashBytes([]byte(orgV1)) {
		t.Fatalf("old dataset wrong: %+v", oldDS.Files)
	}

	// Block the worker on raw Get so the building generation cannot finish yet.
	blocking.mu.Lock()
	blocking.block = true
	blocking.mu.Unlock()
	// Update org content and start a rebuild; old generation must keep serving.
	v2 := strings.Replace(orgV1, "正文", "V2正文", 1)
	if err := os.WriteFile(orgPath, []byte(v2), 0o600); err != nil {
		t.Fatal(err)
	}
	if err := m.Rebuild(ctx, []string{orgPath}, []string{"sessions"}, true); err != nil {
		t.Fatal(err)
	}
	select {
	case <-blocking.entered:
	case <-time.After(time.Second):
		t.Fatal("worker did not block on raw Get")
	}
	cov, _ := m.Coverage(ctx, nil)
	if cov.State != model.CoverageRebuilding || !cov.Rebuilding {
		t.Fatalf("coverage during rebuild = %+v", cov)
	}
	// Old generation continues to serve while rebuilding (it may or may not
	// already have processed the V2 observation depending on queue order, but
	// it must not show the later V3 change before it is observed).
	dsDuring, err := m.Dataset(ctx)
	if err != nil || len(dsDuring.Files) != 1 {
		t.Fatalf("old active did not serve during rebuild: %+v err=%v", dsDuring, err)
	}
	hashDuring := dsDuring.Files[0].ContentHash
	if hashDuring != hashBytes([]byte(orgV1)) && hashDuring != hashBytes([]byte(v2)) {
		t.Fatalf("old active served unexpected content during rebuild: %+v", dsDuring.Files)
	}
	// A change during rebuild must be caught up before switching.
	v3 := strings.Replace(orgV1, "正文", "V3正文", 1)
	if err := os.WriteFile(orgPath, []byte(v3), 0o600); err != nil {
		t.Fatal(err)
	}
	if err := m.SyncOrgPaths(ctx, []string{orgPath}, true); err != nil {
		t.Fatal(err)
	}
	// Release the blocked worker; rebuild should finish on V3.
	releaseBlocking()
	if err := m.WaitRebuild(ctx); err != nil {
		t.Fatal(err)
	}
	dsAfter, err := m.Dataset(ctx)
	if err != nil || len(dsAfter.Files) != 1 || dsAfter.Files[0].ContentHash != hashBytes([]byte(v3)) {
		t.Fatalf("switched dataset = %+v err=%v", dsAfter, err)
	}
	cov, _ = m.Coverage(ctx, nil)
	if cov.State != model.CoverageComplete || cov.Rebuilding {
		t.Fatalf("coverage after switch = %+v", cov)
	}
	// Old view still reads generation 1 after the switch; both generations'
	// files exist until the old view is released.
	oldStill, err := oldView.Dataset(ctx)
	if err != nil || len(oldStill.Files) != 1 || oldStill.Files[0].ContentHash != hashBytes([]byte(v3)) {
		t.Fatalf("old view dataset = %+v err=%v", oldStill, err)
	}
	filesDuring, _ := filepath.Glob(filepath.Join(indexDir, "index-*.sqlite"))
	if len(filesDuring) != 2 {
		t.Fatalf("expected 2 generation files while old view held: %v", filesDuring)
	}
	oldView.Release()
	filesAfter, _ := filepath.Glob(filepath.Join(indexDir, "index-*.sqlite"))
	if len(filesAfter) != 1 {
		t.Fatalf("old generation not removed after release: %v", filesAfter)
	}
}

func TestManagerRebuildFailureKeepsOldIndexAndVersionMismatch(t *testing.T) {
	ctx := context.Background()
	base := t.TempDir()
	dataDir := filepath.Join(base, "data")
	indexDir := filepath.Join(base, "index")
	fs, err := raw.OpenFileStore(dataDir)
	if err != nil {
		t.Fatal(err)
	}
	if _, err := fs.Put("sessions", "s1", nil, []byte("v1")); err != nil {
		t.Fatal(err)
	}
	orgPath := filepath.Join(base, "work.org")
	if err := os.WriteFile(orgPath, []byte(orgV1), 0o600); err != nil {
		t.Fatal(err)
	}
	m := openTestManager(t, indexDir, fs, nil)
	if err := m.Rebuild(ctx, []string{orgPath}, []string{"sessions"}, true); err != nil {
		t.Fatal(err)
	}
	if err := m.WaitRebuild(ctx); err != nil {
		t.Fatal(err)
	}
	// Corrupt raw record makes rebuild scan fail; old index remains active.
	bad := filepath.Join(dataDir, "records", "sessions", "bad.json")
	if err := os.WriteFile(bad, []byte("{oops"), 0o600); err != nil {
		t.Fatal(err)
	}
	if err := m.Rebuild(ctx, []string{orgPath}, []string{"sessions"}, true); err == nil {
		t.Fatal("expected rebuild sync failure")
	}
	// Coverage is no longer rebuilding and old generation still serves.
	cov, _ := m.Coverage(ctx, nil)
	if cov.Rebuilding || cov.State == model.CoverageNotReady {
		t.Fatalf("coverage after failed rebuild = %+v", cov)
	}
	ds, err := m.Dataset(ctx)
	if err != nil || len(ds.Files) != 1 || len(ds.Records) != 1 {
		t.Fatalf("old index missing after failed rebuild: %+v err=%v", ds, err)
	}
	_ = os.Remove(bad)
	if err := m.Rebuild(ctx, []string{orgPath}, []string{"sessions"}, true); err != nil {
		t.Fatal(err)
	}
	if err := m.WaitRebuild(ctx); err != nil {
		t.Fatal(err)
	}

	// Reopen manager loads active generation; parser version mismatch marks not-ready.
	if err := m.Close(); err != nil {
		t.Fatal(err)
	}
	m2 := openTestManager(t, indexDir, fs, nil)
	ds2, err := m2.Dataset(ctx)
	if err != nil || len(ds2.Files) != 1 {
		t.Fatalf("reopened manager dataset = %+v err=%v", ds2, err)
	}
	if err := m2.Close(); err != nil {
		t.Fatal(err)
	}
	m3, err := index.OpenManager(ctx, index.ManagerOptions{IndexDir: indexDir, ParserVersion: 999})
	if err != nil {
		t.Fatal(err)
	}
	defer m3.Close()
	if _, err := m3.Dataset(ctx); !errors.Is(err, index.ErrIndexNotReady) {
		t.Fatalf("parser version mismatch should not load active: %v", err)
	}
}

func TestManagerCoverageScopeAndPendingUpdate(t *testing.T) {
	ctx := context.Background()
	base := t.TempDir()
	indexDir := filepath.Join(base, "index")
	rawStore, err := raw.OpenFileStore(filepath.Join(base, "data"))
	if err != nil {
		t.Fatal(err)
	}
	if _, err := rawStore.Put("sessions", "s1", nil, []byte("data")); err != nil {
		t.Fatal(err)
	}
	pathA := filepath.Join(base, "a.org")
	pathB := filepath.Join(base, "b.org")
	_ = os.WriteFile(pathA, []byte("* A\n"), 0o600)
	_ = os.WriteFile(pathB, []byte("* B\n"), 0o600)
	// Hold worker reads to observe pending coverage deterministically.
	var mu sync.Mutex
	hold := false
	release := make(chan struct{})
	entered := make(chan struct{}, 1)
	readFile := func(path string) ([]byte, error) {
		mu.Lock()
		h := hold
		mu.Unlock()
		if h {
			select {
			case entered <- struct{}{}:
			default:
			}
			<-release
		}
		return os.ReadFile(path)
	}
	m := openTestManager(t, indexDir, rawStore, readFile)
	if err := m.Rebuild(ctx, []string{pathA, pathB}, []string{"sessions"}, true); err != nil {
		t.Fatal(err)
	}
	if err := m.WaitRebuild(ctx); err != nil {
		t.Fatal(err)
	}
	mu.Lock()
	hold = true
	mu.Unlock()
	var releaseOnce sync.Once
	releaseWorker := func() { releaseOnce.Do(func() { close(release) }) }
	defer releaseWorker()
	newContent := []byte("* A2\n")
	if err := os.WriteFile(pathA, newContent, 0o600); err != nil {
		t.Fatal(err)
	}
	if err := m.Observe(index.Observation{Kind: index.SourceOrg, Path: pathA, Version: hashBytes(newContent)}); err != nil {
		t.Fatal(err)
	}
	select {
	case <-entered:
	case <-time.After(time.Second):
		t.Fatal("worker did not enter read")
	}
	cov, _ := m.Coverage(ctx, nil)
	if cov.State != model.CoveragePartial {
		t.Fatalf("pending update coverage = %+v", cov)
	}
	scopedB, _ := m.Coverage(ctx, []string{pathB})
	if scopedB.State != model.CoverageComplete {
		t.Fatalf("scoped B should be complete: %+v", scopedB)
	}
	scopedA, _ := m.Coverage(ctx, []string{pathA})
	if scopedA.State != model.CoveragePartial {
		t.Fatalf("scoped A should be partial: %+v", scopedA)
	}
	recScope, _ := m.Coverage(ctx, []string{"record:sessions/s1"})
	if recScope.State != model.CoverageComplete {
		t.Fatalf("record scope = %+v", recScope)
	}
	missingScope, _ := m.Coverage(ctx, []string{filepath.Join(base, "missing.org")})
	if missingScope.State != model.CoveragePartial {
		t.Fatalf("missing scope = %+v", missingScope)
	}
	mu.Lock()
	hold = false
	mu.Unlock()
	releaseWorker()
	waitFor(t, time.Second, "pending complete", func() bool {
		cov, _ := m.Coverage(ctx, nil)
		return cov.State == model.CoverageComplete
	})
}

func TestManagerRebuildObservedDeletionBeforeSwitch(t *testing.T) {
	ctx := context.Background()
	base := t.TempDir()
	dataDir := filepath.Join(base, "data")
	indexDir := filepath.Join(base, "index")
	fs, err := raw.OpenFileStore(dataDir)
	if err != nil {
		t.Fatal(err)
	}
	if _, err := fs.Put("sessions", "s1", nil, []byte("v1")); err != nil {
		t.Fatal(err)
	}
	pathA := filepath.Join(base, "a.org")
	pathB := filepath.Join(base, "b.org")
	_ = os.WriteFile(pathA, []byte("* A\n"), 0o600)
	_ = os.WriteFile(pathB, []byte("* B\n"), 0o600)
	m := openTestManager(t, indexDir, fs, nil)
	if err := m.Rebuild(ctx, []string{pathA, pathB}, []string{"sessions"}, true); err != nil {
		t.Fatal(err)
	}
	if err := m.WaitRebuild(ctx); err != nil {
		t.Fatal(err)
	}
	// Delete B and rebuild with a complete scan listing only A.
	if err := os.Remove(pathB); err != nil {
		t.Fatal(err)
	}
	if err := m.Rebuild(ctx, []string{pathA}, []string{"sessions"}, true); err != nil {
		t.Fatal(err)
	}
	if err := m.WaitRebuild(ctx); err != nil {
		t.Fatal(err)
	}
	ds, err := m.Dataset(ctx)
	if err != nil {
		t.Fatal(err)
	}
	if len(ds.Files) != 1 || ds.Files[0].RealPath != pathA {
		t.Fatalf("deleted source still indexed after rebuild: %+v", ds.Files)
	}
	// An in-flight old view still sees the old generation (including B)
	// until release is simulated by checking coverage on scope B reports missing.
	cov, _ := m.Coverage(ctx, []string{pathB})
	if cov.State != model.CoveragePartial {
		t.Fatalf("scope for deleted source = %+v", cov)
	}
}
