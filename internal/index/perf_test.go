package index_test

import (
	"context"
	"fmt"
	"os"
	"path/filepath"
	"strconv"
	"strings"
	"testing"
	"time"

	"memo/internal/domain/search"
	"memo/internal/index"
	"memo/internal/model"
	"memo/internal/storage/raw"
)

// TestPerfSmoke is an opt-in synthetic corpus measurement:
//
//	MEMO_PERF_FILES=500 go test ./internal/index -run TestPerfSmoke -v
//
// It reports rebuild, incremental update, coverage and dataset load timings.
func TestPerfSmoke(t *testing.T) {
	nStr := os.Getenv("MEMO_PERF_FILES")
	if nStr == "" {
		t.Skip("set MEMO_PERF_FILES to run synthetic performance smoke test")
	}
	n, err := strconv.Atoi(nStr)
	if err != nil || n <= 0 {
		t.Fatalf("invalid MEMO_PERF_FILES=%q", nStr)
	}
	ctx := context.Background()
	base := t.TempDir()
	orgDir := filepath.Join(base, "org")
	if err := os.MkdirAll(orgDir, 0o700); err != nil {
		t.Fatal(err)
	}
	paths := make([]string, 0, n)
	for i := 0; i < n; i++ {
		path := filepath.Join(orgDir, fmt.Sprintf("f%04d.org", i))
		var sb strings.Builder
		fmt.Fprintf(&sb, "* 项目 %d\n:PROPERTIES:\n:ID: proj-%d\n:KIND: project\n:END:\n", i, i)
		for j := 0; j < 20; j++ {
			fmt.Fprintf(&sb, "** TODO 任务 %d-%d\n:PROPERTIES:\n:ID: task-%d-%d\n:KIND: task\n:CREATED: [2026-12-20 Sun 10:00]\n:END:\n", i, j, i, j)
			sb.WriteString("正文内容：中文任务描述与一些细节信息，用于模拟真实 Org 文件大小。\n")
			sb.WriteString("SCHEDULED: <2026-12-23 Wed> DEADLINE: <2026-12-25 Fri>\n")
			sb.WriteString("*** 实验日志\n:PROPERTIES:\n")
			fmt.Fprintf(&sb, ":ID: log-%d-%d\n:KIND: worklog\n:TARGET_ID: task-%d-%d\n:OCCURRED: <2026-12-20 Sun>\n:END:\n", i, j, i, j)
			sb.WriteString("进度记录正文。\n")
		}
		if err := os.WriteFile(path, []byte(sb.String()), 0o600); err != nil {
			t.Fatal(err)
		}
		paths = append(paths, path)
	}
	rawStore, err := raw.OpenFileStore(filepath.Join(base, "data"))
	if err != nil {
		t.Fatal(err)
	}
	for i := 0; i < n/10; i++ {
		if _, err := rawStore.Put("sessions", raw.RecordID(fmt.Sprintf("s%d", i)), nil, []byte(`{"role":"user"}`)); err != nil {
			t.Fatal(err)
		}
	}
	indexDir := filepath.Join(base, "index")
	m, err := index.OpenManager(ctx, index.ManagerOptions{IndexDir: indexDir, Raw: rawStore})
	if err != nil {
		t.Fatal(err)
	}
	defer m.Close()

	start := time.Now()
	if err := m.Rebuild(ctx, paths, []string{"sessions"}, true); err != nil {
		t.Fatal(err)
	}
	rebuildEnqueue := time.Since(start)
	if err := m.WaitRebuild(ctx); err != nil {
		t.Fatal(err)
	}
	rebuildTotal := time.Since(start)

	start = time.Now()
	ds, err := m.Dataset(ctx)
	if err != nil {
		t.Fatal(err)
	}
	loadTime := time.Since(start)

	start = time.Now()
	cov, err := m.Coverage(ctx, nil)
	if err != nil {
		t.Fatal(err)
	}
	covTime := time.Since(start)

	// Incremental update of one file.
	target := paths[n/2]
	orig, _ := os.ReadFile(target)
	modified := append(orig, []byte("\n** TODO 新增任务\n:PROPERTIES:\n:ID: added-task\n:KIND: task\n:END:\n")...)
	if err := os.WriteFile(target, modified, 0o600); err != nil {
		t.Fatal(err)
	}
	start = time.Now()
	if err := m.SyncOrgPaths(ctx, paths, true); err != nil {
		t.Fatal(err)
	}
	deadline := time.Now().Add(10 * time.Second)
	for time.Now().Before(deadline) {
		cov2, _ := m.Coverage(ctx, nil)
		if cov2.State == model.CoverageComplete {
			break
		}
		time.Sleep(5 * time.Millisecond)
	}
	incrTime := time.Since(start)
	ds2, _ := m.Dataset(ctx)
	found := false
	for _, nd := range ds2.Nodes {
		if nd.OrgID == "added-task" {
			found = true
		}
	}
	if !found {
		t.Fatal("incremental update did not commit")
	}
	// Worst-case search scanning all files for a non-matching query.
	searchStart := time.Now()
	hits := search.Query(ds, os.ReadFile, search.Params{Query: "不存在的搜索词", Limit: 50})
	searchTime := time.Since(searchStart)
	t.Logf("files=%d nodes=%d records=%d rebuild=%.3fs (enqueue=%.3fs) datasetLoad=%.3fs coverage=%.4fs incremental=%.3fs searchWorst=%.3fs hits=%d coverageState=%s",
		n, len(ds.Nodes), len(ds.Records), rebuildTotal.Seconds(), rebuildEnqueue.Seconds(),
		loadTime.Seconds(), covTime.Seconds(), incrTime.Seconds(), searchTime.Seconds(), len(hits), cov.State)
	_ = model.CoverageComplete
}
