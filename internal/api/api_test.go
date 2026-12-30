package api

import (
	"context"
	"crypto/sha256"
	"encoding/hex"
	"encoding/json"
	"os"
	"path/filepath"
	"strings"
	"testing"
	"time"

	"memo/internal/app"
	"memo/internal/document"
	"memo/internal/domain/op"
	"memo/internal/domain/relation"
	"memo/internal/domain/task"
	"memo/internal/index"
	"memo/internal/model"
	"memo/internal/storage/raw"
	"memo/internal/storage/session"
)

func hashOf(s string) string {
	sum := sha256.Sum256([]byte(s))
	return hex.EncodeToString(sum[:])
}

func waitUntil(t *testing.T, timeout time.Duration, desc string, f func() bool) {
	t.Helper()
	deadline := time.Now().Add(timeout)
	for time.Now().Before(deadline) {
		if f() {
			return
		}
		time.Sleep(10 * time.Millisecond)
	}
	t.Fatalf("timeout waiting for %s", desc)
}

func TestAPIBusinessMethodsAndSaveBridge(t *testing.T) {
	ctx := context.Background()
	base := t.TempDir()
	dataDir := filepath.Join(base, "data")
	indexDir := filepath.Join(base, "index")
	orgRoot := filepath.Join(base, "org")
	if err := os.MkdirAll(orgRoot, 0o700); err != nil {
		t.Fatal(err)
	}
	orgContent := `* 项目一
:PROPERTIES:
:ID: proj-1
:KIND: project
:END:
** TODO 搜索服务
:PROPERTIES:
:ID: task-1
:KIND: task
:END:
正文
** 问题一
:PROPERTIES:
:ID: q-001
:KIND: question
:END:
** 实验日志
:PROPERTIES:
:ID: log-1
:KIND: worklog
:END:
[[memo-material-for:id:q-001]]
** 日记一 :life:
:PROPERTIES:
:ID: j-1
:KIND: journal
:CREATED: [2026-12-20 Sun 21:00]
:END:
夜晚
`
	orgPath := filepath.Join(orgRoot, "work.org")
	if err := os.WriteFile(orgPath, []byte(orgContent), 0o600); err != nil {
		t.Fatal(err)
	}
	rawStore, err := raw.OpenFileStore(dataDir)
	if err != nil {
		t.Fatal(err)
	}
	if _, err := rawStore.Put("sessions", "s1", nil, []byte(`{"role":"user"}`)); err != nil {
		t.Fatal(err)
	}
	idx, err := index.OpenManager(ctx, index.ManagerOptions{
		IndexDir: indexDir, Raw: rawStore, RetryBase: 10 * time.Millisecond, RetryMax: 40 * time.Millisecond,
	})
	if err != nil {
		t.Fatal(err)
	}
	defer idx.Close()
	docs := document.NewService()
	application := app.New(docs, app.Options{WaitTimeout: 100 * time.Millisecond})
	application.Register(task.CompleteOperation{})
	application.Register(task.PromoteOperation{})
	application.Register(task.ConvertToProjectOperation{})
	application.Register(task.SetStateOperation{})
	application.Register(relation.AddLinkOperation{})
	srv := New(Options{
		Document: docs, Index: idx, App: application, Raw: rawStore,
		OrgRoots: []string{orgRoot}, RawDomains: []string{"sessions"},
	})

	// Before indexing, queries still return a structured not-ready coverage.
	tasksRaw, err := srv.handleTasks(ctx, nil, nil)
	if err != nil {
		t.Fatal(err)
	}
	tasksResp := tasksRaw.(TasksResponse)
	if tasksResp.Coverage.State != model.CoverageNotReady || len(tasksResp.Tasks) != 0 {
		t.Fatalf("not-ready tasks = %+v", tasksResp)
	}

	// Startup sync creates the first generation asynchronously.
	if err := srv.SyncOnce(ctx); err != nil {
		t.Fatal(err)
	}
	if err := idx.WaitRebuild(ctx); err != nil {
		t.Fatal(err)
	}
	tasksRaw, err = srv.handleTasks(ctx, nil, nil)
	if err != nil {
		t.Fatal(err)
	}
	tasksResp = tasksRaw.(TasksResponse)
	if tasksResp.Coverage.State != model.CoverageComplete || len(tasksResp.Tasks) != 1 || tasksResp.Tasks[0].Node.OrgID != "task-1" {
		t.Fatalf("tasks = %+v", tasksResp)
	}
	// JSON keys are stable lowerCamel for the prototype DTO.
	encoded, _ := json.Marshal(tasksResp)
	if !strings.Contains(string(encoded), `"taskCandidates"`) || !strings.Contains(string(encoded), `"coverage"`) {
		t.Fatalf("json = %s", encoded)
	}
	outRaw, err := srv.handleOutline(ctx, nil, nil)
	if err != nil {
		t.Fatal(err)
	}
	if len(outRaw.(OutlineResponse).Outline) != 1 {
		t.Fatalf("outline = %+v", outRaw)
	}
	timelineRaw, err := srv.handleTimeline(ctx, nil, json.RawMessage(`{"date":"2026-12-20"}`))
	if err != nil {
		t.Fatal(err)
	}
	if timelineRaw.(TimelineResponse).Coverage.State != model.CoverageComplete || timelineRaw.(TimelineResponse).Entries == nil {
		t.Fatalf("timeline = %+v", timelineRaw)
	}
	covRaw, err := srv.handleCoverage(ctx, nil, json.RawMessage(`{"scope":["`+orgPath+`"]}`))
	if err != nil || covRaw.(CoverageResponse).Coverage.State != model.CoverageComplete {
		t.Fatalf("scoped coverage = %+v err=%v", covRaw, err)
	}
	// Relation query (prototype RPC method).
	relRaw, err := srv.handleRelations(ctx, nil, json.RawMessage(`{"orgId":"q-001","direction":"incoming"}`))
	if err != nil {
		t.Fatal(err)
	}
	relResp := relRaw.(RelationsResponse)
	if len(relResp.Items) != 1 || relResp.Items[0].Source.OrgID != "log-1" || relResp.Items[0].TargetStatus != "ok" {
		t.Fatalf("incoming relations = %+v", relResp)
	}
	relOutRaw, err := srv.handleRelations(ctx, nil, json.RawMessage(`{"orgId":"log-1","direction":"outgoing"}`))
	if err != nil {
		t.Fatal(err)
	}
	outResp := relOutRaw.(RelationsResponse)
	if len(outResp.Items) != 1 || outResp.Items[0].Target == nil || outResp.Items[0].Target.Title != "问题一" {
		t.Fatalf("outgoing relations = %+v", outResp)
	}
	if _, err := srv.handleRelations(ctx, nil, json.RawMessage(`{}`)); err == nil {
		t.Fatal("missing orgId should be invalid params")
	}
	// Journal query prototype.
	jRaw, err := srv.handleJournals(ctx, nil, json.RawMessage(`{"date":"2026-12-20","tag":"life"}`))
	if err != nil {
		t.Fatal(err)
	}
	jResp := jRaw.(JournalsResponse)
	if len(jResp.Items) != 1 || jResp.Items[0].Node.OrgID != "j-1" || jResp.Items[0].Date.DateString() != "2026-12-20" {
		t.Fatalf("journals = %+v", jResp)
	}
	// Kind-filtered node listing prototype.
	nodesParams, _ := json.Marshal(map[string]interface{}{"kind": "question"})
	nodesRaw, err := srv.handleNodes(ctx, nil, nodesParams)
	if err != nil {
		t.Fatal(err)
	}
	nodesResp := nodesRaw.(NodesResponse)
	if len(nodesResp.Items) != 1 || nodesResp.Items[0].Node.OrgID != "q-001" {
		t.Fatalf("nodes = %+v", nodesResp)
	}
	if _, err := srv.handleNodes(ctx, nil, json.RawMessage(`{}`)); err == nil {
		t.Fatal("missing kind should error")
	}
	// Record content prototype.
	recParams, _ := json.Marshal(map[string]string{"realPath": orgPath, "orgId": "task-1"})
	recRaw, err := srv.handleRecord(ctx, nil, recParams)
	if err != nil {
		t.Fatal(err)
	}
	recResp := recRaw.(RecordResponse)
	if recResp.Node.OrgID != "task-1" || len(recResp.Record) != 1 || !strings.Contains(recResp.Record[0].Text, "正文") {
		t.Fatalf("record = %+v", recResp)
	}
	if _, err := srv.handleRecord(ctx, nil, json.RawMessage(`{"realPath":"`+orgPath+`","orgId":"missing"}`)); err == nil {
		t.Fatal("missing node should error")
	}
	// On-demand index sync and rebuild handlers.
	idxResRaw, err := srv.handleIndexSync(ctx, nil, nil)
	if err != nil {
		t.Fatal(err)
	}
	if !idxResRaw.(IndexOperationResponse).Started {
		t.Fatalf("index sync = %+v", idxResRaw)
	}
	rebRaw, err := srv.handleIndexRebuild(ctx, nil, nil)
	if err != nil {
		t.Fatal(err)
	}
	if !rebRaw.(IndexOperationResponse).Started {
		t.Fatalf("index rebuild = %+v", rebRaw)
	}
	if err := idx.WaitRebuild(ctx); err != nil {
		t.Fatal(err)
	}
	// Saved search prototype.
	searchRaw, err := srv.handleSearch(ctx, nil, json.RawMessage(`{"query":"正文"}`))
	if err != nil {
		t.Fatal(err)
	}
	searchResp := searchRaw.(SearchResponse)
	if len(searchResp.Items) != 1 || searchResp.Items[0].Node.OrgID != "task-1" ||
		!strings.Contains(strings.Join(searchResp.Items[0].MatchedFields, ","), "body") {
		t.Fatalf("search = %+v", searchResp)
	}
	if _, err := srv.handleSearch(ctx, nil, json.RawMessage(`{"query":"  "}`)); err == nil {
		t.Fatal("empty query should be invalid params")
	}
	// Raw record is queryable through the index dataset.
	ds, err := idx.Dataset(ctx)
	if err != nil || len(ds.Records) != 1 || ds.Records[0].ID != "s1" {
		t.Fatalf("records = %+v err=%v", ds.Records, err)
	}

	// Modify an unopened Org file through the provisional RPC handler; the
	// saved event bridge updates the index without waiting for a scan.
	bridgeCtx, bridgeCancel := context.WithCancel(context.Background())
	defer bridgeCancel()
	go srv.RunSaveBridge(bridgeCtx)
	bind := app.Bind{
		Operation:     task.CompleteOpID,
		Target:        opTarget("task-1"),
		RealPath:      orgPath,
		AccessPath:    orgPath,
		ReadMode:      app.ReadModeSaved,
		SavedHash:     hashOf(orgContent),
		Preconditions: json.RawMessage(`{"expectedState":"TODO"}`),
	}
	params, _ := json.Marshal(bind)
	modRaw, err := srv.handleModify(ctx, nil, params)
	if err != nil {
		t.Fatal(err)
	}
	mod := modRaw.(app.Result)
	if mod.Category != app.CategoryApplied || mod.Persistence != app.PersistencePersisted {
		t.Fatalf("modify = %+v", mod)
	}
	waitUntil(t, 2*time.Second, "index updated via save bridge", func() bool {
		ds, err := idx.Dataset(ctx)
		if err != nil || len(ds.Nodes) < 2 {
			return false
		}
		for _, n := range ds.Nodes {
			if n.OrgID == "task-1" && n.TodoKeyword == "DONE" {
				return true
			}
		}
		return false
	})
	// Diff handler on unavailable confirm basis reports explicit reason.
	diffRaw, err := srv.handleDiff(ctx, nil, json.RawMessage(`{"realPath":"`+orgPath+`","originalHash":"a","confirmHash":"b"}`))
	if err != nil {
		t.Fatal(err)
	}
	if d := diffRaw.(app.DiffResult); d.Reason != "confirm-unavailable" || d.ConfirmAvailable {
		t.Fatalf("diff = %+v", d)
	}
	// ModifyBatch handler decodes and returns per-item results.
	batchParams, _ := json.Marshal(app.BatchRequest{Items: []app.Bind{bind}})
	batchRaw, err := srv.handleModifyBatch(ctx, nil, batchParams)
	if err != nil {
		t.Fatal(err)
	}
	_ = batchRaw.(app.BatchResult)
	// Invalid params produce JSON-RPC invalid params errors.
	if _, err := srv.handleTimeline(ctx, nil, json.RawMessage(`{bad`)); err == nil {
		t.Fatal("expected invalid params error")
	}
}

func opTarget(id string) op.Target { return op.Target{Kind: "node", OrgID: id} }

func TestSessionAPIHandlers(t *testing.T) {
	ctx := context.Background()
	rawStore, err := raw.OpenFileStore(filepath.Join(t.TempDir(), "data"))
	if err != nil {
		t.Fatal(err)
	}
	store := session.NewStore(rawStore)
	if _, err := store.Append("sess-1", session.Entry{
		SubmissionID: "sub-1", Type: "user-input", Text: "用户输入",
		Materials: []session.MaterialRef{{Order: 1, BlobHash: "blob", SourcePath: "/a.org"}},
	}); err != nil {
		t.Fatal(err)
	}
	srv := New(Options{Raw: rawStore})
	listRaw, err := srv.handleSessionList(ctx, nil, nil)
	if err != nil {
		t.Fatal(err)
	}
	list := listRaw.(SessionListResponse)
	if len(list.Sessions) != 1 || list.Sessions[0].SessionID != "sess-1" || list.Sessions[0].Version != 1 {
		t.Fatalf("session list = %+v", list)
	}
	loadRaw, err := srv.handleSessionLoad(ctx, nil, json.RawMessage(`{"sessionId":"sess-1"}`))
	if err != nil {
		t.Fatal(err)
	}
	loaded := loadRaw.(SessionLoadResponse)
	if len(loaded.Entries) != 1 || loaded.Entries[0].Type != "user-input" || loaded.Entries[0].SubmissionID != "sub-1" {
		t.Fatalf("session load = %+v", loaded)
	}
	// Save conclusion with version and detect stale expected version.
	concRaw, err := srv.handleSessionConclude(ctx, nil, json.RawMessage(`{"sessionId":"sess-1","text":"人工结论 v1","expectedVersion":0}`))
	if err != nil {
		t.Fatal(err)
	}
	if r := concRaw.(SessionConcludeResponse); !r.Saved || r.Version != 1 {
		t.Fatalf("conclude = %+v", r)
	}
	concRaw, err = srv.handleSessionConclude(ctx, nil, json.RawMessage(`{"sessionId":"sess-1","text":"bad","expectedVersion":2}`))
	if err != nil {
		t.Fatal(err)
	}
	if r := concRaw.(SessionConcludeResponse); r.Saved || r.Reason != "version-conflict" {
		t.Fatalf("stale conclude = %+v", r)
	}
	loadRaw, _ = srv.handleSessionLoad(ctx, nil, json.RawMessage(`{"sessionId":"sess-1"}`))
	loaded = loadRaw.(SessionLoadResponse)
	if loaded.Conclusion != "人工结论 v1" || loaded.ConclusionVersion != 1 {
		t.Fatalf("loaded conclusion = %+v", loaded)
	}
	if _, err := srv.handleSessionLoad(ctx, nil, json.RawMessage(`{}`)); err == nil {
		t.Fatal("missing sessionId should error")
	}
}
