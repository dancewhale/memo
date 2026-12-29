package app_test

import (
	"context"
	"errors"
	"path/filepath"
	"testing"

	"memo/internal/adapter"
	"memo/internal/app"
	"memo/internal/storage/raw"
	"memo/internal/storage/session"
)

type fakeAI struct {
	calls int
	fail  int
	reply string
	last  adapter.AISubmission
}

func (f *fakeAI) Submit(ctx context.Context, sub adapter.AISubmission) (string, error) {
	f.calls++
	f.last = sub
	if f.fail > 0 {
		f.fail--
		return "", errors.New("adapter failure")
	}
	return f.reply, nil
}

func TestAIOrchestratorExplicitSubmissionDedupAndMaterials(t *testing.T) {
	rawStore, err := raw.OpenFileStore(filepath.Join(t.TempDir(), "data"))
	if err != nil {
		t.Fatal(err)
	}
	store := session.NewStore(rawStore)
	client := &fakeAI{reply: "原始回复"}
	orch := app.NewAIOrchestrator(store, client)
	req := app.AISubmitRequest{
		SubmissionID: "sub-1",
		SessionID:    "sess-1",
		UserInput:    "比较这两份材料",
		Materials: []adapter.Material{
			{SourcePath: "/a.org", Range: "Direct", Content: []byte("材料一")},
			{SourcePath: "/b.org", Range: "Record", Content: []byte("材料二")},
		},
		UserSelected: true,
	}
	res, err := orch.Submit(context.Background(), req)
	if err != nil {
		t.Fatal(err)
	}
	if res.Reply != "原始回复" || client.calls != 1 || res.Deduplicated || len(res.MaterialRefs) != 2 {
		t.Fatalf("result = %+v calls=%d", res, client.calls)
	}
	if res.MaterialRefs[0].Order != 1 || res.MaterialRefs[0].SourcePath != "/a.org" || res.MaterialRefs[1].Order != 2 {
		t.Fatalf("refs = %+v", res.MaterialRefs)
	}
	// Material snapshots are stored before adapter call and readable by hash.
	m1, err := store.GetMaterial(raw.ContentHash(res.MaterialRefs[0].BlobHash))
	if err != nil || string(m1) != "材料一" {
		t.Fatalf("material = %q err=%v", m1, err)
	}
	entries, _, _ := store.Load("sess-1")
	if len(entries) != 2 || entries[0].Type != "user-input" || entries[0].SubmissionID != "sub-1" ||
		len(entries[0].Materials) != 2 || entries[1].Type != "raw-reply" || entries[1].Text != "原始回复" {
		t.Fatalf("entries = %+v", entries)
	}
	// Retrying same submission returns recorded reply without adapter call or duplicates.
	res2, err := orch.Submit(context.Background(), req)
	if err != nil {
		t.Fatal(err)
	}
	if !res2.Deduplicated || res2.Reply != "原始回复" || client.calls != 1 {
		t.Fatalf("dedup result = %+v calls=%d", res2, client.calls)
	}
	entries2, _, _ := store.Load("sess-1")
	if len(entries2) != 2 {
		t.Fatalf("duplicate entries after retry: %+v", entries2)
	}
	// Unauthorized automatic submission is rejected without recording anything.
	bad := req
	bad.SubmissionID = "sub-bad"
	bad.UserSelected = false
	if _, err := orch.Submit(context.Background(), bad); !errors.Is(err, adapter.ErrUnauthorized) {
		t.Fatalf("unauthorized err = %v", err)
	}
	entries3, _, _ := store.Load("sess-1")
	if len(entries3) != 2 {
		t.Fatalf("unauthorized submission recorded: %+v", entries3)
	}
}

func TestAIOrchestratorFailureRetryDoesNotDuplicateUserEntry(t *testing.T) {
	rawStore, err := raw.OpenFileStore(filepath.Join(t.TempDir(), "data"))
	if err != nil {
		t.Fatal(err)
	}
	store := session.NewStore(rawStore)
	client := &fakeAI{reply: "成功回复", fail: 1}
	orch := app.NewAIOrchestrator(store, client)
	req := app.AISubmitRequest{
		SubmissionID: "sub-fail",
		SessionID:    "sess-2",
		UserInput:    "问题",
		Materials:    []adapter.Material{{SourcePath: "/a.org", Content: []byte("材料")}},
		UserSelected: true,
	}
	if _, err := orch.Submit(context.Background(), req); err == nil {
		t.Fatal("expected adapter failure")
	}
	entries, _, _ := store.Load("sess-2")
	if len(entries) != 1 || entries[0].Type != "user-input" {
		t.Fatalf("after failure entries = %+v", entries)
	}
	res, err := orch.Submit(context.Background(), req)
	if err != nil {
		t.Fatal(err)
	}
	if res.Reply != "成功回复" || client.calls != 2 || res.Deduplicated {
		t.Fatalf("retry result = %+v calls=%d", res, client.calls)
	}
	entries2, _, _ := store.Load("sess-2")
	if len(entries2) != 2 || entries2[0].Type != "user-input" || entries2[1].Type != "raw-reply" {
		t.Fatalf("after retry entries = %+v", entries2)
	}
}
