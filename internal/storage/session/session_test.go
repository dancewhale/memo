package session

import (
	"errors"
	"path/filepath"
	"testing"

	"memo/internal/storage/raw"
)

func TestSessionEntriesMaterialsAndConclusion(t *testing.T) {
	dir := filepath.Join(t.TempDir(), "data")
	rawStore, err := raw.OpenFileStore(dir)
	if err != nil {
		t.Fatal(err)
	}
	st := NewStore(rawStore)
	entries, v, err := st.Load("sess-1")
	if err != nil || len(entries) != 0 || v != 0 {
		t.Fatalf("empty load = %+v v=%d err=%v", entries, v, err)
	}
	// Material snapshots are immutable blobs, referenced in submitted order.
	h1, err := st.StoreMaterial([]byte("材料一"))
	if err != nil {
		t.Fatal(err)
	}
	h2, err := st.StoreMaterial([]byte("材料二"))
	if err != nil {
		t.Fatal(err)
	}
	mat1, _ := st.GetMaterial(h1)
	if string(mat1) != "材料一" {
		t.Fatalf("material = %q", mat1)
	}
	v1, err := st.Append("sess-1", Entry{
		Type: "user-input", Text: "比较这两份材料",
		Materials: []MaterialRef{
			{Order: 1, BlobHash: string(h1), SourcePath: "/a.org", Range: "Direct"},
			{Order: 2, BlobHash: string(h2), SourcePath: "/b.org", Range: "Record"},
		},
	})
	if err != nil || v1 != 1 {
		t.Fatalf("append1 = %d err=%v", v1, err)
	}
	v2, err := st.Append("sess-1", Entry{Type: "raw-reply", Text: "模型原始回复"})
	if err != nil || v2 != 2 {
		t.Fatalf("append2 = %d err=%v", v2, err)
	}
	entries, v, err = st.Load("sess-1")
	if err != nil || v != 2 || len(entries) != 2 {
		t.Fatalf("load = %+v v=%d err=%v", entries, v, err)
	}
	if entries[0].Seq != 1 || entries[0].Type != "user-input" || len(entries[0].Materials) != 2 ||
		entries[0].Materials[0].Order != 1 || entries[0].Materials[0].BlobHash != string(h1) ||
		entries[0].Materials[1].Order != 2 {
		t.Fatalf("entry0 = %+v", entries[0])
	}
	if entries[1].Seq != 2 || entries[1].Text != "模型原始回复" {
		t.Fatalf("entry1 = %+v", entries[1])
	}
	// Human conclusion is stored separately and versioned; raw replies stay intact.
	if _, _, err := st.GetConclusion("sess-1"); !errors.Is(err, raw.ErrNotFound) {
		t.Fatalf("missing conclusion err = %v", err)
	}
	cv1, err := st.PutConclusion("sess-1", []byte("人工结论 v1"), nil)
	if err != nil || cv1 != 1 {
		t.Fatalf("put conclusion = %d err=%v", cv1, err)
	}
	wrong := raw.Version(2)
	if _, err := st.PutConclusion("sess-1", []byte("bad"), &wrong); !errors.Is(err, raw.ErrVersionConflict) {
		t.Fatalf("stale conclusion err = %v", err)
	}
	cur := cv1
	cv2, err := st.PutConclusion("sess-1", []byte("人工结论 v2"), &cur)
	if err != nil || cv2 != 2 {
		t.Fatalf("put conclusion v2 = %d err=%v", cv2, err)
	}
	entries2, _, _ := st.Load("sess-1")
	if entries2[1].Text != "模型原始回复" {
		t.Fatal("conclusion edit altered raw reply")
	}
	conc, cv, err := st.GetConclusion("sess-1")
	if err != nil || cv != 2 || string(conc) != "人工结论 v2" {
		t.Fatalf("conclusion = %q v=%d err=%v", conc, cv, err)
	}
	if _, err := st.Append("", Entry{Type: "user-input"}); err == nil {
		t.Fatal("empty session id should fail")
	}
}
