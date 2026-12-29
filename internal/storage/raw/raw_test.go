package raw

import (
	"bytes"
	"errors"
	"os"
	"path/filepath"
	"testing"
	"time"
)

func TestFileStoreRecordsVersionsAndEnumerate(t *testing.T) {
	root := filepath.Join(t.TempDir(), "data")
	st, err := OpenFileStore(root)
	if err != nil {
		t.Fatal(err)
	}
	if _, err := st.Get("sessions", "s1"); !errors.Is(err, ErrNotFound) {
		t.Fatalf("missing get err = %v", err)
	}
	// Create record, version 1.
	v1, err := st.Put("sessions", "s1", nil, []byte(`{"msg":"你好"}`))
	if err != nil || v1 != 1 {
		t.Fatalf("put create = %d err=%v", v1, err)
	}
	// Expected version mismatch is rejected and preserves data.
	wrong := Version(2)
	if _, err := st.Put("sessions", "s1", &wrong, []byte("bad")); !errors.Is(err, ErrVersionConflict) {
		t.Fatalf("expected conflict, got %v", err)
	}
	v1copy := Version(1)
	// Missing record with expected version also conflicts.
	exp := Version(1)
	if _, err := st.Put("sessions", "missing", &exp, []byte("x")); !errors.Is(err, ErrVersionConflict) {
		t.Fatalf("missing expected err = %v", err)
	}
	rec, err := st.Get("sessions", "s1")
	if err != nil || rec.Version != 1 || string(rec.Data) != `{"msg":"你好"}` {
		t.Fatalf("get = %+v err=%v", rec, err)
	}
	// Update with expected version.
	v2, err := st.Put("sessions", "s1", &v1copy, []byte(`{"msg":"改"}`))
	if err != nil || v2 != 2 {
		t.Fatalf("put update = %d err=%v", v2, err)
	}
	if _, err := st.Put("sessions", "s2", nil, []byte("second")); err != nil {
		t.Fatal(err)
	}
	metas, err := st.Enumerate("sessions")
	if err != nil || len(metas) != 2 || metas[0].ID != "s1" || metas[0].Version != 2 || metas[1].ID != "s2" || metas[1].Version != 1 {
		t.Fatalf("metas = %+v err=%v", metas, err)
	}
	// nonexistent domain enumerates as empty success.
	if metas, err := st.Enumerate("other"); err != nil || len(metas) != 0 {
		t.Fatalf("empty domain = %+v err=%v", metas, err)
	}
	// Corrupt record makes enumeration incomplete.
	if err := os.WriteFile(filepath.Join(root, "records", "sessions", "bad.json"), []byte("{oops"), 0o600); err != nil {
		t.Fatal(err)
	}
	if _, err := st.Enumerate("sessions"); err == nil {
		t.Fatal("corrupt record should fail enumeration")
	}
	// Invalid IDs rejected.
	if _, err := st.Put("../escape", "x", nil, []byte("x")); !errors.Is(err, ErrInvalidID) {
		t.Fatalf("invalid domain err = %v", err)
	}
	if _, err := st.Get("sessions", "a/b"); !errors.Is(err, ErrInvalidID) {
		t.Fatalf("invalid id err = %v", err)
	}
}

func TestFileStoreBlobsContentAddressed(t *testing.T) {
	root := filepath.Join(t.TempDir(), "data")
	st, err := OpenFileStore(root)
	if err != nil {
		t.Fatal(err)
	}
	data := []byte("material 材料 😀")
	h1, err := st.PutBlob(data)
	if err != nil || h1 == "" {
		t.Fatalf("put blob = %q err=%v", h1, err)
	}
	blobPath := filepath.Join(root, "blobs", "sha256", string(h1))
	// Make file older; second identical PutBlob must not rewrite it.
	old := time.Unix(1000, 0)
	if err := os.Chtimes(blobPath, old, old); err != nil {
		t.Fatal(err)
	}
	h2, err := st.PutBlob(data)
	if err != nil || h2 != h1 {
		t.Fatalf("second put = %q want %q err=%v", h2, h1, err)
	}
	info, err := os.Stat(blobPath)
	if err != nil || !info.ModTime().Equal(old) {
		t.Fatalf("blob rewritten: %v %v", info.ModTime(), err)
	}
	got, err := st.GetBlob(h1)
	if err != nil || !bytes.Equal(got, data) {
		t.Fatalf("get blob = %q err=%v", got, err)
	}
	if _, err := st.GetBlob("missing"); !errors.Is(err, ErrNotFound) {
		t.Fatalf("missing blob err = %v", err)
	}
}
