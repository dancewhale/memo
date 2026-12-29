package socket

import (
	"errors"
	"net"
	"os"
	"path/filepath"
	"testing"
)

func TestListenPermissionsAndClose(t *testing.T) {
	dir := filepath.Join(t.TempDir(), "memo")
	path := filepath.Join(dir, "memo.sock")
	ln, err := Listen(path)
	if err != nil {
		t.Fatal(err)
	}
	di, err := os.Stat(dir)
	if err != nil {
		t.Fatal(err)
	}
	if di.Mode().Perm() != 0o700 {
		t.Fatalf("dir perm = %v, want 0700", di.Mode().Perm())
	}
	si, err := os.Lstat(path)
	if err != nil {
		t.Fatal(err)
	}
	if si.Mode().Perm() != 0o600 {
		t.Fatalf("socket perm = %v, want 0600", si.Mode().Perm())
	}
	if err := ln.Close(); err != nil {
		t.Fatal(err)
	}
	if _, err := os.Lstat(path); !os.IsNotExist(err) {
		t.Fatalf("socket not removed on Close: %v", err)
	}
}

func TestActiveInstanceRefused(t *testing.T) {
	path := filepath.Join(t.TempDir(), "memo.sock")
	ln, err := Listen(path)
	if err != nil {
		t.Fatal(err)
	}
	defer ln.Close()
	if _, err := Listen(path); !errors.Is(err, ErrAlreadyRunning) {
		t.Fatalf("expected ErrAlreadyRunning, got %v", err)
	}
	// Original listener still works.
	conn, err := net.Dial("unix", path)
	if err != nil {
		t.Fatalf("original listener broken: %v", err)
	}
	conn.Close()
}

func TestStaleSocketCleaned(t *testing.T) {
	path := filepath.Join(t.TempDir(), "memo.sock")
	addr := &net.UnixAddr{Name: path, Net: "unix"}
	old, err := net.ListenUnix("unix", addr)
	if err != nil {
		t.Fatal(err)
	}
	old.SetUnlinkOnClose(false)
	old.Close()
	if _, err := os.Lstat(path); err != nil {
		t.Fatalf("stale socket missing: %v", err)
	}
	ln, err := Listen(path)
	if err != nil {
		t.Fatalf("stale socket not cleaned: %v", err)
	}
	ln.Close()
}

func TestNonSocketPathNotRemoved(t *testing.T) {
	path := filepath.Join(t.TempDir(), "memo.sock")
	if err := os.WriteFile(path, []byte("keep"), 0o600); err != nil {
		t.Fatal(err)
	}
	if _, err := Listen(path); err == nil {
		t.Fatal("expected error for non-socket path")
	}
	data, err := os.ReadFile(path)
	if err != nil || string(data) != "keep" {
		t.Fatalf("non-socket path was modified: %v %q", err, data)
	}
}

func TestCloseDoesNotRemoveReplacedPath(t *testing.T) {
	dir := t.TempDir()
	path := filepath.Join(dir, "memo.sock")
	ln, err := Listen(path)
	if err != nil {
		t.Fatal(err)
	}
	backup := filepath.Join(dir, "old.sock")
	if err := os.Rename(path, backup); err != nil {
		t.Fatal(err)
	}
	if err := os.WriteFile(path, []byte("new"), 0o600); err != nil {
		t.Fatal(err)
	}
	if err := ln.Close(); err != nil {
		t.Fatal(err)
	}
	data, err := os.ReadFile(path)
	if err != nil || string(data) != "new" {
		t.Fatalf("replaced path was removed: %v %q", err, data)
	}
}
