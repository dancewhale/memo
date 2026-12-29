package config

import (
	"io"
	"path/filepath"
	"testing"
)

func env(m map[string]string) func(string) string {
	return func(k string) string {
		if v, ok := m[k]; ok {
			return v
		}
		if k == "HOME" {
			return "/home/test"
		}
		return ""
	}
}

func TestDefaults(t *testing.T) {
	cfg, err := Load(nil, env(map[string]string{"XDG_RUNTIME_DIR": "/run/user/42"}), io.Discard)
	if err != nil {
		t.Fatal(err)
	}
	if cfg.RPCSocket != filepath.Join("/run/user/42", "memo", "memo.sock") {
		t.Fatalf("rpc default: %q", cfg.RPCSocket)
	}
	if cfg.LSPSocket != filepath.Join("/run/user/42", "memo", "lsp.sock") {
		t.Fatalf("lsp default: %q", cfg.LSPSocket)
	}
	if cfg.MaxMessageBytes != DefaultMaxMessageBytes {
		t.Fatalf("max message default: %d", cfg.MaxMessageBytes)
	}
}

func TestEnvOverrides(t *testing.T) {
	cfg, err := Load(nil, env(map[string]string{
		"XDG_RUNTIME_DIR":        "/run/user/42",
		"MEMO_RPC_SOCKET":        "/tmp/a/memo.sock",
		"MEMO_LSP_SOCKET":        "/tmp/a/lsp.sock",
		"MEMO_MAX_MESSAGE_BYTES": "1234",
	}), io.Discard)
	if err != nil {
		t.Fatal(err)
	}
	if cfg.RPCSocket != "/tmp/a/memo.sock" || cfg.LSPSocket != "/tmp/a/lsp.sock" || cfg.MaxMessageBytes != 1234 {
		t.Fatalf("unexpected config: %+v", cfg)
	}
}

func TestFlagOverridesEnv(t *testing.T) {
	cfg, err := Load(
		[]string{"--rpc-socket", "/tmp/flag/memo.sock", "--lsp-socket", "/tmp/flag/lsp.sock", "--max-message-bytes", "99"},
		env(map[string]string{
			"XDG_RUNTIME_DIR": "/run/user/42",
			"MEMO_RPC_SOCKET": "/tmp/env/memo.sock",
			"MEMO_LSP_SOCKET": "/tmp/env/lsp.sock",
		}),
		io.Discard,
	)
	if err != nil {
		t.Fatal(err)
	}
	if cfg.RPCSocket != "/tmp/flag/memo.sock" || cfg.LSPSocket != "/tmp/flag/lsp.sock" || cfg.MaxMessageBytes != 99 {
		t.Fatalf("unexpected config: %+v", cfg)
	}
}

func TestMissingXDGError(t *testing.T) {
	if _, err := Load(nil, env(nil), io.Discard); err == nil {
		t.Fatal("expected error when XDG_RUNTIME_DIR is missing")
	}
	// Explicit overrides for both sockets make XDG unnecessary.
	cfg, err := Load(nil, env(map[string]string{
		"MEMO_RPC_SOCKET": "/tmp/a/memo.sock",
		"MEMO_LSP_SOCKET": "/tmp/a/lsp.sock",
	}), io.Discard)
	if err != nil {
		t.Fatal(err)
	}
	if cfg.RPCSocket != "/tmp/a/memo.sock" {
		t.Fatalf("unexpected: %+v", cfg)
	}
}

func TestDataAndIndexDirPrecedence(t *testing.T) {
	cfg, err := Load(nil, env(map[string]string{
		"XDG_RUNTIME_DIR": "/run/user/42",
		"HOME":            "/home/u",
	}), io.Discard)
	if err != nil {
		t.Fatal(err)
	}
	if cfg.DataDir != filepath.Join("/home/u", ".local", "share", "memo") {
		t.Fatalf("data default = %q", cfg.DataDir)
	}
	if cfg.IndexDir != filepath.Join("/home/u", ".cache", "memo", "index") {
		t.Fatalf("index default = %q", cfg.IndexDir)
	}
	cfg, err = Load(nil, env(map[string]string{
		"XDG_RUNTIME_DIR": "/run/user/42",
		"XDG_DATA_HOME":   "/xdg/data",
		"XDG_CACHE_HOME":  "/xdg/cache",
		"MEMO_DATA_DIR":   "/env/data",
		"MEMO_INDEX_DIR":  "/env/index",
	}), io.Discard)
	if err != nil {
		t.Fatal(err)
	}
	if cfg.DataDir != "/env/data" || cfg.IndexDir != "/env/index" {
		t.Fatalf("env override = %q / %q", cfg.DataDir, cfg.IndexDir)
	}
	cfg, err = Load([]string{"--data-dir", "/flag/data", "--index-dir", "/flag/index"},
		env(map[string]string{
			"XDG_RUNTIME_DIR": "/run/user/42",
			"MEMO_DATA_DIR":   "/env/data",
			"MEMO_INDEX_DIR":  "/env/index",
		}), io.Discard)
	if err != nil {
		t.Fatal(err)
	}
	if cfg.DataDir != "/flag/data" || cfg.IndexDir != "/flag/index" {
		t.Fatalf("flag override = %q / %q", cfg.DataDir, cfg.IndexDir)
	}
}

func TestOrgRootsDomainsAndIntervals(t *testing.T) {
	cfg, err := Load(nil, env(map[string]string{
		"XDG_RUNTIME_DIR":         "/run/user/42",
		"MEMO_ORG_ROOTS":          "/tmp/org1:/tmp/org2",
		"MEMO_RAW_DOMAINS":        "sessions,ratings",
		"MEMO_SCAN_INTERVAL":      "15s",
		"MEMO_RECONCILE_INTERVAL": "45s",
	}), io.Discard)
	if err != nil {
		t.Fatal(err)
	}
	if len(cfg.OrgRoots) != 2 || cfg.OrgRoots[0] != "/tmp/org1" || cfg.OrgRoots[1] != "/tmp/org2" {
		t.Fatalf("org roots = %v", cfg.OrgRoots)
	}
	if len(cfg.RawDomains) != 2 || cfg.RawDomains[0] != "sessions" || cfg.RawDomains[1] != "ratings" {
		t.Fatalf("raw domains = %v", cfg.RawDomains)
	}
	if cfg.ScanInterval.Seconds() != 15 || cfg.ReconcileInterval.Seconds() != 45 {
		t.Fatalf("intervals = %v %v", cfg.ScanInterval, cfg.ReconcileInterval)
	}
	cfg, err = Load([]string{
		"--org-root", "/flag/o1", "--org-root", "/flag/o2",
		"--raw-domain", "a", "--scan-interval", "2s",
	}, env(map[string]string{"XDG_RUNTIME_DIR": "/run/user/42", "MEMO_ORG_ROOTS": "/env/o"}), io.Discard)
	if err != nil {
		t.Fatal(err)
	}
	if len(cfg.OrgRoots) != 2 || cfg.OrgRoots[0] != "/flag/o1" || cfg.ScanInterval.Seconds() != 2 || len(cfg.RawDomains) != 1 || cfg.RawDomains[0] != "a" {
		t.Fatalf("flag config = %+v", cfg)
	}
	// Relative org roots are rejected.
	if _, err := Load([]string{"--org-root", "relative/org"}, env(map[string]string{"XDG_RUNTIME_DIR": "/run/user/42"}), io.Discard); err == nil {
		t.Fatal("expected error for relative org root")
	}
}
