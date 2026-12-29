package config

import (
	"io"
	"path/filepath"
	"testing"
)

func env(m map[string]string) func(string) string {
	return func(k string) string { return m[k] }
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
