package config

import (
	"errors"
	"flag"
	"fmt"
	"io"
	"os"
	"path/filepath"
	"strconv"
)

const (
	DefaultMaxMessageBytes = 16 << 20
	defaultRPCSocketName   = "memo.sock"
	defaultLSPSocketName   = "lsp.sock"
)

// Config holds process configuration resolved from flags, environment and
// defaults.
type Config struct {
	RPCSocket       string
	LSPSocket       string
	MaxMessageBytes int64
}

// DefaultPaths returns the default socket paths derived from XDG_RUNTIME_DIR.
func DefaultPaths(xdgRuntimeDir string) (rpc, lsp string, err error) {
	if xdgRuntimeDir == "" {
		return "", "", errors.New("XDG_RUNTIME_DIR is not set and no socket override was provided")
	}
	dir := filepath.Join(xdgRuntimeDir, "memo")
	return filepath.Join(dir, defaultRPCSocketName), filepath.Join(dir, defaultLSPSocketName), nil
}

// Load resolves configuration with precedence:
// 1. command-line flags --rpc-socket and --lsp-socket
// 2. environment variables MEMO_RPC_SOCKET and MEMO_LSP_SOCKET
// 3. default ${XDG_RUNTIME_DIR}/memo/memo.sock and lsp.sock
func Load(args []string, getenv func(string) string, stderr io.Writer) (Config, error) {
	if getenv == nil {
		getenv = os.Getenv
	}
	if stderr == nil {
		stderr = io.Discard
	}

	var cfg Config
	fs := flag.NewFlagSet("memo", flag.ContinueOnError)
	fs.SetOutput(stderr)
	fs.StringVar(&cfg.RPCSocket, "rpc-socket", "", "Memo RPC Unix socket path")
	fs.StringVar(&cfg.LSPSocket, "lsp-socket", "", "LSP Unix socket path")
	fs.Int64Var(&cfg.MaxMessageBytes, "max-message-bytes", 0, "maximum JSON-RPC message size in bytes")
	if err := fs.Parse(args); err != nil {
		return Config{}, err
	}
	if fs.NArg() > 0 {
		return Config{}, fmt.Errorf("unexpected positional arguments: %v", fs.Args())
	}

	defRPC, defLSP, defErr := DefaultPaths(getenv("XDG_RUNTIME_DIR"))
	if cfg.RPCSocket == "" {
		cfg.RPCSocket = getenv("MEMO_RPC_SOCKET")
	}
	if cfg.LSPSocket == "" {
		cfg.LSPSocket = getenv("MEMO_LSP_SOCKET")
	}
	if cfg.RPCSocket == "" {
		if defErr != nil {
			return Config{}, defErr
		}
		cfg.RPCSocket = defRPC
	}
	if cfg.LSPSocket == "" {
		if defErr != nil {
			return Config{}, defErr
		}
		cfg.LSPSocket = defLSP
	}

	if cfg.MaxMessageBytes == 0 {
		if v := getenv("MEMO_MAX_MESSAGE_BYTES"); v != "" {
			n, err := strconv.ParseInt(v, 10, 64)
			if err != nil || n <= 0 {
				return Config{}, fmt.Errorf("invalid MEMO_MAX_MESSAGE_BYTES %q", v)
			}
			cfg.MaxMessageBytes = n
		} else {
			cfg.MaxMessageBytes = DefaultMaxMessageBytes
		}
	}
	if cfg.MaxMessageBytes < 0 {
		return Config{}, fmt.Errorf("max-message-bytes must be positive")
	}

	if !filepath.IsAbs(cfg.RPCSocket) {
		return Config{}, fmt.Errorf("RPC socket path must be absolute: %q", cfg.RPCSocket)
	}
	if !filepath.IsAbs(cfg.LSPSocket) {
		return Config{}, fmt.Errorf("LSP socket path must be absolute: %q", cfg.LSPSocket)
	}
	return cfg, nil
}
