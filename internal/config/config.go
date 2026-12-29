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
	DataDir         string
	IndexDir        string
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
	fs.StringVar(&cfg.DataDir, "data-dir", "", "raw business data directory")
	fs.StringVar(&cfg.IndexDir, "index-dir", "", "derived index directory")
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

	// Raw data root and derived index root (D129): flags > env > XDG defaults.
	if cfg.DataDir == "" {
		cfg.DataDir = getenv("MEMO_DATA_DIR")
	}
	if cfg.IndexDir == "" {
		cfg.IndexDir = getenv("MEMO_INDEX_DIR")
	}
	if cfg.DataDir == "" {
		if xdg := getenv("XDG_DATA_HOME"); xdg != "" {
			cfg.DataDir = filepath.Join(xdg, "memo")
		} else if home := getenv("HOME"); home != "" {
			cfg.DataDir = filepath.Join(home, ".local", "share", "memo")
		} else {
			return Config{}, errors.New("cannot determine data directory: set MEMO_DATA_DIR or HOME")
		}
	}
	if cfg.IndexDir == "" {
		if xdg := getenv("XDG_CACHE_HOME"); xdg != "" {
			cfg.IndexDir = filepath.Join(xdg, "memo", "index")
		} else if home := getenv("HOME"); home != "" {
			cfg.IndexDir = filepath.Join(home, ".cache", "memo", "index")
		} else {
			return Config{}, errors.New("cannot determine index directory: set MEMO_INDEX_DIR or HOME")
		}
	}
	if !filepath.IsAbs(cfg.DataDir) {
		return Config{}, fmt.Errorf("data directory must be absolute: %q", cfg.DataDir)
	}
	if !filepath.IsAbs(cfg.IndexDir) {
		return Config{}, fmt.Errorf("index directory must be absolute: %q", cfg.IndexDir)
	}

	if !filepath.IsAbs(cfg.RPCSocket) {
		return Config{}, fmt.Errorf("RPC socket path must be absolute: %q", cfg.RPCSocket)
	}
	if !filepath.IsAbs(cfg.LSPSocket) {
		return Config{}, fmt.Errorf("LSP socket path must be absolute: %q", cfg.LSPSocket)
	}
	return cfg, nil
}
