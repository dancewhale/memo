package socket

import (
	"errors"
	"fmt"
	"net"
	"os"
	"path/filepath"
	"syscall"
	"time"
)

// ErrAlreadyRunning is returned when the socket path is already served by an
// active process.
var ErrAlreadyRunning = errors.New("socket: another instance is already listening")

// Listener owns a Unix domain socket that it created. Close removes the
// socket file only if it is still the one this listener created.
type Listener struct {
	*net.UnixListener
	path string
	info os.FileInfo
}

// Listen creates a Unix socket listener with the D122/D123 rules:
// parent directory 0700, socket 0600, refuse when an active instance exists,
// clean up stale sockets, and never remove non-socket or inaccessible paths.
func Listen(path string) (*Listener, error) {
	if !filepath.IsAbs(path) {
		return nil, fmt.Errorf("socket path must be absolute: %q", path)
	}
	dir := filepath.Dir(path)
	if err := os.MkdirAll(dir, 0o700); err != nil {
		return nil, fmt.Errorf("create socket directory: %w", err)
	}
	if fi, err := os.Stat(dir); err != nil {
		return nil, fmt.Errorf("stat socket directory: %w", err)
	} else if !fi.IsDir() {
		return nil, fmt.Errorf("socket directory is not a directory: %s", dir)
	}

	if fi, err := os.Lstat(path); err == nil {
		if fi.Mode()&os.ModeSocket == 0 {
			return nil, fmt.Errorf("socket path exists and is not a socket: %s", path)
		}
		conn, dialErr := net.DialTimeout("unix", path, 500*time.Millisecond)
		if dialErr == nil {
			conn.Close()
			return nil, fmt.Errorf("%w: %s", ErrAlreadyRunning, path)
		}
		if !isStaleDialError(dialErr) {
			return nil, fmt.Errorf("check existing socket %s: %w", path, dialErr)
		}
		if err := os.Remove(path); err != nil && !os.IsNotExist(err) {
			return nil, fmt.Errorf("remove stale socket %s: %w", path, err)
		}
	} else if !os.IsNotExist(err) {
		return nil, fmt.Errorf("stat socket path: %w", err)
	}

	addr := &net.UnixAddr{Name: path, Net: "unix"}
	unixLn, err := net.ListenUnix("unix", addr)
	if err != nil {
		return nil, fmt.Errorf("listen on %s: %w", path, err)
	}
	// We manage socket removal ourselves to avoid deleting a path that was
	// replaced by another process.
	unixLn.SetUnlinkOnClose(false)
	if err := os.Chmod(path, 0o600); err != nil {
		unixLn.Close()
		os.Remove(path)
		return nil, fmt.Errorf("chmod socket %s: %w", path, err)
	}
	info, err := os.Lstat(path)
	if err != nil {
		unixLn.Close()
		os.Remove(path)
		return nil, fmt.Errorf("stat created socket: %w", err)
	}
	return &Listener{UnixListener: unixLn, path: path, info: info}, nil
}

func isStaleDialError(err error) bool {
	if errors.Is(err, syscall.ECONNREFUSED) {
		return true
	}
	if errors.Is(err, os.ErrNotExist) {
		// Socket disappeared between lstat and dial; safe to create.
		return true
	}
	return false
}

// Path returns the socket path.
func (l *Listener) Path() string { return l.path }

// Close closes the listener and removes the socket only if it is still the
// one created by this listener.
func (l *Listener) Close() error {
	var closeErr error
	if l.UnixListener != nil {
		closeErr = l.UnixListener.Close()
	}
	if cur, err := os.Lstat(l.path); err == nil {
		if l.info != nil && os.SameFile(l.info, cur) {
			if err := os.Remove(l.path); err != nil && !os.IsNotExist(err) && closeErr == nil {
				closeErr = err
			}
		}
	}
	return closeErr
}
