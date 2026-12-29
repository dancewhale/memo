// Package raw implements the S5 raw business record store (D129):
// records/<domain>/<id>.json with per-record monotonic versions and
// content-addressed immutable blobs under blobs/sha256/<hash>.
package raw

import (
	"crypto/sha256"
	"encoding/hex"
	"encoding/json"
	"errors"
	"fmt"
	"os"
	"path/filepath"
	"sort"
	"strings"
)

// Version is a per-record monotonically increasing integer version.
type Version int64

// Domain is a raw record domain (e.g. "sessions").
type Domain string

// RecordID identifies one record within a domain.
type RecordID string

// ContentHash is a lowercase SHA-256 hex digest.
type ContentHash string

// Record is a raw record with its version and content.
type Record struct {
	Domain  Domain
	ID      RecordID
	Version Version
	Data    []byte
}

// RecordMeta is returned by Enumerate.
type RecordMeta struct {
	Domain  Domain
	ID      RecordID
	Version Version
}

// Store is the raw record and blob storage interface (D129).
type Store interface {
	Get(domain Domain, id RecordID) (Record, error)
	Put(domain Domain, id RecordID, expected *Version, data []byte) (Version, error)
	Enumerate(domain Domain) ([]RecordMeta, error)
	PutBlob(data []byte) (ContentHash, error)
	GetBlob(hash ContentHash) ([]byte, error)
}

var (
	ErrNotFound        = errors.New("raw: record or blob not found")
	ErrVersionConflict = errors.New("raw: version conflict")
	ErrInvalidID       = errors.New("raw: invalid domain or record ID")
)

// FileStore stores raw records and blobs under a data root directory.
type FileStore struct {
	root string
}

type envelope struct {
	Version Version `json:"version"`
	Data    []byte  `json:"data"`
}

// OpenFileStore creates a FileStore rooted at dataDir. The directory is
// created with 0700 if missing.
func OpenFileStore(dataDir string) (*FileStore, error) {
	if dataDir == "" {
		return nil, errors.New("raw: empty data directory")
	}
	if err := os.MkdirAll(dataDir, 0o700); err != nil {
		return nil, err
	}
	if err := os.MkdirAll(filepath.Join(dataDir, "records"), 0o700); err != nil {
		return nil, err
	}
	if err := os.MkdirAll(filepath.Join(dataDir, "blobs", "sha256"), 0o700); err != nil {
		return nil, err
	}
	return &FileStore{root: dataDir}, nil
}

// Root returns the data root directory.
func (s *FileStore) Root() string { return s.root }

func validSegment(s string) bool {
	if s == "" || strings.ContainsAny(s, "/\\\x00") || s == "." || s == ".." {
		return false
	}
	return true
}

func (s *FileStore) recordPath(domain Domain, id RecordID) (string, error) {
	d := string(domain)
	i := string(id)
	if !validSegment(d) || !validSegment(i) {
		return "", ErrInvalidID
	}
	return filepath.Join(s.root, "records", d, i+".json"), nil
}

// Get reads one raw record.
func (s *FileStore) Get(domain Domain, id RecordID) (Record, error) {
	path, err := s.recordPath(domain, id)
	if err != nil {
		return Record{}, err
	}
	content, err := os.ReadFile(path)
	if err != nil {
		if errors.Is(err, os.ErrNotExist) {
			return Record{}, ErrNotFound
		}
		return Record{}, err
	}
	var env envelope
	if err := json.Unmarshal(content, &env); err != nil {
		return Record{}, fmt.Errorf("raw: corrupt record %s/%s: %w", domain, id, err)
	}
	return Record{Domain: domain, ID: id, Version: env.Version, Data: env.Data}, nil
}

// Put atomically writes a record with the next version. When expected is
// non-nil the current version (or existence) must match it.
func (s *FileStore) Put(domain Domain, id RecordID, expected *Version, data []byte) (Version, error) {
	path, err := s.recordPath(domain, id)
	if err != nil {
		return 0, err
	}
	current := Version(0)
	exists := false
	if content, err := os.ReadFile(path); err == nil {
		exists = true
		var env envelope
		if err := json.Unmarshal(content, &env); err != nil {
			return 0, fmt.Errorf("raw: corrupt record %s/%s: %w", domain, id, err)
		}
		current = env.Version
	} else if !errors.Is(err, os.ErrNotExist) {
		return 0, err
	}
	if expected != nil {
		if !exists || current != *expected {
			return 0, ErrVersionConflict
		}
	}
	next := current + 1
	cp := make([]byte, len(data))
	copy(cp, data)
	env := envelope{Version: next, Data: cp}
	encoded, err := json.Marshal(env)
	if err != nil {
		return 0, err
	}
	dir := filepath.Dir(path)
	if err := os.MkdirAll(dir, 0o700); err != nil {
		return 0, err
	}
	if err := atomicWriteFile(dir, path, encoded, 0o600); err != nil {
		return 0, err
	}
	return next, nil
}

// Enumerate lists all records in domain with their versions. Any read or
// parse failure returns an error so callers never treat a partial listing
// as complete (D80).
func (s *FileStore) Enumerate(domain Domain) ([]RecordMeta, error) {
	if !validSegment(string(domain)) {
		return nil, ErrInvalidID
	}
	dir := filepath.Join(s.root, "records", string(domain))
	entries, err := os.ReadDir(dir)
	if err != nil {
		if errors.Is(err, os.ErrNotExist) {
			return []RecordMeta{}, nil
		}
		return nil, err
	}
	metas := make([]RecordMeta, 0, len(entries))
	for _, entry := range entries {
		if entry.IsDir() || !strings.HasSuffix(entry.Name(), ".json") {
			continue
		}
		id := RecordID(strings.TrimSuffix(entry.Name(), ".json"))
		rec, err := s.Get(domain, id)
		if err != nil {
			return nil, err
		}
		metas = append(metas, RecordMeta{Domain: domain, ID: id, Version: rec.Version})
	}
	sort.Slice(metas, func(i, j int) bool { return metas[i].ID < metas[j].ID })
	return metas, nil
}

// PutBlob stores data content-addressed under blobs/sha256/<hash> and
// returns the hash. Writing an already stored blob is a no-op.
func (s *FileStore) PutBlob(data []byte) (ContentHash, error) {
	sum := sha256.Sum256(data)
	hash := ContentHash(hex.EncodeToString(sum[:]))
	path := filepath.Join(s.root, "blobs", "sha256", string(hash))
	if _, err := os.Stat(path); err == nil {
		return hash, nil
	}
	dir := filepath.Join(s.root, "blobs", "sha256")
	if err := os.MkdirAll(dir, 0o700); err != nil {
		return "", err
	}
	if err := atomicWriteFile(dir, path, data, 0o400); err != nil {
		return "", err
	}
	return hash, nil
}

// GetBlob reads a content-addressed blob.
func (s *FileStore) GetBlob(hash ContentHash) ([]byte, error) {
	if !validSegment(string(hash)) {
		return nil, ErrNotFound
	}
	data, err := os.ReadFile(filepath.Join(s.root, "blobs", "sha256", string(hash)))
	if err != nil {
		if errors.Is(err, os.ErrNotExist) {
			return nil, ErrNotFound
		}
		return nil, err
	}
	return data, nil
}

// atomicWriteFile writes content to a temp file in dir, fsyncs and renames.
func atomicWriteFile(dir, path string, data []byte, mode os.FileMode) error {
	tmp, err := os.CreateTemp(dir, ".tmp-*")
	if err != nil {
		return err
	}
	name := tmp.Name()
	cleanup := func() {
		tmp.Close()
		os.Remove(name)
	}
	if err := tmp.Chmod(mode); err != nil {
		cleanup()
		return err
	}
	if _, err := tmp.Write(data); err != nil {
		cleanup()
		return err
	}
	if err := tmp.Sync(); err != nil {
		cleanup()
		return err
	}
	if err := tmp.Close(); err != nil {
		os.Remove(name)
		return err
	}
	if err := os.Rename(name, path); err != nil {
		os.Remove(name)
		return err
	}
	if d, err := os.Open(dir); err == nil {
		_ = d.Sync()
		_ = d.Close()
	}
	return nil
}
