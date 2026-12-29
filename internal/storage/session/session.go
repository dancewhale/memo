// Package session stores AI session raw records on top of the raw record store
// (D76, D129): session entries as JSONL, immutable material snapshots as
// content-addressed blobs, and human conclusions as separately versioned raw
// records. Concrete model/message fields remain open per A1.
package session

import (
	"encoding/json"
	"errors"
	"strings"

	"memo/internal/storage/raw"
)

const (
	DomainSessions    raw.Domain = "sessions"
	DomainConclusions raw.Domain = "session-conclusions"
)

// MaterialRef references an immutable material snapshot in submitted order.
type MaterialRef struct {
	Order      int    `json:"order"`
	BlobHash   string `json:"blobHash"`
	SourcePath string `json:"sourcePath,omitempty"`
	Range      string `json:"range,omitempty"`
}

// Entry is one JSONL line in a session raw record.
type Entry struct {
	Seq          int           `json:"seq"`
	SubmissionID string        `json:"submissionId,omitempty"`
	Type         string        `json:"type"` // user-input or raw-reply
	Text         string        `json:"text,omitempty"`
	Materials    []MaterialRef `json:"materials,omitempty"`
}

// Store implements session raw record persistence using raw.Store.
type Store struct {
	raw raw.Store
}

// NewStore creates a session store over a raw record store.
func NewStore(r raw.Store) *Store { return &Store{raw: r} }

// StoreMaterial stores an immutable material snapshot and returns its hash.
func (s *Store) StoreMaterial(content []byte) (raw.ContentHash, error) {
	return s.raw.PutBlob(content)
}

// GetMaterial reads an immutable material snapshot by hash.
func (s *Store) GetMaterial(hash raw.ContentHash) ([]byte, error) {
	return s.raw.GetBlob(hash)
}

// Load returns the ordered entries and raw version of a session, or empty
// entries and version 0 when the session does not exist.
func (s *Store) Load(id raw.RecordID) ([]Entry, raw.Version, error) {
	rec, err := s.raw.Get(DomainSessions, id)
	if errors.Is(err, raw.ErrNotFound) {
		return []Entry{}, 0, nil
	}
	if err != nil {
		return nil, 0, err
	}
	var entries []Entry
	for _, line := range strings.Split(strings.TrimSpace(string(rec.Data)), "\n") {
		if strings.TrimSpace(line) == "" {
			continue
		}
		var e Entry
		if err := json.Unmarshal([]byte(line), &e); err != nil {
			return nil, 0, err
		}
		entries = append(entries, e)
	}
	if entries == nil {
		entries = []Entry{}
	}
	return entries, rec.Version, nil
}

// Append atomically appends an entry to the session JSONL raw record. Seq is
// assigned sequentially when zero; MaterialRef orders are preserved.
func (s *Store) Append(id raw.RecordID, entry Entry) (raw.Version, error) {
	entries, version, err := s.Load(id)
	if err != nil {
		return 0, err
	}
	if entry.Seq == 0 {
		entry.Seq = len(entries) + 1
	}
	line, err := json.Marshal(entry)
	if err != nil {
		return 0, err
	}
	var data []byte
	if version > 0 {
		rec, err := s.raw.Get(DomainSessions, id)
		if err != nil {
			return 0, err
		}
		data = append(data, rec.Data...)
		if len(data) > 0 && data[len(data)-1] != '\n' {
			data = append(data, '\n')
		}
		exp := version
		data = append(data, line...)
		data = append(data, '\n')
		return s.raw.Put(DomainSessions, id, &exp, data)
	}
	data = append(line, '\n')
	return s.raw.Put(DomainSessions, id, nil, data)
}

// PutConclusion stores a new version of the human conclusion separately from
// raw replies. expected may be nil for the first write; subsequent edits
// should pass the current version for conflict detection.
func (s *Store) PutConclusion(id raw.RecordID, content []byte, expected *raw.Version) (raw.Version, error) {
	return s.raw.Put(DomainConclusions, id, expected, content)
}

// GetConclusion returns the current human conclusion and its version.
func (s *Store) GetConclusion(id raw.RecordID) ([]byte, raw.Version, error) {
	rec, err := s.raw.Get(DomainConclusions, id)
	if err != nil {
		return nil, 0, err
	}
	return rec.Data, rec.Version, nil
}
