// Package index implements the unified node index prototype (D126): storage
// interface, in-memory and SQLite implementations, per-file transactional
// replacement, stale retention and coverage aggregation.
package index

import (
	"context"

	"memo/internal/model"
)

// IndexedFile is the complete logical output for one source file.
type IndexedFile struct {
	File  model.File
	Nodes []model.Node
	Links []model.Link
}

// Store is the persistence interface for the unified node index.
type Store interface {
	// ApplyFile atomically replaces all records produced by one file and
	// commits its content hash and index version.
	ApplyFile(ctx context.Context, data IndexedFile) (model.File, error)
	// DeleteFile removes a confirmed-deleted source.
	DeleteFile(ctx context.Context, realPath string) error
	// MarkStale keeps the last successful index data and marks the source
	// stale (parse failure or update error).
	MarkStale(ctx context.Context, realPath, accessPath, contentHash, reason string) error
	GetFile(ctx context.Context, realPath string) (model.File, bool, error)
	Files(ctx context.Context) ([]model.File, error)
	// LoadDataset returns a consistent snapshot ordered deterministically.
	LoadDataset(ctx context.Context) (*model.Dataset, error)
	// ApplyRecord stores/replaces one independent business raw record.
	ApplyRecord(ctx context.Context, rec model.Record) error
	DeleteRecord(ctx context.Context, domain, id string) error
	GetRecord(ctx context.Context, domain, id string) (model.Record, bool, error)
	Close() error
}
