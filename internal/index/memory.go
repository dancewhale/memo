package index

import (
	"context"
	"sort"
	"sync"

	"memo/internal/model"
)

// MemoryStore is the in-memory Store implementation for tests and S2.
type MemoryStore struct {
	mu         sync.RWMutex
	files      map[string]*memoryFile
	records    map[recordKey]model.Record
	nextFileID int64
	nextNodeID int64
	nextLinkID int64
}

type recordKey struct{ domain, id string }

type memoryFile struct {
	file  model.File
	nodes []model.Node
	links []model.Link
}

// NewMemoryStore creates an empty in-memory index store.
func NewMemoryStore() *MemoryStore {
	return &MemoryStore{files: make(map[string]*memoryFile), records: make(map[recordKey]model.Record)}
}

func (m *MemoryStore) ApplyFile(ctx context.Context, data IndexedFile) (model.File, error) {
	if err := ctx.Err(); err != nil {
		return model.File{}, err
	}
	m.mu.Lock()
	defer m.mu.Unlock()

	file := data.File
	file.Status = model.StatusIndexed
	file.StaleReason = ""
	if existing, ok := m.files[file.RealPath]; ok {
		file.ID = existing.file.ID
		file.IndexVersion = existing.file.IndexVersion + 1
	} else {
		m.nextFileID++
		file.ID = m.nextFileID
		file.IndexVersion = 1
	}
	nodes := make([]model.Node, len(data.Nodes))
	for i, n := range data.Nodes {
		m.nextNodeID++
		n.ID = m.nextNodeID
		n.FileID = file.ID
		n.ChildSeqs = append([]int(nil), n.ChildSeqs...)
		n.Tags = append([]string(nil), n.Tags...)
		n.Properties = append([]model.Property(nil), n.Properties...)
		n.LogEvents = cloneLogEvents(n.LogEvents)
		n.Planning = clonePlanning(n.Planning)
		nodes[i] = n
	}
	links := make([]model.Link, len(data.Links))
	for i, l := range data.Links {
		m.nextLinkID++
		l.ID = m.nextLinkID
		l.FileID = file.ID
		links[i] = l
	}
	m.files[file.RealPath] = &memoryFile{file: file, nodes: nodes, links: links}
	return file, nil
}

func (m *MemoryStore) DeleteFile(ctx context.Context, realPath string) error {
	if err := ctx.Err(); err != nil {
		return err
	}
	m.mu.Lock()
	defer m.mu.Unlock()
	delete(m.files, realPath)
	return nil
}

func (m *MemoryStore) MarkStale(ctx context.Context, realPath, accessPath, contentHash, reason string) error {
	if err := ctx.Err(); err != nil {
		return err
	}
	m.mu.Lock()
	defer m.mu.Unlock()
	if existing, ok := m.files[realPath]; ok {
		existing.file.Status = model.StatusStale
		existing.file.StaleReason = reason
		if existing.file.ContentHash == "" {
			existing.file.ContentHash = contentHash
		}
		if existing.file.AccessPath == "" {
			existing.file.AccessPath = accessPath
		}
		return nil
	}
	m.nextFileID++
	if accessPath == "" {
		accessPath = realPath
	}
	m.files[realPath] = &memoryFile{file: model.File{
		ID:          m.nextFileID,
		AccessPath:  accessPath,
		RealPath:    realPath,
		ContentHash: contentHash,
		Status:      model.StatusStale,
		StaleReason: reason,
	}}
	return nil
}

func (m *MemoryStore) GetFile(ctx context.Context, realPath string) (model.File, bool, error) {
	if err := ctx.Err(); err != nil {
		return model.File{}, false, err
	}
	m.mu.RLock()
	defer m.mu.RUnlock()
	entry, ok := m.files[realPath]
	if !ok {
		return model.File{}, false, nil
	}
	return entry.file, true, nil
}

func (m *MemoryStore) Files(ctx context.Context) ([]model.File, error) {
	if err := ctx.Err(); err != nil {
		return nil, err
	}
	m.mu.RLock()
	defer m.mu.RUnlock()
	return m.sortedFilesLocked(), nil
}

func (m *MemoryStore) sortedFilesLocked() []model.File {
	paths := make([]string, 0, len(m.files))
	for p := range m.files {
		paths = append(paths, p)
	}
	sort.Strings(paths)
	out := make([]model.File, 0, len(paths))
	for _, p := range paths {
		out = append(out, m.files[p].file)
	}
	return out
}

func (m *MemoryStore) LoadDataset(ctx context.Context) (*model.Dataset, error) {
	if err := ctx.Err(); err != nil {
		return nil, err
	}
	m.mu.RLock()
	defer m.mu.RUnlock()
	paths := make([]string, 0, len(m.files))
	for p := range m.files {
		paths = append(paths, p)
	}
	sort.Strings(paths)
	ds := &model.Dataset{Files: []model.File{}, Nodes: []model.Node{}, Links: []model.Link{}, Records: []model.Record{}}
	for _, p := range paths {
		entry := m.files[p]
		ds.Files = append(ds.Files, entry.file)
		for _, n := range entry.nodes {
			clone := n
			clone.ChildSeqs = append([]int(nil), n.ChildSeqs...)
			clone.Tags = append([]string(nil), n.Tags...)
			clone.Properties = append([]model.Property(nil), n.Properties...)
			clone.LogEvents = cloneLogEvents(n.LogEvents)
			clone.Planning = clonePlanning(n.Planning)
			ds.Nodes = append(ds.Nodes, clone)
		}
		ds.Links = append(ds.Links, entry.links...)
	}
	for _, rec := range m.sortedRecordsLocked() {
		rec.Data = append([]byte(nil), rec.Data...)
		ds.Records = append(ds.Records, rec)
	}
	return ds, nil
}

func (m *MemoryStore) sortedRecordsLocked() []model.Record {
	out := make([]model.Record, 0, len(m.records))
	for _, rec := range m.records {
		out = append(out, rec)
	}
	sort.Slice(out, func(i, j int) bool {
		if out[i].Domain != out[j].Domain {
			return out[i].Domain < out[j].Domain
		}
		return out[i].ID < out[j].ID
	})
	return out
}

func (m *MemoryStore) ApplyRecord(ctx context.Context, rec model.Record) error {
	if err := ctx.Err(); err != nil {
		return err
	}
	m.mu.Lock()
	defer m.mu.Unlock()
	rec.Data = append([]byte(nil), rec.Data...)
	m.records[recordKey{rec.Domain, rec.ID}] = rec
	return nil
}

func (m *MemoryStore) DeleteRecord(ctx context.Context, domain, id string) error {
	if err := ctx.Err(); err != nil {
		return err
	}
	m.mu.Lock()
	defer m.mu.Unlock()
	delete(m.records, recordKey{domain, id})
	return nil
}

func (m *MemoryStore) GetRecord(ctx context.Context, domain, id string) (model.Record, bool, error) {
	if err := ctx.Err(); err != nil {
		return model.Record{}, false, err
	}
	m.mu.RLock()
	defer m.mu.RUnlock()
	rec, ok := m.records[recordKey{domain, id}]
	if !ok {
		return model.Record{}, false, nil
	}
	rec.Data = append([]byte(nil), rec.Data...)
	return rec, true, nil
}

func (m *MemoryStore) Close() error { return nil }

func cloneLogEvents(in []model.LogEvent) []model.LogEvent {
	if in == nil {
		return nil
	}
	out := make([]model.LogEvent, len(in))
	for i, e := range in {
		if e.EndTimestamp != nil {
			t := *e.EndTimestamp
			e.EndTimestamp = &t
		}
		out[i] = e
	}
	return out
}

func clonePlanning(in model.Planning) model.Planning {
	return model.Planning{
		Scheduled: append([]model.Timestamp(nil), in.Scheduled...),
		Deadline:  append([]model.Timestamp(nil), in.Deadline...),
		Closed:    append([]model.Timestamp(nil), in.Closed...),
	}
}
