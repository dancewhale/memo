package index

import (
	"context"
	"crypto/sha256"
	"encoding/hex"
	"os"

	"memo/internal/model"
	"memo/internal/org"
)

// SourceInput is one file content to index.
type SourceInput struct {
	AccessPath string
	RealPath   string
	Content    []byte
}

// Service coordinates parsing and index storage (D78, D81, D126).
type Service struct {
	store Store
}

// NewService wraps a Store with parse-and-commit operations.
func NewService(store Store) *Service {
	return &Service{store: store}
}

// Store returns the underlying Store.
func (s *Service) Store() Store { return s.store }

// Update parses content and atomically replaces the file's index records.
// On parse failure the last successful index is retained and marked stale.
func (s *Service) Update(ctx context.Context, in SourceInput) (model.File, error) {
	if err := ctx.Err(); err != nil {
		return model.File{}, err
	}
	if in.RealPath == "" {
		in.RealPath = in.AccessPath
	}
	if in.AccessPath == "" {
		in.AccessPath = in.RealPath
	}
	doc, err := org.Parse(in.RealPath, in.Content)
	if err != nil {
		sum := sha256.Sum256(in.Content)
		_ = s.store.MarkStale(ctx, in.RealPath, in.AccessPath, hex.EncodeToString(sum[:]), err.Error())
		return model.File{}, err
	}
	data := convertDocument(in.AccessPath, in.RealPath, doc)
	return s.store.ApplyFile(ctx, data)
}

// UpdateFile reads path from disk and indexes it.
func (s *Service) UpdateFile(ctx context.Context, accessPath, realPath string) (model.File, error) {
	if realPath == "" {
		realPath = accessPath
	}
	if accessPath == "" {
		accessPath = realPath
	}
	content, err := os.ReadFile(realPath)
	if err != nil {
		_ = s.store.MarkStale(ctx, realPath, accessPath, "", err.Error())
		return model.File{}, err
	}
	return s.Update(ctx, SourceInput{AccessPath: accessPath, RealPath: realPath, Content: content})
}

// Remove removes a confirmed-deleted source from the index.
func (s *Service) Remove(ctx context.Context, realPath string) error {
	return s.store.DeleteFile(ctx, realPath)
}

// Dataset loads the current index snapshot.
func (s *Service) Dataset(ctx context.Context) (*model.Dataset, error) {
	return s.store.LoadDataset(ctx)
}

// Files lists indexed/known source files.
func (s *Service) Files(ctx context.Context) ([]model.File, error) {
	return s.store.Files(ctx)
}

// Coverage summarizes index freshness for all sources or a real-path scope.
func (s *Service) Coverage(ctx context.Context, scope []string) (model.Coverage, error) {
	if len(scope) > 0 {
		cov := model.Coverage{State: model.CoverageComplete}
		for _, path := range scope {
			f, ok, err := s.store.GetFile(ctx, path)
			if err != nil {
				return model.Coverage{}, err
			}
			if !ok {
				cov.IncompleteSources = append(cov.IncompleteSources, model.SourceIssue{
					RealPath: path,
					Status:   model.StatusError,
					Reason:   "not indexed",
				})
				continue
			}
			if f.Status != model.StatusIndexed {
				reason := f.StaleReason
				if reason == "" {
					reason = "index is not current"
				}
				cov.IncompleteSources = append(cov.IncompleteSources, model.SourceIssue{
					RealPath: path,
					Status:   f.Status,
					Reason:   reason,
				})
			}
		}
		if len(cov.IncompleteSources) > 0 {
			cov.State = model.CoveragePartial
		}
		return cov, nil
	}

	files, err := s.store.Files(ctx)
	if err != nil {
		return model.Coverage{}, err
	}
	if len(files) == 0 {
		return model.Coverage{State: model.CoverageNotReady}, nil
	}
	cov := model.Coverage{State: model.CoverageComplete}
	for _, f := range files {
		if f.Status != model.StatusIndexed {
			reason := f.StaleReason
			if reason == "" {
				reason = "index is not current"
			}
			cov.IncompleteSources = append(cov.IncompleteSources, model.SourceIssue{
				RealPath: f.RealPath,
				Status:   f.Status,
				Reason:   reason,
			})
		}
	}
	if len(cov.IncompleteSources) > 0 {
		cov.State = model.CoveragePartial
	}
	return cov, nil
}
