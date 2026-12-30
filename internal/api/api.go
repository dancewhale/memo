// Package api wires prototype Memo RPC business methods (S5 integration).
// Method names and fields are provisional prototypes; final RPC encoding is
// still open per D128/D129.
package api

import (
	"context"
	"encoding/json"
	"errors"
	"os"
	"strings"
	"sync"
	"time"

	"memo/internal/adapter"
	"memo/internal/app"
	"memo/internal/document"
	"memo/internal/domain/content"
	"memo/internal/domain/journal"
	"memo/internal/domain/outline"
	"memo/internal/domain/relation"
	"memo/internal/domain/search"
	"memo/internal/domain/task"
	"memo/internal/domain/timeline"
	"memo/internal/index"
	"memo/internal/jsonrpc"
	"memo/internal/model"
	"memo/internal/org"
	"memo/internal/storage/raw"
	"memo/internal/storage/session"
	"memo/internal/transport/rpc"
)

// Options configures the API server.
type Options struct {
	Document   *document.Service
	Index      *index.Manager
	App        *app.App
	Raw        raw.Store
	Scanner    adapter.OrgScanner
	OrgRoots   []string
	RawDomains []string
}

// Server registers business RPC methods and runs periodic index sync.
type Server struct {
	docs       *document.Service
	idx        *index.Manager
	app        *app.App
	raw        raw.Store
	scanner    adapter.OrgScanner
	orgRoots   []string
	rawDomains []string
	syncMu     sync.Mutex
}

// New creates an API server.
func New(opts Options) *Server {
	scanner := opts.Scanner
	if scanner == nil {
		scanner = adapter.NewWalkOrgScanner()
	}
	return &Server{
		docs:       opts.Document,
		idx:        opts.Index,
		app:        opts.App,
		raw:        opts.Raw,
		scanner:    scanner,
		orgRoots:   append([]string(nil), opts.OrgRoots...),
		rawDomains: append([]string(nil), opts.RawDomains...),
	}
}

// Register installs prototype business methods on an RPC server.
func (s *Server) Register(r *rpc.Server) {
	r.Register("memo/query/outline", s.handleOutline)
	r.Register("memo/query/tasks", s.handleTasks)
	r.Register("memo/query/timeline", s.handleTimeline)
	r.Register("memo/query/coverage", s.handleCoverage)
	r.Register("memo/query/relations", s.handleRelations)
	r.Register("memo/query/search", s.handleSearch)
	r.Register("memo/query/journals", s.handleJournals)
	r.Register("memo/query/record", s.handleRecord)
	r.Register("memo/query/nodes", s.handleNodes)
	r.Register("memo/session/list", s.handleSessionList)
	r.Register("memo/session/load", s.handleSessionLoad)
	r.Register("memo/session/conclude", s.handleSessionConclude)
	r.Register("memo/index/sync", s.handleIndexSync)
	r.Register("memo/index/rebuild", s.handleIndexRebuild)
	r.Register("memo/modify", s.handleModify)
	r.Register("memo/modifyBatch", s.handleModifyBatch)
	r.Register("memo/diff", s.handleDiff)
}

func decodeParams(params json.RawMessage, v interface{}) error {
	if len(params) == 0 || string(params) == "null" {
		return nil
	}
	return json.Unmarshal(params, v)
}

func emptyDataset() *model.Dataset {
	return &model.Dataset{
		Files:   []model.File{},
		Nodes:   []model.Node{},
		Links:   []model.Link{},
		Records: []model.Record{},
	}
}

func (s *Server) snapshot(ctx context.Context) (*model.Dataset, model.Coverage, error) {
	cov, err := s.idx.Coverage(ctx, nil)
	if err != nil {
		return nil, model.Coverage{}, err
	}
	if cov.State == model.CoverageNotReady {
		return emptyDataset(), cov, nil
	}
	ds, err := s.idx.Dataset(ctx)
	if errors.Is(err, index.ErrIndexNotReady) {
		cov.State = model.CoverageNotReady
		return emptyDataset(), cov, nil
	}
	if err != nil {
		return nil, model.Coverage{}, err
	}
	return ds, cov, nil
}

// OutlineResponse is the prototype outline query result.
type OutlineResponse struct {
	Outline  []outline.Node `json:"outline"`
	Coverage model.Coverage `json:"coverage"`
}

func (s *Server) handleOutline(ctx context.Context, conn *jsonrpc.Conn, params json.RawMessage) (interface{}, error) {
	ds, cov, err := s.snapshot(ctx)
	if err != nil {
		return nil, jsonrpc.NewError(jsonrpc.CodeInternalError, err.Error(), nil)
	}
	out := outline.Build(ds)
	if out == nil {
		out = []outline.Node{}
	}
	return OutlineResponse{Outline: out, Coverage: cov}, nil
}

// TasksResponse is the prototype tasks/projects query result.
type TasksResponse struct {
	Tasks             []task.TaskEntry    `json:"tasks"`
	TaskCandidates    []task.Entry        `json:"taskCandidates"`
	Projects          []task.ProjectEntry `json:"projects"`
	ProjectCandidates []task.Entry        `json:"projectCandidates"`
	ProjectTrees      []task.ProjectTree  `json:"projectTrees"`
	Diagnostics       []task.Diagnostic   `json:"diagnostics"`
	Coverage          model.Coverage      `json:"coverage"`
}

func (s *Server) handleTasks(ctx context.Context, conn *jsonrpc.Conn, params json.RawMessage) (interface{}, error) {
	ds, cov, err := s.snapshot(ctx)
	if err != nil {
		return nil, jsonrpc.NewError(jsonrpc.CodeInternalError, err.Error(), nil)
	}
	tix := task.Build(ds)
	resp := TasksResponse{
		Tasks: tix.Tasks, TaskCandidates: tix.TaskCandidates,
		Projects: tix.Projects, ProjectCandidates: tix.ProjectCandidates,
		ProjectTrees: tix.ProjectTrees, Diagnostics: tix.Diagnostics,
		Coverage: cov,
	}
	if resp.Tasks == nil {
		resp.Tasks = []task.TaskEntry{}
	}
	if resp.TaskCandidates == nil {
		resp.TaskCandidates = []task.Entry{}
	}
	if resp.Projects == nil {
		resp.Projects = []task.ProjectEntry{}
	}
	if resp.ProjectCandidates == nil {
		resp.ProjectCandidates = []task.Entry{}
	}
	if resp.ProjectTrees == nil {
		resp.ProjectTrees = []task.ProjectTree{}
	}
	if resp.Diagnostics == nil {
		resp.Diagnostics = []task.Diagnostic{}
	}
	return resp, nil
}

// TimelineResponse is the prototype timeline query result.
type TimelineResponse struct {
	Entries  []timeline.Entry `json:"entries"`
	Coverage model.Coverage   `json:"coverage"`
}

func (s *Server) handleTimeline(ctx context.Context, conn *jsonrpc.Conn, params json.RawMessage) (interface{}, error) {
	var p struct {
		Date         string `json:"date"`
		From         string `json:"from"`
		To           string `json:"to"`
		ProjectOrgID string `json:"projectOrgId"`
		TaskOrgID    string `json:"taskOrgId"`
		Tag          string `json:"tag"`
	}
	if err := decodeParams(params, &p); err != nil {
		return nil, jsonrpc.NewError(jsonrpc.CodeInvalidParams, err.Error(), nil)
	}
	ds, cov, err := s.snapshot(ctx)
	if err != nil {
		return nil, jsonrpc.NewError(jsonrpc.CodeInternalError, err.Error(), nil)
	}
	tix := task.Build(ds)
	tl := timeline.Build(ds, tix)
	entries := tl.Entries(timeline.Filter{
		Date: p.Date, From: p.From, To: p.To,
		ProjectOrgID: p.ProjectOrgID, TaskOrgID: p.TaskOrgID, Tag: p.Tag,
	})
	if entries == nil {
		entries = []timeline.Entry{}
	}
	return TimelineResponse{Entries: entries, Coverage: cov}, nil
}

// CoverageResponse is the prototype coverage query result.
type CoverageResponse struct {
	Coverage model.Coverage `json:"coverage"`
}

func (s *Server) handleCoverage(ctx context.Context, conn *jsonrpc.Conn, params json.RawMessage) (interface{}, error) {
	var p struct {
		Scope []string `json:"scope"`
	}
	if err := decodeParams(params, &p); err != nil {
		return nil, jsonrpc.NewError(jsonrpc.CodeInvalidParams, err.Error(), nil)
	}
	cov, err := s.idx.Coverage(ctx, p.Scope)
	if err != nil {
		return nil, jsonrpc.NewError(jsonrpc.CodeInternalError, err.Error(), nil)
	}
	return CoverageResponse{Coverage: cov}, nil
}

// RelationsResponse is the prototype semantic relation query result.
type RelationsResponse struct {
	Items    []relation.Item `json:"items"`
	Coverage model.Coverage  `json:"coverage"`
}

func (s *Server) handleRelations(ctx context.Context, conn *jsonrpc.Conn, params json.RawMessage) (interface{}, error) {
	var p struct {
		OrgID     string `json:"orgId"`
		Relation  string `json:"relation"`
		Direction string `json:"direction"`
	}
	if err := decodeParams(params, &p); err != nil {
		return nil, jsonrpc.NewError(jsonrpc.CodeInvalidParams, err.Error(), nil)
	}
	if p.OrgID == "" {
		return nil, jsonrpc.NewError(jsonrpc.CodeInvalidParams, "orgId is required", nil)
	}
	ds, cov, err := s.snapshot(ctx)
	if err != nil {
		return nil, jsonrpc.NewError(jsonrpc.CodeInternalError, err.Error(), nil)
	}
	items := relation.Query(ds, relation.QueryParams{OrgID: p.OrgID, Relation: p.Relation, Direction: p.Direction})
	if items == nil {
		items = []relation.Item{}
	}
	return RelationsResponse{Items: items, Coverage: cov}, nil
}

// SearchResponse is the prototype Saved search query result.
type SearchResponse struct {
	Items    []search.Item  `json:"items"`
	Coverage model.Coverage `json:"coverage"`
}

func (s *Server) handleSearch(ctx context.Context, conn *jsonrpc.Conn, params json.RawMessage) (interface{}, error) {
	var p search.Params
	if err := decodeParams(params, &p); err != nil {
		return nil, jsonrpc.NewError(jsonrpc.CodeInvalidParams, err.Error(), nil)
	}
	if strings.TrimSpace(p.Query) == "" {
		return nil, jsonrpc.NewError(jsonrpc.CodeInvalidParams, "query is required", nil)
	}
	ds, cov, err := s.snapshot(ctx)
	if err != nil {
		return nil, jsonrpc.NewError(jsonrpc.CodeInternalError, err.Error(), nil)
	}
	items := search.Query(ds, os.ReadFile, p)
	if items == nil {
		items = []search.Item{}
	}
	return SearchResponse{Items: items, Coverage: cov}, nil
}

// JournalsResponse is the prototype journal query result.
type JournalsResponse struct {
	Items    []journal.Entry `json:"items"`
	Coverage model.Coverage  `json:"coverage"`
}

func (s *Server) handleJournals(ctx context.Context, conn *jsonrpc.Conn, params json.RawMessage) (interface{}, error) {
	var p journal.Params
	if err := decodeParams(params, &p); err != nil {
		return nil, jsonrpc.NewError(jsonrpc.CodeInvalidParams, err.Error(), nil)
	}
	ds, cov, err := s.snapshot(ctx)
	if err != nil {
		return nil, jsonrpc.NewError(jsonrpc.CodeInternalError, err.Error(), nil)
	}
	items := journal.Query(ds, p)
	if items == nil {
		items = []journal.Entry{}
	}
	return JournalsResponse{Items: items, Coverage: cov}, nil
}

// RecordFragment is one contiguous text fragment of a Record.
type RecordFragment struct {
	Range contentByteRange `json:"range"`
	Text  string           `json:"text"`
}

type contentByteRange struct {
	Start int `json:"start"`
	End   int `json:"end"`
}

// RecordResponse is the prototype record content query result.
type RecordResponse struct {
	Node     model.Node               `json:"node"`
	Direct   contentByteRange         `json:"direct"`
	Record   []RecordFragment         `json:"record"`
	Subtree  contentByteRange         `json:"subtree"`
	Excluded []content.ExcludedRecord `json:"excluded,omitempty"`
	Source   string                   `json:"source"` // saved
}

func (s *Server) handleRecord(ctx context.Context, conn *jsonrpc.Conn, params json.RawMessage) (interface{}, error) {
	var p struct {
		RealPath string `json:"realPath"`
		OrgID    string `json:"orgId"`
	}
	if err := decodeParams(params, &p); err != nil {
		return nil, jsonrpc.NewError(jsonrpc.CodeInvalidParams, err.Error(), nil)
	}
	if p.RealPath == "" || p.OrgID == "" {
		return nil, jsonrpc.NewError(jsonrpc.CodeInvalidParams, "realPath and orgId are required", nil)
	}
	data, err := os.ReadFile(p.RealPath)
	if err != nil {
		return nil, jsonrpc.NewError(jsonrpc.CodeInternalError, err.Error(), nil)
	}
	doc, err := org.Parse(p.RealPath, data)
	if err != nil {
		return nil, jsonrpc.NewError(jsonrpc.CodeInternalError, err.Error(), nil)
	}
	seq := -1
	for i := range doc.Nodes {
		if doc.Nodes[i].OrgID == p.OrgID {
			if seq >= 0 {
				return nil, jsonrpc.NewError(jsonrpc.CodeInvalidParams, "ambiguous orgId", nil)
			}
			seq = i
		}
	}
	if seq < 0 {
		return nil, jsonrpc.NewError(jsonrpc.CodeInvalidParams, "node not found", nil)
	}
	res, err := content.ComputeRange(doc, seq)
	if err != nil {
		return nil, jsonrpc.NewError(jsonrpc.CodeInternalError, err.Error(), nil)
	}
	out := RecordResponse{
		Node:     orgNodeToModel(doc.Nodes[seq], doc.ContentHash),
		Direct:   contentByteRange{Start: res.Direct.Start, End: res.Direct.End},
		Subtree:  contentByteRange{Start: res.Subtree.Start, End: res.Subtree.End},
		Excluded: res.Excluded,
		Source:   "saved",
	}
	for _, r := range res.Record {
		out.Record = append(out.Record, RecordFragment{
			Range: contentByteRange{Start: r.Start, End: r.End},
			Text:  string(doc.Content[r.Start:r.End]),
		})
	}
	if out.Record == nil {
		out.Record = []RecordFragment{}
	}
	return out, nil
}

// NodesResponse is the prototype Kind-filtered node listing result.
type NodesResponse struct {
	Kind     string         `json:"kind"`
	Items    []NodeWithFile `json:"items"`
	Coverage model.Coverage `json:"coverage"`
}

// NodeWithFile pairs an indexed node with its file record.
type NodeWithFile struct {
	Node model.Node `json:"node"`
	File model.File `json:"file"`
}

func (s *Server) handleNodes(ctx context.Context, conn *jsonrpc.Conn, params json.RawMessage) (interface{}, error) {
	var p struct {
		Kind  string `json:"kind"`
		Tag   string `json:"tag"`
		Limit int    `json:"limit"`
	}
	if err := decodeParams(params, &p); err != nil {
		return nil, jsonrpc.NewError(jsonrpc.CodeInvalidParams, err.Error(), nil)
	}
	kind := strings.ToLower(strings.TrimSpace(p.Kind))
	if kind == "" {
		return nil, jsonrpc.NewError(jsonrpc.CodeInvalidParams, "kind is required", nil)
	}
	limit := p.Limit
	if limit <= 0 {
		limit = 100
	}
	ds, cov, err := s.snapshot(ctx)
	if err != nil {
		return nil, jsonrpc.NewError(jsonrpc.CodeInternalError, err.Error(), nil)
	}
	files := make(map[int64]model.File, len(ds.Files))
	for _, f := range ds.Files {
		files[f.ID] = f
	}
	items := []NodeWithFile{}
	for _, n := range ds.Nodes {
		if strings.ToLower(strings.TrimSpace(n.Kind)) != kind {
			continue
		}
		if p.Tag != "" {
			found := false
			for _, t := range n.Tags {
				if t == p.Tag {
					found = true
					break
				}
			}
			if !found {
				continue
			}
		}
		f, ok := files[n.FileID]
		if !ok {
			continue
		}
		items = append(items, NodeWithFile{Node: n, File: f})
		if len(items) >= limit {
			break
		}
	}
	return NodesResponse{Kind: kind, Items: items, Coverage: cov}, nil
}

// SessionListResponse lists stored AI sessions (D76, D129 prototype).
type SessionListResponse struct {
	Sessions []SessionSummary `json:"sessions"`
}

type SessionSummary struct {
	SessionID string      `json:"sessionId"`
	Version   raw.Version `json:"version"`
}

func (s *Server) handleSessionList(ctx context.Context, conn *jsonrpc.Conn, params json.RawMessage) (interface{}, error) {
	if s.raw == nil {
		return nil, jsonrpc.NewError(jsonrpc.CodeInternalError, "raw store not configured", nil)
	}
	metas, err := s.raw.Enumerate(session.DomainSessions)
	if err != nil {
		return nil, jsonrpc.NewError(jsonrpc.CodeInternalError, err.Error(), nil)
	}
	items := make([]SessionSummary, 0, len(metas))
	for _, m := range metas {
		items = append(items, SessionSummary{SessionID: string(m.ID), Version: m.Version})
	}
	return SessionListResponse{Sessions: items}, nil
}

// SessionLoadResponse returns session entries and the separate conclusion.
type SessionLoadResponse struct {
	SessionID         string          `json:"sessionId"`
	Version           raw.Version     `json:"version"`
	Entries           []session.Entry `json:"entries"`
	Conclusion        string          `json:"conclusion,omitempty"`
	ConclusionVersion raw.Version     `json:"conclusionVersion,omitempty"`
}

func (s *Server) handleSessionLoad(ctx context.Context, conn *jsonrpc.Conn, params json.RawMessage) (interface{}, error) {
	var p struct {
		SessionID string `json:"sessionId"`
	}
	if err := decodeParams(params, &p); err != nil {
		return nil, jsonrpc.NewError(jsonrpc.CodeInvalidParams, err.Error(), nil)
	}
	if p.SessionID == "" {
		return nil, jsonrpc.NewError(jsonrpc.CodeInvalidParams, "sessionId is required", nil)
	}
	if s.raw == nil {
		return nil, jsonrpc.NewError(jsonrpc.CodeInternalError, "raw store not configured", nil)
	}
	store := session.NewStore(s.raw)
	entries, version, err := store.Load(raw.RecordID(p.SessionID))
	if err != nil {
		return nil, jsonrpc.NewError(jsonrpc.CodeInternalError, err.Error(), nil)
	}
	out := SessionLoadResponse{SessionID: p.SessionID, Version: version, Entries: entries}
	if conc, cv, err := store.GetConclusion(raw.RecordID(p.SessionID)); err == nil {
		out.Conclusion = string(conc)
		out.ConclusionVersion = cv
	}
	return out, nil
}

// SessionConcludeResponse reports conclusion save result.
type SessionConcludeResponse struct {
	Saved   bool        `json:"saved"`
	Version raw.Version `json:"version,omitempty"`
	Reason  string      `json:"reason,omitempty"`
}

func (s *Server) handleSessionConclude(ctx context.Context, conn *jsonrpc.Conn, params json.RawMessage) (interface{}, error) {
	var p struct {
		SessionID       string      `json:"sessionId"`
		Text            string      `json:"text"`
		ExpectedVersion raw.Version `json:"expectedVersion"`
	}
	if err := decodeParams(params, &p); err != nil {
		return nil, jsonrpc.NewError(jsonrpc.CodeInvalidParams, err.Error(), nil)
	}
	if p.SessionID == "" {
		return nil, jsonrpc.NewError(jsonrpc.CodeInvalidParams, "sessionId is required", nil)
	}
	if s.raw == nil {
		return nil, jsonrpc.NewError(jsonrpc.CodeInternalError, "raw store not configured", nil)
	}
	store := session.NewStore(s.raw)
	var expected *raw.Version
	if p.ExpectedVersion > 0 {
		v := p.ExpectedVersion
		expected = &v
	}
	ver, err := store.PutConclusion(raw.RecordID(p.SessionID), []byte(p.Text), expected)
	if err != nil {
		if err == raw.ErrVersionConflict {
			return SessionConcludeResponse{Saved: false, Reason: "version-conflict"}, nil
		}
		return nil, jsonrpc.NewError(jsonrpc.CodeInternalError, err.Error(), nil)
	}
	return SessionConcludeResponse{Saved: true, Version: ver}, nil
}

// IndexOperationResponse reports an on-demand sync/rebuild request (D129).
type IndexOperationResponse struct {
	Started  bool           `json:"started"`
	Reason   string         `json:"reason,omitempty"`
	Coverage model.Coverage `json:"coverage"`
}

func (s *Server) handleIndexSync(ctx context.Context, conn *jsonrpc.Conn, params json.RawMessage) (interface{}, error) {
	if s.idx == nil {
		return nil, jsonrpc.NewError(jsonrpc.CodeInternalError, "index not configured", nil)
	}
	if err := s.SyncOnce(ctx); err != nil {
		return nil, jsonrpc.NewError(jsonrpc.CodeInternalError, err.Error(), nil)
	}
	cov, _ := s.idx.Coverage(ctx, nil)
	return IndexOperationResponse{Started: true, Coverage: cov}, nil
}

func (s *Server) handleIndexRebuild(ctx context.Context, conn *jsonrpc.Conn, params json.RawMessage) (interface{}, error) {
	if s.idx == nil {
		return nil, jsonrpc.NewError(jsonrpc.CodeInternalError, "index not configured", nil)
	}
	var paths []string
	complete := true
	if len(s.orgRoots) > 0 {
		p, c, err := s.scanner.Scan(ctx, s.orgRoots)
		if err != nil {
			complete = false
		} else {
			paths = p
			complete = c
		}
	}
	if err := s.idx.Rebuild(ctx, paths, s.rawDomains, complete); err != nil {
		if errors.Is(err, index.ErrRebuildInProgress) {
			cov, _ := s.idx.Coverage(ctx, nil)
			return IndexOperationResponse{Started: false, Reason: "rebuild-in-progress", Coverage: cov}, nil
		}
		return nil, jsonrpc.NewError(jsonrpc.CodeInternalError, err.Error(), nil)
	}
	cov, _ := s.idx.Coverage(ctx, nil)
	return IndexOperationResponse{Started: true, Coverage: cov}, nil
}

func (s *Server) handleModify(ctx context.Context, conn *jsonrpc.Conn, params json.RawMessage) (interface{}, error) {
	var bind app.Bind
	if err := decodeParams(params, &bind); err != nil {
		return nil, jsonrpc.NewError(jsonrpc.CodeInvalidParams, err.Error(), nil)
	}
	return s.app.Modify(ctx, bind), nil
}

func (s *Server) handleModifyBatch(ctx context.Context, conn *jsonrpc.Conn, params json.RawMessage) (interface{}, error) {
	var req app.BatchRequest
	if err := decodeParams(params, &req); err != nil {
		return nil, jsonrpc.NewError(jsonrpc.CodeInvalidParams, err.Error(), nil)
	}
	return s.app.ModifyBatch(ctx, req), nil
}

type diffRequest struct {
	RealPath     string `json:"realPath"`
	OriginalHash string `json:"originalHash"`
	ConfirmHash  string `json:"confirmHash"`
}

func (s *Server) handleDiff(ctx context.Context, conn *jsonrpc.Conn, params json.RawMessage) (interface{}, error) {
	var p diffRequest
	if err := decodeParams(params, &p); err != nil {
		return nil, jsonrpc.NewError(jsonrpc.CodeInvalidParams, err.Error(), nil)
	}
	return s.app.VersionDiff(p.RealPath, p.OriginalHash, p.ConfirmHash), nil
}

// SyncOnce scans configured Org roots and raw domains, rebuilding a new
// generation when no active index is available or running normal updates.
func (s *Server) SyncOnce(ctx context.Context) error {
	s.syncMu.Lock()
	defer s.syncMu.Unlock()
	var paths []string
	complete := true
	doOrg := len(s.orgRoots) > 0
	if doOrg {
		p, c, err := s.scanner.Scan(ctx, s.orgRoots)
		if err != nil {
			complete = false
		} else {
			paths = p
			complete = c
		}
	}
	cov, err := s.idx.Coverage(ctx, nil)
	if err != nil {
		return err
	}
	if cov.State == model.CoverageNotReady && !cov.Rebuilding {
		return s.idx.Rebuild(ctx, paths, s.rawDomains, complete)
	}
	if doOrg {
		if err := s.idx.SyncOrgPaths(ctx, paths, complete); err != nil {
			return err
		}
	}
	return s.syncRawDomains(ctx)
}

func (s *Server) syncRawDomains(ctx context.Context) error {
	var firstErr error
	for _, domain := range s.rawDomains {
		if err := s.idx.SyncRawDomain(ctx, domain); err != nil && firstErr == nil {
			firstErr = err
		}
	}
	return firstErr
}

func (s *Server) syncOrgOnly(ctx context.Context) error {
	if len(s.orgRoots) == 0 {
		return nil
	}
	paths, complete, err := s.scanner.Scan(ctx, s.orgRoots)
	if err != nil {
		complete = false
	}
	return s.idx.SyncOrgPaths(ctx, paths, complete)
}

// RunSaveBridge forwards document save events to the index manager so saved
// content is indexed asynchronously (D127, D129, D38).
func (s *Server) RunSaveBridge(ctx context.Context) {
	if s.docs == nil || s.idx == nil {
		return
	}
	ch := s.docs.SubscribeSaves(64)
	defer s.docs.UnsubscribeSaves(ch)
	for {
		select {
		case <-ctx.Done():
			return
		case ev, ok := <-ch:
			if !ok {
				return
			}
			_ = s.idx.Observe(index.Observation{
				Kind:    index.SourceOrg,
				Path:    ev.RealPath,
				Version: ev.ContentHash,
			})
		}
	}
}

// RunSync performs an initial sync and then periodically scans Org roots and
// reconciles raw domains on their configured intervals (D129).
func (s *Server) RunSync(ctx context.Context, scanInterval, reconcileInterval time.Duration, onErr func(error)) {
	if scanInterval <= 0 {
		scanInterval = 30 * time.Second
	}
	if reconcileInterval <= 0 {
		reconcileInterval = 60 * time.Second
	}
	if err := s.SyncOnce(ctx); err != nil && onErr != nil {
		onErr(err)
	}
	scanTicker := time.NewTicker(scanInterval)
	reconcileTicker := time.NewTicker(reconcileInterval)
	defer scanTicker.Stop()
	defer reconcileTicker.Stop()
	triggerOrRun := func(runOnly func(context.Context) error) {
		cov, err := s.idx.Coverage(ctx, nil)
		if err == nil && cov.State == model.CoverageNotReady && !cov.Rebuilding {
			err = s.SyncOnce(ctx)
		} else if err == nil {
			err = runOnly(ctx)
		}
		if err != nil && onErr != nil {
			onErr(err)
		}
	}
	for {
		select {
		case <-ctx.Done():
			return
		case <-scanTicker.C:
			triggerOrRun(s.syncOrgOnly)
		case <-reconcileTicker.C:
			triggerOrRun(s.syncRawDomains)
		}
	}
}

func orgNodeToModel(n org.Node, hash string) model.Node {
	props := make([]model.Property, 0, len(n.Properties))
	for _, p := range n.Properties {
		props = append(props, model.Property{Key: p.Key, Value: p.Value})
	}
	return model.Node{
		Seq: n.Seq, ParentSeq: n.ParentSeq, ChildSeqs: n.ChildSeqs, Level: n.Level,
		Title: n.Title, TodoKeyword: n.TodoKeyword, Priority: n.Priority,
		Kind: n.Kind, OrgID: n.OrgID, Tags: n.Tags, Properties: props,
		HeadingRange:    model.ByteRange{Start: n.HeadingRange.Start, End: n.HeadingRange.End},
		SubtreeRange:    model.ByteRange{Start: n.SubtreeRange.Start, End: n.SubtreeRange.End},
		DirectBodyRange: model.ByteRange{Start: n.DirectBodyRange.Start, End: n.DirectBodyRange.End},
	}
}
