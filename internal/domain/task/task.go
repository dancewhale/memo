// Package task implements task and project read queries over the index (D48–D55).
package task

import (
	"fmt"
	"sort"
	"strings"

	"memo/internal/model"
)

var knownKinds = map[string]bool{
	"task":     true,
	"project":  true,
	"worklog":  true,
	"journal":  true,
	"question": true,
	"judgment": true,
	"note":     true,
}

// TaskStates are the Org TODO keywords that belong to task state flow.
var TaskStates = []string{"TODO", "DOING", "WAITING", "DONE", "CANCELLED"}

func isTaskState(s string) bool {
	for _, st := range TaskStates {
		if s == st {
			return true
		}
	}
	return false
}

func kindOf(n model.Node) string {
	return strings.ToLower(strings.TrimSpace(n.Kind))
}

func IsFormalTask(n model.Node) bool    { return kindOf(n) == "task" }
func IsFormalProject(n model.Node) bool { return kindOf(n) == "project" }

// IsTaskCandidate reports a heading with a task TODO state but no KIND (D50).
func IsTaskCandidate(n model.Node) bool {
	return strings.TrimSpace(n.Kind) == "" && isTaskState(n.TodoKeyword)
}

// IsProjectCandidate reports a heading with PROJ state but no KIND (D50, D55).
func IsProjectCandidate(n model.Node) bool {
	return strings.TrimSpace(n.Kind) == "" && n.TodoKeyword == "PROJ"
}

// NodeKey identifies a node within the current index snapshot.
type NodeKey struct {
	FileID  int64
	NodeSeq int
}

// NodeRef points to a node in a source file.
type NodeRef struct {
	FileID   int64  `json:"fileId"`
	RealPath string `json:"realPath"`
	NodeSeq  int    `json:"nodeSeq"`
	OrgID    string `json:"orgId,omitempty"`
	Title    string `json:"title"`
}

func refOf(n model.Node, f model.File) NodeRef {
	return NodeRef{FileID: n.FileID, RealPath: f.RealPath, NodeSeq: n.Seq, OrgID: n.OrgID, Title: n.Title}
}

// TaskEntry is a formal task with computed hierarchy.
type TaskEntry struct {
	Node       model.Node `json:"node"`
	File       model.File `json:"file"`
	Key        NodeKey    `json:"-"`
	ParentTask *NodeRef   `json:"parentTask,omitempty"`
	Project    *NodeRef   `json:"project,omitempty"`
}

// ProjectEntry is a formal project with computed parent project.
type ProjectEntry struct {
	Node          model.Node `json:"node"`
	File          model.File `json:"file"`
	Key           NodeKey    `json:"-"`
	ParentProject *NodeRef   `json:"parentProject,omitempty"`
}

// Entry is a candidate or simple node reference with its file.
type Entry struct {
	Node model.Node `json:"node"`
	File model.File `json:"file"`
}

// TaskTree is a formal task and its child tasks.
type TaskTree struct {
	Task     TaskEntry  `json:"task"`
	Children []TaskTree `json:"children,omitempty"`
}

// ProjectTree is a project with its subprojects and top-level tasks.
type ProjectTree struct {
	Project     ProjectEntry  `json:"project"`
	Subprojects []ProjectTree `json:"subprojects,omitempty"`
	Tasks       []TaskTree    `json:"tasks,omitempty"`
}

// Diagnostic reports a structural or type conflict without rewriting source.
type Diagnostic struct {
	Code     string   `json:"code"`
	Message  string   `json:"message"`
	RealPath string   `json:"realPath"`
	NodeSeq  int      `json:"nodeSeq"`
	OrgID    string   `json:"orgId,omitempty"`
	Related  *NodeRef `json:"related,omitempty"`
}

// Index contains task-domain query state derived from a dataset.
type Index struct {
	Tasks             []TaskEntry
	Projects          []ProjectEntry
	TaskCandidates    []Entry
	ProjectCandidates []Entry
	ProjectTrees      []ProjectTree
	Diagnostics       []Diagnostic
	taskByKey         map[NodeKey]*TaskEntry
	projectByKey      map[NodeKey]*ProjectEntry
	taskChildren      map[NodeKey][]NodeKey
	nodeMap           map[NodeKey]model.Node
	fileMap           map[int64]model.File
}

// Build computes task/project views from an index snapshot.
func Build(ds *model.Dataset) *Index {
	ix := &Index{
		taskByKey:    make(map[NodeKey]*TaskEntry),
		projectByKey: make(map[NodeKey]*ProjectEntry),
		taskChildren: make(map[NodeKey][]NodeKey),
		nodeMap:      make(map[NodeKey]model.Node),
		fileMap:      make(map[int64]model.File),
	}
	if ds == nil {
		return ix
	}
	for _, f := range ds.Files {
		ix.fileMap[f.ID] = f
	}
	for _, n := range ds.Nodes {
		ix.nodeMap[NodeKey{FileID: n.FileID, NodeSeq: n.Seq}] = n
	}

	// Diagnostics for duplicate Org IDs and unknown KIND values (D42, D48, D55).
	byOrgID := make(map[string][]model.Node)
	for _, n := range ds.Nodes {
		f := ix.fileMap[n.FileID]
		if n.OrgID != "" {
			byOrgID[n.OrgID] = append(byOrgID[n.OrgID], n)
		}
		k := strings.ToLower(strings.TrimSpace(n.Kind))
		if k != "" && !knownKinds[k] {
			ix.Diagnostics = append(ix.Diagnostics, Diagnostic{
				Code:     "unknown-kind",
				Message:  fmt.Sprintf("unknown KIND %q", n.Kind),
				RealPath: f.RealPath,
				NodeSeq:  n.Seq,
				OrgID:    n.OrgID,
			})
		}
	}
	for orgID, list := range byOrgID {
		if len(list) < 2 {
			continue
		}
		for _, n := range list {
			f := ix.fileMap[n.FileID]
			ix.Diagnostics = append(ix.Diagnostics, Diagnostic{
				Code:     "duplicate-org-id",
				Message:  fmt.Sprintf("duplicate Org ID %q", orgID),
				RealPath: f.RealPath,
				NodeSeq:  n.Seq,
				OrgID:    orgID,
			})
		}
	}
	// Archive tags exclude nodes and their descendants from active views (D138).
	archived := archivedNodes(ds)
	// Pass 1: collect formal tasks, projects and candidates.
	for _, n := range ds.Nodes {
		f := ix.fileMap[n.FileID]
		key := NodeKey{FileID: n.FileID, NodeSeq: n.Seq}
		if archived[key] {
			continue
		}
		switch {
		case IsFormalTask(n):
			entry := TaskEntry{Node: n, File: f, Key: key}
			ix.Tasks = append(ix.Tasks, entry)
			ix.taskByKey[key] = &ix.Tasks[len(ix.Tasks)-1]
		case IsFormalProject(n):
			entry := ProjectEntry{Node: n, File: f, Key: key}
			ix.Projects = append(ix.Projects, entry)
			ix.projectByKey[key] = &ix.Projects[len(ix.Projects)-1]
		}
		if IsTaskCandidate(n) {
			ix.TaskCandidates = append(ix.TaskCandidates, Entry{Node: n, File: f})
		}
		if IsProjectCandidate(n) {
			ix.ProjectCandidates = append(ix.ProjectCandidates, Entry{Node: n, File: f})
		}
		if IsFormalTask(n) && n.TodoKeyword == "PROJ" {
			ix.Diagnostics = append(ix.Diagnostics, Diagnostic{
				Code:     "kind-state-conflict",
				Message:  "KIND task conflicts with Org state PROJ",
				RealPath: f.RealPath,
				NodeSeq:  n.Seq,
				OrgID:    n.OrgID,
			})
		}
		if IsFormalProject(n) && isTaskState(n.TodoKeyword) {
			ix.Diagnostics = append(ix.Diagnostics, Diagnostic{
				Code:     "kind-state-conflict",
				Message:  "KIND project conflicts with task Org state " + n.TodoKeyword,
				RealPath: f.RealPath,
				NodeSeq:  n.Seq,
				OrgID:    n.OrgID,
			})
		}
	}
	// Fix pointers into slice after collection (append may have reallocated).
	for i := range ix.Tasks {
		ix.taskByKey[ix.Tasks[i].Key] = &ix.Tasks[i]
	}
	for i := range ix.Projects {
		ix.projectByKey[ix.Projects[i].Key] = &ix.Projects[i]
	}

	// Pass 2: compute nearest formal task/project ancestors (D52).
	for i := range ix.Tasks {
		entry := &ix.Tasks[i]
		ancestorTask, ancestorProject := ix.nearestAncestors(entry.Node)
		if ancestorTask != nil {
			ref := refOf(*ancestorTask, ix.fileMap[ancestorTask.FileID])
			entry.ParentTask = &ref
			ix.taskChildren[NodeKey{FileID: ancestorTask.FileID, NodeSeq: ancestorTask.Seq}] =
				append(ix.taskChildren[NodeKey{FileID: ancestorTask.FileID, NodeSeq: ancestorTask.Seq}], entry.Key)
		}
		if ancestorProject != nil {
			ref := refOf(*ancestorProject, ix.fileMap[ancestorProject.FileID])
			entry.Project = &ref
		}
	}
	for i := range ix.Projects {
		entry := &ix.Projects[i]
		parent := ix.nearestProjectAncestor(entry.Node)
		if parent != nil {
			ref := refOf(*parent, ix.fileMap[parent.FileID])
			entry.ParentProject = &ref
		}
		if taskAncestor := ix.nearestTaskAncestor(entry.Node); taskAncestor != nil {
			ref := refOf(*taskAncestor, ix.fileMap[taskAncestor.FileID])
			ix.Diagnostics = append(ix.Diagnostics, Diagnostic{
				Code:     "project-under-task",
				Message:  "formal project appears under a formal task",
				RealPath: ix.fileMap[entry.Node.FileID].RealPath,
				NodeSeq:  entry.Node.Seq,
				OrgID:    entry.Node.OrgID,
				Related:  &ref,
			})
		}
	}

	sort.SliceStable(ix.Diagnostics, func(i, j int) bool {
		a, b := ix.Diagnostics[i], ix.Diagnostics[j]
		if a.RealPath != b.RealPath {
			return a.RealPath < b.RealPath
		}
		if a.NodeSeq != b.NodeSeq {
			return a.NodeSeq < b.NodeSeq
		}
		return a.Code < b.Code
	})
	ix.ProjectTrees = buildProjectTrees(ix)
	return ix
}

func (ix *Index) parentNode(n model.Node) (model.Node, bool) {
	if n.ParentSeq < 0 {
		return model.Node{}, false
	}
	p, ok := ix.nodeMap[NodeKey{FileID: n.FileID, NodeSeq: n.ParentSeq}]
	return p, ok
}

func (ix *Index) nearestAncestors(n model.Node) (*model.Node, *model.Node) {
	var taskA, projA *model.Node
	cur := n
	for {
		p, ok := ix.parentNode(cur)
		if !ok {
			break
		}
		if taskA == nil && IsFormalTask(p) {
			cp := p
			taskA = &cp
		}
		if projA == nil && IsFormalProject(p) {
			cp := p
			projA = &cp
		}
		if taskA != nil && projA != nil {
			break
		}
		cur = p
	}
	return taskA, projA
}

func (ix *Index) nearestTaskAncestor(n model.Node) *model.Node {
	cur := n
	for {
		p, ok := ix.parentNode(cur)
		if !ok {
			return nil
		}
		if IsFormalTask(p) {
			cp := p
			return &cp
		}
		cur = p
	}
}

func (ix *Index) nearestProjectAncestor(n model.Node) *model.Node {
	cur := n
	for {
		p, ok := ix.parentNode(cur)
		if !ok {
			return nil
		}
		if IsFormalProject(p) {
			cp := p
			return &cp
		}
		cur = p
	}
}

func buildProjectTrees(ix *Index) []ProjectTree {
	children := make(map[NodeKey][]NodeKey)
	roots := []NodeKey{}
	for _, p := range ix.Projects {
		if p.ParentProject == nil {
			roots = append(roots, p.Key)
		} else {
			parentKey := NodeKey{FileID: p.ParentProject.FileID, NodeSeq: p.ParentProject.NodeSeq}
			children[parentKey] = append(children[parentKey], p.Key)
		}
	}
	tasksByProject := make(map[NodeKey][]NodeKey)
	for _, t := range ix.Tasks {
		if t.ParentTask == nil && t.Project != nil {
			projKey := NodeKey{FileID: t.Project.FileID, NodeSeq: t.Project.NodeSeq}
			tasksByProject[projKey] = append(tasksByProject[projKey], t.Key)
		}
	}
	var buildTask func(key NodeKey) TaskTree
	buildTask = func(key NodeKey) TaskTree {
		entry := *ix.taskByKey[key]
		tree := TaskTree{Task: entry}
		childKeys := append([]NodeKey(nil), ix.taskChildren[key]...)
		sort.Slice(childKeys, func(i, j int) bool {
			a, b := ix.nodeMap[childKeys[i]], ix.nodeMap[childKeys[j]]
			if a.FileID != b.FileID {
				return a.FileID < b.FileID
			}
			return a.Seq < b.Seq
		})
		for _, ck := range childKeys {
			tree.Children = append(tree.Children, buildTask(ck))
		}
		return tree
	}
	var buildProject func(key NodeKey) ProjectTree
	buildProject = func(key NodeKey) ProjectTree {
		entry := *ix.projectByKey[key]
		tree := ProjectTree{Project: entry}
		for _, sk := range children[key] {
			tree.Subprojects = append(tree.Subprojects, buildProject(sk))
		}
		for _, tk := range tasksByProject[key] {
			tree.Tasks = append(tree.Tasks, buildTask(tk))
		}
		return tree
	}
	out := make([]ProjectTree, 0, len(roots))
	for _, rk := range roots {
		out = append(out, buildProject(rk))
	}
	return out
}

// FindTaskByOrgID returns formal tasks with the given Org ID.
func (ix *Index) FindTaskByOrgID(orgID string) []TaskEntry {
	var out []TaskEntry
	if orgID == "" {
		return out
	}
	for _, t := range ix.Tasks {
		if t.Node.OrgID == orgID {
			out = append(out, t)
		}
	}
	return out
}

// FindProjectByOrgID returns formal projects with the given Org ID.
func (ix *Index) FindProjectByOrgID(orgID string) []ProjectEntry {
	var out []ProjectEntry
	if orgID == "" {
		return out
	}
	for _, p := range ix.Projects {
		if p.Node.OrgID == orgID {
			out = append(out, p)
		}
	}
	return out
}

// TaskChain returns the task followed by ancestor tasks (nearest first).
func (ix *Index) TaskChain(t TaskEntry) []TaskEntry {
	chain := []TaskEntry{t}
	seen := map[NodeKey]bool{t.Key: true}
	ref := t.ParentTask
	for ref != nil {
		key := NodeKey{FileID: ref.FileID, NodeSeq: ref.NodeSeq}
		if seen[key] {
			break
		}
		seen[key] = true
		entry, ok := ix.taskByKey[key]
		if !ok {
			break
		}
		chain = append(chain, *entry)
		ref = entry.ParentTask
	}
	return chain
}

// ProjectChainForTask returns the task's direct project and its ancestor projects.
func (ix *Index) ProjectChainForTask(t TaskEntry) []ProjectEntry {
	var chain []ProjectEntry
	seen := map[NodeKey]bool{}
	ref := t.Project
	for ref != nil {
		key := NodeKey{FileID: ref.FileID, NodeSeq: ref.NodeSeq}
		if seen[key] {
			break
		}
		seen[key] = true
		entry, ok := ix.projectByKey[key]
		if !ok {
			break
		}
		chain = append(chain, *entry)
		ref = entry.ParentProject
	}
	return chain
}

// ProjectChainForProject returns the project itself and its ancestor projects.
func (ix *Index) ProjectChainForProject(p ProjectEntry) []ProjectEntry {
	chain := []ProjectEntry{p}
	seen := map[NodeKey]bool{p.Key: true}
	ref := p.ParentProject
	for ref != nil {
		key := NodeKey{FileID: ref.FileID, NodeSeq: ref.NodeSeq}
		if seen[key] {
			break
		}
		seen[key] = true
		entry, ok := ix.projectByKey[key]
		if !ok {
			break
		}
		chain = append(chain, *entry)
		ref = entry.ParentProject
	}
	return chain
}

// TaskDescendants returns all descendant formal tasks (excluding t).
func (ix *Index) TaskDescendants(t TaskEntry) []TaskEntry {
	var out []TaskEntry
	var walk func(key NodeKey)
	walk = func(key NodeKey) {
		for _, ck := range ix.taskChildren[key] {
			if entry, ok := ix.taskByKey[ck]; ok {
				out = append(out, *entry)
			}
			walk(ck)
		}
	}
	walk(t.Key)
	return out
}

// archivedNodes computes whether each node is archived via an ARCHIVE tag on
// itself or an ancestor (D138). Archived nodes remain available to history,
// search and record queries over the dataset.
func archivedNodes(ds *model.Dataset) map[NodeKey]bool {
	out := make(map[NodeKey]bool, len(ds.Nodes))
	byKey := make(map[NodeKey]model.Node, len(ds.Nodes))
	var hasArchiveTag = func(n model.Node) bool {
		for _, t := range n.Tags {
			if strings.EqualFold(t, "ARCHIVE") {
				return true
			}
		}
		return false
	}
	for _, n := range ds.Nodes {
		byKey[NodeKey{FileID: n.FileID, NodeSeq: n.Seq}] = n
	}
	var visit func(key NodeKey) bool
	visit = func(key NodeKey) bool {
		if v, ok := out[key]; ok {
			return v
		}
		n, ok := byKey[key]
		if !ok {
			return false
		}
		if hasArchiveTag(n) {
			out[key] = true
			return true
		}
		if n.ParentSeq >= 0 {
			if v := visit(NodeKey{FileID: n.FileID, NodeSeq: n.ParentSeq}); v {
				out[key] = true
				return true
			}
		}
		out[key] = false
		return false
	}
	for key := range byKey {
		visit(key)
	}
	return out
}
