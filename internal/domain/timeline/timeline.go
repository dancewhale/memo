// Package timeline implements worklog classification, attribution, filters and
// derived task completion events (D11–D13, D23, D69–D75).
package timeline

import (
	"fmt"
	"sort"
	"strings"

	"memo/internal/domain/task"
	"memo/internal/model"
	"memo/internal/org"
)

// Property names used by the S2 prototype fixtures (candidate, not final D90 fields).
const (
	PropertyTargetID = "TARGET_ID"
	PropertyOccurred = "OCCURRED"
	PropertyCreated  = "CREATED"
)

// DateInfo describes a timeline classification date/time.
type DateInfo struct {
	HasDate bool   `json:"hasDate"`
	Year    int    `json:"year,omitempty"`
	Month   int    `json:"month,omitempty"`
	Day     int    `json:"day,omitempty"`
	HasTime bool   `json:"hasTime,omitempty"`
	Hour    int    `json:"hour,omitempty"`
	Minute  int    `json:"minute,omitempty"`
	Source  string `json:"source,omitempty"` // occurred, created, closed-fallback, state-history
}

// DateString returns YYYY-MM-DD or "" when unknown.
func (d DateInfo) DateString() string {
	if !d.HasDate {
		return ""
	}
	return fmt.Sprintf("%04d-%02d-%02d", d.Year, d.Month, d.Day)
}

func dateFromModel(ts model.Timestamp, source string) DateInfo {
	return DateInfo{
		HasDate: ts.Year > 0 && ts.Month > 0 && ts.Day > 0,
		Year:    ts.Year,
		Month:   ts.Month,
		Day:     ts.Day,
		HasTime: ts.HasTime,
		Hour:    ts.Hour,
		Minute:  ts.Minute,
		Source:  source,
	}
}

// OwnerKind identifies a worklog direct owner.
type OwnerKind string

const (
	OwnerNone    OwnerKind = ""
	OwnerTask    OwnerKind = "task"
	OwnerProject OwnerKind = "project"
)

// WorklogEntry is a classified worklog with its direct owner.
type WorklogEntry struct {
	Node               model.Node       `json:"node"`
	File               model.File       `json:"file"`
	Key                task.NodeKey     `json:"-"`
	Occurred           *model.Timestamp `json:"occurred,omitempty"`
	Created            *model.Timestamp `json:"created,omitempty"`
	Date               DateInfo         `json:"date"`
	OwnerKind          OwnerKind        `json:"ownerKind,omitempty"`
	OwnerOrgID         string           `json:"ownerOrgId,omitempty"`
	OwnerKey           *task.NodeKey    `json:"-"`
	OwnerRef           *task.NodeRef    `json:"ownerRef,omitempty"`
	InvalidAttribution string           `json:"invalidAttribution,omitempty"`
}

// CompletionEvent is one derived task completion event (D73–D75).
type CompletionEvent struct {
	Key          string          `json:"key"`
	OccurrenceID string          `json:"occurrenceId,omitempty"`
	TaskOrgID    string          `json:"taskOrgId,omitempty"`
	Node         model.Node      `json:"node"`
	File         model.File      `json:"file"`
	Timestamp    model.Timestamp `json:"timestamp"`
	Date         DateInfo        `json:"date"`
	EventSeq     int             `json:"eventSeq"`
	Synthetic    bool            `json:"synthetic"`
}

// Entry is one timeline item: a worklog or a completion event.
type Entry struct {
	Kind       string           `json:"kind"` // "worklog" or "completion"
	Date       DateInfo         `json:"date"`
	Worklog    *WorklogEntry    `json:"worklog,omitempty"`
	Completion *CompletionEvent `json:"completion,omitempty"`
}

// Filter narrows timeline entries.
type Filter struct {
	Date         string // exact YYYY-MM-DD
	From         string // inclusive YYYY-MM-DD
	To           string // inclusive YYYY-MM-DD
	ProjectOrgID string
	TaskOrgID    string
	Tag          string
}

// Index holds all timeline entries derived from the dataset.
type Index struct {
	Worklogs    []WorklogEntry
	Completions []CompletionEvent
	taskIdx     *task.Index
}

// Build derives worklogs and completion events.
func Build(ds *model.Dataset, taskIdx *task.Index) *Index {
	if taskIdx == nil {
		taskIdx = task.Build(ds)
	}
	idx := &Index{taskIdx: taskIdx}
	if ds == nil {
		return idx
	}
	files := make(map[int64]model.File)
	for _, f := range ds.Files {
		files[f.ID] = f
	}
	for _, n := range ds.Nodes {
		if strings.ToLower(strings.TrimSpace(n.Kind)) != "worklog" {
			continue
		}
		f := files[n.FileID]
		entry := WorklogEntry{
			Node: n,
			File: f,
			Key:  task.NodeKey{FileID: n.FileID, NodeSeq: n.Seq},
		}
		if ts, ok := propertyTimestamp(n, PropertyOccurred); ok {
			entry.Occurred = &ts
		}
		if ts, ok := propertyTimestamp(n, PropertyCreated); ok {
			entry.Created = &ts
		}
		switch {
		case entry.Occurred != nil:
			entry.Date = dateFromModel(*entry.Occurred, "occurred")
		case entry.Created != nil:
			entry.Date = dateFromModel(*entry.Created, "created")
		default:
			entry.Date = DateInfo{}
		}
		if target, ok := n.PropertyValue(PropertyTargetID); ok && strings.TrimSpace(target) != "" {
			entry.OwnerOrgID = strings.TrimSpace(target)
			resolveOwner(&entry, taskIdx)
		} else {
			entry.OwnerKind = OwnerNone
		}
		idx.Worklogs = append(idx.Worklogs, entry)
	}
	idx.Completions = deriveCompletions(taskIdx)
	return idx
}

func propertyTimestamp(n model.Node, key string) (model.Timestamp, bool) {
	raw, ok := n.PropertyValue(key)
	if !ok {
		return model.Timestamp{}, false
	}
	ts, ok := org.ParseTimestamp(strings.TrimSpace(raw))
	if !ok {
		return model.Timestamp{}, false
	}
	return model.Timestamp{
		Raw:        ts.Raw,
		Active:     ts.Active,
		Year:       ts.Year,
		Month:      ts.Month,
		Day:        ts.Day,
		HasTime:    ts.HasTime,
		Hour:       ts.Hour,
		Minute:     ts.Minute,
		HasEndTime: ts.HasEndTime,
		EndHour:    ts.EndHour,
		EndMinute:  ts.EndMinute,
	}, true
}

func resolveOwner(entry *WorklogEntry, taskIdx *task.Index) {
	tasks := taskIdx.FindTaskByOrgID(entry.OwnerOrgID)
	projects := taskIdx.FindProjectByOrgID(entry.OwnerOrgID)
	switch {
	case len(tasks) == 1 && len(projects) == 0:
		entry.OwnerKind = OwnerTask
		key := tasks[0].Key
		entry.OwnerKey = &key
		ref := task.NodeRef{FileID: tasks[0].Node.FileID, RealPath: tasks[0].File.RealPath, NodeSeq: tasks[0].Node.Seq, OrgID: tasks[0].Node.OrgID, Title: tasks[0].Node.Title}
		entry.OwnerRef = &ref
	case len(projects) == 1 && len(tasks) == 0:
		entry.OwnerKind = OwnerProject
		key := projects[0].Key
		entry.OwnerKey = &key
		ref := task.NodeRef{FileID: projects[0].Node.FileID, RealPath: projects[0].File.RealPath, NodeSeq: projects[0].Node.Seq, OrgID: projects[0].Node.OrgID, Title: projects[0].Node.Title}
		entry.OwnerRef = &ref
	case len(tasks) == 0 && len(projects) == 0:
		entry.OwnerKind = OwnerNone
		entry.InvalidAttribution = "target-not-found"
	default:
		entry.OwnerKind = OwnerNone
		entry.InvalidAttribution = "ambiguous-target"
	}
}

func deriveCompletions(taskIdx *task.Index) []CompletionEvent {
	var events []CompletionEvent
	for _, t := range taskIdx.Tasks {
		hasDoneHistory := false
		for _, ev := range t.Node.LogEvents {
			if ev.Type != "state" || ev.TargetState != "DONE" {
				continue
			}
			hasDoneHistory = true
			key := completionKey(t.Node, ev.Timestamp.Raw, ev.Seq, false)
			if ev.OccurrenceID != "" {
				key = ev.OccurrenceID
			}
			events = append(events, CompletionEvent{
				Key:          key,
				OccurrenceID: key,
				TaskOrgID:    t.Node.OrgID,
				Node:         t.Node,
				File:         t.File,
				Timestamp:    ev.Timestamp,
				Date:         dateFromModel(ev.Timestamp, "state-history"),
				EventSeq:     ev.Seq,
				Synthetic:    false,
			})
		}
		if hasDoneHistory {
			continue
		}
		if t.Node.TodoKeyword != "DONE" {
			continue
		}
		var closed *model.Timestamp
		for i := range t.Node.Planning.Closed {
			ts := t.Node.Planning.Closed[i]
			if ts.Year > 0 && ts.Month > 0 && ts.Day > 0 {
				closed = &ts
				break
			}
		}
		if closed == nil {
			continue
		}
		// D74: fixed date 00:00, not written back to source.
		ts := *closed
		ts.HasTime = true
		ts.Hour = 0
		ts.Minute = 0
		ts.HasEndTime = false
		key := completionKey(t.Node, fmt.Sprintf("closed:%04d-%02d-%02d", ts.Year, ts.Month, ts.Day), -1, true)
		events = append(events, CompletionEvent{
			Key:          key,
			OccurrenceID: key,
			TaskOrgID:    t.Node.OrgID,
			Node:         t.Node,
			File:         t.File,
			Timestamp:    ts,
			Date:         dateFromModel(ts, "closed-fallback"),
			EventSeq:     -1,
			Synthetic:    true,
		})
	}
	sort.Slice(events, func(i, j int) bool {
		return eventLess(events[i].Date, events[j].Date, events[i].Key, events[j].Key)
	})
	return events
}

func completionKey(n model.Node, rawTS string, seq int, synthetic bool) string {
	id := n.OrgID
	if id == "" {
		id = fmt.Sprintf("node:%d:%d", n.FileID, n.Seq)
	}
	return fmt.Sprintf("%s|%s|%d|%t", id, rawTS, seq, synthetic)
}

// Entries returns timeline entries matching filter, sorted by date/time.
func (idx *Index) Entries(filter Filter) []Entry {
	var out []Entry

	// Resolve optional task scope (task + descendants).
	var taskScope map[task.NodeKey]bool
	if filter.TaskOrgID != "" {
		taskScope = make(map[task.NodeKey]bool)
		for _, t := range idx.taskIdx.FindTaskByOrgID(filter.TaskOrgID) {
			taskScope[t.Key] = true
			for _, d := range idx.taskIdx.TaskDescendants(t) {
				taskScope[d.Key] = true
			}
		}
		if len(taskScope) == 0 {
			return nil
		}
	}
	// Resolve optional project scope (project + subprojects).
	var projectScope map[task.NodeKey]bool
	if filter.ProjectOrgID != "" {
		projectScope = make(map[task.NodeKey]bool)
		for _, p := range idx.taskIdx.FindProjectByOrgID(filter.ProjectOrgID) {
			projectScope[p.Key] = true
			var addChildren func(parent task.ProjectEntry)
			addChildren = func(parent task.ProjectEntry) {
				for _, sub := range idx.taskIdx.Projects {
					if sub.ParentProject != nil && sub.ParentProject.FileID == parent.Node.FileID && sub.ParentProject.NodeSeq == parent.Node.Seq {
						projectScope[sub.Key] = true
						addChildren(sub)
					}
				}
			}
			addChildren(p)
		}
		if len(projectScope) == 0 {
			return nil
		}
	}

	matchesDate := func(date DateInfo) bool {
		if filter.Date != "" {
			if !date.HasDate || date.DateString() != filter.Date {
				return false
			}
		}
		if filter.From != "" {
			if !date.HasDate || date.DateString() < filter.From {
				return false
			}
		}
		if filter.To != "" {
			if !date.HasDate || date.DateString() > filter.To {
				return false
			}
		}
		return true
	}
	hasTag := func(n model.Node) bool {
		if filter.Tag == "" {
			return true
		}
		for _, tag := range n.Tags {
			if tag == filter.Tag {
				return true
			}
		}
		return false
	}

	for i := range idx.Worklogs {
		wl := &idx.Worklogs[i]
		if !matchesDate(wl.Date) || !hasTag(wl.Node) {
			continue
		}
		if !idx.worklogMatchesScopes(wl, taskScope, projectScope) {
			continue
		}
		out = append(out, Entry{Kind: "worklog", Date: wl.Date, Worklog: wl})
	}
	for i := range idx.Completions {
		ce := &idx.Completions[i]
		if !matchesDate(ce.Date) || !hasTag(ce.Node) {
			continue
		}
		if !idx.completionMatchesScopes(ce, taskScope, projectScope) {
			continue
		}
		out = append(out, Entry{Kind: "completion", Date: ce.Date, Completion: ce})
	}

	sort.SliceStable(out, func(i, j int) bool {
		a, b := out[i], out[j]
		if a.Date.HasDate != b.Date.HasDate {
			return a.Date.HasDate
		}
		if a.Date.HasDate && b.Date.HasDate {
			da, db := a.Date.DateString(), b.Date.DateString()
			if da != db {
				return da < db
			}
		}
		if a.Date.HasTime && b.Date.HasTime {
			if a.Date.Hour != b.Date.Hour {
				return a.Date.Hour < b.Date.Hour
			}
			if a.Date.Minute != b.Date.Minute {
				return a.Date.Minute < b.Date.Minute
			}
		} else if a.Date.HasTime != b.Date.HasTime {
			return a.Date.HasTime
		}
		if a.Kind != b.Kind {
			return a.Kind < b.Kind
		}
		return entryKey(a) < entryKey(b)
	})
	return out
}

func entryKey(e Entry) string {
	if e.Worklog != nil {
		return fmt.Sprintf("w:%d:%d", e.Worklog.Node.FileID, e.Worklog.Node.Seq)
	}
	if e.Completion != nil {
		return "c:" + e.Completion.Key
	}
	return ""
}

func (idx *Index) worklogMatchesScopes(wl *WorklogEntry, taskScope, projectScope map[task.NodeKey]bool) bool {
	if wl.OwnerKey == nil {
		if taskScope != nil || projectScope != nil {
			return false
		}
		return true
	}
	if taskScope != nil {
		if wl.OwnerKind != OwnerTask || !taskScope[*wl.OwnerKey] {
			return false
		}
	}
	if projectScope != nil {
		switch wl.OwnerKind {
		case OwnerTask:
			entry, ok := idx.taskEntry(*wl.OwnerKey)
			if !ok {
				return false
			}
			matched := false
			for _, p := range idx.taskIdx.ProjectChainForTask(entry) {
				if projectScope[p.Key] {
					matched = true
					break
				}
			}
			if !matched {
				return false
			}
		case OwnerProject:
			entry, ok := idx.projectEntry(*wl.OwnerKey)
			if !ok {
				return false
			}
			matched := false
			for _, p := range idx.taskIdx.ProjectChainForProject(entry) {
				if projectScope[p.Key] {
					matched = true
					break
				}
			}
			if !matched {
				return false
			}
		default:
			return false
		}
	}
	return true
}

func (idx *Index) completionMatchesScopes(ce *CompletionEvent, taskScope, projectScope map[task.NodeKey]bool) bool {
	entry, ok := idx.taskEntry(task.NodeKey{FileID: ce.Node.FileID, NodeSeq: ce.Node.Seq})
	if !ok {
		return taskScope == nil && projectScope == nil
	}
	if taskScope != nil && !taskScope[entry.Key] {
		return false
	}
	if projectScope != nil {
		matched := false
		for _, p := range idx.taskIdx.ProjectChainForTask(entry) {
			if projectScope[p.Key] {
				matched = true
				break
			}
		}
		if !matched {
			return false
		}
	}
	return true
}

func (idx *Index) taskEntry(key task.NodeKey) (task.TaskEntry, bool) {
	for _, t := range idx.taskIdx.Tasks {
		if t.Key == key {
			return t, true
		}
	}
	return task.TaskEntry{}, false
}

func (idx *Index) projectEntry(key task.NodeKey) (task.ProjectEntry, bool) {
	for _, p := range idx.taskIdx.Projects {
		if p.Key == key {
			return p, true
		}
	}
	return task.ProjectEntry{}, false
}

func eventLess(a, b DateInfo, ka, kb string) bool {
	if a.HasDate != b.HasDate {
		return a.HasDate
	}
	if a.HasDate && b.HasDate {
		da, db := a.DateString(), b.DateString()
		if da != db {
			return da < db
		}
	}
	if a.HasTime != b.HasTime {
		return a.HasTime
	}
	if a.HasTime && (a.Hour != b.Hour || a.Minute != b.Minute) {
		if a.Hour != b.Hour {
			return a.Hour < b.Hour
		}
		return a.Minute < b.Minute
	}
	return ka < kb
}
