// Package journal implements personal journal read queries (D04, D06, R-JOURNAL-01/02).
// Journal nodes are separated physically from worklogs; date classification
// uses DATE when present and falls back to CREATED for older entries (D136).
package journal

import (
	"fmt"
	"sort"
	"strings"

	"memo/internal/model"
	"memo/internal/org"
)

// DateInfo describes the journal entry date.
type DateInfo struct {
	HasDate bool   `json:"hasDate"`
	Year    int    `json:"year,omitempty"`
	Month   int    `json:"month,omitempty"`
	Day     int    `json:"day,omitempty"`
	HasTime bool   `json:"hasTime,omitempty"`
	Hour    int    `json:"hour,omitempty"`
	Minute  int    `json:"minute,omitempty"`
	Source  string `json:"source,omitempty"`
}

// DateString returns YYYY-MM-DD or "".
func (d DateInfo) DateString() string {
	if !d.HasDate {
		return ""
	}
	return dateFormat(d.Year, d.Month, d.Day)
}

func dateFormat(y, m, d int) string {
	return fmt.Sprintf("%04d-%02d-%02d", y, m, d)
}

// Entry is one journal node.
type Entry struct {
	Node model.Node `json:"node"`
	File model.File `json:"file"`
	Date DateInfo   `json:"date"`
}

// Params filters journal queries.
type Params struct {
	Date string `json:"date"`
	From string `json:"from"`
	To   string `json:"to"`
	Tag  string `json:"tag"`
}

// Query returns journal nodes matching filters sorted by date/time.
func Query(ds *model.Dataset, p Params) []Entry {
	out := []Entry{}
	if ds == nil {
		return out
	}
	files := make(map[int64]model.File, len(ds.Files))
	for _, f := range ds.Files {
		files[f.ID] = f
	}
	for _, n := range ds.Nodes {
		if strings.ToLower(strings.TrimSpace(n.Kind)) != "journal" {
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
		var date DateInfo
		for _, candidate := range []struct{ key, source string }{{"DATE", "date"}, {"CREATED", "created"}} {
			raw, ok := n.PropertyValue(candidate.key)
			if !ok {
				continue
			}
			ts, ok := org.ParseTimestamp(strings.TrimSpace(raw))
			if !ok {
				continue
			}
			date = DateInfo{
				HasDate: true, Year: ts.Year, Month: ts.Month, Day: ts.Day,
				HasTime: ts.HasTime, Hour: ts.Hour, Minute: ts.Minute, Source: candidate.source,
			}
			break
		}
		if p.Date != "" {
			if !date.HasDate || date.DateString() != p.Date {
				continue
			}
		}
		if p.From != "" {
			if !date.HasDate || date.DateString() < p.From {
				continue
			}
		}
		if p.To != "" {
			if !date.HasDate || date.DateString() > p.To {
				continue
			}
		}
		f, ok := files[n.FileID]
		if !ok {
			continue
		}
		out = append(out, Entry{Node: n, File: f, Date: date})
	}
	sort.SliceStable(out, func(i, j int) bool {
		a, b := out[i], out[j]
		if a.Date.HasDate != b.Date.HasDate {
			return a.Date.HasDate
		}
		if a.Date.HasDate {
			if da, db := a.Date.DateString(), b.Date.DateString(); da != db {
				return da < db
			}
		}
		if a.Date.HasTime != b.Date.HasTime {
			return a.Date.HasTime
		}
		if a.Date.HasTime {
			if a.Date.Hour != b.Date.Hour {
				return a.Date.Hour < b.Date.Hour
			}
			if a.Date.Minute != b.Date.Minute {
				return a.Date.Minute < b.Date.Minute
			}
		}
		if a.File.RealPath != b.File.RealPath {
			return a.File.RealPath < b.File.RealPath
		}
		return a.Node.Seq < b.Node.Seq
	})
	return out
}
