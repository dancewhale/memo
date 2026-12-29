// Package search implements a simple Saved substring search prototype over
// indexed nodes (title, direct body, properties, tags and links). It is a
// prototype pending the Chinese search/indexing design (T3).
package search

import (
	"sort"
	"strings"
	"unicode/utf8"

	"memo/internal/model"
)

// Params filters a Saved search.
type Params struct {
	Query string `json:"query"`
	Kind  string `json:"kind,omitempty"`
	Tag   string `json:"tag,omitempty"`
	Limit int    `json:"limit,omitempty"`
}

// Item is one search hit.
type Item struct {
	File          model.File `json:"file"`
	Node          model.Node `json:"node"`
	MatchedFields []string   `json:"matchedFields"`
	Snippet       string     `json:"snippet,omitempty"`
}

// ContentReader returns the saved bytes of a file; nil means body content is
// unavailable for that file.
type ContentReader func(realPath string) ([]byte, error)

// Query performs a case-insensitive substring search over indexed nodes.
func Query(ds *model.Dataset, read ContentReader, params Params) []Item {
	if ds == nil {
		return []Item{}
	}
	q := strings.ToLower(strings.TrimSpace(params.Query))
	if q == "" {
		return []Item{}
	}
	limit := params.Limit
	if limit <= 0 {
		limit = 50
	}
	files := make(map[int64]model.File, len(ds.Files))
	for _, f := range ds.Files {
		files[f.ID] = f
	}
	type nodeKey struct {
		fileID int64
		seq    int
	}
	linksByNode := make(map[nodeKey][]model.Link)
	for _, l := range ds.Links {
		k := nodeKey{fileID: l.FileID, seq: l.NodeSeq}
		linksByNode[k] = append(linksByNode[k], l)
	}
	type fileNode struct {
		file model.File
		node model.Node
	}
	var candidates []fileNode
	for _, n := range ds.Nodes {
		f, ok := files[n.FileID]
		if !ok {
			continue
		}
		if params.Kind != "" && !strings.EqualFold(strings.TrimSpace(n.Kind), params.Kind) {
			continue
		}
		if params.Tag != "" {
			found := false
			for _, t := range n.Tags {
				if t == params.Tag {
					found = true
					break
				}
			}
			if !found {
				continue
			}
		}
		candidates = append(candidates, fileNode{file: f, node: n})
	}
	sort.SliceStable(candidates, func(i, j int) bool {
		if candidates[i].file.RealPath != candidates[j].file.RealPath {
			return candidates[i].file.RealPath < candidates[j].file.RealPath
		}
		return candidates[i].node.Seq < candidates[j].node.Seq
	})
	contentCache := make(map[string][]byte)
	contentErr := make(map[string]bool)
	items := []Item{}
	for _, c := range candidates {
		n := c.node
		var fields []string
		if strings.Contains(strings.ToLower(n.Title), q) {
			fields = append(fields, "title")
		}
		for _, p := range n.Properties {
			if strings.Contains(strings.ToLower(p.Value), q) || strings.Contains(strings.ToLower(p.Key), q) {
				fields = append(fields, "property")
				break
			}
		}
		for _, t := range n.Tags {
			if strings.Contains(strings.ToLower(t), q) {
				fields = append(fields, "tag")
				break
			}
		}
		for _, l := range linksByNode[nodeKey{fileID: n.FileID, seq: n.Seq}] {
			if strings.Contains(strings.ToLower(l.Raw), q) || strings.Contains(strings.ToLower(l.Description), q) {
				fields = append(fields, "link")
				break
			}
		}
		snippet := ""
		// Body content is read from saved file bytes using DirectBodyRange.
		if !contentErr[c.file.RealPath] {
			content, ok := contentCache[c.file.RealPath]
			if !ok && read != nil {
				loaded, err := read(c.file.RealPath)
				if err != nil {
					contentErr[c.file.RealPath] = true
				} else {
					content = loaded
					contentCache[c.file.RealPath] = loaded
				}
			}
			if content != nil {
				start, end := n.DirectBodyRange.Start, n.DirectBodyRange.End
				if start >= 0 && end <= len(content) && start <= end {
					body := string(content[start:end])
					if idx, s := snippetFor(body, params.Query); idx >= 0 {
						if !containsString(fields, "body") {
							fields = append(fields, "body")
						}
						snippet = s
					}
				}
			}
		}
		if len(fields) == 0 {
			continue
		}
		if snippet == "" {
			snippet = n.Title
		}
		items = append(items, Item{File: c.file, Node: n, MatchedFields: fields, Snippet: snippet})
		if len(items) >= limit {
			break
		}
	}
	return items
}

func snippetFor(text, query string) (int, string) {
	lower := strings.ToLower(text)
	q := strings.ToLower(query)
	idx := strings.Index(lower, q)
	if idx < 0 {
		return -1, ""
	}
	// Return a UTF-8 safe snippet around the byte match, collapsing newlines.
	start := idx - 40
	if start < 0 {
		start = 0
	}
	for start > 0 && !utf8.RuneStart(text[start]) {
		start--
	}
	end := idx + len(q) + 40
	if end > len(text) {
		end = len(text)
	}
	for end > start && end < len(text) && !utf8.RuneStart(text[end]) {
		end--
	}
	s := strings.ReplaceAll(text[start:end], "\n", " ")
	s = strings.ReplaceAll(s, "\r", " ")
	return idx, strings.TrimSpace(s)
}

func containsString(list []string, s string) bool {
	for _, v := range list {
		if v == s {
			return true
		}
	}
	return false
}
