// Package outline builds a browsable node outline from the unified index (D41, D126).
package outline

import "memo/internal/model"

// Node is a physical Org heading with its child outline entries.
type Node struct {
	model.Node `json:"node"`
	File       model.File `json:"file"`
	Children   []Node     `json:"children,omitempty"`
}

// Build returns top-level nodes for all files in dataset order.
func Build(ds *model.Dataset) []Node {
	if ds == nil {
		return nil
	}
	files := make(map[int64]model.File)
	for _, f := range ds.Files {
		files[f.ID] = f
	}
	byFile := make(map[int64][]model.Node)
	for _, n := range ds.Nodes {
		byFile[n.FileID] = append(byFile[n.FileID], n)
	}
	var out []Node
	// Dataset files are ordered by real path; dataset nodes by file and seq.
	seenFiles := map[int64]bool{}
	for _, f := range ds.Files {
		if seenFiles[f.ID] {
			continue
		}
		seenFiles[f.ID] = true
		nodes := byFile[f.ID]
		if len(nodes) == 0 {
			continue
		}
		tree := buildFileTree(nodes, f)
		out = append(out, tree...)
	}
	return out
}

// BuildFile returns the outline tree for a single file ID.
func BuildFile(ds *model.Dataset, fileID int64) []Node {
	if ds == nil {
		return nil
	}
	f, ok := ds.FileByID(fileID)
	if !ok {
		return nil
	}
	var nodes []model.Node
	for _, n := range ds.Nodes {
		if n.FileID == fileID {
			nodes = append(nodes, n)
		}
	}
	return buildFileTree(nodes, f)
}

func buildFileTree(nodes []model.Node, file model.File) []Node {
	// nodes are in document order (seq ascending).
	tree := make([]Node, len(nodes))
	indexBySeq := make(map[int]int, len(nodes))
	for i := range nodes {
		tree[i] = Node{Node: nodes[i], File: file}
		indexBySeq[nodes[i].Seq] = i
	}
	childrenByParent := make(map[int][]int)
	var roots []int
	for i, n := range nodes {
		if n.ParentSeq >= 0 {
			if _, ok := indexBySeq[n.ParentSeq]; ok {
				childrenByParent[n.ParentSeq] = append(childrenByParent[n.ParentSeq], i)
				continue
			}
		}
		roots = append(roots, i)
	}
	var attach func(i int) Node
	attach = func(i int) Node {
		node := tree[i]
		for _, ci := range childrenByParent[nodes[i].Seq] {
			node.Children = append(node.Children, attach(ci))
		}
		return node
	}
	out := make([]Node, 0, len(roots))
	for _, ri := range roots {
		out = append(out, attach(ri))
	}
	return out
}
