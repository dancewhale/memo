package relation

import (
	"sort"
	"strings"

	"memo/internal/model"
)

// NodeLocation identifies a node in a source file.
type NodeLocation struct {
	FileID     int64  `json:"fileId"`
	RealPath   string `json:"realPath"`
	AccessPath string `json:"accessPath,omitempty"`
	NodeSeq    int    `json:"nodeSeq"`
	OrgID      string `json:"orgId,omitempty"`
	Title      string `json:"title"`
	Kind       string `json:"kind,omitempty"`
}

// Item is one outgoing or incoming semantic relation link (D59, D60, D64, D66).
type Item struct {
	Direction    string          `json:"direction"` // incoming or outgoing
	Relation     string          `json:"relation"`
	Source       NodeLocation    `json:"source"`
	TargetOrgID  string          `json:"targetOrgId"`
	Target       *NodeLocation   `json:"target,omitempty"`
	TargetStatus string          `json:"targetStatus"` // ok, missing, ambiguous
	Raw          string          `json:"raw"`
	Range        model.ByteRange `json:"range"`
}

// QueryParams filters the relation query.
type QueryParams struct {
	OrgID     string `json:"orgId"`
	Relation  string `json:"relation,omitempty"`
	Direction string `json:"direction,omitempty"` // incoming, outgoing, both (default)
}

// Query returns semantic relations involving OrgID. Only registered memo-*
// relations with explicit id: targets are considered; plain id: links stay
// ordinary references (D61–D63).
func Query(ds *model.Dataset, params QueryParams) []Item {
	if ds == nil || params.OrgID == "" {
		return []Item{}
	}
	direction := strings.ToLower(strings.TrimSpace(params.Direction))
	if direction == "" {
		direction = "both"
	}
	files := make(map[int64]model.File, len(ds.Files))
	for _, f := range ds.Files {
		files[f.ID] = f
	}
	type nodeKey struct {
		fileID int64
		seq    int
	}
	nodes := make(map[nodeKey]model.Node)
	targets := make(map[string][]model.Node)
	for _, n := range ds.Nodes {
		nodes[nodeKey{n.FileID, n.Seq}] = n
		if n.OrgID != "" {
			targets[n.OrgID] = append(targets[n.OrgID], n)
		}
	}
	locOf := func(n model.Node) NodeLocation {
		f := files[n.FileID]
		return NodeLocation{
			FileID: n.FileID, RealPath: f.RealPath, AccessPath: f.AccessPath,
			NodeSeq: n.Seq, OrgID: n.OrgID, Title: n.Title, Kind: n.Kind,
		}
	}
	resolveTarget := func(orgID string) (*NodeLocation, string) {
		list := targets[orgID]
		switch len(list) {
		case 0:
			return nil, "missing"
		case 1:
			loc := locOf(list[0])
			return &loc, "ok"
		default:
			return nil, "ambiguous"
		}
	}
	var items []Item
	for _, l := range ds.Links {
		if !KnownRelations[l.Protocol] {
			continue
		}
		if params.Relation != "" && l.Protocol != params.Relation {
			continue
		}
		srcNode, ok := nodes[nodeKey{l.FileID, l.NodeSeq}]
		if !ok {
			continue
		}
		isOutgoing := srcNode.OrgID != "" && srcNode.OrgID == params.OrgID
		isIncoming := l.TargetSource == "id" && l.TargetID == params.OrgID
		if !isOutgoing && !isIncoming {
			continue
		}
		targetOrgID := l.TargetID
		target, status := resolveTarget(targetOrgID)
		base := Item{
			Relation:     l.Protocol,
			Source:       locOf(srcNode),
			TargetOrgID:  targetOrgID,
			Target:       target,
			TargetStatus: status,
			Raw:          l.Raw,
			Range:        l.Range,
		}
		if (direction == "outgoing" || direction == "both") && isOutgoing {
			it := base
			it.Direction = "outgoing"
			items = append(items, it)
		}
		if (direction == "incoming" || direction == "both") && isIncoming && !isOutgoing {
			it := base
			it.Direction = "incoming"
			items = append(items, it)
		}
	}
	sort.SliceStable(items, func(i, j int) bool {
		a, b := items[i], items[j]
		if a.Source.RealPath != b.Source.RealPath {
			return a.Source.RealPath < b.Source.RealPath
		}
		if a.Source.NodeSeq != b.Source.NodeSeq {
			return a.Source.NodeSeq < b.Source.NodeSeq
		}
		if a.Relation != b.Relation {
			return a.Relation < b.Relation
		}
		return a.TargetOrgID < b.TargetOrgID
	})
	if items == nil {
		return []Item{}
	}
	return items
}
