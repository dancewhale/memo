package index

import (
	"memo/internal/model"
	"memo/internal/org"
)

func convertDocument(accessPath, realPath string, doc *org.Document) IndexedFile {
	file := model.File{
		AccessPath:    accessPath,
		RealPath:      realPath,
		ContentHash:   doc.ContentHash,
		ParserVersion: doc.ParserVersion,
		Status:        model.StatusIndexed,
	}
	nodes := make([]model.Node, 0, len(doc.Nodes))
	for _, n := range doc.Nodes {
		node := model.Node{
			Seq:             n.Seq,
			ParentSeq:       n.ParentSeq,
			ChildSeqs:       append([]int(nil), n.ChildSeqs...),
			Level:           n.Level,
			Title:           n.Title,
			TodoKeyword:     n.TodoKeyword,
			TodoRange:       model.ByteRange{Start: n.TodoRange.Start, End: n.TodoRange.End},
			Priority:        n.Priority,
			Kind:            n.Kind,
			OrgID:           n.OrgID,
			Tags:            append([]string(nil), n.Tags...),
			Planning:        convertPlanning(n.Planning),
			HeadingRange:    model.ByteRange{Start: n.HeadingRange.Start, End: n.HeadingRange.End},
			SubtreeRange:    model.ByteRange{Start: n.SubtreeRange.Start, End: n.SubtreeRange.End},
			DirectBodyRange: model.ByteRange{Start: n.DirectBodyRange.Start, End: n.DirectBodyRange.End},
		}
		for _, p := range n.Properties {
			node.Properties = append(node.Properties, model.Property{Key: p.Key, Value: p.Value})
		}
		for _, ev := range n.LogEvents {
			mev := model.LogEvent{
				Seq:          ev.Seq,
				Type:         ev.Type,
				OccurrenceID: ev.OccurrenceID,
				TargetState:  ev.TargetState,
				FromState:    ev.FromState,
				Timestamp:    convertTimestamp(ev.Timestamp),
				Duration:     ev.Duration,
				Raw:          ev.Raw,
				Range:        model.ByteRange{Start: ev.Range.Start, End: ev.Range.End},
			}
			if ev.EndTimestamp != nil {
				t := convertTimestamp(*ev.EndTimestamp)
				mev.EndTimestamp = &t
			}
			node.LogEvents = append(node.LogEvents, mev)
		}
		nodes = append(nodes, node)
	}
	links := make([]model.Link, 0, len(doc.Links))
	for _, l := range doc.Links {
		links = append(links, model.Link{
			NodeSeq:      l.NodeSeq,
			Raw:          l.Raw,
			Target:       l.Target,
			Description:  l.Description,
			Protocol:     l.Protocol,
			Path:         l.Path,
			TargetSource: l.TargetSource,
			TargetID:     l.TargetID,
			Range:        model.ByteRange{Start: l.Range.Start, End: l.Range.End},
		})
	}
	return IndexedFile{File: file, Nodes: nodes, Links: links}
}

func convertPlanning(p org.Planning) model.Planning {
	var out model.Planning
	for _, t := range p.Scheduled {
		out.Scheduled = append(out.Scheduled, convertTimestamp(t))
	}
	for _, t := range p.Deadline {
		out.Deadline = append(out.Deadline, convertTimestamp(t))
	}
	for _, t := range p.Closed {
		out.Closed = append(out.Closed, convertTimestamp(t))
	}
	return out
}

func convertTimestamp(t org.Timestamp) model.Timestamp {
	return model.Timestamp{
		Raw:        t.Raw,
		Active:     t.Active,
		Year:       t.Year,
		Month:      t.Month,
		Day:        t.Day,
		HasTime:    t.HasTime,
		Hour:       t.Hour,
		Minute:     t.Minute,
		HasEndTime: t.HasEndTime,
		EndHour:    t.EndHour,
		EndMinute:  t.EndMinute,
	}
}
