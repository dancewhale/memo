// Package org implements a source-preserving subset Org parser (D126).
// It parses UTF-8 content, keeps byte offsets into the original bytes, and
// does not depend on storage, Emacs, LSP or domain modules.
package org

import (
	"crypto/sha256"
	"encoding/hex"
	"errors"
	"fmt"
	"regexp"
	"strings"
	"unicode/utf8"
)

// ParserVersion identifies the parsing rules; bump when output semantics change.
const ParserVersion = 1

// ByteRange is a half-open UTF-8 byte range [Start, End).
type ByteRange struct {
	Start int `json:"start"`
	End   int `json:"end"`
}

// Document is the parse output for one Org file.
type Document struct {
	Path          string    `json:"path"`
	ContentHash   string    `json:"contentHash"`
	ParserVersion int       `json:"parserVersion"`
	Keywords      []Keyword `json:"keywords"`
	Nodes         []Node    `json:"nodes"`
	Links         []Link    `json:"links"`
	Content       []byte    `json:"-"`
}

// Keyword is a #+KEY: value line outside blocks.
type Keyword struct {
	Name  string    `json:"name"`
	Value string    `json:"value"`
	Range ByteRange `json:"range"`
}

// Node is one Org heading with its direct content.
type Node struct {
	Seq             int        `json:"seq"`
	ParentSeq       int        `json:"parentSeq"` // -1 for top-level
	ChildSeqs       []int      `json:"childSeqs"`
	Level           int        `json:"level"`
	Title           string     `json:"title"`
	TodoKeyword     string     `json:"todoKeyword"`
	TodoRange       ByteRange  `json:"todoRange"`
	Priority        string     `json:"priority"`
	Tags            []string   `json:"tags"`
	OrgID           string     `json:"orgID"`
	Kind            string     `json:"kind"`
	HeadingRange    ByteRange  `json:"headingRange"` // heading line without line ending
	SubtreeRange    ByteRange  `json:"subtreeRange"`
	DirectBodyRange ByteRange  `json:"directBodyRange"` // section after leading planning/drawers
	Properties      []Property `json:"properties"`
	Planning        Planning   `json:"planning"`
	LogEvents       []LogEvent `json:"logEvents"`
}

// Property is a :KEY: value entry from a :PROPERTIES: drawer.
type Property struct {
	Key   string    `json:"key"`
	Value string    `json:"value"`
	Range ByteRange `json:"range"`
}

// Planning holds SCHEDULED, DEADLINE and CLOSED timestamps on planning lines.
type Planning struct {
	Scheduled []Timestamp `json:"scheduled,omitempty"`
	Deadline  []Timestamp `json:"deadline,omitempty"`
	Closed    []Timestamp `json:"closed,omitempty"`
	Range     ByteRange   `json:"range"`
	Present   bool        `json:"present"`
}

// LogEvent is a state change or clock entry from a :LOGBOOK: drawer.
type LogEvent struct {
	Seq          int        `json:"seq"`  // per-node document order
	Type         string     `json:"type"` // "state" or "clock"
	OccurrenceID string     `json:"occurrenceId,omitempty"`
	TargetState  string     `json:"targetState,omitempty"`
	FromState    string     `json:"fromState,omitempty"`
	Timestamp    Timestamp  `json:"timestamp"`
	EndTimestamp *Timestamp `json:"endTimestamp,omitempty"`
	Duration     string     `json:"duration,omitempty"`
	Raw          string     `json:"raw"`
	Range        ByteRange  `json:"range"`
}

// Link is a bracket link [[target][description]] or [[target]].
type Link struct {
	NodeSeq      int       `json:"nodeSeq"`
	Raw          string    `json:"raw"`
	Target       string    `json:"target"`
	Description  string    `json:"description"`
	Protocol     string    `json:"protocol"`     // memo-supports, id, https, ...
	Path         string    `json:"path"`         // target without protocol prefix
	TargetSource string    `json:"targetSource"` // id: source when present
	TargetID     string    `json:"targetID"`
	Range        ByteRange `json:"range"`
}

var (
	headingRe      = regexp.MustCompile(`^(\*+)[ \t]*(.*)$`)
	todoKeywords   = map[string]bool{"TODO": true, "DOING": true, "WAITING": true, "DONE": true, "CANCELLED": true, "PROJ": true}
	priorityRe     = regexp.MustCompile(`^\[#([A-Za-z0-9])\](?:[ \t]+|$)`)
	tagsRe         = regexp.MustCompile(`(?:^|[ \t]+)(:([^:\s]+:)+)[ \t]*$`)
	keywordRe      = regexp.MustCompile(`^#\+([A-Za-z0-9_-]+):[ \t]*(.*)$`)
	blockBeginRe   = regexp.MustCompile(`(?i)^[ \t]*#\+begin_([A-Za-z0-9_-]+)`)
	blockEndRe     = regexp.MustCompile(`(?i)^[ \t]*#\+end_([A-Za-z0-9_-]+)[ \t]*$`)
	drawerStartRe  = regexp.MustCompile(`^[ \t]*:([A-Za-z0-9_-]+):[ \t]*$`)
	drawerEndRe    = regexp.MustCompile(`^[ \t]*:END:[ \t]*$`)
	propertyLineRe = regexp.MustCompile(`^[ \t]*:([^:\s]+):[ \t]*(.*)$`)
	planningLineRe = regexp.MustCompile(`(?i)^[ \t]*(?:SCHEDULED|DEADLINE|CLOSED):`)
	planningItemRe = regexp.MustCompile(`(?i)(SCHEDULED|DEADLINE|CLOSED):[ \t]*(<[^>]+>|\[[^\]]+\])`)
	stateLineRe    = regexp.MustCompile(`^[ \t]*-[ \t]+State[ \t]+"([^"]*)"[ \t]+from[ \t]+"([^"]*)"(?:[ \t]+from[ \t]+"[^"]*")?`)
	occurrenceRe   = regexp.MustCompile(`(?i):MEMO_COMPLETION_ID:[ \t]*([A-Za-z0-9-]+)`)
	clockLineRe    = regexp.MustCompile(`^[ \t]*CLOCK:[ \t]*(\[[^\]]+\])(?:[ \t]*--[ \t]*(\[[^\]]+\]))?(?:[ \t]*=>[ \t]*(\S+))?`)
	linkRe         = regexp.MustCompile(`\[\[([^\[\]]+)\](?:\[([^\[\]]*)\])?\]`)
)

type lineInfo struct {
	start   int // byte offset of line start
	content int // byte offset of line end excluding \r and \n
	next    int // byte offset after line ending
	text    string
}

func splitLines(content []byte) []lineInfo {
	var lines []lineInfo
	start := 0
	for start < len(content) {
		idx := start
		for idx < len(content) && content[idx] != '\n' {
			idx++
		}
		contentEnd := idx
		if contentEnd > start && content[contentEnd-1] == '\r' {
			contentEnd--
		}
		next := idx
		if next < len(content) && content[next] == '\n' {
			next++
		}
		lines = append(lines, lineInfo{
			start:   start,
			content: contentEnd,
			next:    next,
			text:    string(content[start:contentEnd]),
		})
		start = next
	}
	return lines
}

// Parse parses an Org document. Content must be valid UTF-8.
func Parse(path string, content []byte) (*Document, error) {
	if !utf8.Valid(content) {
		return nil, errors.New("org: content is not valid UTF-8")
	}
	sum := sha256.Sum256(content)
	doc := &Document{
		Path:          path,
		ContentHash:   hex.EncodeToString(sum[:]),
		ParserVersion: ParserVersion,
		Keywords:      []Keyword{},
		Nodes:         []Node{},
		Links:         []Link{},
		Content:       content,
	}
	lines := splitLines(content)

	// Pass 1: find headings and document keywords outside blocks.
	type headingInfo struct {
		lineIdx int
		node    Node
	}
	var headings []headingInfo
	blockName := ""
	for i, ln := range lines {
		if blockName != "" {
			if m := blockEndRe.FindStringSubmatch(ln.text); m != nil && strings.EqualFold(m[1], blockName) {
				blockName = ""
			}
			continue
		}
		if m := blockBeginRe.FindStringSubmatch(ln.text); m != nil {
			blockName = m[1]
			continue
		}
		if m := keywordRe.FindStringSubmatch(ln.text); m != nil {
			doc.Keywords = append(doc.Keywords, Keyword{
				Name:  m[1],
				Value: strings.TrimSpace(m[2]),
				Range: ByteRange{Start: ln.start, End: ln.content},
			})
			continue
		}
		if m := headingRe.FindStringSubmatch(ln.text); m != nil {
			level := len(m[1])
			// Org requires whitespace (or end) after the stars.
			afterStars := m[2]
			if len(m[1]) < len(ln.text) && ln.text[len(m[1])] != ' ' && ln.text[len(m[1])] != '\t' {
				continue
			}
			node := parseHeadingText(afterStars)
			node.Level = level
			node.HeadingRange = ByteRange{Start: ln.start, End: ln.content}
			node.ChildSeqs = []int{}
			node.Properties = []Property{}
			// Locate the TODO keyword bytes in the original heading line.
			if node.TodoKeyword != "" {
				idx := len(m[1])
				for idx < len(ln.text) && (ln.text[idx] == ' ' || ln.text[idx] == '\t') {
					idx++
				}
				node.TodoRange = ByteRange{Start: ln.start + idx, End: ln.start + idx + len(node.TodoKeyword)}
			}
			headings = append(headings, headingInfo{lineIdx: i, node: node})
		}
	}

	// Build flat nodes with parent/child links.
	doc.Nodes = make([]Node, len(headings))
	stack := []int{}
	for i, h := range headings {
		node := h.node
		node.Seq = i
		node.ParentSeq = -1
		for len(stack) > 0 && doc.Nodes[stack[len(stack)-1]].Level >= node.Level {
			stack = stack[:len(stack)-1]
		}
		if len(stack) > 0 {
			parent := stack[len(stack)-1]
			node.ParentSeq = parent
			doc.Nodes[parent].ChildSeqs = append(doc.Nodes[parent].ChildSeqs, i)
		}
		doc.Nodes[i] = node
		stack = append(stack, i)
	}

	// Compute subtree ranges.
	for i := range doc.Nodes {
		end := len(content)
		for j := i + 1; j < len(doc.Nodes); j++ {
			if doc.Nodes[j].Level <= doc.Nodes[i].Level {
				end = doc.Nodes[j].HeadingRange.Start
				break
			}
		}
		doc.Nodes[i].SubtreeRange = ByteRange{Start: doc.Nodes[i].HeadingRange.Start, End: end}
	}

	// Map node sequence -> heading line index for direct content ranges.
	headingLineBySeq := make([]int, len(headings))
	for i, h := range headings {
		headingLineBySeq[i] = h.lineIdx
	}

	// Pass 2: parse each node's direct content.
	for i := range doc.Nodes {
		node := &doc.Nodes[i]
		directEnd := node.SubtreeRange.End
		if i+1 < len(doc.Nodes) && doc.Nodes[i+1].ParentSeq == i {
			directEnd = doc.Nodes[i+1].HeadingRange.Start
		}
		contentStart := lineEndAfter(lines, headingLineBySeq[i])
		if contentStart <= directEnd {
			parseNodeSection(doc, node, content, lines, contentStart, directEnd)
		}
		parseLinks(doc, i, string(content[node.HeadingRange.Start:node.HeadingRange.End]), node.HeadingRange.Start)
	}

	return doc, nil
}

func lineEndAfter(lines []lineInfo, lineIdx int) int {
	if lineIdx < 0 || lineIdx >= len(lines) {
		return 0
	}
	return lines[lineIdx].next
}

func parseHeadingText(rest string) Node {
	node := Node{Tags: []string{}}
	rest = strings.TrimLeft(rest, " \t")
	// TODO keyword.
	if rest != "" {
		token := rest
		if idx := strings.IndexAny(rest, " \t"); idx >= 0 {
			token = rest[:idx]
		}
		if todoKeywords[token] {
			node.TodoKeyword = token
			rest = strings.TrimLeft(rest[len(token):], " \t")
		}
	}
	// Priority.
	if m := priorityRe.FindStringSubmatch(rest); m != nil {
		node.Priority = m[1]
		rest = rest[len(m[0]):]
	}
	// Tags at the end.
	if m := tagsRe.FindStringSubmatchIndex(rest); m != nil {
		tagGroup := rest[m[2]:m[3]]
		trimmed := strings.Trim(tagGroup, ":")
		for _, tag := range strings.Split(trimmed, ":") {
			if tag != "" {
				node.Tags = append(node.Tags, tag)
			}
		}
		rest = rest[:m[0]]
	}
	node.Title = strings.TrimSpace(rest)
	return node
}

func parseNodeSection(doc *Document, node *Node, content []byte, lines []lineInfo, start, end int) {
	// Find the line index range intersecting [start, end).
	firstLine := -1
	for i := range lines {
		if lines[i].next > start && lines[i].start < end {
			firstLine = i
			break
		}
	}
	if firstLine < 0 {
		node.DirectBodyRange = ByteRange{Start: end, End: end}
		return
	}
	lastLine := firstLine
	for lastLine+1 < len(lines) && lines[lastLine+1].start < end {
		lastLine++
	}

	leading := true
	bodyStart := end
	inBlock := false
	blockName := ""
	eventSeq := 0
	i := firstLine
	for i <= lastLine {
		ln := lines[i]
		if ln.start < start {
			i++
			continue
		}
		if ln.start >= end {
			break
		}
		if inBlock {
			if m := blockEndRe.FindStringSubmatch(ln.text); m != nil && strings.EqualFold(m[1], blockName) {
				inBlock = false
				blockName = ""
			}
			i++
			continue
		}
		if m := blockBeginRe.FindStringSubmatch(ln.text); m != nil {
			if leading {
				leading = false
				bodyStart = ln.start
			}
			inBlock = true
			blockName = m[1]
			i++
			continue
		}
		if leading {
			if planningLineRe.MatchString(ln.text) {
				parsePlanningLine(node, ln.text, ln.start)
				i++
				continue
			}
			if dm := drawerStartRe.FindStringSubmatch(ln.text); dm != nil {
				name := strings.ToUpper(dm[1])
				next := parseDrawer(node, lines, i, lastLine, name, &eventSeq)
				i = next
				continue
			}
			leading = false
			bodyStart = ln.start
		}
		// Body line: parse non-leading drawers, links and log events.
		if dm := drawerStartRe.FindStringSubmatch(ln.text); dm != nil {
			name := strings.ToUpper(dm[1])
			next := parseDrawer(node, lines, i, lastLine, name, &eventSeq)
			i = next
			continue
		}
		trimmed := strings.TrimSpace(ln.text)
		if strings.HasPrefix(trimmed, "# ") || trimmed == "#" || strings.HasPrefix(trimmed, "#\t") {
			i++
			continue
		}
		parseLinks(doc, node.Seq, ln.text, ln.start)
		i++
	}
	node.DirectBodyRange = ByteRange{Start: bodyStart, End: end}
	node.Planning.Range = ByteRange{}
	_ = content
}

func parsePlanningLine(node *Node, text string, lineStart int) {
	matches := planningItemRe.FindAllStringSubmatchIndex(text, -1)
	if len(matches) == 0 {
		return
	}
	for _, m := range matches {
		kw := strings.ToUpper(text[m[2]:m[3]])
		raw := text[m[4]:m[5]]
		absStart := lineStart + m[4]
		ts, ok := ParseTimestamp(raw)
		if !ok {
			continue
		}
		ts.Range = ByteRange{Start: absStart, End: absStart + len(raw)}
		switch kw {
		case "SCHEDULED":
			node.Planning.Scheduled = append(node.Planning.Scheduled, ts)
		case "DEADLINE":
			node.Planning.Deadline = append(node.Planning.Deadline, ts)
		case "CLOSED":
			node.Planning.Closed = append(node.Planning.Closed, ts)
		}
		node.Planning.Present = true
	}
	if node.Planning.Present && node.Planning.Range == (ByteRange{}) {
		node.Planning.Range = ByteRange{Start: lineStart, End: lineStart + len(text)}
	}
}

// parseDrawer parses a drawer starting at lines[startIdx]. It returns the
// index of the first line after the drawer.
func parseDrawer(node *Node, lines []lineInfo, startIdx, lastLine int, name string, eventSeq *int) int {
	endIdx := startIdx + 1
	for endIdx <= lastLine && !drawerEndRe.MatchString(lines[endIdx].text) {
		endIdx++
	}
	bodyEnd := endIdx
	if bodyEnd > lastLine+1 {
		bodyEnd = lastLine + 1
	}
	for j := startIdx + 1; j < bodyEnd && j <= lastLine; j++ {
		ln := lines[j]
		switch name {
		case "PROPERTIES":
			if m := propertyLineRe.FindStringSubmatch(ln.text); m != nil {
				key := strings.TrimSpace(m[1])
				value := strings.TrimSpace(m[2])
				node.Properties = append(node.Properties, Property{
					Key:   key,
					Value: value,
					Range: ByteRange{Start: ln.start, End: ln.content},
				})
				if strings.EqualFold(key, "ID") && node.OrgID == "" {
					node.OrgID = value
				}
				if strings.EqualFold(key, "KIND") && node.Kind == "" {
					node.Kind = value
				}
			}
		case "LOGBOOK":
			parseLogbookLine(node, ln, eventSeq)
		}
	}
	if endIdx <= lastLine {
		return endIdx + 1
	}
	return lastLine + 1
}

func parseLogbookLine(node *Node, ln lineInfo, eventSeq *int) {
	text := ln.text
	if m := stateLineRe.FindStringSubmatch(text); m != nil {
		rawTS := timestampRe.FindString(text)
		if rawTS == "" {
			return
		}
		ts, ok := ParseTimestamp(rawTS)
		if !ok {
			return
		}
		idx := strings.Index(text, rawTS)
		ts.Range = ByteRange{Start: ln.start + idx, End: ln.start + idx + len(rawTS)}
		occ := ""
		if om := occurrenceRe.FindStringSubmatch(text); om != nil {
			occ = om[1]
		}
		node.LogEvents = append(node.LogEvents, LogEvent{
			Seq:          *eventSeq,
			Type:         "state",
			OccurrenceID: occ,
			TargetState:  m[1],
			FromState:    m[2],
			Timestamp:    ts,
			Raw:          strings.TrimSpace(text),
			Range:        ByteRange{Start: ln.start, End: ln.content},
		})
		*eventSeq++
		return
	}
	if m := clockLineRe.FindStringSubmatch(text); m != nil {
		ts, ok := ParseTimestamp(m[1])
		if !ok {
			return
		}
		idx := strings.Index(text, m[1])
		ts.Range = ByteRange{Start: ln.start + idx, End: ln.start + idx + len(m[1])}
		ev := LogEvent{
			Seq:       *eventSeq,
			Type:      "clock",
			Timestamp: ts,
			Duration:  m[3],
			Raw:       strings.TrimSpace(text),
			Range:     ByteRange{Start: ln.start, End: ln.content},
		}
		if m[2] != "" {
			if endTS, ok := ParseTimestamp(m[2]); ok {
				endIdx := strings.Index(text, m[2])
				endTS.Range = ByteRange{Start: ln.start + endIdx, End: ln.start + endIdx + len(m[2])}
				ev.EndTimestamp = &endTS
			}
		}
		node.LogEvents = append(node.LogEvents, ev)
		*eventSeq++
	}
}

func parseLinks(doc *Document, nodeSeq int, text string, lineStart int) {
	for _, m := range linkRe.FindAllStringSubmatchIndex(text, -1) {
		raw := text[m[0]:m[1]]
		target := text[m[2]:m[3]]
		description := ""
		if m[4] >= 0 {
			description = text[m[4]:m[5]]
		}
		protocol, path := splitProtocol(target)
		link := Link{
			NodeSeq:     nodeSeq,
			Raw:         raw,
			Target:      target,
			Description: description,
			Protocol:    protocol,
			Path:        path,
			Range:       ByteRange{Start: lineStart + m[0], End: lineStart + m[1]},
		}
		switch {
		case strings.HasPrefix(protocol, "memo-"):
			link.TargetSource, link.TargetID = splitProtocol(path)
			if link.TargetSource == "" {
				link.TargetID = ""
			}
		case protocol == "id":
			link.TargetSource = "id"
			link.TargetID = path
		}
		doc.Links = append(doc.Links, link)
	}
}

func splitProtocol(target string) (protocol, path string) {
	if idx := strings.IndexByte(target, ':'); idx >= 0 {
		return target[:idx], target[idx+1:]
	}
	return "", target
}

// FormatRange returns fmt.Sprint style shorthand useful in diagnostics.
func (r ByteRange) String() string {
	return fmt.Sprintf("[%d,%d)", r.Start, r.End)
}
