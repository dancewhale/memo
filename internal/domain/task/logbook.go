package task

import (
	"fmt"
	"strings"
	"time"

	"memo/internal/document"
	"memo/internal/org"
)

// completionLogEdit builds a source-preserving edit appending a state
// transition line with a stable completion occurrence ID (D138) to the node's
// LOGBOOK drawer, creating the drawer when absent.
func completionLogEdit(doc *org.Document, node org.Node, from, to string) (document.Edit, error) {
	id, err := generateUniqueUUID(doc)
	if err != nil {
		return document.Edit{}, err
	}
	ts := time.Now().Format("2006-01-02 Mon 15:04")
	line := fmt.Sprintf("- State %q from %q [%s] :MEMO_COMPLETION_ID: %s", to, from, ts, id)
	content := doc.Content
	start := node.HeadingRange.End
	end := node.SubtreeRange.End
	if start < 0 {
		start = 0
	}
	if end > len(content) {
		end = len(content)
	}
	if end < start {
		end = start
	}
	// Look for an existing LOGBOOK drawer in the node's own section.
	for i := start; i < end; {
		lineEnd := i
		for lineEnd < end && content[lineEnd] != '\n' {
			lineEnd++
		}
		if strings.EqualFold(strings.TrimSpace(string(content[i:lineEnd])), ":LOGBOOK:") {
			pos := lineEnd
			if pos < end && content[pos] == '\n' {
				pos++
			} else {
				pos = end
			}
			for j := pos; j < end; {
				jEnd := j
				for jEnd < end && content[jEnd] != '\n' {
					jEnd++
				}
				if strings.EqualFold(strings.TrimSpace(string(content[j:jEnd])), ":END:") {
					return document.Edit{
						StartByte: j, EndByte: j,
						Replacement: []byte(line + "\n"),
					}, nil
				}
				if jEnd >= end {
					break
				}
				j = jEnd + 1
			}
			// Unclosed drawer: append at its end conservatively.
			repl := "\n" + line
			return document.Edit{StartByte: end, EndByte: end, Replacement: []byte(repl)}, nil
		}
		if lineEnd >= end {
			break
		}
		i = lineEnd + 1
	}
	bodyStart := node.DirectBodyRange.Start
	if bodyStart < start || bodyStart > end {
		bodyStart = end
	}
	text := ":LOGBOOK:\n" + line + "\n:END:\n"
	if bodyStart > 0 && bodyStart <= len(content) && content[bodyStart-1] != '\n' {
		text = "\n" + text
	}
	return document.Edit{
		StartByte: bodyStart, EndByte: bodyStart,
		Replacement: []byte(text),
	}, nil
}
