package document

import "unicode/utf8"

// applyContentChanges applies LSP changes sequentially using UTF-32 code-point
// positions. full is true when any change replaces the entire text (nil range).
func applyContentChanges(text []byte, changes []ContentChange) (result []byte, full bool, err error) {
	cur := make([]byte, len(text))
	copy(cur, text)
	for _, ch := range changes {
		if ch.Range == nil {
			full = true
			cur = []byte(ch.Text)
			continue
		}
		if !utf8.Valid(cur) || !utf8.ValidString(ch.Text) {
			return nil, false, ErrInvalidText
		}
		start, ok := positionToOffset(cur, ch.Range.Start)
		if !ok {
			return nil, false, ErrInvalidRange
		}
		end, ok := positionToOffset(cur, ch.Range.End)
		if !ok || start > end {
			return nil, false, ErrInvalidRange
		}
		prefix := cur[:start]
		suffix := cur[end:]
		next := make([]byte, 0, len(prefix)+len(ch.Text)+len(suffix))
		next = append(next, prefix...)
		next = append(next, ch.Text...)
		next = append(next, suffix...)
		cur = next
	}
	return cur, full, nil
}

// positionToOffset converts an LSP UTF-32 line/character position to a byte
// offset in text.
func positionToOffset(text []byte, pos Position) (int, bool) {
	if pos.Line < 0 || pos.Character < 0 {
		return 0, false
	}
	// Find the start of the target line in bytes.
	line := 0
	i := 0
	for line < pos.Line {
		for i < len(text) && text[i] != '\n' {
			i++
		}
		if i >= len(text) {
			return 0, false
		}
		i++ // skip '\n'
		line++
	}
	lineStart := i
	// Find line end (excluding '\n', including '\r' if CRLF).
	lineEnd := lineStart
	for lineEnd < len(text) && text[lineEnd] != '\n' {
		lineEnd++
	}
	// Advance Character Unicode code points (UTF-32) within the line.
	off := lineStart
	count := 0
	for off < lineEnd && count < pos.Character {
		_, size := utf8.DecodeRune(text[off:lineEnd])
		if size == 0 {
			return 0, false
		}
		off += size
		count++
	}
	if count < pos.Character {
		return 0, false
	}
	return off, true
}
