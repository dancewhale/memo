package document

import (
	"context"
	"errors"
	"unicode/utf8"
)

// Write-safety errors (D87, D128).
var (
	ErrVersionConflict       = errors.New("document: version conflict")
	ErrMultiSessionAmbiguous = errors.New("document: multiple active sessions for path")
	ErrApplyInFlight         = errors.New("document: apply already in flight")
	ErrRestorePending        = errors.New("document: restore pending")
	ErrInvalidEdit           = errors.New("document: invalid edit")
	ErrNoEditor              = errors.New("document: editor client not configured")
	ErrPathError             = errors.New("document: path error")
	ErrFileNotFound          = errors.New("document: file not found")
	ErrOpenDocument          = errors.New("document: file is open")
)

// Edit is a source-preserving byte replacement against a snapshot (D128).
type Edit struct {
	StartByte   int
	EndByte     int
	Replacement []byte
}

// WorkspaceEdit is the LSP WorkspaceEdit payload for memo/applyEdit (D118).
type WorkspaceEdit struct {
	DocumentChanges []TextDocumentEdit `json:"documentChanges"`
}

// TextDocumentEdit targets one document with its expected version.
type TextDocumentEdit struct {
	TextDocument VersionedTextDocumentIdentifier `json:"textDocument"`
	Edits        []TextEdit                      `json:"edits"`
}

// VersionedTextDocumentIdentifier names the document URI and version.
type VersionedTextDocumentIdentifier struct {
	URI     string `json:"uri"`
	Version int    `json:"version"`
}

// TextEdit is one LSP text edit using UTF-32 positions.
type TextEdit struct {
	Range   Range  `json:"range"`
	NewText string `json:"newText"`
}

// ApplyEditParams is the custom memo/applyEdit request params (D118, D128).
type ApplyEditParams struct {
	Session string        `json:"session"`
	Edit    WorkspaceEdit `json:"edit"`
}

// ApplyEditResult is the Emacs response to memo/applyEdit.
type ApplyEditResult struct {
	Applied       bool   `json:"applied"`
	FailureReason string `json:"failureReason,omitempty"`
	Persistence   string `json:"persistence,omitempty"`
}

// EditorClient sends memo/applyEdit requests to the LSP connection. The LSP
// transport implements this interface.
type EditorClient interface {
	ApplyEdit(ctx context.Context, connID ConnID, params ApplyEditParams) (ApplyEditResult, error)
}

// ApplyResult is the document-level result of ApplyToSession.
type ApplyResult struct {
	Applied       bool
	FailureReason string
	Persistence   string
}

// ValidateEdits checks edits are ascending, non-overlapping and within length.
func ValidateEdits(length int, edits []Edit) error {
	prevEnd := 0
	for i, e := range edits {
		if e.StartByte < 0 || e.EndByte < e.StartByte || e.EndByte > length {
			return ErrInvalidEdit
		}
		if i > 0 && e.StartByte < prevEnd {
			return ErrInvalidEdit
		}
		prevEnd = e.EndByte
	}
	return nil
}

// applyEditsBytes applies sorted non-overlapping byte edits to content.
func applyEditsBytes(content []byte, edits []Edit) ([]byte, error) {
	if err := ValidateEdits(len(content), edits); err != nil {
		return nil, err
	}
	// Verify no edit boundary splits a UTF-8 rune in valid content.
	if utf8.Valid(content) {
		for _, e := range edits {
			if e.StartByte < len(content) && !utf8.RuneStart(content[e.StartByte]) {
				return nil, ErrInvalidEdit
			}
			if e.EndByte < len(content) && !utf8.RuneStart(content[e.EndByte]) {
				return nil, ErrInvalidEdit
			}
		}
	}
	out := make([]byte, 0, len(content))
	prev := 0
	for _, e := range edits {
		out = append(out, content[prev:e.StartByte]...)
		out = append(out, e.Replacement...)
		prev = e.EndByte
	}
	out = append(out, content[prev:]...)
	return out, nil
}

// EditsToTextEdits converts byte-range edits on text to LSP UTF-32 edits.
func EditsToTextEdits(text []byte, edits []Edit) ([]TextEdit, error) {
	if err := ValidateEdits(len(text), edits); err != nil {
		return nil, err
	}
	if !utf8.Valid(text) {
		return nil, ErrInvalidText
	}
	out := make([]TextEdit, 0, len(edits))
	for _, e := range edits {
		start, ok := offsetToPosition(text, e.StartByte)
		if !ok {
			return nil, ErrInvalidEdit
		}
		end, ok := offsetToPosition(text, e.EndByte)
		if !ok {
			return nil, ErrInvalidEdit
		}
		out = append(out, TextEdit{Range: Range{Start: start, End: end}, NewText: string(e.Replacement)})
	}
	return out, nil
}

// offsetToPosition converts a byte offset to an LSP UTF-32 position.
func offsetToPosition(text []byte, off int) (Position, bool) {
	if off < 0 || off > len(text) {
		return Position{}, false
	}
	if off < len(text) && !utf8.RuneStart(text[off]) {
		return Position{}, false
	}
	line, char := 0, 0
	for i := 0; i < off; {
		if text[i] == '\n' {
			line++
			char = 0
			i++
			continue
		}
		_, size := utf8.DecodeRune(text[i:off])
		if size == 0 {
			return Position{}, false
		}
		i += size
		char++
	}
	return Position{Line: line, Character: char}, true
}

// ApplyToSession sends memo/applyEdit for the exact snapshot version and
// enforces the D128 in-flight gate: while waiting for the response, versions
// newer than the base version are not ready; a rolled-back apply-failed
// response marks restorePending until a higher-version full-text update.
func (s *Service) ApplyToSession(ctx context.Context, ref SessionRef, edits []Edit) (ApplyResult, error) {
	if ctx != nil && ctx.Err() != nil {
		return ApplyResult{}, ctx.Err()
	}
	s.mu.Lock()
	sess, ok := s.sessions[ref.Token]
	if !ok {
		s.mu.Unlock()
		return ApplyResult{}, ErrSessionChanged
	}
	if sess.applyInFlight {
		s.mu.Unlock()
		return ApplyResult{}, ErrApplyInFlight
	}
	cur := sess.current
	if cur.restorePending {
		s.mu.Unlock()
		return ApplyResult{}, ErrRestorePending
	}
	if cur.version != ref.Version {
		s.mu.Unlock()
		return ApplyResult{}, ErrVersionConflict
	}
	textEdits, err := EditsToTextEdits(cur.bytes(), edits)
	if err != nil {
		s.mu.Unlock()
		return ApplyResult{}, err
	}
	if s.editor == nil {
		s.mu.Unlock()
		return ApplyResult{}, ErrNoEditor
	}
	// Commit point: after this the request may reach Emacs. Cancellation is
	// not honored mid-apply; the response is awaited to learn the outcome.
	sess.applyInFlight = true
	sess.applyBaseVersion = cur.version
	token := sess.token
	uri := sess.uri
	connID := sess.key.ConnID
	s.mu.Unlock()

	params := ApplyEditParams{
		Session: string(token),
		Edit: WorkspaceEdit{DocumentChanges: []TextDocumentEdit{{
			TextDocument: VersionedTextDocumentIdentifier{URI: uri, Version: ref.Version},
			Edits:        textEdits,
		}}},
	}
	res, callErr := s.editor.ApplyEdit(context.Background(), connID, params)

	s.mu.Lock()
	if sess2, still := s.sessions[token]; still && sess2 == sess {
		sess.applyInFlight = false
		if callErr != nil || (!res.Applied && res.FailureReason == "apply-failed") {
			// Partial sync may have reached Go before rollback; block reads
			// until a higher-version full-text update (D101, D128).
			sess.restorePending = true
			cur2 := sess.current
			next := newSnapshot(cur2.token, cur2.accessPath, cur2.realPath, cur2.version, cur2.bytes(), true)
			next.cache = cur2.cache
			sess.current = next
		}
		wakeLocked(sess)
	}
	s.mu.Unlock()
	if callErr != nil {
		return ApplyResult{}, callErr
	}
	return ApplyResult{Applied: res.Applied, FailureReason: res.FailureReason, Persistence: res.Persistence}, nil
}
