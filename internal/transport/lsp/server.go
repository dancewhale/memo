// Package lsp implements the LSP Unix-socket transport subset needed by Eglot
// for S1 (D123, D125). It keeps per-connection minimal document state; Live
// snapshots and tokens are added in S3.
package lsp

import (
	"context"
	"encoding/json"
	"errors"
	"net"
	"sync"

	"memo/internal/jsonrpc"
)

const (
	ServerName    = "memo"
	ServerVersion = "0.0.0-s1"
)

// Position is an LSP position (UTF-32 code units per D125/D127).
type Position struct {
	Line      int `json:"line"`
	Character int `json:"character"`
}

// Range is an LSP range.
type Range struct {
	Start Position `json:"start"`
	End   Position `json:"end"`
}

// Options configures the LSP server.
type Options struct {
	MaxMessageBytes int64
}

// Document is the minimal per-connection document state tracked in S1.
type Document struct {
	URI     string
	Version int
	Text    string
	Open    bool
	Saved   bool
}

type connState struct {
	mu          sync.Mutex
	initialized bool
	shutdown    bool
	docs        map[string]*Document
}

// Server accepts LSP connections over a Unix socket listener.
type Server struct {
	maxMessageBytes int64

	mu     sync.Mutex
	conns  map[uint64]*jsonrpc.Conn
	states map[uint64]*connState
	closed bool
	nextID uint64
}

// NewServer creates an LSP server.
func NewServer(opts Options) *Server {
	maxSize := opts.MaxMessageBytes
	if maxSize <= 0 {
		maxSize = jsonrpc.DefaultMaxMessageBytes
	}
	return &Server{
		maxMessageBytes: maxSize,
		conns:           make(map[uint64]*jsonrpc.Conn),
		states:          make(map[uint64]*connState),
	}
}

// Serve accepts connections until the listener is closed or the server shuts
// down.
func (s *Server) Serve(l net.Listener) error {
	for {
		rwc, err := l.Accept()
		if err != nil {
			s.mu.Lock()
			closed := s.closed
			s.mu.Unlock()
			if closed || errors.Is(err, net.ErrClosed) {
				return nil
			}
			return err
		}
		s.serveConn(rwc)
	}
}

func (s *Server) serveConn(rwc net.Conn) {
	s.mu.Lock()
	if s.closed {
		s.mu.Unlock()
		rwc.Close()
		return
	}
	s.nextID++
	id := s.nextID
	state := &connState{docs: make(map[string]*Document)}
	s.states[id] = state
	s.mu.Unlock()

	h := &connHandler{srv: s, state: state}
	conn := jsonrpc.Serve(id, context.Background(), rwc, h, jsonrpc.Options{MaxMessageBytes: s.maxMessageBytes})
	h.conn = conn

	s.mu.Lock()
	if s.closed {
		s.mu.Unlock()
		conn.Close()
		return
	}
	s.conns[id] = conn
	s.mu.Unlock()

	go func() {
		<-conn.Done()
		s.mu.Lock()
		delete(s.conns, id)
		delete(s.states, id)
		s.mu.Unlock()
	}()
}

// Close closes all connections. It does not change state for other servers.
func (s *Server) Close() error {
	s.mu.Lock()
	if s.closed {
		s.mu.Unlock()
		return nil
	}
	s.closed = true
	conns := make([]*jsonrpc.Conn, 0, len(s.conns))
	for _, c := range s.conns {
		conns = append(conns, c)
	}
	s.conns = make(map[uint64]*jsonrpc.Conn)
	s.mu.Unlock()

	for _, c := range conns {
		c.Close()
	}
	return nil
}

// documentState returns a copy of a connection's document state, for tests.
func (s *Server) documentState(connID uint64, uri string) (Document, bool) {
	s.mu.Lock()
	st := s.states[connID]
	s.mu.Unlock()
	if st == nil {
		return Document{}, false
	}
	st.mu.Lock()
	defer st.mu.Unlock()
	doc, ok := st.docs[uri]
	if !ok {
		return Document{}, false
	}
	return *doc, true
}

type connHandler struct {
	srv   *Server
	state *connState
	conn  *jsonrpc.Conn
}

func (h *connHandler) HandleRequest(ctx context.Context, conn *jsonrpc.Conn, method string, params json.RawMessage) (interface{}, error) {
	switch method {
	case "initialize":
		return h.initialize(params)
	case "shutdown":
		h.state.mu.Lock()
		h.state.shutdown = true
		h.state.mu.Unlock()
		return nil, nil
	}
	return nil, jsonrpc.NewError(jsonrpc.CodeMethodNotFound, "method not found: "+method, nil)
}

func (h *connHandler) HandleNotification(ctx context.Context, conn *jsonrpc.Conn, method string, params json.RawMessage) {
	switch method {
	case "initialized":
		// No initialization handshake beyond marking the connection ready.
	case "exit":
		// exit only closes the current connection.
		conn.Close()
	case "textDocument/didOpen":
		h.didOpen(params)
	case "textDocument/didChange":
		h.didChange(params)
	case "textDocument/didSave":
		h.didSave(params)
	case "textDocument/didClose":
		h.didClose(params)
	}
}

func (h *connHandler) initialize(params json.RawMessage) (interface{}, error) {
	if len(params) > 0 && string(params) != "null" {
		var p map[string]interface{}
		if err := json.Unmarshal(params, &p); err != nil {
			return nil, jsonrpc.NewError(jsonrpc.CodeInvalidParams, "invalid initialize params", nil)
		}
	}
	h.state.mu.Lock()
	h.state.initialized = true
	h.state.mu.Unlock()
	return map[string]interface{}{
		"capabilities": map[string]interface{}{
			"positionEncoding": "utf-32",
			"textDocumentSync": map[string]interface{}{
				"openClose": true,
				"change":    2,
				"save":      true,
			},
		},
		"serverInfo": map[string]string{
			"name":    ServerName,
			"version": ServerVersion,
		},
	}, nil
}

func (h *connHandler) didOpen(params json.RawMessage) {
	var p struct {
		TextDocument struct {
			URI     string `json:"uri"`
			Version int    `json:"version"`
			Text    string `json:"text"`
		} `json:"textDocument"`
	}
	if err := json.Unmarshal(params, &p); err != nil || p.TextDocument.URI == "" {
		return
	}
	h.state.mu.Lock()
	defer h.state.mu.Unlock()
	h.state.docs[p.TextDocument.URI] = &Document{
		URI:     p.TextDocument.URI,
		Version: p.TextDocument.Version,
		Text:    p.TextDocument.Text,
		Open:    true,
	}
}

func (h *connHandler) didChange(params json.RawMessage) {
	var p struct {
		TextDocument struct {
			URI     string `json:"uri"`
			Version int    `json:"version"`
		} `json:"textDocument"`
		ContentChanges []struct {
			Range *Range `json:"range,omitempty"`
			Text  string `json:"text"`
		} `json:"contentChanges"`
	}
	if err := json.Unmarshal(params, &p); err != nil || p.TextDocument.URI == "" {
		return
	}
	h.state.mu.Lock()
	defer h.state.mu.Unlock()
	doc, ok := h.state.docs[p.TextDocument.URI]
	if !ok {
		return
	}
	// Versions must strictly increase; stale or duplicate updates are ignored.
	if p.TextDocument.Version <= doc.Version {
		return
	}
	text := doc.Text
	for _, ch := range p.ContentChanges {
		next, ok := applyContentChange(text, ch.Range, ch.Text)
		if !ok {
			return
		}
		text = next
	}
	doc.Text = text
	doc.Version = p.TextDocument.Version
}

func (h *connHandler) didSave(params json.RawMessage) {
	var p struct {
		TextDocument struct {
			URI string `json:"uri"`
		} `json:"textDocument"`
		Text *string `json:"text"`
	}
	if err := json.Unmarshal(params, &p); err != nil || p.TextDocument.URI == "" {
		return
	}
	h.state.mu.Lock()
	defer h.state.mu.Unlock()
	doc, ok := h.state.docs[p.TextDocument.URI]
	if !ok {
		return
	}
	if p.Text != nil {
		doc.Text = *p.Text
	}
	doc.Saved = true
}

func (h *connHandler) didClose(params json.RawMessage) {
	var p struct {
		TextDocument struct {
			URI string `json:"uri"`
		} `json:"textDocument"`
	}
	if err := json.Unmarshal(params, &p); err != nil || p.TextDocument.URI == "" {
		return
	}
	h.state.mu.Lock()
	defer h.state.mu.Unlock()
	delete(h.state.docs, p.TextDocument.URI)
}

// applyContentChange applies one LSP content change using UTF-32 code-point
// positions. A nil range replaces the whole document.
func applyContentChange(text string, r *Range, newText string) (string, bool) {
	if r == nil {
		return newText, true
	}
	runes := []rune(text)
	start, ok := positionToOffset(runes, r.Start)
	if !ok {
		return text, false
	}
	end, ok := positionToOffset(runes, r.End)
	if !ok || start > end {
		return text, false
	}
	repl := []rune(newText)
	out := make([]rune, 0, len(runes)-(end-start)+len(repl))
	out = append(out, runes[:start]...)
	out = append(out, repl...)
	out = append(out, runes[end:]...)
	return string(out), true
}

func positionToOffset(runes []rune, pos Position) (int, bool) {
	if pos.Line < 0 || pos.Character < 0 {
		return 0, false
	}
	line := 0
	i := 0
	for line < pos.Line {
		for i < len(runes) && runes[i] != '\n' {
			i++
		}
		if i >= len(runes) {
			// Position points past the last line.
			return 0, false
		}
		i++ // skip '\n'
		line++
	}
	lineStart := i
	lineEnd := i
	for lineEnd < len(runes) && runes[lineEnd] != '\n' {
		lineEnd++
	}
	if lineStart+pos.Character > lineEnd {
		return 0, false
	}
	return lineStart + pos.Character, true
}
