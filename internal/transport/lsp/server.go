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

	"memo/internal/document"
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
	// Document is the document service shared with Memo RPC handlers. If nil,
	// the server creates a standalone service.
	Document *document.Service
}

type connState struct {
	mu          sync.Mutex
	initialized bool
	shutdown    bool
}

// Server accepts LSP connections over a Unix socket listener.
type Server struct {
	maxMessageBytes int64
	docs            *document.Service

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
	docs := opts.Document
	if docs == nil {
		docs = document.NewService()
	}
	return &Server{
		maxMessageBytes: maxSize,
		docs:            docs,
		conns:           make(map[uint64]*jsonrpc.Conn),
		states:          make(map[uint64]*connState),
	}
}

// DocumentService returns the document service used by this server.
func (s *Server) DocumentService() *document.Service { return s.docs }

// ApplyEdit implements document.EditorClient by sending a memo/applyEdit
// server request on the connection identified by connID (D118, D128).
func (s *Server) ApplyEdit(ctx context.Context, connID document.ConnID, params document.ApplyEditParams) (document.ApplyEditResult, error) {
	s.mu.Lock()
	conn := s.conns[uint64(connID)]
	s.mu.Unlock()
	if conn == nil {
		return document.ApplyEditResult{}, document.ErrSessionChanged
	}
	var res document.ApplyEditResult
	if err := conn.Call(ctx, "memo/applyEdit", params, &res); err != nil {
		return document.ApplyEditResult{}, err
	}
	return res, nil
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
	state := &connState{}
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
		s.docs.CloseConnection(document.ConnID(id))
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
		h.didOpen(conn, params)
	case "textDocument/didChange":
		h.didChange(conn, params)
	case "textDocument/didSave":
		h.didSave(conn, params)
	case "textDocument/didClose":
		h.didClose(conn, params)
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

func (h *connHandler) didOpen(conn *jsonrpc.Conn, params json.RawMessage) {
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
	token, err := h.srv.docs.Open(document.ConnID(conn.ID()), p.TextDocument.URI, p.TextDocument.Version, p.TextDocument.Text)
	if err != nil {
		return
	}
	_ = conn.Notify("memo/documentSession", map[string]interface{}{
		"textDocument": map[string]string{"uri": p.TextDocument.URI},
		"session":      string(token),
	})
}

func (h *connHandler) didChange(conn *jsonrpc.Conn, params json.RawMessage) {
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
	changes := make([]document.ContentChange, 0, len(p.ContentChanges))
	for _, ch := range p.ContentChanges {
		var rng *document.Range
		if ch.Range != nil {
			rng = &document.Range{
				Start: document.Position{Line: ch.Range.Start.Line, Character: ch.Range.Start.Character},
				End:   document.Position{Line: ch.Range.End.Line, Character: ch.Range.End.Character},
			}
		}
		changes = append(changes, document.ContentChange{Range: rng, Text: ch.Text})
	}
	_ = h.srv.docs.Change(document.ConnID(conn.ID()), p.TextDocument.URI, p.TextDocument.Version, changes)
}

func (h *connHandler) didSave(conn *jsonrpc.Conn, params json.RawMessage) {
	var p struct {
		TextDocument struct {
			URI string `json:"uri"`
		} `json:"textDocument"`
	}
	if err := json.Unmarshal(params, &p); err != nil || p.TextDocument.URI == "" {
		return
	}
	_ = h.srv.docs.NotifySaved(document.ConnID(conn.ID()), p.TextDocument.URI, "lsp:didSave")
}

func (h *connHandler) didClose(conn *jsonrpc.Conn, params json.RawMessage) {
	var p struct {
		TextDocument struct {
			URI string `json:"uri"`
		} `json:"textDocument"`
	}
	if err := json.Unmarshal(params, &p); err != nil || p.TextDocument.URI == "" {
		return
	}
	_ = h.srv.docs.Close(document.ConnID(conn.ID()), p.TextDocument.URI)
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
