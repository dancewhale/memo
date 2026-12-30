// Package rpc implements the Memo RPC Unix-socket transport (D120-D122, D125).
// It only handles protocol lifecycle in S1; business methods are wired later.
package rpc

import (
	"context"
	"encoding/json"
	"errors"
	"fmt"
	"net"
	"path/filepath"
	"sync"

	"memo/internal/document"
	"memo/internal/jsonrpc"
)

const (
	ProtocolVersion = 1
	ServerName      = "memo"
	ServerVersion   = "0.0.0-s1"
)

// Options configures the RPC server.
type Options struct {
	MaxMessageBytes int64
	// Document receives reported open-file protection (D107).
	Document *document.Service
}

// MethodFunc handles a registered request method. It is used by tests and by
// later slices to wire business methods.
type MethodFunc func(ctx context.Context, conn *jsonrpc.Conn, params json.RawMessage) (interface{}, error)

// Server accepts Memo RPC connections over a Unix socket listener.
type Server struct {
	maxMessageBytes int64
	docs            *document.Service

	mu      sync.Mutex
	conns   map[uint64]*jsonrpc.Conn
	methods map[string]MethodFunc
	closed  bool
	nextID  uint64
}

// NewServer creates an RPC server.
func NewServer(opts Options) *Server {
	maxSize := opts.MaxMessageBytes
	if maxSize <= 0 {
		maxSize = jsonrpc.DefaultMaxMessageBytes
	}
	return &Server{
		maxMessageBytes: maxSize,
		docs:            opts.Document,
		conns:           make(map[uint64]*jsonrpc.Conn),
		methods:         make(map[string]MethodFunc),
	}
}

// Register adds or replaces a request method handler. Registered handlers
// receive a cancelable context; memo/cancel cancels them.
func (s *Server) Register(method string, fn MethodFunc) {
	s.mu.Lock()
	s.methods[method] = fn
	s.mu.Unlock()
}

// Serve accepts connections until the listener is closed or the server shuts
// down. It returns nil on normal shutdown.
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
	s.mu.Unlock()

	h := &connHandler{srv: s, sourceID: fmt.Sprintf("rpc:%d", id)}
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
		if s.docs != nil {
			s.docs.ClearOpenFiles(h.sourceID)
		}
		s.mu.Lock()
		delete(s.conns, id)
		s.mu.Unlock()
	}()
}

// Close cancels all in-flight requests and closes all connections.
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
	srv      *Server
	conn     *jsonrpc.Conn
	sourceID string

	mu          sync.Mutex
	initialized bool
	ready       bool
	openFiles   []string
}

func (h *connHandler) HandleRequest(ctx context.Context, conn *jsonrpc.Conn, method string, params json.RawMessage) (interface{}, error) {
	switch method {
	case "memo/initialize":
		return h.initialize(conn, params)
	case "memo/reportOpenFiles":
		return h.reportOpenFiles(params)
	}
	h.srv.mu.Lock()
	fn := h.srv.methods[method]
	h.srv.mu.Unlock()
	if fn == nil {
		return nil, jsonrpc.NewError(jsonrpc.CodeMethodNotFound, "method not found: "+method, nil)
	}
	return fn(ctx, conn, params)
}

func (h *connHandler) HandleNotification(ctx context.Context, conn *jsonrpc.Conn, method string, params json.RawMessage) {
	switch method {
	case "memo/cancel":
		h.cancel(conn, params)
	}
}

func (h *connHandler) initialize(conn *jsonrpc.Conn, params json.RawMessage) (interface{}, error) {
	var p struct {
		ProtocolVersion *int            `json:"protocolVersion"`
		Client          json.RawMessage `json:"client"`
	}
	if len(params) == 0 || json.Unmarshal(params, &p) != nil {
		return nil, jsonrpc.NewError(jsonrpc.CodeInvalidParams, "invalid initialize params", map[string]interface{}{"supported": []int{ProtocolVersion}})
	}
	if p.ProtocolVersion == nil || *p.ProtocolVersion != ProtocolVersion {
		return nil, jsonrpc.NewError(jsonrpc.CodeInvalidParams, "unsupported protocol version", map[string]interface{}{"supported": []int{ProtocolVersion}})
	}
	h.mu.Lock()
	h.initialized = true
	h.mu.Unlock()
	return map[string]interface{}{
		"protocolVersion": ProtocolVersion,
		"server": map[string]string{
			"name":    ServerName,
			"version": ServerVersion,
		},
	}, nil
}

func (h *connHandler) reportOpenFiles(params json.RawMessage) (interface{}, error) {
	if len(params) == 0 {
		return nil, jsonrpc.NewError(jsonrpc.CodeInvalidParams, "invalid reportOpenFiles params", nil)
	}
	var p struct {
		Files *[]struct {
			Path string `json:"path"`
		} `json:"files"`
	}
	if err := json.Unmarshal(params, &p); err != nil || p.Files == nil {
		return nil, jsonrpc.NewError(jsonrpc.CodeInvalidParams, "files must be an array", nil)
	}
	files := make([]string, 0, len(*p.Files))
	for i, f := range *p.Files {
		if f.Path == "" || !filepath.IsAbs(f.Path) {
			return nil, jsonrpc.NewError(jsonrpc.CodeInvalidParams, fmt.Sprintf("files[%d].path must be a non-empty absolute path", i), nil)
		}
		files = append(files, f.Path)
	}
	h.mu.Lock()
	h.openFiles = files
	if h.initialized {
		h.ready = true
	}
	h.mu.Unlock()
	if h.srv.docs != nil {
		h.srv.docs.ReportOpenFiles(h.sourceID, files)
	}
	return struct{}{}, nil
}

func (h *connHandler) cancel(conn *jsonrpc.Conn, params json.RawMessage) {
	var p struct {
		ID json.RawMessage `json:"id"`
	}
	if len(params) == 0 || json.Unmarshal(params, &p) != nil || len(p.ID) == 0 {
		return
	}
	var id jsonrpc.ID
	if err := json.Unmarshal(p.ID, &id); err != nil {
		return
	}
	conn.Cancel(id)
}
