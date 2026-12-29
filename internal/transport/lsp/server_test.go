package lsp

import (
	"bufio"
	"context"
	"encoding/json"
	"fmt"
	"io"
	"net"
	"path/filepath"
	"strconv"
	"strings"
	"testing"
	"time"

	"memo/internal/document"
)

type testClient struct {
	t    *testing.T
	conn net.Conn
	r    *bufio.Reader

	notifications []serverNotification
}

type serverNotification struct {
	Method string
	Params json.RawMessage
	ID     json.RawMessage
}

func startLSPServer(t *testing.T, opts Options) (*Server, string, func()) {
	t.Helper()
	path := filepath.Join(t.TempDir(), "lsp.sock")
	ln, err := net.Listen("unix", path)
	if err != nil {
		t.Fatal(err)
	}
	srv := NewServer(opts)
	done := make(chan struct{})
	go func() {
		srv.Serve(ln)
		close(done)
	}()
	cleanup := func() {
		srv.Close()
		ln.Close()
		<-done
	}
	t.Cleanup(cleanup)
	return srv, path, cleanup
}

func dialLSP(t *testing.T, path string) *testClient {
	t.Helper()
	conn, err := net.Dial("unix", path)
	if err != nil {
		t.Fatal(err)
	}
	c := &testClient{t: t, conn: conn, r: bufio.NewReader(conn)}
	t.Cleanup(func() { conn.Close() })
	return c
}

func (c *testClient) sendRaw(body string) {
	c.t.Helper()
	if _, err := fmt.Fprintf(c.conn, "Content-Length: %d\r\n\r\n%s", len(body), body); err != nil {
		c.t.Fatalf("write: %v", err)
	}
}

func (c *testClient) send(id interface{}, method string, params interface{}) {
	c.t.Helper()
	msg := map[string]interface{}{"jsonrpc": "2.0", "method": method}
	if id != nil {
		msg["id"] = id
	}
	if params != nil {
		msg["params"] = params
	}
	b, err := json.Marshal(msg)
	if err != nil {
		c.t.Fatal(err)
	}
	c.sendRaw(string(b))
}

func (c *testClient) notify(method string, params interface{}) {
	c.t.Helper()
	c.send(nil, method, params)
}

type testResponse struct {
	ID     json.RawMessage `json:"id"`
	Result json.RawMessage `json:"result"`
	Error  *struct {
		Code    int64  `json:"code"`
		Message string `json:"message"`
	} `json:"error"`
}

func (c *testClient) readMessage() (testResponse, serverNotification, bool) {
	c.t.Helper()
	_ = c.conn.SetReadDeadline(time.Now().Add(2 * time.Second))
	length := -1
	for {
		line, err := c.r.ReadString('\n')
		if err != nil {
			c.t.Fatalf("read header: %v", err)
		}
		line = strings.TrimSuffix(line, "\r\n")
		if line == "" {
			break
		}
		if strings.HasPrefix(line, "Content-Length: ") {
			n, err := strconv.Atoi(strings.TrimSpace(strings.TrimPrefix(line, "Content-Length: ")))
			if err != nil {
				c.t.Fatal(err)
			}
			length = n
		}
	}
	buf := make([]byte, length)
	if _, err := io.ReadFull(c.r, buf); err != nil {
		c.t.Fatal(err)
	}
	var probe struct {
		Method string          `json:"method"`
		Params json.RawMessage `json:"params"`
		ID     json.RawMessage `json:"id"`
	}
	if err := json.Unmarshal(buf, &probe); err != nil {
		c.t.Fatalf("unmarshal %q: %v", buf, err)
	}
	if probe.Method != "" {
		return testResponse{}, serverNotification{Method: probe.Method, Params: probe.Params, ID: probe.ID}, true
	}
	var resp testResponse
	if err := json.Unmarshal(buf, &resp); err != nil {
		c.t.Fatalf("unmarshal %q: %v", buf, err)
	}
	return resp, serverNotification{}, false
}

func rawID(id interface{}) string {
	b, _ := json.Marshal(id)
	return string(b)
}

func (c *testClient) readResponse(id interface{}) testResponse {
	c.t.Helper()
	want := rawID(id)
	for i := 0; i < 20; i++ {
		resp, note, isNote := c.readMessage()
		if isNote {
			c.notifications = append(c.notifications, note)
			continue
		}
		if string(resp.ID) == want {
			return resp
		}
		c.t.Fatalf("unexpected response id %s, want %s", resp.ID, want)
	}
	c.t.Fatalf("response %s not received", want)
	return testResponse{}
}

func (c *testClient) request(id interface{}, method string, params interface{}) testResponse {
	c.t.Helper()
	c.send(id, method, params)
	return c.readResponse(id)
}

func (c *testClient) waitNotification(method string) json.RawMessage {
	c.t.Helper()
	for i, n := range c.notifications {
		if n.Method == method {
			c.notifications = append(c.notifications[:i], c.notifications[i+1:]...)
			return n.Params
		}
	}
	c.t.Fatalf("notification %s not received", method)
	return nil
}

func sessionTokenFrom(t *testing.T, params json.RawMessage) string {
	t.Helper()
	var p struct {
		TextDocument struct {
			URI string `json:"uri"`
		} `json:"textDocument"`
		Session string `json:"session"`
	}
	if err := json.Unmarshal(params, &p); err != nil {
		t.Fatal(err)
	}
	if p.Session == "" || p.TextDocument.URI == "" {
		t.Fatalf("invalid documentSession params: %s", params)
	}
	return p.Session
}

func TestInitializeCapabilities(t *testing.T) {
	_, path, _ := startLSPServer(t, Options{})
	c := dialLSP(t, path)
	resp := c.request(1, "initialize", map[string]interface{}{"processId": nil, "rootUri": nil, "capabilities": map[string]interface{}{}})
	if resp.Error != nil {
		t.Fatalf("initialize error: %+v", resp.Error)
	}
	if string(resp.ID) != "1" {
		t.Fatalf("id not preserved: %s", resp.ID)
	}
	var result struct {
		Capabilities struct {
			PositionEncoding string `json:"positionEncoding"`
			TextDocumentSync struct {
				OpenClose bool `json:"openClose"`
				Change    int  `json:"change"`
				Save      bool `json:"save"`
			} `json:"textDocumentSync"`
		} `json:"capabilities"`
		ServerInfo struct {
			Name    string `json:"name"`
			Version string `json:"version"`
		} `json:"serverInfo"`
	}
	if err := json.Unmarshal(resp.Result, &result); err != nil {
		t.Fatal(err)
	}
	if result.Capabilities.PositionEncoding != "utf-32" {
		t.Fatalf("positionEncoding = %q", result.Capabilities.PositionEncoding)
	}
	ts := result.Capabilities.TextDocumentSync
	if !ts.OpenClose || ts.Change != 2 || !ts.Save {
		t.Fatalf("textDocumentSync = %+v", ts)
	}
	if result.ServerInfo.Name != "memo" || result.ServerInfo.Version == "" {
		t.Fatalf("serverInfo = %+v", result.ServerInfo)
	}
	c.notify("initialized", map[string]interface{}{})
}

func TestDocumentSessionTokenSnapshotAndOrdering(t *testing.T) {
	srv, path, _ := startLSPServer(t, Options{})
	saves := srv.DocumentService().SubscribeSaves(4)
	c := dialLSP(t, path)
	c.request(1, "initialize", map[string]interface{}{})
	c.notify("initialized", map[string]interface{}{})

	uri := "file:///tmp/work.org"
	c.notify("textDocument/didOpen", map[string]interface{}{
		"textDocument": map[string]interface{}{
			"uri": uri, "languageId": "org", "version": 1, "text": "* TODO 任务😀\n正文",
		},
	})
	// Incremental change to version 3 (skipping 2 is allowed).
	c.notify("textDocument/didChange", map[string]interface{}{
		"textDocument": map[string]interface{}{"uri": uri, "version": 3},
		"contentChanges": []map[string]interface{}{
			{
				"range": map[string]interface{}{
					"start": map[string]int{"line": 0, "character": 9},
					"end":   map[string]int{"line": 0, "character": 10},
				},
				"text": "🚀",
			},
		},
	})
	// Stale/duplicate version must be ignored.
	c.notify("textDocument/didChange", map[string]interface{}{
		"textDocument": map[string]interface{}{"uri": uri, "version": 2},
		"contentChanges": []map[string]interface{}{
			{"text": "stale"},
		},
	})
	c.notify("textDocument/didSave", map[string]interface{}{
		"textDocument": map[string]interface{}{"uri": uri},
	})

	resp := c.request(2, "shutdown", nil)
	if resp.Error != nil || string(resp.Result) != "null" {
		t.Fatalf("shutdown result=%s err=%+v", resp.Result, resp.Error)
	}
	token := document.SessionToken(sessionTokenFrom(t, c.waitNotification("memo/documentSession")))
	snap, err := srv.DocumentService().Current(token)
	if err != nil {
		t.Fatal(err)
	}
	if snap.Version() != 3 || string(snap.Text()) != "* TODO 任务🚀\n正文" || snap.Token() != token {
		t.Fatalf("snapshot = v%d %q", snap.Version(), snap.Text())
	}
	select {
	case ev := <-saves:
		if ev.RealPath != "/tmp/work.org" || ev.ContentHash != snap.Hash() || ev.Trigger != "lsp:didSave" || ev.Version != 3 {
			t.Fatalf("saved event = %+v", ev)
		}
	case <-time.After(time.Second):
		t.Fatal("didSave did not publish SavedEvent")
	}

	// Second connection on the same URI has an independent session/token.
	c2 := dialLSP(t, path)
	c2.request(1, "initialize", map[string]interface{}{})
	c2.notify("textDocument/didOpen", map[string]interface{}{
		"textDocument": map[string]interface{}{"uri": uri, "languageId": "org", "version": 7, "text": "other"},
	})
	resp = c2.request(2, "shutdown", nil)
	if resp.Error != nil {
		t.Fatalf("second connection shutdown error: %+v", resp.Error)
	}
	token2 := document.SessionToken(sessionTokenFrom(t, c2.waitNotification("memo/documentSession")))
	if token2 == token {
		t.Fatal("different connections received the same token")
	}
	snap2, err := srv.DocumentService().Current(token2)
	if err != nil || snap2.Version() != 7 || string(snap2.Text()) != "other" {
		t.Fatalf("second snapshot = %+v err=%v", snap2, err)
	}
	// First connection state unchanged.
	snap1b, err := srv.DocumentService().Current(token)
	if err != nil || snap1b.Version() != 3 || string(snap1b.Text()) != "* TODO 任务🚀\n正文" {
		t.Fatalf("connection 1 state changed: %v %q", err, snap1b.Text())
	}
}

func TestReopenReplacesToken(t *testing.T) {
	srv, path, _ := startLSPServer(t, Options{})
	c := dialLSP(t, path)
	c.request(1, "initialize", map[string]interface{}{})
	uri := "file:///tmp/reopen.org"
	c.notify("textDocument/didOpen", map[string]interface{}{
		"textDocument": map[string]interface{}{"uri": uri, "languageId": "org", "version": 1, "text": "first"},
	})
	c.notify("textDocument/didClose", map[string]interface{}{
		"textDocument": map[string]interface{}{"uri": uri},
	})
	c.notify("textDocument/didOpen", map[string]interface{}{
		"textDocument": map[string]interface{}{"uri": uri, "languageId": "org", "version": 1, "text": "second"},
	})
	resp := c.request(2, "shutdown", nil)
	if resp.Error != nil {
		t.Fatal(resp.Error)
	}
	var tokens []document.SessionToken
	for _, n := range c.notifications {
		if n.Method == "memo/documentSession" {
			tokens = append(tokens, document.SessionToken(sessionTokenFrom(t, n.Params)))
		}
	}
	if len(tokens) != 2 || tokens[0] == tokens[1] {
		t.Fatalf("expected two distinct tokens, got %v", tokens)
	}
	if _, err := srv.DocumentService().Current(tokens[0]); err != document.ErrSessionChanged {
		t.Fatalf("old token should be invalid, got %v", err)
	}
	snap, err := srv.DocumentService().Current(tokens[1])
	if err != nil || snap.Version() != 1 || string(snap.Text()) != "second" {
		t.Fatalf("new snapshot = %+v err=%v", snap, err)
	}
}

func TestExitClosesOnlyCurrentConnection(t *testing.T) {
	_, path, _ := startLSPServer(t, Options{})
	c1 := dialLSP(t, path)
	c2 := dialLSP(t, path)
	if r := c1.request(1, "initialize", map[string]interface{}{}); r.Error != nil {
		t.Fatal(r.Error)
	}
	if r := c2.request(1, "initialize", map[string]interface{}{}); r.Error != nil {
		t.Fatal(r.Error)
	}

	c1.notify("exit", nil)
	_ = c1.conn.SetReadDeadline(time.Now().Add(time.Second))
	if _, err := c1.r.ReadByte(); err == nil {
		t.Fatal("c1 still open after exit")
	}

	if r := c2.request(2, "shutdown", nil); r.Error != nil {
		t.Fatalf("c2 broken after c1 exit: %+v", r.Error)
	}
	c3 := dialLSP(t, path)
	if r := c3.request(1, "initialize", map[string]interface{}{}); r.Error != nil {
		t.Fatalf("new connection rejected after exit: %+v", r.Error)
	}
}

func TestUnknownMethod(t *testing.T) {
	_, path, _ := startLSPServer(t, Options{})
	c := dialLSP(t, path)
	resp := c.request("abc", "no/suchMethod", nil)
	if resp.Error == nil || resp.Error.Code != -32601 {
		t.Fatalf("expected -32601, got %+v", resp)
	}
	if string(resp.ID) != `"abc"` {
		t.Fatalf("id not preserved: %s", resp.ID)
	}
}

func TestApplyEditServerRequest(t *testing.T) {
	srv, path, _ := startLSPServer(t, Options{})
	c := dialLSP(t, path)
	if r := c.request(1, "initialize", map[string]interface{}{}); r.Error != nil {
		t.Fatal(r.Error)
	}
	params := document.ApplyEditParams{
		Session: "tok",
		Edit: document.WorkspaceEdit{DocumentChanges: []document.TextDocumentEdit{{
			TextDocument: document.VersionedTextDocumentIdentifier{URI: "file:///tmp/a.org", Version: 2},
			Edits:        []document.TextEdit{{Range: document.Range{Start: document.Position{Line: 0, Character: 0}, End: document.Position{Line: 0, Character: 1}}, NewText: "X"}},
		}}},
	}
	resultCh := make(chan document.ApplyEditResult, 1)
	errCh := make(chan error, 1)
	go func() {
		res, err := srv.ApplyEdit(context.Background(), document.ConnID(1), params)
		if err != nil {
			errCh <- err
			return
		}
		resultCh <- res
	}()
	var req serverNotification
	for i := 0; i < 10; i++ {
		resp, note, isNote := c.readMessage()
		_ = resp
		if isNote && note.Method == "memo/applyEdit" {
			req = note
			break
		}
	}
	if req.Method != "memo/applyEdit" || len(req.ID) == 0 {
		t.Fatalf("server request not received: %+v", req)
	}
	var p document.ApplyEditParams
	if err := json.Unmarshal(req.Params, &p); err != nil {
		t.Fatal(err)
	}
	if p.Session != "tok" || len(p.Edit.DocumentChanges) != 1 || p.Edit.DocumentChanges[0].TextDocument.Version != 2 || p.Edit.DocumentChanges[0].Edits[0].NewText != "X" {
		t.Fatalf("params = %+v", p)
	}
	// Reply as Emacs would.
	c.sendRaw(fmt.Sprintf(`{"jsonrpc":"2.0","id":%s,"result":{"applied":true,"persistence":"buffer-only"}}`, string(req.ID)))
	select {
	case res := <-resultCh:
		if !res.Applied || res.Persistence != "buffer-only" {
			t.Fatalf("result = %+v", res)
		}
	case err := <-errCh:
		t.Fatal(err)
	case <-time.After(time.Second):
		t.Fatal("ApplyEdit did not return")
	}
}
