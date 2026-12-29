package lsp

import (
	"bufio"
	"encoding/json"
	"fmt"
	"io"
	"net"
	"path/filepath"
	"strconv"
	"strings"
	"testing"
	"time"
)

type testClient struct {
	t    *testing.T
	conn net.Conn
	r    *bufio.Reader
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

func (c *testClient) read() testResponse {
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
	var resp testResponse
	if err := json.Unmarshal(buf, &resp); err != nil {
		c.t.Fatalf("unmarshal %q: %v", buf, err)
	}
	return resp
}

func (c *testClient) request(id interface{}, method string, params interface{}) testResponse {
	c.t.Helper()
	c.send(id, method, params)
	return c.read()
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

func TestDocumentLifecycleAndVersionOrder(t *testing.T) {
	srv, path, _ := startLSPServer(t, Options{})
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
	// Wait for notifications to be processed by round-tripping a request.
	resp := c.request(2, "shutdown", nil)
	if resp.Error != nil || string(resp.Result) != "null" {
		t.Fatalf("shutdown result=%s err=%+v", resp.Result, resp.Error)
	}

	doc, ok := srv.documentState(1, uri)
	if !ok {
		t.Fatal("document state missing")
	}
	if doc.Version != 3 || doc.Text != "* TODO 任务🚀\n正文" || !doc.Saved || !doc.Open {
		t.Fatalf("unexpected doc state: %+v", doc)
	}

	// Re-open on a fresh connection to verify independent state.
	c2 := dialLSP(t, path)
	c2.request(1, "initialize", map[string]interface{}{})
	c2.notify("textDocument/didOpen", map[string]interface{}{
		"textDocument": map[string]interface{}{"uri": uri, "languageId": "org", "version": 7, "text": "other"},
	})
	resp = c2.request(2, "shutdown", nil)
	if resp.Error != nil {
		t.Fatalf("second connection shutdown error: %+v", resp.Error)
	}
	doc2, ok := srv.documentState(2, uri)
	if !ok || doc2.Version != 7 || doc2.Text != "other" {
		t.Fatalf("unexpected second connection state: %+v ok=%v", doc2, ok)
	}
	// First connection state unchanged.
	doc1b, _ := srv.documentState(1, uri)
	if doc1b.Version != 3 {
		t.Fatalf("connection 1 state changed: %+v", doc1b)
	}
}

func TestUTF32IncrementalAndIndependentState(t *testing.T) {
	// Exercise applyContentChange with multi-byte characters.
	text := "* 标题😀\n正文"
	// Replace the emoji at line 0 character 4..5 (in UTF-32 code points).
	got, ok := applyContentChange(text, &Range{
		Start: Position{Line: 0, Character: 4},
		End:   Position{Line: 0, Character: 5},
	}, "X")
	if !ok || got != "* 标题X\n正文" {
		t.Fatalf("got %q ok=%v", got, ok)
	}
	if _, ok := applyContentChange(text, &Range{
		Start: Position{Line: 1, Character: 9},
		End:   Position{Line: 1, Character: 9},
	}, "x"); ok {
		t.Fatal("out-of-range character should fail")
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
	// c1 should be closed by the server.
	_ = c1.conn.SetReadDeadline(time.Now().Add(time.Second))
	if _, err := c1.r.ReadByte(); err == nil {
		t.Fatal("c1 still open after exit")
	}

	// c2 and the server remain alive.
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
