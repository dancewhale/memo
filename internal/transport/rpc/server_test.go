package rpc_test

import (
	"bufio"
	"context"
	"encoding/json"
	"fmt"
	"io"
	"memo/internal/document"
	"memo/internal/jsonrpc"
	"memo/internal/transport/rpc"
	"net"
	"os"
	"path/filepath"
	"strconv"
	"strings"
	"testing"
	"time"
)

type rawClient struct {
	t    *testing.T
	conn net.Conn
	r    *bufio.Reader
}

func dial(t *testing.T, path string) *rawClient {
	t.Helper()
	conn, err := net.Dial("unix", path)
	if err != nil {
		t.Fatal(err)
	}
	c := &rawClient{t: t, conn: conn, r: bufio.NewReader(conn)}
	t.Cleanup(func() { conn.Close() })
	return c
}

func (c *rawClient) writeRaw(body string) {
	c.t.Helper()
	if _, err := fmt.Fprintf(c.conn, "Content-Length: %d\r\n\r\n%s", len(body), body); err != nil {
		c.t.Fatalf("write: %v", err)
	}
}

func (c *rawClient) send(id interface{}, method string, params interface{}) {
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
	c.writeRaw(string(b))
}

type response struct {
	ID     json.RawMessage `json:"id"`
	Result json.RawMessage `json:"result"`
	Error  *struct {
		Code    int64           `json:"code"`
		Message string          `json:"message"`
		Data    json.RawMessage `json:"data"`
	} `json:"error"`
}

func (c *rawClient) read() response {
	c.t.Helper()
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
	var resp response
	if err := json.Unmarshal(buf, &resp); err != nil {
		c.t.Fatalf("unmarshal %q: %v", buf, err)
	}
	return resp
}

func startServer(t *testing.T, opts rpc.Options, register func(s *rpc.Server)) (*rpc.Server, string) {
	t.Helper()
	path := filepath.Join(t.TempDir(), "memo.sock")
	ln, err := net.Listen("unix", path)
	if err != nil {
		t.Fatal(err)
	}
	srv := rpc.NewServer(opts)
	if register != nil {
		register(srv)
	}
	done := make(chan struct{})
	go func() {
		srv.Serve(ln)
		close(done)
	}()
	t.Cleanup(func() {
		srv.Close()
		ln.Close()
		<-done
	})
	return srv, path
}

func TestInitializeHandshake(t *testing.T) {
	_, path := startServer(t, rpc.Options{}, nil)
	c := dial(t, path)

	c.send(1, "memo/initialize", map[string]interface{}{
		"protocolVersion": 1,
		"client":          map[string]string{"name": "memo-emacs", "version": "test"},
	})
	resp := c.read()
	if resp.Error != nil {
		t.Fatalf("unexpected error: %+v", resp.Error)
	}
	var result struct {
		ProtocolVersion int `json:"protocolVersion"`
		Server          struct {
			Name    string `json:"name"`
			Version string `json:"version"`
		} `json:"server"`
	}
	if err := json.Unmarshal(resp.Result, &result); err != nil {
		t.Fatal(err)
	}
	if result.ProtocolVersion != 1 || result.Server.Name != "memo" || result.Server.Version == "" {
		t.Fatalf("unexpected initialize result: %s", resp.Result)
	}
	if string(resp.ID) != "1" {
		t.Fatalf("id not preserved: %s", resp.ID)
	}

	for _, params := range []interface{}{
		map[string]interface{}{"protocolVersion": 2},
		map[string]interface{}{},
	} {
		c.send("req-x", "memo/initialize", params)
		resp := c.read()
		if resp.Error == nil || resp.Error.Code != -32602 {
			t.Fatalf("expected -32602 for %v, got %+v", params, resp)
		}
		if !strings.Contains(string(resp.Error.Data), `"supported":[1]`) {
			t.Fatalf("missing supported versions: %s", resp.Error.Data)
		}
		if string(resp.ID) != `"req-x"` {
			t.Fatalf("string id not preserved: %s", resp.ID)
		}
	}
}

func TestReportOpenFilesValidation(t *testing.T) {
	_, path := startServer(t, rpc.Options{}, nil)
	c := dial(t, path)

	c.send(1, "memo/reportOpenFiles", map[string]interface{}{
		"files": []map[string]string{{"path": "/home/user/notes/work.org"}},
	})
	resp := c.read()
	if resp.Error != nil || strings.TrimSpace(string(resp.Result)) != "{}" {
		t.Fatalf("expected {}, got result=%s err=%+v", resp.Result, resp.Error)
	}

	for _, params := range []interface{}{
		map[string]interface{}{"files": []map[string]string{{"path": "relative.org"}}},
		map[string]interface{}{"files": []map[string]string{{"path": ""}}},
		map[string]interface{}{"files": "nope"},
		map[string]interface{}{},
	} {
		c.send(2, "memo/reportOpenFiles", params)
		resp := c.read()
		if resp.Error == nil || resp.Error.Code != -32602 {
			t.Fatalf("expected -32602 for %v, got %+v", params, resp)
		}
	}
}

func (c *rawClient) readID(want string) response {
	c.t.Helper()
	for i := 0; i < 10; i++ {
		resp := c.read()
		if string(resp.ID) == want {
			return resp
		}
	}
	c.t.Fatalf("response with id %s not received", want)
	return response{}
}

func TestCancelInFlightAndIsolation(t *testing.T) {
	started := make(chan struct{}, 4)
	canceled := make(chan struct{}, 4)
	_, path := startServer(t, rpc.Options{}, func(s *rpc.Server) {
		s.Register("test/wait", func(ctx context.Context, conn *jsonrpc.Conn, params json.RawMessage) (interface{}, error) {
			started <- struct{}{}
			<-ctx.Done()
			canceled <- struct{}{}
			return nil, ctx.Err()
		})
		s.Register("test/ping", func(ctx context.Context, conn *jsonrpc.Conn, params json.RawMessage) (interface{}, error) {
			return map[string]string{"pong": "ok"}, nil
		})
	})
	c1 := dial(t, path)
	c2 := dial(t, path)

	c1.send(15, "test/wait", nil)
	<-started
	c2.send(1, "test/wait", nil)
	<-started

	// Cancel c1's request; c1 gets a cancelled error.
	c1.send(nil, "memo/cancel", map[string]int{"id": 15})
	resp := c1.readID("15")
	if resp.Error == nil || resp.Error.Code != jsonrpc.CodeRequestCancelled {
		t.Fatalf("expected cancelled error, got %+v", resp)
	}
	select {
	case <-canceled:
	case <-time.After(time.Second):
		t.Fatal("handler context not canceled")
	}

	// c2's in-flight request is unaffected and c2 can process new requests.
	c2.send(2, "test/ping", nil)
	resp = c2.readID("2")
	if resp.Error != nil || !strings.Contains(string(resp.Result), `"pong":"ok"`) {
		t.Fatalf("ping failed: %+v %s", resp.Error, resp.Result)
	}

	// Disconnect c1; c2 keeps working.
	c1.conn.Close()
	c2.send(3, "test/ping", nil)
	resp = c2.readID("3")
	if resp.Error != nil {
		t.Fatalf("c2 broken after c1 disconnect: %+v", resp.Error)
	}

	// Cancel c2's pending request.
	c2.send(nil, "memo/cancel", map[string]int{"id": 1})
	resp = c2.readID("1")
	if resp.Error == nil || resp.Error.Code != jsonrpc.CodeRequestCancelled {
		t.Fatalf("expected c2 cancelled error, got %+v", resp)
	}

	// Unknown method on c2 still returns -32601.
	c1b := dial(t, path)
	c1b.send(9, "memo/unknown", nil)
	resp = c1b.readID("9")
	if resp.Error == nil || resp.Error.Code != jsonrpc.CodeMethodNotFound {
		t.Fatalf("expected method not found, got %+v", resp)
	}
}

func TestReportOpenFilesUpdatesDocumentProtection(t *testing.T) {
	docs := document.NewService()
	dir := t.TempDir()
	path := filepath.Join(dir, "work.org")
	if err := os.WriteFile(path, []byte("* TODO 任务\n"), 0o600); err != nil {
		t.Fatal(err)
	}
	_, sock := startServer(t, rpc.Options{Document: docs}, nil)
	c := dial(t, sock)
	c.send(1, "memo/reportOpenFiles", map[string]interface{}{
		"files": []map[string]string{{"path": path}},
	})
	resp := c.readID("1")
	if resp.Error != nil {
		t.Fatalf("report error: %+v", resp.Error)
	}
	if !docs.ReportedOpen(path) {
		t.Fatal("document service did not receive reported open files")
	}
	c.conn.Close()
	deadline := time.Now().Add(time.Second)
	for time.Now().Before(deadline) && docs.ReportedOpen(path) {
		time.Sleep(5 * time.Millisecond)
	}
	if docs.ReportedOpen(path) {
		t.Fatal("reported open files not cleared on disconnect")
	}
}
