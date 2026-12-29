package jsonrpc_test

import (
	"bufio"
	"context"
	"encoding/json"
	"errors"
	"fmt"
	"io"
	"net"
	"strconv"
	"strings"
	"sync"
	"testing"
	"time"

	"memo/internal/jsonrpc"
)

func writeFrame(t *testing.T, w io.Writer, body string) {
	t.Helper()
	if _, err := fmt.Fprintf(w, "Content-Length: %d\r\n\r\n%s", len(body), body); err != nil {
		t.Fatalf("write frame: %v", err)
	}
}

func readFrame(t *testing.T, r *bufio.Reader) (string, error) {
	t.Helper()
	length := -1
	for {
		line, err := r.ReadString('\n')
		if err != nil {
			return "", err
		}
		line = strings.TrimSuffix(line, "\r\n")
		if line == "" {
			break
		}
		if strings.HasPrefix(line, "Content-Length: ") {
			n, err := strconv.Atoi(strings.TrimSpace(strings.TrimPrefix(line, "Content-Length: ")))
			if err != nil {
				t.Fatalf("bad header: %v", err)
			}
			length = n
		}
	}
	if length < 0 {
		t.Fatal("missing Content-Length")
	}
	buf := make([]byte, length)
	if _, err := io.ReadFull(r, buf); err != nil {
		return "", err
	}
	return string(buf), nil
}

func startPipe(t *testing.T, h jsonrpc.Handler, opts jsonrpc.Options) (net.Conn, *bufio.Reader) {
	t.Helper()
	srv, cli := net.Pipe()
	conn := jsonrpc.Serve(1, context.Background(), srv, h, opts)
	t.Cleanup(func() {
		conn.Close()
		cli.Close()
	})
	return cli, bufio.NewReader(cli)
}

type handlerFuncs struct {
	req  func(ctx context.Context, conn *jsonrpc.Conn, method string, params json.RawMessage) (interface{}, error)
	note func(ctx context.Context, conn *jsonrpc.Conn, method string, params json.RawMessage)
}

func (h handlerFuncs) HandleRequest(ctx context.Context, conn *jsonrpc.Conn, method string, params json.RawMessage) (interface{}, error) {
	return h.req(ctx, conn, method, params)
}

func (h handlerFuncs) HandleNotification(ctx context.Context, conn *jsonrpc.Conn, method string, params json.RawMessage) {
	h.note(ctx, conn, method, params)
}

func TestFramingIDsAndUTF8(t *testing.T) {
	h := handlerFuncs{
		req: func(ctx context.Context, conn *jsonrpc.Conn, method string, params json.RawMessage) (interface{}, error) {
			return map[string]interface{}{"echo": string(params)}, nil
		},
		note: func(ctx context.Context, conn *jsonrpc.Conn, method string, params json.RawMessage) {},
	}
	cli, r := startPipe(t, h, jsonrpc.Options{})

	// numeric ID
	writeFrame(t, cli, `{"jsonrpc":"2.0","id":7,"method":"echo","params":{"text":"中文😀"}}`)
	body, err := readFrame(t, r)
	if err != nil {
		t.Fatal(err)
	}
	var resp struct {
		ID     json.RawMessage `json:"id"`
		Result struct {
			Echo string `json:"echo"`
		} `json:"result"`
	}
	if err := json.Unmarshal([]byte(body), &resp); err != nil {
		t.Fatal(err)
	}
	if string(resp.ID) != "7" {
		t.Fatalf("numeric id not preserved: %s", resp.ID)
	}
	if !strings.Contains(resp.Result.Echo, "中文😀") {
		t.Fatalf("utf8 roundtrip failed: %q", resp.Result.Echo)
	}

	// string ID
	writeFrame(t, cli, `{"jsonrpc":"2.0","id":"abc","method":"echo","params":{}}`)
	body, err = readFrame(t, r)
	if err != nil {
		t.Fatal(err)
	}
	if err := json.Unmarshal([]byte(body), &resp); err != nil {
		t.Fatal(err)
	}
	if string(resp.ID) != `"abc"` {
		t.Fatalf("string id not preserved: %s", resp.ID)
	}
}

func TestNotificationsOrderedAndRequestsConcurrent(t *testing.T) {
	var mu sync.Mutex
	var notes []string
	slowStarted := make(chan struct{})
	h := handlerFuncs{
		req: func(ctx context.Context, conn *jsonrpc.Conn, method string, params json.RawMessage) (interface{}, error) {
			switch method {
			case "slow":
				close(slowStarted)
				time.Sleep(300 * time.Millisecond)
				return "slow", nil
			case "fast":
				return "fast", nil
			}
			return nil, jsonrpc.NewError(jsonrpc.CodeMethodNotFound, "not found", nil)
		},
		note: func(ctx context.Context, conn *jsonrpc.Conn, method string, params json.RawMessage) {
			var p struct {
				N string `json:"n"`
			}
			_ = json.Unmarshal(params, &p)
			mu.Lock()
			notes = append(notes, p.N)
			mu.Unlock()
		},
	}
	cli, r := startPipe(t, h, jsonrpc.Options{})

	writeFrame(t, cli, `{"jsonrpc":"2.0","id":1,"method":"slow"}`)
	<-slowStarted
	writeFrame(t, cli, `{"jsonrpc":"2.0","method":"note","params":{"n":"a"}}`)
	writeFrame(t, cli, `{"jsonrpc":"2.0","method":"note","params":{"n":"b"}}`)
	writeFrame(t, cli, `{"jsonrpc":"2.0","id":2,"method":"fast"}`)

	type msg struct {
		ID     json.RawMessage `json:"id"`
		Result json.RawMessage `json:"result"`
	}
	first := make(chan msg, 1)
	go func() {
		body, err := readFrame(t, r)
		if err != nil {
			return
		}
		var m msg
		_ = json.Unmarshal([]byte(body), &m)
		first <- m
	}()
	select {
	case m := <-first:
		if string(m.ID) != "2" {
			t.Fatalf("expected fast response first, got id %s", m.ID)
		}
	case <-time.After(200 * time.Millisecond):
		t.Fatal("fast request was blocked behind slow request")
	}

	mu.Lock()
	got := append([]string(nil), notes...)
	mu.Unlock()
	if len(got) != 2 || got[0] != "a" || got[1] != "b" {
		t.Fatalf("notifications not processed in order: %v", got)
	}
}

func TestCancelInFlightRequest(t *testing.T) {
	canceled := make(chan struct{})
	started := make(chan struct{})
	h := handlerFuncs{
		req: func(ctx context.Context, conn *jsonrpc.Conn, method string, params json.RawMessage) (interface{}, error) {
			if method == "ping" {
				return "pong", nil
			}
			close(started)
			<-ctx.Done()
			close(canceled)
			return nil, ctx.Err()
		},
		note: func(ctx context.Context, conn *jsonrpc.Conn, method string, params json.RawMessage) {
			var p struct {
				ID jsonrpc.ID `json:"id"`
			}
			if json.Unmarshal(params, &p) == nil {
				conn.Cancel(p.ID)
			}
		},
	}
	cli, r := startPipe(t, h, jsonrpc.Options{})

	writeFrame(t, cli, `{"jsonrpc":"2.0","id":5,"method":"wait"}`)
	<-started
	writeFrame(t, cli, `{"jsonrpc":"2.0","method":"cancel","params":{"id":5}}`)
	body, err := readFrame(t, r)
	if err != nil {
		t.Fatal(err)
	}
	var resp struct {
		ID    json.RawMessage `json:"id"`
		Error struct {
			Code int64 `json:"code"`
		} `json:"error"`
	}
	_ = json.Unmarshal([]byte(body), &resp)
	if string(resp.ID) != "5" || resp.Error.Code != jsonrpc.CodeRequestCancelled {
		t.Fatalf("unexpected cancel response: %s", body)
	}
	select {
	case <-canceled:
	default:
		t.Fatal("handler context was not canceled")
	}

	// Other requests on the same connection keep working.
	writeFrame(t, cli, `{"jsonrpc":"2.0","id":6,"method":"ping"}`)
	body, err = readFrame(t, r)
	if err != nil {
		t.Fatal(err)
	}
	if !strings.Contains(body, `"pong"`) {
		t.Fatalf("connection unusable after cancel: %s", body)
	}
}

func TestCloseCancelsInFlightRequest(t *testing.T) {
	started := make(chan struct{})
	canceled := make(chan struct{})
	h := handlerFuncs{
		req: func(ctx context.Context, conn *jsonrpc.Conn, method string, params json.RawMessage) (interface{}, error) {
			close(started)
			<-ctx.Done()
			close(canceled)
			return nil, ctx.Err()
		},
		note: func(ctx context.Context, conn *jsonrpc.Conn, method string, params json.RawMessage) {},
	}
	cli, _ := startPipe(t, h, jsonrpc.Options{})
	writeFrame(t, cli, `{"jsonrpc":"2.0","id":1,"method":"wait"}`)
	<-started
	cli.Close()
	select {
	case <-canceled:
	case <-time.After(time.Second):
		t.Fatal("in-flight request context not canceled on connection close")
	}
}

func TestStandardErrors(t *testing.T) {
	h := handlerFuncs{
		req: func(ctx context.Context, conn *jsonrpc.Conn, method string, params json.RawMessage) (interface{}, error) {
			switch method {
			case "boom":
				return nil, errors.New("boom")
			case "custom":
				return nil, jsonrpc.NewError(jsonrpc.CodeInvalidParams, "bad", map[string]int{"x": 1})
			}
			return nil, jsonrpc.NewError(jsonrpc.CodeMethodNotFound, "method not found", nil)
		},
		note: func(ctx context.Context, conn *jsonrpc.Conn, method string, params json.RawMessage) {},
	}

	// parse error
	cli, r := startPipe(t, h, jsonrpc.Options{})
	writeFrame(t, cli, `{bad json`)
	body, err := readFrame(t, r)
	if err != nil {
		t.Fatal(err)
	}
	var e struct {
		ID    json.RawMessage      `json:"id"`
		Error struct{ Code int64 } `json:"error"`
	}
	_ = json.Unmarshal([]byte(body), &e)
	if e.Error.Code != jsonrpc.CodeParseError || string(e.ID) != "null" {
		t.Fatalf("parse error response wrong: %s", body)
	}

	// invalid request
	cli2, r2 := startPipe(t, h, jsonrpc.Options{})
	writeFrame(t, cli2, `{"jsonrpc":"2.0","id":3}`)
	body, err = readFrame(t, r2)
	if err != nil {
		t.Fatal(err)
	}
	_ = json.Unmarshal([]byte(body), &e)
	if e.Error.Code != jsonrpc.CodeInvalidRequest {
		t.Fatalf("invalid request response wrong: %s", body)
	}

	// method not found / custom / internal
	cli3, r3 := startPipe(t, h, jsonrpc.Options{})
	for i, tc := range []struct {
		method string
		code   int64
	}{
		{"nope", jsonrpc.CodeMethodNotFound},
		{"custom", jsonrpc.CodeInvalidParams},
		{"boom", jsonrpc.CodeInternalError},
	} {
		writeFrame(t, cli3, fmt.Sprintf(`{"jsonrpc":"2.0","id":%d,"method":%q}`, i+1, tc.method))
		body, err := readFrame(t, r3)
		if err != nil {
			t.Fatal(err)
		}
		var resp struct {
			ID    json.RawMessage `json:"id"`
			Error struct {
				Code int64           `json:"code"`
				Data json.RawMessage `json:"data"`
			} `json:"error"`
		}
		if err := json.Unmarshal([]byte(body), &resp); err != nil {
			t.Fatal(err)
		}
		if resp.Error.Code != tc.code {
			t.Fatalf("%s: got code %d want %d (%s)", tc.method, resp.Error.Code, tc.code, body)
		}
		if tc.method == "custom" && !strings.Contains(string(resp.Error.Data), `"x":1`) {
			t.Fatalf("error data missing: %s", resp.Error.Data)
		}
	}
}

func TestMessageTooLargeClosesConnection(t *testing.T) {
	h := handlerFuncs{
		req: func(ctx context.Context, conn *jsonrpc.Conn, method string, params json.RawMessage) (interface{}, error) {
			return nil, nil
		},
		note: func(ctx context.Context, conn *jsonrpc.Conn, method string, params json.RawMessage) {},
	}
	cli, r := startPipe(t, h, jsonrpc.Options{MaxMessageBytes: 64})
	big := strings.Repeat("x", 200)
	writeFrame(t, cli, fmt.Sprintf(`{"jsonrpc":"2.0","id":1,"method":"m","params":{"v":%q}}`, big))
	_ = cli.SetReadDeadline(time.Now().Add(time.Second))
	if _, err := readFrame(t, r); err == nil {
		t.Fatal("expected connection to close after oversized message")
	}
}
