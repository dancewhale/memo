package jsonrpc

import (
	"context"
	"encoding/json"
	"errors"
	"fmt"
	"io"
	"sync"

	"github.com/sourcegraph/jsonrpc2"
)

// DefaultMaxMessageBytes is the default message size limit (16 MiB).
const DefaultMaxMessageBytes int64 = 16 << 20

// CodeRequestCancelled is the error code returned when a request is cancelled
// through Conn.Cancel while still in flight.
const CodeRequestCancelled = -32800

// Re-export the standard JSON-RPC error codes and types so transports depend
// on internal/jsonrpc rather than the underlying library.
const (
	CodeParseError     = jsonrpc2.CodeParseError
	CodeInvalidRequest = jsonrpc2.CodeInvalidRequest
	CodeMethodNotFound = jsonrpc2.CodeMethodNotFound
	CodeInvalidParams  = jsonrpc2.CodeInvalidParams
	CodeInternalError  = jsonrpc2.CodeInternalError
)

// Error is a JSON-RPC error object.
type Error = jsonrpc2.Error

// ID is a JSON-RPC request ID (number or string).
type ID = jsonrpc2.ID

// NewError builds a JSON-RPC error with optional structured data.
func NewError(code int64, message string, data interface{}) *Error {
	e := &Error{Code: code, Message: message}
	if data != nil {
		e.SetError(data)
	}
	return e
}

// Handler processes requests and notifications for a connection.
//
// Notifications are called synchronously in receive order. Requests are
// dispatched concurrently in their own goroutines with a cancelable context.
type Handler interface {
	HandleRequest(ctx context.Context, conn *Conn, method string, params json.RawMessage) (interface{}, error)
	HandleNotification(ctx context.Context, conn *Conn, method string, params json.RawMessage)
}

// Options configures a connection.
type Options struct {
	MaxMessageBytes int64
}

// Conn wraps a JSON-RPC connection with ordered notifications, concurrent
// requests, request cancellation, serialized writes, and close cleanup.
type Conn struct {
	id      uint64
	jc      *jsonrpc2.Conn
	handler Handler
	baseCtx context.Context

	mu      sync.Mutex
	cancels map[string]context.CancelFunc
	closed  bool
}

// Serve starts a connection over rw. The returned Conn's lifecycle ends when
// the peer closes the connection or Close is called.
func Serve(id uint64, ctx context.Context, rw io.ReadWriteCloser, handler Handler, opts Options) *Conn {
	maxSize := opts.MaxMessageBytes
	if maxSize <= 0 {
		maxSize = DefaultMaxMessageBytes
	}
	stream := NewStream(rw, maxSize)
	connCtx, cancel := context.WithCancel(ctx)
	c := &Conn{
		id:      id,
		handler: handler,
		baseCtx: connCtx,
		cancels: make(map[string]context.CancelFunc),
	}
	ready := make(chan struct{})
	wrapped := handlerFunc(func(hctx context.Context, jc *jsonrpc2.Conn, req *jsonrpc2.Request) {
		// jsonrpc2 starts its read loop inside NewConn before Serve can assign
		// c.jc; wait until the connection reference is published.
		<-ready
		c.handle(hctx, jc, req)
	})
	jc := jsonrpc2.NewConn(connCtx, stream, wrapped)
	c.jc = jc
	close(ready)
	// jsonrpc2.NewConn cancels connCtx on close; make sure external context
	// cancellation cancels it too.
	go func() {
		<-ctx.Done()
		cancel()
		jc.Close()
	}()
	return c
}

type handlerFunc func(context.Context, *jsonrpc2.Conn, *jsonrpc2.Request)

func (f handlerFunc) Handle(ctx context.Context, c *jsonrpc2.Conn, r *jsonrpc2.Request) {
	f(ctx, c, r)
}

func (c *Conn) handle(ctx context.Context, jc *jsonrpc2.Conn, req *jsonrpc2.Request) {
	var params json.RawMessage
	if req.Params != nil {
		params = *req.Params
	}
	if req.Notif {
		// Notifications run on the read loop, strictly in arrival order.
		c.handler.HandleNotification(ctx, c, req.Method, params)
		return
	}

	reqCtx, cancel := context.WithCancel(ctx)
	key := req.ID.String()
	c.mu.Lock()
	if c.closed {
		c.mu.Unlock()
		cancel()
		return
	}
	c.cancels[key] = cancel
	c.mu.Unlock()

	go func() {
		defer func() {
			cancel()
			c.mu.Lock()
			delete(c.cancels, key)
			c.mu.Unlock()
		}()

		var result interface{}
		var err error
		func() {
			defer func() {
				if r := recover(); r != nil {
					err = NewError(CodeInternalError, fmt.Sprintf("internal error: %v", r), nil)
				}
			}()
			result, err = c.handler.HandleRequest(reqCtx, c, req.Method, params)
		}()

		// A cancelled or closed request must not produce a normal result.
		if reqCtx.Err() != nil {
			if errors.Is(reqCtx.Err(), context.Canceled) && ctx.Err() == nil {
				_ = jc.ReplyWithError(ctx, req.ID, NewError(CodeRequestCancelled, "request cancelled", nil))
			}
			return
		}
		if err != nil {
			var rpcErr *Error
			if errors.As(err, &rpcErr) {
				_ = jc.ReplyWithError(ctx, req.ID, rpcErr)
				return
			}
			if errors.Is(err, context.Canceled) {
				_ = jc.ReplyWithError(ctx, req.ID, NewError(CodeRequestCancelled, "request cancelled", nil))
				return
			}
			_ = jc.ReplyWithError(ctx, req.ID, NewError(CodeInternalError, err.Error(), nil))
			return
		}
		_ = jc.Reply(ctx, req.ID, result)
	}()
}

// ID returns the connection identifier assigned by the server.
func (c *Conn) ID() uint64 { return c.id }

// Notify sends a notification to the peer. Writes are serialized.
func (c *Conn) Notify(method string, params interface{}) error {
	return c.jc.Notify(context.Background(), method, params)
}

// Call sends a request to the peer and waits for its response. Writes are
// serialized.
func (c *Conn) Call(ctx context.Context, method string, params, result interface{}) error {
	return c.jc.Call(ctx, method, params, result)
}

// Cancel cancels the in-flight request with the given ID, if any. It returns
// whether a matching request was found.
func (c *Conn) Cancel(id ID) bool {
	c.mu.Lock()
	cancel, ok := c.cancels[id.String()]
	c.mu.Unlock()
	if ok {
		cancel()
	}
	return ok
}

// Close closes the connection and cancels all in-flight requests.
func (c *Conn) Close() error {
	c.mu.Lock()
	if c.closed {
		c.mu.Unlock()
		return nil
	}
	c.closed = true
	for _, cancel := range c.cancels {
		cancel()
	}
	c.cancels = make(map[string]context.CancelFunc)
	c.mu.Unlock()
	return c.jc.Close()
}

// DisconnectNotify returns a channel closed when the peer disconnects or the
// connection closes.
func (c *Conn) DisconnectNotify() <-chan struct{} {
	return c.jc.DisconnectNotify()
}

// Done returns a channel closed when the connection ends.
func (c *Conn) Done() <-chan struct{} {
	return c.jc.DisconnectNotify()
}
