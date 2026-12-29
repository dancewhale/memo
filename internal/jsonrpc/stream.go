package jsonrpc

import (
	"bufio"
	"bytes"
	"encoding/json"
	"errors"
	"fmt"
	"io"
	"log"
	"strconv"
	"strings"
	"sync"
)

// ErrMessageTooLarge is returned when an incoming frame exceeds the configured
// message size limit. The connection is closed by the underlying dispatcher.
var ErrMessageTooLarge = errors.New("jsonrpc: message exceeds size limit")

// ErrParseError indicates the frame body was not valid JSON.
var ErrParseError = errors.New("jsonrpc: parse error")

// ErrInvalidRequest indicates the frame was valid JSON but not a valid
// JSON-RPC 2.0 message.
var ErrInvalidRequest = errors.New("jsonrpc: invalid request")

const maxHeaderLine = 64 * 1024

// Stream implements jsonrpc2.ObjectStream with Content-Length framing,
// a configurable maximum message size, and JSON-RPC parse/invalid-request
// error replies for malformed frames.
type Stream struct {
	rw      io.ReadWriteCloser
	r       *bufio.Reader
	w       *bufio.Writer
	maxSize int64

	readMu  sync.Mutex
	writeMu sync.Mutex
}

// NewStream wraps rw with Content-Length framing. maxSize <= 0 disables the
// size limit.
func NewStream(rw io.ReadWriteCloser, maxSize int64) *Stream {
	return &Stream{
		rw:      rw,
		r:       bufio.NewReader(rw),
		w:       bufio.NewWriter(rw),
		maxSize: maxSize,
	}
}

func (s *Stream) readHeader() (int64, error) {
	var contentLength int64 = -1
	for {
		line, err := s.r.ReadString('\n')
		if err != nil {
			return 0, err
		}
		if len(line) > maxHeaderLine {
			return 0, fmt.Errorf("jsonrpc: header line too long")
		}
		if !strings.HasSuffix(line, "\r\n") {
			return 0, fmt.Errorf("jsonrpc: line endings must be \\r\\n")
		}
		line = strings.TrimSuffix(line, "\r\n")
		if line == "" {
			break
		}
		if idx := strings.IndexByte(line, ':'); idx >= 0 {
			name := strings.TrimSpace(line[:idx])
			value := strings.TrimSpace(line[idx+1:])
			if strings.EqualFold(name, "Content-Length") {
				n, err := strconv.ParseInt(value, 10, 64)
				if err != nil || n < 0 {
					return 0, fmt.Errorf("jsonrpc: invalid Content-Length %q", value)
				}
				contentLength = n
			}
		}
	}
	if contentLength < 0 {
		return 0, fmt.Errorf("jsonrpc: no Content-Length header found")
	}
	return contentLength, nil
}

// ReadObject implements jsonrpc2.ObjectStream.
func (s *Stream) ReadObject(v interface{}) error {
	s.readMu.Lock()
	defer s.readMu.Unlock()

	n, err := s.readHeader()
	if err != nil {
		return err
	}
	if n == 0 {
		return errors.New("jsonrpc: empty message")
	}
	if s.maxSize > 0 && n > s.maxSize {
		log.Printf("jsonrpc: message size %d exceeds limit %d, closing connection", n, s.maxSize)
		return ErrMessageTooLarge
	}
	body := make([]byte, n)
	if _, err := io.ReadFull(s.r, body); err != nil {
		return err
	}
	if !json.Valid(body) {
		_ = s.writeRawError(nil, CodeParseError, "parse error")
		return ErrParseError
	}
	if err := json.Unmarshal(body, v); err != nil {
		// Valid JSON but not a recognizable JSON-RPC message.
		id := extractID(body)
		_ = s.writeRawError(id, CodeInvalidRequest, "invalid request")
		return ErrInvalidRequest
	}
	return nil
}

// WriteObject implements jsonrpc2.ObjectStream.
func (s *Stream) WriteObject(obj interface{}) error {
	data, err := json.Marshal(obj)
	if err != nil {
		return err
	}
	return s.writeFrame(data)
}

func (s *Stream) writeFrame(data []byte) error {
	s.writeMu.Lock()
	defer s.writeMu.Unlock()
	if _, err := fmt.Fprintf(s.w, "Content-Length: %d\r\n\r\n", len(data)); err != nil {
		return err
	}
	if _, err := s.w.Write(data); err != nil {
		return err
	}
	return s.w.Flush()
}

func (s *Stream) writeRawError(id json.RawMessage, code int64, message string) error {
	if len(id) == 0 {
		id = json.RawMessage("null")
	}
	resp := struct {
		JSONRPC string          `json:"jsonrpc"`
		ID      json.RawMessage `json:"id"`
		Error   struct {
			Code    int64  `json:"code"`
			Message string `json:"message"`
		} `json:"error"`
	}{
		JSONRPC: "2.0",
		ID:      id,
	}
	resp.Error.Code = code
	resp.Error.Message = message
	data, err := json.Marshal(resp)
	if err != nil {
		return err
	}
	return s.writeFrame(data)
}

func extractID(body []byte) json.RawMessage {
	var probe struct {
		ID json.RawMessage `json:"id"`
	}
	if err := json.Unmarshal(body, &probe); err != nil {
		return nil
	}
	if len(bytes.TrimSpace(probe.ID)) == 0 || string(bytes.TrimSpace(probe.ID)) == "null" {
		return nil
	}
	return probe.ID
}

// Close implements jsonrpc2.ObjectStream.
func (s *Stream) Close() error {
	return s.rw.Close()
}
