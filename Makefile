GO ?= go
EMACS ?= emacs
BIN := bin/memo

.PHONY: build test race test-elisp test-all clean

build:
	mkdir -p bin
	$(GO) build -o $(BIN) ./cmd/memo

test:
	$(GO) vet ./...
	$(GO) test ./... -count=1

race:
	$(GO) test -race ./... -count=1

test-elisp:
	./elisp/test/run-adapter-test.sh
	./elisp/test/run-rpc-test.sh
	./elisp/test/run-ui-test.sh
	./elisp/test/run-e2e-test.sh

test-all: test test-elisp

clean:
	rm -rf bin
