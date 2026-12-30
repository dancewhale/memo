// Command memo is the foreground Memo backend service (D122, D125).
package main

import (
	"context"
	"fmt"
	"io"
	"log"
	"os"
	"os/signal"
	"sync"
	"syscall"
	"time"

	"memo/internal/adapter"
	"memo/internal/api"
	"memo/internal/app"
	"memo/internal/config"
	"memo/internal/document"
	"memo/internal/domain/relation"
	"memo/internal/domain/task"
	"memo/internal/index"
	"memo/internal/socket"
	"memo/internal/storage/raw"
	"memo/internal/transport/lsp"
	"memo/internal/transport/rpc"
)

func main() {
	if err := run(os.Args[1:], os.Getenv, os.Stderr); err != nil {
		fmt.Fprintf(os.Stderr, "memo: %v\n", err)
		os.Exit(1)
	}
}

func run(args []string, getenv func(string) string, stderr io.Writer) error {
	logger := log.New(stderr, "memo: ", log.LstdFlags)
	cfg, err := config.Load(args, getenv, stderr)
	if err != nil {
		return err
	}

	rawStore, err := raw.OpenFileStore(cfg.DataDir)
	if err != nil {
		return fmt.Errorf("raw store: %w", err)
	}
	indexMgr, err := index.OpenManager(context.Background(), index.ManagerOptions{
		IndexDir: cfg.IndexDir,
		Raw:      rawStore,
	})
	if err != nil {
		return fmt.Errorf("index: %w", err)
	}
	syncCtx, syncCancel := context.WithCancel(context.Background())
	defer func() {
		syncCancel()
		_ = indexMgr.Close()
	}()

	rpcLn, err := socket.Listen(cfg.RPCSocket)
	if err != nil {
		return fmt.Errorf("rpc socket: %w", err)
	}
	lspLn, err := socket.Listen(cfg.LSPSocket)
	if err != nil {
		rpcLn.Close()
		return fmt.Errorf("lsp socket: %w", err)
	}

	docs := document.NewService()
	docs.SetEmacsProbe(emacsprobe{})
	rpcSrv := rpc.NewServer(rpc.Options{MaxMessageBytes: cfg.MaxMessageBytes, Document: docs})
	lspSrv := lsp.NewServer(lsp.Options{MaxMessageBytes: cfg.MaxMessageBytes, Document: docs})
	docs.SetEditorClient(lspSrv)

	application := app.New(docs, app.Options{})
	application.Register(task.CompleteOperation{})
	application.Register(task.PromoteOperation{})
	application.Register(task.ConvertToProjectOperation{})
	application.Register(task.SetStateOperation{})
	application.Register(relation.AddLinkOperation{})
	apiSrv := api.New(api.Options{
		Document:   docs,
		Index:      indexMgr,
		App:        application,
		Raw:        rawStore,
		OrgRoots:   cfg.OrgRoots,
		RawDomains: cfg.RawDomains,
	})
	apiSrv.Register(rpcSrv)
	go apiSrv.RunSaveBridge(syncCtx)
	go apiSrv.RunSync(syncCtx, cfg.ScanInterval, cfg.ReconcileInterval, func(err error) {
		logger.Printf("index sync: %v", err)
	})

	errCh := make(chan error, 2)
	go func() { errCh <- rpcSrv.Serve(rpcLn) }()
	go func() { errCh <- lspSrv.Serve(lspLn) }()
	logger.Printf("listening rpc=%s lsp=%s", cfg.RPCSocket, cfg.LSPSocket)

	sigCh := make(chan os.Signal, 1)
	signal.Notify(sigCh, syscall.SIGTERM, syscall.SIGINT)
	defer signal.Stop(sigCh)

	var runErr error
	select {
	case sig := <-sigCh:
		logger.Printf("received signal %v, shutting down", sig)
	case err := <-errCh:
		if err != nil {
			runErr = err
		}
		logger.Printf("listener stopped: %v", err)
	}

	// Stop accepting, close active connections, and remove our sockets.
	rpcSrv.Close()
	lspSrv.Close()
	stopErr := rpcLn.Close()
	if e := lspLn.Close(); stopErr == nil {
		stopErr = e
	}

	// Wait briefly for accept loops to finish.
	var wg sync.WaitGroup
	for i := 0; i < 2; i++ {
		wg.Add(1)
		go func() {
			defer wg.Done()
			select {
			case <-errCh:
			case <-time.After(time.Second):
			}
		}()
	}
	wg.Wait()
	if runErr != nil {
		return runErr
	}
	return stopErr
}

type emacsprobe struct{}

func (emacsprobe) Probe(ctx context.Context) (bool, bool, error) {
	p := adapter.NewEmacsclientProbe("emacsclient", 2*time.Second)
	res, err := p.Probe(ctx)
	return res.Reachable, res.Unknown, err
}

func (emacsprobe) NativeOpenFiles(ctx context.Context) ([]string, error) {
	p := adapter.NewEmacsclientProbe("emacsclient", 2*time.Second)
	return p.NativeOpenFiles(ctx)
}
