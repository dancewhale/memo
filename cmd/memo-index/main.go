// Command memo-index is a temporary S2 verification CLI that indexes Org files
// and prints read-only query results as JSON (D126).
package main

import (
	"context"
	"encoding/json"
	"flag"
	"fmt"
	"os"
	"path/filepath"

	"memo/internal/domain/outline"
	"memo/internal/domain/task"
	"memo/internal/domain/timeline"
	"memo/internal/index"
	"memo/internal/model"
)

func main() {
	if len(os.Args) < 2 {
		fmt.Fprintln(os.Stderr, "usage: memo-index [-db index.sqlite] <outline|tasks|timeline|coverage> [flags] file...")
		os.Exit(2)
	}
	args := os.Args[1:]
	dbPath := ""
	if len(args) >= 2 && args[0] == "-db" {
		dbPath = args[1]
		args = args[2:]
	}
	if len(args) < 2 {
		fmt.Fprintln(os.Stderr, "memo-index: command and at least one file are required")
		os.Exit(2)
	}
	ctx := context.Background()
	cmd := args[0]
	fs := flag.NewFlagSet(cmd, flag.ExitOnError)
	date := fs.String("date", "", "exact date YYYY-MM-DD (timeline)")
	from := fs.String("from", "", "from date YYYY-MM-DD (timeline)")
	to := fs.String("to", "", "to date YYYY-MM-DD (timeline)")
	project := fs.String("project", "", "project Org ID (timeline)")
	taskID := fs.String("task", "", "task Org ID (timeline)")
	tag := fs.String("tag", "", "tag (timeline)")
	if err := fs.Parse(args[1:]); err != nil {
		os.Exit(2)
	}
	files := fs.Args()
	if len(files) == 0 {
		fmt.Fprintln(os.Stderr, "memo-index: at least one Org file is required")
		os.Exit(2)
	}

	svc, cleanup, err := newService(ctx, dbPath)
	if err != nil {
		fatal(err)
	}
	defer cleanup()
	realPaths := make([]string, 0, len(files))
	for _, path := range files {
		abs, err := filepath.Abs(path)
		if err != nil {
			fatal(err)
		}
		content, err := os.ReadFile(abs)
		if err != nil {
			fatal(err)
		}
		if _, err := svc.Update(ctx, index.SourceInput{AccessPath: abs, RealPath: abs, Content: content}); err != nil {
			fatal(err)
		}
		realPaths = append(realPaths, abs)
	}
	ds, err := svc.Dataset(ctx)
	if err != nil {
		fatal(err)
	}
	cov, err := svc.Coverage(ctx, nil)
	if err != nil {
		fatal(err)
	}

	var out interface{}
	switch cmd {
	case "outline":
		out = map[string]interface{}{"outline": outline.Build(ds), "coverage": cov}
	case "tasks":
		tix := task.Build(ds)
		out = map[string]interface{}{
			"tasks":             tix.Tasks,
			"taskCandidates":    tix.TaskCandidates,
			"projects":          tix.Projects,
			"projectCandidates": tix.ProjectCandidates,
			"projectTrees":      tix.ProjectTrees,
			"diagnostics":       tix.Diagnostics,
			"coverage":          cov,
		}
	case "timeline":
		tix := task.Build(ds)
		tl := timeline.Build(ds, tix)
		entries := tl.Entries(timeline.Filter{
			Date: *date, From: *from, To: *to, ProjectOrgID: *project, TaskOrgID: *taskID, Tag: *tag,
		})
		out = map[string]interface{}{"entries": entries, "coverage": cov}
	case "coverage":
		out = map[string]interface{}{"coverage": cov}
	default:
		fmt.Fprintf(os.Stderr, "memo-index: unknown command %q\n", cmd)
		os.Exit(2)
	}
	enc := json.NewEncoder(os.Stdout)
	enc.SetIndent("", "  ")
	if err := enc.Encode(out); err != nil {
		fatal(err)
	}
}

func newService(ctx context.Context, dbPath string) (*index.Service, func(), error) {
	if dbPath == "" {
		return index.NewService(index.NewMemoryStore()), func() {}, nil
	}
	store, err := index.NewSQLiteStore(ctx, dbPath)
	if err != nil {
		return nil, nil, err
	}
	return index.NewService(store), func() { _ = store.Close() }, nil
}

func fatal(err error) {
	fmt.Fprintf(os.Stderr, "memo-index: %v\n", err)
	os.Exit(1)
}

var _ = model.CoverageComplete
