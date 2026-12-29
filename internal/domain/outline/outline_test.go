package outline_test

import (
	"context"
	"testing"

	"memo/internal/domain/outline"
	"memo/internal/index"
)

func TestOutlineBuild(t *testing.T) {
	ctx := context.Background()
	svc := index.NewService(index.NewMemoryStore())
	content := "* 顶层\n** 子标题\n*** 孙标题\n** 第二个子标题\n* 另一个顶层\n"
	if _, err := svc.Update(ctx, index.SourceInput{RealPath: "/a.org", Content: []byte(content)}); err != nil {
		t.Fatal(err)
	}
	ds, err := svc.Dataset(ctx)
	if err != nil {
		t.Fatal(err)
	}
	tree := outline.Build(ds)
	if len(tree) != 2 || tree[0].Title != "顶层" || len(tree[0].Children) != 2 {
		t.Fatalf("outline = %+v", tree)
	}
	if tree[0].Children[0].Title != "子标题" || len(tree[0].Children[0].Children) != 1 || tree[0].Children[0].Children[0].Title != "孙标题" {
		t.Fatalf("outline child = %+v", tree[0].Children[0])
	}
}
