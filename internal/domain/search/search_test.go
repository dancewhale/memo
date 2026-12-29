package search

import (
	"context"
	"testing"

	"memo/internal/index"
)

const searchFixture = `* 项目一
:PROPERTIES:
:ID: proj-1
:KIND: project
:END:
** TODO 搜索服务
:PROPERTIES:
:ID: task-1
:KIND: task
:END:
让短词也能找到材料，实验记录在这里。
** 其他日志 :exp:
:PROPERTIES:
:ID: log-1
:KIND: worklog
:TARGET_ID: task-1
:END:
普通正文与 [[memo-material-for:id:q-001][问题一]]。
`

func buildSearchDataset(t *testing.T) (*index.Service, map[string][]byte) {
	t.Helper()
	ctx := context.Background()
	svc := index.NewService(index.NewMemoryStore())
	if _, err := svc.Update(ctx, index.SourceInput{RealPath: "/a.org", Content: []byte(searchFixture)}); err != nil {
		t.Fatal(err)
	}
	return svc, map[string][]byte{"/a.org": []byte(searchFixture)}
}

func TestSearchFieldsFiltersAndSnippet(t *testing.T) {
	svc, contents := buildSearchDataset(t)
	ds, _ := svc.Dataset(context.Background())
	reader := func(path string) ([]byte, error) { return contents[path], nil }

	// Title match.
	items := Query(ds, reader, Params{Query: "搜索"})
	if len(items) != 1 || items[0].Node.OrgID != "task-1" || !containsString(items[0].MatchedFields, "title") {
		t.Fatalf("title search = %+v", items)
	}
	// Body match with snippet and Unicode safety.
	items = Query(ds, reader, Params{Query: "实验记录"})
	if len(items) != 1 || items[0].Node.OrgID != "task-1" || !containsString(items[0].MatchedFields, "body") || items[0].Snippet == "" {
		t.Fatalf("body search = %+v", items)
	}
	// Link match.
	items = Query(ds, reader, Params{Query: "memo-material-for"})
	if len(items) != 1 || items[0].Node.OrgID != "log-1" || !containsString(items[0].MatchedFields, "link") {
		t.Fatalf("link search = %+v", items)
	}
	// Tag filter + kind filter.
	if got := Query(ds, reader, Params{Query: "正文", Tag: "exp"}); len(got) != 1 || got[0].Node.OrgID != "log-1" {
		t.Fatalf("tag filtered search = %+v", got)
	}
	if got := Query(ds, reader, Params{Query: "正文", Kind: "task"}); len(got) != 0 {
		t.Fatalf("kind filtered search = %+v", got)
	}
	// Empty query and limit.
	if got := Query(ds, reader, Params{Query: "  "}); len(got) != 0 {
		t.Fatalf("empty query = %+v", got)
	}
	if got := Query(ds, reader, Params{Query: "项目", Limit: 1}); len(got) != 1 {
		t.Fatalf("limit = %+v", got)
	}
	// Reader failure still matches metadata fields.
	if got := Query(ds, func(string) ([]byte, error) { return nil, errTest{} }, Params{Query: "搜索"}); len(got) != 1 {
		t.Fatalf("metadata search with reader error = %+v", got)
	}
}

type errTest struct{}

func (errTest) Error() string { return "read failed" }
