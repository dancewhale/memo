package org

import (
	"strings"
	"testing"
)

const sampleOrg = `#+TITLE: 工作示例
#+AUTHOR: 测试者

* 项目总览 :work:
** DOING [#A] 搜索服务
:PROPERTIES:
:ID: task-search
:KIND: task
:CREATED: [2026-12-02 Wed 09:00]
:END:
SCHEDULED: <2026-12-23 Wed> DEADLINE: <2026-12-25 Fri>
:LOGBOOK:
- State "DOING"       from "TODO"       [2026-12-02 Wed 09:00]
CLOCK: [2026-12-20 Sun 14:00]--[2026-12-20 Sun 15:00] =>  1:00
- State "DONE"        from "DOING"      [2026-12-20 Sun 16:30]
:END:
让短词也能找到材料😀。
*** 双字索引实验
:PROPERTIES:
:KIND: worklog
:TARGET_ID: task-search
:OCCURRED: [2026-12-20 Sun 14:00]
:END:
三字索引无法覆盖双字查询。参见 [[memo-material-for:id:q-001][问题一]] 和 [[id:judgment-001][判断]]。
# 注释里的 [[id:ignore-me]] 不解析
#+begin_src org
* 这不是标题
[[id:also-ignored]]
#+end_src
**** 普通分组
***** WAITING 子任务
:PROPERTIES:
:ID: task-child
:KIND: task
:END:
正文
`

func TestParseSample(t *testing.T) {
	doc, err := Parse("work.org", []byte(sampleOrg))
	if err != nil {
		t.Fatal(err)
	}
	if doc.ContentHash == "" || doc.ParserVersion != ParserVersion {
		t.Fatalf("metadata missing: %+v", doc)
	}
	if len(doc.Keywords) != 2 || doc.Keywords[0].Name != "TITLE" || doc.Keywords[0].Value != "工作示例" {
		t.Fatalf("keywords = %+v", doc.Keywords)
	}
	// Headings: project, search task, log, group, child => 5
	if len(doc.Nodes) != 5 {
		for i, n := range doc.Nodes {
			t.Logf("node %d: %+v", i, n)
		}
		t.Fatalf("got %d nodes, want 5", len(doc.Nodes))
	}
	proj, task, log, group, child := doc.Nodes[0], doc.Nodes[1], doc.Nodes[2], doc.Nodes[3], doc.Nodes[4]
	if proj.ParentSeq != -1 || proj.Level != 1 || proj.Title != "项目总览" || len(proj.Tags) != 1 || proj.Tags[0] != "work" {
		t.Fatalf("project node = %+v", proj)
	}
	if task.ParentSeq != 0 || task.TodoKeyword != "DOING" || task.Priority != "A" || task.Title != "搜索服务" || task.OrgID != "task-search" || task.Kind != "task" {
		t.Fatalf("task node = %+v", task)
	}
	if log.ParentSeq != 1 || log.Kind != "worklog" || log.Title != "双字索引实验" {
		t.Fatalf("log node = %+v", log)
	}
	if group.ParentSeq != 2 || child.ParentSeq != 3 || child.TodoKeyword != "WAITING" || child.Title != "子任务" {
		t.Fatalf("hierarchy wrong: group=%+v child=%+v", group, child)
	}
	if len(proj.ChildSeqs) != 1 || proj.ChildSeqs[0] != 1 || len(task.ChildSeqs) != 1 || task.ChildSeqs[0] != 2 {
		t.Fatalf("child seqs wrong: %+v %+v", proj.ChildSeqs, task.ChildSeqs)
	}

	// Byte range slices must match original bytes exactly.
	if got := sampleOrg[proj.HeadingRange.Start:proj.HeadingRange.End]; got != "* 项目总览 :work:" {
		t.Fatalf("heading slice = %q", got)
	}
	if got := strings.TrimSpace(sampleOrg[task.DirectBodyRange.Start:task.DirectBodyRange.End]); got != "让短词也能找到材料😀。" {
		t.Fatalf("direct body = %q", got)
	}
	if got := sampleOrg[task.SubtreeRange.Start:task.SubtreeRange.End]; !strings.HasSuffix(strings.TrimSpace(got), "正文") || !strings.Contains(got, "双字索引实验") {
		t.Fatalf("subtree slice wrong: %q", got)
	}

	// Planning timestamps.
	if len(task.Planning.Scheduled) != 1 || task.Planning.Scheduled[0].Year != 2026 || task.Planning.Scheduled[0].Month != 12 || task.Planning.Scheduled[0].Day != 23 {
		t.Fatalf("scheduled = %+v", task.Planning.Scheduled)
	}
	if len(task.Planning.Deadline) != 1 || !task.Planning.Deadline[0].HasTime {
		// DEADLINE has no time in sample.
		if len(task.Planning.Deadline) != 1 || task.Planning.Deadline[0].HasTime {
			t.Fatalf("deadline = %+v", task.Planning.Deadline)
		}
	}

	// Logbook events: state, clock, state.
	if len(task.LogEvents) != 3 {
		t.Fatalf("log events = %+v", task.LogEvents)
	}
	if task.LogEvents[0].Type != "state" || task.LogEvents[0].TargetState != "DOING" || task.LogEvents[0].FromState != "TODO" || task.LogEvents[0].Timestamp.Hour != 9 {
		t.Fatalf("event 0 = %+v", task.LogEvents[0])
	}
	if task.LogEvents[1].Type != "clock" || task.LogEvents[1].EndTimestamp == nil || task.LogEvents[1].Duration != "1:00" {
		t.Fatalf("event 1 = %+v", task.LogEvents[1])
	}
	if task.LogEvents[2].TargetState != "DONE" || task.LogEvents[2].Timestamp.Minute != 30 || task.LogEvents[2].Seq != 2 {
		t.Fatalf("event 2 = %+v", task.LogEvents[2])
	}

	// Links: only two real links, comments and src blocks ignored.
	if len(doc.Links) != 2 {
		for _, l := range doc.Links {
			t.Logf("link: %+v", l)
		}
		t.Fatalf("got %d links, want 2", len(doc.Links))
	}
	l0 := doc.Links[0]
	if l0.Protocol != "memo-material-for" || l0.TargetSource != "id" || l0.TargetID != "q-001" || l0.Description != "问题一" || l0.NodeSeq != 2 {
		t.Fatalf("link 0 = %+v", l0)
	}
	if got := sampleOrg[l0.Range.Start:l0.Range.End]; got != "[[memo-material-for:id:q-001][问题一]]" {
		t.Fatalf("link slice = %q", got)
	}
	l1 := doc.Links[1]
	if l1.Protocol != "id" || l1.Path != "judgment-001" || l1.TargetSource != "id" || l1.TargetID != "judgment-001" {
		t.Fatalf("link 1 = %+v", l1)
	}
}

func TestParseCRLFOffsets(t *testing.T) {
	content := "* TODO 任务\r\n:PROPERTIES:\r\n:ID: t1\r\n:KIND: task\r\n:END:\r\n正文\r\n** 子任务\r\n"
	doc, err := Parse("crlf.org", []byte(content))
	if err != nil {
		t.Fatal(err)
	}
	if len(doc.Nodes) != 2 {
		t.Fatalf("nodes = %d", len(doc.Nodes))
	}
	n := doc.Nodes[0]
	if n.Title != "任务" || n.OrgID != "t1" || n.ChildSeqs[0] != 1 {
		t.Fatalf("node = %+v", n)
	}
	if got := content[n.HeadingRange.Start:n.HeadingRange.End]; got != "* TODO 任务" {
		t.Fatalf("heading slice = %q", got)
	}
	if got := strings.TrimSpace(content[n.DirectBodyRange.Start:n.DirectBodyRange.End]); got != "正文" {
		t.Fatalf("body = %q", got)
	}
}

func TestTimestampParsing(t *testing.T) {
	cases := []struct {
		raw      string
		ok       bool
		active   bool
		hasTime  bool
		hour     int
		hasRange bool
		endHour  int
	}{
		{"<2026-12-20 Sun 14:00>", true, true, true, 14, false, 0},
		{"[2026-12-20 Sun 14:00-15:30]", true, false, true, 14, true, 15},
		{"<2026-12-20>", true, true, false, 0, false, 0},
		{"<2026-02-30>", false, false, false, 0, false, 0},
		{"2026-12-20", false, false, false, 0, false, 0},
	}
	for _, c := range cases {
		ts, ok := ParseTimestamp(c.raw)
		if ok != c.ok {
			t.Fatalf("%s: ok=%v want %v", c.raw, ok, c.ok)
		}
		if !ok {
			continue
		}
		if ts.Active != c.active || ts.HasTime != c.hasTime || ts.Hour != c.hour || ts.HasEndTime != c.hasRange || (c.hasRange && ts.EndHour != c.endHour) {
			t.Fatalf("%s: %+v", c.raw, ts)
		}
		if ts.Raw != c.raw {
			t.Fatalf("raw not preserved: %q", ts.Raw)
		}
	}
}

func TestInvalidUTF8Rejected(t *testing.T) {
	if _, err := Parse("bad.org", []byte{0xff, 0xfe}); err == nil {
		t.Fatal("expected error for invalid UTF-8")
	}
}

func TestHeadingInsideBlockIgnored(t *testing.T) {
	content := "* Real\n#+begin_example\n* Fake\n#+end_example\n* Real2\n"
	doc, err := Parse("b.org", []byte(content))
	if err != nil {
		t.Fatal(err)
	}
	if len(doc.Nodes) != 2 || doc.Nodes[0].Title != "Real" || doc.Nodes[1].Title != "Real2" {
		t.Fatalf("nodes = %+v", doc.Nodes)
	}
}
