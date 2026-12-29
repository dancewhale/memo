package content

import (
	"strings"
	"testing"

	"memo/internal/org"
)

const contentFixture = `* 实验日志
:PROPERTIES:
:ID: log-1
:KIND: worklog
:END:
日志直接正文。
** 普通小节
:PROPERTIES:
:ID: ordinary-1
:END:
普通小节正文。
*** 判断一
:PROPERTIES:
:ID: j-1
:KIND: judgment
:END:
判断正文。
**** 适用条件
:PROPERTIES:
:ID: j-cond
:END:
判断的普通下级。
***** 独立笔记
:PROPERTIES:
:ID: note-1
:KIND: note
:END:
笔记正文。
** 下一步
继续实验。
** TODO 任务候选
无 KIND 候选属于父记录。
** 子任务
:PROPERTIES:
:ID: t-1
:KIND: task
:END:
任务正文。
`

func TestRecordBoundariesAndFragments(t *testing.T) {
	doc, err := org.Parse("logs.org", []byte(contentFixture))
	if err != nil {
		t.Fatal(err)
	}
	findSeq := func(id string) int {
		for _, n := range doc.Nodes {
			if n.OrgID == id {
				return n.Seq
			}
		}
		return -1
	}
	// Worklog record includes direct body, ordinary subsection, candidate,
	// excludes judgment and task subtrees.
	logSeq := 0
	res, err := ComputeRange(doc, logSeq)
	if err != nil {
		t.Fatal(err)
	}
	if len(res.Record) != 2 {
		t.Fatalf("record fragments = %+v", res.Record)
	}
	var recordText strings.Builder
	for _, r := range res.Record {
		recordText.WriteString(string(doc.Content[r.Start:r.End]))
	}
	text := recordText.String()
	for _, want := range []string{"日志直接正文", "普通小节正文", "下一步", "继续实验", "任务候选", "无 KIND 候选属于父记录"} {
		if !strings.Contains(text, want) {
			t.Fatalf("record missing %q:\n%s", want, text)
		}
	}
	for _, notWant := range []string{"判断正文", "判断的普通下级", "笔记正文", "任务正文"} {
		if strings.Contains(text, notWant) {
			t.Fatalf("record leaked %q:\n%s", notWant, text)
		}
	}
	if len(res.Excluded) != 2 || res.Excluded[0].OrgID != "j-1" || res.Excluded[1].OrgID != "t-1" {
		t.Fatalf("excluded = %+v", res.Excluded)
	}
	// Subtree still includes everything.
	subtreeText := string(doc.Content[res.Subtree.Start:res.Subtree.End])
	if !strings.Contains(subtreeText, "判断正文") || !strings.Contains(subtreeText, "任务正文") {
		t.Fatalf("subtree incomplete: %q", subtreeText)
	}

	// Judgment record includes its own body and ordinary child, excludes Note.
	jRes, err := ComputeRange(doc, findSeq("j-1"))
	if err != nil {
		t.Fatal(err)
	}
	var jText strings.Builder
	for _, r := range jRes.Record {
		jText.WriteString(string(doc.Content[r.Start:r.End]))
	}
	if !strings.Contains(jText.String(), "判断正文") || !strings.Contains(jText.String(), "判断的普通下级") {
		t.Fatalf("judgment record = %q", jText.String())
	}
	if strings.Contains(jText.String(), "笔记正文") || len(jRes.Excluded) != 1 || jRes.Excluded[0].OrgID != "note-1" {
		t.Fatalf("judgment record leaked note: excluded=%+v text=%q", jRes.Excluded, jText.String())
	}

	// Note record has only its own body; Direct equals direct body range.
	nRes, _ := ComputeRange(doc, findSeq("note-1"))
	if len(nRes.Record) != 1 || !strings.Contains(string(doc.Content[nRes.Record[0].Start:nRes.Record[0].End]), "笔记正文") {
		t.Fatalf("note record = %+v", nRes)
	}
	if nRes.Direct != doc.Nodes[findSeq("note-1")].DirectBodyRange {
		t.Fatalf("direct mismatch: %+v", nRes.Direct)
	}
	// Ordinary subsection with only ID remains in parent record (already checked
	// via 普通小节正文) and has its own record containing nested judgment excluded.
	ordRes, _ := ComputeRange(doc, findSeq("ordinary-1"))
	if len(ordRes.Excluded) != 1 || ordRes.Excluded[0].OrgID != "j-1" {
		t.Fatalf("ordinary record excluded = %+v", ordRes.Excluded)
	}
	if _, err := ComputeRange(doc, 999); err == nil {
		t.Fatal("expected error for missing node")
	}
}
