package timeline_test

import (
	"context"
	"testing"

	"memo/internal/domain/task"
	"memo/internal/domain/timeline"
	"memo/internal/index"
	"memo/internal/model"
)

const gtdOrg = `* 项目一
:PROPERTIES:
:ID: proj-1
:KIND: project
:END:
** PROJ 子项目
:PROPERTIES:
:ID: proj-2
:KIND: project
:END:
** DOING 搜索服务
:PROPERTIES:
:ID: task-1
:KIND: task
:END:
*** 普通分组
**** TODO 双字切分
:PROPERTIES:
:ID: task-2
:KIND: task
:END:
`

const logsOrg = `* 2026-12 工作日志
** 补记双字测试
:PROPERTIES:
:ID: log-1
:KIND: worklog
:TARGET_ID: task-1
:CREATED: [2026-12-22 Tue 09:00]
:OCCURRED: [2026-12-20 Sun 14:00]
:END:
实验记录
** 项目整体进度
:PROPERTIES:
:ID: log-2
:KIND: worklog
:TARGET_ID: proj-1
:CREATED: [2026-12-22 Tue 10:00]
:END:
收窄范围
** 没有归属 :tag1:
:PROPERTIES:
:ID: log-3
:KIND: worklog
:OCCURRED: <2026-12-21 Mon>
:END:
没有归属日志
** 子项目进度 :subtag:
:PROPERTIES:
:ID: log-4
:KIND: worklog
:TARGET_ID: proj-2
:OCCURRED: [2026-12-20 Sun 09:00]
:END:
子项目直接日志
** 子任务日志
:PROPERTIES:
:ID: log-5
:KIND: worklog
:TARGET_ID: task-2
:END:
无日期
** 无效归属
:PROPERTIES:
:ID: log-6
:KIND: worklog
:TARGET_ID: missing-id
:CREATED: [2026-12-19 Sat 08:00]
:END:
无效目标
`

const doneOrg = `* 已完成两次
:PROPERTIES:
:ID: task-twice
:KIND: task
:END:
:LOGBOOK:
- State "DONE" from "TODO" [2026-12-10 Thu 10:00]
- State "TODO" from "DONE" [2026-12-11 Fri 09:00]
- State "DONE" from "TODO" [2026-12-20 Sun 16:30]
:END:
* DONE 回退任务
:PROPERTIES:
:ID: task-fallback
:KIND: task
:END:
CLOSED: [2026-12-20 Sun 16:30]
* CANCELLED 取消任务
:PROPERTIES:
:ID: task-cancelled
:KIND: task
:END:
:LOGBOOK:
- State "DOING" from "TODO" [2026-12-19 Sat 09:00]
:END:
CLOSED: [2026-12-20 Sun 16:30]
* DOING 有历史任务
:PROPERTIES:
:ID: task-history
:KIND: task
:END:
:LOGBOOK:
- State "DONE" from "TODO" [2026-12-15 Tue 11:00]
- State "DOING" from "DONE" [2026-12-16 Wed 09:00]
:END:
CLOSED: [2026-12-16 Wed 10:00]
* DONE 无CLOSED
:PROPERTIES:
:ID: task-noclosed
:KIND: task
:END:
* DONE 仅有未完成历史
:PROPERTIES:
:ID: task-fallback-incomplete
:KIND: task
:END:
:LOGBOOK:
- State "DOING" from "TODO" [2026-12-18 Fri 09:00]
- State "WAITING" from "DOING" [2026-12-19 Sat 09:00]
:END:
CLOSED: [2026-12-21 Mon 08:15]
* DONE 无效CLOSED
:PROPERTIES:
:ID: task-invalid-closed
:KIND: task
:END:
CLOSED: [2026-02-30 Mon 10:00]
* PROJ 候选项目
:PROPERTIES:
:ID: task-candidate
:END:
`

func build(t *testing.T, files map[string]string) (*task.Index, *timeline.Index) {
	t.Helper()
	ctx := context.Background()
	svc := index.NewService(index.NewMemoryStore())
	for path, content := range files {
		if _, err := svc.Update(ctx, index.SourceInput{RealPath: path, Content: []byte(content)}); err != nil {
			t.Fatal(err)
		}
	}
	ds, err := svc.Dataset(ctx)
	if err != nil {
		t.Fatal(err)
	}
	tix := task.Build(ds)
	return tix, timeline.Build(ds, tix)
}

func worklogByID(tl *timeline.Index, id string) timeline.WorklogEntry {
	for _, w := range tl.Worklogs {
		if w.Node.OrgID == id {
			return w
		}
	}
	return timeline.WorklogEntry{}
}

func TestWorklogDateAndAttribution(t *testing.T) {
	_, tl := build(t, map[string]string{"/gtd.org": gtdOrg, "/logs.org": logsOrg})
	if len(tl.Worklogs) != 6 {
		t.Fatalf("worklogs = %d", len(tl.Worklogs))
	}
	l1 := worklogByID(tl, "log-1")
	if l1.Date.Source != "occurred" || l1.Date.DateString() != "2026-12-20" || l1.Date.Hour != 14 || l1.Date.Minute != 0 {
		t.Fatalf("log-1 date = %+v", l1.Date)
	}
	if l1.OwnerKind != timeline.OwnerTask || l1.OwnerOrgID != "task-1" || l1.OwnerRef == nil || l1.OwnerRef.NodeSeq < 0 {
		t.Fatalf("log-1 owner = %+v", l1)
	}
	l2 := worklogByID(tl, "log-2")
	if l2.Date.Source != "created" || l2.Date.DateString() != "2026-12-22" || l2.OwnerKind != timeline.OwnerProject {
		t.Fatalf("log-2 = %+v", l2)
	}
	l3 := worklogByID(tl, "log-3")
	if l3.Date.Source != "occurred" || l3.Date.DateString() != "2026-12-21" || l3.Date.HasTime || l3.OwnerKind != timeline.OwnerNone || l3.InvalidAttribution != "" {
		t.Fatalf("log-3 = %+v", l3)
	}
	l5 := worklogByID(tl, "log-5")
	if l5.Date.HasDate || l5.Date.DateString() != "" || l5.OwnerKind != timeline.OwnerTask || l5.OwnerOrgID != "task-2" {
		t.Fatalf("log-5 = %+v", l5)
	}
	l6 := worklogByID(tl, "log-6")
	if l6.OwnerKind != timeline.OwnerNone || l6.InvalidAttribution != "target-not-found" || l6.Date.DateString() != "2026-12-19" {
		t.Fatalf("log-6 = %+v", l6)
	}
}

func TestTimelineFilters(t *testing.T) {
	_, tl := build(t, map[string]string{"/gtd.org": gtdOrg, "/logs.org": logsOrg})

	// Global by date.
	got := tl.Entries(timeline.Filter{Date: "2026-12-20"})
	if len(got) != 2 {
		t.Fatalf("2026-12-20 entries = %d: %+v", len(got), got)
	}
	for _, e := range got {
		if e.Kind != "worklog" {
			t.Fatalf("unexpected kind: %+v", e)
		}
	}
	// Date with boundary range.
	if got := tl.Entries(timeline.Filter{From: "2026-12-21", To: "2026-12-22"}); len(got) != 2 {
		// log-3 (21 occurred), log-2 (22 created); log-1 occurred 20 so excluded.
		t.Fatalf("range entries = %d: %+v", len(got), got)
	}
	// Project filter includes direct project logs, task logs and subproject logs.
	proj := tl.Entries(timeline.Filter{ProjectOrgID: "proj-1", Date: "2026-12-20"})
	if len(proj) != 2 {
		t.Fatalf("project entries = %d: %+v", len(proj), proj)
	}
	// Task filter includes descendant task logs only.
	taskGot := tl.Entries(timeline.Filter{TaskOrgID: "task-1"})
	ids := map[string]bool{}
	for _, e := range taskGot {
		if e.Worklog != nil {
			ids[e.Worklog.Node.OrgID] = true
		}
	}
	if !ids["log-1"] || !ids["log-5"] || ids["log-2"] || len(ids) != 2 {
		t.Fatalf("task filter logs = %v", ids)
	}
	// Tag filter.
	tagGot := tl.Entries(timeline.Filter{Tag: "subtag"})
	if len(tagGot) != 1 || tagGot[0].Worklog == nil || tagGot[0].Worklog.Node.OrgID != "log-4" {
		t.Fatalf("tag filter = %+v", tagGot)
	}
	// Unattributed worklogs appear in global timeline.
	var sawLog3 bool
	for _, e := range tl.Entries(timeline.Filter{}) {
		if e.Worklog != nil && e.Worklog.Node.OrgID == "log-3" {
			sawLog3 = true
		}
	}
	if !sawLog3 {
		t.Fatal("unattributed worklog missing from global timeline")
	}
}

func TestCompletionEvents(t *testing.T) {
	_, tl := build(t, map[string]string{"/done.org": doneOrg})
	byTask := map[string][]timeline.CompletionEvent{}
	for _, ev := range tl.Completions {
		byTask[ev.TaskOrgID] = append(byTask[ev.TaskOrgID], ev)
	}
	twice := byTask["task-twice"]
	if len(twice) != 2 {
		t.Fatalf("task-twice events = %+v", twice)
	}
	if twice[0].Date.DateString() != "2026-12-10" || twice[0].Date.Hour != 10 || twice[1].Date.DateString() != "2026-12-20" || twice[1].Date.Hour != 16 {
		t.Fatalf("task-twice dates = %+v", twice)
	}
	if twice[0].Key == twice[1].Key || twice[0].Synthetic || twice[1].Synthetic {
		t.Fatalf("task-twice keys/synthetic wrong: %+v", twice)
	}

	fallback := byTask["task-fallback"]
	if len(fallback) != 1 || !fallback[0].Synthetic || fallback[0].Date.DateString() != "2026-12-20" || fallback[0].Date.Hour != 0 || fallback[0].Date.Minute != 0 {
		t.Fatalf("fallback events = %+v", fallback)
	}
	if len(byTask["task-cancelled"]) != 0 {
		t.Fatalf("cancelled should not synthesize: %+v", byTask["task-cancelled"])
	}
	history := byTask["task-history"]
	if len(history) != 1 || history[0].Synthetic || history[0].Date.DateString() != "2026-12-15" || history[0].Date.Hour != 11 {
		t.Fatalf("task-history events = %+v", history)
	}
	if len(byTask["task-noclosed"]) != 0 {
		t.Fatalf("noclosed events = %+v", byTask["task-noclosed"])
	}
	// Incomplete history (no DONE entries) still falls back to CLOSED 00:00.
	fb2 := byTask["task-fallback-incomplete"]
	if len(fb2) != 1 || !fb2[0].Synthetic || fb2[0].Date.DateString() != "2026-12-21" || fb2[0].Date.Hour != 0 {
		t.Fatalf("fallback-incomplete events = %+v", fb2)
	}
	if len(byTask["task-invalid-closed"]) != 0 {
		t.Fatalf("invalid closed should not synthesize: %+v", byTask["task-invalid-closed"])
	}
	if len(byTask["task-candidate"]) != 0 || len(byTask[""]) != 0 {
		t.Fatalf("candidate/non-task generated events: %+v", tl.Completions)
	}

	// Timeline merges completion events with worklogs and filters them.
	entries := tl.Entries(timeline.Filter{Date: "2026-12-20"})
	// fallback at 00:00, task-twice at 16:30
	if len(entries) != 2 || entries[0].Kind != "completion" || entries[1].Kind != "completion" {
		t.Fatalf("completion date entries = %+v", entries)
	}
}

func TestQueryEquivalenceIncrementalVsRebuild(t *testing.T) {
	ctx := context.Background()
	svc := index.NewService(index.NewMemoryStore())
	// Start with files in one order, then update/move/delete.
	if _, err := svc.Update(ctx, index.SourceInput{RealPath: "/logs.org", Content: []byte(logsOrg)}); err != nil {
		t.Fatal(err)
	}
	if _, err := svc.Update(ctx, index.SourceInput{RealPath: "/gtd.org", Content: []byte(gtdOrg)}); err != nil {
		t.Fatal(err)
	}
	if _, err := svc.Update(ctx, index.SourceInput{RealPath: "/done.org", Content: []byte(doneOrg)}); err != nil {
		t.Fatal(err)
	}
	// Re-index logs after removing log-6; parse failure then delete done? Keep simple update.
	modifiedLogs := logsOrg[:len(logsOrg)-len("** 无效归属\n:PROPERTIES:\n:ID: log-6\n:KIND: worklog\n:TARGET_ID: missing-id\n:CREATED: [2026-12-19 Sat 08:00]\n:END:\n无效目标\n")]
	if _, err := svc.Update(ctx, index.SourceInput{RealPath: "/logs.org", Content: []byte(modifiedLogs)}); err != nil {
		t.Fatal(err)
	}
	dsInc, _ := svc.Dataset(ctx)
	tixInc := task.Build(dsInc)
	tlInc := timeline.Build(dsInc, tixInc)

	rebuiltStore := index.NewService(index.NewMemoryStore())
	if _, err := rebuiltStore.Update(ctx, index.SourceInput{RealPath: "/gtd.org", Content: []byte(gtdOrg)}); err != nil {
		t.Fatal(err)
	}
	if _, err := rebuiltStore.Update(ctx, index.SourceInput{RealPath: "/logs.org", Content: []byte(modifiedLogs)}); err != nil {
		t.Fatal(err)
	}
	if _, err := rebuiltStore.Update(ctx, index.SourceInput{RealPath: "/done.org", Content: []byte(doneOrg)}); err != nil {
		t.Fatal(err)
	}
	dsReb, _ := rebuiltStore.Dataset(ctx)
	tixReb := task.Build(dsReb)
	tlReb := timeline.Build(dsReb, tixReb)

	if len(tixInc.Tasks) != len(tixReb.Tasks) || len(tixInc.Projects) != len(tixReb.Projects) {
		t.Fatalf("task counts differ: inc=%d/%d reb=%d/%d", len(tixInc.Tasks), len(tixInc.Projects), len(tixReb.Tasks), len(tixReb.Projects))
	}
	if len(tlInc.Completions) != len(tlReb.Completions) {
		t.Fatalf("completion counts differ: %d vs %d", len(tlInc.Completions), len(tlReb.Completions))
	}
	keysInc := map[string]bool{}
	for _, e := range tlInc.Completions {
		keysInc[e.Key] = true
	}
	for _, e := range tlReb.Completions {
		if !keysInc[e.Key] {
			t.Fatalf("rebuild event key not in incremental: %s", e.Key)
		}
	}
	if len(tlInc.Worklogs) != len(tlReb.Worklogs) {
		t.Fatalf("worklog counts differ: %d vs %d", len(tlInc.Worklogs), len(tlReb.Worklogs))
	}
	// Timeline results by date match.
	for _, date := range []string{"2026-12-20", "2026-12-21", "2026-12-22"} {
		a := tlInc.Entries(timeline.Filter{Date: date})
		b := tlReb.Entries(timeline.Filter{Date: date})
		if len(a) != len(b) {
			t.Fatalf("date %s: %d vs %d entries", date, len(a), len(b))
		}
	}
}

// Ensure model coverage type usage compiles in this package's test build.
var _ = model.CoverageComplete
