package task_test

import (
	"testing"

	"memo/internal/domain/task"
)

func TestArchivedNodesExcludedFromActiveTaskViews(t *testing.T) {
	org := `* PROJ 已归档项目 :ARCHIVE:
:PROPERTIES:
:ID: arch-proj
:KIND: project
:END:
** TODO 归档子任务
:PROPERTIES:
:ID: arch-task
:KIND: task
:END:
* PROJ 活动项目
:PROPERTIES:
:ID: active-proj
:KIND: project
:END:
** TODO 活动任务
:PROPERTIES:
:ID: active-task
:KIND: task
:END:
** TODO 归档候选 :ARCHIVE:
`
	ds := buildDataset(t, map[string]string{"/gtd.org": org})
	ix := task.Build(ds)
	if len(ix.Projects) != 1 || ix.Projects[0].Node.OrgID != "active-proj" {
		t.Fatalf("projects = %+v", ix.Projects)
	}
	if len(ix.Tasks) != 1 || ix.Tasks[0].Node.OrgID != "active-task" {
		t.Fatalf("tasks = %+v", ix.Tasks)
	}
	if len(ix.TaskCandidates) != 0 || len(ix.ProjectCandidates) != 0 {
		t.Fatalf("candidates not filtered: tasks=%+v projects=%+v", ix.TaskCandidates, ix.ProjectCandidates)
	}
	// Dataset still contains archived nodes for history/search/record queries.
	if len(ds.Nodes) != 5 {
		t.Fatalf("dataset nodes = %d", len(ds.Nodes))
	}
}
