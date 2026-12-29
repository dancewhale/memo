package task_test

import (
	"context"
	"testing"

	"memo/internal/domain/task"
	"memo/internal/index"
	"memo/internal/model"
)

const gtdOrg = `* 项目一
:PROPERTIES:
:ID: proj-1
:KIND: project
:END:
** PROJ 子项目 :sub:
:PROPERTIES:
:ID: proj-2
:KIND: project
:END:
*** TODO 子项目任务
:PROPERTIES:
:ID: task-3
:KIND: task
:END:
** DOING 搜索服务
:PROPERTIES:
:ID: task-1
:KIND: task
:END:
*** 普通分组
:PROPERTIES:
:ID: group-1
:END:
**** TODO 双字切分
:PROPERTIES:
:ID: task-2
:KIND: task
:END:
** TODO 普通待办候选
:PROPERTIES:
:ID: cand-1
:END:
** PROJ 项目候选
:PROPERTIES:
:ID: cand-proj
:END:
** PROJ 冲突任务
:PROPERTIES:
:ID: conflict-1
:KIND: task
:END:
** DOING 冲突项目
:PROPERTIES:
:ID: conflict-2
:KIND: project
:END:
`

const violationsOrg = `* DOING 上级任务
:PROPERTIES:
:ID: vtask
:KIND: task
:END:
** 普通分组
*** PROJ 违规项目
:PROPERTIES:
:ID: vproj
:KIND: project
:END:
`

func buildDataset(t *testing.T, files map[string]string) *model.Dataset {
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
	return ds
}

func findTask(ix *task.Index, id string) task.TaskEntry {
	for _, e := range ix.Tasks {
		if e.Node.OrgID == id {
			return e
		}
	}
	return task.TaskEntry{}
}

func TestTaskHierarchyAndCandidates(t *testing.T) {
	ds := buildDataset(t, map[string]string{"/gtd.org": gtdOrg})
	ix := task.Build(ds)

	if len(ix.TaskCandidates) != 1 || ix.TaskCandidates[0].Node.OrgID != "cand-1" {
		t.Fatalf("task candidates = %+v", ix.TaskCandidates)
	}
	if len(ix.ProjectCandidates) != 1 || ix.ProjectCandidates[0].Node.OrgID != "cand-proj" {
		t.Fatalf("project candidates = %+v", ix.ProjectCandidates)
	}
	// Formal tasks: task-3, task-1, task-2, conflict-1.
	if len(ix.Tasks) != 4 {
		for _, task := range ix.Tasks {
			t.Logf("task: %s %+v", task.Node.OrgID, task.Node.Title)
		}
		t.Fatalf("formal tasks = %d", len(ix.Tasks))
	}
	// Formal projects: proj-1, proj-2, conflict-2.
	if len(ix.Projects) != 3 {
		t.Fatalf("formal projects = %d", len(ix.Projects))
	}

	t1 := findTask(ix, "task-1")
	if t1.ParentTask != nil || t1.Project == nil || t1.Project.OrgID != "proj-1" {
		t.Fatalf("task-1 hierarchy = %+v", t1)
	}
	t2 := findTask(ix, "task-2")
	if t2.ParentTask == nil || t2.ParentTask.OrgID != "task-1" || t2.Project == nil || t2.Project.OrgID != "proj-1" {
		t.Fatalf("task-2 hierarchy = %+v", t2)
	}
	t3 := findTask(ix, "task-3")
	if t3.ParentTask != nil || t3.Project == nil || t3.Project.OrgID != "proj-2" {
		t.Fatalf("task-3 hierarchy = %+v", t3)
	}

	// Project tree: proj-1 contains subproject proj-2 and task-1 with child task-2.
	if len(ix.ProjectTrees) < 1 {
		t.Fatalf("project trees = %+v", ix.ProjectTrees)
	}
	var proj1, proj2 *task.ProjectTree
	for i := range ix.ProjectTrees {
		pt := &ix.ProjectTrees[i]
		switch pt.Project.Node.OrgID {
		case "proj-1":
			proj1 = pt
		case "proj-2":
			proj2 = pt
		}
		for j := range pt.Subprojects {
			if pt.Subprojects[j].Project.Node.OrgID == "proj-2" {
				proj2 = &pt.Subprojects[j]
			}
		}
	}
	if proj1 == nil {
		t.Fatalf("proj-1 root missing: %+v", ix.ProjectTrees)
	}
	var task1 *task.TaskTree
	for i := range proj1.Tasks {
		if proj1.Tasks[i].Task.Node.OrgID == "task-1" {
			task1 = &proj1.Tasks[i]
		}
	}
	if task1 == nil || len(task1.Children) != 1 || task1.Children[0].Task.Node.OrgID != "task-2" {
		t.Fatalf("task-1 subtree = %+v", task1)
	}
	if proj2 == nil || len(proj2.Tasks) != 1 || proj2.Tasks[0].Task.Node.OrgID != "task-3" {
		t.Fatalf("proj-2 subtree = %+v", proj2)
	}

	// kind-state conflicts are reported without changing type.
	codes := map[string]bool{}
	for _, d := range ix.Diagnostics {
		codes[d.Code] = true
	}
	if !codes["kind-state-conflict"] {
		t.Fatalf("missing kind-state-conflict diagnostic: %+v", ix.Diagnostics)
	}
	if len(ix.Diagnostics) != 2 {
		t.Fatalf("expected 2 conflict diagnostics, got %+v", ix.Diagnostics)
	}
	// conflict-1 remains a formal task; conflict-2 remains a formal project.
	if findTask(ix, "conflict-1").Node.OrgID != "conflict-1" {
		t.Fatal("conflict-1 should stay a formal task")
	}
	foundProject := false
	for _, p := range ix.Projects {
		if p.Node.OrgID == "conflict-2" {
			foundProject = true
		}
	}
	if !foundProject {
		t.Fatal("conflict-2 should stay a formal project")
	}
}

func TestProjectUnderTaskDiagnostic(t *testing.T) {
	ds := buildDataset(t, map[string]string{"/gtd.org": gtdOrg, "/violations.org": violationsOrg})
	ix := task.Build(ds)
	var violation *task.Diagnostic
	for i := range ix.Diagnostics {
		if ix.Diagnostics[i].Code == "project-under-task" {
			violation = &ix.Diagnostics[i]
		}
	}
	if violation == nil {
		t.Fatalf("missing project-under-task diagnostic: %+v", ix.Diagnostics)
	}
	if violation.RealPath != "/violations.org" || violation.OrgID != "vproj" || violation.Related == nil || violation.Related.OrgID != "vtask" {
		t.Fatalf("violation = %+v", violation)
	}
}
