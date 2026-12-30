package journal

import (
	"context"
	"testing"

	"memo/internal/index"
)

const journalFixture = `* 晚间随记 :life:
:PROPERTIES:
:ID: j-1
:KIND: journal
:CREATED: [2026-12-21 Mon 21:00]
:END:
晚饭后散步
* 工作日志不应出现
:PROPERTIES:
:ID: w-1
:KIND: worklog
:CREATED: [2026-12-21 Mon 21:00]
:END:
日志正文
* 早晨随记 :life:
:PROPERTIES:
:ID: j-2
:KIND: journal
:CREATED: <2026-12-20 Sun 08:30>
:END:
早晨
* 补写日记 :life:
:PROPERTIES:
:ID: j-4
:KIND: journal
:DATE: <2026-12-22 Tue>
:CREATED: [2026-12-30 Wed 10:00]
:END:
补写正文
* 无日期随记
:PROPERTIES:
:ID: j-3
:KIND: journal
:END:
无日期
`

func buildJournalDS(t *testing.T) *index.Service {
	t.Helper()
	svc := index.NewService(index.NewMemoryStore())
	_, err := svc.Update(context.Background(), index.SourceInput{RealPath: "/j.org", Content: []byte(journalFixture)})
	if err != nil {
		t.Fatal(err)
	}
	return svc
}

func TestJournalQueryAndFilters(t *testing.T) {
	svc := buildJournalDS(t)
	ds, _ := svc.Dataset(context.Background())
	all := Query(ds, Params{})
	if len(all) != 4 {
		t.Fatalf("all journals = %+v", all)
	}
	// Sorted by date/time; DATE takes precedence over CREATED; unknown date last.
	if all[0].Node.OrgID != "j-2" || all[0].Date.DateString() != "2026-12-20" ||
		all[1].Node.OrgID != "j-1" || all[1].Date.DateString() != "2026-12-21" ||
		all[2].Node.OrgID != "j-4" || all[2].Date.DateString() != "2026-12-22" || all[2].Date.Source != "date" ||
		all[3].Node.OrgID != "j-3" || all[3].Date.HasDate {
		t.Fatalf("sorted journals = %+v", all)
	}
	if got := Query(ds, Params{Date: "2026-12-20"}); len(got) != 1 || got[0].Node.OrgID != "j-2" {
		t.Fatalf("date filter = %+v", got)
	}
	if got := Query(ds, Params{From: "2026-12-21", To: "2026-12-21"}); len(got) != 1 || got[0].Node.OrgID != "j-1" {
		t.Fatalf("range filter = %+v", got)
	}
	if got := Query(ds, Params{Date: "2026-12-22"}); len(got) != 1 || got[0].Node.OrgID != "j-4" {
		t.Fatalf("date property filter = %+v", got)
	}
	if got := Query(ds, Params{Tag: "life"}); len(got) != 3 {
		t.Fatalf("tag filter = %+v", got)
	}
	if got := Query(ds, Params{Tag: "none"}); len(got) != 0 {
		t.Fatalf("missing tag = %+v", got)
	}
	if got := Query(nil, Params{}); got == nil || len(got) != 0 {
		t.Fatalf("nil dataset = %+v", got)
	}
}
