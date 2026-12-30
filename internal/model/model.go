// Package model defines shared index and query data types (D124, D126).
package model

// ByteRange is a half-open UTF-8 byte range [Start, End).
type ByteRange struct {
	Start int `json:"start"`
	End   int `json:"end"`
}

// Status is the coverage state of a source file in the index.
type Status string

const (
	StatusIndexed Status = "indexed"
	StatusStale   Status = "stale"
	StatusError   Status = "error"
)

// File is an indexed source file record.
type File struct {
	ID            int64  `json:"id"`
	AccessPath    string `json:"accessPath"`
	RealPath      string `json:"realPath"`
	ContentHash   string `json:"contentHash"`
	ParserVersion int    `json:"parserVersion"`
	IndexVersion  int64  `json:"indexVersion"`
	Status        Status `json:"status"`
	StaleReason   string `json:"staleReason,omitempty"`
}

// Property is a node property from a :PROPERTIES: drawer.
type Property struct {
	Key   string `json:"key"`
	Value string `json:"value"`
}

// Timestamp is a parsed Org timestamp.
type Timestamp struct {
	Raw        string `json:"raw"`
	Active     bool   `json:"active"`
	Year       int    `json:"year"`
	Month      int    `json:"month"`
	Day        int    `json:"day"`
	HasTime    bool   `json:"hasTime"`
	Hour       int    `json:"hour"`
	Minute     int    `json:"minute"`
	HasEndTime bool   `json:"hasEndTime"`
	EndHour    int    `json:"endHour"`
	EndMinute  int    `json:"endMinute"`
}

// Planning holds planning-line timestamps.
type Planning struct {
	Scheduled []Timestamp `json:"scheduled,omitempty"`
	Deadline  []Timestamp `json:"deadline,omitempty"`
	Closed    []Timestamp `json:"closed,omitempty"`
}

// LogEvent is a LOGBOOK state change or clock entry.
type LogEvent struct {
	Seq          int        `json:"seq"`
	Type         string     `json:"type"` // "state" or "clock"
	OccurrenceID string     `json:"occurrenceId,omitempty"`
	TargetState  string     `json:"targetState,omitempty"`
	FromState    string     `json:"fromState,omitempty"`
	Timestamp    Timestamp  `json:"timestamp"`
	EndTimestamp *Timestamp `json:"endTimestamp,omitempty"`
	Duration     string     `json:"duration,omitempty"`
	Raw          string     `json:"raw"`
	Range        ByteRange  `json:"range"`
}

// Node is an indexed Org heading.
type Node struct {
	ID              int64      `json:"id"`
	FileID          int64      `json:"fileId"`
	Seq             int        `json:"seq"`
	ParentSeq       int        `json:"parentSeq"`
	ChildSeqs       []int      `json:"childSeqs"`
	Level           int        `json:"level"`
	Title           string     `json:"title"`
	TodoKeyword     string     `json:"todoKeyword"`
	TodoRange       ByteRange  `json:"todoRange"`
	Priority        string     `json:"priority"`
	Kind            string     `json:"kind"`
	OrgID           string     `json:"orgId"`
	Tags            []string   `json:"tags"`
	Properties      []Property `json:"properties"`
	Planning        Planning   `json:"planning"`
	LogEvents       []LogEvent `json:"logEvents"`
	HeadingRange    ByteRange  `json:"headingRange"`
	SubtreeRange    ByteRange  `json:"subtreeRange"`
	DirectBodyRange ByteRange  `json:"directBodyRange"`
}

// PropertyValue returns the value of a property (case-insensitive key).
func (n Node) PropertyValue(key string) (string, bool) {
	for _, p := range n.Properties {
		if equalFold(p.Key, key) {
			return p.Value, true
		}
	}
	return "", false
}

func equalFold(a, b string) bool {
	if len(a) != len(b) {
		return false
	}
	for i := 0; i < len(a); i++ {
		ca, cb := a[i], b[i]
		if 'a' <= ca && ca <= 'z' {
			ca -= 'a' - 'A'
		}
		if 'a' <= cb && cb <= 'z' {
			cb -= 'a' - 'A'
		}
		if ca != cb {
			return false
		}
	}
	return true
}

// Link is an indexed bracket link.
type Link struct {
	ID           int64     `json:"id"`
	FileID       int64     `json:"fileId"`
	NodeSeq      int       `json:"nodeSeq"`
	Raw          string    `json:"raw"`
	Target       string    `json:"target"`
	Description  string    `json:"description"`
	Protocol     string    `json:"protocol"`
	Path         string    `json:"path"`
	TargetSource string    `json:"targetSource"`
	TargetID     string    `json:"targetId"`
	Range        ByteRange `json:"range"`
}

// Record is an indexed independent business raw record (D80, D129).
type Record struct {
	Domain      string `json:"domain"`
	ID          string `json:"id"`
	Version     int64  `json:"version"`
	ContentHash string `json:"contentHash"`
	Data        []byte `json:"data"`
}

// Dataset is a consistent snapshot of the whole index.
type Dataset struct {
	Files   []File   `json:"files"`
	Nodes   []Node   `json:"nodes"`
	Links   []Link   `json:"links"`
	Records []Record `json:"records"`
}

// FileByID finds a file record by internal ID.
func (d *Dataset) FileByID(id int64) (File, bool) {
	for _, f := range d.Files {
		if f.ID == id {
			return f, true
		}
	}
	return File{}, false
}

// FileByRealPath finds a file record by real path.
func (d *Dataset) FileByRealPath(path string) (File, bool) {
	for _, f := range d.Files {
		if f.RealPath == path {
			return f, true
		}
	}
	return File{}, false
}

// FileNodes returns nodes belonging to fileID in document order.
func (d *Dataset) FileNodes(fileID int64) []Node {
	var out []Node
	for _, n := range d.Nodes {
		if n.FileID == fileID {
			out = append(out, n)
		}
	}
	return out
}

// CoverageState summarizes index freshness for a query scope.
type CoverageState string

const (
	CoverageComplete   CoverageState = "complete"
	CoveragePartial    CoverageState = "partial"
	CoverageRebuilding CoverageState = "rebuilding"
	CoverageNotReady   CoverageState = "not_ready"
)

// SourceIssue describes one incomplete source.
type SourceIssue struct {
	RealPath string `json:"realPath,omitempty"`
	Kind     string `json:"kind,omitempty"` // "org" or "record"
	Domain   string `json:"domain,omitempty"`
	RecordID string `json:"recordId,omitempty"`
	Status   Status `json:"status"`
	Reason   string `json:"reason,omitempty"`
}

// Coverage is returned with query results (D78, D82, D85).
type Coverage struct {
	State             CoverageState `json:"state"`
	IncompleteSources []SourceIssue `json:"incompleteSources,omitempty"`
	Rebuilding        bool          `json:"rebuilding,omitempty"`
}
