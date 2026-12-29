// Package app implements S4 write-safety orchestration (D128, D87–D103, D47):
// single-target Saved→Live retry/confirmation and batch grouping, partial
// success, atomic per-document apply and reporting.
package app

import (
	"context"
	"encoding/json"
	"errors"
	"time"

	"memo/internal/document"
	"memo/internal/domain/op"
	"memo/internal/org"
)

// ReadMode selects Saved or Live document semantics (D40).
type ReadMode string

const (
	ReadModeSaved ReadMode = "saved"
	ReadModeLive  ReadMode = "live"
)

// Result categories and stable reason/persistence codes (D128).
const (
	CategoryApplied           = "applied"
	CategoryNeedsConfirmation = "needs-confirmation"
	CategorySkipped           = "skipped"
	CategoryRejected          = "rejected"
	CategoryFailed            = "failed"

	PersistencePersisted  = "persisted"
	PersistenceBufferOnly = "buffer-only"
	PersistenceSaveFailed = "save-failed"

	ReasonRelatedChange        = "related-change"
	ReasonOriginalUnavailable  = "original-unavailable"
	ReasonDuplicate            = "duplicate"
	ReasonTargetMissing        = "target-missing"
	ReasonAmbiguousTarget      = "ambiguous-target"
	ReasonAlreadyDone          = "already-done"
	ReasonPreconditionMismatch = "precondition-mismatch"
	ReasonVersionConflict      = "version-conflict"
	ReasonSessionChanged       = "session-changed"
	ReasonSyncNotReady         = "sync-not-ready"
	ReasonOpenStateUnknown     = "open-state-unknown"
	ReasonPathError            = "path-error"
	ReasonMultiSession         = "multi-session-ambiguous"
	ReasonCancelled            = "cancelled"
	ReasonWriteFailed          = "write-failed"
	ReasonApplyFailed          = "apply-failed"
)

// Bind binds a target modification request (D88, D94, D128).
type Bind struct {
	Operation     string               `json:"operation"`
	Target        op.Target            `json:"target"`
	RealPath      string               `json:"realPath"`
	AccessPath    string               `json:"accessPath,omitempty"`
	ReadMode      ReadMode             `json:"readMode"`
	SavedHash     string               `json:"savedHash,omitempty"`
	Session       *document.SessionRef `json:"session,omitempty"`
	Params        json.RawMessage      `json:"params,omitempty"`
	Preconditions json.RawMessage      `json:"preconditions,omitempty"`
	// Confirm marks a new request issued after user confirmation (D94).
	Confirm   bool   `json:"confirm,omitempty"`
	BasisHash string `json:"basisHash,omitempty"`
}

func (b Bind) request() op.Request {
	return op.Request{Target: b.Target, Params: b.Params, Preconditions: b.Preconditions}
}

// ReadBasis describes the document version an operation was based on.
type ReadBasis struct {
	RealPath string               `json:"realPath"`
	ReadMode ReadMode             `json:"readMode"`
	Version  int                  `json:"version,omitempty"`
	Hash     string               `json:"hash,omitempty"`
	Session  *document.SessionRef `json:"session,omitempty"`
}

// Confirmation is the structured confirmation payload (D95, D128).
type Confirmation struct {
	Operation      string      `json:"operation"`
	Target         op.Target   `json:"target"`
	Reason         string      `json:"reason"`
	Comparable     bool        `json:"comparable"`
	Changes        []op.Change `json:"changes,omitempty"`
	CurrentBasis   ReadBasis   `json:"currentBasis"`
	CurrentContent string      `json:"currentContent,omitempty"`
}

// Result is the per-target result (D128).
type Result struct {
	Operation    string        `json:"operation"`
	Target       op.Target     `json:"target"`
	Category     string        `json:"category"`
	Reason       string        `json:"reason,omitempty"`
	Persistence  string        `json:"persistence,omitempty"`
	Confirmation *Confirmation `json:"confirmation,omitempty"`
	ReadBasis    *ReadBasis    `json:"readBasis,omitempty"`
}

// Options configures orchestration timing.
type Options struct {
	WaitTimeout time.Duration
}

// App orchestrates operations over the document service.
type App struct {
	docs *document.Service
	ops  map[string]op.Operation
	wait time.Duration
}

// New creates an App. WaitTimeout defaults to 2s per D121.
func New(docs *document.Service, opts Options) *App {
	wait := opts.WaitTimeout
	if wait <= 0 {
		wait = 2 * time.Second
	}
	return &App{docs: docs, ops: make(map[string]op.Operation), wait: wait}
}

// Register registers an operation implementation.
func (a *App) Register(operation op.Operation) {
	a.ops[operation.ID()] = operation
}

func (a *App) operation(id string) (op.Operation, bool) {
	o, ok := a.ops[id]
	return o, ok
}

// Modify performs a single-target modification (D87–D96).
func (a *App) Modify(ctx context.Context, bind Bind) Result {
	res := Result{Operation: bind.Operation, Target: bind.Target}
	if ctx == nil {
		ctx = context.Background()
	}
	if bind.ReadMode == "" {
		bind.ReadMode = ReadModeSaved
	}
	operation, ok := a.operation(bind.Operation)
	if !ok {
		res.Category = CategoryRejected
		res.Reason = ReasonPreconditionMismatch
		return res
	}
	switch bind.ReadMode {
	case ReadModeLive:
		if bind.Session == nil {
			res.Category = CategoryRejected
			res.Reason = ReasonSessionChanged
			return res
		}
		return a.modifyLive(ctx, operation, bind, *bind.Session)
	case ReadModeSaved:
		if bind.SavedHash == "" {
			res.Category = CategoryRejected
			res.Reason = ReasonVersionConflict
			return res
		}
		return a.modifySaved(ctx, operation, bind)
	default:
		res.Category = CategoryRejected
		res.Reason = ReasonPreconditionMismatch
		return res
	}
}

func (a *App) modifySaved(ctx context.Context, operation op.Operation, bind Bind) Result {
	token, open, err := a.docs.ActiveSession(bind.RealPath)
	if errors.Is(err, document.ErrMultiSessionAmbiguous) {
		return rejected(bind, ReasonMultiSession, nil)
	}
	if err != nil {
		return rejected(bind, ReasonPathError, nil)
	}
	if open {
		snap, err := a.docs.Current(token)
		if err != nil {
			return rejected(bind, ReasonSessionChanged, nil)
		}
		if snap.Hash() == bind.SavedHash {
			// Same content as saved; still apply through the open session.
			ref := document.SessionRef{Token: token, Version: snap.Version()}
			return a.modifyLiveSnapshot(ctx, operation, bind, snap, ref)
		}
		return a.savedToLive(ctx, operation, bind, token, snap)
	}

	// Confirmed-closed file: ordinary Saved path with independent write.
	content, hash, err := a.docs.ReadSaved(ctx, bind.RealPath)
	if err != nil {
		if errors.Is(err, document.ErrFileNotFound) {
			return rejected(bind, ReasonPathError, nil)
		}
		return rejected(bind, ReasonPathError, nil)
	}
	basis := savedBasis(bind.RealPath, hash)
	if hash != bind.SavedHash {
		return rejected(bind, ReasonVersionConflict, basis)
	}
	doc, err := org.Parse(bind.RealPath, content)
	if err != nil {
		return rejected(bind, ReasonPathError, basis)
	}
	req := bind.request()
	if chk := operation.Check(doc, req); chk.Status != op.CheckOK {
		return mapCheck(bind, chk, basis)
	}
	plan, err := operation.Plan(doc, req)
	if err != nil {
		return failed(bind, ReasonWriteFailed, basis)
	}
	res, err := a.docs.ApplyUnopened(ctx, bind.AccessPath, bind.RealPath, bind.SavedHash, plan.Edits)
	if err != nil {
		return mapApplyError(bind, err, basis)
	}
	return applied(bind, res.Persistence, basis)
}

// savedToLive implements D89–D92: a Saved request whose target has unsaved
// Live edits. Only one automatic Live retry is performed.
func (a *App) savedToLive(ctx context.Context, operation op.Operation, bind Bind, token document.SessionToken, snap *document.Snapshot) Result {
	basis := liveBasis(bind.RealPath, snap)
	curDoc, err := snap.Parse()
	if err != nil {
		return rejected(bind, ReasonSyncNotReady, basis)
	}
	req := bind.request()
	if chk := operation.Check(curDoc, req); chk.Status != op.CheckOK && terminalCheck(chk) {
		return mapCheck(bind, chk, basis)
	}
	origContent, ok := a.docs.OriginalContent(bind.RealPath, bind.SavedHash)
	if !ok {
		return confirmation(bind, ReasonOriginalUnavailable, false, nil, basis, targetContent(curDoc, bind.Target))
	}
	origDoc, err := org.Parse(bind.RealPath, origContent)
	if err != nil {
		return confirmation(bind, ReasonOriginalUnavailable, false, nil, basis, targetContent(curDoc, bind.Target))
	}
	comp := operation.Compare(origDoc, curDoc, req)
	if !comp.Comparable {
		return confirmation(bind, ReasonOriginalUnavailable, false, nil, basis, targetContent(curDoc, bind.Target))
	}
	if len(comp.Changes) > 0 {
		return confirmation(bind, ReasonRelatedChange, true, comp.Changes, basis, "")
	}
	// One automatic Live retry with full validation.
	ref := document.SessionRef{Token: token, Version: snap.Version()}
	return a.modifyLiveSnapshot(ctx, operation, bind, snap, ref)
}

func (a *App) modifyLive(ctx context.Context, operation op.Operation, bind Bind, ref document.SessionRef) Result {
	snap, err := a.docs.Wait(ctx, ref, a.wait)
	if err == nil {
		return a.modifyLiveSnapshot(ctx, operation, bind, snap, ref)
	}
	switch {
	case errors.Is(err, document.ErrSessionChanged):
		return rejected(bind, ReasonSessionChanged, nil)
	case errors.Is(err, document.ErrVersionAhead):
		if bind.Confirm && bind.BasisHash != "" {
			return a.handleConfirmedAhead(ctx, operation, bind, ref.Token)
		}
		return rejected(bind, ReasonVersionConflict, nil)
	case errors.Is(err, document.ErrSyncTimeout):
		return rejected(bind, ReasonSyncNotReady, nil)
	case errors.Is(err, context.Canceled), errors.Is(err, context.DeadlineExceeded):
		return rejected(bind, ReasonCancelled, nil)
	default:
		return rejected(bind, ReasonSyncNotReady, nil)
	}
}

// handleConfirmedAhead implements D94 when the confirmed request's shown
// version is behind the current document version in the same session.
func (a *App) handleConfirmedAhead(ctx context.Context, operation op.Operation, bind Bind, token document.SessionToken) Result {
	snap, err := a.docs.Current(token)
	if err != nil {
		return rejected(bind, ReasonSessionChanged, nil)
	}
	basis := liveBasis(bind.RealPath, snap)
	curDoc, err := snap.Parse()
	if err != nil {
		return rejected(bind, ReasonSyncNotReady, basis)
	}
	req := bind.request()
	if chk := operation.Check(curDoc, req); chk.Status != op.CheckOK && terminalCheck(chk) {
		return mapCheck(bind, chk, basis)
	}
	if snap.Hash() == bind.BasisHash {
		ref := document.SessionRef{Token: token, Version: snap.Version()}
		return a.modifyLiveSnapshot(ctx, operation, bind, snap, ref)
	}
	origContent, ok := a.docs.OriginalContent(bind.RealPath, bind.BasisHash)
	if !ok {
		return confirmation(bind, ReasonOriginalUnavailable, false, nil, basis, targetContent(curDoc, bind.Target))
	}
	origDoc, err := org.Parse(bind.RealPath, origContent)
	if err != nil {
		return confirmation(bind, ReasonOriginalUnavailable, false, nil, basis, targetContent(curDoc, bind.Target))
	}
	comp := operation.Compare(origDoc, curDoc, req)
	if !comp.Comparable {
		return confirmation(bind, ReasonOriginalUnavailable, false, nil, basis, targetContent(curDoc, bind.Target))
	}
	if len(comp.Changes) > 0 {
		return confirmation(bind, ReasonRelatedChange, true, comp.Changes, basis, "")
	}
	// At most one automatic retry inside this call.
	ref := document.SessionRef{Token: token, Version: snap.Version()}
	return a.modifyLiveSnapshot(ctx, operation, bind, snap, ref)
}

func (a *App) modifyLiveSnapshot(ctx context.Context, operation op.Operation, bind Bind, snap *document.Snapshot, ref document.SessionRef) Result {
	basis := liveBasis(bind.RealPath, snap)
	doc, err := snap.Parse()
	if err != nil {
		return rejected(bind, ReasonSyncNotReady, basis)
	}
	req := bind.request()
	if chk := operation.Check(doc, req); chk.Status != op.CheckOK {
		return mapCheck(bind, chk, basis)
	}
	plan, err := operation.Plan(doc, req)
	if err != nil {
		return failed(bind, ReasonApplyFailed, basis)
	}
	res, err := a.docs.ApplyToSession(ctx, ref, plan.Edits)
	if err != nil {
		return mapApplyError(bind, err, basis)
	}
	if !res.Applied {
		switch res.FailureReason {
		case "stale-session":
			return rejected(bind, ReasonSessionChanged, basis)
		case "version-mismatch":
			return rejected(bind, ReasonVersionConflict, basis)
		case "not-open":
			return rejected(bind, ReasonOpenStateUnknown, basis)
		default:
			return failed(bind, ReasonApplyFailed, basis)
		}
	}
	return applied(bind, res.Persistence, basis)
}

func savedBasis(realPath, hash string) *ReadBasis {
	return &ReadBasis{RealPath: realPath, ReadMode: ReadModeSaved, Hash: hash}
}

func liveBasis(realPath string, snap *document.Snapshot) *ReadBasis {
	sr := document.SessionRef{Token: snap.Token(), Version: snap.Version()}
	return &ReadBasis{
		RealPath: realPath,
		ReadMode: ReadModeLive,
		Version:  snap.Version(),
		Hash:     snap.Hash(),
		Session:  &sr,
	}
}

func rejected(bind Bind, reason string, basis *ReadBasis) Result {
	return Result{
		Operation: bind.Operation, Target: bind.Target,
		Category: CategoryRejected, Reason: reason, ReadBasis: basis,
	}
}

func failed(bind Bind, reason string, basis *ReadBasis) Result {
	return Result{
		Operation: bind.Operation, Target: bind.Target,
		Category: CategoryFailed, Reason: reason, ReadBasis: basis,
	}
}

func applied(bind Bind, persistence string, basis *ReadBasis) Result {
	if persistence == "" {
		persistence = PersistencePersisted
	}
	return Result{
		Operation: bind.Operation, Target: bind.Target,
		Category: CategoryApplied, Persistence: persistence, ReadBasis: basis,
	}
}

func confirmation(bind Bind, reason string, comparable bool, changes []op.Change, basis *ReadBasis, currentContent string) Result {
	conf := &Confirmation{
		Operation:      bind.Operation,
		Target:         bind.Target,
		Reason:         reason,
		Comparable:     comparable,
		Changes:        changes,
		CurrentBasis:   *basis,
		CurrentContent: currentContent,
	}
	return Result{
		Operation: bind.Operation, Target: bind.Target,
		Category: CategoryNeedsConfirmation, Reason: reason,
		Confirmation: conf, ReadBasis: basis,
	}
}

// terminalCheck reports Check statuses that should stop a Saved→Live compare
// immediately instead of turning into a confirmation (D89, D94, D95).
func terminalCheck(chk op.CheckResult) bool {
	switch chk.Status {
	case op.CheckTargetMissing, op.CheckAmbiguousTarget, op.CheckAlreadyDone, op.CheckDuplicate:
		return true
	}
	return false
}

func mapCheck(bind Bind, chk op.CheckResult, basis *ReadBasis) Result {
	switch chk.Status {
	case op.CheckAlreadyDone:
		return rejected(bind, ReasonAlreadyDone, basis)
	case op.CheckDuplicate:
		return Result{
			Operation: bind.Operation, Target: bind.Target,
			Category: CategorySkipped, Reason: ReasonDuplicate, ReadBasis: basis,
		}
	case op.CheckTargetMissing:
		return rejected(bind, ReasonTargetMissing, basis)
	case op.CheckAmbiguousTarget:
		return rejected(bind, ReasonAmbiguousTarget, basis)
	case op.CheckPreconditionMismatch:
		return rejected(bind, ReasonPreconditionMismatch, basis)
	default:
		return rejected(bind, ReasonPreconditionMismatch, basis)
	}
}

func mapApplyError(bind Bind, err error, basis *ReadBasis) Result {
	switch {
	case errors.Is(err, document.ErrVersionConflict):
		return rejected(bind, ReasonVersionConflict, basis)
	case errors.Is(err, document.ErrSessionChanged):
		return rejected(bind, ReasonSessionChanged, basis)
	case errors.Is(err, document.ErrRestorePending), errors.Is(err, document.ErrApplyInFlight):
		return rejected(bind, ReasonVersionConflict, basis)
	case errors.Is(err, document.ErrMultiSessionAmbiguous):
		return rejected(bind, ReasonMultiSession, basis)
	case errors.Is(err, document.ErrOpenDocument):
		return rejected(bind, ReasonOpenStateUnknown, basis)
	case errors.Is(err, document.ErrFileNotFound), errors.Is(err, document.ErrPathError):
		return rejected(bind, ReasonPathError, basis)
	case errors.Is(err, context.Canceled), errors.Is(err, context.DeadlineExceeded):
		return rejected(bind, ReasonCancelled, basis)
	case errors.Is(err, document.ErrInvalidEdit), errors.Is(err, document.ErrInvalidText), errors.Is(err, document.ErrNoEditor):
		return failed(bind, ReasonApplyFailed, basis)
	default:
		return failed(bind, ReasonWriteFailed, basis)
	}
}

func targetContent(doc *org.Document, target op.Target) string {
	node, st := op.FindUniqueNode(doc, target.OrgID)
	if st != op.CheckOK || doc == nil {
		return ""
	}
	// Subtree content includes the heading (with current state) and body so
	// the confirmation UI has the current context the operation depends on.
	r := node.SubtreeRange
	if r.Start < 0 || r.End > len(doc.Content) || r.Start > r.End {
		return ""
	}
	return string(doc.Content[r.Start:r.End])
}

// DiffResult is the on-demand version difference payload (D96, prototype).
type DiffResult struct {
	OriginalAvailable bool   `json:"originalAvailable"`
	ConfirmAvailable  bool   `json:"confirmAvailable"`
	CurrentChanged    bool   `json:"currentChanged"`
	CurrentHash       string `json:"currentHash,omitempty"`
	Reason            string `json:"reason,omitempty"`
	Diff              string `json:"diff,omitempty"`
	ConfirmContent    string `json:"confirmContent,omitempty"`
}

// VersionDiff computes the difference between specified original and confirm
// hashes on demand; it never substitutes another version (D96).
func (a *App) VersionDiff(realPath, origHash, confirmHash string) DiffResult {
	var out DiffResult
	orig, okOrig := a.docs.OriginalContent(realPath, origHash)
	out.OriginalAvailable = okOrig
	confirm, okConfirm := a.docs.OriginalContent(realPath, confirmHash)
	out.ConfirmAvailable = okConfirm
	// Determine current hash from an active session if present else disk.
	if token, open, err := a.docs.ActiveSession(realPath); err == nil && open {
		if snap, err := a.docs.Current(token); err == nil {
			out.CurrentHash = snap.Hash()
		}
	} else if _, hash, err := a.docs.ReadSaved(context.Background(), realPath); err == nil {
		out.CurrentHash = hash
	}
	out.CurrentChanged = out.CurrentHash != "" && out.CurrentHash != confirmHash
	if okConfirm {
		out.ConfirmContent = string(confirm)
	}
	if !okConfirm {
		out.Reason = "confirm-unavailable"
		return out
	}
	if !okOrig {
		out.Reason = "original-unavailable"
		return out
	}
	out.Diff = simpleLineDiff(string(orig), string(confirm))
	return out
}

func simpleLineDiff(a, b string) string {
	// Prototype diff: show both versions with -/+ prefixes for differing lines.
	al := splitLines(a)
	bl := splitLines(b)
	var out []string
	max := len(al)
	if len(bl) > max {
		max = len(bl)
	}
	for i := 0; i < max; i++ {
		var la, lb string
		if i < len(al) {
			la = al[i]
		}
		if i < len(bl) {
			lb = bl[i]
		}
		if la == lb {
			out = append(out, " "+la+"\n")
		} else {
			if i < len(al) {
				out = append(out, "-"+la+"\n")
			}
			if i < len(bl) {
				out = append(out, "+"+lb+"\n")
			}
		}
	}
	res := ""
	for _, s := range out {
		res += s
	}
	return res
}

func splitLines(s string) []string {
	var lines []string
	start := 0
	for i := 0; i < len(s); i++ {
		if s[i] == '\n' {
			lines = append(lines, s[start:i])
			start = i + 1
		}
	}
	if start <= len(s) {
		lines = append(lines, s[start:])
	}
	return lines
}
