package app

import (
	"context"
	"errors"
	"sort"

	"memo/internal/document"
	"memo/internal/domain/op"
	"memo/internal/org"
)

// BatchRequest is a fixed set of target items (D97).
type BatchRequest struct {
	Items []Bind `json:"items"`
}

// DocumentReport summarizes one document group (D98, D99, D47).
type DocumentReport struct {
	RealPath     string `json:"realPath"`
	Status       string `json:"status"` // persisted/buffer-only/save-failed/failed/rejected/not-modified
	Reason       string `json:"reason,omitempty"`
	AppliedItems int    `json:"appliedItems"`
}

// BatchResult contains per-item results and per-document reports.
type BatchResult struct {
	Items     []Result         `json:"items"`
	Documents []DocumentReport `json:"documents"`
}

type batchCandidate struct {
	index     int
	bind      Bind
	operation op.Operation
	req       op.Request
	edits     []document.Edit
}

type taggedEdit struct {
	item int
	edit document.Edit
}

// ModifyBatch executes a fixed target set: per-item validation, grouping by
// document, one merged apply per document, partial success across independent
// items/documents, and per-document save reporting.
func (a *App) ModifyBatch(ctx context.Context, req BatchRequest) BatchResult {
	if ctx == nil {
		ctx = context.Background()
	}
	results := make([]Result, len(req.Items))
	done := make([]bool, len(req.Items))
	groupOrder := make([]string, 0)
	groups := make(map[string][]int)
	for i, bind := range req.Items {
		if bind.ReadMode == "" {
			bind = defaultBind(bind)
			req.Items[i] = bind
		}
		if _, ok := a.operation(bind.Operation); !ok {
			results[i] = rejected(bind, ReasonPreconditionMismatch, nil)
			done[i] = true
			continue
		}
		if bind.ReadMode == ReadModeSaved && bind.SavedHash == "" {
			results[i] = rejected(bind, ReasonVersionConflict, nil)
			done[i] = true
			continue
		}
		if bind.ReadMode == ReadModeLive && bind.Session == nil {
			results[i] = rejected(bind, ReasonSessionChanged, nil)
			done[i] = true
			continue
		}
		if bind.ReadMode != ReadModeSaved && bind.ReadMode != ReadModeLive {
			results[i] = rejected(bind, ReasonPreconditionMismatch, nil)
			done[i] = true
			continue
		}
		key := bind.RealPath + "\x00" + string(bind.ReadMode)
		if bind.ReadMode == ReadModeLive {
			key += "\x00" + string(bind.Session.Token)
		}
		if _, seen := groups[key]; !seen {
			groupOrder = append(groupOrder, key)
		}
		groups[key] = append(groups[key], i)
	}

	reports := make([]DocumentReport, 0, len(groupOrder))
	for _, key := range groupOrder {
		indices := groups[key]
		report := a.processBatchGroup(ctx, req.Items, indices, results, done)
		reports = append(reports, report)
	}
	return BatchResult{Items: results, Documents: reports}
}

func defaultBind(b Bind) Bind {
	b.ReadMode = ReadModeSaved
	return b
}

func (a *App) processBatchGroup(ctx context.Context, binds []Bind, indices []int, results []Result, done []bool) DocumentReport {
	first := binds[indices[0]]
	realPath := first.RealPath
	report := DocumentReport{RealPath: realPath}

	// Group state: either a Live snapshot or a saved disk snapshot.
	var snap *document.Snapshot
	var doc *org.Document
	var basis *ReadBasis
	var liveRef *document.SessionRef
	var baseHash string
	var accessPath string

	failAll := func(reason string, category string) DocumentReport {
		for _, idx := range indices {
			if done[idx] {
				continue
			}
			b := binds[idx]
			results[idx] = Result{Operation: b.Operation, Target: b.Target, Category: category, Reason: reason, ReadBasis: basis}
			done[idx] = true
		}
		report.Status = "rejected"
		if category == CategoryFailed {
			report.Status = "failed"
		}
		report.Reason = reason
		return report
	}

	if first.ReadMode == ReadModeLive {
		token := first.Session.Token
		maxVersion := first.Session.Version
		for _, idx := range indices[1:] {
			b := binds[idx]
			if b.ReadMode != ReadModeLive || b.Session == nil || b.Session.Token != token {
				results[idx] = rejected(b, ReasonSessionChanged, nil)
				done[idx] = true
				continue
			}
			if b.Session.Version > maxVersion {
				maxVersion = b.Session.Version
			}
		}
		ref := document.SessionRef{Token: token, Version: maxVersion}
		s, err := a.docs.Wait(ctx, ref, a.wait)
		if err != nil {
			switch {
			case errors.Is(err, document.ErrSessionChanged):
				return failAll(ReasonSessionChanged, CategoryRejected)
			case errors.Is(err, document.ErrVersionAhead):
				return failAll(ReasonVersionConflict, CategoryRejected)
			case errors.Is(err, document.ErrSyncTimeout):
				return failAll(ReasonSyncNotReady, CategoryRejected)
			case errors.Is(err, context.Canceled), errors.Is(err, context.DeadlineExceeded):
				return failAll(ReasonCancelled, CategoryRejected)
			default:
				return failAll(ReasonSyncNotReady, CategoryRejected)
			}
		}
		snap = s
		basis = liveBasis(realPath, snap)
		liveRef = &document.SessionRef{Token: token, Version: snap.Version()}
		d, err := snap.Parse()
		if err != nil {
			return failAll(ReasonSyncNotReady, CategoryRejected)
		}
		doc = d
		for _, idx := range indices {
			if done[idx] {
				continue
			}
			b := binds[idx]
			if b.Session.Version != snap.Version() {
				results[idx] = rejected(b, ReasonVersionConflict, basis)
				done[idx] = true
			}
		}
	} else {
		token, open, err := a.docs.ActiveSession(realPath)
		if errors.Is(err, document.ErrMultiSessionAmbiguous) {
			return failAll(ReasonMultiSession, CategoryRejected)
		}
		if err != nil {
			return failAll(ReasonPathError, CategoryRejected)
		}
		if open {
			s, err := a.docs.Current(token)
			if err != nil {
				return failAll(ReasonSessionChanged, CategoryRejected)
			}
			snap = s
			basis = liveBasis(realPath, snap)
			liveRef = &document.SessionRef{Token: token, Version: snap.Version()}
			d, err := snap.Parse()
			if err != nil {
				return failAll(ReasonSyncNotReady, CategoryRejected)
			}
			doc = d
		} else {
			content, hash, err := a.docs.ReadSaved(ctx, realPath)
			if err != nil {
				return failAll(ReasonPathError, CategoryRejected)
			}
			d, err := org.Parse(realPath, content)
			if err != nil {
				return failAll(ReasonPathError, CategoryRejected)
			}
			doc = d
			baseHash = hash
			basis = savedBasis(realPath, hash)
			accessPath = first.AccessPath
			if accessPath == "" {
				accessPath = realPath
			}
		}
	}

	// Per-item validation on the same document snapshot (D99).
	var candidates []batchCandidate
	for _, idx := range indices {
		if done[idx] {
			continue
		}
		b := binds[idx]
		operation, _ := a.operation(b.Operation)
		itemReq := b.request()

		if first.ReadMode == ReadModeSaved && liveRef != nil && b.SavedHash != snap.Hash() {
			// Saved→Live comparison for batch items (D89–D91, D99).
			if chk := operation.Check(doc, itemReq); chk.Status != op.CheckOK && terminalCheck(chk) {
				results[idx] = mapCheck(b, chk, basis)
				done[idx] = true
				continue
			}
			origContent, ok := a.docs.OriginalContent(realPath, b.SavedHash)
			if !ok {
				results[idx] = confirmation(b, ReasonOriginalUnavailable, false, nil, basis, targetContent(doc, b.Target))
				done[idx] = true
				continue
			}
			origDoc, err := org.Parse(realPath, origContent)
			if err != nil {
				results[idx] = confirmation(b, ReasonOriginalUnavailable, false, nil, basis, targetContent(doc, b.Target))
				done[idx] = true
				continue
			}
			comp := operation.Compare(origDoc, doc, itemReq)
			if !comp.Comparable {
				results[idx] = confirmation(b, ReasonOriginalUnavailable, false, nil, basis, targetContent(doc, b.Target))
				done[idx] = true
				continue
			}
			if len(comp.Changes) > 0 {
				results[idx] = confirmation(b, ReasonRelatedChange, true, comp.Changes, basis, "")
				done[idx] = true
				continue
			}
			// Unchanged: executable on the current snapshot.
		} else if first.ReadMode == ReadModeSaved && liveRef == nil && b.SavedHash != baseHash {
			results[idx] = rejected(b, ReasonVersionConflict, basis)
			done[idx] = true
			continue
		} else {
			if chk := operation.Check(doc, itemReq); chk.Status != op.CheckOK {
				results[idx] = mapCheck(b, chk, basis)
				done[idx] = true
				continue
			}
		}
		candidates = append(candidates, batchCandidate{
			index: idx, bind: b, operation: operation, req: itemReq,
		})
	}

	if len(candidates) == 0 {
		report.Status = "not-modified"
		for _, idx := range indices {
			r := results[idx]
			if r.Category == CategoryFailed {
				report.Status = "failed"
				report.Reason = r.Reason
				break
			}
			if r.Category == CategoryRejected {
				report.Status = "rejected"
				report.Reason = r.Reason
			}
		}
		return report
	}

	// Generate per-item plans on the same snapshot.
	var tagged []taggedEdit
	validCandidates := make([]batchCandidate, 0, len(candidates))
	for _, c := range candidates {
		plan, err := c.operation.Plan(doc, c.req)
		if err != nil {
			results[c.index] = failed(c.bind, ReasonApplyFailed, basis)
			done[c.index] = true
			continue
		}
		for _, e := range plan.Edits {
			tagged = append(tagged, taggedEdit{item: c.index, edit: e})
		}
		validCandidates = append(validCandidates, c)
	}
	if len(validCandidates) == 0 {
		report.Status = "failed"
		report.Reason = ReasonApplyFailed
		return report
	}

	// Merge edits in ascending byte order and reject overlaps (and invalid bounds).
	sort.SliceStable(tagged, func(i, j int) bool {
		if tagged[i].edit.StartByte != tagged[j].edit.StartByte {
			return tagged[i].edit.StartByte < tagged[j].edit.StartByte
		}
		return tagged[i].edit.EndByte < tagged[j].edit.EndByte
	})
	merged := make([]document.Edit, 0, len(tagged))
	overlap := false
	prevEnd := 0
	for i, te := range tagged {
		if te.edit.StartByte < 0 || te.edit.EndByte < te.edit.StartByte || te.edit.EndByte > len(doc.Content) {
			overlap = true
			break
		}
		if i > 0 && te.edit.StartByte < prevEnd {
			overlap = true
			break
		}
		prevEnd = te.edit.EndByte
		merged = append(merged, te.edit)
	}
	if overlap {
		for _, c := range validCandidates {
			results[c.index] = failed(c.bind, ReasonApplyFailed, basis)
			done[c.index] = true
		}
		report.Status = "failed"
		report.Reason = ReasonApplyFailed
		return report
	}

	// Apply once for the whole document group.
	var applyErr error
	var persistence string
	var failureReason string
	appliedOK := false
	if liveRef != nil {
		res, err := a.docs.ApplyToSession(ctx, *liveRef, merged)
		applyErr = err
		if err == nil {
			if res.Applied {
				appliedOK = true
				persistence = res.Persistence
			} else {
				failureReason = res.FailureReason
			}
		}
	} else {
		res, err := a.docs.ApplyUnopened(ctx, accessPath, realPath, baseHash, merged)
		applyErr = err
		if err == nil {
			appliedOK = true
			persistence = res.Persistence
		}
	}

	for _, c := range validCandidates {
		done[c.index] = true
		if applyErr != nil {
			results[c.index] = mapApplyError(c.bind, applyErr, basis)
			continue
		}
		if appliedOK {
			results[c.index] = applied(c.bind, persistence, basis)
			continue
		}
		switch failureReason {
		case "stale-session":
			results[c.index] = rejected(c.bind, ReasonSessionChanged, basis)
		case "version-mismatch":
			results[c.index] = rejected(c.bind, ReasonVersionConflict, basis)
		case "not-open":
			results[c.index] = rejected(c.bind, ReasonOpenStateUnknown, basis)
		default:
			results[c.index] = failed(c.bind, ReasonApplyFailed, basis)
		}
	}

	if applyErr != nil {
		// Pick a representative status/reason from the mapped items.
		rep := results[validCandidates[0].index]
		report.Status = rep.Category
		if rep.Category == CategoryApplied {
			report.Status = "failed"
		}
		report.Reason = rep.Reason
		return report
	}
	if appliedOK {
		report.Status = persistence
		if report.Status == "" {
			report.Status = PersistencePersisted
		}
		report.AppliedItems = len(validCandidates)
	} else {
		rep := results[validCandidates[0].index]
		report.Status = rep.Category
		report.Reason = rep.Reason
	}
	return report
}
