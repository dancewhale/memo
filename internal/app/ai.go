package app

import (
	"context"
	"errors"

	"memo/internal/adapter"
	"memo/internal/storage/raw"
	"memo/internal/storage/session"
)

// AISubmitRequest is an explicit user-initiated AI submission (D76, D129).
type AISubmitRequest struct {
	SubmissionID string
	SessionID    string
	UserInput    string
	Materials    []adapter.Material
	UserSelected bool
}

// AISubmitResult reports the raw reply and recorded material references.
type AISubmitResult struct {
	Reply          string                `json:"reply"`
	MaterialRefs   []session.MaterialRef `json:"materialRefs"`
	SessionVersion raw.Version           `json:"sessionVersion"`
	Deduplicated   bool                  `json:"deduplicated"`
}

// AIOrchestrator records explicit submissions and raw replies around a
// controlled AI adapter. Before A1–A3 decisions it only accepts user-selected
// materials and manual sessions (D129).
type AIOrchestrator struct {
	sessions *session.Store
	client   adapter.AIAdapter
}

// NewAIOrchestrator creates an orchestrator over a session store and adapter.
func NewAIOrchestrator(sessions *session.Store, client adapter.AIAdapter) *AIOrchestrator {
	return &AIOrchestrator{sessions: sessions, client: client}
}

// Submit validates the explicit selection, stores immutable material blobs and
// appends the user input before calling the adapter. A retry with the same
// SubmissionID does not duplicate materials or session entries; a previously
// recorded raw reply is returned without calling the adapter again.
func (a *AIOrchestrator) Submit(ctx context.Context, req AISubmitRequest) (AISubmitResult, error) {
	if err := ctx.Err(); err != nil {
		return AISubmitResult{}, err
	}
	if req.SessionID == "" || req.SubmissionID == "" {
		return AISubmitResult{}, errors.New("ai: session id and submission id are required")
	}
	sub := adapter.AISubmission{
		SessionID: req.SessionID, UserInput: req.UserInput,
		Materials: req.Materials, UserSelected: req.UserSelected,
	}
	if err := sub.Validate(); err != nil {
		return AISubmitResult{}, err
	}
	if a.client == nil {
		return AISubmitResult{}, errors.New("ai: adapter not configured")
	}

	// Store immutable snapshots and build ordered material references.
	refs := make([]session.MaterialRef, 0, len(req.Materials))
	for i, m := range req.Materials {
		hash := m.BlobHash
		if len(m.Content) > 0 {
			stored, err := a.sessions.StoreMaterial(m.Content)
			if err != nil {
				return AISubmitResult{}, err
			}
			hash = string(stored)
		} else if m.BlobHash != "" {
			if _, err := a.sessions.GetMaterial(raw.ContentHash(m.BlobHash)); err != nil {
				return AISubmitResult{}, err
			}
		}
		refs = append(refs, session.MaterialRef{
			Order: i + 1, BlobHash: hash,
			SourcePath: m.SourcePath, Range: m.Range,
		})
	}

	id := raw.RecordID(req.SessionID)
	entries, version, err := a.sessions.Load(id)
	if err != nil {
		return AISubmitResult{}, err
	}
	var existingReply string
	haveUser := false
	haveReply := false
	for _, e := range entries {
		if e.SubmissionID != req.SubmissionID {
			continue
		}
		if e.Type == "user-input" {
			haveUser = true
		}
		if e.Type == "raw-reply" {
			haveReply = true
			existingReply = e.Text
		}
	}
	if haveUser && haveReply {
		return AISubmitResult{Reply: existingReply, MaterialRefs: refs, SessionVersion: version, Deduplicated: true}, nil
	}
	if !haveUser {
		if _, err := a.sessions.Append(id, session.Entry{
			SubmissionID: req.SubmissionID,
			Type:         "user-input",
			Text:         req.UserInput,
			Materials:    refs,
		}); err != nil {
			return AISubmitResult{}, err
		}
	}
	// Call the adapter only after the user input and materials are recorded.
	reply, err := a.client.Submit(ctx, sub)
	if err != nil {
		return AISubmitResult{}, err
	}
	ver, err := a.sessions.Append(id, session.Entry{
		SubmissionID: req.SubmissionID,
		Type:         "raw-reply",
		Text:         reply,
	})
	if err != nil {
		return AISubmitResult{}, err
	}
	return AISubmitResult{Reply: reply, MaterialRefs: refs, SessionVersion: ver}, nil
}
