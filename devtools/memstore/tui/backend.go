// Package tui implements the interactive memstore terminal UI.
package tui

import (
	"context"
	"fmt"

	"github.com/jaeyeom/experimental/devtools/memstore"
)

// Backend is the subset of memstore.Service the TUI needs. It exists so the
// model can be tested without a real store.
type Backend interface {
	Policy() memstore.Policy
	ListTriage(ctx context.Context, filter memstore.TriageFilter) ([]memstore.TriageItem, error)
	ApproveTriage(ctx context.Context, sourceVault, id string, opts memstore.ApproveTriageOptions, actor memstore.Actor) error
	RejectTriage(ctx context.Context, vault, id string, actor memstore.Actor) error
	ListEntities(ctx context.Context, filter memstore.EntityFilter, actor memstore.Actor) ([]memstore.EntityListItem, error)
	GetEntity(ctx context.Context, vault, id string, actor memstore.Actor) (memstore.EntityView, error)
	ListEvents(ctx context.Context, filter memstore.EventFilter, actor memstore.Actor) ([]memstore.EpisodicEvent, error)
	Search(ctx context.Context, query memstore.SearchQuery) ([]memstore.SearchHit, error)
}

// ServiceBackend adapts a *memstore.Service to Backend.
type ServiceBackend struct {
	svc *memstore.Service
}

var _ Backend = (*ServiceBackend)(nil)

// NewServiceBackend wraps svc.
func NewServiceBackend(svc *memstore.Service) *ServiceBackend {
	return &ServiceBackend{svc: svc}
}

// Policy returns the service's resolved access policy.
func (b *ServiceBackend) Policy() memstore.Policy { return b.svc.Policy() }

// ListTriage lists triage items.
func (b *ServiceBackend) ListTriage(ctx context.Context, filter memstore.TriageFilter) ([]memstore.TriageItem, error) {
	items, err := b.svc.ListTriage(ctx, filter)
	return items, wrap("list triage", err)
}

// ApproveTriage approves a triage item.
func (b *ServiceBackend) ApproveTriage(ctx context.Context, sourceVault, id string, opts memstore.ApproveTriageOptions, actor memstore.Actor) error {
	return wrap("approve triage", b.svc.ApproveTriageWithOptions(ctx, sourceVault, id, opts, actor))
}

// RejectTriage rejects a triage item.
func (b *ServiceBackend) RejectTriage(ctx context.Context, vault, id string, actor memstore.Actor) error {
	return wrap("reject triage", b.svc.RejectTriage(ctx, vault, id, actor))
}

// ListEntities lists entities visible to actor.
func (b *ServiceBackend) ListEntities(ctx context.Context, filter memstore.EntityFilter, actor memstore.Actor) ([]memstore.EntityListItem, error) {
	items, err := b.svc.ListEntities(ctx, filter, actor)
	return items, wrap("list entities", err)
}

// GetEntity returns one entity with its facts and notes.
func (b *ServiceBackend) GetEntity(ctx context.Context, vault, id string, actor memstore.Actor) (memstore.EntityView, error) {
	view, err := b.svc.GetEntity(ctx, vault, id, actor)
	return view, wrap("get entity", err)
}

// ListEvents lists episodic events.
func (b *ServiceBackend) ListEvents(ctx context.Context, filter memstore.EventFilter, actor memstore.Actor) ([]memstore.EpisodicEvent, error) {
	events, err := b.svc.ListEvents(ctx, filter, actor)
	return events, wrap("list events", err)
}

// Search runs a scoped full-text search.
func (b *ServiceBackend) Search(ctx context.Context, query memstore.SearchQuery) ([]memstore.SearchHit, error) {
	hits, err := b.svc.Search(ctx, query)
	return hits, wrap("search", err)
}

func wrap(what string, err error) error {
	if err == nil {
		return nil
	}
	return fmt.Errorf("%s: %w", what, err)
}
