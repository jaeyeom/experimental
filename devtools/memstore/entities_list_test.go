package memstore

import (
	"context"
	"errors"
	"strings"
	"testing"
)

func TestListEntities(t *testing.T) {
	ctx := context.Background()
	cfg := testMultiVaultConfig(t)
	initAllVaults(t, cfg)
	actor := Actor{Caller: "test", Reason: "list"}

	admin, err := OpenService(cfg, "admin")
	if err != nil {
		t.Fatalf("OpenService admin: %v", err)
	}
	defer admin.Close()

	mustEntity := func(vault string, in EntityInput) {
		t.Helper()
		if _, err := admin.PutEntity(ctx, vault, in, actor); err != nil {
			t.Fatalf("PutEntity %s: %v", in.Slug, err)
		}
	}
	mustEntity("work", EntityInput{Kind: "person", Slug: "alice", Title: "Alice Smith", DefaultCompartment: "engineering", Aliases: []string{"Al"}, PinnedL1: true})
	mustEntity("work", EntityInput{Kind: "project", Slug: "apollo", Title: "Apollo", DefaultCompartment: "engineering"})
	mustEntity("work", EntityInput{Kind: "person", Slug: "secret", Title: "Secret", DefaultCompartment: "finance"})
	mustEntity("work", EntityInput{Kind: "person", Slug: "private", Title: "Private", DefaultCompartment: "engineering", Sensitivity: SensitivityPrivate})
	mustEntity("personal", EntityInput{Kind: "person", Slug: "bob", Title: "Bob", DefaultCompartment: "personal"})

	if _, err := admin.SetFact(ctx, "work", FactInput{EntityID: "person:alice", Key: "role", ValueJSON: `"eng"`, SourceType: "manual", Compartment: "engineering"}, actor); err != nil {
		t.Fatalf("SetFact: %v", err)
	}
	if _, err := admin.SetFact(ctx, "work", FactInput{EntityID: "person:alice", Key: "salary", ValueJSON: `1`, SourceType: "manual", Compartment: "finance"}, actor); err != nil {
		t.Fatalf("SetFact finance: %v", err)
	}
	if _, err := admin.SetNoteBlock(ctx, "work", NoteBlockInput{EntityID: "person:alice", SectionKey: "bg", Heading: "BG", BodyMD: "x", Compartment: "engineering"}, actor); err != nil {
		t.Fatalf("SetNoteBlock: %v", err)
	}
	if _, err := admin.AddEvent(ctx, "work", EventInput{EntityID: "person:alice", Summary: "met", Reporter: "t", Compartment: "engineering"}, actor); err != nil {
		t.Fatalf("AddEvent: %v", err)
	}

	all, err := admin.ListEntities(ctx, EntityFilter{}, actor)
	if err != nil {
		t.Fatalf("ListEntities admin: %v", err)
	}
	if len(all) != 5 {
		t.Fatalf("admin got %d entities, want 5: %+v", len(all), all)
	}
	workAll, err := admin.ListEntities(ctx, EntityFilter{Vault: "work"}, actor)
	if err != nil || len(workAll) != 4 {
		t.Fatalf("work list = %+v, err %v", workAll, err)
	}
	if workAll[0].Entity.ID != "person:alice" || !workAll[0].Entity.PinnedL1 {
		t.Fatalf("pinned entity not first: %+v", workAll[0])
	}
	if workAll[0].FactCount != 2 || workAll[0].NoteCount != 1 || workAll[0].EventCount != 1 || len(workAll[0].Aliases) != 1 {
		t.Fatalf("admin counts = %+v", workAll[0])
	}

	pinned, err := admin.ListEntities(ctx, EntityFilter{PinnedOnly: true}, actor)
	if err != nil || len(pinned) != 1 {
		t.Fatalf("pinned = %+v, err %v", pinned, err)
	}
	byKind, err := admin.ListEntities(ctx, EntityFilter{Vault: "work", Kind: "project"}, actor)
	if err != nil || len(byKind) != 1 || byKind[0].Entity.Slug != "apollo" {
		t.Fatalf("byKind = %+v, err %v", byKind, err)
	}
	byQuery, err := admin.ListEntities(ctx, EntityFilter{Query: "SMITH"}, actor)
	if err != nil || len(byQuery) != 1 || byQuery[0].Entity.ID != "person:alice" {
		t.Fatalf("byQuery = %+v, err %v", byQuery, err)
	}
	limited, err := admin.ListEntities(ctx, EntityFilter{Vault: "work", Limit: 1}, actor)
	if err != nil || len(limited) != 1 {
		t.Fatalf("limited = %+v, err %v", limited, err)
	}

	// The scoped work profile sees only engineering/normal-or-lower in work.
	work, err := OpenService(cfg, "work")
	if err != nil {
		t.Fatalf("OpenService work: %v", err)
	}
	defer work.Close()
	scoped, err := work.ListEntities(ctx, EntityFilter{}, actor)
	if err != nil {
		t.Fatalf("ListEntities work: %v", err)
	}
	if len(scoped) != 2 {
		t.Fatalf("work got %d entities, want 2: %+v", len(scoped), scoped)
	}
	if scoped[0].FactCount != 1 {
		t.Fatalf("scoped fact count = %d, want 1 (finance fact hidden)", scoped[0].FactCount)
	}
	if _, err := work.ListEntities(ctx, EntityFilter{Vault: "personal"}, actor); err == nil {
		t.Fatalf("expected forbidden for unpermitted vault")
	}

	// Access log is content-free: never records the query.
	entries, err := admin.QueryAccessLog(ctx, "work", AccessLogFilter{})
	if err != nil {
		t.Fatalf("QueryAccessLog: %v", err)
	}
	n := 0
	for _, e := range entries {
		if e.Command == "entity.list" {
			n++
			if e.EntityID != "" || e.Reason == "SMITH" {
				t.Fatalf("access log leaked content: %+v", e)
			}
		}
	}
	if n == 0 {
		t.Fatalf("no entity.list access log rows")
	}
}

func TestApproveTriageWithOptionsCrossVault(t *testing.T) {
	ctx := context.Background()
	cfg := testMultiVaultConfig(t)
	initAllVaults(t, cfg)
	actor := Actor{Caller: "test", Reason: "cross"}
	svc, err := OpenService(cfg, "admin")
	if err != nil {
		t.Fatalf("OpenService: %v", err)
	}
	defer svc.Close()

	payload := `{"entity":{"Kind":"person","Slug":"carol","Title":"Carol"}}`
	item, err := svc.EnqueueTriage(ctx, "personal", TriageInput{
		Source: "test", ProposedCompartment: "personal", ProposedSensitivity: SensitivityNormal, PayloadJSON: payload,
	})
	if err != nil {
		t.Fatalf("EnqueueTriage: %v", err)
	}
	if err := svc.ApproveTriageWithOptions(ctx, "personal", item.ID, ApproveTriageOptions{TargetVault: "work", Compartment: "engineering"}, actor); err != nil {
		t.Fatalf("ApproveTriageWithOptions: %v", err)
	}
	if _, err := svc.GetEntity(ctx, "work", "person:carol", actor); err != nil {
		t.Fatalf("entity missing in work: %v", err)
	}
	if _, err := svc.GetEntity(ctx, "personal", "person:carol", actor); err == nil {
		t.Fatalf("entity must not be created in source vault")
	}
	approved, err := svc.ListTriage(ctx, TriageFilter{Vault: "personal", Status: TriageStatusApproved})
	if err != nil || len(approved) != 1 || approved[0].ID != item.ID {
		t.Fatalf("source row not approved: %+v, err %v", approved, err)
	}
	revs, err := svc.vaults["personal"].db.QueryContext(ctx, `SELECT diff_json FROM revisions WHERE table_name = 'triage_inbox' AND op = 'update'`)
	if err != nil {
		t.Fatalf("query revisions: %v", err)
	}
	defer revs.Close()
	found := false
	for revs.Next() {
		var d string
		if err := revs.Scan(&d); err != nil {
			t.Fatal(err)
		}
		if strings.Contains(d, `"targetVault":"work"`) {
			found = true
		}
	}
	if !found {
		t.Fatalf("revision lacks targetVault")
	}

	// A profile that cannot write to the target is refused and nothing changes.
	item2, err := svc.EnqueueTriage(ctx, "personal", TriageInput{
		Source: "test", ProposedCompartment: "personal", ProposedSensitivity: SensitivityNormal, PayloadJSON: payload,
	})
	if err != nil {
		t.Fatalf("EnqueueTriage 2: %v", err)
	}
	if err := svc.ApproveTriageWithOptions(ctx, "personal", item2.ID, ApproveTriageOptions{TargetVault: "nope"}, actor); !errors.Is(err, ErrForbidden) {
		t.Fatalf("unknown target err = %v, want ErrForbidden", err)
	}
	work, err := OpenService(cfg, "work")
	if err != nil {
		t.Fatalf("OpenService work: %v", err)
	}
	defer work.Close()
	if err := work.ApproveTriageWithOptions(ctx, "personal", item2.ID, ApproveTriageOptions{TargetVault: "work"}, actor); !errors.Is(err, ErrForbidden) {
		t.Fatalf("work profile err = %v, want ErrForbidden", err)
	}
	pending, err := svc.ListTriage(ctx, TriageFilter{Vault: "personal", Status: TriageStatusPending})
	if err != nil || len(pending) != 1 {
		t.Fatalf("item2 should remain pending: %+v, err %v", pending, err)
	}
}
