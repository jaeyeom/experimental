package render

import (
	"bytes"
	"fmt"
	"io"
	"slices"
	"strings"

	"github.com/jaeyeom/experimental/devtools/devcheck/internal/profile"
)

// DoctorStatus summarizes overall health for doctor checks.
type DoctorStatus string

const (
	// DoctorStatusOK indicates all required tools for the repository are available.
	DoctorStatusOK DoctorStatus = "ok"
	// DoctorStatusWarn indicates non-fatal warnings were found.
	DoctorStatusWarn DoctorStatus = "warn"
	// DoctorStatusFail indicates one or more required tools are missing.
	DoctorStatusFail DoctorStatus = "fail"
)

// DoctorCheck is a toolcli-compatible diagnostic check entry.
type DoctorCheck struct {
	Name   string       `json:"name"`
	Status DoctorStatus `json:"status"`
	Detail string       `json:"detail"`
	Hint   string       `json:"hint,omitempty"`
}

// DoctorReport holds repo-aware health information and toolcli-compatible checks.
type DoctorReport struct {
	Tool      string               `json:"tool"`
	Status    DoctorStatus         `json:"status"`
	Offline   bool                 `json:"offline,omitempty"`
	Root      string               `json:"root"`
	Name      string               `json:"name"`
	Stacks    []string             `json:"stacks,omitempty"`
	Configs   map[string]string    `json:"configs,omitempty"`
	Available []profile.ToolStatus `json:"availableTools,omitempty"`
	Missing   []profile.ToolStatus `json:"missingTools,omitempty"`
	Checks    []DoctorCheck        `json:"checks"`
}

// WriteDoctor renders doc as compact text or JSON compatible with toolcli conventions.
func WriteDoctor(w io.Writer, doc *DoctorReport, asJSON bool) error {
	if doc == nil {
		return fmt.Errorf("doctor report cannot be nil")
	}
	if asJSON {
		return encodeJSON(w, doc, "doctor report")
	}
	var buf bytes.Buffer
	fmt.Fprintf(&buf, "doctor: %s (%s)\n", doc.Name, doc.Root)
	if len(doc.Stacks) > 0 {
		fmt.Fprintf(&buf, "stacks: %s\n", strings.Join(doc.Stacks, ", "))
	}
	if len(doc.Configs) > 0 {
		keys := make([]string, 0, len(doc.Configs))
		for k := range doc.Configs {
			keys = append(keys, k)
		}
		slices.Sort(keys)
		pairs := make([]string, 0, len(keys))
		for _, k := range keys {
			pairs = append(pairs, k+"="+doc.Configs[k])
		}
		fmt.Fprintf(&buf, "configs: %s\n", strings.Join(pairs, ", "))
	}
	if len(doc.Available) > 0 {
		buf.WriteString("available:\n")
		for _, ts := range doc.Available {
			if ts.Path != "" {
				fmt.Fprintf(&buf, "  ok  %s (%s)\n", ts.Name, ts.Path)
			} else {
				fmt.Fprintf(&buf, "  ok  %s\n", ts.Name)
			}
		}
	}
	if len(doc.Missing) > 0 {
		buf.WriteString("missing:\n")
		for _, ts := range doc.Missing {
			detail := formatMissingDetail(ts)
			if detail != "" {
				fmt.Fprintf(&buf, "  MISSING  %s (%s)\n", ts.Name, detail)
			} else {
				fmt.Fprintf(&buf, "  MISSING  %s\n", ts.Name)
			}
		}
	}
	writeDoctorFailedChecks(&buf, doc.Checks)
	writeDoctorStatusFooter(&buf, doc)
	if _, err := w.Write(buf.Bytes()); err != nil {
		return fmt.Errorf("write doctor report: %w", err)
	}
	return nil
}

func writeDoctorFailedChecks(buf *bytes.Buffer, checks []DoctorCheck) {
	var failed []DoctorCheck
	for _, c := range checks {
		if c.Status != DoctorStatusOK && c.Name != "repo-tools" {
			failed = append(failed, c)
		}
	}
	if len(failed) == 0 {
		return
	}
	buf.WriteString("checks:\n")
	for _, c := range failed {
		fmt.Fprintf(buf, "  FAIL  %s: %s\n", c.Name, c.Detail)
	}
}

func formatMissingDetail(ts profile.ToolStatus) string {
	var parts []string
	if len(ts.RequiredBy) > 0 {
		parts = append(parts, "needed by: "+strings.Join(ts.RequiredBy, ", "))
	}
	if len(ts.NeededBy) > 0 {
		parts = append(parts, "phases: "+strings.Join(ts.NeededBy, ", "))
	}
	return strings.Join(parts, "; ")
}

func writeDoctorStatusFooter(buf *bytes.Buffer, doc *DoctorReport) {
	if len(doc.Missing) > 0 {
		noun := "tool"
		if len(doc.Missing) != 1 {
			noun = "tools"
		}
		fmt.Fprintf(buf, "status: %s (%d missing %s)\n", doc.Status, len(doc.Missing), noun)
		return
	}
	fmt.Fprintf(buf, "status: %s\n", doc.Status)
}
