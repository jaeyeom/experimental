package quotapace

import (
	"encoding/json"
	"errors"
	"fmt"
	"io/fs"
	"os"
	"path/filepath"
	"strings"
	"time"
)

// Gate target line choices for GateOptions.Against.
const (
	AgainstLine  = "line"
	AgainstAmber = "amber"
)

// GateOptions configures a fail-closed headroom gate check for one profile and window.
type GateOptions struct {
	Profile string
	Window  string
	MinGap  float64
	Stale   time.Duration
	Against string
	// MinGapLine and MinGapAmber, when either is set, replace MinGap and
	// Against: the gate is open only when every given threshold holds.
	MinGapLine  *float64
	MinGapAmber *float64
	// Recent is the span for the recent pace behind HoursUntilClosed.
	Recent time.Duration
	// ReopenGap, when positive, makes a closed gate reopen only when every
	// gap is at least this much above its threshold. The last state is kept
	// with the profile.
	ReopenGap float64
}

// GateCheck is one threshold of a gate and whether it held.
type GateCheck struct {
	Against string  `json:"against"`
	Gap     float64 `json:"gap"`
	MinGap  float64 `json:"minGap"`
	Pass    bool    `json:"pass"`
}

// GateResult is the outcome of Gate, serialized by `quotapace gate --json`.
type GateResult struct {
	Gap        *float64   `json:"gap"`
	BudgetLine *float64   `json:"budgetLine"`
	AmberLine  *float64   `json:"amberLine,omitempty"`
	Against    string     `json:"against"`
	SevenDay   *float64   `json:"sevenDay"`
	FiveHour   *float64   `json:"fiveHour,omitempty"`
	Window     string     `json:"window"`
	Profile    string     `json:"profile"`
	Source     string     `json:"source"`
	ReadingAt  *time.Time `json:"readingAt"`
	AgeSeconds *int64     `json:"ageSeconds"`
	Exit       int        `json:"exit"`
	Reason     string     `json:"reason,omitempty"`

	// Checks lists every threshold when --min-gap-line or --min-gap-amber is
	// given; Failed names the ones that did not hold.
	Checks []GateCheck `json:"checks,omitempty"`
	Failed []string    `json:"failed,omitempty"`
	// HoursUntilClosed is the estimated hours until the gate closes at the
	// current pace: 0 when closed, nil for never or when unavailable.
	HoursUntilClosed *float64 `json:"hoursUntilClosed"`

	used float64
}

// Gate evaluates whether the given profile's window has at least MinGap
// percentage points of headroom under its plan line (or amber line when
// Against is AgainstAmber). It reads only o.Profile and fails closed (Exit 3)
// when there is no reading, the reading is stale, there is no explicit plan,
// or the window reset since the last reading.
func (s Store) Gate(o GateOptions, now time.Time) (GateResult, error) {
	res := GateResult{
		Window:  o.Window,
		Profile: o.Profile,
		Exit:    3,
	}
	against, err := normalizeAgainst(o.Against)
	if err != nil {
		return res, err
	}
	thresholds, combined := o.thresholds(against)
	against = thresholds[0].against
	res.Against = against
	if err := CheckProfileName(o.Profile); err != nil {
		return res, err
	}
	if _, err := WindowLength(o.Window); err != nil {
		return res, err
	}
	prof, err := s.LoadProfile(o.Profile)
	if err != nil {
		return res, err
	}
	readings, err := s.Readings(o.Profile)
	if err != nil {
		return res, err
	}
	populateGateWindows(&res, readings, prof.Offset)

	latest := latestOf(readings, o.Window)
	if latest == nil {
		res.Reason = "no reading"
		return res, nil
	}
	at := latest.At
	ageSec := int64(now.Sub(latest.At) / time.Second)
	res.Source = latest.Source
	res.ReadingAt = &at
	res.AgeSeconds = &ageSec
	res.used = latest.Percent + prof.Offset

	plan, ok, err := gatePlan(prof, o.Window, latest, now)
	if err != nil {
		return res, err
	}
	if !ok {
		res.Reason = "no plan"
		return res, nil
	}
	reopen, err := s.reopenMargin(o)
	if err != nil {
		return res, err
	}
	res = evaluateGate(res, plan, *latest, thresholds, reopen, combined, o.Stale, now)
	if res.Exit == 0 || res.Exit == 1 {
		res.HoursUntilClosed = hoursUntilClosed(res, plan, readings, prof.Offset, thresholds, o.Recent)
		if o.ReopenGap > 0 {
			if err := s.saveGateOpen(o.Profile, o.Window, res.Exit == 0); err != nil {
				return res, err
			}
		}
	}
	return res, nil
}

// thresholds is the list of thresholds to hold and whether it is the
// combined form (--min-gap-line/--min-gap-amber).
func (o GateOptions) thresholds(against string) ([]gateThreshold, bool) {
	if o.MinGapLine == nil && o.MinGapAmber == nil {
		return []gateThreshold{{against, o.MinGap}}, false
	}
	var ts []gateThreshold
	if o.MinGapLine != nil {
		ts = append(ts, gateThreshold{AgainstLine, *o.MinGapLine})
	}
	if o.MinGapAmber != nil {
		ts = append(ts, gateThreshold{AgainstAmber, *o.MinGapAmber})
	}
	return ts, true
}

// reopenMargin is how far above its thresholds the gap must be to open now.
func (s Store) reopenMargin(o GateOptions) (float64, error) {
	if o.ReopenGap <= 0 {
		return 0, nil
	}
	wasOpen, err := s.gateWasOpen(o.Profile, o.Window)
	if err != nil || wasOpen {
		return 0, err
	}
	return o.ReopenGap, nil
}

type gateThreshold struct {
	against string
	minGap  float64
}

func (t gateThreshold) target(line, amberLine float64) float64 {
	if t.against == AgainstAmber {
		return amberLine
	}
	return line
}

type gateState struct {
	Open bool `json:"open"`
}

func (s Store) gateStatePath(profile, window string) string {
	return filepath.Join(s.profileDir(profile), "gate-"+window+".json")
}

// gateWasOpen is the last recorded gate state; a gate never recorded counts as open.
func (s Store) gateWasOpen(profile, window string) (bool, error) {
	data, err := os.ReadFile(s.gateStatePath(profile, window))
	if errors.Is(err, fs.ErrNotExist) {
		return true, nil
	}
	if err != nil {
		return false, fmt.Errorf("read gate state: %w", err)
	}
	var st gateState
	if err := json.Unmarshal(data, &st); err != nil {
		return false, fmt.Errorf("decode gate state: %w", err)
	}
	return st.Open, nil
}

func (s Store) saveGateOpen(profile, window string, open bool) error {
	return writeJSON(s.gateStatePath(profile, window), gateState{Open: open})
}

// hoursUntilClosed estimates when the first threshold fails, assuming usage
// keeps the pace Project uses for "Hours until 100%" and the plan line keeps
// its course until the window resets. Nil means never.
func hoursUntilClosed(res GateResult, plan Plan, readings []Reading, offset float64, ts []gateThreshold, recent time.Duration) *float64 {
	if res.Exit == 1 {
		return ptr(0)
	}
	pr, ok := Project(plan, readings, offset, recent)
	if !ok {
		return nil
	}
	current := pr.PaceSoFar
	if pr.PaceRecent != nil {
		current = *pr.PaceRecent
	}
	at := pr.At
	remaining := plan.ResetsAt.Sub(at)
	gaps := func(h float64) []float64 {
		t := at.Add(time.Duration(h * float64(time.Hour)))
		line := plan.OnTrack(t)
		out := make([]float64, len(ts))
		for i, th := range ts {
			out[i] = th.target(line, line+plan.Amber) - (res.used + current*h) - th.minGap
		}
		return out
	}
	const step = 1.0 / 60
	prev := gaps(0)
	for h := step; h <= remaining.Hours()+step; h += step {
		cur := gaps(h)
		best := -1.0
		for i := range cur {
			if cur[i] < 0 && prev[i] >= 0 {
				// Linear within a step.
				frac := prev[i] / (prev[i] - cur[i])
				if x := h - step + frac*step; best < 0 || x < best {
					best = x
				}
			}
		}
		if best >= 0 {
			return ptr(best)
		}
		prev = cur
	}
	return nil
}

func normalizeAgainst(against string) (string, error) {
	switch against {
	case "", AgainstLine:
		return AgainstLine, nil
	case AgainstAmber:
		return AgainstAmber, nil
	default:
		return "", fmt.Errorf("invalid against %q: want %s or %s", against, AgainstLine, AgainstAmber)
	}
}

func populateGateWindows(res *GateResult, readings []Reading, offset float64) {
	if r5h := latestOf(readings, "5h"); r5h != nil {
		res.FiveHour = ptr(r5h.Percent + offset)
	}
	if r7d := latestOf(readings, "7d"); r7d != nil {
		res.SevenDay = ptr(r7d.Percent + offset)
	}
}

func evaluateGate(res GateResult, plan Plan, latest Reading, ts []gateThreshold, reopen float64, combined bool, stale time.Duration, now time.Time) GateResult {
	if !now.Before(plan.ResetsAt) || !now.Before(latest.ResetsAt) || latest.At.Before(plan.BaselineAt) {
		res.Reason = "window reset since last reading"
		return res
	}
	if stale > 0 && now.Sub(latest.At) > stale {
		res.Reason = "reading stale"
		return res
	}
	line := plan.OnTrack(latest.At)
	amberLine := line + plan.Amber
	res.BudgetLine = &line
	res.AmberLine = &amberLine
	const eps = 1e-9
	res.Exit = 0
	for i, th := range ts {
		gap := th.target(line, amberLine) - res.used
		if i == 0 {
			res.Gap = &gap
		}
		pass := gap+eps >= th.minGap+reopen
		if combined {
			res.Checks = append(res.Checks, GateCheck{Against: th.against, Gap: gap, MinGap: th.minGap, Pass: pass})
			if !pass {
				res.Failed = append(res.Failed, th.against)
			}
		}
		if !pass {
			res.Exit = 1
		}
	}
	return res
}

func gatePlan(prof Profile, window string, latest *Reading, now time.Time) (Plan, bool, error) {
	if p := prof.Active[window]; p != nil {
		return *p, true, nil
	}
	if sched := prof.Schedules[window]; sched != nil {
		return sched.PlanAt(now, latest)
	}
	return Plan{}, false, nil
}

// Line formats the single-line human output for quotapace gate.
func (r GateResult) Line(now time.Time) string {
	if r.Exit == 3 {
		if r.Reason == "reading stale" && r.ReadingAt != nil {
			return fmt.Sprintf("reading stale, %s old (%s, profile %s)", formatGateAge(now.Sub(*r.ReadingAt)), r.Window, r.Profile)
		}
		reason := r.Reason
		if reason == "" {
			reason = "unavailable"
		}
		return fmt.Sprintf("%s (%s, profile %s)", reason, r.Window, r.Profile)
	}
	age := time.Duration(0)
	if r.ReadingAt != nil {
		age = now.Sub(*r.ReadingAt)
	}
	label, ref := "line", *r.BudgetLine
	if r.Against == AgainstAmber && r.AmberLine != nil {
		label, ref = "amber", *r.AmberLine
	}
	out := fmt.Sprintf("gap=%.1f %s=%.1f used=%.1f (%s, profile %s, reading %s old)",
		*r.Gap, label, ref, r.used, r.Window, r.Profile, formatGateAge(age))
	if len(r.Checks) > 0 {
		parts := make([]string, len(r.Checks))
		for i, c := range r.Checks {
			status := "ok"
			if !c.Pass {
				status = "FAIL"
			}
			parts[i] = fmt.Sprintf("%s gap=%.1f min=%.1f %s", c.Against, c.Gap, c.MinGap, status)
		}
		out += "; " + strings.Join(parts, ", ")
	}
	if r.HoursUntilClosed != nil {
		out += fmt.Sprintf("; hours until closed: %.1f", *r.HoursUntilClosed)
	} else {
		out += "; hours until closed: never at this pace"
	}
	return out
}

func formatGateAge(d time.Duration) string {
	if d < 0 {
		d = 0
	}
	if d < time.Minute {
		return fmt.Sprintf("%ds", int(d/time.Second))
	}
	if d < time.Hour {
		return fmt.Sprintf("%dm", int(d/time.Minute))
	}
	s := d.Truncate(time.Minute).String()
	s = strings.TrimSuffix(s, "0s")
	s = strings.TrimSuffix(s, "0m")
	return s
}

// GateWatcher tracks gate threshold crossings across consecutive checks.
type GateWatcher struct {
	hasLast  bool
	lastOpen bool
}

// Step records res and returns true once each time the gate crosses MinGap in
// either direction (between exit 0 and exit 1).
func (w *GateWatcher) Step(res GateResult) bool {
	if res.Exit != 0 && res.Exit != 1 {
		return false
	}
	open := res.Exit == 0
	if !w.hasLast {
		w.hasLast = true
		w.lastOpen = open
		return false
	}
	if open == w.lastOpen {
		return false
	}
	w.lastOpen = open
	return true
}
