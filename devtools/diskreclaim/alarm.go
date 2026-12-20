package diskreclaim

import (
	"context"
	"fmt"
	"math"
	"time"

	"github.com/jaeyeom/experimental/devtools/pkg/notify"
)

const (
	alarmRuleName    = "growth-alarm"
	maxSampleRecords = 1000
)

// AlarmOutcome describes the result of evaluating the growth alarm for one sample.
type AlarmOutcome struct {
	HasRate      bool
	RatePerMin   float64
	Triggered    bool
	Rearmed      bool
	NotifyError  string
	NotifyArgMsg string
}

// RecordSample appends (now, freeBytes) and prunes old samples while preserving
// enough history for both window and re-arm duration calculations.
func RecordSample(samples []DiskSample, now time.Time, freeBytes uint64, cfg AlarmConfig) []DiskSample {
	samples = append(samples, DiskSample{Time: now, FreeBytes: freeBytes})
	retention := max(cfg.Window, cfg.RearmDuration) * 2
	if retention < 30*time.Minute {
		retention = 30 * time.Minute
	}
	cutoff := now.Add(-retention)
	keep := samples[:0]
	for _, s := range samples {
		if !s.Time.Before(cutoff) {
			keep = append(keep, s)
		}
	}
	if len(keep) > maxSampleRecords {
		keep = keep[len(keep)-maxSampleRecords:]
	}
	out := make([]DiskSample, len(keep))
	copy(out, keep)
	return out
}

// DropRatePerMin computes the rate at which free space is falling (bytes/min)
// averaged over cfg.Window ending at now. If no suitable baseline sample exists
// within tolerance (e.g., startup or after a long sleep gap), ok is false.
func DropRatePerMin(samples []DiskSample, now time.Time, freeNow uint64, cfg AlarmConfig) (float64, bool) {
	if len(samples) == 0 || cfg.Window <= 0 {
		return 0, false
	}
	tolerance := cfg.SampleInterval
	if maxTol := cfg.Window / 10; maxTol < tolerance {
		tolerance = maxTol
	}
	minElapsed := cfg.Window - tolerance
	maxTol := cfg.Window / 2
	if twoSamples := 2 * cfg.SampleInterval; twoSamples > maxTol {
		maxTol = twoSamples
	}
	maxElapsed := cfg.Window + maxTol
	target := now.Add(-cfg.Window)

	var best DiskSample
	var bestDist time.Duration
	found := false
	for _, s := range samples {
		if !s.Time.Before(now) {
			continue
		}
		elapsed := now.Sub(s.Time)
		if elapsed < minElapsed || elapsed > maxElapsed {
			continue
		}
		dist := s.Time.Sub(target)
		if dist < 0 {
			dist = -dist
		}
		if !found || dist < bestDist {
			best = s
			bestDist = dist
			found = true
		}
	}
	if !found {
		return 0, false
	}
	elapsedMin := now.Sub(best.Time).Minutes()
	if elapsedMin <= 0 {
		return 0, false
	}
	rate := (float64(best.FreeBytes) - float64(freeNow)) / elapsedMin
	if rate < 0 {
		rate = 0
	}
	return rate, true
}

// FormatAlarmMessage formats the growth alarm notification containing ONLY
// the rule, the rate, and the free space (never any paths).
func FormatAlarmMessage(rateBytesPerMin float64, freeBytes uint64) string {
	roundedRate := uint64(math.Round(max(0, rateBytesPerMin)))
	return fmt.Sprintf("rule=%s rate=%s/min free=%s", alarmRuleName, FormatBytes(roundedRate), FormatBytes(freeBytes))
}

// EvaluateAlarm updates state.Alarm from the current reading and returns
// whether a notification should be sent. It does not invoke notify itself so
// callers can release state locks before running external commands.
func EvaluateAlarm(st *State, now time.Time, freeBytes uint64, cfg AlarmConfig) (AlarmOutcome, bool) {
	rate, hasRate := DropRatePerMin(st.Samples, now, freeBytes, cfg)
	st.Samples = RecordSample(st.Samples, now, freeBytes, cfg)
	outcome := AlarmOutcome{HasRate: hasRate, RatePerMin: rate}
	if !hasRate {
		st.Alarm.BelowRearmSince = time.Time{}
		return outcome, false
	}
	st.Alarm.LastRateBytesPerMin = rate
	if !st.Alarm.Active {
		if rate > float64(cfg.TriggerRatePerMin) {
			outcome.Triggered = true
			outcome.NotifyArgMsg = FormatAlarmMessage(rate, freeBytes)
			return outcome, true
		}
		return outcome, false
	}
	if rate < float64(cfg.RearmRatePerMin) {
		if st.Alarm.BelowRearmSince.IsZero() {
			st.Alarm.BelowRearmSince = now
		}
		if now.Sub(st.Alarm.BelowRearmSince) >= cfg.RearmDuration {
			st.Alarm.Active = false
			st.Alarm.BelowRearmSince = time.Time{}
			outcome.Rearmed = true
		}
		return outcome, false
	}
	st.Alarm.BelowRearmSince = time.Time{}
	return outcome, false
}

// sendAlarmNotification runs the configured notify command with ONLY the rule,
// rate, and free space (no paths in arguments or alarm env vars).
func sendAlarmNotification(ctx context.Context, cfg Config, baseEnv []string, runner notify.Runner, ratePerMin float64, freeBytes uint64) error {
	if len(cfg.Notify) == 0 || runner == nil {
		return nil
	}
	roundedRate := uint64(math.Round(max(0, ratePerMin)))
	msg := FormatAlarmMessage(ratePerMin, freeBytes)
	vars := []notify.Var{
		{EnvKey: "DISKRECLAIM_RULE", Value: alarmRuleName},
		{EnvKey: "DISKRECLAIM_RATE", Value: FormatBytes(roundedRate) + "/min"},
		{EnvKey: "DISKRECLAIM_FREE", Value: FormatBytes(freeBytes)},
		{EnvKey: "DISKRECLAIM_MESSAGE", Positional: true, Value: msg},
	}
	argv, env := notify.BuildCommand(cfg.Notify, baseEnv, vars)
	nctx, cancel := context.WithTimeout(ctx, cfg.NotifyTimeout)
	defer cancel()
	if err := runner(nctx, argv, env); err != nil {
		return fmt.Errorf("growth alarm notify: %w", err)
	}
	return nil
}
