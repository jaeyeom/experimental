package diskreclaim

import (
	"context"
	"encoding/json"
	"errors"
	"fmt"
	"io/fs"
	"os"
	"sort"
	"strings"
	"time"

	"github.com/jaeyeom/experimental/devtools/diskwatch"
	"github.com/jaeyeom/experimental/devtools/pkg/notify"
)

// Dependencies groups external side effects for deterministic testing.
type Dependencies struct {
	Stat      diskwatch.StatFS
	ListProcs ProcessLister
	LockCheck func(outputBase string) (bool, error)
	RunCmd    CommandRunner
	RunNotify notify.Runner
	Remove    func(path string) error
	DirSize   func(path string) (uint64, error)
	Now       func() time.Time
	BaseEnv   []string
}

func (d Dependencies) withDefaults() Dependencies {
	if d.Stat == nil {
		d.Stat = diskwatch.Stat
	}
	if d.ListProcs == nil {
		d.ListProcs = ListProcesses
	}
	if d.LockCheck == nil {
		d.LockCheck = IsLockHeld
	}
	if d.RunCmd == nil {
		d.RunCmd = ExecCommand
	}
	if d.RunNotify == nil {
		d.RunNotify = notify.Exec
	}
	if d.Remove == nil {
		d.Remove = RemoveWritable
	}
	if d.DirSize == nil {
		d.DirSize = DirSize
	}
	if d.Now == nil {
		d.Now = time.Now
	}
	return d
}

// RunReport summarizes one `diskreclaim run` pass.
type RunReport struct {
	Mode          string
	DryRun        bool
	Triggered     bool
	FreeBefore    uint64
	FreeAfter     uint64
	BytesFreed    uint64
	EstimatedFree uint64
	RemovedCount  int
	WouldCount    int
	KeptCount     int
	ErrorCount    int
	Entries       []LogEntry
	Alarm         AlarmOutcome
	SummaryLine   string
	NotifyError   string
}

// RunOptions configures a single Run invocation.
type RunOptions struct {
	ForceDryRun bool
	StatePath   string
	LogPath     string
}

// SampleAlarm records one free-space reading and evaluates the always-on
// growth alarm. It persists state atomically under the advisory state lock and
// releases the lock before running the notify command.
func SampleAlarm(ctx context.Context, cfg Config, statePath string, deps Dependencies) (AlarmOutcome, diskwatch.Usage, error) {
	deps = deps.withDefaults()
	usage, err := deps.Stat(cfg.Mount)
	if err != nil {
		return AlarmOutcome{}, diskwatch.Usage{}, fmt.Errorf("stat %s: %w", cfg.Mount, err)
	}
	now := deps.Now().UTC()
	var outcome AlarmOutcome
	var shouldNotify bool
	_, err = UpdateState(statePath, func(st *State) error {
		st.LastRunAt = now
		st.LastFree = usage.Free
		st.LastTotal = usage.Total
		outcome, shouldNotify = EvaluateAlarm(st, now, usage.Free, cfg.Alarm)
		if shouldNotify && len(cfg.Notify) == 0 {
			st.Alarm.Active = true
			st.Alarm.TriggeredAt = now
			st.Alarm.BelowRearmSince = time.Time{}
			st.Alarm.LastNotifyError = ""
		}
		return nil
	})
	if err != nil {
		return AlarmOutcome{}, usage, err
	}
	if !shouldNotify || len(cfg.Notify) == 0 {
		return outcome, usage, nil
	}
	notifyErr := sendAlarmNotification(ctx, cfg, deps.BaseEnv, deps.RunNotify, outcome.RatePerMin, usage.Free)
	_, saveErr := UpdateState(statePath, func(st *State) error {
		if notifyErr != nil {
			st.Alarm.LastNotifyError = notifyErr.Error()
			return nil
		}
		st.Alarm.Active = true
		st.Alarm.TriggeredAt = now
		st.Alarm.BelowRearmSince = time.Time{}
		st.Alarm.LastNotifyError = ""
		return nil
	})
	if notifyErr != nil {
		outcome.NotifyError = notifyErr.Error()
		if saveErr != nil {
			return outcome, usage, errors.Join(notifyErr, saveErr)
		}
		return outcome, usage, notifyErr
	}
	if saveErr != nil {
		return outcome, usage, saveErr
	}
	return outcome, usage, nil
}

// Run executes one reclaim check pass plus the always-on growth alarm.
func Run(ctx context.Context, cfg Config, opts RunOptions, deps Dependencies) (RunReport, error) {
	deps = deps.withDefaults()
	effectiveMode := cfg.Mode
	if opts.ForceDryRun {
		effectiveMode = ModeDryRun
	}
	dryRun := effectiveMode != ModeLive
	report := RunReport{
		Mode:   effectiveMode,
		DryRun: dryRun,
	}

	alarmOutcome, usage, alarmErr := SampleAlarm(ctx, cfg, opts.StatePath, deps)
	report.Alarm = alarmOutcome
	if usage.Total == 0 && alarmErr != nil {
		return report, alarmErr
	}
	report.FreeBefore = usage.Free
	report.FreeAfter = usage.Free
	report.EstimatedFree = usage.Free

	if usage.Free >= cfg.FloorBytes {
		return report, alarmErr
	}
	report.Triggered = true

	st, err := LoadState(opts.StatePath)
	if err != nil {
		return report, errors.Join(alarmErr, err)
	}
	rc := &runContext{
		cfg:       cfg,
		opts:      opts,
		deps:      deps,
		dryRun:    dryRun,
		mode:      effectiveMode,
		report:    &report,
		prCache:   clonePRCache(st.PRCache),
		prUpdates: make(map[string]PRCacheEntry),
		now:       deps.Now().UTC(),
	}

	rc.processPlainCaches()
	rc.processOutputBases(ctx)
	rc.processDiskCache()

	if len(rc.prUpdates) > 0 {
		if _, err := UpdateState(opts.StatePath, func(cur *State) error {
			if cur.PRCache == nil {
				cur.PRCache = make(map[string]PRCacheEntry, len(rc.prUpdates))
			}
			for k, v := range rc.prUpdates {
				cur.PRCache[k] = v
			}
			return nil
		}); err != nil {
			rc.errs = append(rc.errs, err)
		}
	}

	report.SummaryLine = fmt.Sprintf(
		"diskreclaim: mode=%s freed=%s removed=%d kept=%d errors=%d free_before=%s free_after=%s",
		effectiveMode,
		FormatBytes(report.BytesFreed),
		report.RemovedCount,
		report.KeptCount,
		report.ErrorCount,
		FormatBytes(report.FreeBefore),
		FormatBytes(report.FreeAfter),
	)
	if !dryRun && len(cfg.Notify) > 0 {
		if err := sendSummaryNotification(ctx, cfg, deps.BaseEnv, deps.RunNotify, report.SummaryLine); err != nil {
			report.NotifyError = err.Error()
			rc.errs = append(rc.errs, err)
		}
	}
	if alarmErr != nil {
		rc.errs = append(rc.errs, alarmErr)
	}
	return report, errors.Join(rc.errs...)
}

type runContext struct {
	cfg       Config
	opts      RunOptions
	deps      Dependencies
	dryRun    bool
	mode      string
	report    *RunReport
	prCache   map[string]PRCacheEntry
	prUpdates map[string]PRCacheEntry
	now       time.Time
	errs      []error
}

func (r *runContext) reachedTarget() bool {
	if r.dryRun {
		return r.report.EstimatedFree >= r.cfg.TargetBytes
	}
	return r.report.FreeAfter >= r.cfg.TargetBytes
}

func (r *runContext) record(path string, decision Decision, reason string, estimated, freed, before, after uint64) {
	entry := LogEntry{
		Timestamp:      r.now,
		Mode:           r.mode,
		Path:           path,
		Decision:       decision,
		Reason:         reason,
		BytesFreed:     freed,
		EstimatedBytes: estimated,
		FreeBefore:     before,
		FreeAfter:      after,
	}
	r.report.Entries = append(r.report.Entries, entry)
	switch decision {
	case DecisionWouldRemove:
		r.report.WouldCount++
	case DecisionRemoved:
		r.report.RemovedCount++
		r.report.BytesFreed += freed
	case DecisionKeep:
		r.report.KeptCount++
	case DecisionError:
		r.report.ErrorCount++
	}
	if err := AppendLog(r.opts.LogPath, entry); err != nil {
		r.errs = append(r.errs, err)
	}
}

func (r *runContext) removePlainDir(path, reason string) {
	if r.reachedTarget() {
		return
	}
	if unsafe := isUnsafeDeleteTarget(path, r.cfg.Mount, r.cfg.Never); unsafe != "" {
		r.record(path, DecisionKeep, unsafe, 0, 0, r.report.FreeAfter, r.report.FreeAfter)
		return
	}
	info, err := os.Lstat(path)
	if err != nil {
		if errors.Is(err, fs.ErrNotExist) {
			return
		}
		r.record(path, DecisionError, fmt.Sprintf("lstat failed: %v", err), 0, 0, r.report.FreeAfter, r.report.FreeAfter)
		return
	}
	if info.Mode()&fs.ModeSymlink != 0 {
		r.record(path, DecisionKeep, "refusing to remove symlink", 0, 0, r.report.FreeAfter, r.report.FreeAfter)
		return
	}
	size, err := r.deps.DirSize(path)
	if err != nil {
		r.record(path, DecisionError, fmt.Sprintf("size check failed: %v", err), 0, 0, r.report.FreeAfter, r.report.FreeAfter)
		return
	}
	if r.dryRun {
		r.report.EstimatedFree += size
		r.record(path, DecisionWouldRemove, reason, size, 0, r.report.FreeAfter, r.report.FreeAfter)
		return
	}
	before := r.report.FreeAfter
	if err := r.deps.Remove(path); err != nil {
		r.record(path, DecisionError, fmt.Sprintf("remove failed: %v", err), size, 0, before, before)
		r.errs = append(r.errs, fmt.Errorf("remove %s: %w", path, err))
		return
	}
	after, freed := r.refreshFree(before)
	r.record(path, DecisionRemoved, reason, size, freed, before, after)
}

func (r *runContext) refreshFree(before uint64) (uint64, uint64) {
	usage, err := r.deps.Stat(r.cfg.Mount)
	if err != nil {
		r.errs = append(r.errs, fmt.Errorf("stat %s after removal: %w", r.cfg.Mount, err))
		return before, 0
	}
	r.report.FreeAfter = usage.Free
	var freed uint64
	if usage.Free > before {
		freed = usage.Free - before
	}
	return usage.Free, freed
}

func (r *runContext) processPlainCaches() {
	for _, cachePath := range r.cfg.PlainCachePaths() {
		if r.reachedTarget() {
			return
		}
		r.removePlainDir(cachePath, "plain cache")
	}
}

func (r *runContext) processDiskCache() {
	if r.cfg.BazelDiskCache == "" || r.reachedTarget() {
		return
	}
	r.removePlainDir(r.cfg.BazelDiskCache, "bazel disk cache")
}

func (r *runContext) processOutputBases(ctx context.Context) {
	if len(r.cfg.OutputBaseRoots) == 0 || r.reachedTarget() {
		return
	}
	dirs, skipped := DiscoverOutputBases(r.cfg.OutputBaseRoots)
	for _, s := range skipped {
		r.record(s.Path, DecisionKeep, s.Reason, 0, 0, r.report.FreeAfter, r.report.FreeAfter)
	}
	if len(dirs) == 0 {
		return
	}
	procs, err := r.deps.ListProcs(ctx)
	if err != nil {
		for _, dir := range dirs {
			r.record(dir, DecisionKeep, fmt.Sprintf("process check error: %v", err), 0, 0, r.report.FreeAfter, r.report.FreeAfter)
		}
		return
	}
	deps := checkerDeps{lockCheck: r.deps.LockCheck, cmd: r.deps.RunCmd}
	var eligible []OutputBaseCandidate
	for _, dir := range dirs {
		cand, delta := evaluateOutputBase(ctx, r.cfg, dir, procs, r.deps.BaseEnv, r.now, r.prCache, deps)
		for k, v := range delta {
			r.prCache[k] = v
			r.prUpdates[k] = v
		}
		if !cand.Eligible {
			r.record(cand.Path, DecisionKeep, cand.Reason, 0, 0, r.report.FreeAfter, r.report.FreeAfter)
			continue
		}
		size, err := r.deps.DirSize(cand.Path)
		if err != nil {
			r.record(cand.Path, DecisionError, fmt.Sprintf("size check failed: %v", err), 0, 0, r.report.FreeAfter, r.report.FreeAfter)
			continue
		}
		cand.Size = size
		eligible = append(eligible, cand)
	}
	sort.Slice(eligible, func(i, j int) bool {
		if eligible[i].Size != eligible[j].Size {
			return eligible[i].Size > eligible[j].Size
		}
		return eligible[i].Path < eligible[j].Path
	})
	for _, cand := range eligible {
		if r.reachedTarget() {
			return
		}
		r.removeOutputBase(ctx, cand)
	}
}

func (r *runContext) removeOutputBase(ctx context.Context, cand OutputBaseCandidate) {
	if r.dryRun {
		r.report.EstimatedFree += cand.Size
		r.record(cand.Path, DecisionWouldRemove, cand.Reason, cand.Size, 0, r.report.FreeAfter, r.report.FreeAfter)
		return
	}
	locked, err := r.deps.LockCheck(cand.Path)
	if err != nil {
		r.record(cand.Path, DecisionKeep, fmt.Sprintf("lock re-check error: %v", err), cand.Size, 0, r.report.FreeAfter, r.report.FreeAfter)
		return
	}
	if locked {
		r.record(cand.Path, DecisionKeep, "output base lock is held", cand.Size, 0, r.report.FreeAfter, r.report.FreeAfter)
		return
	}
	before := r.report.FreeAfter
	if cand.Orphaned {
		if err := r.deps.Remove(cand.Path); err != nil {
			r.record(cand.Path, DecisionError, fmt.Sprintf("remove orphaned base failed: %v", err), cand.Size, 0, before, before)
			r.errs = append(r.errs, fmt.Errorf("remove %s: %w", cand.Path, err))
			return
		}
		after, freed := r.refreshFree(before)
		r.record(cand.Path, DecisionRemoved, cand.Reason, cand.Size, freed, before, after)
		return
	}
	cctx, cancel := context.WithTimeout(ctx, r.cfg.CommandTimeout)
	defer cancel()
	argv := []string{r.cfg.BazelBin, "--output_base=" + cand.Path, "clean", "--expunge"}
	res := r.deps.RunCmd(cctx, cand.Workspace, argv, r.deps.BaseEnv)
	if res.TimedOut {
		r.record(cand.Path, DecisionError, "bazel clean --expunge timed out", cand.Size, 0, before, before)
		r.errs = append(r.errs, fmt.Errorf("bazel clean --expunge %s timed out", cand.Path))
		return
	}
	if res.Err != nil {
		msg := strings.TrimSpace(string(res.Stderr))
		reason := fmt.Sprintf("bazel clean --expunge failed (exit %d): %v", res.ExitCode, res.Err)
		if msg != "" {
			reason = reason + ": " + msg
		}
		r.record(cand.Path, DecisionError, reason, cand.Size, 0, before, before)
		r.errs = append(r.errs, fmt.Errorf("bazel clean --expunge %s: %w", cand.Path, res.Err))
		return
	}
	after, freed := r.refreshFree(before)
	r.record(cand.Path, DecisionRemoved, cand.Reason, cand.Size, freed, before, after)
}

func sendSummaryNotification(ctx context.Context, cfg Config, baseEnv []string, runner notify.Runner, line string) error {
	if len(cfg.Notify) == 0 || runner == nil {
		return nil
	}
	vars := []notify.Var{
		{EnvKey: "DISKRECLAIM_SUMMARY", Positional: true, Value: line},
	}
	argv, env := notify.BuildCommand(cfg.Notify, baseEnv, vars)
	nctx, cancel := context.WithTimeout(ctx, cfg.NotifyTimeout)
	defer cancel()
	if err := runner(nctx, argv, env); err != nil {
		return fmt.Errorf("summary notify: %w", err)
	}
	return nil
}

func clonePRCache(in map[string]PRCacheEntry) map[string]PRCacheEntry {
	out := make(map[string]PRCacheEntry, len(in))
	for k, v := range in {
		out[k] = v
	}
	return out
}

// StatusReport summarizes current disk state and alarm/cache status without
// invoking gh or workspace check commands.
type StatusReport struct {
	Mode             string    `json:"mode"`
	Mount            string    `json:"mount"`
	FreeBytes        uint64    `json:"freeBytes"`
	TotalBytes       uint64    `json:"totalBytes"`
	FreePct          float64   `json:"freePct"`
	FloorBytes       uint64    `json:"floorBytes"`
	TargetBytes      uint64    `json:"targetBytes"`
	BelowFloor       bool      `json:"belowFloor"`
	AlarmActive      bool      `json:"alarmActive"`
	AlarmRatePerMin  float64   `json:"alarmRatePerMin"`
	AlarmTriggeredAt time.Time `json:"alarmTriggeredAt,omitempty"`
	AlarmNotifyError string    `json:"alarmNotifyError,omitempty"`
	SampleCount      int       `json:"sampleCount"`
	PRCacheCount     int       `json:"prCacheCount"`
	LastRunAt        time.Time `json:"lastRunAt,omitempty"`
	ReadError        string    `json:"readError,omitempty"`
}

// BuildStatus collects live filesystem usage and persisted state into StatusReport.
func BuildStatus(cfg Config, st State, stat diskwatch.StatFS) StatusReport {
	if stat == nil {
		stat = diskwatch.Stat
	}
	rep := StatusReport{
		Mode:             cfg.Mode,
		Mount:            cfg.Mount,
		FloorBytes:       cfg.FloorBytes,
		TargetBytes:      cfg.TargetBytes,
		AlarmActive:      st.Alarm.Active,
		AlarmRatePerMin:  st.Alarm.LastRateBytesPerMin,
		AlarmTriggeredAt: st.Alarm.TriggeredAt,
		AlarmNotifyError: st.Alarm.LastNotifyError,
		SampleCount:      len(st.Samples),
		PRCacheCount:     len(st.PRCache),
		LastRunAt:        st.LastRunAt,
	}
	usage, err := stat(cfg.Mount)
	if err != nil {
		rep.ReadError = err.Error()
		return rep
	}
	rep.FreeBytes = usage.Free
	rep.TotalBytes = usage.Total
	rep.FreePct = diskwatch.FreePct(usage.Free, usage.Total)
	rep.BelowFloor = usage.Free < cfg.FloorBytes
	return rep
}

// FormatStatus renders StatusReport as human-readable text or JSON.
func FormatStatus(rep StatusReport, asJSON bool) (string, error) {
	if asJSON {
		body, err := json.MarshalIndent(rep, "", "  ")
		if err != nil {
			return "", fmt.Errorf("encode status: %w", err)
		}
		return string(body) + "\n", nil
	}
	if rep.ReadError != "" {
		return fmt.Sprintf("%s mode=%s error=%s\n", rep.Mount, rep.Mode, rep.ReadError), nil
	}
	alarmState := "armed"
	if rep.AlarmActive {
		alarmState = "active"
	}
	lastRun := "never"
	if !rep.LastRunAt.IsZero() {
		lastRun = rep.LastRunAt.Format(time.RFC3339)
	}
	var b strings.Builder
	fmt.Fprintf(&b, "%s mode=%s free=%s (%.2f%%) total=%s floor=%s target=%s below-floor=%t\n",
		rep.Mount, rep.Mode, FormatBytes(rep.FreeBytes), rep.FreePct,
		FormatBytes(rep.TotalBytes), FormatBytes(rep.FloorBytes), FormatBytes(rep.TargetBytes),
		rep.BelowFloor)
	fmt.Fprintf(&b, "alarm=%s rate=%s/min samples=%d pr-cache=%d last-run=%s\n",
		alarmState, FormatBytes(uint64(max(0, rep.AlarmRatePerMin))),
		rep.SampleCount, rep.PRCacheCount, lastRun)
	if rep.AlarmNotifyError != "" {
		fmt.Fprintf(&b, "alarm-notify-error=%s\n", rep.AlarmNotifyError)
	}
	return b.String(), nil
}
