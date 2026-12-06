package slackwatch

import (
	"database/sql"
	"debug/buildinfo"
	"errors"
	"fmt"
	"os"
	"runtime/debug"
	"strings"
	"time"
)

// Server states. serve writes the first three as the connection. ConnStale
// is reported by ReadStatus when the heartbeat is too old.
const (
	ConnConnected    = "connected"
	ConnReconnecting = "reconnecting"
	ConnDown         = "down"
	ConnStale        = "stale"
)

// DefaultHeartbeatInterval is how often serve writes its heartbeat.
const DefaultHeartbeatInterval = time.Minute

// Status is the serve heartbeat row. State and Undelivered are derived:
// WriteStatus counts undelivered notifications and ReadStatus sets State.
type Status struct {
	PID               int       `json:"pid"`
	StartedAt         time.Time `json:"startedAt,omitzero"`
	HeartbeatAt       time.Time `json:"heartbeatAt,omitzero"`
	HeartbeatInterval Duration  `json:"heartbeatInterval"`
	Connection        string    `json:"connection"`
	State             string    `json:"state"`
	LastEventAt       time.Time `json:"lastEventAt,omitzero"`
	LastCatchUpAt     time.Time `json:"lastCatchUpAt,omitzero"`
	LastCatchUpError  string    `json:"lastCatchUpError"`
	LastSweepAt       time.Time `json:"lastSweepAt,omitzero"`
	LastSweepError    string    `json:"lastSweepError"`
	Undelivered       int       `json:"undelivered"`
	// PostMode is post.mode, empty when posting is off. PostingDisabled
	// is why direct or hub posting is disabled. Poster and HubCommand
	// name the remote poster in hub mode. Warnings lists actionable
	// status warnings. Outbox counts the records waiting on someone. The
	// status command fills these.
	PostMode        string       `json:"postMode"`
	PostingDisabled string       `json:"postingDisabled,omitempty"`
	Poster          string       `json:"poster,omitempty"`
	HubCommand      []string     `json:"hubCommand,omitempty"`
	Warnings        []string     `json:"warnings,omitempty"`
	Outbox          OutboxCounts `json:"outbox"`
	// OutboxPoll is the result of serve's last outbox poll, zero when
	// it has not polled.
	OutboxPoll OutboxPoll `json:"outboxPoll,omitzero"`
	// ThreadsDeleted are the watches whose thread catch-up found deleted
	// within DeletedThreadWindow. The status command fills it.
	ThreadsDeleted []Watch `json:"threadsDeleted,omitempty"`
	// BinaryInfo is the build info of the running serve binary, used by
	// doctor to detect a stale daemon.
	BinaryInfo string `json:"binaryInfo,omitempty"`
}

// OutboxPoll is the result of the last outbox poll. LastOK is the time
// of the last successful poll. While polls fail, FailingSince is the
// time of the first failure in a row and LastError the latest error.
type OutboxPoll struct {
	OK           bool      `json:"ok"`
	LastOK       time.Time `json:"lastOk,omitzero"`
	LastError    string    `json:"lastError"`
	FailingSince time.Time `json:"failingSince,omitzero"`
}

// Record applies the result of a poll at now.
func (p *OutboxPoll) Record(now time.Time, err error) {
	if err == nil {
		*p = OutboxPoll{OK: true, LastOK: now}
		return
	}
	if !p.Failing() {
		p.FailingSince = now
	}
	p.OK, p.LastError = false, err.Error()
}

// Failing reports whether the latest poll failed.
func (p OutboxPoll) Failing() bool {
	return !p.OK && !p.FailingSince.IsZero()
}

// Healthy reports whether the server is up with a fresh heartbeat (or
// down in hub mode, where posting runs on the hub), every notification
// was delivered, posting is not disabled, and the latest outbox poll
// did not fail. A reconnecting server is up.
func (st Status) Healthy() bool {
	serverOK := (st.State != ConnDown && st.State != ConnStale) || (st.PostMode == PostModeHub && st.State == ConnDown)
	return serverOK && st.Undelivered == 0 && st.PostingDisabled == "" &&
		!st.OutboxPoll.Failing()
}

// undeliveredQuery counts notifications nobody received. Each failed
// attempt is the end of its chain unless a later attempt for the same
// reply went to the same target (a retry) or to a later attempt number
// (the fallback). The last attempt of a chain counts when it failed.
const undeliveredQuery = `
SELECT COUNT(*) FROM deliveries d WHERE d.delivered = 0
AND NOT EXISTS (SELECT 1 FROM deliveries l WHERE l.id > d.id
	AND l.reply_ts = d.reply_ts AND l.watch_id IS d.watch_id
	AND (l.target = d.target OR l.attempt > d.attempt))`

func unixOrNull(t time.Time) any {
	if t.IsZero() {
		return nil
	}
	return t.Unix()
}

// WriteStatus replaces the heartbeat row with st and the current count
// of undelivered notifications.
func (s *Store) WriteStatus(st Status) error {
	if _, err := s.db.Exec(`UPDATE status SET
	pid = ?, started_at = ?, heartbeat_at = ?, heartbeat_interval = ?, connection = ?,
	last_event_at = ?, last_catchup_at = ?, last_catchup_error = ?,
	last_sweep_at = ?, last_sweep_error = ?,
	outbox_poll_ok = ?, outbox_poll_last_ok = ?, outbox_poll_error = ?, outbox_poll_failing_since = ?,
	binary_info = ?,
	undelivered = (`+undeliveredQuery+`)
WHERE id = 1`,
		st.PID, unixOrNull(st.StartedAt), unixOrNull(st.HeartbeatAt), int64(st.HeartbeatInterval.Duration/time.Second),
		st.Connection, unixOrNull(st.LastEventAt), unixOrNull(st.LastCatchUpAt), st.LastCatchUpError,
		unixOrNull(st.LastSweepAt), st.LastSweepError,
		st.OutboxPoll.OK, unixOrNull(st.OutboxPoll.LastOK), st.OutboxPoll.LastError, unixOrNull(st.OutboxPoll.FailingSince),
		st.BinaryInfo); err != nil {
		return fmt.Errorf("write status: %w", err)
	}
	return nil
}

// ReadStatus reads the heartbeat row. State is the connection, ConnDown
// when serve never ran, or ConnStale when the heartbeat is older than
// twice its interval at now.
func (s *Store) ReadStatus(now time.Time) (Status, error) {
	var st Status
	var pid, started, heartbeat, interval, event, catchUp, sweep, pollOK, failingSince sql.NullInt64
	if err := s.db.QueryRow(`SELECT pid, started_at, heartbeat_at, heartbeat_interval, connection,
	last_event_at, last_catchup_at, last_catchup_error, last_sweep_at, last_sweep_error, undelivered,
	outbox_poll_ok, outbox_poll_last_ok, outbox_poll_error, outbox_poll_failing_since, binary_info
FROM status WHERE id = 1`).Scan(&pid, &started, &heartbeat, &interval, &st.Connection,
		&event, &catchUp, &st.LastCatchUpError, &sweep, &st.LastSweepError, &st.Undelivered,
		&st.OutboxPoll.OK, &pollOK, &st.OutboxPoll.LastError, &failingSince, &st.BinaryInfo); err != nil {
		return Status{}, fmt.Errorf("read status: %w", err)
	}
	st.OutboxPoll.LastOK = unixTime(pollOK)
	st.OutboxPoll.FailingSince = unixTime(failingSince)
	st.PID = int(pid.Int64)
	st.StartedAt = unixTime(started)
	st.HeartbeatAt = unixTime(heartbeat)
	st.HeartbeatInterval = Duration{time.Duration(interval.Int64) * time.Second}
	st.LastEventAt = unixTime(event)
	st.LastCatchUpAt = unixTime(catchUp)
	st.LastSweepAt = unixTime(sweep)
	switch {
	case st.Connection == "" || st.Connection == ConnDown || st.HeartbeatAt.IsZero():
		st.State = ConnDown
	case now.Sub(st.HeartbeatAt) > 2*st.HeartbeatInterval.Duration:
		st.State = ConnStale
	default:
		st.State = st.Connection
	}
	return st, nil
}

// CurrentBinaryInfo returns the running binary's formatted build info,
// or "" when unavailable.
func CurrentBinaryInfo() string {
	info, ok := debug.ReadBuildInfo()
	if !ok || info == nil {
		return ""
	}
	return info.String()
}

// DefaultBinaryReplaced reports whether the running process's executable
// was deleted or replaced on disk compared to selfStat (which may be nil).
func DefaultBinaryReplaced(selfStat os.FileInfo) (bool, error) {
	if target, err := os.Readlink("/proc/self/exe"); err == nil && strings.HasSuffix(target, " (deleted)") {
		return true, nil
	}
	exe, err := os.Executable()
	if err != nil {
		return false, fmt.Errorf("resolve executable: %w", err)
	}
	return BinaryReplacedAt(exe, CurrentBinaryInfo(), selfStat)
}

// BinaryReplacedAt reports whether the binary at exe differs from
// selfInfo or selfStat, or no longer exists on disk.
func BinaryReplacedAt(exe, selfInfo string, selfStat os.FileInfo) (bool, error) {
	diskInfo, err := buildinfo.ReadFile(exe)
	if err != nil {
		if errors.Is(err, os.ErrNotExist) {
			return true, nil
		}
		return false, fmt.Errorf("read binary build info %s: %w", exe, err)
	}
	if selfInfo != "" && diskInfo.String() != selfInfo {
		return true, nil
	}
	if selfStat != nil {
		diskStat, err := os.Stat(exe)
		if err != nil {
			if errors.Is(err, os.ErrNotExist) {
				return true, nil
			}
			return false, fmt.Errorf("stat binary %s: %w", exe, err)
		}
		if !os.SameFile(selfStat, diskStat) {
			return true, nil
		}
	}
	return false, nil
}
