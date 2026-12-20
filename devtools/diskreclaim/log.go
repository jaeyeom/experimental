package diskreclaim

import (
	"encoding/json"
	"fmt"
	"os"
	"path/filepath"
	"time"
)

// Decision records what diskreclaim decided for a candidate path.
type Decision string

const (
	// DecisionWouldRemove indicates dry-run selected the path for removal.
	DecisionWouldRemove Decision = "would-remove"
	// DecisionRemoved indicates live mode removed the path.
	DecisionRemoved Decision = "removed"
	// DecisionKeep indicates a safety check or policy kept the path.
	DecisionKeep Decision = "keep"
	// DecisionError indicates an error occurred while inspecting or removing the path.
	DecisionError Decision = "error"
)

// LogEntry is one append-only JSONL record written to the diskreclaim log.
type LogEntry struct {
	Timestamp      time.Time `json:"timestamp"`
	Mode           string    `json:"mode"`
	Path           string    `json:"path"`
	Decision       Decision  `json:"decision"`
	Reason         string    `json:"reason"`
	BytesFreed     uint64    `json:"bytesFreed"`
	EstimatedBytes uint64    `json:"estimatedBytes,omitempty"`
	FreeBefore     uint64    `json:"freeBefore"`
	FreeAfter      uint64    `json:"freeAfter"`
}

// AppendLog appends one JSONL entry to logPath, creating parent directories if needed.
func AppendLog(logPath string, entry LogEntry) error {
	if logPath == "" {
		return nil
	}
	if err := os.MkdirAll(filepath.Dir(logPath), 0o700); err != nil {
		return fmt.Errorf("create log dir: %w", err)
	}
	data, err := json.Marshal(entry)
	if err != nil {
		return fmt.Errorf("encode log entry: %w", err)
	}
	data = append(data, '\n')
	f, err := os.OpenFile(logPath, os.O_APPEND|os.O_CREATE|os.O_WRONLY, 0o600) //nolint:gosec // G304: user-specified log path
	if err != nil {
		return fmt.Errorf("open log: %w", err)
	}
	if _, err := f.Write(data); err != nil {
		_ = f.Close()
		return fmt.Errorf("write log: %w", err)
	}
	if err := f.Close(); err != nil {
		return fmt.Errorf("close log: %w", err)
	}
	return nil
}
