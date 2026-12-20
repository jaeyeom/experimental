//go:build linux

package diskreclaim

import (
	"bytes"
	"context"
	"fmt"
	"os"
	"path/filepath"
	"strconv"
)

// ListProcesses reads /proc/<pid>/cmdline for running processes other than self.
func ListProcesses(ctx context.Context) ([][]string, error) {
	entries, err := os.ReadDir("/proc")
	if err != nil {
		return nil, fmt.Errorf("read /proc: %w", err)
	}
	selfPID := os.Getpid()
	var procs [][]string
	for _, entry := range entries {
		if err := ctx.Err(); err != nil {
			return nil, fmt.Errorf("list processes: %w", err)
		}
		pid, err := strconv.Atoi(entry.Name())
		if err != nil || pid == selfPID {
			continue
		}
		cmdlinePath := filepath.Join("/proc", entry.Name(), "cmdline")
		data, err := os.ReadFile(cmdlinePath) //nolint:gosec // G304: procfs entry for numeric PID
		if err != nil {
			// A process may exit between ReadDir and ReadFile, or its cmdline
			// may be unreadable to this user.
			continue
		}
		if len(data) == 0 {
			continue
		}
		argv := splitNulCmdline(data)
		if len(argv) > 0 {
			procs = append(procs, argv)
		}
	}
	return procs, nil
}

func splitNulCmdline(data []byte) []string {
	parts := bytes.Split(data, []byte{0})
	out := make([]string, 0, len(parts))
	for _, part := range parts {
		if len(part) > 0 {
			out = append(out, string(part))
		}
	}
	return out
}
