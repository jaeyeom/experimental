//go:build darwin

package diskreclaim

import (
	"context"
	"fmt"
	"os"
	"os/exec"
	"strconv"
	"strings"
)

// ListProcesses runs ps on macOS and returns command lines for processes other than self.
func ListProcesses(ctx context.Context) ([][]string, error) {
	cmd := exec.CommandContext(ctx, "ps", "-axww", "-o", "pid=,args=")
	out, err := cmd.Output()
	if err != nil {
		return nil, fmt.Errorf("list processes via ps: %w", err)
	}
	return parsePSOutput(string(out), os.Getpid()), nil
}

func parsePSOutput(out string, selfPID int) [][]string {
	var procs [][]string
	for _, line := range strings.Split(out, "\n") {
		trimmed := strings.TrimSpace(line)
		if trimmed == "" {
			continue
		}
		pidStr, rest, ok := strings.Cut(trimmed, " ")
		if !ok {
			continue
		}
		pid, err := strconv.Atoi(strings.TrimSpace(pidStr))
		if err != nil || pid == selfPID {
			continue
		}
		fields := strings.Fields(rest)
		if len(fields) > 0 {
			procs = append(procs, fields)
		}
	}
	return procs
}
