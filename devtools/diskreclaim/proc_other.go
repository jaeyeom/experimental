//go:build !linux && !darwin

package diskreclaim

import (
	"context"
	"fmt"
)

// ListProcesses fails closed on unsupported platforms.
func ListProcesses(_ context.Context) ([][]string, error) {
	return nil, fmt.Errorf("process listing: diskreclaim supports linux and darwin")
}
