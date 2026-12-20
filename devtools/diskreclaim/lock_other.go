//go:build !linux && !darwin

package diskreclaim

import "fmt"

// IsLockHeld fails closed on unsupported platforms.
func IsLockHeld(outputBase string) (bool, error) {
	return false, fmt.Errorf("lock check for %s: diskreclaim supports linux and darwin", outputBase)
}

func withStateLock(_ string, fn func() error) error {
	return fn()
}
