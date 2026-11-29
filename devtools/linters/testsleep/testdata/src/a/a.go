// Package a holds testsleep fixtures. Non-test files are out of scope.
package a

import "time"

// Backoff sleeps in production code, which testsleep does not check.
func Backoff() { time.Sleep(time.Second) }
