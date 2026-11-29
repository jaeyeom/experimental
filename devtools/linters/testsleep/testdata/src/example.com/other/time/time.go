// Package time is not the standard library's time package.
package time

import stdtime "time"

// Sleep is a different function from time.Sleep.
func Sleep(stdtime.Duration) {}
