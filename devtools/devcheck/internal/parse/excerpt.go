package parse

import (
	"fmt"
	"regexp"
	"strings"
)

const (
	maxExcerptLines      = 30
	maxExcerptChars      = 2000
	excerptContextBefore = 1
	excerptContextAfter  = 1
	excerptTailLines     = 8
)

var (
	excerptAnchorRe   = regexp.MustCompile(`\b(FAIL|FAILED|ERROR|FATAL)\b|panic:|AssertionError|Traceback \(most recent call last\)|^error(\[[^\]]+\])?:|^fatal:`)
	excerptFileLineRe = regexp.MustCompile(`[A-Za-z0-9_./-]+\.[A-Za-z0-9]+:\d+(?::\d+)?:`)
)

// ExtractFailureExcerpt selects high-signal failure anchor lines (with brief
// surrounding context) plus the final tail lines from output, bounded to
// maxExcerptLines lines and maxExcerptChars characters.
func ExtractFailureExcerpt(output string) string {
	cleaned := strings.TrimRight(stripANSI(output), "\r\n")
	if strings.TrimSpace(cleaned) == "" {
		return ""
	}
	lines := strings.Split(cleaned, "\n")
	if len(lines) <= maxExcerptLines && len(cleaned) <= maxExcerptChars {
		return cleaned
	}

	selected := selectExcerptIndices(lines)
	return renderExcerpt(lines, selected)
}

func isExcerptAnchor(line string) bool {
	trimmed := strings.TrimSpace(line)
	if trimmed == "" {
		return false
	}
	return excerptAnchorRe.MatchString(trimmed) || excerptFileLineRe.MatchString(trimmed)
}

func selectExcerptIndices(lines []string) []int {
	n := len(lines)
	tailStart := max(0, n-excerptTailLines)

	chosen := make([]bool, n)
	for i := tailStart; i < n; i++ {
		chosen[i] = true
	}

	if tailStart > 0 {
		marked := markAnchorContext(lines[:tailStart], chosen, maxExcerptLines)
		if !marked {
			// No anchor matched; show as many trailing lines as fit in the budget.
			fallbackStart := max(0, n-(maxExcerptLines-1))
			for i := fallbackStart; i < tailStart; i++ {
				chosen[i] = true
			}
		}
	}

	out := make([]int, 0, maxExcerptLines)
	for i, keep := range chosen {
		if keep {
			out = append(out, i)
		}
	}
	return out
}

func markAnchorContext(lines []string, chosen []bool, limit int) bool {
	selectedCount := 0
	for _, keep := range chosen {
		if keep {
			selectedCount++
		}
	}
	marked := false
	for i, line := range lines {
		if selectedCount >= limit {
			return marked
		}
		if !isExcerptAnchor(line) {
			continue
		}
		marked = true
		start := max(0, i-excerptContextBefore)
		end := min(len(lines)-1, i+excerptContextAfter)
		for j := start; j <= end && selectedCount < limit; j++ {
			if !chosen[j] {
				chosen[j] = true
				selectedCount++
			}
		}
	}
	return marked
}

func renderExcerpt(lines []string, indices []int) string {
	if len(indices) == 0 {
		return ""
	}
	var out []string
	prev := -1
	for _, idx := range indices {
		if prev == -1 && idx > 0 {
			out = append(out, fmt.Sprintf("... (%d earlier lines omitted)", idx))
		} else if prev >= 0 && idx > prev+1 {
			out = append(out, "...")
		}
		out = append(out, lines[idx])
		prev = idx
	}
	if len(out) > maxExcerptLines {
		out = append([]string{"..."}, out[len(out)-(maxExcerptLines-1):]...)
	}
	return boundExcerptChars(out)
}

func boundExcerptChars(lines []string) string {
	result := strings.Join(lines, "\n")
	if len(result) <= maxExcerptChars {
		return result
	}
	// Preserve the trailing lines first so final error summaries stay visible.
	kept := make([]string, 0, len(lines))
	total := 0
	for i := len(lines) - 1; i >= 0; i-- {
		line := lines[i]
		add := len(line)
		if len(kept) > 0 {
			add++
		}
		if total+add > maxExcerptChars && len(kept) > 0 {
			break
		}
		if total+add > maxExcerptChars && len(kept) == 0 {
			line = line[len(line)-maxExcerptChars:]
			add = len(line)
		}
		kept = append(kept, line)
		total += add
	}
	// Reverse kept back into original order.
	for i, j := 0, len(kept)-1; i < j; i, j = i+1, j-1 {
		kept[i], kept[j] = kept[j], kept[i]
	}
	return strings.Join(kept, "\n")
}
