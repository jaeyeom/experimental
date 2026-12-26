package parse

import (
	"encoding/json"
	"regexp"
	"strings"

	"github.com/jaeyeom/experimental/devtools/devcheck/internal/profile"
)

const maxTestOutputLines = 6

var (
	goLocRe        = regexp.MustCompile(`([A-Za-z0-9_./-]+\.go):(\d+)(?::(\d+))?`)
	pytestSumRe    = regexp.MustCompile(`^(FAILED|ERROR)\s+(\S+?)(?:\s+-\s+(.+))?$`)
	pytestHeaderRe = regexp.MustCompile(`^_{3,}\s+(.+?)\s+_{3,}$`)
	pytestLocRe    = regexp.MustCompile(`^([A-Za-z0-9_./-]+\.py):(\d+):\s+(.+)$`)
	jestFailRe     = regexp.MustCompile(`^\s*●\s+(.+)$`)
	vitestFailRe   = regexp.MustCompile(`^\s*FAIL\s+(.+)$`)
	bunFailRe      = regexp.MustCompile(`^\(fail\)\s+(.+?)(?:\s+\[[0-9.]+m?s\])?\s*$`)
	jsLocRe        = regexp.MustCompile(`(?:\(|❯\s+|at\s+)([A-Za-z0-9_./-]+\.(?:[cm]?[jt]sx?)):(\d+):(\d+)`)
	cargoHeaderRe  = regexp.MustCompile(`^----\s+(.+?)\s+stdout\s+----$`)
	cargoPanicRe   = regexp.MustCompile(`panicked at\s+(?:'[^']*',\s*)?([A-Za-z0-9_./-]+\.rs):(\d+):(\d+)`)
	cargoInlineRe  = regexp.MustCompile(`^test\s+(\S+)\s+\.\.\.\s+FAILED$`)
)

func parseTest(in Input) ([]profile.Diagnostic, bool) {
	switch in.ParserName {
	case "go-test":
		return parseGoTestJSON(in.Stdout, in.Stderr), true
	case "pytest":
		return parsePytest(combineOutput(in.Stdout, in.Stderr)), true
	case "js-test":
		tool := in.Tool
		if tool == "" {
			tool = "js-test"
		}
		return parseJSTest(combineOutput(in.Stdout, in.Stderr), tool), true
	case "cargo-test":
		return parseCargoTest(combineOutput(in.Stdout, in.Stderr)), true
	default:
		return nil, false
	}
}

type goTestEvent struct {
	Action     string `json:"Action"`     //nolint:tagliatelle // External go test -json schema.
	Package    string `json:"Package"`    //nolint:tagliatelle // External go test -json schema.
	Test       string `json:"Test"`       //nolint:tagliatelle // External go test -json schema.
	ImportPath string `json:"ImportPath"` //nolint:tagliatelle // External go test -json schema.
	Output     string `json:"Output"`     //nolint:tagliatelle // External go test -json schema.
}

type goTestKey struct {
	pkg  string
	test string
}

type goTestCollector struct {
	sawJSON   bool
	output    map[goTestKey][]string
	buildOut  map[string][]string
	failedPkg map[string]bool
	diags     []profile.Diagnostic
}

func parseGoTestJSON(stdout, stderr string) []profile.Diagnostic {
	c := &goTestCollector{
		output:    make(map[goTestKey][]string),
		buildOut:  make(map[string][]string),
		failedPkg: make(map[string]bool),
	}
	for _, stream := range []string{stdout, stderr} {
		for _, raw := range strings.Split(stripANSI(stream), "\n") {
			c.consumeLine(raw)
		}
	}
	if !c.sawJSON {
		return nil
	}
	return c.diags
}

func (c *goTestCollector) consumeLine(raw string) {
	line := strings.TrimSpace(raw)
	if !strings.HasPrefix(line, "{") {
		return
	}
	var ev goTestEvent
	if json.Unmarshal([]byte(line), &ev) != nil || ev.Action == "" {
		return
	}
	c.sawJSON = true
	switch ev.Action {
	case "output":
		c.recordOutput(ev)
	case "build-output":
		appendBounded(c.buildOut, ev.ImportPath, ev.Output)
	case "pass":
		delete(c.output, goTestKey{pkg: ev.Package, test: ev.Test})
	case "fail":
		c.recordFail(ev)
	case "build-fail":
		c.recordBuildFail(ev)
	}
}

func (c *goTestCollector) recordOutput(ev goTestEvent) {
	text := strings.TrimSpace(ev.Output)
	if isGoTestBoilerplate(text) {
		return
	}
	key := goTestKey{pkg: ev.Package, test: ev.Test}
	appendBounded(c.output, key, text)
}

func (c *goTestCollector) recordFail(ev goTestEvent) {
	key := goTestKey{pkg: ev.Package, test: ev.Test}
	lines := c.output[key]
	delete(c.output, key)
	if ev.Test == "" {
		if c.failedPkg[ev.Package] {
			return
		}
		c.diags = append(c.diags, buildGoTestDiag(ev.Package, "", lines, "package failed"))
		return
	}
	c.failedPkg[ev.Package] = true
	c.diags = append(c.diags, buildGoTestDiag(ev.Package, ev.Test, lines, "test failed"))
}

func (c *goTestCollector) recordBuildFail(ev goTestEvent) {
	target := ev.ImportPath
	if target == "" {
		target = ev.Package
	}
	lines := c.buildOut[ev.ImportPath]
	delete(c.buildOut, ev.ImportPath)
	c.diags = append(c.diags, buildGoTestDiag(target, "", lines, "build failed"))
}

func buildGoTestDiag(pkg, test string, lines []string, fallback string) profile.Diagnostic {
	testName := test
	if pkg != "" && test != "" {
		testName = pkg + "." + test
	} else if testName == "" {
		testName = pkg
	}
	msg := strings.Join(lines, " | ")
	if msg == "" {
		msg = fallback
	}
	d := profile.Diagnostic{
		Kind:     profile.DiagnosticTest,
		Tool:     "go-test",
		TestName: testName,
		Severity: profile.SeverityError,
		Message:  msg,
	}
	for _, line := range lines {
		if m := goLocRe.FindStringSubmatch(line); m != nil {
			d.File = m[1]
			d.Line = atoiZero(m[2])
			d.Col = atoiZero(m[3])
			break
		}
	}
	return d
}

func isGoTestBoilerplate(text string) bool {
	if text == "" {
		return true
	}
	for _, prefix := range []string{"=== RUN", "=== PAUSE", "=== CONT", "--- FAIL:", "--- PASS:", "--- SKIP:", "PASS", "FAIL\t"} {
		if strings.HasPrefix(text, prefix) {
			return true
		}
	}
	return text == "FAIL" || strings.HasPrefix(text, "ok  \t") || strings.HasPrefix(text, "?\t")
}

func appendBounded[K comparable](m map[K][]string, key K, raw string) {
	text := strings.TrimSpace(raw)
	if text == "" || len(m[key]) >= maxTestOutputLines {
		return
	}
	m[key] = append(m[key], text)
}

type pytestDetail struct {
	file string
	line int
	msg  string
}

func parsePytest(output string) []profile.Diagnostic {
	details := parsePytestDetails(output)
	var diags []profile.Diagnostic
	seen := make(map[string]bool)

	for _, raw := range strings.Split(output, "\n") {
		m := pytestSumRe.FindStringSubmatch(strings.TrimSpace(raw))
		if m == nil {
			continue
		}
		nodeID := m[2]
		if !strings.Contains(nodeID, "::") && !strings.HasSuffix(nodeID, ".py") {
			continue
		}
		seen[nodeID] = true
		diags = append(diags, buildPytestDiag(nodeID, strings.TrimSpace(m[3]), details))
	}

	if len(diags) == 0 && len(details) > 0 {
		for name, det := range details {
			if seen[name] {
				continue
			}
			msg := det.msg
			if msg == "" {
				msg = "test failed"
			}
			diags = append(diags, profile.Diagnostic{
				Kind:     profile.DiagnosticTest,
				Tool:     "pytest",
				File:     det.file,
				Line:     det.line,
				TestName: name,
				Severity: profile.SeverityError,
				Message:  msg,
			})
		}
	}
	return diags
}

func buildPytestDiag(nodeID, summaryMsg string, details map[string]pytestDetail) profile.Diagnostic {
	file, _, _ := strings.Cut(nodeID, "::")
	line := 0
	msg := summaryMsg
	shortName := nodeID
	if idx := strings.LastIndex(nodeID, "::"); idx >= 0 {
		shortName = nodeID[idx+2:]
	}
	if det, ok := lookupPytestDetail(details, nodeID, shortName); ok {
		if det.file != "" {
			file = det.file
		}
		line = det.line
		if msg == "" {
			msg = det.msg
		}
	}
	if msg == "" {
		msg = "test failed"
	}
	return profile.Diagnostic{
		Kind:     profile.DiagnosticTest,
		Tool:     "pytest",
		File:     file,
		Line:     line,
		TestName: nodeID,
		Severity: profile.SeverityError,
		Message:  msg,
	}
}

func lookupPytestDetail(details map[string]pytestDetail, nodeID, shortName string) (pytestDetail, bool) {
	if det, ok := details[nodeID]; ok {
		return det, true
	}
	if det, ok := details[shortName]; ok {
		return det, true
	}
	for k, det := range details {
		if strings.HasSuffix(k, "."+shortName) {
			return det, true
		}
	}
	return pytestDetail{}, false
}

func parsePytestDetails(output string) map[string]pytestDetail {
	details := make(map[string]pytestDetail)
	current := ""
	for _, raw := range strings.Split(output, "\n") {
		line := strings.TrimSpace(raw)
		if strings.HasPrefix(line, "=") && strings.Contains(line, "short test summary info") {
			break
		}
		if m := pytestHeaderRe.FindStringSubmatch(line); m != nil {
			current = strings.TrimSpace(m[1])
			details[current] = pytestDetail{}
			continue
		}
		if current == "" {
			continue
		}
		det := details[current]
		if m := pytestLocRe.FindStringSubmatch(line); m != nil && det.file == "" {
			det.file = m[1]
			det.line = atoiZero(m[2])
			if det.msg == "" {
				det.msg = strings.TrimSpace(m[3])
			}
		} else if after, ok := strings.CutPrefix(line, "E   "); ok {
			det.msg = strings.TrimSpace(after)
		}
		details[current] = det
	}
	return details
}

func parseJSTest(output, tool string) []profile.Diagnostic {
	lines := strings.Split(output, "\n")
	var testDiags []profile.Diagnostic
	var fileFails []string
	var cur *profile.Diagnostic

	flush := func() {
		if cur == nil {
			return
		}
		if cur.Message == "" {
			cur.Message = "test failed"
		}
		testDiags = append(testDiags, *cur)
		cur = nil
	}

	for _, raw := range lines {
		line := strings.TrimSpace(raw)
		if name, isTest, ok := matchJSTestHeader(line); ok {
			flush()
			if isTest {
				cur = &profile.Diagnostic{
					Kind:     profile.DiagnosticTest,
					Tool:     tool,
					TestName: name,
					Severity: profile.SeverityError,
				}
			} else {
				fileFails = append(fileFails, name)
			}
			continue
		}
		if cur == nil {
			continue
		}
		populateJSTestDetail(cur, line)
	}
	flush()

	if len(testDiags) > 0 {
		return testDiags
	}
	if len(fileFails) == 0 {
		return nil
	}
	diags := make([]profile.Diagnostic, 0, len(fileFails))
	for _, f := range fileFails {
		diags = append(diags, profile.Diagnostic{
			Kind:     profile.DiagnosticTest,
			Tool:     tool,
			File:     f,
			Severity: profile.SeverityError,
			Message:  "test suite failed",
		})
	}
	return diags
}

func matchJSTestHeader(line string) (string, bool, bool) {
	if m := jestFailRe.FindStringSubmatch(line); m != nil {
		return strings.TrimSpace(m[1]), true, true
	}
	if m := bunFailRe.FindStringSubmatch(line); m != nil {
		return strings.TrimSpace(m[1]), true, true
	}
	if m := vitestFailRe.FindStringSubmatch(line); m != nil {
		target := strings.TrimSpace(m[1])
		if strings.Contains(target, " > ") {
			return target, true, true
		}
		file := strings.Fields(target)[0]
		if file != "" {
			return file, false, true
		}
	}
	return "", false, false
}

func populateJSTestDetail(d *profile.Diagnostic, line string) {
	if line == "" {
		return
	}
	if d.File == "" {
		if m := jsLocRe.FindStringSubmatch(line); m != nil {
			d.File = m[1]
			d.Line = atoiZero(m[2])
			d.Col = atoiZero(m[3])
		}
	}
	if d.Message == "" && isJSAssertionLine(line) {
		d.Message = line
	}
}

func isJSAssertionLine(line string) bool {
	for _, prefix := range []string{"AssertionError", "Error:", "TypeError:", "ReferenceError:", "error:", "Expected:", "expect("} {
		if strings.HasPrefix(line, prefix) {
			return true
		}
	}
	return false
}

type cargoTestDetail struct {
	file string
	line int
	col  int
	msg  string
}

func parseCargoTest(output string) []profile.Diagnostic {
	details := parseCargoTestStdout(output)
	names := parseCargoFailureNames(output)
	if len(names) == 0 {
		for _, raw := range strings.Split(output, "\n") {
			if m := cargoInlineRe.FindStringSubmatch(strings.TrimSpace(raw)); m != nil {
				names = append(names, m[1])
			}
		}
	}
	if len(names) == 0 {
		return nil
	}
	diags := make([]profile.Diagnostic, 0, len(names))
	for _, name := range names {
		det := details[name]
		msg := det.msg
		if msg == "" {
			msg = "test failed"
		}
		diags = append(diags, profile.Diagnostic{
			Kind:     profile.DiagnosticTest,
			Tool:     "cargo-test",
			File:     det.file,
			Line:     det.line,
			Col:      det.col,
			TestName: name,
			Severity: profile.SeverityError,
			Message:  msg,
		})
	}
	return diags
}

func parseCargoTestStdout(output string) map[string]cargoTestDetail {
	details := make(map[string]cargoTestDetail)
	current := ""
	for _, raw := range strings.Split(output, "\n") {
		line := strings.TrimSpace(raw)
		if m := cargoHeaderRe.FindStringSubmatch(line); m != nil {
			current = m[1]
			details[current] = cargoTestDetail{}
			continue
		}
		if line == "failures:" || strings.HasPrefix(line, "test result:") {
			current = ""
			continue
		}
		if current == "" || line == "" {
			continue
		}
		det := details[current]
		if m := cargoPanicRe.FindStringSubmatch(line); m != nil && det.file == "" {
			det.file = m[1]
			det.line = atoiZero(m[2])
			det.col = atoiZero(m[3])
		} else if det.msg == "" && !strings.HasPrefix(line, "note: run with") {
			det.msg = line
		}
		details[current] = det
	}
	return details
}

func parseCargoFailureNames(output string) []string {
	lines := strings.Split(output, "\n")
	lastSection := -1
	for i, raw := range lines {
		if strings.TrimSpace(raw) == "failures:" {
			lastSection = i
		}
	}
	if lastSection < 0 {
		return nil
	}
	var names []string
	for _, raw := range lines[lastSection+1:] {
		line := strings.TrimSpace(raw)
		if line == "" || strings.HasPrefix(line, "test result:") {
			break
		}
		if strings.HasPrefix(line, "----") || strings.Contains(line, " ") {
			continue
		}
		names = append(names, line)
	}
	return names
}
