package parse

import (
	"fmt"
	"strings"
	"testing"

	"github.com/jaeyeom/experimental/devtools/devcheck/internal/profile"
)

func TestParseLintersJSONAndNoisePrefix(t *testing.T) {
	tests := []struct {
		name     string
		in       Input
		wantTool string
		wantCode string
		wantFile string
		wantLine int
		wantCol  int
		wantSev  profile.Severity
		wantMsg  string
	}{
		{
			name: "golangci-lint v2 with banner",
			in: Input{
				ParserName: "golangci-lint",
				Unit:       "svc",
				Stdout:     "level=warning msg=\"loading config\"\n{\"Issues\":[{\"FromLinter\":\"errcheck\",\"Text\":\"unchecked error\",\"Severity\":\"warning\",\"Pos\":{\"Filename\":\"main.go\",\"Line\":12,\"Column\":4}}]}\n",
			},
			wantTool: "golangci-lint",
			wantCode: "errcheck",
			wantFile: "main.go",
			wantLine: 12,
			wantCol:  4,
			wantSev:  profile.SeverityWarning,
			wantMsg:  "unchecked error",
		},
		{
			name: "unnecessary-interface-assertion-linter",
			in: Input{
				ParserName: "unnecessary-interface-assertion-linter",
				Stdout:     "banner [info]\n[{\"filePath\":\"foo.go\",\"line\":7,\"column\":1,\"severity\":\"error\",\"message\":\"unnecessary assertion\",\"toolName\":\"unnecessary-interface-assertion-linter\"}]",
			},
			wantTool: "unnecessary-interface-assertion-linter",
			wantFile: "foo.go",
			wantLine: 7,
			wantCol:  1,
			wantSev:  profile.SeverityError,
			wantMsg:  "unnecessary assertion",
		},
		{
			name: "ruff",
			in: Input{
				ParserName: "ruff",
				Stdout:     "[note] checking\n[{\"code\":\"F401\",\"message\":\"unused import\",\"filename\":\"app.py\",\"severity\":\"warning\",\"location\":{\"row\":1,\"column\":8},\"end_location\":{\"row\":1,\"column\":10}}]",
			},
			wantTool: "ruff",
			wantCode: "F401",
			wantFile: "app.py",
			wantLine: 1,
			wantCol:  8,
			wantSev:  profile.SeverityWarning,
			wantMsg:  "unused import",
		},
		{
			name: "eslint",
			in: Input{
				ParserName: "eslint",
				Stdout:     "[{\"filePath\":\"src/a.ts\",\"messages\":[{\"ruleId\":\"no-unused-vars\",\"severity\":1,\"message\":\"x is unused\",\"line\":3,\"column\":7,\"endLine\":3,\"endColumn\":8}]}]",
			},
			wantTool: "eslint",
			wantCode: "no-unused-vars",
			wantFile: "src/a.ts",
			wantLine: 3,
			wantCol:  7,
			wantSev:  profile.SeverityWarning,
			wantMsg:  "x is unused",
		},
		{
			name: "biome v2 object path and markup message",
			in: Input{
				ParserName: "biome",
				Stdout:     "{\"diagnostics\":[{\"category\":\"lint/suspicious/noDoubleEquals\",\"severity\":\"error\",\"message\":[{\"content\":\"Use === instead of ==\"}],\"location\":{\"path\":{\"file\":\"src/b.ts\"},\"start\":{\"line\":5,\"column\":9},\"end\":{\"line\":5,\"column\":11}}}]}",
			},
			wantTool: "biome",
			wantCode: "lint/suspicious/noDoubleEquals",
			wantFile: "src/b.ts",
			wantLine: 5,
			wantCol:  9,
			wantSev:  profile.SeverityError,
			wantMsg:  "Use === instead of ==",
		},
		{
			name: "shellcheck",
			in: Input{
				ParserName: "shellcheck",
				Stdout:     "[{\"file\":\"run.sh\",\"line\":10,\"endLine\":10,\"column\":5,\"endColumn\":12,\"level\":\"style\",\"code\":2086,\"message\":\"Double quote.\"}]",
			},
			wantTool: "shellcheck",
			wantCode: "SC2086",
			wantFile: "run.sh",
			wantLine: 10,
			wantCol:  5,
			wantSev:  profile.SeverityHint,
			wantMsg:  "Double quote.",
		},
		{
			name: "buf ndjson with banner",
			in: Input{
				ParserName: "buf",
				Stdout:     "Compiling protos...\n{\"path\":\"api/v1/svc.proto\",\"start_line\":4,\"start_column\":1,\"end_line\":4,\"end_column\":12,\"type\":\"PACKAGE_VERSION_SUFFIX\",\"message\":\"missing version suffix\"}\n",
			},
			wantTool: "buf",
			wantCode: "PACKAGE_VERSION_SUFFIX",
			wantFile: "api/v1/svc.proto",
			wantLine: 4,
			wantCol:  1,
			wantSev:  profile.SeverityError,
			wantMsg:  "missing version suffix",
		},
		{
			name: "cargo clippy json stream",
			in: Input{
				ParserName: "cargo-clippy",
				Stdout: strings.Join([]string{
					`{"reason":"compiler-artifact","package_id":"demo"}`,
					`{"reason":"compiler-message","message":{"message":"aborting due to 1 error","code":null,"level":"error","spans":[]}}`,
					`{"reason":"compiler-message","message":{"message":"needless return","code":{"code":"clippy::needless_return"},"level":"warning","spans":[{"file_name":"src/lib.rs","line_start":1,"line_end":1,"column_start":1,"column_end":2,"is_primary":false},{"file_name":"src/main.rs","line_start":8,"line_end":8,"column_start":5,"column_end":14,"is_primary":true}]}}`,
				}, "\n"),
			},
			wantTool: "cargo-clippy",
			wantCode: "clippy::needless_return",
			wantFile: "src/main.rs",
			wantLine: 8,
			wantCol:  5,
			wantSev:  profile.SeverityWarning,
			wantMsg:  "needless return",
		},
	}

	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			diags := Parse(tc.in)
			if len(diags) != 1 {
				t.Fatalf("got %d diagnostics, want 1: %+v", len(diags), diags)
			}
			d := diags[0]
			if err := d.Validate(); err != nil {
				t.Fatalf("invalid diagnostic: %v (%+v)", err, d)
			}
			if d.Kind != profile.DiagnosticLint || d.Tool != tc.wantTool || d.Code != tc.wantCode ||
				d.File != tc.wantFile || d.Line != tc.wantLine || d.Col != tc.wantCol ||
				d.Severity != tc.wantSev || d.Message != tc.wantMsg {
				t.Fatalf("got %+v, want tool=%s code=%s file=%s:%d:%d sev=%s msg=%q",
					d, tc.wantTool, tc.wantCode, tc.wantFile, tc.wantLine, tc.wantCol, tc.wantSev, tc.wantMsg)
			}
		})
	}
}

func TestParseMalformedDegradesToNil(t *testing.T) {
	for _, tc := range []Input{
		{ParserName: "unknown", Stdout: "anything"},
		{ParserName: "golangci-lint", Stdout: "{broken json"},
		{ParserName: "golangci-lint", Stdout: `{"unrelated": true}`},
		{ParserName: "ruff", Stdout: "not json at all"},
		{ParserName: "eslint", Stdout: `[{"broken`},
		{ParserName: "biome", Stdout: `{"diagnostics": "bad"}`},
		{ParserName: "shellcheck", Stdout: "[]"},
		{ParserName: "buf", Stdout: "plain text error"},
		{ParserName: "cargo-clippy", Stdout: "error: could not compile"},
		{ParserName: "go-test", Stdout: "plain non-json output\nFAIL\n"},
		{ParserName: "format-files", Stderr: "foo.go:1:1: syntax error\n"},
	} {
		if got := Parse(tc); got != nil {
			t.Errorf("Parse(%+v) = %+v, want nil", tc, got)
		}
	}
}

func TestParseTypecheckersAndCompilers(t *testing.T) {
	tests := []struct {
		name     string
		in       Input
		wantKind profile.DiagnosticKind
		wantTool string
		wantFile string
		wantLine int
		wantCol  int
		wantCode string
		wantSev  profile.Severity
		wantMsg  string
	}{
		{
			name: "go-vet",
			in: Input{
				ParserName: "go-vet",
				Kind:       profile.DiagnosticLint,
				Stderr:     "# example.com/pkg\npkg/a.go:14:9: printf: Sprintf call has arguments\n",
			},
			wantKind: profile.DiagnosticLint,
			wantTool: "go-vet",
			wantFile: "pkg/a.go",
			wantLine: 14,
			wantCol:  9,
			wantSev:  profile.SeverityError,
			wantMsg:  "printf: Sprintf call has arguments",
		},
		{
			name: "go-build",
			in: Input{
				ParserName: "go-build",
				Stderr:     "cmd/main.go:3:2: undefined: missingFunc\n",
			},
			wantKind: profile.DiagnosticTypecheck,
			wantTool: "go-build",
			wantFile: "cmd/main.go",
			wantLine: 3,
			wantCol:  2,
			wantSev:  profile.SeverityError,
			wantMsg:  "undefined: missingFunc",
		},
		{
			name: "tsc paren format",
			in: Input{
				ParserName: "tsc",
				Stdout:     "src/index.ts(12,5): error TS2322: Type 'string' is not assignable to type 'number'.\n",
			},
			wantKind: profile.DiagnosticTypecheck,
			wantTool: "tsc",
			wantFile: "src/index.ts",
			wantLine: 12,
			wantCol:  5,
			wantCode: "TS2322",
			wantSev:  profile.SeverityError,
			wantMsg:  "Type 'string' is not assignable to type 'number'.",
		},
		{
			name: "mypy",
			in: Input{
				ParserName: "mypy",
				Stdout:     "\x1b[31mapp.py:21:3: error: Incompatible return value type  [return-value]\x1b[0m\n",
			},
			wantKind: profile.DiagnosticTypecheck,
			wantTool: "mypy",
			wantFile: "app.py",
			wantLine: 21,
			wantCol:  3,
			wantCode: "return-value",
			wantSev:  profile.SeverityError,
			wantMsg:  "Incompatible return value type",
		},
		{
			name: "pyright json converts zero-based positions",
			in: Input{
				ParserName: "pyright",
				Stdout:     `{"generalDiagnostics":[{"file":"app.py","severity":"error","message":"Bad type","rule":"reportArgumentType","range":{"start":{"line":4,"character":2},"end":{"line":4,"character":8}}}]}`,
			},
			wantKind: profile.DiagnosticTypecheck,
			wantTool: "pyright",
			wantFile: "app.py",
			wantLine: 5,
			wantCol:  3,
			wantCode: "reportArgumentType",
			wantSev:  profile.SeverityError,
			wantMsg:  "Bad type",
		},
		{
			name: "pyright text",
			in: Input{
				ParserName: "pyright",
				Stdout:     "/repo/app.py\n  /repo/app.py:9:4 - warning: Unused variable (reportUnusedVariable)\n",
			},
			wantKind: profile.DiagnosticTypecheck,
			wantTool: "pyright",
			wantFile: "/repo/app.py",
			wantLine: 9,
			wantCol:  4,
			wantCode: "reportUnusedVariable",
			wantSev:  profile.SeverityWarning,
			wantMsg:  "Unused variable",
		},
		{
			name: "ty multiline",
			in: Input{
				ParserName: "ty",
				Stderr:     "error[invalid-assignment]: Object of type `str` is not assignable to `int`\n --> src/mod.py:6:5\n",
			},
			wantKind: profile.DiagnosticTypecheck,
			wantTool: "ty",
			wantFile: "src/mod.py",
			wantLine: 6,
			wantCol:  5,
			wantCode: "invalid-assignment",
			wantSev:  profile.SeverityError,
			wantMsg:  "Object of type `str` is not assignable to `int`",
		},
	}

	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			diags := Parse(tc.in)
			if len(diags) != 1 {
				t.Fatalf("got %d diagnostics, want 1: %+v", len(diags), diags)
			}
			d := diags[0]
			if d.Kind != tc.wantKind || d.Tool != tc.wantTool || d.File != tc.wantFile ||
				d.Line != tc.wantLine || d.Col != tc.wantCol || d.Code != tc.wantCode ||
				d.Severity != tc.wantSev || d.Message != tc.wantMsg {
				t.Fatalf("got %+v", d)
			}
		})
	}
}

func TestParseGoTestJSONDropsPassingNoise(t *testing.T) {
	stream := strings.Join([]string{
		`{"Action":"run","Package":"example.com/p","Test":"TestPass"}`,
		`{"Action":"output","Package":"example.com/p","Test":"TestPass","Output":"verbose passing log\n"}`,
		`{"Action":"pass","Package":"example.com/p","Test":"TestPass"}`,
		`{"Action":"run","Package":"example.com/p","Test":"TestFail"}`,
		`{"Action":"output","Package":"example.com/p","Test":"TestFail","Output":"=== RUN   TestFail\n"}`,
		`{"Action":"output","Package":"example.com/p","Test":"TestFail","Output":"    foo_test.go:19: got 2, want 1\n"}`,
		`{"Action":"output","Package":"example.com/p","Test":"TestFail","Output":"--- FAIL: TestFail (0.00s)\n"}`,
		`{"Action":"fail","Package":"example.com/p","Test":"TestFail"}`,
		`{"Action":"fail","Package":"example.com/p"}`,
		`{"Action":"build-output","ImportPath":"example.com/broken","Output":"broken.go:3:1: syntax error\n"}`,
		`{"Action":"build-fail","ImportPath":"example.com/broken"}`,
	}, "\n")

	diags := Parse(Input{ParserName: "go-test", Stdout: stream})
	if len(diags) != 2 {
		t.Fatalf("got %d diagnostics, want 2 (no passing or redundant package fail): %+v", len(diags), diags)
	}
	if diags[0].TestName != "example.com/p.TestFail" || diags[0].File != "foo_test.go" || diags[0].Line != 19 {
		t.Fatalf("unexpected failed test diag: %+v", diags[0])
	}
	if strings.Contains(diags[0].Message, "verbose passing log") || strings.Contains(diags[0].Message, "=== RUN") {
		t.Fatalf("diag retained noise: %+v", diags[0])
	}
	if diags[1].TestName != "example.com/broken" || diags[1].File != "broken.go" || diags[1].Line != 3 {
		t.Fatalf("unexpected build-fail diag: %+v", diags[1])
	}
}

func TestParsePytestJSTestCargoTestAndFormatFiles(t *testing.T) {
	pytestOut := `=================================== FAILURES ===================================
___________________________________ test_add ___________________________________
tests/test_math.py:12: in test_add
    assert 1 + 1 == 3
E   AssertionError: assert 2 == 3
=========================== short test summary info ============================
FAILED tests/test_math.py::test_add - AssertionError: assert 2 == 3
FAILED tests/test_other.py::test_sub
`
	pyDiags := Parse(Input{ParserName: "pytest", Stdout: pytestOut})
	if len(pyDiags) != 2 {
		t.Fatalf("pytest diags = %+v, want 2", pyDiags)
	}
	if pyDiags[0].File != "tests/test_math.py" || pyDiags[0].Line != 12 || pyDiags[0].TestName != "tests/test_math.py::test_add" {
		t.Fatalf("unexpected pytest[0]: %+v", pyDiags[0])
	}

	bunOut := "(fail) math > adds numbers [1.2ms]\nerror: expect(received).toBe(expected)\n  at <anonymous> (src/math.test.ts:14:7)\n"
	bunDiags := Parse(Input{ParserName: "js-test", Tool: "bun-test", Stdout: bunOut})
	if len(bunDiags) != 1 || bunDiags[0].Tool != "bun-test" || bunDiags[0].File != "src/math.test.ts" || bunDiags[0].Line != 14 {
		t.Fatalf("unexpected bun diags: %+v", bunDiags)
	}

	jestOut := "  ● Suite > handles nil\n\n    Expected: \"ok\"\n    at Object.<anonymous> (src/app.test.ts:22:3)\n"
	jestDiags := Parse(Input{ParserName: "js-test", Tool: "jest", Stdout: jestOut})
	if len(jestDiags) != 1 || jestDiags[0].TestName != "Suite > handles nil" || jestDiags[0].File != "src/app.test.ts" {
		t.Fatalf("unexpected jest diags: %+v", jestDiags)
	}

	vitestOut := " FAIL  src/a.test.ts > math > divides\nAssertionError: expected NaN to be 2\n ❯ src/a.test.ts:8:12\n"
	vitestDiags := Parse(Input{ParserName: "js-test", Tool: "vitest", Stdout: vitestOut})
	if len(vitestDiags) != 1 || vitestDiags[0].File != "src/a.test.ts" || vitestDiags[0].Line != 8 {
		t.Fatalf("unexpected vitest diags: %+v", vitestDiags)
	}

	cargoOut := `running 2 tests
test ok_test ... ok
test math::add_fails ... FAILED

failures:

---- math::add_fails stdout ----
thread 'math::add_fails' panicked at src/math.rs:42:9:
assertion failed: 2 == 3

failures:
    math::add_fails

test result: FAILED. 1 passed; 1 failed; 0 ignored
`
	cargoDiags := Parse(Input{ParserName: "cargo-test", Stdout: cargoOut})
	if len(cargoDiags) != 1 || cargoDiags[0].TestName != "math::add_fails" || cargoDiags[0].File != "src/math.rs" || cargoDiags[0].Line != 42 {
		t.Fatalf("unexpected cargo diags: %+v", cargoDiags)
	}

	fmtDiags := Parse(Input{ParserName: "format-files", Tool: "shfmt", Unit: ".", Stdout: "scripts/a.sh\nscripts/b.sh\n"})
	if len(fmtDiags) != 2 || fmtDiags[0].Kind != profile.DiagnosticFormat || !fmtDiags[0].Fixable || fmtDiags[0].Tool != "shfmt" {
		t.Fatalf("unexpected format-files diags: %+v", fmtDiags)
	}
}

func TestExtractFailureExcerptPreservesAnchorsAndTail(t *testing.T) {
	// Output longer than 400 chars (never head-truncated at 400 chars).
	var shortLines []string
	for i := 1; i <= 15; i++ {
		shortLines = append(shortLines, fmt.Sprintf("info line %02d: %s", i, strings.Repeat("x", 40)))
	}
	shortLines = append(shortLines, "FINAL_MARKER: end of short output")
	shortOut := strings.Join(shortLines, "\n")
	if len(shortOut) <= 400 {
		t.Fatalf("expected test fixture > 400 chars, got %d", len(shortOut))
	}
	if got := ExtractFailureExcerpt(shortOut); got != shortOut {
		t.Fatalf("short output under line/char budget should not be truncated:\ngot:  %q\nwant: %q", got, shortOut)
	}

	// Long noisy output with failure anchor in the middle and summary tail.
	var longLines []string
	for i := 1; i <= 80; i++ {
		longLines = append(longLines, fmt.Sprintf("build step %02d ok", i))
	}
	longLines[25] = "context before boom"
	longLines[26] = "panic: nil pointer dereference at worker.go:88"
	longLines[27] = "context after boom"
	longLines[79] = "make: *** [test] Error 2"

	excerpt := ExtractFailureExcerpt(strings.Join(longLines, "\n"))
	for _, want := range []string{"context before boom", "panic: nil pointer dereference", "context after boom", "make: *** [test] Error 2"} {
		if !strings.Contains(excerpt, want) {
			t.Errorf("excerpt missing %q:\n%s", want, excerpt)
		}
	}
	if gotLines := len(strings.Split(excerpt, "\n")); gotLines > maxExcerptLines {
		t.Errorf("excerpt has %d lines, want <= %d:\n%s", gotLines, maxExcerptLines, excerpt)
	}
	if len(excerpt) > maxExcerptChars {
		t.Errorf("excerpt has %d chars, want <= %d", len(excerpt), maxExcerptChars)
	}
}
