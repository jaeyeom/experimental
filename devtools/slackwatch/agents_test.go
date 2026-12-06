package slackwatch

import (
	"context"
	"errors"
	"os"
	"path/filepath"
	"reflect"
	"strings"
	"testing"
)

func TestAgentbusNames(t *testing.T) {
	dir := t.TempDir()
	script := filepath.Join(dir, "agentbus")
	body := "#!/bin/sh\necho '[{\"name\":\"alpha\"},{\"name\":\"\"},{\"name\":\"beta\"}]'\n"
	if err := os.WriteFile(script, []byte(body), 0o700); err != nil { //nolint:gosec // G306: the fake agentbus must be executable.
		t.Fatal(err)
	}
	t.Setenv("PATH", dir)
	got, err := AgentbusNames(context.Background())
	if err != nil {
		t.Fatal(err)
	}
	if !reflect.DeepEqual(got, []string{"alpha", "beta"}) {
		t.Errorf("names = %q", got)
	}
}

func TestAgentbusNamesDown(t *testing.T) {
	t.Setenv("PATH", t.TempDir())
	if _, err := AgentbusNames(context.Background()); err == nil {
		t.Fatal("missing agentbus succeeded")
	}
}

func TestParseHeldNames(t *testing.T) {
	tests := []struct {
		name    string
		input   string
		want    []string
		wantErr bool
	}{
		{name: "empty", input: ""},
		{name: "whitespace", input: "  \n\t\n"},
		{name: "raw herdr handle", input: "herdr:local/default/w1:p1\n"},
		{name: "single whoami with when", input: "ops/inbox\nwhen: handling slack\n", want: []string{"ops/inbox"}},
		{name: "single whoami empty when", input: "alpha\nwhen: \n", want: []string{"alpha"}},
		{name: "multiple whoami with when", input: "alpha\nwhen: first\nbeta\nwhen: second\n", want: []string{"alpha", "beta"}},
		{name: "plain lines with duplicates", input: "alpha\nbeta\nalpha\n", want: []string{"alpha", "beta"}},
		{name: "json string array", input: `["alpha", "beta", ""]`, want: []string{"alpha", "beta"}},
		{name: "json empty array", input: `[]`},
		{name: "json object array", input: `[{"name":"alpha","when":"a"},{"name":"beta"}]`, want: []string{"alpha", "beta"}},
		{name: "json object with names", input: `{"handle":"herdr:local/s/p","names":["ops/a","ops/b"]}`, want: []string{"ops/a", "ops/b"}},
		{name: "json object with empty names", input: `{"handle":"herdr:local/s/p","names":[]}`},
		{name: "json object with name objects", input: `{"names":[{"name":"alpha"}]}` + "\n", want: []string{"alpha"}},
		{name: "json object with single name", input: `{"name":"solo"}`, want: []string{"solo"}},
		{name: "invalid json", input: `{broken`, wantErr: true},
		{name: "invalid json array", input: `[123]`, wantErr: true},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			got, err := ParseHeldNames([]byte(tc.input))
			if (err != nil) != tc.wantErr {
				t.Fatalf("ParseHeldNames() error = %v, wantErr %v", err, tc.wantErr)
			}
			if tc.wantErr {
				return
			}
			if len(got) == 0 && len(tc.want) == 0 {
				return
			}
			if !reflect.DeepEqual(got, tc.want) {
				t.Errorf("ParseHeldNames() = %q, want %q", got, tc.want)
			}
		})
	}
}

func TestHeldOwnerNames(t *testing.T) {
	dir := t.TempDir()
	script := filepath.Join(dir, "agentbus")
	body := "#!/bin/sh\nif [ \"$1\" = \"whoami\" ]; then\n  printf 'ops/inbox\\nwhen: testing\\n'\nelse\n  exit 2\nfi\n"
	if err := os.WriteFile(script, []byte(body), 0o700); err != nil { //nolint:gosec // G306: fake binary must be executable.
		t.Fatal(err)
	}
	t.Setenv("PATH", withPathDir(dir))
	got, err := HeldOwnerNames(context.Background(), DefaultOwnerCheckCommand)
	if err != nil {
		t.Fatal(err)
	}
	if !reflect.DeepEqual(got, []string{"ops/inbox"}) {
		t.Errorf("HeldOwnerNames = %q, want [ops/inbox]", got)
	}

	if _, err := HeldOwnerNames(context.Background(), "echo boom >&2; exit 1"); err == nil || !strings.Contains(err.Error(), "boom") {
		t.Errorf("failing command err = %v, want stderr boom", err)
	}
}

func withPathDir(dir string) string {
	cur := os.Getenv("PATH")
	if cur == "" {
		return dir + string(os.PathListSeparator) + "/bin:/usr/bin"
	}
	return dir + string(os.PathListSeparator) + cur
}

func TestResolveOwner(t *testing.T) {
	cfgWithOut := func(stdout string) Config {
		return Config{OwnerCheckCommand: "printf '%s' " + shellQuote(stdout)}
	}

	t.Run("held owner accepted", func(t *testing.T) {
		owner, ok, err := ResolveOwner(context.Background(), cfgWithOut("alpha\nwhen: work\n"), "alpha", true, false, true)
		if err != nil || !ok || owner != "alpha" {
			t.Fatalf("ResolveOwner = (%q, %v, %v)", owner, ok, err)
		}
	})

	t.Run("unheld owner refused with exit 2 error listing held names", func(t *testing.T) {
		_, _, err := ResolveOwner(context.Background(), cfgWithOut("alpha\nwhen: a\nbeta\nwhen: b\n"), "other", true, false, true)
		var refusal *OwnerRefusalError
		if !errors.As(err, &refusal) {
			t.Fatalf("err = %v, want *OwnerRefusalError", err)
		}
		if !strings.Contains(err.Error(), "alpha, beta") {
			t.Errorf("err = %q, want held names alpha, beta", err)
		}
	})

	t.Run("omitted owner defaults to single held name", func(t *testing.T) {
		owner, ok, err := ResolveOwner(context.Background(), cfgWithOut("solo\nwhen: task\n"), "", false, false, true)
		if err != nil || !ok || owner != "solo" {
			t.Fatalf("ResolveOwner = (%q, %v, %v)", owner, ok, err)
		}
	})

	t.Run("omitted owner with zero held names refused", func(t *testing.T) {
		_, _, err := ResolveOwner(context.Background(), cfgWithOut("herdr:local/default/w1:p1\n"), "", false, false, false)
		var refusal *OwnerRefusalError
		if !errors.As(err, &refusal) {
			t.Fatalf("err = %v, want *OwnerRefusalError", err)
		}
	})

	t.Run("omitted owner with multiple held names refused listing names", func(t *testing.T) {
		_, _, err := ResolveOwner(context.Background(), cfgWithOut("alpha\nwhen: a\nbeta\nwhen: b\n"), "", false, false, false)
		var refusal *OwnerRefusalError
		if !errors.As(err, &refusal) {
			t.Fatalf("err = %v, want *OwnerRefusalError", err)
		}
		if !strings.Contains(err.Error(), "alpha, beta") {
			t.Errorf("err = %q, want held names alpha, beta", err)
		}
	})

	t.Run("unchecked requires explicit owner", func(t *testing.T) {
		_, _, err := ResolveOwner(context.Background(), Config{OwnerCheckCommand: "exit 1"}, "", false, true, false)
		var refusal *OwnerRefusalError
		if !errors.As(err, &refusal) {
			t.Fatalf("err = %v, want *OwnerRefusalError", err)
		}
	})

	t.Run("unchecked skips command when owner given", func(t *testing.T) {
		owner, ok, err := ResolveOwner(context.Background(), Config{OwnerCheckCommand: "exit 1"}, "custom", true, true, true)
		if err != nil || !ok || owner != "custom" {
			t.Fatalf("ResolveOwner = (%q, %v, %v)", owner, ok, err)
		}
	})

	t.Run("disabled command behavior for required vs optional", func(t *testing.T) {
		if _, _, err := ResolveOwner(context.Background(), Config{}, "", false, false, true); err == nil {
			t.Fatal("omitted owner with disabled command succeeded when required=true")
		}
		owner, ok, err := ResolveOwner(context.Background(), Config{}, "", false, false, false)
		if err != nil || ok || owner != "" {
			t.Fatalf("ResolveOwner(optional, disabled) = (%q, %v, %v), want (\"\", false, nil)", owner, ok, err)
		}
	})

	t.Run("failing command refuses without OwnerRefusalError", func(t *testing.T) {
		_, _, err := ResolveOwner(context.Background(), Config{OwnerCheckCommand: "exit 1"}, "alpha", true, false, true)
		if err == nil {
			t.Fatal("expected error")
		}
		var refusal *OwnerRefusalError
		if errors.As(err, &refusal) {
			t.Fatalf("command failure returned OwnerRefusalError: %v", err)
		}
	})
}

func shellQuote(s string) string {
	return "'" + strings.ReplaceAll(s, "'", "'\\''") + "'"
}
