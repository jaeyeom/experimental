package main

import "testing"

func TestUIRefusesBadProfileAndTab(t *testing.T) {
	_, env := setupTestCLI(t)
	cases := []struct {
		name    string
		profile string
		args    []string
	}{
		{"ui unknown profile", "nope", []string{"ui"}},
		{"ui missing profile", "", []string{"ui"}},
		{"browse unknown profile", "nope", []string{"browse"}},
		{"triage ui unknown profile", "nope", []string{"triage", "ui"}},
		{"bad tab", "admin", []string{"ui", "--tab", "bogus"}},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			e := map[string]string{}
			for k, v := range env {
				e[k] = v
			}
			e["MEMSTORE_PROFILE"] = tc.profile
			if code, _, errOut := runCLI(e, tc.args...); code != exitUsage {
				t.Fatalf("exit=%d, want %d (stderr=%s)", code, exitUsage, errOut)
			}
		})
	}
}
