package main

import (
	"errors"
	"fmt"
	"io/fs"
	"os"

	"github.com/chorong-sh/chorong/pkg/toolcli"
	"github.com/jaeyeom/experimental/devtools/diskreclaim"
)

func newDiskreclaimTool() toolcli.Tool {
	return toolcli.Tool{
		Name:        "diskreclaim",
		ModulePath:  "github.com/jaeyeom/experimental",
		MainPackage: "github.com/jaeyeom/experimental/devtools/diskreclaim/cmd/diskreclaim",
		SkillText:   skillText,
		ConfigPath: func() (string, bool) {
			paths, err := diskreclaim.LocatePaths(os.Environ())
			if err != nil {
				return "", false
			}
			return paths.ConfigFile, paths.ConfigFile != ""
		},
		CheckConfig: func() error {
			paths, err := diskreclaim.LocatePaths(os.Environ())
			if err != nil {
				return fmt.Errorf("locate diskreclaim paths: %w", err)
			}
			home := os.Getenv("HOME")
			if _, err := diskreclaim.LoadConfig(paths.ConfigFile, home); err != nil && !errors.Is(err, fs.ErrNotExist) {
				return fmt.Errorf("load diskreclaim config: %w", err)
			}
			return nil
		},
	}
}
