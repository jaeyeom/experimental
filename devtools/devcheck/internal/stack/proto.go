package stack

import (
	"time"

	"github.com/jaeyeom/experimental/devtools/devcheck/internal/profile"
	"github.com/jaeyeom/experimental/devtools/devcheck/internal/repo"
)

type protoPlugin struct{}

func (protoPlugin) Name() string { return "proto" }

func (protoPlugin) Detect(idx *repo.Index, _ ToolProber) (Detection, error) {
	protoFiles := collectFilesByExt(idx, []string{".proto"})
	bufYamls := idx.FilesByBase("buf.yaml")
	bufGenYamls := idx.FilesByBase("buf.gen.yaml")
	if len(protoFiles) == 0 && len(bufYamls) == 0 && len(bufGenYamls) == 0 {
		return Detection{}, nil
	}

	unitDirSet := discoverProtoUnitDirs(protoFiles, bufYamls, bufGenYamls)
	unitDirs := sortedKeys(unitDirSet)
	counts := assignFileCounts(protoFiles, unitDirs)

	det := Detection{ConfigFiles: make(map[string]string)}
	if len(bufYamls) > 0 {
		det.ConfigFiles["buf"] = bufYamls[0]
	}
	if len(bufGenYamls) > 0 {
		det.ConfigFiles["buf.gen"] = bufGenYamls[0]
	}
	if len(det.ConfigFiles) == 0 {
		det.ConfigFiles = nil
	}

	for _, dir := range unitDirs {
		unit, tools := buildProtoUnit(idx, dir, counts[dir])
		det.Units = append(det.Units, unit)
		det.Tools = append(det.Tools, tools...)
	}
	return det, nil
}

func discoverProtoUnitDirs(protoFiles, bufYamls, bufGenYamls []string) map[string]struct{} {
	dirs := make(map[string]struct{})
	for _, f := range bufYamls {
		dirs[dirOf(f)] = struct{}{}
	}
	if len(dirs) == 0 {
		for _, f := range bufGenYamls {
			dirs[dirOf(f)] = struct{}{}
		}
	}
	if len(dirs) == 0 {
		dirs[dotRoot] = struct{}{}
		return dirs
	}
	existing := sortedKeys(dirs)
	for _, f := range protoFiles {
		if deepestUnitForFile(f, existing) == "" {
			dirs[dotRoot] = struct{}{}
			break
		}
	}
	return dirs
}

func buildProtoUnit(idx *repo.Index, dir string, fileCount int) (profile.Unit, []ToolSpec) {
	configs := make(map[string]string)
	req := []string{"protobuf"}
	if bufRel := joinRel(dir, "buf.yaml"); idx.HasFile(bufRel) {
		configs["buf.yaml"] = bufRel
		req = append(req, "buf.yaml")
	}
	if genRel := joinRel(dir, "buf.gen.yaml"); idx.HasFile(genRel) {
		configs["buf.gen.yaml"] = genRel
	}
	if len(configs) == 0 {
		configs = nil
	}

	unit := profile.Unit{
		Path: dir,
		Languages: []profile.LanguageStat{
			{Name: "protobuf", FileCount: fileCount},
		},
		Configs: configs,
	}
	exts := []string{".proto"}
	tools := []ToolSpec{
		{
			Name:         "buf-format",
			Phase:        profile.PhaseFormat,
			Language:     "protobuf",
			Command:      "buf",
			CheckArgs:    []string{"format", "--diff", "--exit-code"},
			FixArgs:      []string{"format", "-w"},
			ChangedMode:  ChangedFiles,
			Extensions:   exts,
			TriggerFiles: []string{"buf.yaml", "buf.gen.yaml"},
			Timeout:      30 * time.Second,
			Dir:          dir,
			RequiredBy:   req,
		},
		{
			Name:         "buf-lint",
			Phase:        profile.PhaseLint,
			Language:     "protobuf",
			Command:      "buf",
			CheckArgs:    []string{"lint", "--error-format=json"},
			ChangedMode:  ChangedNone,
			Extensions:   exts,
			TriggerFiles: []string{"buf.yaml"},
			Timeout:      30 * time.Second,
			ParserName:   "buf",
			Dir:          dir,
			RequiredBy:   req,
		},
	}
	return unit, tools
}
