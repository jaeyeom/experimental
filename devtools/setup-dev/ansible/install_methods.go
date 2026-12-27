package main

import (
	"sort"
	"strings"
)

// indent adds the specified number of spaces to the beginning of each line
// in the given string, useful for adjusting YAML indentation levels.
func indent(s string, spaces int) string {
	prefix := strings.Repeat(" ", spaces)
	lines := strings.Split(s, "\n")
	for i, line := range lines {
		if line != "" {
			lines[i] = prefix + line
		}
	}
	return strings.Join(lines, "\n")
}

// stripBlockAndIndent removes a leading task name and "block:" lines if present,
// then indents the remaining content. This is useful for RenderBlockInstallTask
// implementations where the template already provides the "block:" keyword.
func stripBlockAndIndent(s string, spaces int) string {
	lines := strings.Split(s, "\n")
	startIdx := 0

	// Check if first line is a task name (starts with "    - name:")
	if len(lines) > 0 && strings.HasPrefix(strings.TrimSpace(lines[0]), "- name:") {
		startIdx = 1
	}

	// Check if next line contains just whitespace + "block:"
	if startIdx < len(lines) && strings.TrimSpace(lines[startIdx]) == "block:" {
		startIdx++
	}

	// Rejoin and indent the remaining lines
	remaining := strings.Join(lines[startIdx:], "\n")
	return indent(remaining, spaces)
}

// PackageInstallMethod handles installation via system package managers
// like apt, yum, dnf, etc. on Linux distributions.
type PackageInstallMethod struct {
	Name string
}

func (p PackageInstallMethod) GetMethodType() string {
	return "package"
}

func (p PackageInstallMethod) GetImports() []Import {
	return nil
}

func (p PackageInstallMethod) RenderSetupTasks(_ string) string {
	return ""
}

func (p PackageInstallMethod) RenderInstallTask(command string) string {
	return `      block:
        - name: Check if ` + command + ` is installed
          shell: command -v ` + command + `
          changed_when: False
      rescue:
        - name: Install ` + command + ` on non-Termux, non-MacOS systems
          package:
            name: ` + p.Name + `
            state: present
          become: yes`
}

func (p PackageInstallMethod) RenderBlockInstallTask(command string) string {
	return stripBlockAndIndent(p.RenderInstallTask(command), 0)
}

// BrewInstallMethod handles installation via Homebrew on macOS.
// Supports taps for third-party repositories and installation options.
type BrewInstallMethod struct {
	Name    string
	Tap     string
	Options []string
}

func (b BrewInstallMethod) GetMethodType() string {
	return "brew"
}

func (b BrewInstallMethod) GetImports() []Import {
	return nil
}

func (b BrewInstallMethod) RenderSetupTasks(command string) string {
	if b.Tap == "" {
		return ""
	}
	return `    - name: Tap ` + b.Tap + ` for ` + command + `
      community.general.homebrew_tap:
        name: ` + b.Tap + `
        state: present
      when: ansible_facts['os_family'] == "Darwin" and not (setup_dev_offline | default(false) | bool)

`
}

func (b BrewInstallMethod) RenderInstallTask(command string) string {
	task := `      block:
        - name: Check if ` + command + ` is installed
          shell: command -v ` + command + `
          changed_when: False
      rescue:
        - name: Install ` + command + ` on MacOS
          community.general.homebrew:
            name: ` + b.Name + `
            state: present`
	if len(b.Options) > 0 {
		task += `
            install_options:`
		for _, opt := range b.Options {
			task += `
              - ` + opt
		}
	}
	return task
}

func (b BrewInstallMethod) RenderBlockInstallTask(command string) string {
	return stripBlockAndIndent(b.RenderInstallTask(command), 0)
}

// BrewCaskInstallMethod handles installation via Homebrew cask on macOS.
// Casks are used for GUI applications and larger software bundles.
type BrewCaskInstallMethod struct {
	Name string
	// CheckCommand exits 0 when the app is already installed. Empty means
	// `command -v <command>`. Set this when a drag-install leaves an .app
	// bundle that is not on PATH.
	CheckCommand string
	// Sudo marks a cask whose installer (such as a .pkg) invokes sudo.
	// When true, renders sudo_password so callers passing
	// ansible_become_password work directly, and lets ensure.sh detect that
	// a macOS SUDO_ASKPASS helper is needed.
	Sudo bool
}

func (b BrewCaskInstallMethod) GetMethodType() string {
	return "brew-cask"
}

func (b BrewCaskInstallMethod) GetImports() []Import {
	return nil
}

func (b BrewCaskInstallMethod) RenderSetupTasks(_ string) string {
	return ""
}

func (b BrewCaskInstallMethod) checkCommand(command string) string {
	if b.CheckCommand != "" {
		return b.CheckCommand
	}
	return "command -v " + command
}

func (b BrewCaskInstallMethod) RenderInstallTask(command string) string {
	task := `      block:
        - name: Check if ` + command + ` is installed
          shell: ` + b.checkCommand(command) + `
          changed_when: False
      rescue:
        - name: Install ` + command + ` on MacOS via cask
          community.general.homebrew_cask:
            name: ` + b.Name + `
            state: present`
	if b.Sudo {
		task += `
            sudo_password: "{{ ansible_become_password | default(omit, true) }}"`
	}
	return task
}

func (b BrewCaskInstallMethod) RenderBlockInstallTask(command string) string {
	return stripBlockAndIndent(b.RenderInstallTask(command), 0)
}

// TermuxPkgInstallMethod handles installation via the pkg command on Termux.
type TermuxPkgInstallMethod struct {
	Name string
}

func (t TermuxPkgInstallMethod) GetMethodType() string {
	return "termux-pkg"
}

func (t TermuxPkgInstallMethod) GetImports() []Import {
	return nil
}

func (t TermuxPkgInstallMethod) RenderSetupTasks(_ string) string {
	return ""
}

func (t TermuxPkgInstallMethod) RenderInstallTask(command string) string {
	return `      block:
        - name: Check if ` + command + ` is installed
          shell: command -v ` + command + `
          changed_when: False
      rescue:
        - name: Install ` + command + ` on Termux
          command: pkg install -y ` + t.Name
}

func (t TermuxPkgInstallMethod) RenderBlockInstallTask(command string) string {
	return stripBlockAndIndent(t.RenderInstallTask(command), 0)
}

// PipInstallMethod handles installation via Python pip.
type PipInstallMethod struct {
	Name string
}

func (p PipInstallMethod) GetMethodType() string {
	return "pip"
}

func (p PipInstallMethod) GetImports() []Import {
	return nil
}

func (p PipInstallMethod) RenderSetupTasks(_ string) string {
	return ""
}

func (p PipInstallMethod) RenderInstallTask(command string) string {
	return `    - name: Ensure if ` + command + ` is installed
      ansible.builtin.pip:
        name: ` + p.Name + `
        state: "{{ 'present' if (setup_dev_offline | default(false) | bool) else 'latest' }}"`
}

func (p PipInstallMethod) RenderBlockInstallTask(command string) string {
	return indent(p.RenderInstallTask(command), 4)
}

// GoInstallMethod handles installation via 'go install' command.
// Includes version checking and upgrade logic for Go modules.
type GoInstallMethod struct {
	PkgPath string
}

func (g GoInstallMethod) GetMethodType() string {
	return "go"
}

func (g GoInstallMethod) GetImports() []Import {
	return []Import{{Playbook: "setup-user-go-bin-directory"}}
}

func (g GoInstallMethod) RenderSetupTasks(_ string) string {
	return ""
}

const (
	experimentalModule = "github.com/jaeyeom/experimental"
	chorongModule      = "github.com/chorong-sh/chorong"
)

type repoModuleSpec struct {
	modulePath string
	refVar     string
	defaultRef string
}

var repoModuleSpecs = []repoModuleSpec{
	{
		modulePath: experimentalModule,
		refVar:     "experimental_ref",
		defaultRef: "main",
	},
	{
		modulePath: chorongModule,
		refVar:     "chorong_ref",
		defaultRef: "latest",
	},
}

func (g GoInstallMethod) repoModule() (repoModuleSpec, bool) {
	pkg, _, _ := strings.Cut(g.PkgPath, "@")
	for _, spec := range repoModuleSpecs {
		if pkg == spec.modulePath || strings.HasPrefix(pkg, spec.modulePath+"/") {
			return spec, true
		}
	}
	return repoModuleSpec{}, false
}

func (g GoInstallMethod) isExperimental() bool {
	spec, ok := g.repoModule()
	return ok && spec.modulePath == experimentalModule
}

// targetParts returns the package path without "@ref" and the target ref
// string/expression used by both `go list -m` and `go install`.
func (g GoInstallMethod) targetParts() (pkg, ref string) {
	pkg, rawRef, ok := strings.Cut(g.PkgPath, "@")
	if !ok || rawRef == "" {
		rawRef = "latest"
	}
	if spec, isRepo := g.repoModule(); isRepo {
		if spec.modulePath == experimentalModule && rawRef == "latest" {
			rawRef = spec.defaultRef
		}
		return pkg, "{{ " + spec.refVar + " | default('" + rawRef + "') }}"
	}
	return pkg, rawRef
}

// targetModule returns the expected Go module path for repo tools, or
// the configured package path for third-party tools (whose Go module boundary
// may be an ancestor of PkgPath).
func (g GoInstallMethod) targetModule() string {
	if spec, isRepo := g.repoModule(); isRepo {
		return spec.modulePath
	}
	pkg, _, _ := strings.Cut(g.PkgPath, "@")
	return pkg
}

func (g GoInstallMethod) RenderInstallTask(command string) string {
	commandID := strings.ReplaceAll(command, "-", "_")
	pkg, ref := g.targetParts()
	targetMod := g.targetModule()
	listMod := "{{ " + commandID + "_module_path }}"
	if _, isRepo := g.repoModule(); isRepo {
		listMod = targetMod
	}
	return `    - name: Check if ` + command + ` is installed
      shell: go version -m $(command -v ` + command + `) | grep '^\s*mod\s'
      register: ` + commandID + `_installed
      ignore_errors: yes
      changed_when: False

    - name: Extract ` + command + ` version
      block:
        - name: Set ` + command + ` facts
          set_fact:
            ` + commandID + `_module_path: "{{ ` + commandID + `_installed.stdout.split()[1] }}"
            ` + commandID + `_module_version: "{{ ` + commandID + `_installed.stdout.split()[2] }}"
        - name: Determine the latest ` + command + ` version
          command: go list -m -f "{{ '{{' }}.Version {{ '}}' }}" "` + listMod + `@` + ref + `"
          register: ` + commandID + `_latest
          ignore_errors: yes
          changed_when: False
          when: >-
            not (setup_dev_offline | default(false) | bool) and
            ` + commandID + `_module_path | length > 0 and
            (` + commandID + `_module_path == '` + targetMod + `' or
            '` + targetMod + `'.startswith(` + commandID + `_module_path ~ '/'))

        - name: Debug module path and version
          debug:
            msg: "{{ ` + commandID + `_module_path }} {{ ` + commandID + `_module_version }} => {{ ((` + commandID + `_latest | default({})).stdout | default('')) | trim }}"
      rescue:
        - name: Clear ` + command + ` facts
          set_fact:
            ` + commandID + `_module_path: ""
            ` + commandID + `_module_version: ""

    - name: Get ` + command + ` build Go version
      shell: go version -m $(command -v ` + command + `) 2>/dev/null | head -1 | awk '{print $2}'
      register: ` + commandID + `_build_go
      ignore_errors: yes
      changed_when: false

    - name: Compare ` + command + ` installed and target versions
      ansible.builtin.command:
        argv:
          - python3
          - "{{ playbook_dir }}/go_version_compare.py"
          - "{{ ` + commandID + `_module_version | default('') }}"
          - "{{ ((` + commandID + `_latest | default({})).stdout | default('')) | trim }}"
          - "{{ ` + commandID + `_build_go.stdout | default('') | trim }}"
          - "{{ go_toolchain_version | default('') | trim }}"
          - --installed-module
          - "{{ ` + commandID + `_module_path | default('') | trim }}"
          - --target-module
          - ` + targetMod + `
      register: ` + commandID + `_version_check
      changed_when: false
      check_mode: false
      when: not ((setup_dev_offline | default(false) | bool) and ` + commandID + `_installed.rc == 0)

    - name: Skip ` + command + ` upgrade when target is not newer
      ansible.builtin.debug:
        msg: "Skipping ` + command + `: {{ (` + commandID + `_version_check.stdout | from_json).reason }}"
      when: >-
        not ((setup_dev_offline | default(false) | bool) and ` + commandID + `_installed.rc == 0) and
        (` + commandID + `_version_check.stdout | from_json).action in ['skip_older', 'skip_unresolved']

    - name: Upgrade ` + command + `
      command: go install ` + pkg + `@` + ref + `
      register: ` + commandID + `_upgrade
      until: ` + commandID + `_upgrade is succeeded
      retries: 3
      delay: 30
      when: >-
        (not (setup_dev_offline | default(false) | bool) or ` + commandID + `_installed.rc != 0) and
        (` + commandID + `_version_check.stdout | from_json).action == 'install'`
}

func (g GoInstallMethod) RenderBlockInstallTask(command string) string {
	return indent(g.RenderInstallTask(command), 4)
}

// RustupComponentMethod handles installation of Rust components via rustup.
// Components like clippy, rustfmt, and rust-analyzer are installed this way.
// Upgrades are handled by `rustup update` in ensure.sh, so this only checks
// if the component is installed.
type RustupComponentMethod struct {
	Name string
}

func (r RustupComponentMethod) GetMethodType() string {
	return "rustup-component"
}

func (r RustupComponentMethod) GetImports() []Import {
	return []Import{{Playbook: "setup-cargo"}}
}

func (r RustupComponentMethod) RenderSetupTasks(_ string) string {
	return ""
}

func (r RustupComponentMethod) RenderInstallTask(command string) string {
	commandID := strings.ReplaceAll(command, "-", "_")
	return `    - name: Check if ` + command + ` is installed
      shell: command -v ` + command + `
      register: ` + commandID + `_installed
      ignore_errors: yes
      changed_when: False
      environment:
        PATH: "{{ ansible_facts['env']['HOME'] }}/.cargo/bin:{{ ansible_facts['env']['PATH'] }}"

    - name: Install ` + r.Name + ` component via rustup
      command: rustup component add ` + r.Name + `
      when: ` + commandID + `_installed.rc != 0
      environment:
        PATH: "{{ ansible_facts['env']['HOME'] }}/.cargo/bin:{{ ansible_facts['env']['PATH'] }}"`
}

func (r RustupComponentMethod) RenderBlockInstallTask(command string) string {
	return indent(r.RenderInstallTask(command), 4)
}

// CargoInstallMethod handles installation via Rust cargo command.
// Includes update logic using cargo-install-update.
type CargoInstallMethod struct {
	Name   string
	Git    string
	Locked bool
}

func (c CargoInstallMethod) GetMethodType() string {
	return "cargo"
}

func (c CargoInstallMethod) GetImports() []Import {
	return []Import{
		{Playbook: "setup-cargo"},
		{Playbook: "cargo-install-update"},
	}
}

func (c CargoInstallMethod) RenderSetupTasks(_ string) string {
	return ""
}

func (c CargoInstallMethod) RenderInstallTask(command string) string {
	commandID := strings.ReplaceAll(command, "-", "_")
	lockFlag := ""
	if c.Locked {
		lockFlag = "--locked "
	}
	installCmd := "cargo install " + lockFlag + c.Name
	updateCmd := "cargo install-update " + lockFlag + c.Name
	if c.Git != "" {
		installCmd = "cargo install " + lockFlag + "--git " + c.Git
		updateCmd = "cargo install-update " + lockFlag + "-g " + c.Name
	}
	task := `    - name: Check if ` + command + ` is installed
      shell: command -v ` + command + `
      register: ` + commandID + `_installed
      ignore_errors: yes
      changed_when: False
      environment:
        PATH: "{{ ansible_facts['env']['HOME'] }}/.cargo/bin:{{ ansible_facts['env']['PATH'] }}"

    - name: Install ` + command + ` using Cargo
      command: ` + installCmd + `
      when: ` + commandID + `_installed.rc != 0
      vars:
        cargo_base_env:
          PATH: "{{ ansible_facts['env']['HOME'] }}/.cargo/bin:{{ ansible_facts['env']['PATH'] }}"
        cargo_termux_env:
          CARGO_BUILD_JOBS: "1"
      environment: "{{ cargo_base_env | combine(cargo_termux_env if ansible_facts['env']['TERMUX_VERSION'] is defined else {}) }}"

    - name: Update ` + command + ` to latest version
      command: ` + updateCmd + `
      register: ` + commandID + `_update_result
      changed_when: "` + commandID + `_update_result.stdout is search('Overall updated [1-9]')"
      when: ` + commandID + `_installed.rc == 0 and not (setup_dev_offline | default(false) | bool)
      vars:
        cargo_base_env:
          PATH: "{{ ansible_facts['env']['HOME'] }}/.cargo/bin:{{ ansible_facts['env']['PATH'] }}"
        cargo_termux_env:
          CARGO_BUILD_JOBS: "1"
      environment: "{{ cargo_base_env | combine(cargo_termux_env if ansible_facts['env']['TERMUX_VERSION'] is defined else {}) }}"`

	return task
}

func (c CargoInstallMethod) RenderBlockInstallTask(command string) string {
	return indent(c.RenderInstallTask(command), 4)
}

// NpmInstallMethod handles installation via Node.js npm command.
type NpmInstallMethod struct {
	Name        string
	InstallArgs []string
}

func (n NpmInstallMethod) GetMethodType() string {
	return "npm"
}

func (n NpmInstallMethod) GetImports() []Import {
	return []Import{{Playbook: "setup-npm"}}
}

func (n NpmInstallMethod) RenderSetupTasks(_ string) string {
	return ""
}

func (n NpmInstallMethod) RenderInstallTask(command string) string {
	commandID := strings.ReplaceAll(command, "-", "_")
	installArgs := ""
	if len(n.InstallArgs) > 0 {
		installArgs = " " + strings.Join(n.InstallArgs, " ")
	}
	return `    - name: Check if ` + command + ` is installed
      shell: command -v ` + command + `
      register: ` + commandID + `_installed
      ignore_errors: yes
      changed_when: False

    - name: Install ` + command + ` using npm
      command: npm install -g ` + n.Name + installArgs + `
      when: ` + commandID + `_installed.rc != 0`
}

func (n NpmInstallMethod) RenderBlockInstallTask(command string) string {
	return indent(n.RenderInstallTask(command), 4)
}

// NvmInstallMethod handles installation via npm through nvm.
// This provides an alternative to NpmInstallMethod for packages that need
// newer Node.js versions or better separation between system and development environments.
type NvmInstallMethod struct {
	Name string
}

func (n NvmInstallMethod) GetMethodType() string {
	return "nvm"
}

func (n NvmInstallMethod) GetImports() []Import {
	return []Import{{Playbook: "setup-nvm"}}
}

func (n NvmInstallMethod) RenderSetupTasks(_ string) string {
	return ""
}

func (n NvmInstallMethod) RenderInstallTask(command string) string {
	commandID := strings.ReplaceAll(command, "-", "_")
	return `    - name: Check if ` + command + ` is installed
      shell: command -v ` + command + `
      register: ` + commandID + `_installed
      ignore_errors: yes
      changed_when: False

    - name: Install ` + command + ` using npm through nvm
      shell: |
        export NVM_DIR="{{ detected_nvm_dir }}"
        [ -s "$NVM_DIR/nvm.sh" ] && . "$NVM_DIR/nvm.sh" \
          && nvm use --delete-prefix default --silent \
          && npm install -g ` + n.Name + `
      when: ` + commandID + `_installed.rc != 0`
}

func (n NvmInstallMethod) RenderBlockInstallTask(command string) string {
	return indent(n.RenderInstallTask(command), 4)
}

// UvInstallMethod handles installation via uv tool command.
type UvInstallMethod struct {
	Name string
}

func (u UvInstallMethod) GetMethodType() string {
	return "uv"
}

func (u UvInstallMethod) GetImports() []Import {
	return []Import{{Playbook: "uv"}}
}

func (u UvInstallMethod) RenderSetupTasks(_ string) string {
	return ""
}

func (u UvInstallMethod) RenderInstallTask(command string) string {
	return `    - name: Ensure ` + command + ` is installed with uv
      shell: uv tool install ` + u.Name + `
      args:
        creates: ~/.local/bin/` + command
}

func (u UvInstallMethod) RenderBlockInstallTask(command string) string {
	return indent(u.RenderInstallTask(command), 4)
}

// UbuntuPkgInstallMethod handles Ubuntu-specific package installation
// with PPA (Personal Package Archive) support.
type UbuntuPkgInstallMethod struct {
	Name string
	PPA  string
}

func (u UbuntuPkgInstallMethod) GetMethodType() string {
	return "ubuntu"
}

func (u UbuntuPkgInstallMethod) GetImports() []Import {
	return nil
}

func (u UbuntuPkgInstallMethod) RenderSetupTasks(command string) string {
	if u.PPA == "" {
		return ""
	}
	return `    - name: Ensure ` + command + ` PPA is present in Ubuntu
      apt_repository:
        repo: "` + u.PPA + `"
        state: present
        update_cache: "{{ not (setup_dev_offline | default(false) | bool) }}"
      when: ansible_facts['env']['TERMUX_VERSION'] is not defined and ansible_facts['os_family'] != "Darwin" and ansible_facts['distribution'] == "Ubuntu" and not (setup_dev_offline | default(false) | bool)
      become: yes

`
}

func (u UbuntuPkgInstallMethod) RenderInstallTask(command string) string {
	return `      block:
        - name: Check if ` + command + ` is installed
          shell: command -v ` + command + `
          changed_when: False
      rescue:
        - name: Install ` + command + ` on non-Termux, non-MacOS systems
          package:
            name: ` + u.Name + `
            state: present
          become: yes`
}

func (u UbuntuPkgInstallMethod) RenderBlockInstallTask(command string) string {
	return u.RenderInstallTask(command)
}

// DebianPkgInstallMethod handles Debian-specific package installation
// with backports repository support.
type DebianPkgInstallMethod struct {
	Name string
}

func (d DebianPkgInstallMethod) GetMethodType() string {
	return "debian"
}

func (d DebianPkgInstallMethod) GetImports() []Import {
	return nil
}

func (d DebianPkgInstallMethod) RenderSetupTasks(_ string) string {
	return `    - name: Ensure backports is added to sources.list.d
      ansible.builtin.deb822_repository:
        name: backports
        types: deb
        uris: http://deb.debian.org/debian
        suites: "{{ ansible_facts['distribution_release'] }}-backports"
        components:
          - main
          - contrib
          - non-free
          - non-free-firmware
        enabled: true
        state: present
      when: ansible_facts['env']['TERMUX_VERSION'] is not defined and ansible_facts['os_family'] != "Darwin" and ansible_facts['distribution'] == "Debian" and not (setup_dev_offline | default(false) | bool)
      become: yes
      ignore_errors: yes

`
}

func (d DebianPkgInstallMethod) RenderInstallTask(command string) string {
	return `      block:
        - name: Check if ` + command + ` is installed
          shell: command -v ` + command + `
          changed_when: False
      rescue:
        - name: Install ` + command + ` on non-Termux, non-MacOS systems
          package:
            name: ` + d.Name + `
            state: present
          become: yes`
}

func (d DebianPkgInstallMethod) RenderBlockInstallTask(command string) string {
	return d.RenderInstallTask(command)
}

// ShellInstallMethod handles installation via shell commands with version checking.
type ShellInstallMethod struct {
	// InstallCommand is the shell command to install or update the tool.
	// Can use Ansible template variables, particularly:
	//   - {{ <command>_latest_release.json.<LatestVersionPath> }} for the version fetched from LatestVersionURL
	// Example: curl -o- https://example.com/{{ nvm_latest_release.json.tag_name }}/install.sh | bash
	InstallCommand string

	// VersionCommand is the shell command to check the installed version (e.g., "tool --version").
	// Leave empty to skip version checking and always run InstallCommand if tool is not found.
	VersionCommand string

	// VersionRegex is the regex pattern to extract the version number from VersionCommand output.
	// Use capturing group to extract version (e.g., "([0-9.]+)" or "version ([0-9.]+)").
	// Required if VersionCommand is specified.
	VersionRegex string

	// LatestVersionURL is the URL to fetch the latest version information (typically GitHub API).
	// Example: "https://api.github.com/repos/owner/repo/releases/latest"
	// Leave empty to skip version checking and always run InstallCommand if tool is not found.
	LatestVersionURL string

	// LatestVersionPath is the JSON path to extract the version from LatestVersionURL response.
	// Example: "tag_name" for GitHub releases (accesses .tag_name in the JSON response)
	// Required if LatestVersionURL is specified.
	LatestVersionPath string

	// Environment is an optional set of environment variables to add to
	// all generated tasks (command checks, version checks, install commands).
	// When non-empty, an Ansible "environment:" block is rendered on each task.
	Environment map[string]string

	// Become, when true, runs the install task with privilege escalation
	// (`become: yes`). Use this for installers that internally invoke sudo
	// (e.g., the Determinate Nix installer), which cannot prompt for a
	// password from Ansible's non-interactive shell. The check task still
	// runs as the regular user.
	Become bool
}

func (s ShellInstallMethod) GetMethodType() string {
	return "shell"
}

func (s ShellInstallMethod) GetImports() []Import {
	return nil
}

func (s ShellInstallMethod) RenderSetupTasks(_ string) string {
	return ""
}

// renderBecome returns "\n          become: yes" when Become is true, or "".
// The 10-space indent matches keys at task scope inside the block.
func (s ShellInstallMethod) renderBecome() string {
	if !s.Become {
		return ""
	}
	return "\n          become: yes"
}

// renderEnvironment returns a YAML environment block for tasks inside
// a block: section (10-space indent). Returns "" if Environment is empty.
func (s ShellInstallMethod) renderEnvironment() string {
	if len(s.Environment) == 0 {
		return ""
	}
	keys := make([]string, 0, len(s.Environment))
	for k := range s.Environment {
		keys = append(keys, k)
	}
	sort.Strings(keys)
	result := "\n          environment:"
	for _, k := range keys {
		result += "\n            " + k + ": " + s.Environment[k]
	}
	return result
}

func githubReleaseCacheKey(releaseURL string) string {
	const prefix = "https://api.github.com/repos/"
	path, ok := strings.CutPrefix(releaseURL, prefix)
	if !ok {
		return ""
	}
	parts := strings.Split(path, "/")
	if len(parts) < 4 || parts[2] != "releases" || parts[3] != "latest" {
		return ""
	}
	return parts[0] + "__" + parts[1]
}

func renderGitHubReleaseInfoTasks(commandName, releaseURL, registerVar string) string {
	return renderGitHubReleaseInfoTasksWithWhen(commandName, releaseURL, registerVar, "")
}

func renderGitHubReleaseInfoTasksWithWhen(commandName, releaseURL, registerVar, whenExpr string) string {
	cacheKey := githubReleaseCacheKey(releaseURL)
	if cacheKey == "" {
		whenLine := ""
		failWhen := registerVar + `.status | default(0) != 200`
		if whenExpr != "" {
			whenLine = "\n          when: " + whenExpr
			failWhen = "(" + whenExpr + ") and " + failWhen
		}
		return `        - name: Get latest available ` + commandName + ` version from GitHub
          uri:
            url: ` + releaseURL + `
            return_content: yes
            status_code: [200, 403]
            headers: "{{ {'Authorization': 'token ' + lookup('env', 'GITHUB_TOKEN')} if lookup('env', 'GITHUB_TOKEN') else {} }}"
          register: ` + registerVar + `
          no_log: true
          failed_when: false
          until: >-
            ` + registerVar + `.status == 200 or
            (` + registerVar + `.status == 403 and
             (` + registerVar + `.x_ratelimit_remaining | default('1') | string) != '0')
          retries: 3
          delay: 120` + whenLine + `

        - name: Fail if ` + commandName + ` version fetch failed
          ansible.builtin.fail:
            msg: >-
              Failed to fetch ` + commandName + ` version from GitHub.
              Status: {{ ` + registerVar + `.status | default('unknown') }}.
              Rate-limit remaining: {{ ` + registerVar + `.x_ratelimit_remaining | default('unknown') }}.
              {% if ` + registerVar + `.msg is defined and ` + registerVar + `.msg %}
              Message: {{ ` + registerVar + `.msg }}.
              {% endif %}
              {% if ` + registerVar + `.status | default(0) == 403 and (` + registerVar + `.x_ratelimit_remaining | default('1') | string) == '0' %}
              Rate limit exceeded after retries. Please try again later or set GITHUB_TOKEN environment variable.
              {% endif %}
          when: ` + failWhen
	}
	owner, repo, _ := strings.Cut(cacheKey, "__")

	whenLine := ""
	if whenExpr != "" {
		whenLine = "\n          when: " + whenExpr
	}
	return `        - name: Get latest available ` + commandName + ` version from GitHub
          ansible.builtin.include_tasks: tasks/github-release-info.yml
          vars:
            github_release_name: ` + commandName + `
            github_release_owner: ` + owner + `
            github_release_repo: ` + repo + `
            github_release_register: ` + registerVar + whenLine
}

func (s ShellInstallMethod) RenderInstallTask(command string) string {
	commandID := strings.ReplaceAll(command, "-", "_")

	if s.VersionCommand != "" && s.LatestVersionURL != "" {
		offlineSkipWhen := "not ((setup_dev_offline | default(false) | bool) and " + commandID + "_command_check.rc == 0)"
		return `    - name: Ensure ` + command + ` is present
      block:
        - name: Check if ` + command + ` is installed
          shell: command -v ` + command + `
          register: ` + commandID + `_command_check
          failed_when: false
          changed_when: False` + s.renderEnvironment() + `

        - name: Get installed ` + command + ` version
          command: ` + s.VersionCommand + `
          register: ` + commandID + `_version_output
          failed_when: false
          changed_when: False
          when: ` + commandID + `_command_check.rc == 0` + s.renderEnvironment() + `

        - name: Parse installed ` + command + ` version
          set_fact:
            ` + commandID + `_installed_version: "{{ (` + commandID + `_version_output.stdout | regex_search('` + s.VersionRegex + `', '\\1')) | default(['0.0.0'], true) | first }}"
          when: ` + commandID + `_command_check.rc == 0

        - name: Set default version when ` + command + ` is not installed
          set_fact:
            ` + commandID + `_installed_version: "0.0.0"
          when: ` + commandID + `_command_check.rc != 0

` + renderGitHubReleaseInfoTasksWithWhen(command, s.LatestVersionURL, commandID+`_latest_release`, offlineSkipWhen) + `

        - name: Parse latest ` + command + ` version from GitHub response
          set_fact:
            ` + commandID + `_latest_version: "{{ ` + commandID + `_latest_release.json.` + s.LatestVersionPath + ` | regex_replace('^v', '') }}"
          when: ` + offlineSkipWhen + `

        - name: Install/update ` + command + ` if outdated
          shell: |
` + indent(strings.Trim(s.InstallCommand, "\n"), 12) + `
          when: ` + offlineSkipWhen + ` and ` + commandID + `_installed_version != ` + commandID + `_latest_version` + s.renderBecome() + s.renderEnvironment()
	}

	return `    - name: Ensure ` + command + ` is present
      block:
        - name: Check if ` + command + ` is installed
          shell: command -v ` + command + `
          register: ` + commandID + `_installed
          failed_when: false
          changed_when: False` + s.renderEnvironment() + `

        - name: Install ` + command + `
          shell: |
` + indent(strings.Trim(s.InstallCommand, "\n"), 12) + `
          when: ` + commandID + `_installed.rc != 0` + s.renderBecome() + s.renderEnvironment()
}

func (s ShellInstallMethod) RenderBlockInstallTask(command string) string {
	return stripBlockAndIndent(s.RenderInstallTask(command), 0)
}

// GhExtensionInstallMethod handles installation of GitHub CLI extensions.
// Extensions are installed via 'gh extension install' and upgraded via
// 'gh extension upgrade' to ensure they stay up-to-date.
type GhExtensionInstallMethod struct {
	Repo string // Full GitHub repository (e.g., "jaeyeom/gh-repox")

	// AuthOptional skips the extension with a warning when gh is not
	// authenticated, instead of failing the playbook. Use it for extensions
	// that are extras of a playbook with another main purpose.
	AuthOptional bool
}

func (g GhExtensionInstallMethod) GetMethodType() string {
	return "gh-extension"
}

func (g GhExtensionInstallMethod) GetImports() []Import {
	return []Import{{Playbook: "gh"}}
}

func (g GhExtensionInstallMethod) RenderSetupTasks(_ string) string {
	return ""
}

func (g GhExtensionInstallMethod) extensionName() string {
	parts := strings.Split(g.Repo, "/")
	return parts[len(parts)-1]
}

// renderAuthTasks checks gh authentication. Every 'gh extension' subcommand
// exits non-zero when logged out, which would otherwise look like a missing
// extension. The check contacts GitHub, so offline runs skip it, and
// default(0) then treats gh as authenticated.
func (g GhExtensionInstallMethod) renderAuthTasks(command string) string {
	tasks := `    - name: Check gh authentication for ` + command + ` extension
      command: gh auth status --hostname github.com
      register: gh_auth_status
      failed_when: false
      changed_when: False
      when: not (setup_dev_offline | default(false) | bool)

`
	if g.AuthOptional {
		return tasks + `    - name: Warn that ` + command + ` extension is skipped without gh authentication
      ansible.builtin.debug:
        msg: >-
          WARNING: Skipping the ` + command + ` extension because the gh
          authentication check failed. Run 'gh auth login' and rerun this
          playbook, or run 'gh auth status' for details.
      when: gh_auth_status.rc | default(0) != 0

`
	}
	return tasks + `    - name: Fail if gh is not authenticated for ` + command + ` extension
      ansible.builtin.fail:
        msg: >-
          Cannot install the ` + command + ` extension because the gh
          authentication check failed. Run 'gh auth login' and rerun this
          playbook, or run 'gh auth status' for details.
      when: gh_auth_status.rc | default(0) != 0

`
}

func (g GhExtensionInstallMethod) RenderInstallTask(command string) string {
	commandID := strings.ReplaceAll(command, "-", "_")
	extName := g.extensionName()
	checkWhen, authCond := "", ""
	if g.AuthOptional {
		const authenticated = "gh_auth_status.rc | default(0) == 0"
		checkWhen = "\n      when: " + authenticated
		authCond = authenticated + " and "
	}
	return g.renderAuthTasks(command) + `    - name: Check if ` + command + ` extension is installed
      shell: gh extension list | grep -q '` + extName + `'
      register: ` + commandID + `_installed
      failed_when: false
      changed_when: False` + checkWhen + `

    - name: Install ` + command + ` extension
      command: gh extension install ` + g.Repo + `
      when: ` + authCond + commandID + `_installed.rc != 0

    - name: Upgrade ` + command + ` extension
      command: gh extension upgrade ` + extName + `
      when: ` + authCond + commandID + `_installed.rc == 0 and not (setup_dev_offline | default(false) | bool)`
}

func (g GhExtensionInstallMethod) RenderBlockInstallTask(command string) string {
	return indent(g.RenderInstallTask(command), 4)
}

// AptRepoInstallMethod handles installation via external apt repositories
// with GPG key support. This is useful for third-party packages that provide
// their own Debian/Ubuntu repositories.
type AptRepoInstallMethod struct {
	// Name is the package name to install via apt.
	Name string

	// RepoName is the deb822 repository identity used as
	// ansible.builtin.deb822_repository name (and therefore
	// /etc/apt/sources.list.d/<RepoName>.sources). When empty, the command
	// name is used so single-package repos keep their current filenames.
	RepoName string

	// GPGKeyURL is the URL to download the GPG public key for the repository.
	// Example: "https://debian.unison-lang.org/public.gpg"
	GPGKeyURL string

	// GPGKeyPath is the path where the GPG key will be stored.
	// Example: "/etc/apt/trusted.gpg.d/unison-computing.gpg"
	GPGKeyPath string

	// RepoURL is the base URL of the apt repository.
	// Example: "https://debian.unison-lang.org/"
	RepoURL string

	// RepoComponents are the components to enable (e.g., "main", "contrib").
	// Example: "main"
	RepoComponents string

	// Codename is the distribution codename. Use empty string to auto-detect
	// from ansible_facts['distribution_release'], or specify a fixed value
	// like "trixie" or "bookworm".
	Codename string

	// Arch is the architecture constraint (e.g., "amd64"). Leave empty for no constraint.
	Arch string

	// GPGKeyBase64 is the base64-encoded GPG public key for the repository.
	// When set, Qubes TemplateVM scripts embed the key directly instead of
	// downloading it with curl, which is useful for air-gapped environments.
	GPGKeyBase64 string

	// When is an optional Ansible when condition that overrides the default
	// WhenDebianLike condition. Use this for platform-specific repositories
	// such as Ubuntu-only PPAs.
	When string
}

func (a AptRepoInstallMethod) GetMethodType() string {
	return "apt-repo"
}

func (a AptRepoInstallMethod) GetImports() []Import {
	return nil
}

func (a AptRepoInstallMethod) repoName(command string) string {
	if a.RepoName != "" {
		return a.RepoName
	}
	return command
}

func (a AptRepoInstallMethod) RenderSetupTasks(command string) string {
	commandID := strings.ReplaceAll(command, "-", "_")
	codename := a.Codename
	if codename == "" {
		codename = "{{ ansible_facts['distribution_release'] }}"
	}

	archLine := ""
	if a.Arch != "" {
		archLine = "\n        architectures: " + a.Arch
	}

	components := ""
	for _, c := range strings.Fields(a.RepoComponents) {
		components += "\n          - " + c
	}

	when := WhenDebianLike
	if a.When != "" {
		when = a.When
	}

	repoName := a.repoName(command)

	tasks := `    - name: Check if GPG key for ` + command + ` exists
      ansible.builtin.stat:
        path: ` + a.GPGKeyPath + `
      register: ` + commandID + `_gpg_key
      when: ` + when + `

    - name: Download GPG key for ` + command + `
      ansible.builtin.get_url:
        url: ` + a.GPGKeyURL + `
        dest: /tmp/` + command + `-repo.gpg
        mode: '0644'
      become: yes
      when: ` + when + ` and not ` + commandID + `_gpg_key.stat.exists and not (setup_dev_offline | default(false) | bool)

    - name: Dearmor and install GPG key for ` + command + `
      ansible.builtin.shell: |
        cat /tmp/` + command + `-repo.gpg | gpg --dearmor -o ` + a.GPGKeyPath + `
      args:
        creates: ` + a.GPGKeyPath + `
      become: yes
      when: ` + when + ` and not ` + commandID + `_gpg_key.stat.exists and not (setup_dev_offline | default(false) | bool)

    - name: Add apt repository for ` + command + `
      ansible.builtin.deb822_repository:
        name: ` + repoName + `
        types: deb
        uris: "` + a.RepoURL + `"
        suites: "` + codename + `"
        components:` + components + `
        signed_by: ` + a.GPGKeyPath + archLine + `
        enabled: true
        state: present
      become: yes
      when: ` + when + ` and (` + commandID + `_gpg_key.stat.exists or not (setup_dev_offline | default(false) | bool))
`

	if repoName != command {
		tasks += `
    - name: Remove obsolete apt source for ` + command + `
      ansible.builtin.file:
        path: /etc/apt/sources.list.d/` + command + `.sources
        state: absent
      become: yes
      when: ` + when + `
`
	}

	return tasks + "\n"
}

func (a AptRepoInstallMethod) RenderInstallTask(command string) string {
	return `      block:
        - name: Check if ` + command + ` is installed
          shell: command -v ` + command + `
          changed_when: False
      rescue:
        - name: Install ` + command + ` via apt
          ansible.builtin.apt:
            name: ` + a.Name + `
            state: present
            update_cache: "{{ not (setup_dev_offline | default(false) | bool) }}"
          become: yes`
}

func (a AptRepoInstallMethod) RenderBlockInstallTask(command string) string {
	return stripBlockAndIndent(a.RenderInstallTask(command), 0)
}
