#!/bin/sh
# setup-package-mirrors.yml reads mirror_* variables from the per-machine
# vars file ($XDG_CONFIG_HOME or ~/.config)/setup-dev/vars.yml (or -e).
# Tests run user-level mirror tasks (--skip-tags package_mirrors_system)
# against isolated temp HOME directories so real user configs and system
# files are never read or written.
set -eu

fail() {
	printf 'FAIL: %s\n' "$1" >&2
	exit 1
}

if ! command -v ansible-playbook >/dev/null 2>&1; then
	echo "SKIP: ansible-playbook not found"
	exit 0
fi

SCRIPT_DIR=$(cd "$(dirname "$0")" && pwd)
PLAYBOOK="${SCRIPT_DIR}/setup-package-mirrors.yml"
INVENTORY="${SCRIPT_DIR}/inventory.ini"

# shellcheck disable=SC1091  # Sourced from the same directory as this script.
. "${SCRIPT_DIR}/ansible_test_env.sh"
ansible_test_init_env 1

ROOT=$(mktemp -d)
trap 'rm -rf "$ROOT"' EXIT

unset XDG_CONFIG_HOME
export SHELL=/bin/bash

# setup_case NAME initializes isolated HOME, OUT, and Ansible temp dirs.
setup_case() {
	_case_dir="${ROOT}/$1"
	HOME="${_case_dir}/home"
	OUT="${_case_dir}/out"
	FACTS_JSON="${_case_dir}/facts.json"
	VARS="${HOME}/.config/setup-dev/vars.yml"
	export HOME
	unset XDG_CONFIG_HOME
	export ANSIBLE_HOME="${_case_dir}/ansible"
	export ANSIBLE_LOCAL_TEMP="${_case_dir}/ansible-local"
	export ANSIBLE_REMOTE_TEMP="${_case_dir}/ansible-remote"
	mkdir -p "$HOME"
}

# write_facts_with_os OS_FAMILY writes preloaded facts overriding os_family
# so Darwin-only and non-Darwin mirror tasks can both be verified hermetically.
write_facts_with_os() {
	_os_family="$1"
	ansible_test_write_facts "$FACTS_JSON"
	_facts_py="${ANSIBLE_TEST_PYTHON:-$(command -v python3)}"
	"$_facts_py" - "$FACTS_JSON" "$_os_family" <<'PY'
import json
import sys

path, os_family = sys.argv[1], sys.argv[2]
with open(path, encoding="utf-8") as fh:
    data = json.load(fh)
data["ansible_os_family"] = os_family
data["ansible_facts"]["os_family"] = os_family
with open(path, "w", encoding="utf-8") as fh:
    json.dump(data, fh)
PY
}

# run_playbook OS_FAMILY [EXTRA...] runs user-level tasks (--skip-tags
# package_mirrors_system).
run_playbook() {
	_os_family="$1"
	shift
	write_facts_with_os "$_os_family"
	if ! ansible-playbook -i "$INVENTORY" --skip-tags package_mirrors_system \
		-e "@${FACTS_JSON}" \
		"$@" "$PLAYBOOK" >"$OUT" 2>&1; then
		cat "$OUT" >&2
		fail "ansible-playbook failed: $*"
	fi
	if grep -q 'libc.so' "$OUT"; then
		echo "SKIP: ansible-playbook cannot run in sandbox (libc issue)"
		exit 0
	fi
}

assert_changed_zero() {
	if ! grep -q 'changed=0' "$OUT"; then
		cat "$OUT" >&2
		fail "$1: expected changed=0 on second run"
	fi
}

PIDS=""

# --- Case 1: No vars set -> no-op, writes no mirror config files ---
(
	setup_case no_vars
	run_playbook Darwin
	for _p in \
		"${HOME}/.config/pip/pip.conf" \
		"${HOME}/.config/pip" \
		"${HOME}/.config/uv/uv.toml" \
		"${HOME}/.config/uv" \
		"${HOME}/.npmrc" \
		"${HOME}/.cargo/config.toml" \
		"${HOME}/.cargo" \
		"${HOME}/.bashrc"; do
		[ ! -e "$_p" ] || fail "no_vars: unexpected path created: $_p"
	done
) &
PIDS="$PIDS $!"

# --- Case 2: All user-level mirrors in vars.yml on Darwin + idempotency ---
(
	setup_case darwin_all
	printf 'prefix=~/.npm-global\n' >"${HOME}/.npmrc"
	mkdir -p "${HOME}/.cargo"
	cat >"${HOME}/.cargo/config.toml" <<'EOF'
[build]
jobs = 4
EOF
	mkdir -p "$(dirname "$VARS")"
	cat >"$VARS" <<'EOF'
mirror_pypi_url: "https://pypi.example.com/simple"
mirror_pypi_trusted_host: "pypi.example.com"
mirror_npm_registry: "https://npm.example.com/"
mirror_go_proxy: "https://goproxy.example.com,direct"
mirror_go_sumdb: "off"
mirror_cargo_registry: "https://cargo.example.com/crates.io-index/"
mirror_homebrew_bottle_domain: "https://brew.example.com/bottles"
mirror_homebrew_api_domain: "https://brew.example.com/api"
mirror_homebrew_no_auto_update: true
EOF

	run_playbook Darwin

	_pip="${HOME}/.config/pip/pip.conf"
	_uv="${HOME}/.config/uv/uv.toml"
	_npm="${HOME}/.npmrc"
	_cargo="${HOME}/.cargo/config.toml"
	_rc="${HOME}/.bashrc"

	[ -f "$_pip" ] || fail "darwin_all: missing pip.conf"
	grep -q '^index-url = https://pypi\.example\.com/simple$' "$_pip" || fail "darwin_all: pip.conf missing index-url"
	grep -q '^trusted-host = pypi\.example\.com$' "$_pip" || fail "darwin_all: pip.conf missing trusted-host"

	[ -f "$_uv" ] || fail "darwin_all: missing uv.toml"
	grep -q '^\[\[index\]\]$' "$_uv" || fail "darwin_all: uv.toml missing [[index]]"
	grep -q '^url = "https://pypi\.example\.com/simple"$' "$_uv" || fail "darwin_all: uv.toml missing url"
	grep -q '^default = true$' "$_uv" || fail "darwin_all: uv.toml missing default = true"

	grep -q '^prefix=~/.npm-global$' "$_npm" || fail "darwin_all: .npmrc lost prefix line"
	grep -q '^registry=https://npm\.example\.com/$' "$_npm" || fail "darwin_all: .npmrc missing registry line"

	grep -q '^\[build\]$' "$_cargo" || fail "darwin_all: cargo config lost [build]"
	grep -q '^jobs = 4$' "$_cargo" || fail "darwin_all: cargo config lost jobs = 4"
	grep -q '^replace-with = "mirror"$' "$_cargo" || fail "darwin_all: cargo config missing replace-with"
	grep -q '^registry = "sparse+https://cargo\.example\.com/crates\.io-index/"$' "$_cargo" || fail "darwin_all: cargo config missing sparse registry"

	grep -q "export GOPROXY=" "$_rc" || fail "darwin_all: bashrc missing GOPROXY"
	grep -q "export GOSUMDB=" "$_rc" || fail "darwin_all: bashrc missing GOSUMDB"
	grep -q "export HOMEBREW_BOTTLE_DOMAIN=" "$_rc" || fail "darwin_all: bashrc missing HOMEBREW_BOTTLE_DOMAIN"
	grep -q "export HOMEBREW_API_DOMAIN=" "$_rc" || fail "darwin_all: bashrc missing HOMEBREW_API_DOMAIN"
	grep -q "export HOMEBREW_NO_AUTO_UPDATE=1" "$_rc" || fail "darwin_all: bashrc missing HOMEBREW_NO_AUTO_UPDATE"

	# shellcheck disable=SC2016 # $HOME and env vars are evaluated by the child shell.
	_env_check=$(env -i HOME="$HOME" /bin/sh -c '. "$HOME/.bashrc"; printf "%s|%s|%s|%s|%s" "$GOPROXY" "$GOSUMDB" "$HOMEBREW_BOTTLE_DOMAIN" "$HOMEBREW_API_DOMAIN" "$HOMEBREW_NO_AUTO_UPDATE"')
	[ "$_env_check" = "https://goproxy.example.com,direct|off|https://brew.example.com/bottles|https://brew.example.com/api|1" ] || fail "darwin_all: unexpected sourced env: $_env_check"

	run_playbook Darwin
	assert_changed_zero "darwin_all"
) &
PIDS="$PIDS $!"

# --- Case 3: XDG_CONFIG_HOME, pre-prefixed sparse+, non-Darwin skips Homebrew ---
(
	setup_case debian_xdg
	XDG_CONFIG_HOME="${ROOT}/debian_xdg/xdg"
	SHELL=/bin/zsh
	export XDG_CONFIG_HOME SHELL
	_xdg_vars="${XDG_CONFIG_HOME}/setup-dev/vars.yml"
	mkdir -p "$(dirname "$_xdg_vars")"
	cat >"$_xdg_vars" <<'EOF'
mirror_pypi_url: "https://pypi.xdg.example/simple"
mirror_go_proxy: "https://goproxy.xdg.example"
mirror_cargo_registry: "sparse+https://cargo.xdg.example/index/"
mirror_homebrew_bottle_domain: "https://brew.xdg.example/bottles"
EOF

	run_playbook Debian

	_pip="${XDG_CONFIG_HOME}/pip/pip.conf"
	_uv="${XDG_CONFIG_HOME}/uv/uv.toml"
	_cargo="${HOME}/.cargo/config.toml"
	_rc="${HOME}/.zshrc"

	[ -f "$_pip" ] || fail "debian_xdg: missing pip.conf under XDG_CONFIG_HOME"
	[ ! -e "${HOME}/.config/pip" ] || fail "debian_xdg: wrote to ~/.config/pip instead of XDG_CONFIG_HOME"
	grep -q '^index-url = https://pypi\.xdg\.example/simple$' "$_pip" || fail "debian_xdg: pip.conf missing index-url"
	if grep -q 'trusted-host' "$_pip"; then
		fail "debian_xdg: pip.conf unexpectedly wrote trusted-host"
	fi

	[ -f "$_uv" ] || fail "debian_xdg: missing uv.toml under XDG_CONFIG_HOME"
	[ ! -e "${HOME}/.config/uv" ] || fail "debian_xdg: wrote to ~/.config/uv instead of XDG_CONFIG_HOME"
	grep -q '^url = "https://pypi\.xdg\.example/simple"$' "$_uv" || fail "debian_xdg: uv.toml missing url"

	grep -q '^registry = "sparse+https://cargo\.xdg\.example/index/"$' "$_cargo" || fail "debian_xdg: cargo doubled sparse+ or wrote wrong registry"

	grep -q "export GOPROXY=" "$_rc" || fail "debian_xdg: zshrc missing GOPROXY"
	# shellcheck disable=SC2016 # $HOME and $GOPROXY are evaluated by the child shell.
	_goproxy=$(env -i HOME="$HOME" /bin/sh -c '. "$HOME/.zshrc"; printf "%s" "$GOPROXY"')
	[ "$_goproxy" = "https://goproxy.xdg.example" ] || fail "debian_xdg: unexpected GOPROXY: $_goproxy"
	if grep -q 'GOSUMDB' "$_rc"; then
		fail "debian_xdg: zshrc unexpectedly wrote GOSUMDB"
	fi
	if grep -q 'HOMEBREW_' "$_rc"; then
		fail "debian_xdg: zshrc unexpectedly wrote HOMEBREW_* on Debian"
	fi

	run_playbook Debian
	assert_changed_zero "debian_xdg"
) &
PIDS="$PIDS $!"

# shellcheck disable=SC2086  # PIDS is space-separated integer PIDs.
ansible_test_wait_pids $PIDS || exit 1

echo "PASS"
