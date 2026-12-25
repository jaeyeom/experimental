#!/bin/sh
# Tests go_version_compare.py and end-to-end Ansible Go install version
# checks (ref resolution, pseudo-version ordering, no-downgrade skipping,
# and experimental_ref overrides) against a fake go binary in a temp HOME.
set -eu

fail() {
	printf 'FAIL: %s\n' "$1" >&2
	exit 1
}

SCRIPT_DIR=$(cd "$(dirname "$0")" && pwd)
COMPARATOR="${SCRIPT_DIR}/go_version_compare.py"

# shellcheck disable=SC1091  # Sourced from the same directory as this script.
. "${SCRIPT_DIR}/ansible_test_env.sh"
ansible_test_init_env 0

# --- Part 1: Unit tests for go_version_compare.py ---
"$ANSIBLE_TEST_PYTHON" - "$COMPARATOR" <<'PY'
import json
import subprocess
import sys

comp = sys.argv[1]

def check(installed, target, installed_go="", toolchain_go="", want_action=None, want_substr=""):
    args = [sys.executable, comp, installed, target, installed_go, toolchain_go]
    out = subprocess.check_output(args, text=True)
    data = json.loads(out)
    if data["action"] != want_action:
        raise AssertionError(
            f"compare({installed!r}, {target!r}, {installed_go!r}, {toolchain_go!r}) "
            f"= {data!r}, want action={want_action!r}"
        )
    if want_substr and want_substr not in data["reason"]:
        raise AssertionError(
            f"compare({installed!r}, {target!r}) reason={data['reason']!r}, want {want_substr!r}"
        )

# Not installed -> install
check("", "", "", "go1.27.4", want_action="install")
check("", "v0.1.0", "", "go1.27.4", want_action="install")

# Pseudo-version newer than release tag -> skip_older (never downgrade)
check(
    "v0.1.1-0.20261125230000-abcdef123456",
    "v0.1.0",
    "go1.27.4",
    "go1.27.4",
    want_action="skip_older",
    want_substr="newer than target",
)
# Even when Go toolchain changed, never downgrade to an older target
check(
    "v0.1.1-0.20261125230000-abcdef123456",
    "v0.1.0",
    "go1.26.0",
    "go1.27.4",
    want_action="skip_older",
    want_substr="newer than target",
)

# Release tag older than main pseudo-version -> install
check(
    "v0.1.0",
    "v0.1.1-0.20261125230000-abcdef123456",
    "go1.27.4",
    "go1.27.4",
    want_action="install",
)

# Pseudo-version vs pseudo-version
check(
    "v0.1.1-0.20261124000000-111111111111",
    "v0.1.1-0.20261125230000-abcdef123456",
    "go1.27.4",
    "go1.27.4",
    want_action="install",
)
check(
    "v0.1.1-0.20261125230000-abcdef123456",
    "v0.1.1-0.20261124000000-111111111111",
    "go1.27.4",
    "go1.27.4",
    want_action="skip_older",
)

# Release tag is newer than its own prerelease pseudo-version
check(
    "v0.1.1",
    "v0.1.1-0.20261125230000-abcdef123456",
    "go1.27.4",
    "go1.27.4",
    want_action="skip_older",
)
check(
    "v0.1.1-0.20261125230000-abcdef123456",
    "v0.1.1",
    "go1.27.4",
    "go1.27.4",
    want_action="install",
)

# Pre-tag pseudo-versions and +dirty builds
check(
    "v0.0.0-20261125230000-abcdef123456",
    "v0.0.0-20261124000000-111111111111",
    want_action="skip_older",
)
check(
    "v0.1.1-0.20261125230000-abcdef123456+dirty",
    "v0.1.1-0.20261125230000-abcdef123456",
    "go1.26.0",
    "go1.27.4",
    want_action="skip_older",
)
check(
    "v0.1.1-0.20261125230000-abcdef123456+dirty",
    "v0.1.1-0.20261126000000-222222222222",
    "go1.27.4",
    "go1.27.4",
    want_action="install",
)

# Equal version: skip if toolchain matches, rebuild if toolchain changed
check(
    "v0.1.1-0.20261125230000-abcdef123456",
    "v0.1.1-0.20261125230000-abcdef123456",
    "go1.27.4",
    "go1.27.4",
    want_action="skip_current",
)
check(
    "v0.1.1-0.20261125230000-abcdef123456",
    "v0.1.1-0.20261125230000-abcdef123456",
    "go1.26.0",
    "go1.27.4",
    want_action="install",
)

# Unresolved target keeps installed binary
check(
    "v0.1.1-0.20261125230000-abcdef123456",
    "",
    "go1.27.4",
    "go1.27.4",
    want_action="skip_unresolved",
)

# Unversioned (devel) binary upgrades to resolved version
check(
    "(devel)",
    "v0.1.1-0.20261125230000-abcdef123456",
    "go1.27.4",
    "go1.27.4",
    want_action="install",
)

print("go_version_compare.py unit tests passed")
PY

# --- Part 2: Ansible integration tests with fake go ---
if ! command -v ansible-playbook >/dev/null 2>&1; then
	echo "SKIP: ansible-playbook not found"
	exit 0
fi
ANSIBLE_BIN_DIR=$(dirname "$(command -v ansible-playbook)")

ROOT=$(mktemp -d)
trap 'rm -rf "$ROOT"' EXIT
export TMPDIR="$ROOT"

mkdir -p "${ROOT}/bin"

cat >"${ROOT}/bin/go" <<'EOF'
#!/bin/sh
printf 'go %s\n' "$*" >>"$GO_LOG"
case "$1" in
env)
    case "$2" in
    GOPATH) printf '%s\n' "$GOPATH_DIR" ;;
    GOVERSION) printf '%s\n' "${FAKE_TOOLCHAIN_GO:-go1.27.4}" ;;
    *) exit 1 ;;
    esac
    ;;
version)
    # go version -m <bin>
    if [ -z "${FAKE_INSTALLED_VER:-}" ]; then
        echo "usage: go version -m file" >&2
        exit 2
    fi
    printf '%s: %s\n' "$3" "${FAKE_INSTALLED_GO:-go1.27.4}"
    printf '\tpath\t%s\n' "${FAKE_MOD_PATH:-github.com/chorong-sh/chorong/decide/cmd/decide}"
    printf '\tmod\t%s\t%s\th1:fake=\n' "${FAKE_MOD_ROOT:-github.com/chorong-sh/chorong}" "${FAKE_INSTALLED_VER}"
    ;;
list)
    # go list -m -f ... <mod>@<ref>
    target_spec=$5
    case "$target_spec" in
    *@main) printf '%s\n' "${FAKE_MAIN_VER}" ;;
    *@latest) printf '%s\n' "${FAKE_LATEST_VER}" ;;
    *@deadbeef1234) printf '%s\n' "${FAKE_PINNED_VER}" ;;
    *)
        echo "unexpected go list spec: $target_spec" >&2
        exit 1
        ;;
    esac
    ;;
install)
    printf 'INSTALL %s\n' "$2" >>"$GO_LOG"
    ;;
*)
    echo "unexpected go subcommand: $*" >&2
    exit 1
    ;;
esac
EOF
chmod +x "${ROOT}/bin/go"

cat >"${ROOT}/bin/systemctl" <<'EOF'
#!/bin/sh
exit 0
EOF
chmod +x "${ROOT}/bin/systemctl"

cat >"${ROOT}/bin/launchctl" <<'EOF'
#!/bin/sh
exit 0
EOF
chmod +x "${ROOT}/bin/launchctl"

PATH="${ROOT}/bin:${ANSIBLE_BIN_DIR}:/usr/bin:/bin"
export PATH
if [ -e "${ANSIBLE_BIN_DIR}/decide" ]; then
	echo "SKIP: decide is next to ansible-playbook; cannot hide it"
	exit 0
fi

INVENTORY="${SCRIPT_DIR}/inventory.ini"

setup_case() {
	_case_dir="${ROOT}/cases/$1"
	HOME="${_case_dir}/home"
	GOPATH_DIR="${_case_dir}/gopath"
	GO_LOG="${_case_dir}/go.log"
	OUT="${_case_dir}/out"
	FACTS_JSON="${_case_dir}/facts.json"
	mkdir -p "$HOME" "${GOPATH_DIR}/bin"
	: >"$GO_LOG"
	export HOME GOPATH_DIR GO_LOG
	unset XDG_CONFIG_HOME GOPATH
	export ANSIBLE_HOME="${_case_dir}/ansible"
	export ANSIBLE_LOCAL_TEMP="${_case_dir}/ansible-local"
	export ANSIBLE_REMOTE_TEMP="${_case_dir}/ansible-remote"
}

install_fake_bin() {
	cat >"${GOPATH_DIR}/bin/$1" <<'EOF'
#!/bin/sh
exit 0
EOF
	chmod +x "${GOPATH_DIR}/bin/$1"
}

run_pb() {
	: >"$GO_LOG"
	ansible_test_write_facts "$FACTS_JSON"
	if ! ansible-playbook -i "$INVENTORY" \
		-e "@${FACTS_JSON}" \
		-e go_playbook_imported=true \
		-e shell_profile_detection_playbook_imported=true \
		-e "user_profile_path=${HOME}/.profile" \
		"$@" >"$OUT" 2>&1; then
		cat "$OUT" >&2
		fail "ansible-playbook failed: $*"
	fi
	if grep -q 'libc.so' "$OUT"; then
		echo "SKIP: ansible-playbook cannot run in sandbox (libc issue)"
		exit 0
	fi
}

PIDS=""

# Scenario 1: decide.yml skips downgrade when installed main pseudo-version is
# newer than resolved @latest target (even if built with an older Go toolchain).
(
	setup_case s1
	install_fake_bin decide
	FAKE_INSTALLED_VER="v0.1.1-0.20261125230000-abcdef123456" \
	FAKE_INSTALLED_GO="go1.26.0" \
	FAKE_TOOLCHAIN_GO="go1.27.4" \
	FAKE_LATEST_VER="v0.1.0" \
		run_pb "${SCRIPT_DIR}/decide.yml"
	grep -qE 'go list -m -f \{\{\.Version ?\}\} github\.com/chorong-sh/chorong@latest$' "$GO_LOG" || {
		cat "$GO_LOG" >&2
		fail "decide.yml did not resolve @latest"
	}
	if grep -q '^INSTALL ' "$GO_LOG"; then
		cat "$GO_LOG" >&2
		fail "decide.yml downgraded newer pseudo-version to older target"
	fi
	grep -qF 'Skipping decide: installed version v0.1.1-0.20261125230000-abcdef123456 is newer than target v0.1.0' "$OUT" || {
		cat "$OUT" >&2
		fail "decide.yml did not print skip message on older target"
	}
) &
PIDS="$PIDS $!"

# Scenario 2: decide.yml upgrades when target @latest is newer.
(
	setup_case s2
	install_fake_bin decide
	FAKE_INSTALLED_VER="v0.1.0" \
	FAKE_INSTALLED_GO="go1.27.4" \
	FAKE_TOOLCHAIN_GO="go1.27.4" \
	FAKE_LATEST_VER="v0.1.1" \
		run_pb "${SCRIPT_DIR}/decide.yml"
	grep -qxF 'INSTALL github.com/chorong-sh/chorong/decide/cmd/decide@latest' "$GO_LOG" || {
		cat "$GO_LOG" >&2
		fail "decide.yml did not install @latest when target was newer"
	}
) &
PIDS="$PIDS $!"

# Scenario 3: chorong_ref pins both go list -m and go install to one ref.
(
	setup_case s3
	install_fake_bin decide
	FAKE_INSTALLED_VER="v0.1.0" \
	FAKE_INSTALLED_GO="go1.27.4" \
	FAKE_TOOLCHAIN_GO="go1.27.4" \
	FAKE_PINNED_VER="v0.1.1-0.20261125120000-deadbeef1234" \
		run_pb -e chorong_ref=deadbeef1234 "${SCRIPT_DIR}/decide.yml"
	grep -qE 'go list -m -f \{\{\.Version ?\}\} github\.com/chorong-sh/chorong@deadbeef1234$' "$GO_LOG" || {
		cat "$GO_LOG" >&2
		fail "decide.yml did not pass chorong_ref to go list"
	}
	grep -qxF 'INSTALL github.com/chorong-sh/chorong/decide/cmd/decide@deadbeef1234' "$GO_LOG" || {
		cat "$GO_LOG" >&2
		fail "decide.yml did not pass chorong_ref to go install"
	}
) &
PIDS="$PIDS $!"

# Scenario 4: chorong_ref and experimental_ref can be set in ~/.config/setup-dev/vars.yml.
(
	setup_case s4
	install_fake_bin decide
	mkdir -p "${HOME}/.config/setup-dev"
	printf 'chorong_ref: deadbeef1234\n' >"${HOME}/.config/setup-dev/vars.yml"
	FAKE_INSTALLED_VER="v0.1.0" \
	FAKE_INSTALLED_GO="go1.27.4" \
	FAKE_TOOLCHAIN_GO="go1.27.4" \
	FAKE_PINNED_VER="v0.1.1-0.20261125120000-deadbeef1234" \
		run_pb "${SCRIPT_DIR}/decide.yml"
	grep -qxF 'INSTALL github.com/chorong-sh/chorong/decide/cmd/decide@deadbeef1234' "$GO_LOG" || {
		cat "$GO_LOG" >&2
		fail "decide.yml did not read chorong_ref from vars.yml"
	}
) &
PIDS="$PIDS $!"

# Scenario 4b: experimental_ref still works for non-migrated experimental tools.
if [ ! -e "${ANSIBLE_BIN_DIR}/slackwatch" ]; then
	(
		setup_case s4b
		install_fake_bin slackwatch
		mkdir -p "${HOME}/.config/setup-dev"
		printf 'experimental_ref: deadbeef1234\n' >"${HOME}/.config/setup-dev/vars.yml"
		FAKE_MOD_PATH="github.com/jaeyeom/experimental/devtools/slackwatch/cmd/slackwatch" \
		FAKE_MOD_ROOT="github.com/jaeyeom/experimental" \
		FAKE_INSTALLED_VER="v0.1.0" \
		FAKE_INSTALLED_GO="go1.27.4" \
		FAKE_TOOLCHAIN_GO="go1.27.4" \
		FAKE_PINNED_VER="v0.1.1-0.20261125120000-deadbeef1234" \
			run_pb "${SCRIPT_DIR}/slackwatch.yml"
		grep -qxF 'INSTALL github.com/jaeyeom/experimental/devtools/slackwatch/cmd/slackwatch@deadbeef1234' "$GO_LOG" || {
			cat "$GO_LOG" >&2
			fail "slackwatch.yml did not read experimental_ref from vars.yml"
		}
	) &
	PIDS="$PIDS $!"
fi

# Scenario 5: Third-party tool (gopls.yml) keeps using @latest.
if [ ! -e "${ANSIBLE_BIN_DIR}/gopls" ]; then
	(
		setup_case s5
		install_fake_bin gopls
		FAKE_MOD_PATH="golang.org/x/tools/gopls" \
		FAKE_MOD_ROOT="golang.org/x/tools/gopls" \
		FAKE_INSTALLED_VER="v0.16.0" \
		FAKE_INSTALLED_GO="go1.27.4" \
		FAKE_TOOLCHAIN_GO="go1.27.4" \
		FAKE_LATEST_VER="v0.17.0" \
			run_pb "${SCRIPT_DIR}/gopls.yml"
		grep -qE 'go list -m -f \{\{\.Version ?\}\} golang\.org/x/tools/gopls@latest$' "$GO_LOG" || {
			cat "$GO_LOG" >&2
			fail "gopls.yml did not use @latest for go list"
		}
		grep -qxF 'INSTALL golang.org/x/tools/gopls@latest' "$GO_LOG" || {
			cat "$GO_LOG" >&2
			fail "gopls.yml did not use @latest for go install"
		}
	) &
	PIDS="$PIDS $!"
fi

# Scenario 6: diskwatch.yml uses @main and refuses to downgrade.
if [ ! -e "${ANSIBLE_BIN_DIR}/diskwatch" ]; then
	(
		setup_case s6
		install_fake_bin diskwatch
		FAKE_MOD_PATH="github.com/jaeyeom/experimental/devtools/diskwatch/cmd/diskwatch" \
		FAKE_MOD_ROOT="github.com/jaeyeom/experimental" \
		FAKE_INSTALLED_VER="v0.1.1-0.20261125230000-abcdef123456" \
		FAKE_INSTALLED_GO="go1.27.4" \
		FAKE_TOOLCHAIN_GO="go1.27.4" \
		FAKE_MAIN_VER="v0.1.0" \
			run_pb "${SCRIPT_DIR}/diskwatch.yml"
		grep -qE 'go list -m -f \{\{\.Version ?\}\} github\.com/jaeyeom/experimental@main$' "$GO_LOG" || {
			cat "$GO_LOG" >&2
			fail "diskwatch.yml did not resolve @main"
		}
		if grep -q '^INSTALL ' "$GO_LOG"; then
			cat "$GO_LOG" >&2
			fail "diskwatch.yml downgraded newer pseudo-version"
		fi
		grep -qF 'Skipping diskwatch:' "$OUT" || {
			cat "$OUT" >&2
			fail "diskwatch.yml did not print skip message"
		}
	) &
	PIDS="$PIDS $!"
fi

# Scenario 7: setup-hub-client.yml (--tags hub-install) uses latest by default and
# refuses to downgrade.
(
	setup_case s7
	install_fake_bin agentbus
	FAKE_INSTALLED_VER="v0.1.2-0.20261125230000-abcdef123456" \
	FAKE_LATEST_VER="v0.1.1" \
		run_pb --tags hub-install -e hub_ssh_target=me@hub.example -e client_machine_label=laptop "${SCRIPT_DIR}/setup-hub-client.yml"
	grep -qE 'go list -m -f \{\{\.Version ?\}\} github\.com/chorong-sh/chorong@latest$' "$GO_LOG" || {
		cat "$GO_LOG" >&2
		fail "setup-hub-client.yml did not resolve @latest"
	}
	if grep -q '^INSTALL ' "$GO_LOG"; then
		cat "$GO_LOG" >&2
		fail "setup-hub-client.yml downgraded newer pseudo-version"
	fi
	grep -qF 'Skipping agentbus:' "$OUT" || {
		cat "$OUT" >&2
		fail "setup-hub-client.yml did not print skip message for agentbus"
	}
) &
PIDS="$PIDS $!"

# Scenario 8: factory.yml migrates an existing factory binary installed from
# github.com/jaeyeom/experimental to github.com/chorong-sh/chorong without
# querying the stale module path.
if [ ! -e "${ANSIBLE_BIN_DIR}/factory" ]; then
	(
		setup_case s8
		install_fake_bin factory
		FAKE_MOD_PATH="github.com/jaeyeom/experimental/devtools/factory/cmd/factory" \
		FAKE_MOD_ROOT="github.com/jaeyeom/experimental" \
		FAKE_INSTALLED_VER="v9.9.9" \
		FAKE_INSTALLED_GO="go1.27.4" \
		FAKE_TOOLCHAIN_GO="go1.27.4" \
		FAKE_LATEST_VER="v0.1.1" \
			run_pb -e gh_playbook_imported=true -e herdr_playbook_imported=true "${SCRIPT_DIR}/factory.yml"
		if grep -q 'github\.com/jaeyeom/experimental@' "$GO_LOG"; then
			cat "$GO_LOG" >&2
			fail "factory.yml queried stale experimental module in go list -m"
		fi
		grep -qxF 'INSTALL github.com/chorong-sh/chorong/factory/cmd/factory@latest' "$GO_LOG" || {
			cat "$GO_LOG" >&2
			fail "factory.yml did not reinstall factory from github.com/chorong-sh/chorong"
		}
	) &
	PIDS="$PIDS $!"
fi

# Scenario 9: Subpackage third-party tool (goimports.yml) whose installed mod
# is an ancestor of PkgPath does not trigger a false module mismatch.
if [ ! -e "${ANSIBLE_BIN_DIR}/goimports" ]; then
	(
		setup_case s9
		install_fake_bin goimports
		FAKE_MOD_PATH="golang.org/x/tools/cmd/goimports" \
		FAKE_MOD_ROOT="golang.org/x/tools" \
		FAKE_INSTALLED_VER="v0.40.0" \
		FAKE_INSTALLED_GO="go1.27.4" \
		FAKE_TOOLCHAIN_GO="go1.27.4" \
		FAKE_LATEST_VER="v0.40.0" \
			run_pb "${SCRIPT_DIR}/goimports.yml"
		grep -qE 'go list -m -f \{\{\.Version ?\}\} golang\.org/x/tools@latest$' "$GO_LOG" || {
			cat "$GO_LOG" >&2
			fail "goimports.yml did not resolve ancestor module golang.org/x/tools@latest"
		}
		if grep -q '^INSTALL ' "$GO_LOG"; then
			cat "$GO_LOG" >&2
			fail "goimports.yml reinstalled on matching ancestor module"
		fi
	) &
	PIDS="$PIDS $!"
fi

# Scenario 10: setup_dev_offline=true skips go list -m and go install when the
# tool is already installed.
(
	setup_case s10
	install_fake_bin decide
	FAKE_INSTALLED_VER="v0.1.0" \
	FAKE_INSTALLED_GO="go1.27.4" \
	FAKE_TOOLCHAIN_GO="go1.27.4" \
	FAKE_LATEST_VER="v0.2.0" \
		run_pb -e setup_dev_offline=true "${SCRIPT_DIR}/decide.yml"
	if grep -q '^go list ' "$GO_LOG"; then
		cat "$GO_LOG" >&2
		fail "decide.yml ran go list -m in offline mode when already installed"
	fi
	if grep -q '^INSTALL ' "$GO_LOG"; then
		cat "$GO_LOG" >&2
		fail "decide.yml ran go install in offline mode when already installed"
	fi
) &
PIDS="$PIDS $!"

# Scenario 11: setup_dev_offline=true still runs go install when the tool is
# not installed so local GOPROXY mirrors can populate it.
(
	setup_case s11
	FAKE_INSTALLED_VER="" \
	FAKE_TOOLCHAIN_GO="go1.27.4" \
		run_pb -e setup_dev_offline=true "${SCRIPT_DIR}/decide.yml"
	if grep -q '^go list ' "$GO_LOG"; then
		cat "$GO_LOG" >&2
		fail "decide.yml ran go list -m in offline mode when not installed"
	fi
	grep -qxF 'INSTALL github.com/chorong-sh/chorong/decide/cmd/decide@latest' "$GO_LOG" || {
		cat "$GO_LOG" >&2
		fail "decide.yml did not run go install in offline mode when not installed"
	}
) &
PIDS="$PIDS $!"

# shellcheck disable=SC2086  # PIDS is space-separated integer PIDs.
ansible_test_wait_pids $PIDS || exit 1

echo "PASS: all go_install_version tests passed"
