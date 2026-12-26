#!/bin/sh
# setup-fork-keeper.yml reads fork_keeper_cron_enabled from the per-machine
# vars file ($XDG_CONFIG_HOME or ~/.config)/setup-dev/vars.yml, and -e still
# overrides it. The playbook runs in --check mode with only the cron tasks
# (--tags fork_keeper_cron), a temp HOME, and a fake crontab first on PATH,
# so the real crontab is never read or written.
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
PLAYBOOK="${SCRIPT_DIR}/setup-fork-keeper.yml"
INVENTORY="${SCRIPT_DIR}/inventory.ini"

# shellcheck disable=SC1091  # Sourced from the same directory as this script.
. "${SCRIPT_DIR}/ansible_test_env.sh"
ansible_test_init_env 1

ROOT=$(mktemp -d)
trap 'rm -rf "$ROOT"' EXIT

mkdir -p "${ROOT}/bin"
unset XDG_CONFIG_HOME

# Fake crontab: an empty table for -l; anything else would be a write.
cat >"${ROOT}/bin/crontab" <<'EOF'
#!/bin/sh
printf 'crontab %s\n' "$*" >>"$TRACE"
case "$*" in
    -l | *" -l") exit 0 ;;
esac
echo "fake crontab: unexpected write: $*" >&2
exit 1
EOF
chmod +x "${ROOT}/bin/crontab"
PATH="${ROOT}/bin:${PATH}"
export PATH

# setup_case NAME initializes isolated HOME, TRACE, OUT, and Ansible temp dirs.
setup_case() {
	_case_dir="${ROOT}/$1"
	HOME="${_case_dir}/home"
	TRACE="${_case_dir}/crontab-trace"
	OUT="${_case_dir}/out"
	FACTS_JSON="${_case_dir}/facts.json"
	VARS="${HOME}/.config/setup-dev/vars.yml"
	export HOME TRACE
	export ANSIBLE_HOME="${_case_dir}/ansible"
	export ANSIBLE_LOCAL_TEMP="${_case_dir}/ansible-local"
	export ANSIBLE_REMOTE_TEMP="${_case_dir}/ansible-remote"
	mkdir -p "$HOME"
	: >"$TRACE"
}

# run_playbook runs the cron tasks in check mode; extra args go to
# ansible-playbook.
run_playbook() {
	: >"$TRACE"
	ansible_test_write_facts "$FACTS_JSON"
	if ! ansible-playbook -i "$INVENTORY" --check --tags fork_keeper_cron \
		-e "@${FACTS_JSON}" \
		-e "user_bin_directory=${HOME}/.local/bin" \
		"$@" "$PLAYBOOK" >"$OUT" 2>&1; then
		cat "$OUT" >&2
		fail "ansible-playbook failed: $*"
	fi
	if grep -q 'libc.so' "$OUT"; then
		echo "SKIP: ansible-playbook cannot run in sandbox (libc issue)"
		exit 0
	fi
}

# run_config_playbook writes forks.json into the isolated temp HOME using
# --tags fork_keeper_config (never touching crontab).
run_config_playbook() {
	ansible_test_write_facts "$FACTS_JSON"
	if ! ansible-playbook -i "$INVENTORY" --tags fork_keeper_config \
		-e "@${FACTS_JSON}" \
		-e "user_bin_directory=${HOME}/.local/bin" \
		"$PLAYBOOK" >"$OUT" 2>&1; then
		cat "$OUT" >&2
		fail "ansible-playbook (config) failed"
	fi
	if grep -q 'libc.so' "$OUT"; then
		echo "SKIP: ansible-playbook cannot run in sandbox (libc issue)"
		exit 0
	fi
}

# task_result prints the first result word (ok, changed, skipping) after the
# TASK line with the given name.
task_result() {
	awk -v name="TASK [$1]" '
        index($0, name) == 1 { found = 1; next }
        found && /^(ok|changed|skipping|fatal):/ { sub(/:.*/, ""); print; exit }
        found && /^TASK \[/ { exit }
    ' "$OUT"
}

REMOVE="Remove the fork-keeper cron entry on machines that are not designated"
SCHEDULE="Schedule fork-keeper with cron"

expect_removed() {
	_label="$1"
	_rm=$(task_result "$REMOVE")
	_sched=$(task_result "$SCHEDULE")
	case "$_rm" in
	ok | changed) ;;
	*)
		cat "$OUT" >&2
		fail "${_label}: remove task got '${_rm}', want it to run"
		;;
	esac
	case "$_sched" in
	skipping | "") ;;
	*)
		cat "$OUT" >&2
		fail "${_label}: schedule task got '${_sched}', want skipping"
		;;
	esac
}

expect_scheduled() {
	_label="$1"
	_rm=$(task_result "$REMOVE")
	_sched=$(task_result "$SCHEDULE")
	case "$_rm" in
	skipping | "") ;;
	*)
		cat "$OUT" >&2
		fail "${_label}: remove task got '${_rm}', want skipping"
		;;
	esac
	if [ "$_sched" != "changed" ]; then
		cat "$OUT" >&2
		fail "${_label}: schedule task got '${_sched}', want changed"
	fi
}

expect_fake_crontab_used() {
	if ! grep -q '^crontab ' "$TRACE"; then
		cat "$OUT" >&2
		fail "$1: the fake crontab was not called"
	fi
}

write_vars() {
	mkdir -p "$(dirname "$1")"
	printf 'fork_keeper_cron_enabled: %s\n' "$2" >"$1"
}

PIDS=""

# --- no persisted value, no -e: the entry is removed ---
(
	setup_case no_vars
	run_playbook
	expect_removed "no vars file"
	expect_fake_crontab_used "no vars file"
) &
PIDS="$PIDS $!"

# --- persisted true, no -e: the entry is installed ---
(
	setup_case persisted_true
	write_vars "$VARS" true
	run_playbook
	expect_scheduled "persisted true"
	expect_fake_crontab_used "persisted true"
) &
PIDS="$PIDS $!"

# --- persisted true, -e false: -e wins and the entry is removed ---
(
	setup_case override_false
	write_vars "$VARS" true
	run_playbook -e fork_keeper_cron_enabled=false
	expect_removed "persisted true, -e false"
) &
PIDS="$PIDS $!"

# --- no persisted value, -e true: the entry is installed ---
(
	setup_case cli_true
	run_playbook -e fork_keeper_cron_enabled=true
	expect_scheduled "-e true"
) &
PIDS="$PIDS $!"

# --- XDG_CONFIG_HOME moves the vars file ---
(
	setup_case xdg_true
	XDG_CONFIG_HOME="${ROOT}/xdg_true/xdg"
	export XDG_CONFIG_HOME
	write_vars "${XDG_CONFIG_HOME}/setup-dev/vars.yml" true
	run_playbook
	expect_scheduled "XDG_CONFIG_HOME vars file"
) &
PIDS="$PIDS $!"

# --- default forks.json sets top-level agy reviewer_cmd with no per-fork agent ---
(
	setup_case config_default
	write_vars "$VARS" true
	run_config_playbook
	_cfg="${HOME}/.config/fork-keeper/forks.json"
	python3 - "$_cfg" <<'PY' || fail "default forks.json validation failed"
import json, sys
with open(sys.argv[1], encoding="utf-8") as f:
    cfg = json.load(f)
cmd = cfg.get("reviewer_cmd")
assert isinstance(cmd, list) and cmd[0] == "agy", f"unexpected reviewer_cmd: {cmd!r}"
assert "--add-dir" in cmd and "{out}" in cmd, f"missing --add-dir {{out}}: {cmd!r}"
assert "--disable-slash-commands" not in cmd, f"slash commands disabled: {cmd!r}"
assert '{"enableTerminalSandbox":false}' in cmd, f"missing sandbox setting: {cmd!r}"
prompt = "/fork-keeper sync --out {out} -b {branch}"
assert prompt in cmd, f"missing /fork-keeper prompt: {cmd!r}"
p_idx = cmd.index("-p")
assert p_idx + 1 < len(cmd) and cmd[p_idx + 1] == prompt, (
    f"-p must immediately precede the prompt, got: {cmd!r}"
)
forks = cfg.get("forks")
assert isinstance(forks, list) and len(forks) > 0, f"missing forks: {forks!r}"
for fork in forks:
    assert "agent" not in fork, f"fork still sets agent: {fork!r}"
    assert "reviewer_cmd" not in fork, f"fork unexpectedly sets reviewer_cmd: {fork!r}"
PY
) &
PIDS="$PIDS $!"

# --- empty fork_keeper_reviewer_cmd omits reviewer_cmd for standalone mode ---
(
	setup_case config_standalone
	mkdir -p "$(dirname "$VARS")"
	cat >"$VARS" <<'EOF'
fork_keeper_cron_enabled: true
fork_keeper_reviewer_cmd: []
EOF
	run_config_playbook
	_cfg="${HOME}/.config/fork-keeper/forks.json"
	python3 - "$_cfg" <<'PY' || fail "standalone forks.json validation failed"
import json, sys
with open(sys.argv[1], encoding="utf-8") as f:
    cfg = json.load(f)
assert "reviewer_cmd" not in cfg, f"expected reviewer_cmd omitted, got {cfg!r}"
assert len(cfg.get("forks", [])) > 0, f"missing forks: {cfg!r}"
PY
) &
PIDS="$PIDS $!"

# shellcheck disable=SC2086  # PIDS is space-separated integer PIDs.
ansible_test_wait_pids $PIDS || exit 1

echo "PASS"
