#!/bin/sh
# Tests for ensure.sh SSH pre-check scoping and --no-ssh-check.
set -eu

fail() {
    printf 'FAIL: %s\n' "$1" >&2
    exit 1
}

assert_eq() {
    _label="$1"
    _got="$2"
    _want="$3"
    if [ "$_got" != "$_want" ]; then
        fail "$_label: got '$_got', want '$_want'"
    fi
}

SCRIPT_DIR=$(cd "$(dirname "$0")" && pwd)
HELPER="${SCRIPT_DIR}/ensure_ssh.sh"
ENSURE="${SCRIPT_DIR}/ensure.sh"
PYTHON=$(command -v python3 || true)
if [ -z "$PYTHON" ]; then
    fail "python3 is required to drive pty/no-tty cases"
fi

sh -n "$HELPER"
sh -n "$ENSURE"
sh -n "$SCRIPT_DIR/ensure_ssh_test.sh"
# shellcheck source=devtools/setup-dev/ansible/ensure_ssh.sh
. "$HELPER"

ROOT=$(mktemp -d)
trap 'rm -rf "$ROOT"' EXIT
export TMPDIR="$ROOT"

# --- Helper unit tests: ensure_ssh_check_needed ---
# Args: no_ssh_check imports_ssh_key imports_hub_client key_exists interactive

if ensure_ssh_check_needed "true" 1 1 0 0; then
    fail "no_ssh_check=true must skip even when hub-client and ssh-key are imported"
fi
if ensure_ssh_check_needed "true" 0 1 1 1; then
    fail "no_ssh_check=true must skip for hub-client"
fi
if ensure_ssh_check_needed "false" 0 0 0 0; then
    fail "non-SSH playbooks must not trigger SSH pre-check"
fi
if ensure_ssh_check_needed "false" 0 0 1 1; then
    fail "non-SSH playbooks must not trigger SSH pre-check even with key"
fi
if ! ensure_ssh_check_needed "false" 0 1 0 1; then
    fail "setup-hub-client interactive without key must trigger SSH pre-check"
fi
if ! ensure_ssh_check_needed "false" 0 1 0 0; then
    fail "setup-hub-client non-interactive without key must trigger SSH pre-check"
fi
if ! ensure_ssh_check_needed "false" 0 1 1 1; then
    fail "setup-hub-client with key must trigger SSH pre-check"
fi
if ensure_ssh_check_needed "false" 1 0 0 1; then
    fail "setup-ssh-key interactive without key must skip pre-check for interactive prompt"
fi
if ! ensure_ssh_check_needed "false" 1 0 0 0; then
    fail "setup-ssh-key non-interactive without key must trigger SSH pre-check"
fi
if ! ensure_ssh_check_needed "false" 1 0 1 1; then
    fail "setup-ssh-key interactive with key must trigger SSH pre-check"
fi
if ! ensure_ssh_check_needed "false" 1 0 1 0; then
    fail "setup-ssh-key non-interactive with key must trigger SSH pre-check"
fi
if ! ensure_ssh_check_needed "false" 1 1 0 1; then
    fail "setup-ssh-key + setup-hub-client interactive without key must trigger SSH pre-check"
fi

# --- PTY and no-TTY test drivers ---
cat >"${ROOT}/pty_answer.py" <<'PY'
import os
import pty
import select
import sys

if len(sys.argv) < 2:
    sys.exit(2)
cmd = sys.argv[1:]
pid, fd = pty.fork()
if pid == 0:
    os.execvp(cmd[0], cmd)
    os._exit(127)

buf = b""
sent_email = False
sent_hw = False
idle = 0
status = 1
while True:
    wpid, status = os.waitpid(pid, os.WNOHANG)
    if wpid != 0:
        while True:
            ready, _, _ = select.select([fd], [], [], 0)
            if not ready:
                break
            try:
                chunk = os.read(fd, 4096)
            except OSError:
                chunk = b""
            if not chunk:
                break
            buf += chunk
        break
    ready, _, _ = select.select([fd], [], [], 1)
    if not ready:
        idle += 1
        if idle >= 20:
            os.kill(pid, 9)
            os.waitpid(pid, 0)
            sys.stderr.buffer.write(b"pty timeout\n")
            sys.stdout.buffer.write(buf)
            sys.exit(124)
        continue
    idle = 0
    try:
        chunk = os.read(fd, 4096)
    except OSError:
        continue
    if not chunk:
        continue
    buf += chunk
    if (not sent_email) and b"Enter your email address for the SSH key comment" in buf:
        os.write(fd, b"user@example.com\n")
        sent_email = True
    if (not sent_hw) and b"Do you have a hardware security key" in buf:
        os.write(fd, b"no\n")
        sent_hw = True

sys.stdout.buffer.write(buf)
if os.WIFEXITED(status):
    sys.exit(os.WEXITSTATUS(status))
sys.exit(1)
PY

cat >"${ROOT}/no_tty.py" <<'PY'
import os
import sys

if len(sys.argv) < 2:
    sys.exit(2)
pid = os.fork()
if pid == 0:
    os.setsid()
    devnull = os.open(os.devnull, os.O_RDONLY)
    os.dup2(devnull, 0)
    os.close(devnull)
    os.execvp(sys.argv[1], sys.argv[1:])
    os._exit(127)
_, status = os.waitpid(pid, 0)
if os.WIFEXITED(status):
    sys.exit(os.WEXITSTATUS(status))
sys.exit(1)
PY

CASE=""
TRACE=""

reset_case() {
    CASE=$(mktemp -d)
    HOME="${CASE}/home"
    mkdir -p "$HOME/.cache/last_upgrade" "$HOME/.cache/setup-dev" \
        "${CASE}/bin" "${CASE}/ansible_collections/community/general"
    export HOME
    touch \
        "$HOME/.cache/last_upgrade/ansible-galaxy-collection" \
        "$HOME/.cache/last_upgrade/brew-update" \
        "$HOME/.cache/last_upgrade/nala-upgrade" \
        "$HOME/.cache/last_upgrade/pip" \
        "$HOME/.cache/last_upgrade/rustup-update" \
        "$HOME/.cache/last_upgrade/termux-pkg-upgrade"

    TRACE="${CASE}/trace"
    : >"$TRACE"
    export TRACE
    PATH="${CASE}/bin:/usr/bin:/bin"
    export PATH

    export GIT_AUTHOR_NAME="Test User"
    export GIT_AUTHOR_EMAIL="test@example.com"
    export GITHUB_USERNAME="testuser"
    unset SSHPASS || true
    unset SSH_AGENT_PID || true
    unset TERMUX_VERSION || true
    unset STUB_SSH_ADD_RC || true

    cat >"${CASE}/bin/ansible" <<EOF
#!/bin/sh
if [ "\${1:-}" = "--version" ]; then
    printf 'ansible [core 2.16.0]\n'
    printf '  ansible python module location = %s/ansible\n' "${CASE}"
    exit 0
fi
exit 0
EOF
    cat >"${CASE}/bin/ansible-playbook" <<'EOF'
#!/bin/sh
printf 'ansible-playbook %s\n' "$*" >>"$TRACE"
printf 'env SSH_KEY_COMMENT=%s SSH_USE_HARDWARE_KEY=%s\n' \
    "${SSH_KEY_COMMENT:-}" "${SSH_USE_HARDWARE_KEY:-}" >>"$TRACE"
exit 0
EOF
    cat >"${CASE}/bin/ansible-galaxy" <<'EOF'
#!/bin/sh
exit 0
EOF
    cat >"${CASE}/bin/ssh-add" <<'EOF'
#!/bin/sh
printf 'ssh-add %s\n' "$*" >>"$TRACE"
exit "${STUB_SSH_ADD_RC:-2}"
EOF
    cat >"${CASE}/bin/brew" <<'EOF'
#!/bin/sh
exit 0
EOF
    cat >"${CASE}/bin/python" <<'EOF'
#!/bin/sh
exit 0
EOF
    cat >"${CASE}/bin/id" <<'EOF'
#!/bin/sh
echo 1000
EOF
    cat >"${CASE}/bin/sudo" <<'EOF'
#!/bin/sh
exit 0
EOF
    cat >"${CASE}/bin/nala" <<'EOF'
#!/bin/sh
exit 0
EOF
    cat >"${CASE}/bin/dpkg" <<'EOF'
#!/bin/sh
exit 0
EOF
    cat >"${CASE}/bin/git" <<'EOF'
#!/bin/sh
exit 0
EOF
    chmod +x \
        "${CASE}/bin/ansible" \
        "${CASE}/bin/ansible-playbook" \
        "${CASE}/bin/ansible-galaxy" \
        "${CASE}/bin/ssh-add" \
        "${CASE}/bin/brew" \
        "${CASE}/bin/python" \
        "${CASE}/bin/id" \
        "${CASE}/bin/sudo" \
        "${CASE}/bin/nala" \
        "${CASE}/bin/dpkg" \
        "${CASE}/bin/git"
}

trace_count() {
    grep -c "^$1" "$TRACE" 2>/dev/null || true
}

run_ensure_nontty() {
    (cd "$SCRIPT_DIR" && "$PYTHON" "${ROOT}/no_tty.py" ./ensure.sh "$@")
}

# --- Helper unit tests: ensure_ssh_key_exists & ensure_ssh_precheck ---
reset_case
if ensure_ssh_key_exists "$HOME"; then
    fail "empty HOME must not have SSH key"
fi
mkdir -p "$HOME/.ssh"
: >"$HOME/.ssh/id_ecdsa_sk"
if ! ensure_ssh_key_exists "$HOME"; then
    fail "id_ecdsa_sk must satisfy ensure_ssh_key_exists"
fi

reset_case
mkdir -p "$HOME/.ssh"
: >"$HOME/.ssh/id_ed25519"
export STUB_SSH_ADD_RC=1
if ensure_ssh_precheck "Linux" 2>"${CASE}/err"; then
    fail "ensure_ssh_precheck must fail when agent has no keys and SSHPASS is unset"
fi
grep -q 'No SSH keys are added to the agent' "${CASE}/err" || fail "missing agent no-keys diagnostic"
export SSHPASS="passphrase"
ensure_ssh_precheck "Linux" || fail "ensure_ssh_precheck must succeed when SSHPASS is set"
unset SSHPASS
export STUB_SSH_ADD_RC=2
export SSH_AGENT_PID=12345
if ensure_ssh_precheck "Darwin" 2>"${CASE}/err"; then
    fail "ensure_ssh_precheck must fail when ssh-add returns 2"
fi
grep -q 'SSH agent is running but has no keys loaded' "${CASE}/err" || fail "missing SSH_AGENT_PID diagnostic"

# --- Non-SSH playbooks do not trigger SSH pre-check ---
for _pb in rg docker; do
    reset_case
    if ! run_ensure_nontty "$_pb" >"${CASE}/out" 2>"${CASE}/err"; then
        fail "$_pb failed without SSH key: $(cat "${CASE}/err")"
    fi
    assert_eq "$_pb ssh-add calls" "$(trace_count 'ssh-add ')" "0"
    assert_eq "$_pb ansible-playbook calls" "$(trace_count 'ansible-playbook ')" "1"
    grep -q "ansible-playbook .*-i inventory.ini ${_pb}.yml" "$TRACE" ||
        fail "$_pb did not run ${_pb}.yml: $(cat "$TRACE")"
done

# --- setup-hub-client.yml triggers SSH pre-check unless --no-ssh-check is set ---
reset_case
if run_ensure_nontty setup-hub-client >"${CASE}/out" 2>"${CASE}/err"; then
    fail "setup-hub-client without SSH key must fail"
fi
grep -q 'Error: No SSH key found.' "${CASE}/err" ||
    fail "setup-hub-client missing-key diagnostic not printed: $(cat "${CASE}/err")"
assert_eq "setup-hub-client missing key playbook calls" "$(trace_count 'ansible-playbook ')" "0"

reset_case
mkdir -p "$HOME/.ssh"
: >"$HOME/.ssh/id_ed25519"
export STUB_SSH_ADD_RC=2
if run_ensure_nontty setup-hub-client >"${CASE}/out" 2>"${CASE}/err"; then
    fail "setup-hub-client without ssh-agent must fail"
fi
grep -q 'SSH agent is not running' "${CASE}/err" ||
    fail "setup-hub-client missing-agent diagnostic not printed: $(cat "${CASE}/err")"
assert_eq "setup-hub-client no agent playbook calls" "$(trace_count 'ansible-playbook ')" "0"

reset_case
if ! run_ensure_nontty --no-ssh-check setup-hub-client >"${CASE}/out" 2>"${CASE}/err"; then
    fail "setup-hub-client --no-ssh-check must succeed without SSH key: $(cat "${CASE}/err")"
fi
assert_eq "setup-hub-client --no-ssh-check ssh-add calls" "$(trace_count 'ssh-add ')" "0"
assert_eq "setup-hub-client --no-ssh-check playbook calls" "$(trace_count 'ansible-playbook ')" "1"
if grep -q -- '--no-ssh-check' "$TRACE"; then
    fail "--no-ssh-check was forwarded to ansible-playbook: $(cat "$TRACE")"
fi

# --- setup-ssh-key.yml non-interactive missing-key & existing-key-without-agent diagnostics ---
reset_case
if run_ensure_nontty setup-ssh-key >"${CASE}/out" 2>"${CASE}/err"; then
    fail "setup-ssh-key non-interactive without SSH key must fail"
fi
grep -q 'Error: No SSH key found.' "${CASE}/err" ||
    fail "setup-ssh-key non-interactive missing-key diagnostic not printed: $(cat "${CASE}/err")"
assert_eq "setup-ssh-key non-interactive missing-key playbook calls" "$(trace_count 'ansible-playbook ')" "0"

reset_case
if run_ensure_nontty profile-minimal >"${CASE}/out" 2>"${CASE}/err"; then
    fail "profile-minimal non-interactive without SSH key must fail"
fi
grep -q 'Error: No SSH key found.' "${CASE}/err" ||
    fail "profile-minimal non-interactive missing-key diagnostic not printed: $(cat "${CASE}/err")"

reset_case
mkdir -p "$HOME/.ssh"
: >"$HOME/.ssh/id_ed25519"
export STUB_SSH_ADD_RC=2
if run_ensure_nontty setup-ssh-key >"${CASE}/out" 2>"${CASE}/err"; then
    fail "setup-ssh-key with key on disk and agent not running must fail"
fi
grep -q 'SSH agent is not running' "${CASE}/err" ||
    fail "setup-ssh-key existing-key agent-not-running diagnostic not printed: $(cat "${CASE}/err")"
assert_eq "setup-ssh-key no agent playbook calls" "$(trace_count 'ansible-playbook ')" "0"

reset_case
mkdir -p "$HOME/.ssh"
: >"$HOME/.ssh/id_ed25519"
export STUB_SSH_ADD_RC=1
if run_ensure_nontty setup-ssh-key >"${CASE}/out" 2>"${CASE}/err"; then
    fail "setup-ssh-key with key on disk and unloaded agent without SSHPASS must fail"
fi
grep -q 'No SSH keys are added to the agent' "${CASE}/err" ||
    fail "setup-ssh-key unloaded-agent diagnostic not printed: $(cat "${CASE}/err")"

reset_case
mkdir -p "$HOME/.ssh"
: >"$HOME/.ssh/id_ed25519"
export STUB_SSH_ADD_RC=1
export SSHPASS="secret"
if ! run_ensure_nontty setup-ssh-key >"${CASE}/out" 2>"${CASE}/err"; then
    fail "setup-ssh-key with key on disk, unloaded agent, and SSHPASS must succeed: $(cat "${CASE}/err")"
fi
assert_eq "setup-ssh-key SSHPASS playbook calls" "$(trace_count 'ansible-playbook ')" "1"

# --- setup-ssh-key.yml interactive without existing key reaches key-generation prompt ---
reset_case
export STUB_SSH_ADD_RC=2
if ! (cd "$SCRIPT_DIR" && "$PYTHON" "${ROOT}/pty_answer.py" ./ensure.sh setup-ssh-key >"${CASE}/pty.out" 2>&1); then
    fail "setup-ssh-key interactive without key must succeed: $(cat "${CASE}/pty.out")"
fi
grep -q 'Enter your email address for the SSH key comment' "${CASE}/pty.out" ||
    fail "interactive key-generation prompt did not run: $(cat "${CASE}/pty.out")"
assert_eq "interactive setup-ssh-key ssh-add calls" "$(trace_count 'ssh-add ')" "0"
assert_eq "interactive setup-ssh-key playbook calls" "$(trace_count 'ansible-playbook ')" "1"
grep -q 'env SSH_KEY_COMMENT=user@example.com SSH_USE_HARDWARE_KEY=no' "$TRACE" ||
    fail "interactive key-generation env vars not exported: $(cat "$TRACE")"

echo "PASS"
