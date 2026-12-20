#!/bin/sh
# Tests for ansible become password detection helpers.
set -eu

fail() {
    echo "FAIL: $1" >&2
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
sh -n "$SCRIPT_DIR/ansible_become.sh"
sh -n "$SCRIPT_DIR/ansible_become_test.sh"
# shellcheck disable=SC1091  # Sourced from the same directory as this script
. "$SCRIPT_DIR/ansible_become.sh"

# --- ansible_flags_ask_become ---

if ansible_flags_ask_become; then
    fail "empty flags must not ask become pass"
fi
if ansible_flags_ask_become -v --check; then
    fail "-v --check must not ask become pass"
fi
if ! ansible_flags_ask_become -K; then
    fail "-K must ask become pass"
fi
if ! ansible_flags_ask_become -v -K --check; then
    fail "-K among other flags must ask become pass"
fi
if ! ansible_flags_ask_become --ask-become-pass; then
    fail "--ask-become-pass must ask become pass"
fi
if ansible_flags_ask_become --keep; then
    fail "--keep must not be treated as --ask-become-pass"
fi

# --- ansible_become_has_password ---

if ansible_become_has_password; then
    fail "no flags and no env must not have a become password"
fi
if ! ansible_become_has_password -K; then
    fail "-K must count as having a become password"
fi
export ANSIBLE_BECOME_PASS=secret
if ! ansible_become_has_password; then
    fail "ANSIBLE_BECOME_PASS must count as having a become password"
fi
unset ANSIBLE_BECOME_PASS
export ANSIBLE_SUDO_PASS=secret
if ! ansible_become_has_password; then
    fail "ANSIBLE_SUDO_PASS must count as having a become password"
fi
unset ANSIBLE_SUDO_PASS

# --- ansible_become_extra_flags ---
# Args: INTERACTIVE ALREADY_HAS_PASSWORD PASSWORDLESS
# Prints -K when an interactive session needs a become password.

_got=$(ansible_become_extra_flags 1 1 0) || fail "already-has-password must succeed"
assert_eq "already has password" "$_got" ""

_got=$(ansible_become_extra_flags 1 0 1) || fail "passwordless must succeed"
assert_eq "passwordless" "$_got" ""

_got=$(ansible_become_extra_flags 0 0 1) || fail "non-interactive passwordless must succeed"
assert_eq "non-interactive passwordless" "$_got" ""

_got=$(ansible_become_extra_flags 1 0 0) || fail "interactive without passwordless must succeed"
assert_eq "interactive asks" "$_got" "-K"

if _got=$(ansible_become_extra_flags 0 0 0); then
    fail "non-interactive without passwordless must fail, got '$_got'"
fi

# --- ansible_sudo_passwordless with PATH stubs ---

_tmp=$(mktemp -d)
trap 'rm -rf "$_tmp"' EXIT

# Fake id returning non-root UID so the sudo -n probe is exercised even in root containers.
cat > "$_tmp/id" <<'EOF'
#!/bin/sh
echo 1000
EOF
chmod +x "$_tmp/id"

# Fake sudo that succeeds: treat as passwordless.
cat > "$_tmp/sudo" <<'EOF'
#!/bin/sh
exit 0
EOF
chmod +x "$_tmp/sudo"

# Fake setsid -w that execs the rest of the command line.
cat > "$_tmp/setsid" <<'EOF'
#!/bin/sh
if [ "$1" = "-w" ] || [ "$1" = "--wait" ]; then
    shift
fi
exec "$@"
EOF
chmod +x "$_tmp/setsid"

_old_path=$PATH
PATH="$_tmp:$PATH"
export PATH
if ! ansible_sudo_passwordless; then
    PATH="$_old_path"
    fail "successful sudo -n must count as passwordless"
fi

# Fake sudo that requires a password.
cat > "$_tmp/sudo" <<'EOF'
#!/bin/sh
echo "sudo: a password is required" >&2
exit 1
EOF
chmod +x "$_tmp/sudo"
if ansible_sudo_passwordless; then
    PATH="$_old_path"
    fail "sudo -n failure must not count as passwordless"
fi
PATH="$_old_path"

# --- sudo-rs become executable ---

_rs_tmp=$(mktemp -d)
trap 'rm -rf "$_tmp" "$_rs_tmp"' EXIT

cat > "$_rs_tmp/sudo" <<'EOF'
#!/bin/sh
if [ "$1" = "-V" ]; then
    echo "sudo-rs 0.2.13"
    exit 0
fi
echo "sudo: a password is required" >&2
exit 1
EOF
cat > "$_rs_tmp/sudo.ws" <<'EOF'
#!/bin/sh
exit 0
EOF
chmod +x "$_rs_tmp/sudo" "$_rs_tmp/sudo.ws"

PATH="$_rs_tmp:$PATH"
export PATH
unset ANSIBLE_BECOME_EXE
ansible_use_classic_sudo_for_become
assert_eq "sudo-rs selects sudo.ws" "${ANSIBLE_BECOME_EXE:-}" "$_rs_tmp/sudo.ws"

ANSIBLE_BECOME_EXE=/custom/sudo
export ANSIBLE_BECOME_EXE
ansible_use_classic_sudo_for_become
assert_eq "explicit become exe kept" "$ANSIBLE_BECOME_EXE" "/custom/sudo"
unset ANSIBLE_BECOME_EXE

cat > "$_rs_tmp/sudo" <<'EOF'
#!/bin/sh
if [ "$1" = "-V" ]; then
    echo "Sudo version 1.9.17p2"
    exit 0
fi
exit 1
EOF
chmod +x "$_rs_tmp/sudo"
ansible_use_classic_sudo_for_become
if [ -n "${ANSIBLE_BECOME_EXE:-}" ]; then
    fail "classic sudo must not set ANSIBLE_BECOME_EXE, got '$ANSIBLE_BECOME_EXE'"
fi

rm -f "$_rs_tmp/sudo.ws"
cat > "$_rs_tmp/sudo" <<'EOF'
#!/bin/sh
if [ "$1" = "-V" ]; then
    echo "sudo-rs 0.2.13"
    exit 0
fi
exit 1
EOF
chmod +x "$_rs_tmp/sudo"
# Drop the rest of PATH so the system sudo.ws cannot satisfy command -v.
PATH="$_rs_tmp"
ansible_use_classic_sudo_for_become
if [ -n "${ANSIBLE_BECOME_EXE:-}" ]; then
    fail "missing sudo.ws must leave ANSIBLE_BECOME_EXE unset, got '$ANSIBLE_BECOME_EXE'"
fi

PATH="$_old_path"
unset ANSIBLE_BECOME_EXE

# --- ansible_sudo_passwordless without setsid passes -k ---

_nosetsid_tmp=$(mktemp -d)
trap 'rm -rf "$_tmp" "$_rs_tmp" "$_nosetsid_tmp"' EXIT

cat > "$_nosetsid_tmp/id" <<'EOF'
#!/bin/sh
echo 1000
EOF
cat > "$_nosetsid_tmp/sudo" <<'EOF'
#!/bin/sh
for _a in "$@"; do
    if [ "$_a" = "-k" ]; then
        exit 0
    fi
done
exit 1
EOF
chmod +x "$_nosetsid_tmp/id" "$_nosetsid_tmp/sudo"

PATH="$_nosetsid_tmp"
export PATH
if ! ansible_sudo_passwordless; then
    PATH="$_old_path"
    fail "without setsid, ansible_sudo_passwordless must pass -k to ignore TTY tickets"
fi
PATH="$_old_path"

# --- ansible_flags_check_mode ---

if ansible_flags_check_mode; then
    fail "empty flags must not be check mode"
fi
if ansible_flags_check_mode -v -K; then
    fail "-v -K must not be check mode"
fi
if ! ansible_flags_check_mode --check; then
    fail "--check must be check mode"
fi
if ! ansible_flags_check_mode -v -C; then
    fail "-C among flags must be check mode"
fi
if ansible_flags_check_mode --check-mode; then
    fail "--check-mode must not match --check"
fi

# --- ansible_darwin_has_sudo_auth ---

unset SUDO_ASKPASS
if ansible_darwin_has_sudo_auth; then
    fail "unset SUDO_ASKPASS must not count as darwin sudo auth"
fi
if ! ansible_darwin_has_sudo_auth "-e ansible_become_password=secret"; then
    fail "ansible_become_password extra-var must count as darwin sudo auth"
fi
SUDO_ASKPASS=/usr/local/bin/askpass
export SUDO_ASKPASS
if ! ansible_darwin_has_sudo_auth; then
    fail "SUDO_ASKPASS must count as darwin sudo auth"
fi
unset SUDO_ASKPASS

# --- ansible_darwin_askpass_action ---

_got=$(ansible_darwin_askpass_action 1 1 0) || fail "already-has-auth must succeed"
assert_eq "darwin already has auth" "$_got" ""

_got=$(ansible_darwin_askpass_action 1 0 1) || fail "darwin passwordless must succeed"
assert_eq "darwin passwordless" "$_got" ""

_got=$(ansible_darwin_askpass_action 0 0 1) || fail "darwin non-interactive passwordless must succeed"
assert_eq "darwin non-interactive passwordless" "$_got" ""

_got=$(ansible_darwin_askpass_action 1 0 0) || fail "darwin interactive without auth must prompt"
assert_eq "darwin interactive prompts" "$_got" "prompt"

if _got=$(ansible_darwin_askpass_action 0 0 0); then
    fail "darwin non-interactive without auth must fail, got '$_got'"
fi

# --- ansible_playbooks_need_darwin_sudo ---

_pb_tmp=$(mktemp -d)
trap 'rm -rf "$_tmp" "$_rs_tmp" "$_nosetsid_tmp" "$_pb_tmp"' EXIT

cat > "$_pb_tmp/plain.yml" <<'EOF'
- name: Plain
  hosts: all
  tasks:
    - name: Install something
      community.general.homebrew:
        name: jq
EOF
cat > "$_pb_tmp/tlmgr.yml" <<'EOF'
- name: Ensure tlmgr is present
  hosts: all
  tasks:
    - name: Install tlmgr on MacOS via cask
      community.general.homebrew_cask:
        name: mactex
        state: present
        sudo_password: "{{ ansible_become_password | default(omit, true) }}"
EOF
cat > "$_pb_tmp/other-sudo.yml" <<'EOF'
- name: Ensure other cask is present
  hosts: all
  tasks:
    - name: Install other cask
      community.general.homebrew_cask:
        name: wireshark
        sudo_password: "{{ ansible_become_password | default(omit, true) }}"
EOF

if ansible_playbooks_need_darwin_sudo "$_pb_tmp/plain.yml"; then
    fail "plain playbook must not need darwin sudo"
fi

# With tlmgr missing from both PATH and ANSIBLE_TLMGR_BIN, tlmgr.yml needs sudo.
mkdir -p "$_pb_tmp/emptybin"
cat > "$_pb_tmp/fake-tlmgr" <<'EOF'
#!/bin/sh
exit 0
EOF
chmod +x "$_pb_tmp/fake-tlmgr"
ANSIBLE_TLMGR_BIN="$_pb_tmp/missing-tlmgr"
export ANSIBLE_TLMGR_BIN
_saved_path=$PATH
# Keep grep on PATH while excluding any real tlmgr.
_grep_dir=$(dirname "$(command -v grep)")
PATH="$_pb_tmp/emptybin:$_grep_dir"
export PATH
if ! ansible_playbooks_need_darwin_sudo "$_pb_tmp/plain.yml" "$_pb_tmp/tlmgr.yml"; then
    PATH="$_saved_path"
    fail "tlmgr.yml must need darwin sudo when tlmgr is not installed"
fi

# When ANSIBLE_TLMGR_BIN exists and is executable, tlmgr.yml is skipped.
ANSIBLE_TLMGR_BIN="$_pb_tmp/fake-tlmgr"
export ANSIBLE_TLMGR_BIN
if ansible_playbooks_need_darwin_sudo "$_pb_tmp/plain.yml" "$_pb_tmp/tlmgr.yml"; then
    PATH="$_saved_path"
    fail "tlmgr.yml must not need darwin sudo when ANSIBLE_TLMGR_BIN exists"
fi

# Another sudo_password playbook still requires darwin sudo even if tlmgr exists.
if ! ansible_playbooks_need_darwin_sudo "$_pb_tmp/tlmgr.yml" "$_pb_tmp/other-sudo.yml"; then
    PATH="$_saved_path"
    fail "other sudo_password playbook must need darwin sudo"
fi
PATH="$_saved_path"
unset ANSIBLE_TLMGR_BIN

# --- ansible_create_sudo_askpass_dir ---

_space_tmpdir="$_pb_tmp/dir with spaces"
mkdir -p "$_space_tmpdir"
_tricky_pw="  -n p'a\"s\\s \$HOME \`id\`  "
_ask_dir=$(TMPDIR="$_space_tmpdir" ansible_create_sudo_askpass_dir "$_tricky_pw")
trap 'rm -rf "$_tmp" "$_rs_tmp" "$_nosetsid_tmp" "$_pb_tmp" "$_ask_dir"' EXIT
[ -x "$_ask_dir/askpass" ] || fail "askpass script must be executable"
_got_pw=$("$_ask_dir/askpass")
assert_eq "askpass reproduces tricky password verbatim" "$_got_pw" "$_tricky_pw"
# Verify permissions are restricted (no group/other bits).
[ -n "$(find "$_ask_dir" -maxdepth 0 -perm 700)" ] || fail "askpass dir must have mode 0700"
[ -n "$(find "$_ask_dir/pw" -maxdepth 0 -perm 600)" ] || fail "askpass pw must have mode 0600"
[ -n "$(find "$_ask_dir/askpass" -maxdepth 0 -perm 700)" ] || fail "askpass script must have mode 0700"
rm -rf "$_ask_dir"

# --- ansible_prompt_darwin_sudo_askpass ---

_prompt_bin="$_pb_tmp/prompt_bin"
mkdir -p "$_prompt_bin"
cat > "$_prompt_bin/sudo" <<'EOF'
#!/bin/sh
_saw_k=0
_saw_A=0
for _a in "$@"; do
    case "$_a" in
        -k) _saw_k=1 ;;
        -A) _saw_A=1 ;;
    esac
done
[ "$_saw_k" -eq 1 ] && [ "$_saw_A" -eq 1 ] || exit 2
[ -n "${SUDO_ASKPASS:-}" ] || exit 3
_pw=$("$SUDO_ASKPASS")
[ "$_pw" = "correct-horse" ]
EOF
chmod +x "$_prompt_bin/sudo"

PATH="$_prompt_bin:$_old_path"
export PATH
unset SUDO_ASKPASS ANSIBLE_DARWIN_ASKPASS_DIR
if ! printf '%s\n%s\n' "wrong-pass" "correct-horse" | (
    ansible_prompt_darwin_sudo_askpass >/dev/null 2>&1 || exit 1
    [ -n "${SUDO_ASKPASS:-}" ] || exit 2
    [ -x "$SUDO_ASKPASS" ] || exit 3
    [ "$("$SUDO_ASKPASS")" = "correct-horse" ] || exit 4
    rm -rf "$ANSIBLE_DARWIN_ASKPASS_DIR"
); then
    PATH="$_old_path"
    fail "ansible_prompt_darwin_sudo_askpass must retry and export SUDO_ASKPASS"
fi

if printf '%s\n%s\n%s\n' "bad1" "bad2" "bad3" | ansible_prompt_darwin_sudo_askpass >/dev/null 2>&1; then
    PATH="$_old_path"
    fail "ansible_prompt_darwin_sudo_askpass must fail after 3 bad attempts"
fi
PATH="$_old_path"

# --- ensure.sh darwin SUDO_ASKPASS wiring ---

_ensure="$SCRIPT_DIR/ensure.sh"
grep -q 'ANSIBLE_DARWIN_ASKPASS_DIR' "$_ensure" ||
    fail "ensure.sh must clean up ANSIBLE_DARWIN_ASKPASS_DIR"
grep -q 'ansible_playbooks_need_darwin_sudo' "$_ensure" ||
    fail "ensure.sh must check ansible_playbooks_need_darwin_sudo"
grep -q 'ansible_prompt_darwin_sudo_askpass' "$_ensure" ||
    fail "ensure.sh must call ansible_prompt_darwin_sudo_askpass"

echo "All ansible_become tests passed."
