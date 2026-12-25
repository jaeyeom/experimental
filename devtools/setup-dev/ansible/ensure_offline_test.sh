#!/bin/sh
# Tests for ensure.sh --offline mode.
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

file_hash() {
    if command -v sha256sum >/dev/null 2>&1; then
        sha256sum "$1" | cut -d' ' -f1
    elif command -v shasum >/dev/null 2>&1; then
        shasum -a 256 "$1" | cut -d' ' -f1
    elif command -v openssl >/dev/null 2>&1; then
        openssl dgst -sha256 "$1" | awk '{print $NF}'
    else
        fail "no SHA256 tool available"
    fi
}

SCRIPT_DIR=$(cd "$(dirname "$0")" && pwd)
ENSURE="${SCRIPT_DIR}/ensure.sh"

sh -n "$ENSURE"
sh -n "$SCRIPT_DIR/ensure_args.sh"
sh -n "$SCRIPT_DIR/ensure_offline_test.sh"

ROOT=$(mktemp -d "${TEST_TMPDIR:-${TMPDIR:-/tmp}}/ensure_offline_test.XXXXXX")
trap 'rm -rf "$ROOT"' EXIT

CASE=""
TRACE=""
NET_TRACE=""

reset_case() {
    _os="$1"
    _ansible_mode="${2:-ok}"

    CASE=$(mktemp -d "${ROOT}/case.XXXXXX")
    HOME="${CASE}/home"
    mkdir -p "$HOME/.cache/last_upgrade" "$HOME/.cache/setup-dev" "${CASE}/bin"
    export HOME

    TRACE="${CASE}/trace"
    NET_TRACE="${CASE}/net_trace"
    : >"$TRACE"
    : >"$NET_TRACE"
    export TRACE NET_TRACE
    export STUB_OS="$_os"
    export STUB_ANSIBLE_MODE="$_ansible_mode"

    PATH="${CASE}/bin:/usr/bin:/bin"
    export PATH
    unset TERMUX_VERSION || true
    unset VERIFIED_RUN_OFFLINE || true
    unset GITHUB_TOKEN || true

    cat >"${CASE}/bin/uname" <<'EOF'
#!/bin/sh
if [ "${1:-}" = "-m" ]; then
    echo "arm64"
else
    echo "${STUB_OS}"
fi
EOF

    if [ "$_ansible_mode" != "missing" ]; then
        cat >"${CASE}/bin/ansible" <<EOF
#!/bin/sh
if [ "\${1:-}" = "--version" ]; then
    if [ "\${STUB_ANSIBLE_MODE}" = "old" ]; then
        printf 'ansible [core 2.14.3]\n'
    else
        printf 'ansible [core 2.16.0]\n'
    fi
    printf '  ansible python module location = %s/ansible\n' "${CASE}"
    exit 0
fi
exit 0
EOF
        chmod +x "${CASE}/bin/ansible"
    fi

    cat >"${CASE}/bin/ansible-playbook" <<'EOF'
#!/bin/sh
printf 'ansible-playbook' >>"$TRACE"
for _arg in "$@"; do
    printf ' [%s]' "$_arg" >>"$TRACE"
done
printf '\n' >>"$TRACE"
printf 'VERIFIED_RUN_OFFLINE=%s\n' "${VERIFIED_RUN_OFFLINE:-}" >>"$TRACE"
exit 0
EOF

    cat >"${CASE}/bin/id" <<'EOF'
#!/bin/sh
echo 1000
EOF

    cat >"${CASE}/bin/python" <<'EOF'
#!/bin/sh
exit 0
EOF

    cat >"${CASE}/bin/sudo" <<'EOF'
#!/bin/sh
case "${1:-}" in
    -n|-k|-v) exit 0 ;;
esac
printf 'sudo %s\n' "$*" >>"$NET_TRACE"
exit 99
EOF

    # Network/bootstrap commands must never be called in --offline mode.
    for _cmd in pkg brew apt nala yum dnf pip pip3 rustup ansible-galaxy curl dpkg; do
        cat >"${CASE}/bin/${_cmd}" <<EOF
#!/bin/sh
printf '%s %s\n' "${_cmd}" "\$*" >>"\$NET_TRACE"
exit 99
EOF
        chmod +x "${CASE}/bin/${_cmd}"
    done

    chmod +x \
        "${CASE}/bin/uname" \
        "${CASE}/bin/ansible-playbook" \
        "${CASE}/bin/id" \
        "${CASE}/bin/python" \
        "${CASE}/bin/sudo"
}

run_ensure() {
    (cd "$SCRIPT_DIR" && ./ensure.sh "$@")
}

assert_no_net_calls() {
    if [ -s "$NET_TRACE" ]; then
        fail "$1: unexpected online command(s): $(cat "$NET_TRACE")"
    fi
}

assert_no_cache_stamps() {
    _stamps=$(find "$HOME/.cache/last_upgrade" -mindepth 1 -maxdepth 1 2>/dev/null || true)
    if [ -n "$_stamps" ]; then
        fail "$1: cache stamp files were modified offline: $_stamps"
    fi
}

assert_offline_playbook_call() {
    _label="$1"
    _pb="$2"
    grep -qF "[-e] [setup_dev_offline=true]" "$TRACE" ||
        fail "$_label: missing -e setup_dev_offline=true in $(cat "$TRACE")"
    if grep -qF "[--offline]" "$TRACE"; then
        fail "$_label: --offline was forwarded to ansible-playbook: $(cat "$TRACE")"
    fi
    grep -qF "VERIFIED_RUN_OFFLINE=1" "$TRACE" ||
        fail "$_label: VERIFIED_RUN_OFFLINE=1 was not exported: $(cat "$TRACE")"
    grep -qF "[${_pb}.yml]" "$TRACE" ||
        fail "$_label: expected playbook ${_pb}.yml in $(cat "$TRACE")"
}

# --- 1. Linux --offline skips bootstrap, upgrades, rustup, and galaxy ---
reset_case Linux ok
if ! run_ensure --offline rg >"${CASE}/out" 2>"${CASE}/err"; then
    fail "Linux --offline rg failed: $(cat "${CASE}/err")"
fi
assert_no_net_calls "Linux --offline"
assert_no_cache_stamps "Linux --offline"
assert_offline_playbook_call "Linux --offline" "rg"

# --- 2. Darwin --offline skips brew bootstrap/update/install, rustup, galaxy ---
reset_case Darwin ok
if ! run_ensure --offline rg >"${CASE}/out" 2>"${CASE}/err"; then
    fail "Darwin --offline rg failed: $(cat "${CASE}/err")"
fi
assert_no_net_calls "Darwin --offline"
assert_no_cache_stamps "Darwin --offline"
assert_offline_playbook_call "Darwin --offline" "rg"

# --- 3. Termux --offline skips pkg upgrade/install, pip, rustup, galaxy ---
reset_case Linux ok
export TERMUX_VERSION="0.118"
if ! run_ensure --offline rg >"${CASE}/out" 2>"${CASE}/err"; then
    fail "Termux --offline rg failed: $(cat "${CASE}/err")"
fi
assert_no_net_calls "Termux --offline"
assert_no_cache_stamps "Termux --offline"
assert_offline_playbook_call "Termux --offline" "rg"
unset TERMUX_VERSION

# --- 4. Missing ansible in --offline fails without installing ---
reset_case Linux missing
if run_ensure --offline rg >"${CASE}/out" 2>"${CASE}/err"; then
    fail "missing ansible --offline must fail"
fi
assert_no_net_calls "missing ansible --offline"
grep -qF "Ansible is not installed" "${CASE}/err" ||
    fail "missing ansible diagnostic missing: $(cat "${CASE}/err")"
grep -qF -- "--offline" "${CASE}/err" ||
    fail "missing ansible diagnostic does not mention --offline: $(cat "${CASE}/err")"
assert_eq "missing ansible playbook calls" "$(grep -c '^ansible-playbook' "$TRACE" || true)" "0"

# --- 5. Too-old ansible in --offline fails without pip upgrade ---
reset_case Linux old
if run_ensure --offline rg >"${CASE}/out" 2>"${CASE}/err"; then
    fail "old ansible --offline must fail"
fi
assert_no_net_calls "old ansible --offline"
grep -qF "Ansible is too old" "${CASE}/err" ||
    fail "old ansible diagnostic missing: $(cat "${CASE}/err")"
grep -qF -- "--offline" "${CASE}/err" ||
    fail "old ansible diagnostic does not mention --offline: $(cat "${CASE}/err")"
assert_eq "old ansible playbook calls" "$(grep -c '^ansible-playbook' "$TRACE" || true)" "0"

# --- 6. pre_approve_urls in --offline uses verified-run check --offline ---
AGY_URL=$(grep 'verified-run exec' "$SCRIPT_DIR/agy.yml" | grep -o 'https://[^ ]*' | head -n 1)
[ -n "$AGY_URL" ] || fail "could not find verified-run exec URL in agy.yml"

# Unapproved URL must fail cleanly without calling curl or ansible-playbook.
reset_case Linux ok
if run_ensure --offline agy </dev/null >"${CASE}/out" 2>"${CASE}/err"; then
    fail "unapproved agy --offline must fail"
fi
assert_no_net_calls "unapproved agy --offline"
grep -qF "not approved in offline cache" "${CASE}/err" ||
    fail "unapproved agy stderr missing verified-run offline error: $(cat "${CASE}/err")"
grep -qF "not available in the offline cache" "${CASE}/err" ||
    fail "unapproved agy stderr missing ensure.sh offline error: $(cat "${CASE}/err")"
assert_eq "unapproved agy playbook calls" "$(grep -c '^ansible-playbook' "$TRACE" || true)" "0"

# Pre-approved cached URL passes check --offline and reaches ansible-playbook.
reset_case Linux ok
_vdir="$HOME/.cache/setup-dev/verified-scripts"
mkdir -p "$_vdir/scripts"
cat >"${CASE}/install.sh" <<'EOF'
#!/bin/sh
exit 0
EOF
_hash=$(file_hash "${CASE}/install.sh")
cp "${CASE}/install.sh" "$_vdir/scripts/${_hash}.sh"
printf '%s\t%s\n' "$_hash" "$AGY_URL" >"$_vdir/index.txt"
if ! run_ensure --offline agy </dev/null >"${CASE}/out" 2>"${CASE}/err"; then
    fail "approved agy --offline failed: $(cat "${CASE}/err")"
fi
assert_no_net_calls "approved agy --offline"
assert_offline_playbook_call "approved agy --offline" "agy"

echo "PASS"
