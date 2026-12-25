#!/bin/sh
# Tests for verified-run offline mode (--offline and VERIFIED_RUN_OFFLINE).
# HOME is a temp directory so the user's approval cache is untouched.
set -eu

fail() {
    printf 'FAIL: %s\n' "$1" >&2
    exit 1
}

assert_eq() {
    if [ "$2" != "$3" ]; then
        fail "$1: got '$2', want '$3'"
    fi
}

assert_contains() {
    _ac_label="$1"
    _ac_file="$2"
    _ac_needle="$3"
    if ! grep -F -q "$_ac_needle" "$_ac_file"; then
        fail "${_ac_label}: expected '${_ac_needle}' in $(cat "$_ac_file")"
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
VERIFIED_RUN="${SCRIPT_DIR}/verified-run"

ROOT=$(mktemp -d "${TEST_TMPDIR:-${TMPDIR:-/tmp}}/verified_run_offline_test.XXXXXX")
trap 'rm -rf "$ROOT"' EXIT

HOME="${ROOT}/home"
WORK="${ROOT}/work"
TMPDIR="${ROOT}/tmp"
CACHE_DIR="${HOME}/.cache/setup-dev/verified-scripts"
SCRIPTS_DIR="${CACHE_DIR}/scripts"
INDEX_FILE="${CACHE_DIR}/index.txt"
CURL_MARKER="${WORK}/curl_called"

mkdir -p "$SCRIPTS_DIR" "${WORK}/bin" "$TMPDIR"
export HOME TMPDIR

# Failing stub curl placed first on PATH to prove no network calls occur.
cat >"${WORK}/bin/curl" <<EOF
#!/bin/sh
: >"${CURL_MARKER}"
printf '%s\n' "curl must not be called in offline mode" >&2
exit 99
EOF
chmod +x "${WORK}/bin/curl"
PATH="${WORK}/bin:${PATH}"
export PATH

assert_no_curl() {
    if [ -e "$CURL_MARKER" ]; then
        fail "$1: curl was invoked in offline mode"
    fi
}

assert_tmp_clean() {
    _atc_leftover=$(find "$TMPDIR" -mindepth 1 -maxdepth 1 2>/dev/null || true)
    if [ -n "$_atc_leftover" ]; then
        fail "$1: temp files were not cleaned up: $_atc_leftover"
    fi
}

# Pre-populate cache with an approved script (intentionally non-executable).
URL="https://example.com/install.sh"
cat >"${WORK}/script.sh" <<'EOF'
#!/bin/sh
printf 'ran:%s|%s\n' "${1-}" "${2-}"
EOF
chmod 0644 "${WORK}/script.sh"
HASH=$(file_hash "${WORK}/script.sh")
CACHED_SCRIPT="${SCRIPTS_DIR}/${HASH}.sh"
cp "${WORK}/script.sh" "$CACHED_SCRIPT"
chmod 0644 "$CACHED_SCRIPT"
printf '%s\t%s\n' "$HASH" "$URL" >"$INDEX_FILE"

# 1. verified-run check --offline <url> exits 0
rc=0
"$VERIFIED_RUN" check --offline "$URL" >"${WORK}/check.out" 2>"${WORK}/check.err" || rc=$?
assert_eq "check --offline exit code" "$rc" "0"
assert_no_curl "check --offline"

# 2. verified-run exec --offline <url> -- arg1 arg2 executes and forwards args
rc=0
"$VERIFIED_RUN" exec --offline "$URL" -- arg1 arg2 >"${WORK}/exec.out" 2>"${WORK}/exec.err" || rc=$?
assert_eq "exec --offline exit code" "$rc" "0"
assert_eq "exec --offline stdout" "$(cat "${WORK}/exec.out")" "ran:arg1|arg2"
assert_no_curl "exec --offline"
assert_tmp_clean "exec --offline"
if [ -x "$CACHED_SCRIPT" ]; then
    fail "exec --offline mutated cached script executable bit"
fi

# 3. --offline and --interactive in either order before <url> (never prompts or curls)
rc=0
"$VERIFIED_RUN" exec --offline --interactive "$URL" -- one two </dev/null >"${WORK}/oi.out" 2>"${WORK}/oi.err" || rc=$?
assert_eq "exec --offline --interactive exit code" "$rc" "0"
assert_eq "exec --offline --interactive stdout" "$(cat "${WORK}/oi.out")" "ran:one|two"
assert_no_curl "exec --offline --interactive"
assert_tmp_clean "exec --offline --interactive"

rc=0
"$VERIFIED_RUN" exec --interactive --offline "$URL" -- three four </dev/null >"${WORK}/io.out" 2>"${WORK}/io.err" || rc=$?
assert_eq "exec --interactive --offline exit code" "$rc" "0"
assert_eq "exec --interactive --offline stdout" "$(cat "${WORK}/io.out")" "ran:three|four"
assert_no_curl "exec --interactive --offline"
assert_tmp_clean "exec --interactive --offline"

# 4. VERIFIED_RUN_OFFLINE=1 (and true) works without --offline
rc=0
VERIFIED_RUN_OFFLINE=1 "$VERIFIED_RUN" check "$URL" >"${WORK}/env_check.out" 2>"${WORK}/env_check.err" || rc=$?
assert_eq "VERIFIED_RUN_OFFLINE=1 check exit code" "$rc" "0"
assert_no_curl "VERIFIED_RUN_OFFLINE=1 check"

rc=0
VERIFIED_RUN_OFFLINE=1 "$VERIFIED_RUN" exec "$URL" -- e1 e2 >"${WORK}/env_exec.out" 2>"${WORK}/env_exec.err" || rc=$?
assert_eq "VERIFIED_RUN_OFFLINE=1 exec exit code" "$rc" "0"
assert_eq "VERIFIED_RUN_OFFLINE=1 exec stdout" "$(cat "${WORK}/env_exec.out")" "ran:e1|e2"
assert_no_curl "VERIFIED_RUN_OFFLINE=1 exec"
assert_tmp_clean "VERIFIED_RUN_OFFLINE=1 exec"

rc=0
VERIFIED_RUN_OFFLINE=true "$VERIFIED_RUN" check "$URL" >"${WORK}/env_true.out" 2>"${WORK}/env_true.err" || rc=$?
assert_eq "VERIFIED_RUN_OFFLINE=true check exit code" "$rc" "0"
assert_no_curl "VERIFIED_RUN_OFFLINE=true check"

# 5. Extension fallback: non-.sh URL stored under legacy .sh filename
FALLBACK_URL="https://example.com/install.bash"
printf '%s\t%s\n' "$HASH" "$FALLBACK_URL" >>"$INDEX_FILE"
rc=0
"$VERIFIED_RUN" exec --offline "$FALLBACK_URL" -- fb1 fb2 >"${WORK}/fb.out" 2>"${WORK}/fb.err" || rc=$?
assert_eq "fallback .sh exec exit code" "$rc" "0"
assert_eq "fallback .sh exec stdout" "$(cat "${WORK}/fb.out")" "ran:fb1|fb2"
assert_no_curl "fallback .sh exec"
assert_tmp_clean "fallback .sh exec"

# 6. Unapproved URL fails with clear stderr diagnostic
UNAPPROVED_URL="https://example.com/unapproved.sh"
rc=0
"$VERIFIED_RUN" check --offline "$UNAPPROVED_URL" >"${WORK}/unapp_c.out" 2>"${WORK}/unapp_c.err" || rc=$?
if [ "$rc" -eq 0 ]; then
    fail "check --offline succeeded for unapproved URL"
fi
assert_contains "unapproved check stderr" "${WORK}/unapp_c.err" "not approved in offline cache"
assert_no_curl "unapproved check"

rc=0
"$VERIFIED_RUN" exec --offline "$UNAPPROVED_URL" >"${WORK}/unapp_e.out" 2>"${WORK}/unapp_e.err" || rc=$?
if [ "$rc" -eq 0 ]; then
    fail "exec --offline succeeded for unapproved URL"
fi
assert_contains "unapproved exec stderr" "${WORK}/unapp_e.err" "not approved in offline cache"
assert_no_curl "unapproved exec"

# 7. Missing cached file fails with clear stderr diagnostic
MISSING_URL="https://example.com/missing.sh"
MISSING_HASH="0000000000000000000000000000000000000000000000000000000000000000"
printf '%s\t%s\n' "$MISSING_HASH" "$MISSING_URL" >>"$INDEX_FILE"
rc=0
"$VERIFIED_RUN" check --offline "$MISSING_URL" >"${WORK}/miss_c.out" 2>"${WORK}/miss_c.err" || rc=$?
if [ "$rc" -eq 0 ]; then
    fail "check --offline succeeded for missing cached script"
fi
assert_contains "missing check stderr" "${WORK}/miss_c.err" "cached script missing"
assert_no_curl "missing check"

rc=0
"$VERIFIED_RUN" exec --offline "$MISSING_URL" >"${WORK}/miss_e.out" 2>"${WORK}/miss_e.err" || rc=$?
if [ "$rc" -eq 0 ]; then
    fail "exec --offline succeeded for missing cached script"
fi
assert_contains "missing exec stderr" "${WORK}/miss_e.err" "cached script missing"
assert_no_curl "missing exec"

# 8. Tampered cached script fails with hash mismatch diagnostic and does not execute
TAMPERED_URL="https://example.com/tampered.sh"
TAMPERED_MARKER="${WORK}/tampered_executed"
cat >"${WORK}/tampered_orig.sh" <<EOF
#!/bin/sh
: >"${TAMPERED_MARKER}"
EOF
TAMPERED_HASH=$(file_hash "${WORK}/tampered_orig.sh")
printf '%s\t%s\n' "$TAMPERED_HASH" "$TAMPERED_URL" >>"$INDEX_FILE"
cat >"${SCRIPTS_DIR}/${TAMPERED_HASH}.sh" <<EOF
#!/bin/sh
: >"${TAMPERED_MARKER}"
echo "tampered"
EOF

rc=0
"$VERIFIED_RUN" check --offline "$TAMPERED_URL" >"${WORK}/tamp_c.out" 2>"${WORK}/tamp_c.err" || rc=$?
if [ "$rc" -eq 0 ]; then
    fail "check --offline succeeded for tampered cached script"
fi
assert_contains "tampered check stderr" "${WORK}/tamp_c.err" "cached script hash mismatch"
assert_no_curl "tampered check"

rc=0
"$VERIFIED_RUN" exec --offline "$TAMPERED_URL" >"${WORK}/tamp_e.out" 2>"${WORK}/tamp_e.err" || rc=$?
if [ "$rc" -eq 0 ]; then
    fail "exec --offline succeeded for tampered cached script"
fi
assert_contains "tampered exec stderr" "${WORK}/tamp_e.err" "cached script hash mismatch"
if [ -e "$TAMPERED_MARKER" ]; then
    fail "tampered script was executed"
fi
assert_no_curl "tampered exec"

printf '%s\n' "ok"
