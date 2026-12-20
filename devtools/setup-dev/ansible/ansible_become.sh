#!/bin/sh
# Ansible become password helpers. Sourced by ensure.sh.
#
# Ansible's sudo become plugin defaults to `sudo -H -S -n` and does not reuse
# a terminal sudo ticket. `sudo true` succeeding in the user's shell is not
# enough: timestamps are TTY-specific, and Ansible invokes sudo without that
# TTY. Probe passwordless sudo in a new session so a TTY ticket cannot mask
# a missing NOPASSWD rule.

# True if ansible-playbook flags already request a become password.
# Usage: ansible_flags_ask_become [flag...]
ansible_flags_ask_become() {
    for _afab in "$@"; do
        case "$_afab" in
            -K|--ask-become-pass) return 0 ;;
        esac
    done
    return 1
}

# True if a become password is already available via flags or environment.
# Usage: ansible_become_has_password [flag...]
ansible_become_has_password() {
    [ -n "${ANSIBLE_BECOME_PASS:-}" ] && return 0
    [ -n "${ANSIBLE_SUDO_PASS:-}" ] && return 0
    ansible_flags_ask_become "$@"
}

# Extra ansible-playbook flags needed for become.
# $1 interactive (0/1), $2 already has password (0/1), $3 passwordless (0/1).
# Prints -K when an interactive session needs a become password.
# Returns 1 when a password is required and the session is non-interactive.
ansible_become_extra_flags() {
    _abef_interactive="$1"
    _abef_already="$2"
    _abef_passwordless="$3"
    if [ "$_abef_already" = 1 ] || [ "$_abef_passwordless" = 1 ]; then
        return 0
    fi
    if [ "$_abef_interactive" = 1 ]; then
        printf '%s\n' "-K"
        return 0
    fi
    return 1
}

# True when the sudo on PATH is sudo-rs. sudo -V does not authenticate.
ansible_sudo_is_sudo_rs() {
    if ! command -v sudo >/dev/null 2>&1; then
        return 1
    fi
    # First line only. Do not pipe to head: a short read raises SIGPIPE,
    # and classic sudo -V writes more than one line.
    _asir_ver=$(sudo -V 2>&1) || return 1
    _asir_nl='
'
    _asir_ver=${_asir_ver%%"$_asir_nl"*}
    case "$_asir_ver" in
        sudo-rs*) return 0 ;;
    esac
    return 1
}

# Point Ansible at classic sudo when /usr/bin/sudo is sudo-rs.
#
# sudo-rs prints `-p PROMPT` as "[sudo: PROMPT] Password:". Ansible's become
# plugin only matches a line that starts with PROMPT, so privilege escalation
# times out even though the prompt is visible. sudo.ws prints PROMPT unchanged.
# A preset ANSIBLE_BECOME_EXE is left alone. No-op when sudo.ws is absent.
ansible_use_classic_sudo_for_become() {
    if [ -n "${ANSIBLE_BECOME_EXE:-}" ]; then
        return 0
    fi
    _aucs_ws=$(command -v sudo.ws 2>/dev/null) || return 0
    if ansible_sudo_is_sudo_rs; then
        ANSIBLE_BECOME_EXE=$_aucs_ws
        export ANSIBLE_BECOME_EXE
    fi
}

# True if sudo can run non-interactively without a TTY ticket (NOPASSWD or root).
ansible_sudo_passwordless() {
    if [ "$(id -u)" -eq 0 ]; then
        return 0
    fi
    if ! command -v sudo >/dev/null 2>&1; then
        return 1
    fi
    # Detach from the controlling TTY so a cached ticket from this terminal
    # cannot satisfy Ansible's sudo, which uses a different TTY (or none).
    if command -v setsid >/dev/null 2>&1 && setsid -w true </dev/null >/dev/null 2>&1; then
        setsid -w sudo -n -S true </dev/null >/dev/null 2>&1
        return $?
    fi
    # macOS lacks setsid; -k with a command ignores cached TTY credentials
    # without invalidating the user's terminal timestamp.
    sudo -k -n -S true </dev/null >/dev/null 2>&1
}

# True if ansible-playbook flags enable check mode (--check or -C).
# Usage: ansible_flags_check_mode [flag...]
ansible_flags_check_mode() {
    for _afcm in "$@"; do
        case "$_afcm" in
            --check|-C) return 0 ;;
        esac
    done
    return 1
}

# True if non-interactive macOS sudo auth is already configured for Homebrew
# casks (via SUDO_ASKPASS or ansible_become_password in ansible_args).
# Usage: ansible_darwin_has_sudo_auth [ansible_args]
ansible_darwin_has_sudo_auth() {
    [ -n "${SUDO_ASKPASS:-}" ] && return 0
    case "${1:-}" in
        *ansible_become_password*) return 0 ;;
    esac
    return 1
}

# Decide whether macOS cask sudo needs an interactive password prompt.
# $1 interactive (0/1), $2 already has auth (0/1), $3 passwordless (0/1).
# Prints "prompt" when an interactive session needs SUDO_ASKPASS setup.
# Returns 1 when auth is required and the session is non-interactive.
ansible_darwin_askpass_action() {
    _adaa_interactive="$1"
    _adaa_already="$2"
    _adaa_passwordless="$3"
    if [ "$_adaa_already" = 1 ] || [ "$_adaa_passwordless" = 1 ]; then
        return 0
    fi
    if [ "$_adaa_interactive" = 1 ]; then
        printf '%s\n' "prompt"
        return 0
    fi
    return 1
}

# True if any collected playbook has a macOS cask task that invokes sudo
# (marked by sudo_password:) and still needs installation.
# Usage: ansible_playbooks_need_darwin_sudo [playbook_file...]
ansible_playbooks_need_darwin_sudo() {
    for _apnds_f in "$@"; do
        [ -f "$_apnds_f" ] || continue
        if ! grep -q '^[[:space:]]*sudo_password:' "$_apnds_f" 2>/dev/null; then
            continue
        fi
        case "$_apnds_f" in
            tlmgr.yml|*/tlmgr.yml)
                if command -v tlmgr >/dev/null 2>&1 || [ -x "${ANSIBLE_TLMGR_BIN:-/Library/TeX/texbin/tlmgr}" ]; then
                    continue
                fi
                ;;
        esac
        return 0
    done
    return 1
}

# Create a private 0700 directory containing a SUDO_ASKPASS helper script
# and 0600 password file. Prints the directory path on stdout.
# Caller is responsible for removing the directory on exit.
ansible_create_sudo_askpass_dir() {
    _acsad_pw="$1"
    _acsad_dir=$(
        umask 077
        mktemp -d "${TMPDIR:-/tmp}/setup-dev-askpass.XXXXXX"
    ) || return 1
    chmod 700 "$_acsad_dir" || {
        rm -rf "$_acsad_dir"
        return 1
    }
    (
        umask 077
        printf '%s\n' "$_acsad_pw" >"$_acsad_dir/pw"
        cat >"$_acsad_dir/askpass" <<'EOF'
#!/bin/sh
exec cat -- "$(dirname "$0")/pw"
EOF
        chmod 700 "$_acsad_dir/askpass"
    ) || {
        rm -rf "$_acsad_dir"
        return 1
    }
    printf '%s\n' "$_acsad_dir"
}

# Prompt for the macOS sudo password (up to 3 attempts), verify it with
# `sudo -k -A true`, and export SUDO_ASKPASS pointing to a temporary 0700
# helper script. Sets ANSIBLE_DARWIN_ASKPASS_DIR so the caller's EXIT/INT/TERM
# traps can remove the temporary directory.
ansible_prompt_darwin_sudo_askpass() {
    _apdsa_attempt=1
    while [ "$_apdsa_attempt" -le 3 ]; do
        ANSIBLE_DARWIN_ASKPASS_STTY=""
        if [ -t 0 ]; then
            ANSIBLE_DARWIN_ASKPASS_STTY=$(stty -g 2>/dev/null || true)
            stty -echo 2>/dev/null || true
        fi
        printf '%s' "sudo password (for Homebrew cask installer): " >&2
        _apdsa_read_ok=1
        if ! IFS= read -r _apdsa_pw; then
            _apdsa_read_ok=0
        fi
        if [ -n "$ANSIBLE_DARWIN_ASKPASS_STTY" ]; then
            stty "$ANSIBLE_DARWIN_ASKPASS_STTY" 2>/dev/null || stty echo 2>/dev/null || true
            ANSIBLE_DARWIN_ASKPASS_STTY=""
        fi
        printf '\n' >&2
        if [ "$_apdsa_read_ok" -ne 1 ]; then
            unset _apdsa_pw
            return 1
        fi

        _apdsa_dir=$(ansible_create_sudo_askpass_dir "$_apdsa_pw") || {
            unset _apdsa_pw
            return 1
        }
        unset _apdsa_pw

        if SUDO_ASKPASS="$_apdsa_dir/askpass" sudo -k -A true </dev/null >/dev/null 2>&1; then
            # shellcheck disable=SC2034  # Read by ensure.sh cleanup_darwin_askpass
            ANSIBLE_DARWIN_ASKPASS_DIR="$_apdsa_dir"
            SUDO_ASKPASS="$_apdsa_dir/askpass"
            export SUDO_ASKPASS
            return 0
        fi

        rm -rf "$_apdsa_dir"
        if [ "$_apdsa_attempt" -lt 3 ]; then
            printf '%s\n' "Incorrect sudo password, please try again." >&2
        fi
        _apdsa_attempt=$((_apdsa_attempt + 1))
    done
    printf '%s\n' "Error: sudo authentication failed after 3 attempts." >&2
    return 1
}
