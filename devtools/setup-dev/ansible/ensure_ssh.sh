#!/bin/sh
# SSH key and ssh-agent pre-check helpers. Sourced by ensure.sh.

# True if a standard or hardware-backed SSH key exists under HOME/.ssh.
# Usage: ensure_ssh_key_exists [home_dir]
ensure_ssh_key_exists() {
    _eske_home="${1:-$HOME}"
    for _eske_file in \
        "$_eske_home/.ssh/id_ed25519" \
        "$_eske_home/.ssh/id_ed25519_sk" \
        "$_eske_home/.ssh/id_ecdsa_sk"; do
        if [ -f "$_eske_file" ]; then
            return 0
        fi
    done
    return 1
}

# True if SSH key and ssh-agent pre-checks should run before playbooks.
# Args:
#   $1 no_ssh_check ("true" or "false")
#   $2 imports_ssh_key (0 or 1: setup-ssh-key.yml is transitively imported)
#   $3 imports_hub_client (0 or 1: setup-hub-client.yml is transitively imported)
#   $4 key_exists (0 or 1: an SSH key file exists on disk)
#   $5 interactive (0 or 1: stdin is a terminal, -t 0)
ensure_ssh_check_needed() {
    _escn_no_check="$1"
    _escn_ssh_key="$2"
    _escn_hub_client="$3"
    _escn_key_exists="$4"
    _escn_interactive="$5"

    if [ "$_escn_no_check" = "true" ]; then
        return 1
    fi
    if [ "$_escn_hub_client" = "1" ]; then
        return 0
    fi
    if [ "$_escn_ssh_key" = "1" ]; then
        # When setup-ssh-key.yml runs interactively with no key yet, allow the
        # interactive key-generation prompt to run instead of aborting first.
        if [ "$_escn_key_exists" = "0" ] && [ "$_escn_interactive" = "1" ]; then
            return 1
        fi
        return 0
    fi
    return 1
}

# Verify an SSH key exists on disk and is loaded into a running ssh-agent
# (or SSHPASS is set). Returns 1 with diagnostics on failure.
# Args:
#   $1 os_name (e.g. "Darwin", "Linux")
ensure_ssh_precheck() {
    _esp_os="$1"
    if ! ensure_ssh_key_exists "$HOME"; then
        echo "Error: No SSH key found." >&2
        echo "Generate one with:" >&2
        echo "  ssh-keygen -t ed25519 -C \"your_email@example.com\"" >&2
        return 1
    fi

    _esp_exit=0
    ssh-add -l >/dev/null 2>&1 || _esp_exit=$?
    if [ "$_esp_exit" -eq 2 ]; then
        # Exit code 2 means the agent is not running
        if [ -n "${SSH_AGENT_PID:-}" ]; then
            echo "Error: SSH agent is running but has no keys loaded." >&2
            echo "Add your key with:" >&2
            echo "  ssh-add" >&2
        elif [ -n "${TERMUX_VERSION:-}" ]; then
            echo "Error: SSH agent is not running." >&2
            echo "Enable the ssh-agent service with:" >&2
            echo "  sv-enable ssh-agent" >&2
            echo "Then restart your shell." >&2
        elif command -v keychain >/dev/null 2>&1; then
            echo "Error: SSH agent is not running." >&2
            echo "Start the agent with keychain:" >&2
            echo "  eval \$(keychain --eval --agents ssh id_ed25519)" >&2
        else
            echo "Error: SSH agent is not running." >&2
            echo "Install keychain and start the agent:" >&2
            if [ "$_esp_os" = "Darwin" ]; then
                echo "  brew install keychain" >&2
            else
                echo "  sudo apt install keychain  # or your package manager" >&2
            fi
            echo "  eval \$(keychain --eval --agents ssh id_ed25519)" >&2
        fi
        return 1
    elif [ "$_esp_exit" -eq 1 ]; then
        # Exit code 1 means the agent is running but has no keys
        if [ -z "${SSHPASS:-}" ]; then
            echo "Error: No SSH keys are added to the agent, and the SSHPASS environment variable is not set." >&2
            if [ -n "${TERMUX_VERSION:-}" ]; then
                echo "Add your key with:" >&2
                echo "  ssh-add ~/.ssh/id_ed25519" >&2
            elif command -v keychain >/dev/null 2>&1; then
                echo "Add your key via keychain:" >&2
                echo "  eval \$(keychain --eval --agents ssh id_ed25519)" >&2
            else
                echo "Add your key with:" >&2
                echo "  ssh-add ~/.ssh/id_ed25519" >&2
            fi
            return 1
        fi
    fi
    return 0
}
