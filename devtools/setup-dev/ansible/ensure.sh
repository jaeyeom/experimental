#!/bin/sh

# Script ensure.sh runs the provided playbooks with the provided arguments.

LOG_FILE="$HOME/.cache/setup-dev/ensure_sh.log"
LOG_DIR=$(dirname "$LOG_FILE")
mkdir -p "$LOG_DIR"

# Bounded /dev/urandom read (see session_id.sh). Do not use tr | head -c:
# head closes the pipe early, and tr prints "Broken pipe" when SIGPIPE is ignored.
# shellcheck disable=SC1091  # Sourced from the same directory as this script
. "$(dirname "$0")/session_id.sh"
SESSION_ID=$(session_id)

cleanup_darwin_askpass() {
    if [ -n "${ANSIBLE_DARWIN_ASKPASS_STTY:-}" ]; then
        stty "$ANSIBLE_DARWIN_ASKPASS_STTY" 2>/dev/null || stty echo 2>/dev/null || true
        ANSIBLE_DARWIN_ASKPASS_STTY=""
    fi
    if [ -n "${ANSIBLE_DARWIN_ASKPASS_DIR:-}" ]; then
        rm -rf "$ANSIBLE_DARWIN_ASKPASS_DIR"
        ANSIBLE_DARWIN_ASKPASS_DIR=""
    fi
}

finish() {
    exit_code=$?
    cleanup_darwin_askpass
    finish_reason="Success"
    if [ "$exit_code" -ne 0 ]; then
        finish_reason="Failure (Exit Code: $exit_code)"
    fi

    {
        echo "---"
        echo "Session ID: $SESSION_ID"
        echo "Finish Time: $(date)"
        echo "Finish Reason: $finish_reason"
    } >>"$LOG_FILE"
}
trap 'finish' EXIT
trap 'cleanup_darwin_askpass; exit 130' INT
trap 'cleanup_darwin_askpass; exit 143' TERM

{
    echo "---"
    echo "Session ID: $SESSION_ID"
    echo "Start Time: $(date)"
    echo "Arguments: $*"
} >>"$LOG_FILE"

CACHE_DIR="$HOME/.cache/last_upgrade"
mkdir -p "$CACHE_DIR"

PKG_CACHE="$CACHE_DIR/termux-pkg-upgrade"
BREW_CACHE="$CACHE_DIR/brew-update"
NALA_CACHE="$CACHE_DIR/nala-upgrade"
PIP_CACHE="$CACHE_DIR/pip"
RUSTUP_CACHE="$CACHE_DIR/rustup-update"
ANSIBLE_GALAXY_CACHE="$CACHE_DIR/ansible-galaxy-collection"

# Portable 24-hour cache TTL (see cache_expired.sh). Do not use find -mtime +1.
# shellcheck disable=SC1091  # Sourced from the same directory as this script
. "$(dirname "$0")/cache_expired.sh"
# shellcheck disable=SC1091  # Sourced from the same directory as this script
. "$(dirname "$0")/playbook_resume.sh"
# shellcheck disable=SC1091  # Sourced from the same directory as this script
. "$(dirname "$0")/herdr_skill_approve.sh"
# shellcheck disable=SC1091  # Sourced from the same directory as this script
. "$(dirname "$0")/ansible_become.sh"
# shellcheck source=devtools/setup-dev/ansible/ensure_args.sh disable=SC1091
. "$(dirname "$0")/ensure_args.sh"
# shellcheck source=devtools/setup-dev/ansible/ensure_ssh.sh disable=SC1091
. "$(dirname "$0")/ensure_ssh.sh"

# Parse arguments: separate ansible-playbook arguments from playbook targets
# (see ensure_parse_args in ensure_args.sh). These flags read the next
# argument as their value: -e/--extra-vars (may repeat), -t/--tags,
# --skip-tags, -l/--limit, and -i/--inventory. Values keep spaces, JSON,
# and @file intact:
#   ./ensure.sh -e foo=bar -e 'msg="hello world"' --tags setup all
# For any other flag that takes a value, use --flag=value, or the value is
# treated as a playbook name. Arguments after -- are always playbooks.
# --from, --no-ssh-check, and --offline are consumed here (not passed to ansible-playbook).
# --from starts at the leaf playbook file's include-guard (first play) so
# that file's import_playbook lines still run:
#   ./ensure.sh --from setup-git -- all
ensure_parse_args "$@" || exit 1
# From here on, "$@" holds only playbook names, so any_arg_imports and
# pre_approve_urls never see flag values.
# shellcheck disable=SC2086,SC2154  # Intentional word splitting; playbooks is set by ensure_parse_args
set -- $playbooks

# In offline mode, keep verified-run offline for both pre-approval checks and
# in-playbook exec calls, and tell generated playbooks to skip network upgrades.
# shellcheck disable=SC2154  # offline_mode is set by ensure_parse_args
if [ "$offline_mode" = true ]; then
    export VERIFIED_RUN_OFFLINE=1
    ensure_args_append -e setup_dev_offline=true
fi

# Detect OS
OS="$(uname -s)"

# Collect all playbook files transitively from the given arguments.
# Outputs one playbook path per line (deduplicated). Skips flags (args
# starting with -) and appends .yml when missing.
_cp_visited=""
_collect_playbooks_recurse() {
    _cpr_file="$1"
    [ -f "$_cpr_file" ] || return 0
    case " $_cp_visited " in *" $_cpr_file "*) return 0 ;; esac
    _cp_visited="$_cp_visited $_cpr_file"
    echo "$_cpr_file"
    # shellcheck disable=SC2013  # Playbook filenames never contain spaces
    for _cpr_dep in $(sed -n 's/^- import_playbook: *//p' "$_cpr_file"); do
        _collect_playbooks_recurse "$_cpr_dep"
    done
}

collect_playbooks() {
    _cp_visited=""
    for _cb_pb in "$@"; do
        case "$_cb_pb" in -*) continue ;; esac
        case "$_cb_pb" in *.yml) ;; *) _cb_pb="$_cb_pb.yml" ;; esac
        _collect_playbooks_recurse "$_cb_pb"
    done
}

# Check if any non-flag argument transitively imports a target playbook.
# Usage: any_arg_imports TARGET "$@"
any_arg_imports() {
    _ai_target="$1"; shift
    collect_playbooks "$@" 2>/dev/null | grep -qx "$_ai_target"
}

# Pre-approve verified-run URLs found in the transitively-collected playbooks.
# Runs before the Ansible playbook loop so that non-interactive verified-run
# exec calls don't fail mid-run.
pre_approve_urls() {
    _pa_script_dir="$(dirname "$0")"
    _pa_urls=$(collect_playbooks "$@" | while read -r _pa_f; do
        grep 'verified-run exec' "$_pa_f" 2>/dev/null | grep -o 'https://[^ ]*'
    done | sort -u)

    # shellcheck disable=SC2086  # Intentional word splitting — URLs never contain spaces
    for _pa_url in $_pa_urls; do
        if [ "$offline_mode" = true ]; then
            if ! "$_pa_script_dir/verified-run" check --offline "$_pa_url"; then
                echo "Error: Script is not available in the offline cache: $_pa_url" >&2
                echo "Approve it online first (without --offline) and retry." >&2
                return 1
            fi
        elif ! "$_pa_script_dir/verified-run" check "$_pa_url" 2>/dev/null; then
            echo "Script needs approval: $_pa_url"
            "$_pa_script_dir/verified-run" review "$_pa_url"
        fi
    done
}

# Pre-check for SSH key authentication when selected playbooks require SSH.
_ssh_imports_key=0
if any_arg_imports setup-ssh-key.yml "$@"; then
    _ssh_imports_key=1
fi
_ssh_imports_hub=0
if any_arg_imports setup-hub-client.yml "$@"; then
    _ssh_imports_hub=1
fi
_ssh_key_exists=0
if ensure_ssh_key_exists "$HOME"; then
    _ssh_key_exists=1
fi
_ssh_interactive=0
if [ -t 0 ]; then
    _ssh_interactive=1
fi
# shellcheck disable=SC2154  # no_ssh_check is set by ensure_parse_args
if ensure_ssh_check_needed "$no_ssh_check" "$_ssh_imports_key" "$_ssh_imports_hub" \
    "$_ssh_key_exists" "$_ssh_interactive"; then
    ensure_ssh_precheck "$OS" || exit 1
fi

# Pre-check for git identity variables when setup-git is transitively needed.
#
# The setup-git playbook needs your name, email, and GitHub username to
# configure git.  It reads from environment variables first and falls back
# to existing git config values.  Once git config is fully populated by
# the playbook, you no longer need to export these variables on subsequent
# runs.
if any_arg_imports setup-git.yml "$@"; then
    git_check_failed=false
    if [ -z "$GIT_AUTHOR_NAME" ] && [ -z "$(git config --global user.name 2>/dev/null)" ]; then
        echo "Error: Git user name is not configured." >&2
        echo "  Either set the environment variable for this run:" >&2
        echo "    export GIT_AUTHOR_NAME=\"Your Name\"" >&2
        echo "  Or configure git directly (permanent):" >&2
        echo "    git config --global user.name \"Your Name\"" >&2
        git_check_failed=true
    fi
    if [ -z "$GIT_AUTHOR_EMAIL" ] && [ -z "$(git config --global user.email 2>/dev/null)" ]; then
        echo "Error: Git user email is not configured." >&2
        echo "  Either set the environment variable for this run:" >&2
        echo "    export GIT_AUTHOR_EMAIL=\"you@example.com\"" >&2
        echo "  Or configure git directly (permanent):" >&2
        echo "    git config --global user.email \"you@example.com\"" >&2
        git_check_failed=true
    fi
    if [ -z "$GITHUB_USERNAME" ] && [ -z "$(git config --global github.user 2>/dev/null)" ]; then
        echo "Error: GitHub username is not configured." >&2
        echo "  Either set the environment variable for this run:" >&2
        echo "    export GITHUB_USERNAME=\"your-github-handle\"" >&2
        echo "  Or configure git directly (permanent):" >&2
        echo "    git config --global github.user \"your-github-handle\"" >&2
        git_check_failed=true
    fi
    if [ "$git_check_failed" = true ]; then
        echo "" >&2
        echo "Note: The environment variables are only needed for the first run." >&2
        echo "Once setup-git writes your git config, they are no longer required." >&2
        exit 1
    fi
fi

# Interactive prompts for SSH key generation when setup-ssh-key is transitively needed
if [ "$_ssh_imports_key" -eq 1 ] && [ "$_ssh_key_exists" -eq 0 ] && [ "$_ssh_interactive" -eq 1 ]; then
    # Determine default email from git config or environment
    default_email="${GIT_AUTHOR_EMAIL:-$(git config --global user.email 2>/dev/null)}"

    printf "Enter your email address for the SSH key comment [%s]: " "$default_email"
    read -r ssh_email_input
    if [ -n "$ssh_email_input" ]; then
        export SSH_KEY_COMMENT="$ssh_email_input"
    elif [ -n "$default_email" ]; then
        export SSH_KEY_COMMENT="$default_email"
    fi

    printf "Do you have a hardware security key (e.g., YubiKey)? (yes/no) [no]: "
    read -r ssh_hw_input
    case "$ssh_hw_input" in
        [Yy]|[Yy][Ee][Ss]) export SSH_USE_HARDWARE_KEY=yes ;;
        *) export SSH_USE_HARDWARE_KEY=no ;;
    esac
fi

# Set GITHUB_TOKEN from gh CLI if not already set (for higher API rate limits)
if [ -z "$GITHUB_TOKEN" ] && command -v gh >/dev/null 2>&1; then
    if gh_token=$(gh auth token 2>/dev/null); then
        export GITHUB_TOKEN="$gh_token"
    fi
fi

if [ -n "$TERMUX_VERSION" ]; then
    # Ansible remote temp directory is messed up on Termux like
    # /data/.ansible/tmp, so we need to set it to a writable directory.
    export ANSIBLE_REMOTE_TEMP="$HOME/.ansible/tmp"

    if [ "$offline_mode" = true ]; then
        echo "Offline mode: skipping Termux pkg upgrade and package bootstrap."
    else
        # Upgrading pkg is necessary to avoid issues on Termux. Instead of handling
        # that in Ansible, we do it here.
        # Only upgrade if not done in the last 24 hours
        if cache_expired "$PKG_CACHE"; then
            pkg upgrade -y
            pkg install -y rust python-pip python-cryptography
            touch "$PKG_CACHE"
        fi

        if ! command -v rustc >/dev/null 2>&1; then
            echo "Installing Rust..."
            pkg install -y rust
        fi
        if ! command -v pip >/dev/null 2>&1; then
            echo "Installing pip..."
            pkg install -y python-pip
        fi
        if ! python -c "import cryptography" >/dev/null 2>&1; then
            echo "Installing python-cryptography..."
            pkg install -y python-cryptography
        fi
    fi

    # Termux's CPython is built without the grp C extension because
    # Android's Bionic libc lacks the POSIX group database API.  Ansible
    # imports grp unconditionally, so provide a minimal stub.
    if ! python -c "import grp" >/dev/null 2>&1; then
        echo "Creating grp stub module for Termux..."
        _site_packages="$(python -c 'import site; print(site.getsitepackages()[0])')"
        cat > "$_site_packages/grp.py" <<'STUBEOF'
"""Minimal grp stub for Termux where the C extension is unavailable."""

class struct_group(tuple):
    __slots__ = ()
    gr_name = property(lambda s: s[0])
    gr_passwd = property(lambda s: s[1])
    gr_gid = property(lambda s: s[2])
    gr_mem = property(lambda s: s[3])
    def __new__(cls, name, passwd, gid, mem):
        return tuple.__new__(cls, (name, passwd, gid, mem))
    def __repr__(self):
        return ("grp.struct_group(gr_name=%r, gr_passwd=%r, "
                "gr_gid=%r, gr_mem=%r)" % self)

def getgrgid(gid):
    return struct_group(str(gid), "x", gid, [])

def getgrnam(name):
    return struct_group(name, "x", 0, [])

def getgrall():
    return []
STUBEOF
    fi

    # Termux's CPython is also built without the _multiprocessing C
    # extension (semaphore-based locks).  Ansible needs it for its task
    # queue.  Provide a ctypes wrapper around libandroid-posix-semaphore.
    if ! python -c "import _multiprocessing" >/dev/null 2>&1; then
        echo "Creating _multiprocessing stub module for Termux..."
        _site_packages="$(python -c 'import site; print(site.getsitepackages()[0])')"
        cat > "$_site_packages/_multiprocessing.py" <<'STUBEOF'
"""ctypes-based _multiprocessing for Termux (missing C extension).

Wraps libandroid-posix-semaphore to provide SemLock, which the stdlib
multiprocessing.synchronize module requires.
"""

import ctypes
import errno
import os
import threading
import time

_libsem = ctypes.CDLL("libandroid-posix-semaphore.so", use_errno=True)

_libsem.sem_open.restype = ctypes.c_void_p
_libsem.sem_open.argtypes = [ctypes.c_char_p, ctypes.c_int,
                              ctypes.c_uint, ctypes.c_uint]
_libsem.sem_close.restype = ctypes.c_int
_libsem.sem_close.argtypes = [ctypes.c_void_p]
_libsem.sem_unlink.restype = ctypes.c_int
_libsem.sem_unlink.argtypes = [ctypes.c_char_p]
_libsem.sem_wait.restype = ctypes.c_int
_libsem.sem_wait.argtypes = [ctypes.c_void_p]
_libsem.sem_trywait.restype = ctypes.c_int
_libsem.sem_trywait.argtypes = [ctypes.c_void_p]
_libsem.sem_post.restype = ctypes.c_int
_libsem.sem_post.argtypes = [ctypes.c_void_p]
_libsem.sem_getvalue.restype = ctypes.c_int
_libsem.sem_getvalue.argtypes = [ctypes.c_void_p,
                                  ctypes.POINTER(ctypes.c_int)]


class _timespec(ctypes.Structure):
    _fields_ = [("tv_sec", ctypes.c_long), ("tv_nsec", ctypes.c_long)]


_libsem.sem_timedwait.restype = ctypes.c_int
_libsem.sem_timedwait.argtypes = [ctypes.c_void_p,
                                   ctypes.POINTER(_timespec)]

_SEM_FAILED = ctypes.c_void_p(-1).value


def sem_unlink(name):
    if isinstance(name, str):
        name = name.encode("utf-8")
    if _libsem.sem_unlink(name) < 0:
        err = ctypes.get_errno()
        if err != errno.ENOENT:
            raise OSError(err, os.strerror(err))


class SemLock:
    # libandroid-posix-semaphore crashes with values above ~1 billion.
    SEM_VALUE_MAX = 100000000

    def __init__(self, kind, value, maxvalue, name, unlink_now=True):
        self.kind = kind
        self.maxvalue = maxvalue
        self.name = name if not unlink_now else None
        bname = name.encode("utf-8") if isinstance(name, str) else name
        handle = _libsem.sem_open(
            bname, os.O_CREAT | os.O_EXCL, 0o600, value)
        if handle == _SEM_FAILED:
            err = ctypes.get_errno()
            if err == errno.EEXIST:
                raise FileExistsError(errno.EEXIST, os.strerror(errno.EEXIST))
            raise OSError(err, os.strerror(err))
        self.handle = handle
        self._bname = bname
        if unlink_now:
            _libsem.sem_unlink(bname)
        self._owner_tid = None
        self._count_val = 0
        self._lock = threading.Lock()

    def acquire(self, block=True, timeout=None):
        if not block:
            rc = _libsem.sem_trywait(self.handle)
            if rc < 0:
                err = ctypes.get_errno()
                if err == errno.EAGAIN:
                    return False
                raise OSError(err, os.strerror(err))
        elif timeout is not None:
            deadline = time.time() + timeout
            ts = _timespec()
            ts.tv_sec = int(deadline)
            ts.tv_nsec = int((deadline - int(deadline)) * 1e9)
            rc = _libsem.sem_timedwait(self.handle, ctypes.byref(ts))
            if rc < 0:
                err = ctypes.get_errno()
                if err == errno.ETIMEDOUT:
                    return False
                raise OSError(err, os.strerror(err))
        else:
            rc = _libsem.sem_wait(self.handle)
            if rc < 0:
                err = ctypes.get_errno()
                raise OSError(err, os.strerror(err))
        tid = threading.get_ident()
        with self._lock:
            self._owner_tid = tid
            self._count_val += 1
        return True

    def release(self):
        with self._lock:
            if self._count_val > 0:
                self._count_val -= 1
            if self._count_val == 0:
                self._owner_tid = None
        if _libsem.sem_post(self.handle) < 0:
            err = ctypes.get_errno()
            raise OSError(err, os.strerror(err))

    def __enter__(self):
        self.acquire()
        return self

    def __exit__(self, *args):
        self.release()

    def _count(self):
        with self._lock:
            if self._owner_tid == threading.get_ident():
                return self._count_val
            return 0

    def _is_mine(self):
        with self._lock:
            return self._owner_tid == threading.get_ident()

    def _get_value(self):
        val = ctypes.c_int()
        if _libsem.sem_getvalue(self.handle, ctypes.byref(val)) < 0:
            err = ctypes.get_errno()
            raise OSError(err, os.strerror(err))
        return val.value

    def _is_zero(self):
        return self._get_value() == 0

    def _after_fork(self):
        self._owner_tid = None
        self._count_val = 0
        self._lock = threading.Lock()

    @classmethod
    def _rebuild(cls, handle, kind, maxvalue, name):
        self = cls.__new__(cls)
        self.handle = handle
        self.kind = kind
        self.maxvalue = maxvalue
        self.name = name
        self._bname = (name.encode("utf-8")
                       if isinstance(name, str) else name)
        self._owner_tid = None
        self._count_val = 0
        self._lock = threading.Lock()
        return self

    def __del__(self):
        try:
            _libsem.sem_close(self.handle)
        except Exception:
            pass
STUBEOF
    fi

    # Install necessary packages for Ansible and also install ansible.
    if [ "$offline_mode" != true ] && cache_expired "$PIP_CACHE"; then
        pip install -U ansible
    fi
elif [ "$OS" = "Darwin" ]; then
    if [ "$offline_mode" = true ]; then
        echo "Offline mode: skipping Homebrew bootstrap, update, upgrade, and package installs."
    else
        # Check if Homebrew is installed
        if ! command -v brew >/dev/null 2>&1; then
            echo "Installing Homebrew..."
            BREW_URL="https://raw.githubusercontent.com/Homebrew/install/HEAD/install.sh"
            SCRIPT_DIR="$(dirname "$0")"

            # Use verified-run with interactive mode for on-the-fly approval
            if ! "$SCRIPT_DIR/verified-run" exec --interactive "$BREW_URL"; then
                echo "Homebrew installation cancelled or failed."
                exit 1
            fi

            # Add Homebrew to PATH based on chip architecture
            if [ "$(uname -m)" = "arm64" ]; then
                # For Apple Silicon Macs
                # shellcheck disable=SC2016  # Single quotes intentional - write literal string to .zprofile
                echo 'eval "$(/opt/homebrew/bin/brew shellenv)"' >> "$HOME/.zprofile"
                eval "$(/opt/homebrew/bin/brew shellenv)"
            else
                # For Intel Macs
                # shellcheck disable=SC2016  # Single quotes intentional - write literal string to .zprofile
                echo 'eval "$(/usr/local/bin/brew shellenv)"' >> "$HOME/.zprofile"
                eval "$(/usr/local/bin/brew shellenv)"
            fi
        fi

        # Update Homebrew
        # Only update if not done in the last 24 hours
        if cache_expired "$BREW_CACHE"; then
            echo "Updating Homebrew..."
            # Homebrew 7 asks [y/n] before upgrading. --no-ask skips that prompt.
            brew update && brew upgrade --no-ask
            touch "$BREW_CACHE"
        fi

        # Install Ansible if not already installed
        if ! command -v ansible >/dev/null 2>&1; then
            echo "Installing Ansible..."
            brew install ansible
        fi

        # Install python-packaging if not already installed
        if ! python -c "import packaging" >/dev/null 2>&1; then
            echo "Installing python-packaging..."
            brew install python-packaging
        fi
    fi
else
    if [ "$offline_mode" = true ]; then
        echo "Offline mode: skipping system package upgrades and Ansible/python3-debian installation."
    else
        # Detect whether we can use sudo for system package operations
        CAN_SUDO=false
        if [ "$(id -u)" -eq 0 ]; then
            CAN_SUDO=true
        elif command -v sudo >/dev/null 2>&1; then
            if sudo -n true 2>/dev/null; then
                CAN_SUDO=true
            elif [ -t 0 ]; then
                # Interactive terminal: prompt the user for password
                echo "sudo access is needed for system package operations."
                if sudo -v; then
                    CAN_SUDO=true
                fi
            fi
        fi
        if [ "$CAN_SUDO" = false ]; then
            echo "Warning: sudo is not available. System package operations will be skipped."
        fi

        # Check if we're on a Debian/Ubuntu system and handle nala
        if [ "$CAN_SUDO" = true ] && command -v apt >/dev/null 2>&1; then
            # Check if nala is installed, install if not
            if ! command -v nala >/dev/null 2>&1; then
                echo "Installing nala..."
                sudo apt update
                sudo apt install -y nala
            fi

            # Upgrade packages with nala
            # Only upgrade if not done in the last 24 hours
            if cache_expired "$NALA_CACHE"; then
                echo "Upgrading packages with nala..."
                sudo nala upgrade -y
                touch "$NALA_CACHE"
            fi
        fi

        # Install Ansible if not already installed on Linux systems
        if ! command -v ansible >/dev/null 2>&1; then
            echo "Installing Ansible..."
            if [ "$CAN_SUDO" = true ]; then
                if command -v nala >/dev/null 2>&1; then
                    sudo nala install -y ansible
                elif command -v apt >/dev/null 2>&1; then
                    sudo apt update
                    sudo apt install -y ansible
                elif command -v yum >/dev/null 2>&1; then
                    sudo yum install -y epel-release
                    sudo yum install -y ansible
                elif command -v dnf >/dev/null 2>&1; then
                    sudo dnf install -y ansible
                else
                    echo "Unable to install Ansible - unsupported package manager"
                    exit 1
                fi
            elif command -v pip >/dev/null 2>&1; then
                pip install --user ansible
            elif command -v pip3 >/dev/null 2>&1; then
                pip3 install --user ansible
            else
                echo "Error: Cannot install Ansible. No sudo access and no pip/pip3 available." >&2
                echo "Please install Ansible manually (e.g., 'pip install --user ansible')." >&2
                exit 1
            fi
        fi

        # python3-debian is required by ansible.builtin.deb822_repository at
        # runtime (the module probes /usr/bin/python3 for the debian library).
        if command -v apt >/dev/null 2>&1; then
            if ! dpkg -s python3-debian >/dev/null 2>&1; then
                if [ "$CAN_SUDO" = true ]; then
                    echo "Installing python3-debian (required by deb822_repository)..."
                    if command -v nala >/dev/null 2>&1; then
                        sudo nala install -y python3-debian
                    else
                        sudo apt install -y python3-debian
                    fi
                else
                    echo "Warning: python3-debian is not installed and sudo is unavailable."
                    echo "  Playbooks using deb822_repository may fail until it is installed."
                fi
            fi
        fi
    fi
fi

# Prefer a user-local Ansible install (e.g. pip --user) when present so upgrades
# take effect even if an older distro package remains on PATH.
if [ -x "$HOME/.local/bin/ansible" ]; then
    PATH="$HOME/.local/bin:$PATH"
    export PATH
fi

# ansible.builtin.deb822_repository requires ansible-core >= 2.15. Distro
# packages (especially Ubuntu LTS) are often older; module resolution happens
# at parse time, so even Debian-only tasks fail on Ubuntu with an old Ansible.
# Returns 0 when ansible is missing or older than 2.15.
ansible_core_too_old() {
    if ! command -v ansible >/dev/null 2>&1; then
        return 0
    fi
    # First line examples:
    #   ansible [core 2.14.3]
    #   ansible 2.9.27   (pre-core branding; too old)
    _ver_line=$(ansible --version 2>/dev/null | head -n 1)
    _core_maj=$(printf '%s\n' "$_ver_line" | sed -n 's/.*\[core \([0-9][0-9]*\)\.\([0-9][0-9]*\).*/\1/p')
    _core_min=$(printf '%s\n' "$_ver_line" | sed -n 's/.*\[core \([0-9][0-9]*\)\.\([0-9][0-9]*\).*/\2/p')
    if [ -z "$_core_maj" ] || [ -z "$_core_min" ]; then
        return 0
    fi
    if [ "$_core_maj" -lt 2 ]; then
        return 0
    fi
    if [ "$_core_maj" -eq 2 ] && [ "$_core_min" -lt 15 ]; then
        return 0
    fi
    return 1
}

# Install/upgrade ansible-core via pip into the user site. Tries plain
# --user first; on PEP 668 externally-managed systems (Ubuntu 23.04+),
# retries with --break-system-packages for the user install only.
# python-debian is included so deb822_repository works when Ansible's
# interpreter is the same one pip targets (common with pip --user).
pip_install_ansible_user() {
    _pip_cmd="$1"
    if "$_pip_cmd" install --user --upgrade 'ansible-core>=2.15' 'ansible>=8' 'python-debian'; then
        return 0
    fi
    echo "  Retrying pip install with --break-system-packages (PEP 668)..."
    "$_pip_cmd" install --user --upgrade --break-system-packages \
        'ansible-core>=2.15' 'ansible>=8' 'python-debian'
}

ANSIBLE_WAS_UPGRADED=false
if ansible_core_too_old; then
    _cur=$(ansible --version 2>/dev/null | head -n 1 || echo "not installed")
    if [ "$offline_mode" = true ]; then
        if ! command -v ansible >/dev/null 2>&1; then
            echo "Error: Ansible is not installed and cannot be installed in --offline mode." >&2
        else
            echo "Error: Ansible is too old for this project in --offline mode (need ansible-core >= 2.15)." >&2
            echo "  Current: $_cur" >&2
        fi
        echo "Install ansible-core >= 2.15 while online (without --offline) and retry." >&2
        exit 1
    fi
    echo "Ansible is too old for this project (need ansible-core >= 2.15)."
    echo "  Current: $_cur"
    echo "Upgrading Ansible via pip (user install)..."
    _upgrade_ok=false
    if command -v pip3 >/dev/null 2>&1; then
        if pip_install_ansible_user pip3; then
            _upgrade_ok=true
        fi
    elif command -v pip >/dev/null 2>&1; then
        if pip_install_ansible_user pip; then
            _upgrade_ok=true
        fi
    fi
    if [ "$_upgrade_ok" = false ]; then
        echo "Error: Cannot upgrade Ansible automatically." >&2
        echo "Install a recent Ansible (core >= 2.15), e.g.:" >&2
        echo "  pip3 install --user --break-system-packages 'ansible>=8'" >&2
        echo "  # or on Ubuntu:" >&2
        echo "  sudo add-apt-repository --yes --update ppa:ansible/ansible" >&2
        echo "  sudo apt install -y ansible" >&2
        exit 1
    fi
    PATH="$HOME/.local/bin:$PATH"
    export PATH
    if ansible_core_too_old; then
        echo "Error: Ansible is still too old after upgrade." >&2
        echo "  PATH=$PATH" >&2
        ansible --version 2>&1 | head -n 3 >&2 || true
        exit 1
    fi
    echo "  Upgraded to: $(ansible --version | head -n 1)"
    ANSIBLE_WAS_UPGRADED=true
fi

# Update rustup if installed (upgrades rust toolchain and all components)
# Only update if not done in the last 24 hours
if [ "$offline_mode" != true ] && command -v rustup >/dev/null 2>&1; then
    if cache_expired "$RUSTUP_CACHE"; then
        echo "Updating Rust toolchain via rustup..."
        rustup update
        touch "$RUSTUP_CACHE"
    fi
fi

# community.general collection install policy (see community_general.sh).
# - macOS / Termux: latest from Galaxy; --force after an ansible-core upgrade.
# - Debian/Ubuntu: prefer the collection shipped with the *active* ansible so
#   Galaxy cannot shadow apt ansible-core. After a pip upgrade, or if no
#   bundled collection exists, install a Galaxy version pinned to this core.
# - Other Linux: latest from Galaxy; --force after an upgrade.
# Re-check at most once per day, but always repair a shadowing user install
# and always refresh after an ansible-core upgrade.
# shellcheck disable=SC1091  # Sourced from the same directory as this script
. "$(dirname "$0")/community_general.sh"

USER_COMMUNITY_GENERAL="${HOME}/.ansible/collections/ansible_collections/community/general"
USER_LIBRARY_FILTERING="${HOME}/.ansible/collections/ansible_collections/community/library_inventory_filtering_v1"

_cg_py_mod_loc=$(ansible --version 2>/dev/null | sed -n 's/^ *ansible python module location = //p' | head -n 1)
_cg_core=$(ansible --version 2>/dev/null | sed -n 's/^ansible \[core \([0-9.]*\)\].*/\1/p' | head -n 1)
_cg_has_bundled=0
if community_general_has_bundled "$_cg_py_mod_loc"; then
    _cg_has_bundled=1
fi
_cg_has_apt=0
if command -v apt >/dev/null 2>&1; then
    _cg_has_apt=1
fi
_cg_termux=0
if [ -n "$TERMUX_VERSION" ]; then
    _cg_termux=1
fi
_cg_upgraded=0
if [ "$ANSIBLE_WAS_UPGRADED" = true ]; then
    _cg_upgraded=1
fi
_cg_has_user_galaxy=0
if [ -d "$USER_COMMUNITY_GENERAL" ]; then
    _cg_has_user_galaxy=1
fi

if [ "$offline_mode" = true ]; then
    echo "Offline mode: skipping community.general collection check/install."
elif community_general_needs_repair "$_cg_has_apt" "$_cg_termux" "$OS" \
    "$_cg_has_bundled" "$_cg_has_user_galaxy" "$_cg_upgraded" ||
    [ "$ANSIBLE_WAS_UPGRADED" = true ] ||
    cache_expired "$ANSIBLE_GALAXY_CACHE"; then
    _cg_plan=$(community_general_plan "$OS" "$_cg_termux" "$_cg_upgraded" \
        "$_cg_has_apt" "$_cg_has_bundled" "$_cg_core")
    case "$_cg_plan" in
        use_bundled)
            echo "Using bundled community.general (compatible with this ansible-core)."
            if [ -d "$USER_COMMUNITY_GENERAL" ] || [ -d "$USER_LIBRARY_FILTERING" ]; then
                echo "Removing user Galaxy community.general (avoids shadowing bundled collection)..."
                rm -rf "$USER_COMMUNITY_GENERAL" "$USER_LIBRARY_FILTERING"
            fi
            ;;
        install\ *)
            _cg_install_args=${_cg_plan#install }
            echo "Installing $_cg_install_args..."
            # shellcheck disable=SC2086  # Intentional word splitting — spec and --force
            if ! ansible-galaxy collection install $_cg_install_args; then
                echo "Error: failed to install community.general collection." >&2
                exit 1
            fi
            ;;
        *)
            echo "Error: unknown community.general plan: $_cg_plan" >&2
            exit 1
            ;;
    esac
    touch "$ANSIBLE_GALAXY_CACHE"
fi

from_task=""
if [ -n "$from_playbook" ]; then
    _from_file=$from_playbook
    case "$_from_file" in
        *.yml) ;;
        *) _from_file="$_from_file.yml" ;;
    esac
    if [ ! -f "$_from_file" ]; then
        _from_file="$(dirname "$0")/${_from_file##*/}"
    fi
    from_task=$(include_guard_task_name "$_from_file") || exit 1
fi

# Ansible become cannot reuse a terminal sudo ticket. sudo timestamps are
# TTY-specific (tty_tickets), and Ansible invokes `sudo -H -S -n` without
# that TTY — so `sudo true` succeeding in this shell is not enough.
# Prompt with -K on Linux when passwordless sudo is unavailable.
# sudo-rs (Ubuntu 25.10+) rewrites the -p prompt, so use classic sudo.ws.
if [ -z "$TERMUX_VERSION" ] && [ "$OS" != "Darwin" ]; then
    _ab_exe_before=${ANSIBLE_BECOME_EXE:-}
    ansible_use_classic_sudo_for_become
    if [ -z "$_ab_exe_before" ] && [ -n "${ANSIBLE_BECOME_EXE:-}" ]; then
        echo "Ansible privilege escalation will use $ANSIBLE_BECOME_EXE."
        echo "The default sudo is sudo-rs, which rewrites the password prompt Ansible matches."
    fi
    _ab_already=0
    # shellcheck disable=SC2086  # Intentional word splitting — flags never contain spaces
    if ansible_become_has_password $flags; then
        _ab_already=1
    fi
    _ab_pwless=0
    if ansible_sudo_passwordless; then
        _ab_pwless=1
    fi
    _ab_interactive=0
    if [ -t 0 ]; then
        _ab_interactive=1
    fi
    if _ab_extra=$(ansible_become_extra_flags "$_ab_interactive" "$_ab_already" "$_ab_pwless"); then
        if [ -n "$_ab_extra" ]; then
            echo "Ansible privilege escalation cannot reuse this terminal's sudo ticket."
            echo "sudo timestamps are TTY-specific; Ansible runs sudo on a different TTY."
            echo "You will be prompted for your sudo password."
            flags="$flags $_ab_extra"
            # shellcheck disable=SC2086  # Intentional word splitting — become flags never contain spaces
            ensure_args_append $_ab_extra
        fi
    else
        echo "Error: Ansible privilege escalation requires a sudo password." >&2
        echo "A terminal sudo ticket (from 'sudo true') is not reused by Ansible." >&2
        echo "Re-run from a terminal, pass -K, or configure passwordless sudo." >&2
        exit 1
    fi
elif [ "$OS" = "Darwin" ]; then
    # Homebrew casks with .pkg installers (e.g. mactex) invoke sudo, which
    # cannot prompt without a controlling terminal inside Ansible. When a
    # collected playbook needs cask sudo and we are not in check mode, set up
    # a temporary SUDO_ASKPASS helper so Homebrew invokes `sudo -A`.
    # shellcheck disable=SC2086  # Intentional word splitting — flags never contain spaces
    if ! ansible_flags_check_mode $flags; then
        _darwin_pbs=$(collect_playbooks "$@")
        # shellcheck disable=SC2086  # Intentional word splitting — playbook paths have no spaces
        if ansible_playbooks_need_darwin_sudo $_darwin_pbs; then
            _da_already=0
            # shellcheck disable=SC2154  # ansible_args is set by ensure_parse_args
            if ansible_darwin_has_sudo_auth "$ansible_args"; then
                _da_already=1
            fi
            _da_pwless=0
            if ansible_sudo_passwordless; then
                _da_pwless=1
            fi
            _da_interactive=0
            if [ -t 0 ]; then
                _da_interactive=1
            fi
            if _da_action=$(ansible_darwin_askpass_action "$_da_interactive" "$_da_already" "$_da_pwless"); then
                if [ "$_da_action" = "prompt" ]; then
                    echo "Homebrew cask installation requires sudo, and Ansible runs without a terminal."
                    echo "Enter your sudo password once; it will be passed to brew via a temporary SUDO_ASKPASS helper."
                    ansible_prompt_darwin_sudo_askpass || exit 1
                fi
            else
                echo "Error: macOS Homebrew cask installation requires sudo." >&2
                echo "Ansible runs without a controlling terminal, so brew cannot prompt for a password." >&2
                echo "Re-run from a terminal, set SUDO_ASKPASS, pass -e ansible_become_password=..., or configure NOPASSWD." >&2
                exit 1
            fi
        fi
    fi
fi

# Pre-approve any verified-run URLs before the Ansible run so that
# non-interactive verified-run exec calls inside playbooks don't fail.
pre_approve_urls "$@" || exit 1

# Run each playbook target, tracking failures.
any_failed=false
ANSIBLE_RUN_LOG="$LOG_DIR/ensure_sh.ansible.log"
ANSIBLE_RUN_STATUS="$LOG_DIR/ensure_sh.ansible.status"

# One -K stays on this loop. Do not run herdr.yml first:
# that preliminary playbook prompts for become again. When this run will
# review skill text afterward, skip in-playbook apply-text. A direct
# ansible-playbook run does not pass the var, so an unapproved skill still
# fails that task. --check and -C do not defer and do not review.
_skill_check=0
_skill_follow=0
# shellcheck disable=SC2086  # Intentional word splitting — flags never contain spaces
for _skill_flag in $flags; do
    case "$_skill_flag" in
        --check|-C) _skill_check=1 ;;
    esac
done
if [ "$_skill_check" -eq 0 ]; then
    # shellcheck disable=SC2086  # Intentional word splitting — playbook names never contain spaces
    if any_arg_imports setup-herdr.yml $playbooks; then
        ensure_args_append -e setup_dev_defer_skill_apply=true
        _skill_follow=1
    fi
fi

# shellcheck disable=SC2086  # Intentional word splitting — playbook names never contain spaces
for playbook in $playbooks; do
    # Add .yml suffix only if it doesn't already exist
    case "$playbook" in
        *.yml) ;;
        *) playbook="$playbook.yml" ;;
    esac
    echo "==> Running playbook: $playbook"
    # Keep live stdout. Record ansible-playbook's status without pipefail:
    # the subshell writes $? after ansible-playbook, then tee displays output.
    if [ -n "$from_task" ]; then
        # eval keeps each quoted word in $ansible_args as one argument.
        (
            # shellcheck disable=SC2154  # ansible_args is set by ensure_parse_args
            eval "ansible-playbook -i inventory.ini $ansible_args --start-at-task \"\$from_task\" \"\$playbook\""
            echo $? >"$ANSIBLE_RUN_STATUS"
        ) 2>&1 | tee "$ANSIBLE_RUN_LOG"
    else
        (
            # shellcheck disable=SC2154  # ansible_args is set by ensure_parse_args
            eval "ansible-playbook -i inventory.ini $ansible_args \"\$playbook\""
            echo $? >"$ANSIBLE_RUN_STATUS"
        ) 2>&1 | tee "$ANSIBLE_RUN_LOG"
    fi
    _ap_status=1
    if [ -f "$ANSIBLE_RUN_STATUS" ]; then
        _ap_status=$(cat "$ANSIBLE_RUN_STATUS")
    fi
    if [ "$_ap_status" -ne 0 ]; then
        print_playbook_failure "$playbook" "$ANSIBLE_RUN_LOG" "$playbooks"
        any_failed=true
    fi
done

# The command module has no controlling terminal. The loop already installed
# the binaries. Review here and write with apply-text, which does not use
# become. A declined review fails this script. A playbook failure still
# fails it after this follow-up; the follow-up does not clear that failure.
# pre_approve_urls stays URL-only and already ran.
_skill_follow_rc=0
# --check and -C leave _skill_follow at 0, and so does a run that selected
# no skill playbook. The header marks the end of Ansible output.
if [ "$_skill_follow" -eq 1 ]; then
    printf '%s\n' "== Agent skill files =="
fi
# shellcheck disable=SC2086  # Intentional word splitting — playbook names never contain spaces
if any_arg_imports setup-herdr.yml $playbooks; then
    approve_herdr_skill "$(dirname "$0")" "$flags" || _skill_follow_rc=1
fi

if [ "$any_failed" = true ] || [ "$_skill_follow_rc" -ne 0 ]; then
    exit 1
fi
