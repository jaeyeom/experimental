#!/usr/bin/env python3
"""Export and verify deterministic JSON tool manifests for Ansible profiles."""

from __future__ import annotations

import argparse
import hashlib
import json
import os
import platform
import re
import shutil
import subprocess
import sys
from datetime import UTC, datetime
from pathlib import Path
from typing import TYPE_CHECKING, Any

if TYPE_CHECKING:
    from collections.abc import Sequence

SCHEMA_VERSION = 1
DEFAULT_VERSION_TIMEOUT_SECONDS = 2.0

_IMPORT_RE = re.compile(r"^\s*(?:-\s+)?import_playbook:\s*([^\s#]+)")
_ENSURE_RE = re.compile(
    r"^\s*-\s*name:\s*Ensure\s+([A-Za-z0-9_.-]+)\s+is\s+present\s*$"
)
_COMMAND_V_RE = re.compile(
    r"^\s*shell:\s*command\s+-v\s+([A-Za-z0-9_.-]+)\s*$"
)
_NON_TOOL_PREFIXES = ("setup-", "profile-")
_NON_TOOL_NAMES = frozenset({"all.yml", "gather-facts.yml", "spacemacs.yml"})


def normalize_playbook_name(name: str) -> str:
    """Normalize a playbook name or relative reference to end with .yml."""
    cleaned = name.strip().strip("'\"")
    if not cleaned.endswith((".yml", ".yaml")):
        cleaned += ".yml"
    return cleaned


def extract_imports(text: str) -> list[str]:
    """Return normalized playbook names imported via import_playbook lines."""
    imports: list[str] = []
    for line in text.splitlines():
        before_comment = line.split("#", 1)[0]
        match = _IMPORT_RE.match(before_comment)
        if match:
            imports.append(normalize_playbook_name(match.group(1)))
    return imports


def extract_tool_command(playbook_name: str, text: str) -> str | None:
    """Extract the tool command name from a playbook, or None if none."""
    for line in text.splitlines():
        match = _ENSURE_RE.match(line)
        if match:
            return match.group(1)

    base = Path(playbook_name).name
    if base.startswith(_NON_TOOL_PREFIXES) or base in _NON_TOOL_NAMES:
        return None

    for line in text.splitlines():
        match = _COMMAND_V_RE.match(line)
        if match:
            return match.group(1)
    return None


def _resolve_root_playbook(ansible_dir: Path, raw_name: str) -> Path:
    """Resolve a requested root playbook path under ansible_dir."""
    normalized = normalize_playbook_name(raw_name)
    candidate = ansible_dir / normalized
    if candidate.is_file():
        return candidate
    raw_path = Path(raw_name)
    if raw_path.is_file():
        return raw_path
    raise FileNotFoundError(f"Playbook not found: {candidate}")


def _relative_playbook_name(path: Path, base_dir: Path) -> str:
    """Return path relative to base_dir when possible, else its filename."""
    try:
        return path.resolve().relative_to(base_dir.resolve()).as_posix()
    except ValueError:
        return path.name


def collect_playbooks(
    ansible_dir: Path,
    playbooks: Sequence[str],
) -> tuple[list[str], list[tuple[str, str]]]:
    """Traverse root playbooks and return (roots, sorted (cmd, playbook))."""
    visited: set[Path] = set()
    tools_by_cmd: dict[str, str] = {}
    root_names: list[str] = []

    def visit(playbook_path: Path, root_dir: Path) -> None:
        resolved = playbook_path.resolve()
        if resolved in visited:
            return
        visited.add(resolved)

        text = resolved.read_text(encoding="utf-8")
        rel_name = _relative_playbook_name(resolved, root_dir)
        cmd = extract_tool_command(rel_name, text)
        if cmd is not None and cmd not in tools_by_cmd:
            tools_by_cmd[cmd] = rel_name

        for imported in extract_imports(text):
            imp_path = resolved.parent / imported
            if not imp_path.is_file():
                imp_path = root_dir / imported
            if not imp_path.is_file():
                raise FileNotFoundError(
                    f"Imported playbook not found: {imported} "
                    f"(from {rel_name})"
                )
            visit(imp_path, root_dir)

    for raw in playbooks:
        root_path = _resolve_root_playbook(ansible_dir, raw)
        root_names.append(_relative_playbook_name(root_path, ansible_dir))
        visit(root_path, ansible_dir)

    sorted_roots = sorted(set(root_names))
    sorted_tools = sorted(tools_by_cmd.items(), key=lambda item: item[0])
    return sorted_roots, sorted_tools


def compute_sha256(path: Path) -> str | None:
    """Compute lowercase hex SHA-256 of path, or None if unreadable."""
    try:
        digest = hashlib.sha256()
        with path.open("rb") as handle:
            while chunk := handle.read(65536):
                digest.update(chunk)
        return digest.hexdigest()
    except OSError:
        return None


def _first_non_empty_line(text: str) -> str | None:
    """Return the first stripped non-empty line from text, or None."""
    for line in text.splitlines():
        stripped = line.strip()
        if stripped:
            return stripped
    return None


def probe_version(
    binary_path: str,
    timeout: float | None = None,
) -> str | None:
    """Run [binary_path, '--version'] and return first non-empty line."""
    effective_timeout = (
        DEFAULT_VERSION_TIMEOUT_SECONDS if timeout is None else timeout
    )
    try:
        result = subprocess.run(
            [binary_path, "--version"],
            capture_output=True,
            text=True,
            timeout=effective_timeout,
            check=False,
            stdin=subprocess.DEVNULL,
        )
    except (OSError, subprocess.TimeoutExpired):
        return None

    if result.returncode != 0:
        return None

    line = _first_non_empty_line(result.stdout or "")
    if line is not None:
        return line
    return _first_non_empty_line(result.stderr or "")


def inspect_tool(
    command: str,
    playbook: str,
    *,
    include_version: bool = True,
    path_env: str | None = None,
) -> dict[str, Any]:
    """Inspect a single tool command on PATH and return its manifest record."""
    which_path = shutil.which(command, path=path_env)
    if which_path is None:
        return {
            "command": command,
            "installed": False,
            "path": None,
            "playbook": playbook,
            "realpath": None,
            "sha256": None,
            "version": None,
        }

    resolved = os.path.realpath(which_path)
    sha256 = compute_sha256(Path(resolved))
    version = probe_version(which_path) if include_version else None
    return {
        "command": command,
        "installed": True,
        "path": which_path,
        "playbook": playbook,
        "realpath": resolved,
        "sha256": sha256,
        "version": version,
    }


def build_host_info() -> dict[str, str]:
    """Return host OS, architecture, and platform metadata."""
    return {
        "arch": platform.machine(),
        "os": platform.system().lower(),
        "platform": platform.platform(),
    }


def export_manifest(
    ansible_dir: Path,
    playbooks: Sequence[str],
    *,
    include_version: bool = True,
    path_env: str | None = None,
) -> dict[str, Any]:
    """Build a deterministic manifest dict for the requested playbooks."""
    roots, cmd_playbooks = collect_playbooks(ansible_dir, playbooks)
    tools = [
        inspect_tool(
            cmd,
            playbook,
            include_version=include_version,
            path_env=path_env,
        )
        for cmd, playbook in cmd_playbooks
    ]
    timestamp = (
        datetime.now(UTC).isoformat(timespec="seconds").replace("+00:00", "Z")
    )
    return {
        "generated_at": timestamp,
        "host": build_host_info(),
        "playbooks": roots,
        "schema_version": SCHEMA_VERSION,
        "tools": tools,
    }


def format_manifest(manifest: dict[str, Any]) -> str:
    """Serialize manifest to deterministic formatted JSON."""
    return json.dumps(manifest, indent=2, sort_keys=True) + "\n"


def verify_manifest(
    manifest: dict[str, Any],
    *,
    include_version: bool = True,
    path_env: str | None = None,
) -> list[str]:
    """Compare current PATH binaries against manifest; return drift lines."""
    tools = manifest.get("tools")
    if not isinstance(tools, list):
        raise TypeError("Manifest 'tools' must be a list")

    drifts: list[str] = []
    for entry in tools:
        if not isinstance(entry, dict):
            raise TypeError("Each manifest tool entry must be an object")
        if not entry.get("installed"):
            continue

        cmd = str(entry["command"])
        current_path = shutil.which(cmd, path=path_env)
        if current_path is None:
            drifts.append(f"{cmd}: missing from PATH")
            continue

        resolved = os.path.realpath(current_path)
        actual_sha = compute_sha256(Path(resolved))
        expected_sha = entry.get("sha256")
        if expected_sha is not None and actual_sha != expected_sha:
            drifts.append(
                f"{cmd}: sha256 mismatch "
                f"(expected {expected_sha}, got {actual_sha})"
            )

        if include_version:
            expected_ver = entry.get("version")
            if expected_ver:
                actual_ver = probe_version(current_path)
                if actual_ver != expected_ver:
                    drifts.append(
                        f"{cmd}: version mismatch "
                        f"(expected {expected_ver!r}, got {actual_ver!r})"
                    )
    return drifts


def _build_parser() -> argparse.ArgumentParser:
    """Build the CLI argument parser."""
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument(
        "--ansible-dir",
        type=Path,
        default=None,
        help="Directory containing Ansible playbooks (default: script dir)",
    )
    parser.add_argument(
        "--output",
        type=Path,
        default=None,
        help="Write manifest JSON to FILE instead of stdout",
    )
    parser.add_argument(
        "--no-version",
        action="store_true",
        help="Skip --version probing during export or version check on verify",
    )
    parser.add_argument(
        "--verify",
        type=Path,
        default=None,
        metavar="MANIFEST.json",
        help="Verify current PATH tools against a saved manifest JSON file",
    )
    parser.add_argument(
        "playbooks",
        nargs="*",
        help="Playbook names or files to traverse (e.g. profile-minimal)",
    )
    return parser


def main(argv: list[str] | None = None) -> int:
    """CLI entry point for exporting or verifying tool manifests."""
    parser = _build_parser()
    args = parser.parse_args(argv)

    if args.verify is not None:
        if args.playbooks:
            parser.error("cannot combine --verify with playbook arguments")
        if args.output is not None:
            parser.error("cannot combine --verify with --output")
        try:
            raw = args.verify.read_text(encoding="utf-8")
            manifest = json.loads(raw)
            if not isinstance(manifest, dict):
                raise TypeError("Manifest root must be a JSON object")
            drifts = verify_manifest(
                manifest,
                include_version=not args.no_version,
            )
        except (OSError, json.JSONDecodeError, TypeError, ValueError) as exc:
            sys.stderr.write(f"Error verifying {args.verify}: {exc}\n")
            return 1

        if drifts:
            for line in drifts:
                sys.stdout.write(f"{line}\n")
            return 1
        return 0

    if not args.playbooks:
        parser.error(
            "at least one playbook is required unless --verify is set"
        )

    ansible_dir = (
        args.ansible_dir
        if args.ansible_dir is not None
        else Path(__file__).resolve().parent
    )
    try:
        manifest = export_manifest(
            ansible_dir,
            args.playbooks,
            include_version=not args.no_version,
        )
    except (FileNotFoundError, OSError) as exc:
        sys.stderr.write(f"Error exporting manifest: {exc}\n")
        return 1

    rendered = format_manifest(manifest)
    if args.output is not None:
        args.output.parent.mkdir(parents=True, exist_ok=True)
        args.output.write_text(rendered, encoding="utf-8")
    else:
        sys.stdout.write(rendered)
    return 0


if __name__ == "__main__":
    sys.exit(main())
