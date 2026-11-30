"""End-to-end tests for the py-test-sleep CLI."""

import io
import shutil
import subprocess
import sys
from pathlib import Path

import pytest
from pylinters.cli import testsleep as cli

pytestmark = pytest.mark.skipif(
    shutil.which("git") is None, reason="git not on PATH"
)

SLEEP = "import time\n\n\ndef test_a():\n    time.sleep(1)\n"
GOOD = {"a_test.py": "def test_a():\n    pass\n", "lib.py": SLEEP}
BAD = {**GOOD, "a_test.py": SLEEP}
VIOLATION = (
    "a_test.py:5: fixed-sleep: `time.sleep()` waits a fixed time; "
    "wait on the condition instead"
)


def make_repo(root: Path, tree: dict[str, str]) -> Path:
    """Create a git repo at ``root`` holding ``tree``, all files added."""
    for rel, text in tree.items():
        path = root / rel
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(text)
    subprocess.run(["git", "init", "-q"], cwd=root, check=True)
    subprocess.run(["git", "add", "-A"], cwd=root, check=True)
    return root


def call(argv: list[str], stdin: bytes = b"") -> tuple[int, str, str]:
    """Run the CLI in-process and capture exit code, stdout, stderr."""
    out, err = io.StringIO(), io.StringIO()
    code = cli.main(argv, stdin=io.BytesIO(stdin), stdout=out, stderr=err)
    return code, out.getvalue(), err.getvalue()


def test_pass_exit_0(tmp_path: Path, monkeypatch: pytest.MonkeyPatch) -> None:
    """A clean tree exits 0; library sleeps are out of scope."""
    make_repo(tmp_path, GOOD)
    monkeypatch.chdir(tmp_path)
    assert call([]) == (
        0,
        "PASSED: no fixed sleep in a test (1 test file(s) scanned).\n",
        "",
    )


def test_violation_exit_1(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    """A sleep in a test exits 1 with the finding and the hint."""
    make_repo(tmp_path, BAD)
    monkeypatch.chdir(tmp_path)
    code, out, err = call([])
    assert (code, err) == (1, "")
    assert out.splitlines()[0] == VIOLATION
    assert "py-test-sleep: allow -- <reason>" in out


def test_paths_and_stdin0(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    """Paths and --stdin0 limit reporting to the given files."""
    make_repo(tmp_path, {**BAD, "b_test.py": "x = 1\n"})
    monkeypatch.chdir(tmp_path)
    assert call(["b_test.py"])[0] == 0
    assert call(["--stdin0"], stdin=b"b_test.py\0")[0] == 0
    assert call(["--stdin0"], stdin=b"a_test.py\0")[0] == 1


def test_flags_override_config(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    """--test-glob replaces, --exclude adds, --allow-directive replaces."""
    make_repo(
        tmp_path,
        {
            **BAD,
            "pyproject.toml": "[tool.pylinters.test-sleep]\n"
            'test-globs = ["lib.py"]\n',
        },
    )
    monkeypatch.chdir(tmp_path)
    assert call([])[1].startswith("lib.py:5: fixed-sleep:")
    assert call(["--test-glob", "*_test.py"])[1].startswith("a_test.py:5:")
    assert call(["--exclude", "lib.py"])[0] == 0
    (tmp_path / "lib.py").write_text(
        SLEEP.replace("(1)", "(1)  # allow-sleep: real clock")
    )
    assert call(["--allow-directive", "allow-sleep:"])[0] == 0


def test_bad_config_exit_2(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    """An invalid config is exit 2."""
    make_repo(
        tmp_path,
        {**GOOD, "pyproject.toml": "[tool.pylinters.test-sleep]\nx = 1\n"},
    )
    monkeypatch.chdir(tmp_path)
    code, _, err = call([])
    assert code == 2
    assert "py-test-sleep: error:" in err


if __name__ == "__main__":
    sys.exit(pytest.main([__file__, *sys.argv[1:]]))
