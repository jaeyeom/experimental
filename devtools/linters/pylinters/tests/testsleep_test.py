"""Tests for pylinters.testsleep."""

import sys
import textwrap

import pytest
from pylinters import testsleep
from pylinters.core import errors, files


def run(
    tree: dict[str, str],
    cfg: testsleep.Config | None = None,
    paths: set[str] | None = None,
) -> testsleep.Result:
    """Check an in-memory tree."""
    fs = files.GitResolver("/repo", tree)
    return testsleep.check(
        fs,
        cfg or testsleep.Config(),
        read=lambda p: tree[p].encode(),
        paths=paths,
    )


def found(src: str, path: str = "a_test.py") -> list[tuple[int, str]]:
    """Return (line, rule) per violation in one dedented test file."""
    res = run({path: textwrap.dedent(src)})
    return [(v.line, v.rule) for v in res.violations]


# Reported sleeps


@pytest.mark.parametrize(
    "src",
    [
        "import time\ntime.sleep(1)\n",
        "import time as t\nt.sleep(0.5)\n",
        "from time import sleep\nsleep(1)\n",
        "from time import sleep as nap\nnap(1)\n",
        "import asyncio\nasync def f():\n    await asyncio.sleep(1)\n",
        "import trio\nasync def f():\n    await trio.sleep(1)\n",
        "import anyio\nasync def f():\n    await anyio.sleep(1)\n",
        "import gevent\ngevent.sleep(1)\n",
        "import time\ntime.sleep(delay)\n",
        "import time\ntime.sleep(seconds=1)\n",
    ],
)
def test_fixed_sleep_reported(src: str) -> None:
    """A sleep with a non-zero or unknown duration is reported."""
    assert [rule for _, rule in found(src)] == ["fixed-sleep"]


def test_message_names_the_call() -> None:
    """The message names the resolved call; the report adds the fix."""
    cfg = testsleep.Config()
    res = run({"a_test.py": "import time as t\nt.sleep(1)\n"}, cfg)
    assert str(res.violations[0]).startswith(
        "a_test.py:2: fixed-sleep: `time.sleep()` waits a fixed time"
    )
    assert "py-test-sleep: allow -- <reason>" in testsleep.format_report(
        res, cfg
    )
    assert testsleep.format_report(testsleep.Result([], 0), cfg) == ""


def test_counted_loop_is_not_a_poll() -> None:
    """A for loop without an exit sleeps a fixed total time."""
    src = """\
        import time
        for _ in range(3):
            time.sleep(1)
        """
    assert found(src) == [(3, "fixed-sleep")]


def test_while_true_without_exit_is_not_a_poll() -> None:
    """``while True`` with no exit is not bounded by a condition."""
    src = """\
        import time
        def f():
            while True:
                time.sleep(1)
        """
    assert found(src) == [(4, "fixed-sleep")]


def test_break_of_inner_loop_does_not_make_outer_a_poll() -> None:
    """A break leaves the innermost loop only."""
    src = """\
        import time
        def f(items):
            for _ in range(3):
                for item in items:
                    if item:
                        break
                time.sleep(1)
        """
    assert found(src) == [(7, "fixed-sleep")]


def test_loop_in_enclosing_function_does_not_cover_nested() -> None:
    """A function defined in a poll loop runs on its own schedule."""
    src = """\
        import time
        def f(ready):
            while not ready():
                def g():
                    time.sleep(1)
        """
    assert found(src) == [(5, "fixed-sleep")]


# Allowed sleeps


@pytest.mark.parametrize(
    "src",
    [
        "import time\ntime.sleep(0)\n",
        "import time\ntime.sleep(0.0)\n",
        "import asyncio\nasync def f():\n    await asyncio.sleep(0)\n",
        "import gevent\ngevent.sleep()\n",
        # Not the time module.
        "def f(clock):\n    clock.sleep(1)\n",
        "def f():\n    time = make_clock()\n    time.sleep(1)\n",
        "def sleep(s): ...\nsleep(1)\n",
    ],
)
def test_not_reported(src: str) -> None:
    """Zero sleeps, yields, and sleeps on other objects pass."""
    assert found(src) == []


@pytest.mark.parametrize(
    "src",
    [
        """\
        import time
        def f(ready):
            while not ready():
                time.sleep(0.01)
        """,
        """\
        import time
        def f(ready):
            for _ in range(100):
                if ready():
                    break
                time.sleep(0.01)
        """,
        """\
        import time
        def f(ready):
            while True:
                if ready():
                    return
                time.sleep(0.01)
        """,
        """\
        import time
        def f(ready):
            for _ in range(100):
                if ready():
                    return
                time.sleep(0.01)
            raise AssertionError("timed out")
        """,
        """\
        import time
        def f(ready):
            for _ in range(100):
                time.sleep(0.01)
                if not ready():
                    continue
                raise StopIteration
        """,
    ],
)
def test_poll_loop_allowed(src: str) -> None:
    """A sleep in a loop that ends on a condition is a poll interval."""
    assert found(src) == []


@pytest.mark.parametrize(
    "src",
    [
        """\
        import time
        from unittest import mock
        @mock.patch("time.sleep")
        def test_f(sleep):
            time.sleep(5)
        """,
        """\
        import time
        from unittest import mock
        @mock.patch("pkg.mod.time.sleep")
        class TestF:
            def test_f(self, sleep):
                time.sleep(5)
        """,
        """\
        import time
        from unittest import mock
        def test_f():
            with mock.patch.object(time, "sleep"):
                time.sleep(5)
        """,
        """\
        import time
        def test_f(monkeypatch):
            monkeypatch.setattr(time, "sleep", lambda s: None)
            time.sleep(5)
        """,
        """\
        import time
        def test_f(monkeypatch):
            monkeypatch.setattr("time.sleep", lambda s: None)
            time.sleep(5)
        """,
        """\
        import time
        def test_f(mocker):
            mocker.patch("time.sleep")
            time.sleep(5)
        """,
        """\
        import time
        from unittest import mock
        def test_f():
            mock.patch("time.sleep").start()
            time.sleep(5)
        """,
    ],
)
def test_patched_sleep_allowed(src: str) -> None:
    """A sleep while a patch of ``sleep`` is in force does not block."""
    assert found(src) == []


@pytest.mark.parametrize(
    "src",
    [
        # Built, never started.
        """\
        import time
        from unittest import mock
        def test_f():
            p = mock.patch("time.sleep")
            time.sleep(5)
        """,
        # Patched after the sleep.
        """\
        import time
        def test_f(monkeypatch):
            time.sleep(5)
            monkeypatch.setattr(time, "sleep", lambda s: None)
        """,
        # Conditionally patched.
        """\
        import time
        def test_f(monkeypatch, fast):
            if fast:
                monkeypatch.setattr(time, "sleep", lambda s: None)
            time.sleep(5)
        """,
        # Patches something else to the string "sleep".
        """\
        import time
        def test_f(monkeypatch, obj):
            monkeypatch.setattr(obj, "mode", "sleep")
            time.sleep(5)
        """,
        # Defined under the patch, may run after it is undone.
        """\
        import time
        from unittest import mock
        def test_f():
            with mock.patch("time.sleep"):
                def later():
                    time.sleep(5)
            later()
        """,
    ],
)
def test_patch_not_in_force_reported(src: str) -> None:
    """A patch that may not be active when the sleep runs does not count."""
    assert [rule for _, rule in found(src)] == ["fixed-sleep"]


# Event waits


@pytest.mark.parametrize(
    "src",
    [
        "import threading\nthreading.Event().wait(1)\n",
        "import threading\ndef f():\n    e = threading.Event()\n    e.wait(1)\n",
        "import threading\ndef f():\n    e = threading.Event()\n    e.wait(timeout=1)\n",
        "from threading import Event\ndef f():\n    e = Event()\n    e.wait(1)\n",
        "import asyncio\nasync def f():\n    await asyncio.Event().wait(1)\n",
        "import multiprocessing\nmultiprocessing.Event().wait(1)\n",
    ],
)
def test_unset_event_wait_reported(src: str) -> None:
    """Waiting on an event nothing can set is a sleep."""
    assert [rule for _, rule in found(src)] == ["unset-event-wait"]


@pytest.mark.parametrize(
    "src",
    [
        # Something may set it.
        (
            "import threading\ndef f(start):\n    e = threading.Event()\n"
            "    start(e)\n    e.wait(1)\n"
        ),
        (
            "import threading\ndef f():\n    e = threading.Event()\n"
            "    e.set()\n    e.wait(1)\n"
        ),
        # No timeout, or a zero one, never waits a fixed time.
        "import threading\nthreading.Event().wait()\n",
        "import threading\nthreading.Event().wait(None)\n",
        "import threading\nthreading.Event().wait(0)\n",
        # Rebound: not a single Event.
        (
            "import threading\ndef f(other):\n    e = threading.Event()\n"
            "    e = other\n    e.wait(1)\n"
        ),
        # An event from elsewhere.
        "def f(e):\n    e.wait(1)\n",
    ],
)
def test_settable_event_wait_allowed(src: str) -> None:
    """A wait on an event something else may set is a bounded wait."""
    assert found(src) == []


# The allow directive


def test_directive_with_reason_allows() -> None:
    """``# py-test-sleep: allow -- <reason>`` exempts the statement."""
    src = "import time\ntime.sleep(1)  # py-test-sleep: allow -- real device\n"
    assert found(src) == []


def test_directive_on_multiline_statement() -> None:
    """The directive may sit on any line of the statement."""
    src = """\
        import time
        time.sleep(
            1,
        )  # py-test-sleep: allow -- rate limit of the real API
        """
    assert found(src) == []


def test_directive_on_compound_header() -> None:
    """On a compound statement's header it covers the header only."""
    src = """\
        import time
        with open(time.sleep(1)):  # py-test-sleep: allow -- why
            time.sleep(2)
        """
    assert found(src) == [(3, "fixed-sleep")]


def test_directive_without_reason_reported() -> None:
    """A bare directive is reported and does not exempt."""
    src = "import time\ntime.sleep(1)  # py-test-sleep: allow\n"
    assert found(src) == [(2, "bare-allow"), (2, "fixed-sleep")]


def test_directive_in_string_ignored() -> None:
    """Only comments carry the directive."""
    src = 'import time\ntime.sleep(1); x = "# py-test-sleep: allow -- x"\n'
    assert found(src) == [(2, "fixed-sleep")]


def test_custom_directive() -> None:
    """allow-directive changes the text."""
    cfg = testsleep.Config(allow_directive="allow-sleep:")
    tree = {"a_test.py": "import time\ntime.sleep(1)  # allow-sleep: why\n"}
    assert run(tree, cfg).violations == []


# Scope


def test_only_test_files_checked() -> None:
    """Library code may sleep; only test files are checked."""
    sleep = "import time\ntime.sleep(1)\n"
    res = run(
        {
            "lib.py": sleep,
            "a_test.py": sleep,
            "test_b.py": sleep,
            "conftest.py": sleep,
            "pkg/tests/helpers.py": sleep,
        }
    )
    assert sorted({v.path for v in res.violations}) == [
        "a_test.py",
        "conftest.py",
        "pkg/tests/helpers.py",
        "test_b.py",
    ]
    assert res.files_scanned == 4


def test_custom_test_globs_and_exclude() -> None:
    """test-globs replaces the defaults; exclude removes files."""
    sleep = "import time\ntime.sleep(1)\n"
    cfg = testsleep.Config(test_globs=("**/*_check.py",), exclude=("slow/**",))
    res = run(
        {"a_check.py": sleep, "slow/b_check.py": sleep, "c_test.py": sleep},
        cfg,
    )
    assert [v.path for v in res.violations] == ["a_check.py"]


def test_paths_limit_reporting() -> None:
    """``paths`` limits the report to those files."""
    sleep = "import time\ntime.sleep(1)\n"
    res = run({"a_test.py": sleep, "b_test.py": sleep}, paths={"b_test.py"})
    assert [v.path for v in res.violations] == ["b_test.py"]


def test_parse_error_raised() -> None:
    """An unparseable test file is an error, not a silent pass."""
    with pytest.raises(errors.ParseError):
        run({"a_test.py": "def (:\n"})


def test_load_config(tmp_path: object) -> None:
    """[tool.pylinters.test-sleep] sets the globs, excludes, directive."""
    from pathlib import Path

    pyproject = Path(str(tmp_path)) / "pyproject.toml"
    pyproject.write_text(
        '[tool.pylinters]\nexclude = ["vendor/**"]\n\n'
        "[tool.pylinters.test-sleep]\n"
        'test-globs = ["**/*_check.py"]\n'
        'exclude = ["slow/**"]\n'
        'allow-directive = "allow-sleep:"\n'
    )
    cfg = testsleep.load_config(str(pyproject))
    assert cfg.test_globs == ("**/*_check.py",)
    assert cfg.exclude == ("vendor/**", "slow/**")
    assert cfg.allow_directive == "allow-sleep:"


def test_load_config_unknown_key(tmp_path: object) -> None:
    """An unknown key is a config error."""
    from pathlib import Path

    pyproject = Path(str(tmp_path)) / "pyproject.toml"
    pyproject.write_text("[tool.pylinters.test-sleep]\nnope = 1\n")
    with pytest.raises(errors.ConfigError):
        testsleep.load_config(str(pyproject))


if __name__ == "__main__":
    sys.exit(pytest.main([__file__, *sys.argv[1:]]))
