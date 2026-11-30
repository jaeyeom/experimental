"""Flag fixed-duration sleeps and waits in Python tests.

A test that waits a fixed time is flaky when the wait is too short under
load, and slow when it is long enough, because every run pays for it.
Waiting on the condition itself returns as soon as the condition holds, and
its timeout only bounds the failure case.

In a test file (``test-globs``) three rules apply:

- ``fixed-sleep``: ``time.sleep``, ``asyncio.sleep``, ``trio.sleep``,
  ``anyio.sleep`` or ``gevent.sleep`` with a duration that is not a literal
  ``0``. A ``gevent.sleep()`` with no duration only yields.
- ``unset-event-wait``: ``.wait(timeout)`` on an ``Event`` nothing can set:
  one built inline (``threading.Event().wait(2)``), or a name bound once to
  a new ``Event`` and used for nothing but ``.wait``.
- ``bare-allow``: the allow directive with no reason after it.

A sleep is allowed:

- inside a loop that can end on a condition: a ``while`` loop whose test is
  not a constant true, or a loop whose body returns, raises, or breaks out
  of it. That is a poll, and the sleep is its interval. A function defined
  in the loop does not count: it runs on its own schedule;
- while a patch of ``sleep`` is in force: a ``mock.patch`` of it decorating
  the function or its class, a ``with`` block the call runs in, or an
  earlier top-level statement of the function that activates one
  (``monkeypatch.setattr``, ``mocker.patch``, ``mock.patch(...).start()``);
- on a statement whose comment carries the directive and a reason:
  ``# py-test-sleep: allow -- <reason>``.

A fake clock (freezegun, time-machine) is not an exemption: it fakes the
time the code reads, while ``time.sleep`` still blocks for real.
"""

from __future__ import annotations

import ast
from collections.abc import Callable, Collection, Iterator, Mapping, Sequence
from dataclasses import dataclass

from pylinters.core import config, errors, files, globs, guards, imports, names

CHECKER = "test-sleep"
DEFAULT_DIRECTIVE = "py-test-sleep: allow"
DEFAULT_TEST_GLOBS: tuple[str, ...] = (
    "**/test_*.py",
    "**/*_test.py",
    "**/conftest.py",
    "**/tests/**",
)

Reader = Callable[[str], bytes]

# A call without a duration only yields for gevent; others need one.
SLEEPS = frozenset(
    {
        "time.sleep",
        "asyncio.sleep",
        "trio.sleep",
        "anyio.sleep",
        "gevent.sleep",
    }
)
EVENTS = frozenset(
    {
        "threading.Event",
        "asyncio.Event",
        "multiprocessing.Event",
        "gevent.event.Event",
    }
)
_DURATION_KEYWORDS = frozenset({"seconds", "secs", "delay", "duration"})
_ACTIVE_PATCH_FIXTURES = frozenset({"monkeypatch", "mocker"})
_SCOPES = (ast.FunctionDef, ast.AsyncFunctionDef, ast.Lambda)
_LOOPS = (ast.For, ast.AsyncFor, ast.While)


@dataclass(frozen=True)
class Config:
    """Settings for one run; ``exclude`` is shared plus checker excludes."""

    test_globs: tuple[str, ...] = DEFAULT_TEST_GLOBS
    exclude: tuple[str, ...] = ()
    generated: tuple[str, ...] = config.DEFAULT_GENERATED
    allow_directive: str = DEFAULT_DIRECTIVE


@dataclass(frozen=True)
class Violation:
    """One finding."""

    path: str
    line: int
    rule: str
    message: str

    def __str__(self) -> str:
        """Render as ``path:line: rule: message``."""
        return f"{self.path}:{self.line}: {self.rule}: {self.message}"


@dataclass(frozen=True)
class Result:
    """The outcome of a check."""

    violations: list[Violation]
    files_scanned: int


def load_config(pyproject_path: str) -> Config:
    """Read the shared and ``test-sleep`` settings from pyproject.toml.

    Raises:
        ConfigError: Invalid TOML, an unknown key, or a wrong value type.
    """
    shared, table = config.load_table(pyproject_path, (CHECKER,))
    own = table.get(CHECKER, {})
    where = f"{pyproject_path} [tool.pylinters.{CHECKER}]"
    config.check_keys(own, ("test-globs", "exclude", "allow-directive"), where)
    directive = own.get("allow-directive", DEFAULT_DIRECTIVE)
    if not isinstance(directive, str) or not directive:
        raise errors.ConfigError(
            f"{where}: allow-directive must be a non-empty string"
        )
    return Config(
        test_globs=config.string_list(
            own.get("test-globs", list(DEFAULT_TEST_GLOBS)),
            "test-globs",
            where,
        ),
        exclude=shared.exclude
        + config.string_list(own.get("exclude", []), "exclude", where),
        generated=shared.generated,
        allow_directive=directive,
    )


def in_scope(cfg: Config, path: str) -> bool:
    """Return whether ``path`` is a test file subject to the check."""
    return globs.match_any(cfg.test_globs, path) and not (
        globs.match_any(cfg.exclude, path)
        or globs.match_any(cfg.generated, path)
    )


def check(
    fs: files.FileSet,
    cfg: Config | None = None,
    read: Reader | None = None,
    paths: Collection[str] | None = None,
) -> Result:
    """Check every test file, reporting only ``paths`` when given.

    Raises:
        ParseError: A scanned file is not valid Python.
    """
    cfg = cfg if cfg is not None else Config()
    reader = read if read is not None else files.root_reader(fs)
    violations: list[Violation] = []
    scanned = 0
    for path in fs.py_files():
        if (paths is not None and path not in paths) or not in_scope(
            cfg, path
        ):
            continue
        try:
            data = reader(path)
        except FileNotFoundError:
            continue  # tracked but gone from the work tree
        scanned += 1
        violations.extend(find_violations(data, path, cfg.allow_directive))
    violations.sort(key=lambda v: (v.path, v.line, v.rule))
    return Result(violations, scanned)


def format_report(result: Result, cfg: Config) -> str:
    """Render violations plus a fix hint; ``""`` when there are none."""
    if not result.violations:
        return ""
    lines = [str(v) for v in result.violations]
    lines.append("")
    lines.append(
        "A fixed wait flakes when it is too short and slows every run when "
        "it is long enough. Wait on the condition instead: an event the "
        "code under test sets, a poll loop that exits once the condition "
        "holds, or a patched sleep. A genuine exception carries "
        f"'# {cfg.allow_directive} -- <reason>' on the statement."
    )
    return "\n".join(lines) + "\n"


def find_violations(data: bytes, path: str, directive: str) -> list[Violation]:
    """Return the findings for one test file.

    Raises:
        ParseError: The source is not valid Python.
    """
    tree, comments = imports.parse_module(data, path)
    out: list[Violation] = []
    allowed: set[int] = set()
    for line, text in comments.items():
        at = text.find(directive)
        if at < 0:
            continue
        if text[at + len(directive) :].strip(" \t-:—"):
            allowed.add(line)
        else:
            out.append(
                Violation(
                    path,
                    line,
                    "bare-allow",
                    f"`# {directive}` needs a reason: "
                    f"`# {directive} -- <reason>`",
                )
            )
    colons = guards.colon_positions(data) if allowed else []
    bound = names.Names(tree)
    unset = _unset_events(tree, bound)
    for call, ancestors in _calls(tree, []):
        rule, what = _classify(call, bound, unset)
        if not rule or _allowed_by_context(ancestors):
            continue
        stmt = next(n for n in reversed(ancestors) if isinstance(n, ast.stmt))
        first, last = (
            guards.directive_lines(stmt, colons) if allowed else (0, -1)
        )
        if any(first <= line <= last for line in allowed):
            continue
        out.append(
            Violation(
                path,
                call.lineno,
                rule,
                f"`{what}` waits a fixed time; wait on the condition instead",
            )
        )
    return out


def _calls(
    node: ast.AST, ancestors: list[ast.AST]
) -> Iterator[tuple[ast.Call, list[ast.AST]]]:
    """Yield every call in ``node`` with its ancestors, outermost first."""
    if isinstance(node, ast.Call):
        yield node, ancestors
    for child in ast.iter_child_nodes(node):
        yield from _calls(child, [*ancestors, node])


def _resolve(func: ast.expr, bound: names.Names) -> str | None:
    """Return the dotted name of an imported ``func``, or ``None``."""
    root = func
    while isinstance(root, ast.Attribute):
        root = root.value
    if not isinstance(root, ast.Name) or not bound.is_imported(root.id):
        return None
    return bound.qualified(func)


def _classify(
    call: ast.Call, bound: names.Names, unset: set[int]
) -> tuple[str, str]:
    """Return ``(rule, call text)`` for a fixed wait, else ``("", "")``."""
    name = _resolve(call.func, bound)
    if name in SLEEPS:
        duration = _arg(call, 0, _DURATION_KEYWORDS)
        if duration is None or _is_zero(duration):
            return "", ""
        return "fixed-sleep", f"{name}()"
    if not (isinstance(call.func, ast.Attribute) and call.func.attr == "wait"):
        return "", ""
    timeout = _arg(call, 0, {"timeout"})
    if (
        timeout is None
        or _is_zero(timeout)
        or (isinstance(timeout, ast.Constant) and timeout.value is None)
    ):
        return "", ""
    receiver = call.func.value
    inline = (
        isinstance(receiver, ast.Call)
        and _resolve(receiver.func, bound) in EVENTS
    )
    if inline or id(receiver) in unset:
        return "unset-event-wait", "Event().wait()"
    return "", ""


def _arg(
    call: ast.Call, position: int, keywords: Collection[str]
) -> ast.expr | None:
    if len(call.args) > position:
        return call.args[position]
    return next((k.value for k in call.keywords if k.arg in keywords), None)


def _is_zero(node: ast.expr) -> bool:
    return (
        isinstance(node, ast.Constant)
        and not isinstance(node.value, bool)
        and isinstance(node.value, int | float)
        and node.value == 0
    )


def _str_arg(call: ast.Call, position: int, keyword: str) -> str | None:
    node = _arg(call, position, {keyword})
    if isinstance(node, ast.Constant) and isinstance(node.value, str):
        return node.value
    return None


def _names_sleep(target: str | None) -> bool:
    return target is not None and (
        target == "sleep" or target.endswith(".sleep")
    )


def _is_sleep_patch(node: ast.expr) -> bool:
    """Report whether ``node`` is a call that replaces ``sleep``.

    ``mock.patch('time.sleep')``, ``mock.patch.object(time, 'sleep')``,
    ``monkeypatch.setattr(time, 'sleep', ...)``,
    ``monkeypatch.setattr('time.sleep', ...)``, ``mocker.patch(...)``.
    Only the argument naming the target is read, so
    ``monkeypatch.setattr(obj, 'mode', 'sleep')`` is not one.
    """
    if not isinstance(node, ast.Call):
        return False
    func = node.func
    tail = func.attr if isinstance(func, ast.Attribute) else None
    if isinstance(func, ast.Name):
        tail = func.id
    if tail == "patch":
        return _names_sleep(_str_arg(node, 0, "target"))
    if tail == "object":
        return _str_arg(node, 1, "attribute") == "sleep"
    if tail == "setattr":
        dotted = _str_arg(node, 0, "target")
        if dotted is not None:
            return _names_sleep(dotted)
        return _str_arg(node, 1, "name") == "sleep"
    return False


def _activates_sleep_patch(stmt: ast.stmt) -> bool:
    """Report whether running ``stmt`` is certain to patch ``sleep``.

    The statement's whole value must be the activating call, alone or
    assigned: a patcher only built, or a patch inside a larger expression,
    may never take effect.
    """
    if not isinstance(stmt, ast.Expr | ast.Assign | ast.AnnAssign):
        return False
    call = stmt.value
    if not isinstance(call, ast.Call):
        return False
    func = call.func
    if (
        isinstance(func, ast.Attribute)
        and func.attr == "start"
        and not call.args
        and _is_sleep_patch(func.value)
    ):
        return True
    root = func
    while isinstance(root, ast.Attribute):
        root = root.value
    return (
        _is_sleep_patch(call)
        and isinstance(root, ast.Name)
        and root.id in _ACTIVE_PATCH_FIXTURES
    )


def _decorated_with_patch(node: ast.AST) -> bool:
    return any(_is_sleep_patch(d) for d in getattr(node, "decorator_list", []))


def _allowed_by_context(ancestors: Sequence[ast.AST]) -> bool:
    """Report whether a poll or an active patch covers a wait.

    The search for a loop or a ``with`` stops at the innermost function: a
    function defined in a poll loop or a patched block can run after either
    has ended.
    """
    index = next(
        (
            i
            for i in range(len(ancestors) - 1, -1, -1)
            if isinstance(ancestors[i], _SCOPES)
        ),
        None,
    )
    own = ancestors if index is None else ancestors[index + 1 :]
    if any(isinstance(n, _LOOPS) and _is_poll(n) for n in own):
        return True
    if any(
        isinstance(n, ast.With | ast.AsyncWith)
        and any(_is_sleep_patch(item.context_expr) for item in n.items)
        for n in own
    ):
        return True
    if index is None:
        return False
    function = ancestors[index]
    if _decorated_with_patch(function):
        return True
    for outer in reversed(ancestors[:index]):
        if not isinstance(outer, ast.ClassDef):
            break
        if _decorated_with_patch(outer):
            return True
    if isinstance(function, ast.Lambda):
        return False
    assert isinstance(function, ast.FunctionDef | ast.AsyncFunctionDef)
    holder = ancestors[index + 1]
    if not any(stmt is holder for stmt in function.body):
        return False  # a default value or decorator runs at definition
    for earlier in function.body:
        if earlier is holder:
            return False
        if _activates_sleep_patch(earlier):
            return True
    return False


def _is_poll(loop: ast.For | ast.AsyncFor | ast.While) -> bool:
    """Report whether ``loop`` can end on a condition."""
    if isinstance(loop, ast.While) and not (
        isinstance(loop.test, ast.Constant) and loop.test.value
    ):
        return True
    return any(_leaves(stmt) for stmt in loop.body)


def _leaves(node: ast.AST) -> bool:
    """Report whether ``node`` returns, raises, or breaks its loop.

    A ``break`` in a nested loop leaves only that loop.
    """
    if isinstance(node, ast.Return | ast.Raise | ast.Break):
        return True
    if isinstance(node, _LOOPS):
        return any(_exits(s) for s in (*node.body, *node.orelse))
    return any(
        _leaves(child)
        for child in ast.iter_child_nodes(node)
        if not isinstance(child, (*_SCOPES, ast.ClassDef))
    )


def _exits(node: ast.AST) -> bool:
    """Report whether ``node`` returns or raises, outside nested scopes."""
    if isinstance(node, ast.Return | ast.Raise):
        return True
    return any(
        _exits(child)
        for child in ast.iter_child_nodes(node)
        if not isinstance(child, (*_SCOPES, ast.ClassDef))
    )


def _scope_nodes(node: ast.AST) -> Iterator[ast.AST]:
    """Yield ``node``'s descendants, not entering nested scopes."""
    for child in ast.iter_child_nodes(node):
        yield child
        if not isinstance(child, (*_SCOPES, ast.ClassDef)):
            yield from _scope_nodes(child)


def _unset_events(tree: ast.Module, bound: names.Names) -> set[int]:
    """Return ids of ``Name`` receivers of an ``Event`` used only to wait.

    Per scope, a name assigned exactly once, from an ``Event`` constructor,
    whose every other appearance in that scope (nested functions included)
    receives ``.wait(...)``. Any other use may set it.
    """
    receivers: set[int] = set()
    scopes: list[ast.AST] = [tree]
    scopes += [
        n
        for n in ast.walk(tree)
        if isinstance(n, ast.FunctionDef | ast.AsyncFunctionDef)
    ]
    for scope in scopes:
        stores: dict[str, int] = {}
        for node in _scope_nodes(scope):
            if isinstance(node, ast.Name) and isinstance(
                node.ctx, ast.Store | ast.Del
            ):
                stores[node.id] = stores.get(node.id, 0) + 1
        uses: dict[str, list[ast.Name] | None] = {}
        for node in _scope_nodes(scope):
            if (
                isinstance(node, ast.Assign)
                and len(node.targets) == 1
                and isinstance(node.targets[0], ast.Name)
                and isinstance(node.value, ast.Call)
                and _resolve(node.value.func, bound) in EVENTS
                and stores.get(node.targets[0].id) == 1
            ):
                uses[node.targets[0].id] = []
        if not uses:
            continue
        parents: Mapping[ast.AST, ast.AST] = {
            child: parent
            for parent in ast.walk(scope)
            for child in ast.iter_child_nodes(parent)
        }
        for node in ast.walk(scope):
            if not (
                isinstance(node, ast.Name)
                and isinstance(node.ctx, ast.Load)
                and uses.get(node.id) is not None
            ):
                continue
            attr = parents.get(node)
            call = parents.get(attr) if attr is not None else None
            seen = uses[node.id]
            if (
                isinstance(attr, ast.Attribute)
                and attr.attr == "wait"
                and isinstance(call, ast.Call)
                and call.func is attr
                and seen is not None
            ):
                seen.append(node)
            else:
                uses[node.id] = None
        for found in uses.values():
            receivers.update(id(n) for n in found or ())
    return receivers
