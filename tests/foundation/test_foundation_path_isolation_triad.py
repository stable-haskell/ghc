#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: foundation PATH / env-mutation isolation (job-1625 RCA).

Regression: on XFS directory order, ``python3 -m unittest discover -s
tests/foundation`` failed with ``REFUSE: git worktree list failed ([Errno 2]
No such file or directory: 'git')``. Root cause: an earlier test module in
``tests/foundation/`` wiped the process environment (``old = os.environ``
aliasing followed by ``clear()``/``update(old)`` empties the mapping in
place, taking ``PATH`` with it), so every later test in the same process
lost ``git`` from ``PATH``.

Positive (+):
- every ``tests/foundation/test_*.py`` module passes the static
  isolation scan (no import-time env/cwd mutation, no ``os.environ``
  aliasing, every ``clear()``/``update()``/``PATH`` write/``chdir``
  guarded), and an intact ``PATH`` resolves ``git``.
Negative (-):
- a synthetic module carrying the exact pre-fix bug patterns fails the
  scanner, and a ``PATH``-less child process reproduces the job-1625
  refusal (``git`` unresolvable, spawn raises ``FileNotFoundError``).
Regression:
- the repaired modules run in one subprocess that diffs the full
  environment and ``git worktree list`` before/after: ``PATH`` (and
  every other var) survives the previously leaking suites.

The scan is deliberately PATH-scoped (INV-TEST-003: oracles untouched):
single-key non-``PATH`` reads/pops in ``setUp``/``tearDown`` symmetry are
conventional and covered behaviorally by the regression leg.
"""
import ast
import os
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
FOUNDATION = REPO / "tests" / "foundation"

# Suites that run inside the regression subprocess: the repaired modules
# that stay fast and hermetic offline. Deliberately excluded (verified
# failing identically with and without this fix, for environment
# reasons only): the tmux-delivery positive tests in
# lane80/cockpit_annotate (need a live tmux role, ``delivered=True``),
# ``test_injected_run_bypasses_llvm_preflight`` (needs the generated
# ``docs/reports/stackage-914-conformance.json``, absent from a sparse
# checkout), and the GHC/toolchain-gated suites (got_split gate,
# flagship real builds), whose repaired lines the static scan covers.
REGRESSION_SUITES = [
    "tests.foundation.test_pixel_t23142_config_triad.ConfigFactNegativeTest",
    "tests.foundation.test_stackage_toolchain_triad"
    ".LlvmBackendPositiveTest"
    ".test_missing_llvm_tools_empty_when_helpers_present",
    "tests.foundation.test_mb_w148_suite35_tier5_triad"
    ".Tier5NativePlumbingTests.test_companion_rides_native_command",
    "tests.foundation.test_mb_w148_suite35_tier5_triad"
    ".Tier5NativePlumbingTests.test_gap_cell_never_invokes_ghc",
    "tests.foundation.test_milestone_combobox_and_mcp_http_triad"
    ".Lane78bTriad.test_milestone_assign_and_autodelete",
    "tests.foundation.test_job_log_store_triad.QueueLogFullEndpointTest",
    "tests.foundation.test_remote_queue_log_and_buildqueue_dispatch_triad"
    ".QueueLogEndpointTest",
]


def _is_os_environ(node):
    return (isinstance(node, ast.Attribute) and node.attr == "environ"
            and isinstance(node.value, ast.Name)
            and node.value.id == "os")


def _is_patch_dict(node):
    """``with mock.patch.dict(...)`` / ``with patch.dict(...)``."""
    if not (isinstance(node, ast.Call)
            and isinstance(node.func, ast.Attribute)
            and node.func.attr == "dict"):
        return False
    val = node.func.value
    if isinstance(val, ast.Attribute) and val.attr == "patch":
        return True
    return isinstance(val, ast.Name) and val.id == "patch"


def _const_str(node):
    if isinstance(node, ast.Constant) and isinstance(node.value, str):
        return node.value
    return None


class _IsolationVisitor(ast.NodeVisitor):
    """Collect unguarded env/cwd mutations.

    Guarded means lexically inside ``try: ... finally:`` or inside
    ``with mock.patch.dict(os.environ, ...)`` (which restores on exit).
    ``os.chdir`` additionally accepts an ``addCleanup`` restore in the
    same function. ``tearDown``/``_restore*``/``_cleanup*`` helpers are
    the symmetric-restore carve-out for unknown-key writes/deletes only;
    ``PATH`` writes and ``clear()``/``update()`` always need a guard.
    """

    def __init__(self, path):
        self._path = str(path)
        self.violations = []
        self._guard_try = 0
        self._guard_patch = 0
        self._func_stack = []
        self._func_cleanup = []
        self._depth = 0

    def _flag(self, node, kind, detail):
        self.violations.append("%s:%d: [%s] %s"
                               % (self._path, node.lineno, kind, detail))

    def _restore_helper(self):
        name = self._func_stack[-1] if self._func_stack else ""
        return name == "tearDown" or name.startswith(("_restore", "_cleanup"))

    def _guarded(self):
        return self._guard_try > 0 or self._guard_patch > 0

    def _import_time(self, node, detail):
        if self._depth == 0:
            self._flag(node, "import-time-mutation", detail)
            return True
        return False

    def _has_addcleanup(self, node):
        for child in ast.walk(node):
            if (isinstance(child, ast.Call)
                    and isinstance(child.func, ast.Attribute)
                    and child.func.attr == "addCleanup"):
                return True
        return False

    def visit_Try(self, node):
        self._visit_guarded(node, len(node.finalbody) > 0)

    def visit_TryStar(self, node):  # Python 3.11+
        self._visit_guarded(node, len(node.finalbody) > 0)

    def _visit_guarded(self, node, guarded):
        if guarded:
            self._guard_try += 1
        for child in ast.iter_child_nodes(node):
            self.visit(child)
        if guarded:
            self._guard_try -= 1

    def visit_With(self, node):
        self._visit_with(node)

    def visit_AsyncWith(self, node):
        self._visit_with(node)

    def _visit_with(self, node):
        patched = any(_is_patch_dict(item.context_expr)
                      for item in node.items)
        if patched:
            self._guard_patch += 1
        for child in ast.iter_child_nodes(node):
            self.visit(child)
        if patched:
            self._guard_patch -= 1

    def visit_FunctionDef(self, node):
        self._visit_function(node)

    def visit_AsyncFunctionDef(self, node):
        self._visit_function(node)

    def visit_Lambda(self, node):
        self._depth += 1
        self.generic_visit(node)
        self._depth -= 1

    def _visit_function(self, node):
        self._func_stack.append(node.name)
        self._func_cleanup.append(self._has_addcleanup(node))
        self._depth += 1
        for child in ast.iter_child_nodes(node):
            self.visit(child)
        self._depth -= 1
        self._func_cleanup.pop()
        self._func_stack.pop()

    def visit_Call(self, node):
        func = node.func
        if (isinstance(func, ast.Attribute)
                and isinstance(func.value, ast.Name)
                and func.value.id == "os"
                and func.attr in ("putenv", "unsetenv", "chdir")):
            if func.attr == "chdir":
                self._check_chdir(node)
            else:
                self._import_time(node, "os.%s() at import time"
                                 % func.attr)
                if not self._guarded():
                    self._flag(node, "unguarded-env-op",
                               "os.%s() without try/finally or patch.dict"
                               % func.attr)
        elif (isinstance(func, ast.Attribute)
                and _is_os_environ(func.value)):
            self._check_environ_call(node, func.attr)
        self.generic_visit(node)

    def _check_environ_call(self, node, attr):
        if attr == "clear":
            self._import_time(node, "os.environ.clear() at import time")
            if not self._guarded():
                self._flag(node, "unguarded-clear",
                           "os.environ.clear() without try/finally or "
                           "patch.dict (wipes PATH for the whole process)")
        elif attr == "update":
            self._import_time(node, "os.environ.update() at import time")
            if not self._guarded():
                self._flag(node, "unguarded-update",
                           "os.environ.update() without try/finally or "
                           "patch.dict")
            else:
                self._check_path_literal(node, "update")
        elif attr == "pop":
            self._import_time(node, "os.environ.pop() at import time")
            if node.args and _const_str(node.args[0]) == "PATH" \
                    and not self._guarded():
                self._flag(node, "unguarded-path-op",
                           'os.environ.pop("PATH") without guard')
        elif attr == "setdefault":
            self._import_time(node, "os.environ.setdefault() at import time")
            if node.args and _const_str(node.args[0]) == "PATH" \
                    and not self._guarded():
                self._flag(node, "unguarded-path-op",
                           'os.environ.setdefault("PATH") without guard')
        elif attr in ("get", "copy", "keys", "values", "items"):
            pass  # read-only: no mutation, no leak
        else:
            self._import_time(node, "os.environ.%s() at import time" % attr)

    def _check_path_literal(self, node, what):
        for arg in node.args:
            if isinstance(arg, ast.Dict):
                for key in arg.keys:
                    if _const_str(key) == "PATH" and not self._guarded():
                        self._flag(node, "unguarded-path-op",
                                   "PATH via %s() without guard" % what)

    def _check_chdir(self, node):
        self._import_time(node, "os.chdir() at import time")
        cleanup = bool(self._func_cleanup and self._func_cleanup[-1])
        if not (self._guarded() or cleanup):
            self._flag(node, "unguarded-chdir",
                       "os.chdir() without try/finally, patch.dict, or "
                       "addCleanup restore")

    def visit_Subscript(self, node):
        if _is_os_environ(node.value) \
                and isinstance(node.ctx, ast.Store):
            self._check_store(node)
        self.generic_visit(node)

    def _key(self, node):
        return _const_str(node.slice)

    def _check_store(self, node):
        key = self._key(node)
        self._import_time(node, "os.environ[...] = ... at import time")
        if key == "PATH" or (key is None and not self._restore_helper()):
            if not self._guarded():
                self._flag(node, "unguarded-path-op",
                           "os.environ[%r] write without guard"
                           % ("PATH" if key == "PATH" else "<dynamic>"))

    def visit_Delete(self, node):
        for target in node.targets:
            if isinstance(target, ast.Subscript) \
                    and _is_os_environ(target.value):
                self._import_time(node, "del os.environ[...] at import time")
                if not (self._guarded() or self._restore_helper()):
                    self._flag(node, "unguarded-delete",
                               "del os.environ[...] without guard")
        self.generic_visit(node)

    def visit_Assign(self, node):
        self._check_alias(node, node.value)
        self.generic_visit(node)

    def visit_AnnAssign(self, node):
        if node.value is not None:
            self._check_alias(node, node.value)
        self.generic_visit(node)

    def visit_NamedExpr(self, node):
        self._check_alias(node, node.value)
        self.generic_visit(node)

    def _check_alias(self, node, value):
        # ``old = os.environ`` aliases the live mapping: a later
        # clear()/update() mutates the "backup" too, so the finally
        # restores nothing and PATH is gone (the job-1625 wipe).
        if isinstance(value, ast.Attribute) and _is_os_environ(value) \
                and not isinstance(getattr(node, "ctx", None), ast.Load):
            self._flag(node, "environ-alias",
                       "bare `= os.environ` aliases the live mapping; "
                       "copy with dict(os.environ)")


def scan_file(path):
    """Return the list of isolation violations for one test module."""
    try:
        tree = ast.parse(Path(path).read_text(encoding="utf-8"),
                         filename=str(path))
    except (SyntaxError, UnicodeDecodeError) as exc:
        return ["%s:0: [unparseable] %s" % (path, exc)]
    visitor = _IsolationVisitor(path)
    visitor.visit(tree)
    return visitor.violations


def scan_foundation():
    """Scan every tests/foundation/test_*.py module; {(file, violation)}."""
    found = []
    files = sorted(FOUNDATION.glob("test_*.py"))
    for path in files:
        for violation in scan_file(path):
            found.append(violation)
    return files, found


class StaticScanPositiveTest(unittest.TestCase):
    """Positive (+): the whole foundation tree is isolation-clean."""

    def test_static_scan_reports_no_violations(self):
        files, violations = scan_foundation()
        # Sanity: the glob must actually cover the foundation suite.
        self.assertGreaterEqual(
            len(files), 1000,
            "expected the full tests/foundation corpus, got %d files"
            % len(files))
        self.assertEqual(
            violations, [],
            "PATH/env isolation violations (job-1625 class):\n"
            + "\n".join(violations[:40]))

    def test_intact_path_resolves_git(self):
        # Positive control for the negative pin below: with the real
        # environment intact, ``git`` resolves and the worktree query the
        # XFS run died on succeeds.
        self.assertIsNotNone(shutil.which("git"),
                             "git must resolve with an intact PATH")
        proc = subprocess.run(["git", "worktree", "list"], cwd=str(REPO),
                              stdout=subprocess.PIPE,
                              stderr=subprocess.PIPE, text=True, timeout=60)
        self.assertEqual(proc.returncode, 0, proc.stderr)


class SyntheticLeakNegativeTest(unittest.TestCase):
    """Negative (-): the pre-fix bug shapes fail the scanner closed."""

    LEAK_MODULE = (
        "import os\n"
        "os.environ[\"PATH\"] = \"/nonexistent\"  # import-time PATH strip\n"
        "\n"
        "def leaky_probe():\n"
        "    old = os.environ  # alias: clear() empties the backup too\n"
        "    try:\n"
        "        os.environ.clear()\n"
        "        return dict(os.environ)\n"
        "    finally:\n"
        "        os.environ.clear()\n"
        "        os.environ.update(old)\n"
        "\n"
        "def leaky_chdir(tmp):\n"
        "    os.chdir(tmp)  # no try/finally, no addCleanup\n"
        "\n"
        "def leaky_clear():\n"
        "    os.environ.clear()  # no guard at all\n"
    )

    def _write_leak_module(self, tmp):
        path = Path(tmp) / "test_synthetic_path_leak.py"
        path.write_text(self.LEAK_MODULE, encoding="utf-8")
        return path

    def test_synthetic_leak_module_fails_scan_closed(self):
        with tempfile.TemporaryDirectory(
                prefix="path-isolation-neg-") as tmp:
            violations = scan_file(self._write_leak_module(tmp))
        kinds = {v.split("[")[1].split("]")[0] for v in violations}
        for expected in ("import-time-mutation", "environ-alias",
                         "unguarded-clear", "unguarded-chdir",
                         "unguarded-path-op"):
            self.assertIn(expected, kinds,
                          "scanner must catch %s, got: %r"
                          % (expected, violations))

    def test_wiped_path_reproduces_job1625_refusal(self):
        # The exact job-1625 symptom: with PATH wiped (as the leaked
        # environment left it), ``git`` no longer resolves and spawning
        # ``git worktree list`` raises FileNotFoundError. The child
        # uses a scrubbed *copy* -- this test never mutates os.environ.
        scrubbed = dict(os.environ)
        scrubbed["PATH"] = ""
        probe = (
            "import shutil, subprocess, sys; "
            "print('which=' + repr(shutil.which('git'))); "
            "sys.exit(subprocess.run("
            "['git', 'worktree', 'list'], capture_output=True).returncode)"
        )
        proc = subprocess.run(
            [sys.executable, "-c", probe], cwd=str(REPO),
            stdout=subprocess.PIPE, stderr=subprocess.PIPE, text=True,
            timeout=120, env=scrubbed)
        self.assertIn("which=None", proc.stdout,
                      "wiped PATH must hide git: %r" % proc.stdout)
        self.assertNotEqual(
            proc.returncode, 0,
            "git worktree list must fail without PATH (job-1625 REFUSE)")


class FixedModulesRegressionTest(unittest.TestCase):
    """Regression: repaired suites leave PATH (and git) intact."""

    def test_fixed_suites_preserve_full_environment_and_git(self):
        driver = (
            "import os, shutil, subprocess, sys, unittest\n"
            "before = dict(os.environ)\n"
            "names = %r\n"
            "suite = unittest.TestSuite()\n"
            "loader = unittest.TestLoader()\n"
            "for name in names:\n"
            "    suite.addTests(loader.loadTestsFromName(name))\n"
            "result = unittest.TextTestRunner(verbosity=0).run(suite)\n"
            "after = dict(os.environ)\n"
            "print('PATH_SAME=' + repr(before.get('PATH') == "
            "after.get('PATH')))\n"
            "print('ENV_SAME=' + repr(before == after))\n"
            "extra = sorted(set(after) - set(before))\n"
            "missing = sorted(set(before) - set(after))\n"
            "print('EXTRA=' + repr(extra))\n"
            "print('MISSING=' + repr(missing))\n"
            "changed = sorted(k for k in before if before[k] != "
            "after.get(k))\n"
            "print('CHANGED=' + repr(changed))\n"
            "git = shutil.which('git')\n"
            "print('GIT=' + repr(git))\n"
            "worktree = subprocess.run(['git', 'worktree', 'list'],\n"
            "    capture_output=True, text=True).returncode\n"
            "print('WORKTREE_RC=' + repr(worktree))\n"
            "sys.exit(0 if result.wasSuccessful() else 3)\n"
        ) % (REGRESSION_SUITES,)
        proc = subprocess.run(
            [sys.executable, "-c", driver], cwd=str(REPO),
            stdout=subprocess.PIPE, stderr=subprocess.PIPE, text=True,
            timeout=600)
        self.assertEqual(
            proc.returncode, 0,
            "fixed suites must pass hermetically:\n%s\n%s"
            % (proc.stdout[-3000:], proc.stderr[-3000:]))
        for pin, meaning in (
                ("PATH_SAME=True", "PATH must survive the fixed suites"),
                ("ENV_SAME=True",
                 "no env var may leak or vanish (full mapping compare)"),
                ("WORKTREE_RC=0",
                 "git worktree list must keep working (job-1625 pin)")):
            self.assertIn(pin, proc.stdout,
                          "%s:\n%s" % (meaning, proc.stdout[-3000:]))


if __name__ == "__main__":
    unittest.main()
