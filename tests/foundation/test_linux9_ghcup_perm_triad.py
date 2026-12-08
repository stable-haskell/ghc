#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad: `find_ghc`/`.ghcup` probes fail closed on PermissionError.

Live failure (job-1646, ``x86_64-linux-9``): running ``unittest`` as non-root
user ``angerman``, ``/root/.ghcup`` is ``chmod 700`` owned by root, so the
module-import-time ``find_ghc()`` calling ``cand.is_file()`` (e.g. in
``test_unified_w218_codegen_sim_foldl_triad.py``) raised an uncaught
``PermissionError: [Errno 13] Permission denied`` and aborted the whole suite
during collection.

``pathlib`` only swallows ``ENOENT``/``ENOTDIR``/``EBADF``/``ELOOP``; ``EACCES``
propagates out of ``is_file()``/``exists()``/``is_dir()``. Every resolver that
stats a ``.ghcup``/``Path.home()`` candidate must therefore wrap the probe in
``try: ... except OSError`` and fail closed to the next candidate.

Triad mapping:

* regression: the pre-fix probe idiom raises ``PermissionError`` under a
  denied stat (failing-first proof), while the real
  ``test_unified_w218_codegen_sim_foldl_triad.find_ghc`` fails closed under
  the same denial; a real ``chmod 0o000`` directory reproduces the live
  ``EACCES`` and the resolver still returns a fallback.
* positive: with a fake ``$HOME`` carrying a ``.ghcup/bin/ghc-9.8.4`` file the
  real resolver still finds it (passing logic unaltered), and with an empty
  home it falls back to the ``"ghc"`` PATH probe.
* negative: total stat denial (every probe raises) still fails closed, and a
  repo-wide AST scan refuses any unguarded ``is_file()``/``exists()``/
  ``is_dir()`` probe on a ghcup/home candidate in ``tests/foundation/``.
"""

from __future__ import annotations

import ast
import importlib.util
import os
import re
import shutil
import tempfile
import unittest
from pathlib import Path
from unittest import mock

FOUNDATION = Path(__file__).resolve().parent

# Owned by another in-flight lane; never touched or scanned here.
EXCLUDED = frozenset(
    {
        "test_project_dashboard.py",
        "test_mb_w213_wasmgc_runner_foldl_triad.py",
    }
)

# Receiver spellings that denote a GHC-candidate probe (word match for the
# short names so repo-owned temporaries such as ``_probe_binary`` stay out).
_RECEIVER_RE = re.compile(r"\b(cand|probe|pinned)\b|ghcup|home|store", re.IGNORECASE)
_STAT_ATTRS = frozenset({"is_file", "exists", "is_dir"})
# ``os.path.isfile``/``os.path.exists`` swallow ``OSError`` by contract
# (attr spelled ``isfile``/``exists`` on ``os.path``) and need no guard.


def _load_w218():
    """Load the job-1646 crash site without relying on package imports."""
    location = FOUNDATION / "test_unified_w218_codegen_sim_foldl_triad.py"
    spec = importlib.util.spec_from_file_location("w218_ghcup_probe_target", location)
    assert spec is not None and spec.loader is not None
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


W218 = _load_w218()


def _probe_idiom_before_fix(cands):
    """Exact pre-fix resolver shape (job-1646): unguarded ``is_file()`` probe.

    Kept unguarded on purpose as the failing-first fixture: under an ``EACCES``
    stat denial it raises ``PermissionError`` instead of failing closed. It
    takes candidates as parameters and names no toolchain home path itself,
    so the repo-wide scan below (which governs resolver functions that name
    candidate home paths) does not mistake this deliberate fixture for a probe.
    """
    for cand in cands:
        if cand.is_file():
            return str(cand)
    return "ghc"


def _handles_oserror(handler: ast.ExceptHandler) -> bool:
    if handler.type is None:
        return True
    node = handler.type
    if isinstance(node, ast.Name):
        names = {node.id}
    elif isinstance(node, ast.Tuple):
        names = {e.id for e in node.elts if isinstance(e, ast.Name)}
    else:
        return False
    return bool(names & {"OSError", "Exception", "BaseException", "PermissionError"})


def _unguarded_ghcup_probes(path: Path) -> list[str]:
    """Unguarded candidate stat probes inside ``.ghcup``-marked resolvers.

    A probe is a ``*.is_file()``/``*.exists()``/``*.is_dir()`` call whose
    receiver names a GHC candidate (``cand``/``probe``/``pinned``/``ghcup``/
    ``home``/``store``) lexically inside a function whose own source mentions
    ``.ghcup``. Each such probe must sit under a ``try`` handling ``OSError``.
    """
    src = path.read_text(encoding="utf-8")
    if ".ghcup" not in src:
        return []
    tree = ast.parse(src)
    covered: set[int] = set()
    for node in ast.walk(tree):
        if isinstance(node, ast.Try) and any(
            _handles_oserror(h) for h in node.handlers
        ):
            for inner in ast.walk(node):
                if isinstance(inner, ast.Call):
                    covered.add(id(inner))
    marked: set[int] = set()
    for func in (
        n
        for n in ast.walk(tree)
        if isinstance(n, (ast.FunctionDef, ast.AsyncFunctionDef))
    ):
        segment = ast.get_source_segment(src, func) or ""
        if ".ghcup" in segment:
            for inner in ast.walk(func):
                if isinstance(inner, ast.Call):
                    marked.add(id(inner))
    offenders: list[str] = []
    for node in ast.walk(tree):
        if not (
            isinstance(node, ast.Call)
            and isinstance(node.func, ast.Attribute)
            and node.func.attr in _STAT_ATTRS
        ):
            continue
        receiver = ast.get_source_segment(src, node.func.value) or ""
        if not _RECEIVER_RE.search(receiver.replace("\n", " ")):
            continue
        if id(node) in marked and id(node) not in covered:
            offenders.append(
                "%s:%d: unguarded .%s() on %r"
                % (path.name, node.lineno, node.func.attr, receiver.strip()[:60])
            )
    return offenders


def _denied_stat(real_stat):
    """Deny every ``.ghcup`` stat with ``EACCES``; pass everything else through."""

    def _stat(path, *args, **kwargs):
        if ".ghcup" in os.fspath(path):
            raise PermissionError(13, "Permission denied", os.fspath(path))
        return real_stat(path, *args, **kwargs)

    return _stat


class GhcupPermTriad(unittest.TestCase):
    # -- regression: exact failing-first shape ---------------------------

    def test_regression_old_probe_idiom_raises_perm_denied(self):
        """The pre-fix ``if cand.is_file():`` idiom raises under EACCES."""
        denied = PermissionError(13, "Permission denied", "/root/.ghcup/bin/ghc-9.8.4")
        with mock.patch.object(Path, "is_file", side_effect=denied):
            with self.assertRaises(PermissionError):
                _probe_idiom_before_fix([Path("/root/.ghcup/bin/ghc-9.8.4")])

    def test_regression_real_find_ghc_fails_closed_under_perm_denied(self):
        """The fixed job-1646 crash site survives the same EACCES denial."""
        denied = PermissionError(13, "Permission denied", "/root/.ghcup/bin/ghc-9.8.4")
        with mock.patch.object(Path, "is_file", side_effect=denied):
            got = W218.find_ghc("9.8.4")
        self.assertIsInstance(got, str)
        self.assertTrue(got)

    def test_regression_unreadable_dir_fails_closed(self):
        """A real ``chmod 0o000`` dir raises EACCES; the resolver still returns."""
        if os.name != "posix":
            raise unittest.SkipTest("POSIX permission bits required")
        if hasattr(os, "geteuid") and os.geteuid() == 0:
            raise unittest.SkipTest("root bypasses permission bits")
        home = Path(tempfile.mkdtemp(prefix="w226-ghcup-perm-"))
        locked = home / ".ghcup"
        locked.mkdir()
        locked.chmod(0o000)
        try:
            with self.assertRaises(PermissionError):
                (locked / "bin" / "ghc-9.8.4").is_file()
            with mock.patch.dict(os.environ, {"HOME": str(home)}):
                got = W218.find_ghc("9.8.4")
            self.assertIsInstance(got, str)
            self.assertTrue(got)
        finally:
            locked.chmod(0o700)
            shutil.rmtree(home, ignore_errors=True)

    # -- positive: valid boundary inputs, behavior preserved --------------

    def test_positive_finds_ghcup_layout_binary(self):
        """A present ``$HOME/.ghcup/bin/ghc-9.8.4`` file is still selected."""
        home = Path(tempfile.mkdtemp(prefix="w226-ghcup-home-"))
        self.addCleanup(shutil.rmtree, home, True)
        target = home / ".ghcup" / "bin" / "ghc-9.8.4"
        target.parent.mkdir(parents=True)
        target.write_text("#!/bin/sh\nexit 0\n", encoding="utf-8")
        with mock.patch.dict(os.environ, {"HOME": str(home)}):
            self.assertEqual(W218.find_ghc("9.8.4"), str(target))

    def test_positive_empty_home_falls_back_to_path_probe(self):
        """No ghcup entry and no PATH ghc still returns the ``ghc`` fallback."""
        home = Path(tempfile.mkdtemp(prefix="w226-ghcup-empty-"))
        self.addCleanup(shutil.rmtree, home, True)
        with mock.patch.dict(os.environ, {"HOME": str(home), "PATH": ""}):
            self.assertEqual(W218.find_ghc("9.8.4"), "ghc")

    # -- negative: refusal and fail-closed behavior ----------------------

    def test_negative_total_stat_denial_fails_closed(self):
        """Every probe raising still yields a usable fallback, never raises."""
        denied = PermissionError(13, "Permission denied")
        with (
            mock.patch.object(Path, "is_file", side_effect=denied),
            mock.patch.object(Path, "exists", side_effect=denied),
            mock.patch.object(Path, "is_dir", side_effect=denied),
        ):
            got = W218.find_ghc("9.8.4")
        self.assertIsInstance(got, str)
        self.assertTrue(got)

    def test_negative_denied_ghcup_stat_layer_fails_closed(self):
        """``EACCES`` from the stat layer on ``.ghcup`` paths fails closed."""
        with mock.patch("os.stat", side_effect=_denied_stat(os.stat)):
            got = W218.find_ghc("9.8.4")
        self.assertIsInstance(got, str)
        self.assertTrue(got)

    def test_negative_no_unguarded_ghcup_stat_probes_repo_wide(self):
        """No ``tests/foundation`` file may reintroduce an unguarded probe."""
        offenders: list[str] = []
        for path in sorted(FOUNDATION.glob("test_*.py")):
            if path.name in EXCLUDED:
                continue
            offenders.extend(_unguarded_ghcup_probes(path))
        self.assertEqual(offenders, [])


if __name__ == "__main__":
    unittest.main()
