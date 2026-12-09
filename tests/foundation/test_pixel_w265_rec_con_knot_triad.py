#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for w265 recursive-let constructor knots.

Pixel shards on 16400df9c refuse ``GHC.Internal.List.repeat`` users and
``Signal.$czerO#0`` stream knots with ``recursive let-bound constructors``.
Root cause: a knot localized from a top-level recursive group keeps
module-bearing internal-top binder idents (``isLocal()`` false). The
mixed-knot sibling scan dropped every global-shaped reference (no cycle
edges, no admission), value/callee vetting refused scoped binders as
unknown program bindings, and Codegen free-variable capture plus
app/argument dispatch routed them to the global path. Fix: scope
membership by identity key everywhere on the knot path (Admission
sibling scan, valueVar, app; Codegen app, argVal, freeExpr union), and
resolve a knot constructor descriptor through its owning program
document when the current document lacks it. Per-member vetting is
unchanged, so FFI-tainted knots still refuse fail-closed.

* regression: pinned pre-fix sources carry the locality filters; the
  Wave8 w8s fixture is the exact global-shaped stream-knot reproducer.
* positive (+): Wave8 w8l pure repeat knot and w8s stream knot admit
  with no user-FFI flag, link, and chase the real cycle under
  ``-Xverify:all`` to exact values.
* negative (-): w8t label-tainted cyclic knot and w8ln acyclic mixed
  group still refuse fail-closed, never a ClassCastException.
"""
from __future__ import annotations

import os
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "tests" / "foundation"))
from _jvm_test_cache import cached_javac  # noqa: E402

COMPILER = ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"
WAVE8 = ROOT / "jvm" / "compiler" / "test" / "ghcjvm" / "compiler" / "Wave8ContinuationCheck.java"
BUILD = ROOT / ".build" / "jvm"
BC = ROOT / ".build" / "deps" / "bcprov-jdk18on-1.83.jar"
PINNED = "16400df9c9e1caa99d4bf0025e3cc43b7dc93aa8"
TIMEOUT = 900


def _bin(name: str) -> str | None:
    home = os.environ.get("JAVA_HOME", "")
    cand = Path(home) / "bin" / name if home else None
    if cand and cand.is_file() and os.access(str(cand), os.X_OK):
        return str(cand)
    return shutil.which(name)


def _built() -> bool:
    return all((BUILD / m).is_dir() for m in ("compiler", "rts", "validator"))


def _deps() -> list[Path]:
    parts = [BUILD / m for m in ("compiler", "rts", "validator")]
    return parts + ([BC] if BC.is_file() else [])


def _classes() -> Path:
    return cached_javac(
        [COMPILER / "Admission.java", COMPILER / "Codegen.java", WAVE8],
        classpath=_deps(), extra_flags=("-nowarn",), timeout_s=TIMEOUT,
    )


def _cp(fresh: Path) -> str:
    return os.pathsep.join(str(p) for p in [fresh] + _deps())


class W265RegressionTests(unittest.TestCase):
    def test_pinned_sources_carry_locality_filters(self) -> None:
        adm = subprocess.run(
            ["git", "-C", str(ROOT), "show", f"{PINNED}:jvm/compiler/src/ghcjvm/compiler/Admission.java"],
            capture_output=True, text=True, timeout=120).stdout
        self.assertIn("va.id().isLocal() && !bound.contains(va.id().key())", adm)
        self.assertNotIn("env.containsKey(id.key())", adm)

    def test_fix_shape_and_fixture_pinned(self) -> None:
        adm = (COMPILER / "Admission.java").read_text()
        self.assertIn("owner.constructors().get(cr.con().key())", adm)
        self.assertIn("if (id.isLocal() || env.containsKey(id.key()))", adm)
        cg = (COMPILER / "Codegen.java").read_text()
        self.assertIn("scopedRefs(e, m, new HashSet<>(), innerJoins, out)", cg)
        w8 = WAVE8.read_text()
        self.assertIn("globalShapedStreamKnot", w8)
        self.assertIn('iid(module, "$czerO", 0)', w8)
        self.assertIn("labelTaintedKnotRefused", w8)


class W265ExecutionTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if not _built() or _bin("java") is None or _bin("javac") is None:
            raise unittest.SkipTest("no built modules/JDK here")
        cls.fresh = _classes()

    def test_wave8_knot_checks_pass_verify_all(self) -> None:
        proc = subprocess.run(
            [_bin("java"), "--enable-native-access=ALL-UNNAMED", "-Xmx2g",
             "-Xverify:all", "-cp", _cp(self.fresh),
             "ghcjvm.compiler.Wave8ContinuationCheck"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=TIMEOUT)
        out = proc.stdout + proc.stderr
        self.assertEqual(proc.returncode, 0, out[-4000:])
        for line in (
            "ok w8l: pure repeat knot admits without user FFI",
            "ok w8l: repeat knot chases the cycle exactly",
            "ok w8s: global-shaped stream knot admits without user FFI",
            "ok w8s: stream knot chases the cycle exactly",
            "ok w8ln: mixed rec group still refuses by default",
            "ok w8t: label-tainted cyclic knot refuses",
            "WAVE8-CONTINUATION-CHECK: PASS",
        ):
            self.assertIn(line, out)
        self.assertNotIn("FAIL ", out)


if __name__ == "__main__":
    unittest.main()
