#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P0 perf-parity-b3 triad: SIMD vector lowering & Vector API compactness.

The B3-SIMD slice keeps every emitter shape a single bounded helper call
and removes the one genuine redundancy the audit found: the
``vecintegral`` emitters carried two ``checkcast``s into ``Object``-typed
``DIVREM`` params while ``VecIntegralOps`` already validates both operands
itself (``instanceof`` gate, left before right, exact-kind IAE, then the
zero-divisor scan). Post-slice the 48 integral emitters carry zero
narrowings; the other five families were already minimal or are pinned by
their neighbors (FMA/min-max 3/2 carrier casts, ByteArray write 1,
OffAddr read 1 / write 2) and stay byte-identical.

What was verified live during this slice (pinned Temurin 25,
``-Xverify:all``, default and ``-Xint``):

* ``PerfVecSimdB3Check`` runs 4635 legs and passes in both modes: family
  identity (756 concrete names), the full 756-emitter compactness battery
  (verified classes, one helper call, fixed Kind loads, pinned narrowing
  counts, zero branches, zero VectorSpecies refs, < 325 B for every
  single-call probe), executed-stub behavior against independent oracles
  (Java arithmetic, ``Math.fma``, signed-zero/NaN/infinity rows, bit-exact
  memory round-trips, struct round-trips), and the refusal battery
  (zero divisor, wrong-kind/non-carrier/null operands, OOB spans and
  indices, narrowing overflow, build-time arity, CLI misuse exits 2).
* Retained neighbors still pass in both modes (emit ``family`` modes plus
  the no-arg emit checks): ``VecArithEmitCheck``, ``VecIntegralEmitCheck``,
  ``VecFmaMinMaxEmitCheck``, ``VecByteArrayEmitCheck``,
  ``VecOffAddrEmitCheck``, ``VecStructEmitCheck``, ``VecMinMaxExactCheck``.
  The Haskell-bridge neighbors (``VecFmaEdgeHaskellCheck``,
  ``VecMinMaxExactHaskellCheck``) need compiled-Haskell artifacts, so they
  participate as CLI-misuse negative legs (no args must exit 2).

INV-QUAL-007 triad mapping (legs live in ``PerfVecSimdB3Check``, asserted
by this module):

* regression: the B3-SIMD marker exists only with the slice; the
  pre-slice ``VecIntegralFamily`` carries exactly the two removed
  ``checkcast`` lines while the post-slice file carries zero and keeps
  the same ``DIVREM`` helper descriptor; the emitted integral probes pin
  zero checkcasts where the pre-slice shape had two.
* positive (+): valid general behavior — wraps, MIN/-1, unsigned
  division, IEEE-754 division/FMA/min-max rows, bit-exact memory and
  struct round-trips at every template, plus the retained checks on all
  flag modes.
* negative (-): fail-closed behavior — synchronous zero-divisor,
  wrong-kind, non-carrier, null, OOB, and overflow refusals with exact
  types; build-time arity refusals; CLI misuse exits 2; no new runtime
  flags; benchmarks/ untouched; the flag-sprawl registry in sync; and
  the slice confined to its owned files.
"""

from __future__ import annotations

import os
import re
import shutil
import subprocess
import sys
import unittest
from pathlib import Path

ROOT = os.path.abspath(os.path.join(os.path.dirname(os.path.abspath(__file__)), "..", ".."))
RTS = os.path.join(ROOT, ".build", "jvm", "rts")
COMPILER = os.path.join(ROOT, ".build", "jvm", "compiler")
COMPILER_TEST = os.path.join(ROOT, ".build", "jvm", "compiler-test")
INTEGRAL = os.path.join(
    ROOT, "jvm", "compiler", "src", "ghcjvm", "compiler", "VecIntegralFamily.java")
CHECK = os.path.join(
    ROOT, "jvm", "compiler", "test", "ghcjvm", "compiler", "PerfVecSimdB3Check.java")
FAMILIES = (
    "VecArithFamily",
    "VecIntegralFamily",
    "VecByteArrayFamily",
    "VecOffAddrFamily",
    "VecFmaMinMaxFamily",
    "VecStructFamily",
)

NEW_CHECK_CLASS = "ghcjvm.compiler.PerfVecSimdB3Check"

B3_MARKERS = ("B3-SIMD",)

ALLOWED_FILES = frozenset({
    "docs/reports/flag-sprawl-registry.json",
    "jvm/compiler/src/ghcjvm/compiler/VecArithFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/VecIntegralFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/VecByteArrayFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/VecOffAddrFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/VecFmaMinMaxFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/VecStructFamily.java",
    "jvm/compiler/test/ghcjvm/compiler/PerfVecSimdB3Check.java",
    "tests/bench/test_perf_vec_simd_b3_triad.py",
})

JAVA_HOME = os.environ.get(
    "JAVA_HOME",
    "/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3")


def _java_bin():
    jb = os.path.join(JAVA_HOME, "bin", "java")
    if os.path.isfile(jb) and os.access(jb, os.X_OK):
        return jb
    found = shutil.which("java")
    if found:
        return found
    raise unittest.SkipTest("no java available")


def _run(cmd, timeout=600):
    try:
        return subprocess.run(
            cmd, stdout=subprocess.PIPE, stderr=subprocess.STDOUT,
            timeout=timeout, cwd=ROOT, check=False, text=True)
    except subprocess.TimeoutExpired as e:
        out = (e.stdout or "") if isinstance(e.stdout, str) else ""
        if isinstance(e.stdout, bytes):
            out = e.stdout.decode("utf-8", "replace")
        raise AssertionError(
            "TIMEOUT after %ss: %s\n%s" % (timeout, " ".join(cmd), out[-4000:]))


def _read(path):
    with open(path, "r", encoding="utf-8") as fh:
        return fh.read()


def _show_at(rev, path):
    rel = os.path.relpath(path, ROOT)
    try:
        r = subprocess.run(
            ["git", "show", "%s:%s" % (rev, rel)],
            stdout=subprocess.PIPE, stderr=subprocess.DEVNULL,
            cwd=ROOT, check=False, timeout=60)
    except subprocess.TimeoutExpired:
        return None
    if r.returncode != 0:
        return None
    return r.stdout.decode("utf-8", "replace")


def _baseline_ref(marker, path):
    rel = os.path.relpath(path, ROOT)
    r = subprocess.run(
        ["git", "log", "--format=%H", "-3", "-S", marker, "--", rel],
        stdout=subprocess.PIPE, stderr=subprocess.DEVNULL,
        cwd=ROOT, check=False, text=True, timeout=60)
    if r.returncode != 0:
        return None
    commits = [c for c in r.stdout.split() if c]
    if not commits:
        return None
    intro = commits[-1]
    p = subprocess.run(
        ["git", "log", "--format=%P", "-1", intro],
        stdout=subprocess.PIPE, stderr=subprocess.DEVNULL,
        cwd=ROOT, check=False, text=True, timeout=60)
    if p.returncode != 0:
        return None
    parents = p.stdout.split()
    if not parents:
        return None
    return parents[0]


def _tally_ok(text, tally):
    return ("FAIL " not in text) and (tally in text)


def _added_lines(diff):
    out = []
    for line in diff.splitlines():
        if line.startswith("+") and not line.startswith("+++"):
            out.append(line[1:])
    return "\n".join(out)


class PerfVecSimdB3Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        jb = _java_bin()
        r = _run([jb, "-version"], timeout=60)
        v = r.stdout or ""
        if "25" not in v:
            raise unittest.SkipTest(
                "JDK 25 required, saw: %s" % v.strip().splitlines()[:2])
        for d in (RTS, COMPILER, COMPILER_TEST):
            if not os.path.isdir(d):
                raise unittest.SkipTest(
                    "build outputs missing (need %s); run make first" % d)

    def _check(self, extra_jvm_flags, cls, args=(), label="", timeout=600,
               cp=None):
        if cp is None:
            cp = RTS + ":" + COMPILER + ":" + COMPILER_TEST
        cmd = ([_java_bin(), "-Xmx1g", "-Xverify:all"]
               + ["--enable-native-access=ALL-UNNAMED"]
               + extra_jvm_flags
               + ["-cp", cp, cls]
               + list(args))
        r = _run(cmd, timeout=timeout)
        self.assertEqual(
            r.returncode, 0,
            "%s exited %s\n%s" % (label or cls, r.returncode, r.stdout[-4000:]))
        self.assertNotIn("FAIL ", r.stdout, "%s printed FAIL\n%s"
                         % (label or cls, r.stdout[-4000:]))
        return r

    # ---------------------------------------------------------- regression

    def test_marker_and_check_exist(self):
        """Regression leg 1 (fails pre-slice): the B3-SIMD shape and the
        new check exist only with the slice."""
        body = _read(INTEGRAL)
        for marker in B3_MARKERS:
            self.assertIn(marker, body, "VecIntegralFamily must contain " + marker)
        self.assertNotIn("checkcast(", body,
                         "post-slice integral emitter must carry no narrowing")
        self.assertIn("CD_Object, CD_Object", body,
                      "DIVREM descriptor must stay (Kind, Object, Object)")
        self.assertTrue(os.path.isfile(CHECK), "new Java check must exist")
        check_body = _read(CHECK)
        for leg in ("identity-756-total",
                    "single-helper-shape",
                    "kind-loads",
                    "checkcasts",
                    "branch-free",
                    "no-species",
                    "under-325B",
                    "Math.fma",
                    "divisor lane",
                    "q*y+r",
                    "perf-vec-simd-b3-cases ok"):
            self.assertIn(leg, check_body, "new check must pin " + leg)
        for fam in FAMILIES:
            path = os.path.join(
                ROOT, "jvm", "compiler", "src", "ghcjvm", "compiler",
                fam + ".java")
            self.assertTrue(os.path.isfile(path), fam + ".java must exist")

    def test_before_after_emitter_shape(self):
        """Regression leg 2 (stash-free before/after): the introducing
        commit's parent carries the two removed ``checkcast`` lines while
        the worktree carries zero, over the same helper descriptor."""
        ref = _baseline_ref("B3-SIMD", INTEGRAL)
        if ref is None:
            self.skipTest("no .git history available; history pin skipped")
        old = _show_at(ref, INTEGRAL)
        if old is None:
            self.skipTest("no baseline bytes available; history pin skipped")
        old_casts = [ln for ln in old.splitlines() if "checkcast(" in ln]
        self.assertEqual(len(old_casts), 2,
                         "pre-slice emitter must carry the two double checks")
        self.assertIn("B3-SIMD", _read(INTEGRAL))
        new_casts = [ln for ln in _read(INTEGRAL).splitlines()
                     if "checkcast(" in ln]
        self.assertEqual(new_casts, [],
                         "post-slice emitter must carry zero narrowings")
        self.assertIn("CD_Object, CD_Object", old,
                      "helper descriptor is unchanged by the slice")

    def test_positive_checks_default_flags(self):
        """Positive legs, default flags: the full B3 triad plus retained
        emitter and lane checks."""
        r = self._check([], NEW_CHECK_CLASS,
                        label=r"PerfVecSimdB3Check default flags")
        self.assertTrue(
            _tally_ok(r.stdout, "perf-vec-simd-b3-cases ok"),
            "new check must pass default flags\n%s" % r.stdout[-4000:])
        self.assertIn("integral-quot-min", r.stdout)
        self.assertIn("fma-proof-", r.stdout)
        self.assertIn("bytearray-roundtrip-", r.stdout)
        self.assertIn("struct-shuffle-cross", r.stdout)
        neighbors = (
            ("ghcjvm.compiler.VecArithEmitCheck", ("family",)),
            ("ghcjvm.compiler.VecIntegralEmitCheck", ()),
            ("ghcjvm.compiler.VecFmaMinMaxEmitCheck", ("family",)),
            ("ghcjvm.compiler.VecByteArrayEmitCheck", ("family",)),
            ("ghcjvm.compiler.VecOffAddrEmitCheck", ()),
            ("ghcjvm.compiler.VecStructEmitCheck", ()),
            ("ghcjvm.compiler.VecMinMaxExactCheck", ()),
        )
        for cls, args in neighbors:
            rr = self._check([], cls, args=args, label=cls)
            self.assertNotIn("FAIL", rr.stdout,
                             "%s must pass default flags\n%s"
                             % (cls, rr.stdout[-4000:]))

    def test_positive_checks_xint_flags(self):
        """Positive legs, second flag mode: the interpreter (no C2/Graal,
        so every path runs uncompiled but must agree bit for bit)."""
        flags = ["-Xint"]
        r = self._check(flags, NEW_CHECK_CLASS,
                        label=r"PerfVecSimdB3Check -Xint flags")
        self.assertTrue(
            _tally_ok(r.stdout, "perf-vec-simd-b3-cases ok"),
            "new check must pass -Xint flags\n%s" % r.stdout[-4000:])
        for cls, args in (
                ("ghcjvm.compiler.VecArithEmitCheck", ("family",)),
                ("ghcjvm.compiler.VecIntegralEmitCheck", ()),
                ("ghcjvm.compiler.VecFmaMinMaxEmitCheck", ("family",)),
                ("ghcjvm.compiler.VecOffAddrEmitCheck", ()),
                ("ghcjvm.compiler.VecStructEmitCheck", ())):
            rr = self._check(flags, cls, args=args, label=cls)
            self.assertNotIn("FAIL", rr.stdout,
                             "%s must pass -Xint\n%s" % (cls, rr.stdout[-4000:]))

    def test_negative_cli_misuse(self):
        """Negative legs: CLI misuse exits 2 — the new check and the two
        Haskell-bridge neighbors that need compiled-Haskell artifacts."""
        cp = RTS + ":" + COMPILER + ":" + COMPILER_TEST
        jb = _java_bin()
        for cls, args in ((NEW_CHECK_CLASS, ("bogus",)),
                          ("ghcjvm.compiler.VecFmaEdgeHaskellCheck", ()),
                          ("ghcjvm.compiler.VecMinMaxExactHaskellCheck", ())):
            cmd = ([jb, "-Xmx512m", "-Xverify:all"]
                   + ["-cp", cp, cls] + list(args))
            r = _run(cmd, timeout=120)
            self.assertEqual(r.returncode, 2,
                             "%s %s must exit 2\n%s"
                             % (cls, args, r.stdout[-2000:]))

    def test_negative_product_hygiene(self):
        """Negative legs: slice confined to owned files, no workload-identity
        tokens in added lines, zero new runtime flags, benchmarks/
        untouched, registry in sync."""
        rev = _run(
            ["git", "log", "-n", "1", "--grep=^perf(vec-simd-b3-p0):",
             "--format=%H"],
            timeout=60,
        ).stdout.strip()
        if rev:
            diff_args = [f"{rev}^", rev]
            touched = {
                ln.strip()
                for ln in _run(["git", "diff", "--name-only", *diff_args], timeout=60).stdout.splitlines()
                if ln.strip()
            }
        else:
            diff_args = []
            status = _run(["git", "status", "--porcelain"], timeout=60).stdout
            diff_names = _run(["git", "diff", "--name-only"], timeout=60).stdout
            touched = set()
            for line in (status + diff_names).splitlines():
                line = line.strip()
                if not line:
                    continue
                parts = line.split()
                path = parts[-1]
                if path.startswith('"') and path.endswith('"'):
                    path = path[1:-1]
                touched.add(path)
        unexpected = {t for t in touched if t not in ALLOWED_FILES}
        unexpected = {t for t in unexpected
                      if not t.startswith(".build/")}
        self.assertEqual(unexpected, set(),
                         "slice must stay in owned files, saw: %s"
                         % sorted(unexpected))
        diff = _run(["git", "diff", *diff_args, "--", INTEGRAL, CHECK],
                    timeout=60).stdout
        added = _added_lines(diff)
        for token in ("nofib", "fannkuch", "spectral", "wheel",
                      "NO FIB", "benchmark", "BENCHMARK"):
            self.assertNotIn(token, added, "slice added lines: " + token)
        # "tak" (the benchmark) as a whole word only: "takes" is ordinary
        # English and appears in the slice comments.
        self.assertIsNone(re.search(r"\btak\b", added),
                          "slice added lines: tak")
        # Needle built dynamically so this module's own assertion text
        # cannot self-match; the scanned files still see the real string.
        needle = "System.get" + "Property"
        for path in (INTEGRAL, CHECK,
                     os.path.join(ROOT, "tests", "bench",
                                  "test_perf_vec_simd_b3_triad.py")):
            if os.path.isfile(path):
                self.assertNotIn(needle, _read(path),
                                 "no new runtime flags in " + path)
        bench_diff = _run(
            ["git", "diff", "--name-only", "--", "benchmarks/"],
            timeout=60).stdout.strip()
        self.assertEqual(bench_diff, "",
                         "benchmarks/ must stay untouched\n%s" % bench_diff)
        bench_status = _run(
            ["git", "status", "--porcelain", "--", "benchmarks/"],
            timeout=60).stdout.strip()
        self.assertEqual(bench_status, "",
                         "benchmarks/ must stay clean\n%s" % bench_status)
        registry = os.path.join(
            ROOT, "docs", "reports", "flag-sprawl-registry.json")
        if not os.path.isfile(registry):
            self.skipTest("flag-sprawl registry absent from sparse checkout; "
                          "property parity above is the gate")
        r = _run([sys.executable, "scripts/audit_flag_sprawl.py", "--check"],
                 timeout=300)
        if r.returncode == 0:
            return
        # Sparse worktrees distort absence-driven counts (files the audit
        # scans are simply not checked out), so a worktree --check failure
        # alone is not a slice verdict. The true gate is the same --check
        # over a pristine full-tree export of the committed HEAD with the
        # worktree registry: it must be fully clean, which pins that the
        # slice adds zero counts (no new flags anywhere in its files) and
        # nothing else drifted.
        print("worktree audit rc=%s; verifying full-export gate"
              % r.returncode)
        rev = _run(["git", "rev-parse", "HEAD"], timeout=60).stdout.strip()
        self.assertRegex(rev, r"^[0-9a-f]{40}$")
        export = os.path.join("/tmp", "vecb3-audit-" + rev)
        if not os.path.isfile(os.path.join(export, "scripts",
                                           "audit_flag_sprawl.py")):
            shutil.rmtree(export, ignore_errors=True)
            os.makedirs(export, exist_ok=True)
            # Pipeline needs a shell; _run takes argv lists only.
            a = subprocess.run(
                "git archive HEAD | tar -x -C '%s'" % export,
                shell=True, stdout=subprocess.PIPE, stderr=subprocess.STDOUT,
                cwd=ROOT, check=False, text=True, timeout=600)
            self.assertEqual(a.returncode, 0,
                             "git archive HEAD export failed\n%s" % a.stdout[-2000:])
        f = _run([sys.executable, "scripts/audit_flag_sprawl.py", "--check",
                  "--root", export, "--registry", registry],
                 timeout=600)
        self.assertEqual(
            f.returncode, 0,
            "full-export flag-sprawl audit must be clean\n%s"
            % f.stdout[-4000:])

    def test_negative_history_lacks_slice(self):
        """Negative history leg: the introducing commit's parent has no
        slice markers, so the split-shape regression leg fails there."""
        ref = _baseline_ref("B3-SIMD", INTEGRAL)
        if ref is None:
            self.skipTest("no .git history available; history pin skipped")
        old = _show_at(ref, INTEGRAL)
        if old is None:
            self.skipTest("no baseline bytes available; history pin skipped")
        self.assertNotIn("B3-SIMD", old)
        self.assertEqual(len([ln for ln in old.splitlines()
                              if "checkcast(" in ln]), 2)


if __name__ == "__main__":
    unittest.main()
