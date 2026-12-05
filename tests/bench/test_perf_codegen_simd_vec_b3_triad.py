#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P0 perf-codegen-b3 triad: SIMD/vector family codegen slimming.

The B3-CODEGEN-SIMD-VEC slice keeps every emitter shape byte-identical
while removing the last per-call/per-build allocations the audit found:

* ``VecByteArrayFamily``/``VecOffAddrFamily`` allocated a fresh
  ``{"index", "read", "write"}`` verb array per shape (30 each at map
  build); both now iterate one shared ``VERBS`` static in identical
  order.
* All six families returned fresh ``Map.of()``/``Set.of()`` views per
  ``handlers()``/``codegenOwned()``/``controlEffects()`` query; all six
  now return shared ``EMPTY_HANDLERS``/``EMPTY_SET`` statics.
* ``VecStructFamily`` built each cold refusal message with a per-call
  string concatenation; the five known verbs now reuse prebuilt
  ``MSG_*`` statics with byte-identical text (unknown verbs keep the
  old concatenation on the cold path only).

What was verified live during this slice (pinned Temurin 25,
``-Xverify:all``, default and ``-Xint``):

* ``PerfCodegenSimdVecB3Check`` runs 123 legs and passes in both modes:
  family identity (756 concrete names), the shared-statics battery
  (``VERBS`` contents, empty-view identity, ``MSG_*`` text,
  ``ALL_KINDS`` length), representative probe pins (one helper call,
  fixed Kind loads, pinned narrowing counts, zero branches, zero
  Vector-API refs, under 325 B), emitted-stub execution against
  independent oracles (integer wraps, ``q*y+r == x``, bit-exact memory
  round-trips, ``Math.fma``, struct broadcast), and the refusal battery
  (build-time arity with byte-identical messages, kind mismatch, CLI
  misuse exits 2).

INV-QUAL-007 triad mapping (legs live in
``PerfCodegenSimdVecB3Check``, asserted by this module):

* regression: the B3-CODEGEN-SIMD-VEC marker exists only with the
  slice; the pre-slice parents carry the two per-shape verb arrays
  while the post-slice files carry shared ``VERBS`` statics; the
  emitted probes pin identical helper descriptors and refusal text.
* positive (+): valid general behavior — wraps, unsigned division
  identity, bit-exact memory round-trips, ``Math.fma`` agreement,
  struct broadcast at every probed template, plus the retained checks.
* negative (-): fail-closed behavior — synchronous build-time arity
  refusals with byte-identical messages, kind-mismatch refusal, CLI
  misuse exits 2; no new runtime flags; benchmarks/ untouched; the
  flag-sprawl registry in sync; and the slice confined to its owned
  files.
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
CHECK = os.path.join(
    ROOT, "jvm", "compiler", "test", "ghcjvm", "compiler", "PerfCodegenSimdVecB3Check.java")
FAMILIES = (
    "VecArithFamily",
    "VecByteArrayFamily",
    "VecFmaMinMaxFamily",
    "VecIntegralFamily",
    "VecOffAddrFamily",
    "VecStructFamily",
)

NEW_CHECK_CLASS = "ghcjvm.compiler.PerfCodegenSimdVecB3Check"

B3_MARKERS = ("B3-CODEGEN-SIMD-VEC",)

ALLOWED_FILES = frozenset({
    "docs/reports/flag-sprawl-registry.json",
    "jvm/compiler/src/ghcjvm/compiler/VecArithFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/VecIntegralFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/VecByteArrayFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/VecOffAddrFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/VecFmaMinMaxFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/VecStructFamily.java",
    "jvm/compiler/test/ghcjvm/compiler/PerfCodegenSimdVecB3Check.java",
    "tests/bench/test_perf_codegen_simd_vec_b3_triad.py",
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


class PerfCodegenSimdVecB3Triad(unittest.TestCase):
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
        """Regression leg 1 (fails pre-slice): the B3-CODEGEN-SIMD-VEC
        shape and the new check exist only with the slice."""
        for fam in FAMILIES:
            body = _read(os.path.join(
                ROOT, "jvm", "compiler", "src", "ghcjvm", "compiler",
                fam + ".java"))
            for marker in B3_MARKERS:
                self.assertIn(marker, body, fam + " must contain " + marker)
            self.assertIn("EMPTY_HANDLERS", body,
                          fam + " must share empty views")
        byte_array = _read(os.path.join(
            ROOT, "jvm", "compiler", "src", "ghcjvm", "compiler",
            "VecByteArrayFamily.java"))
        self.assertIn("VERBS", byte_array, "verb table must be shared")
        self.assertNotIn('new String[] {"index", "read", "write"}', byte_array,
                         "per-shape verb arrays must be gone")
        struct = _read(os.path.join(
            ROOT, "jvm", "compiler", "src", "ghcjvm", "compiler",
            "VecStructFamily.java"))
        for verb in ("BROADCAST", "PACK", "UNPACK", "INSERT", "SHUFFLE"):
            self.assertIn("MSG_" + verb, struct,
                          "struct must prebuild MSG_" + verb)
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
                    "q*y+r",
                    "perf-codegen-simd-vec-b3-cases ok"):
            self.assertIn(leg, check_body, "new check must pin " + leg)
        for fam in FAMILIES:
            path = os.path.join(
                ROOT, "jvm", "compiler", "src", "ghcjvm", "compiler",
                fam + ".java")
            self.assertTrue(os.path.isfile(path), fam + ".java must exist")

    def test_before_after_verb_shape(self):
        """Regression leg 2 (stash-free before/after): the introducing
        commit's parent carries the per-shape verb arrays while the
        worktree carries shared VERBS statics."""
        probe = os.path.join(
            ROOT, "jvm", "compiler", "src", "ghcjvm", "compiler",
            "VecByteArrayFamily.java")
        ref = _baseline_ref("B3-CODEGEN-SIMD-VEC", probe)
        if ref is None:
            self.skipTest("no .git history available; history pin skipped")
        old = _show_at(ref, probe)
        if old is None:
            self.skipTest("no baseline bytes available; history pin skipped")
        old_arrays = [ln for ln in old.splitlines()
                      if 'new String[] {"index", "read", "write"}' in ln]
        self.assertEqual(len(old_arrays), 1,
                         "pre-slice builder must allocate per-shape verb arrays")
        self.assertNotIn("B3-CODEGEN-SIMD-VEC", old)
        self.assertIn("VERBS", _read(probe))

    def test_positive_checks_default_flags(self):
        """Positive legs, default flags: the full B3 triad."""
        r = self._check([], NEW_CHECK_CLASS,
                        label=r"PerfCodegenSimdVecB3Check default flags")
        self.assertTrue(
            _tally_ok(r.stdout, "perf-codegen-simd-vec-b3-cases ok"),
            "new check must pass default flags\n%s" % r.stdout[-4000:])
        self.assertIn("arith-plus-exec", r.stdout)
        self.assertIn("fma-proof-", r.stdout)
        self.assertIn("bytearray-roundtrip-exec", r.stdout)
        self.assertIn("struct-broadcast-exec", r.stdout)

    def test_positive_checks_xint_flags(self):
        """Positive legs, second flag mode: the interpreter (no C2/Graal,
        so every path runs uncompiled but must agree bit for bit)."""
        flags = ["-Xint"]
        r = self._check(flags, NEW_CHECK_CLASS,
                        label=r"PerfCodegenSimdVecB3Check -Xint flags")
        self.assertTrue(
            _tally_ok(r.stdout, "perf-codegen-simd-vec-b3-cases ok"),
            "new check must pass -Xint flags\n%s" % r.stdout[-4000:])

    def test_negative_cli_misuse(self):
        """Negative legs: CLI misuse exits 2."""
        cp = RTS + ":" + COMPILER + ":" + COMPILER_TEST
        jb = _java_bin()
        cmd = ([jb, "-Xmx512m", "-Xverify:all"]
               + ["-cp", cp, NEW_CHECK_CLASS, "bogus"])
        r = _run(cmd, timeout=120)
        self.assertEqual(r.returncode, 2,
                         "%s must exit 2\n%s"
                         % (NEW_CHECK_CLASS, r.stdout[-2000:]))

    def test_negative_product_hygiene(self):
        """Negative legs: slice confined to owned files, no workload-identity
        tokens in added lines, zero new runtime flags, benchmarks/
        untouched, registry in sync."""
        rev = _run(
            ["git", "log", "-n", "1", "--grep=^perf(codegen-simd-vec-b3):",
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
        check_rel = os.path.relpath(CHECK, ROOT)
        # NOTE: the triad module itself is excluded from this token scan
        # on purpose — its own assertion text names the forbidden tokens,
        # so scanning it would self-match (the reference vec-simd triad
        # scans only its source + check for the same reason). The triad
        # file stays covered by the needle scan and the owned-files pin
        # below.
        diff = _run(["git", "diff", *diff_args, "--", check_rel,
                     "jvm/compiler/src/ghcjvm/compiler/VecArithFamily.java",
                     "jvm/compiler/src/ghcjvm/compiler/VecByteArrayFamily.java",
                     "jvm/compiler/src/ghcjvm/compiler/VecFmaMinMaxFamily.java",
                     "jvm/compiler/src/ghcjvm/compiler/VecIntegralFamily.java",
                     "jvm/compiler/src/ghcjvm/compiler/VecOffAddrFamily.java",
                     "jvm/compiler/src/ghcjvm/compiler/VecStructFamily.java"],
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
        for path in (CHECK,
                     os.path.join(ROOT, "tests", "bench",
                                  "test_perf_codegen_simd_vec_b3_triad.py")):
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
        export = os.path.join("/tmp", "cgvecb3-audit-" + rev)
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
        probe = os.path.join(
            ROOT, "jvm", "compiler", "src", "ghcjvm", "compiler",
            "VecByteArrayFamily.java")
        ref = _baseline_ref("B3-CODEGEN-SIMD-VEC", probe)
        if ref is None:
            self.skipTest("no .git history available; history pin skipped")
        old = _show_at(ref, probe)
        if old is None:
            self.skipTest("no baseline bytes available; history pin skipped")
        self.assertNotIn("B3-CODEGEN-SIMD-VEC", old)
        self.assertEqual(len([ln for ln in old.splitlines()
                              if 'new String[] {"index", "read", "write"}' in ln]), 1)


if __name__ == "__main__":
    unittest.main()
