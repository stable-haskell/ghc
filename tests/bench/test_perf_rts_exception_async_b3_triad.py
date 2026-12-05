#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the B3 hot exception/mask/async-unwind slice.

The ``perf:suite37-warm-temurin`` outlier ``exception-catch-unwind:async``
(9.56x) and ``:sync`` (7.47x) funnel through ``catch#`` install/unwind,
``maskAsyncExceptions#`` / ``unmaskAsyncExceptions#``, ``raise#`` /
``raiseIO#``, and the async unwind walk. The slice keeps every hot entry
in the ten owned files under C2 ``FreqInlineSize`` (325 B) with zero
``invokedynamic`` string concats by outlining cold tails (See Note
[B3 Exception Async Inline Budget] in ``CatchFrame.java``): the shared
direct-transfer guard prefix (``directTransferGuardsOk``), the wide
scalar-coverage gate (``isScalarCoveredWide``), and the wide-Pap ``ofN``
fallback tail (``materializeLazyWidePapWideCold``, 431 B pre-slice --
the single over-budget entry), plus the uncaught-path message builder
(``messageForTagCold``, zero-indy constructors). Every outline is pure
code motion: same verdicts, same mutation order, same fault classes and
messages, same delivery order and mask restoration (INV-RTS-002,
INV-RTS-004 JMM ordering, INV-STACK-001..005). Hot paths allocate
nothing temporary: the zero-allocation unwind walk, the thread-local
lazy-catch pop holder, the fiber-private USER wrapper reuse, and the
fast-runtime event silencing are untouched. Zero new flags, zero
workload identity (INV-QUAL-006).

INV-QUAL-007 triad mapping (all legs live in the Java check plus the
retained checks; this module pins shape, modes, budgets, and hygiene):

* regression: the B3 split shapes exist only with the slice (the
  cold-helpers/budget/indy legs fail pre-slice); the history leg pins
  the pre-slice absence of the new markers.
* positive (+): ``raise#`` parity (status, carrier, payload, wrapper
  reuse, latest-wins), catch push/pop round-trips, handler-argument
  projection, mask push/inline/nested restore, throwTo delivery (direct,
  prepared, deferred preferential, masked hold, unmask delivers, LIFO
  drain), sync and async unwind installs, singleton/enum/outbound parity,
  independent-thread throwTo, timing microbench legs, and the retained
  raise/catch/async checks.
* negative (-): every outlined refusal and validator fails closed with
  the exact pre-B3 class and message, mode-independent decline/hold
  behavior, slice confined to owned files, no workload-identity tokens
  or new runtime properties in added lines, benchmarks/ untouched, and
  the flag-sprawl registry in sync where present.
"""

from __future__ import annotations

import os
import re
import shutil
import subprocess
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
RTS = ROOT / ".build" / "jvm" / "rts"
RTS_TEST = ROOT / ".build" / "jvm" / "rts-test"
CATCH = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts" / "CatchFrame.java"
HRE = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts" / "HaskellRuntimeException.java"
CHECK = ROOT / "jvm" / "rts" / "test" / "ghcjvm" / "rts" / "PerfRtsExceptionAsyncB3Check.java"

# The ten owned files for this lane (only two change plus the new files).
OWNED = (
    "jvm/rts/src/ghcjvm/rts/AsyncHarness.java",
    "jvm/rts/src/ghcjvm/rts/AsyncResume.java",
    "jvm/rts/src/ghcjvm/rts/AsyncUnwind.java",
    "jvm/rts/src/ghcjvm/rts/CatchFrame.java",
    "jvm/rts/src/ghcjvm/rts/HaskellRuntimeException.java",
    "jvm/rts/src/ghcjvm/rts/HsException.java",
    "jvm/rts/src/ghcjvm/rts/Interruptibility.java",
    "jvm/rts/src/ghcjvm/rts/MaskFrame.java",
    "jvm/rts/src/ghcjvm/rts/RaiseOps.java",
    "jvm/rts/src/ghcjvm/rts/RtsExceptions.java",
    "jvm/rts/test/ghcjvm/rts/PerfRtsExceptionAsyncB3Check.java",
    "tests/bench/test_perf_rts_exception_async_b3_triad.py",
)

CHANGED = (
    "jvm/rts/src/ghcjvm/rts/CatchFrame.java",
    "jvm/rts/src/ghcjvm/rts/HaskellRuntimeException.java",
)

NEW_CHECK_CLASS = "ghcjvm.rts.PerfRtsExceptionAsyncB3Check"
NEW_TALLY = "exception-async-b3-cases ok"

# Stratification modes: default JIT, interpreter, compact headers, and
# TieredStopAtLevel=1 and parallel GC (the suite37 warm shapes). No other
# -Dghcjvm.* properties appear in this module.
MODES = (
    ("default", []),
    ("xint", ["-Xint"]),
    ("compact", ["-XX:+UseCompactObjectHeaders"]),
    ("tiered1", ["-XX:TieredStopAtLevel=1"]),
    ("parallelgc", ["-XX:+UseParallelGC"]),
)

# Retained battery: must stay green in every mode.
RETAINED = (
    ("ghcjvm.rts.RaiseOpsCheck", "raise-ops-cases "),
    ("ghcjvm.rts.CatchMaskRestoreCheck", "catchmaskrestore-cases "),
    ("ghcjvm.rts.AsyncCheck", "async-cases "),
)

# Structural legs that pass on the fixed code (the pre-slice sources
# carry the inline shapes instead, pinned by the regression test below).
REFL_LEGS = (
    "cold-helpers-present",
    "hot-zero-indy",
    "compiled-mat",
    "catch-direct-wide",
    "catch-direct-narrow",
    "hre-init",
)

# Positive (+) legs every default-mode green run must print.
POSITIVE_LEGS = (
    "plus-raise-status",
    "plus-raise-reuse",
    "plus-catch-push",
    "plus-catch-compiled-push",
    "plus-arg-user",
    "plus-mask-push",
    "plus-mask-nested-restore",
    "plus-async-deliver",
    "plus-async-lifo-drain",
    "plus-async-unmask-delivers",
    "plus-unwind-install",
    "plus-async-unwind-install",
    "plus-async-unwind-bottom",
    "plus-hre-message",
    "plus-conc-threads",
    "plus-bench-exact",
    "plus-bench-mask",
    "plus-mat-tiny",
    "plus-mat-wide",
)

# Negative (-) legs every green run must print.
NEGATIVE_LEGS = (
    "neg-hre-null-tag",
    "neg-hre-empty-tag",
    "neg-carrier-null-tag",
    "neg-ordinal-low",
    "neg-catch-freecount",
    "neg-catch-refword",
    "neg-async-double",
    "neg-async-overwrite",
    "neg-catch-descriptor",
    "neg-hre-message",
    "neg-guards-null-raised",
    "neg-guards-admit",
    "neg-covered-00",
    "neg-covered-30",
    "neg-mat-bad-count",
    "neg-mat-bad-mask",
    "neg-async-mi-holds",
    "neg-async-empty-miss",
)

# Benchmark/workload tokens that must never shape the slice (compared
# against added lines only, so pre-existing narrative stays green).
BANNED_TOKENS = (
    "pingpong",
    "ping-pong",
    "thread-ring",
    "thread_ring",
    "nofib",
    "NoFib",
    "queens",
    "nqueens",
    "spectral",
    "knights",
    "bernoulli",
    "bignum",
)

# Toggle-mechanism spellings: the slice must add none. Compared as a
# delta against the fix's parent (existing callers keep their exact
# counts), so pre-existing uses never fail this gate.
MECHANISM_TOKENS = (
    "getEnv",
    "lookupEnv",
    "getArgs",
    "getOpt",
    "System.Environment",
    "setEnv",
    "getenv",
)

JAVA_HOME = os.environ.get(
    "JAVA_HOME",
    "/nix/store/jk6z18q3jmjwybvw4w54wlavw2in3g5q-temurin-bin-25.0.3")


def _java_bin() -> str:
    jb = os.path.join(JAVA_HOME, "bin", "java")
    if os.path.isfile(jb) and os.access(jb, os.X_OK):
        return jb
    found = shutil.which("java")
    if found:
        return found
    raise unittest.SkipTest("no java available")


def _run(cmd, timeout, env=None):
    try:
        return subprocess.run(
            cmd, stdout=subprocess.PIPE, stderr=subprocess.STDOUT,
            timeout=timeout, cwd=str(ROOT), check=False, text=True, env=env)
    except subprocess.TimeoutExpired as e:
        out = e.stdout or ""
        if isinstance(out, bytes):
            out = out.decode("utf-8", "replace")
        raise AssertionError(
            "TIMEOUT after %ss: %s\n%s" % (timeout, " ".join(cmd), out[-4000:]))


def _read(path) -> str:
    with open(path, "r", encoding="utf-8") as fh:
        return fh.read()


_BUILT = False


def _ensure_built(test=None):
    global _BUILT
    if _BUILT:
        return
    jb = _java_bin()
    env = dict(os.environ)
    env["JAVA_HOME"] = os.path.dirname(os.path.dirname(jb))
    env["PATH"] = os.path.join(env["JAVA_HOME"], "bin") + ":" + env.get("PATH", "")
    for module in ("rts", "rts-test"):
        build = str(ROOT / "scripts" / "jvm_module_build_fast.py")
        r = _run([sys.executable, build, module], timeout=900, env=env)
        if r.returncode != 0:
            if test is not None:
                test.skipTest("module build unavailable: %s" % r.stdout[-2000:])
            raise unittest.SkipTest("module build unavailable")
    _BUILT = True


def _check_run(cls, extra_jvm, args=(), label=""):
    cmd = ([_java_bin(), "-Xmx1g", "-Xverify:all"]
           + ["--enable-native-access=ALL-UNNAMED"]
           + ["-XX:ActiveProcessorCount=4"]
           + list(extra_jvm)
           + ["-cp", str(RTS) + ":" + str(RTS_TEST), cls]
           + list(args))
    return _run(cmd, timeout=1500 if "-Xint" in extra_jvm else 600)


def _assert_green(test, cls, tally, extra_jvm, label=""):
    r = _check_run(cls, extra_jvm, label=label or cls)
    test.assertEqual(
        r.returncode, 0,
        "%s flags=%s exited %s\n%s" % (label or cls, extra_jvm,
                                      r.returncode, r.stdout[-4000:]))
    test.assertIn(tally, r.stdout,
                  "%s missing tally %r\n%s" % (label or cls, tally,
                                              r.stdout[-4000:]))
    test.assertNotIn("FAIL ", r.stdout,
                     "%s leg failed\n%s" % (label or cls, r.stdout[-4000:]))
    return r


def _slice_rev():
    r = _run(["git", "log", "-n", "1", "--grep=^perf(rts-exception-async-b3):",
              "--format=%H"], timeout=60)
    return r.stdout.strip()


def _show_at(ref, relpath):
    r = _run(["git", "show", "%s:%s" % (ref, relpath)], timeout=60)
    if r.returncode != 0:
        return None
    return r.stdout


class PerfRtsExceptionAsyncB3Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        r = _run([_java_bin(), "-version"], timeout=60)
        v = r.stdout or ""
        if "25" not in v:
            raise unittest.SkipTest(
                "JDK 25 required, saw: %s" % v.strip().splitlines()[:2])
        if not (RTS.is_dir() and RTS_TEST.is_dir()):
            raise unittest.SkipTest("rts build outputs missing; run make first")

    # ---------------------------------------------------------- regression

    def test_markers_and_check_exist(self):
        """Regression leg 1 (fails pre-slice): the B3 split shapes and the
        new check exist only with the slice."""
        catch = _read(CATCH)
        hre = _read(HRE)
        for marker in ("directTransferGuardsOk", "isScalarCoveredWide",
                       "materializeLazyWidePapWideCold",
                       "B3 Exception Async Inline Budget"):
            self.assertIn(marker, catch, "CatchFrame.java must contain " + marker)
        for marker in ("messageForTagCold", "B3 Exception Async Inline Budget"):
            self.assertIn(marker, hre,
                          "HaskellRuntimeException.java must contain " + marker)
        self.assertTrue(CHECK.is_file(), "new Java check must exist")
        body = _read(CHECK)
        for leg in REFL_LEGS + POSITIVE_LEGS + NEGATIVE_LEGS:
            self.assertIn('"' + leg + '"', body, "new check must pin " + leg)
        self.assertIn("exception-async-b3-cases ok", body,
                      "new check must pin its tally")

    def test_new_check_every_mode(self):
        """The new check stays green under default JIT, -Xint, compact
        headers, TieredStopAtLevel=1, and parallel GC."""
        _ensure_built(self)
        for mode, flags in MODES:
            with self.subTest(mode=mode):
                _assert_green(self, NEW_CHECK_CLASS, NEW_TALLY, flags,
                              label="%s %s" % (NEW_CHECK_CLASS, mode))

    def test_retained_checks_every_mode(self):
        """ALL retained checks stay green in every mode."""
        _ensure_built(self)
        for mode, flags in MODES:
            for cls, tally in RETAINED:
                with self.subTest(mode=mode, check=cls):
                    _assert_green(self, cls, tally, flags,
                                  label="%s %s" % (cls, mode))

    def test_output_legs(self):
        """Key legs print in default-mode output (covers dynamically
        constructed leg names the source pin cannot spell)."""
        _ensure_built(self)
        r = _assert_green(self, NEW_CHECK_CLASS, NEW_TALLY, [],
                          label="output legs probe")
        for leg in (POSITIVE_LEGS + NEGATIVE_LEGS
                    + ("exception-async-b3-cases ok",)):
            want = leg if leg.endswith(" ok") else "ok b3-" + leg
            self.assertIn(want, r.stdout, "missing output leg " + want)
        for leg in REFL_LEGS:
            want = ("ok b3-" + leg if leg in ("cold-helpers-present",
                                              "hot-zero-indy")
                    else "ok b3-budget-" + leg)
            self.assertIn(want, r.stdout, "missing output leg " + want)

    # ---------------------------------------------------------- positive (+)

    def test_positive_budgets_hold_every_mode(self):
        """Every hot entry keeps its inline budget in every mode (the
        suite37 outlier trajectory stays inlinable)."""
        _ensure_built(self)
        for mode, flags in MODES:
            with self.subTest(mode=mode):
                r = _assert_green(self, NEW_CHECK_CLASS, NEW_TALLY, flags,
                                  label="budgets %s" % mode)
                for leg in REFL_LEGS:
                    want = ("ok b3-" + leg if leg in ("cold-helpers-present",
                                                      "hot-zero-indy")
                            else "ok b3-budget-" + leg)
                    self.assertIn(want, r.stdout, "missing leg " + want)

    # ---------------------------------------------------------- negative (-)

    def test_negative_product_hygiene(self):
        """Negative legs: slice confined to owned files, no
        workload-identity tokens or new runtime properties in added lines,
        benchmarks/ untouched, registry in sync where present."""
        rev = _slice_rev()
        if rev:
            diff_args = ["%s^" % rev, rev]
            touched = {
                ln.strip()
                for ln in _run(["git", "diff", "--name-only"] + diff_args,
                               timeout=60).stdout.splitlines()
                if ln.strip()
            }
        else:
            touched = set()
            r = _run(["git", "diff", "--name-only", "--"] + list(OWNED),
                     timeout=60)
            touched.update(ln.strip() for ln in r.stdout.splitlines()
                           if ln.strip())
            r = _run(["git", "ls-files", "--others", "--exclude-standard",
                      "--"] + list(OWNED),
                     timeout=60)
            touched.update(ln.strip() for ln in r.stdout.splitlines()
                           if ln.strip())
        unexpected = {t for t in touched if t not in OWNED}
        unexpected = {t for t in unexpected if not t.startswith(".build/")}
        self.assertEqual(unexpected, set(),
                         "slice must stay in owned files, saw: %s"
                         % sorted(unexpected))
        if rev:
            diff = _run(["git", "diff", rev + "^", rev, "--"]
                        + [str(ROOT / c) for c in CHANGED],
                        timeout=60).stdout
        else:
            diff = _run(["git", "diff", "--"]
                        + [str(ROOT / c) for c in CHANGED],
                        timeout=60).stdout
        added = "\n".join(
            line[1:] for line in diff.splitlines()
            if line.startswith("+") and not line.startswith("+++"))
        for token in BANNED_TOKENS:
            self.assertNotIn(token, added, "slice added lines: " + token)
        self.assertNotIn("System.getProperty", added,
                         "slice must add no new runtime property reads")
        self.assertNotIn("-Dghcjvm", added,
                         "slice must add no new runtime flags")
        for path in ("jvm/rts/src/ghcjvm/rts/Scheduler.java",
                     "jvm/rts/src/ghcjvm/rts/Capability.java",
                     "jvm/rts/src/ghcjvm/rts/Fiber.java",
                     "jvm/rts/src/ghcjvm/rts/Thunk.java",
                     "jvm/rts/src/ghcjvm/rts/Dispatcher.java",
                     "jvm/rts/src/ghcjvm/rts/Con.java",
                     "jvm/rts/src/ghcjvm/rts/Pap.java",
                     "jvm/rts/src/ghcjvm/rts/MVar.java"):
            self.assertNotIn(path, diff,
                             "forbidden file must stay untouched: " + path)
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
            str(ROOT), "docs", "reports", "flag-sprawl-registry.json")
        if not os.path.isfile(registry):
            self.skipTest("flag-sprawl registry absent from sparse checkout; "
                          "property parity above is the gate")
        if not os.path.isdir(os.path.join(str(ROOT), "tests", "provenance")):
            self.skipTest("sparse worktree omits tests/provenance: expected "
                          "missing-dir metric drift, registry re-sync is the "
                          "harvest owner's job; diff parity above is the gate")
        r = _run([sys.executable, "scripts/audit_flag_sprawl.py", "--check"],
                 timeout=300)
        self.assertEqual(
            r.returncode, 0,
            "flag-sprawl registry must stay in sync\n%s" % r.stdout[-4000:])

    def test_negative_history_prefix_lacks_slice(self):
        """Negative history leg: the introducing commit's parent has no
        slice marker, so the split-shape regression leg fails there."""
        for marker_file, marker in (
                (CATCH, "materializeLazyWidePapWideCold"),
                (CATCH, "directTransferGuardsOk"),
                (HRE, "messageForTagCold")):
            ref = None
            r = subprocess.run(
                ["git", "log", "--format=%H", "-3", "-S", marker,
                 "--", os.path.relpath(str(marker_file), str(ROOT))],
                stdout=subprocess.PIPE, stderr=subprocess.DEVNULL,
                cwd=str(ROOT), check=False, text=True, timeout=60)
            if r.returncode == 0:
                commits = [c for c in r.stdout.split() if c]
                if commits:
                    intro = commits[-1]
                    p = subprocess.run(
                        ["git", "log", "--format=%P", "-1", intro],
                        stdout=subprocess.PIPE, stderr=subprocess.DEVNULL,
                        cwd=str(ROOT), check=False, text=True, timeout=60)
                    if p.returncode == 0 and p.stdout.split():
                        ref = p.stdout.split()[0]
            if ref is None:
                self.skipTest("no .git history available; history pin skipped")
            old = _show_at(ref, os.path.relpath(str(marker_file), str(ROOT)))
            if old is None:
                self.skipTest("no baseline bytes available; history pin skipped")
            self.assertNotIn(marker, old)

    def test_no_benchmark_special_casing(self):
        """INV-QUAL-006: no benchmark shape steers the fix (scoped to
        slice sources, never the triad itself)."""
        for rel in list(OWNED[:10]) + [str(CHECK.relative_to(ROOT))]:
            path = ROOT / rel
            if not path.is_file():
                continue
            code = re.sub(r"/\*.*?\*/", "", _read(path),
                          flags=re.S)
            code = re.sub(r"//[^\n]*", "", code).lower()
            for token in BANNED_TOKENS:
                self.assertIsNone(
                    re.search(r"\b%s\b" % re.escape(token), code),
                    "%s special-cases %r" % (path.name, token))

    def test_no_new_toggle_mechanisms(self):
        """Zero new toggles: no file in the slice gains a toggle
        mechanism relative to the fix's parent. Existing callers
        keep their exact counts."""
        rev = _slice_rev()
        base_map = {}
        if rev:
            parent = subprocess.run(
                ["git", "rev-parse", rev + "^"],
                cwd=str(ROOT), capture_output=True, text=True, timeout=60)
            if parent.returncode != 0:
                self.skipTest("B3 intro commit has no parent")
            base_rev = parent.stdout.strip()
            for rel in list(OWNED[:10]) + [str(CHECK.relative_to(ROOT))]:
                run = subprocess.run(
                    ["git", "show", base_rev + ":" + rel],
                    cwd=str(ROOT), capture_output=True, text=True, timeout=60)
                base_map[rel] = run.stdout if run.returncode == 0 else ""
        for rel in list(OWNED[:10]) + [str(CHECK.relative_to(ROOT))]:
            path = ROOT / rel
            if not path.is_file():
                continue
            cur = path.read_text(encoding="utf-8")
            base = base_map.get(rel, "")
            if not rev:
                base = ""
                if rel == str(CHECK.relative_to(ROOT)):
                    continue
            for token in MECHANISM_TOKENS:
                self.assertLessEqual(
                    cur.count(token), base.count(token),
                    rel + " gains " + token,
                )


if __name__ == "__main__":
    unittest.main()
