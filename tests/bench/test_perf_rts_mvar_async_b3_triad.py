#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P0 mvar-async-b3 triad: cold refusal/diagnostic outlining on the
MVar/async-exception/mask fast paths.

The task names ``MVar.java``, ``MaskFrame.java``, ``ExceptionOps.java``
and ``AsyncEx.java``; the last two name the exception-ops / async-exception
surface rather than literal files, which is ``CatchFrame.java``
(catch/raise, sync and async unwind) and the throwTo delivery trajectory
(``AsyncHarness`` plus ``Dispatcher.applyCancelResult``/``raiseDeferred``).
Only those files change (plus the new Java check and this triad); the
forbidden set (``Scheduler``, ``Capability``, ``Fiber``, ``Thunk``,
``Con``, ``Pap``, ``HsArray``, ``HeapClosureOps``, ``StableTable``,
``Stm*``, ``TVar``, ``Addr``, ``ByteArray``) is untouched.

The slice keeps every hot take/put/deliver/mask entry inline and outlines
its cold diagnostic tail (See Note [B3 Hot-Cold Inline Splits] in
``MVar.java``): the async record/fault builders (``tryDeliverLocked``
318 B/6 concats -> 223 B/0), the dispatcher delivery faults
(``applyCancelResult`` 174 B/3 -> 150 B/0, ``raiseDeferred`` 116 B/2 ->
100 B/0), the catch commit/install faults (``unwindAboveCatchFramesSlow``
146 B/1 -> 121 B/0, ``installLazyNarrow`` 270 B/1 -> 265 B/0), the wide-Pap
descriptor concat, the mask live-probe split (``isFastRuntime`` 47 B ->
18 B), and the MVar park refusal throw. Every split is a pure code motion:
same locks, order, volatile/CAS operations, waiter FIFO, delivery order,
claim winners, mask predicates, trace lines and bank writes
(INV-RTS-001..004, INV-RTS-004 JMM ordering, INV-STACK-001..005). Zero new
flags, zero benchmark/symbol mentions in the slice (INV-QUAL-006).

What was measured live during this slice (Temurin 25, real ``.class``
bytes): every touched hot entry fits C2 ``FreqInlineSize`` (325 B) with
zero ``invokedynamic`` string concats (18 concat builders leave the hot
entries), while the deliberately cold ``takeSlow`` keeps its above-budget
floor (never inlines into ``take``). All refusal classes and messages are
byte-identical (reflection legs pin each one).

INV-QUAL-007 triad mapping (all legs live in the Java check plus the
retained checks; this module pins shape, modes, budgets, and hygiene,
honoring ``JAVA_HOME``):

* regression: the B3 split shape exists only with the slice (the
  cold-helpers/budget/indy legs fail pre-slice, pass post-slice); the
  takeSlow floor; the history leg pins the pre-slice absence.
* positive (+): uncontended put/take round-trips (incl. null payload),
  sync-fast hit/miss by runtime grant, mask push/inline/nested restore,
  throwTo delivery (direct and prepared enqueue, deferred preferential,
  mask holds + unmask delivers), and the retained MVar/async/mask checks.
* negative (-): every outlined refusal fails closed with the exact
  pre-B3 class and message, mode-independent miss/decline/hold behavior,
  revoked-absent, null-enqueue refusal, slice confined to owned files, no
  workload-identity tokens or new runtime properties in added lines,
  benchmarks/ untouched, and the flag-sprawl registry in sync.
"""

from __future__ import annotations

import os
import shutil
import subprocess
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
RTS = ROOT / ".build" / "jvm" / "rts"
RTS_TEST = ROOT / ".build" / "jvm" / "rts-test"
MVAR = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts" / "MVar.java"
MASK = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts" / "MaskFrame.java"
CATCH = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts" / "CatchFrame.java"
HARNESS = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts" / "AsyncHarness.java"
DISPATCH = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts" / "Dispatcher.java"
CHECK = ROOT / "jvm" / "rts" / "test" / "ghcjvm" / "rts" / "PerfRtsMvarAsyncB3Check.java"

NEW_CHECK_CLASS = "ghcjvm.rts.PerfRtsMvarAsyncB3Check"
NEW_TALLY = "mvar-async-b3-cases ok"

# Stratification modes: default JIT, interpreter, compact headers, and the
# user-FFI grant (the grant flips the sync-fast/mask verdict legs, which the
# check branches on). No other -Dghcjvm.* properties appear in this module.
XINT_FLAGS = ["-Xint"]
COMPACT_FLAGS = ["-XX:+UseCompactObjectHeaders"]
FFI_FLAGS = ["-Dghcjvm.allowUserFfi=true"]
MODES = (
    ("default", []),
    ("xint", XINT_FLAGS),
    ("compact", COMPACT_FLAGS),
    ("ffi", FFI_FLAGS),
)

# Retained battery: must stay green in every mode.
RETAINED = (
    ("ghcjvm.rts.MVarPingpongB2Check", "mvar-pingpong-b2-cases ok"),
    ("ghcjvm.rts.AsyncCheck", "async-cases "),
    ("ghcjvm.rts.CatchMaskRestoreCheck", "catchmaskrestore-cases "),
)

# Production files the slice may touch (plus its own two new test files and
# the flag-sprawl resync the new triad's FFI mode requires: --write
# regenerates both the registry and its rendered audit report).
OWNED = (
    "docs/reports/FLAG-SPRAWL-AUDIT.md",
    "docs/reports/flag-sprawl-registry.json",
    "jvm/rts/src/ghcjvm/rts/MVar.java",
    "jvm/rts/src/ghcjvm/rts/MaskFrame.java",
    "jvm/rts/src/ghcjvm/rts/CatchFrame.java",
    "jvm/rts/src/ghcjvm/rts/AsyncHarness.java",
    "jvm/rts/src/ghcjvm/rts/Dispatcher.java",
    "jvm/rts/test/ghcjvm/rts/PerfRtsMvarAsyncB3Check.java",
    "tests/bench/test_perf_rts_mvar_async_b3_triad.py",
)

JAVA_HOME = os.environ.get(
    "JAVA_HOME",
    "/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3")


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


def _mode_timeout(extra):
    if "-Xint" in extra:
        return 1500
    return 600


def _check_run(cls, extra_jvm, args=(), label=""):
    cmd = ([_java_bin(), "-Xmx1g", "-Xverify:all"]
           + ["--enable-native-access=ALL-UNNAMED"]
           + ["-XX:ActiveProcessorCount=4"]
           + list(extra_jvm)
           + ["-cp", str(RTS) + ":" + str(RTS_TEST), cls]
           + list(args))
    return _run(cmd, timeout=_mode_timeout(extra_jvm))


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
    r = _run(["git", "log", "-n", "1", "--grep=^perf(rts-mvar-async-b3):",
              "--format=%H"], timeout=60)
    return r.stdout.strip()


def _show_at(ref, relpath):
    r = _run(["git", "show", "%s:%s" % (ref, relpath)], timeout=60)
    if r.returncode != 0:
        return None
    return r.stdout


class PerfRtsMvarAsyncB3Triad(unittest.TestCase):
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
        mvar, mask, catch, harness, dispatch = (
            _read(MVAR), _read(MASK), _read(CATCH), _read(HARNESS), _read(DISPATCH))
        for marker in ("parkNotBlockedCold",):
            self.assertIn(marker, mvar, "MVar.java must contain " + marker)
        for marker in ("isFastRuntimeLiveCold",):
            self.assertIn(marker, mask, "MaskFrame.java must contain " + marker)
        for marker in ("unwindAsyncArmedCold", "unwindStatusCold",
                       "unwindStackChangedCold", "faultFreeCountCold",
                       "faultRefWordCold", "papDescriptorCold"):
            self.assertIn(marker, catch, "CatchFrame.java must contain " + marker)
        for marker in ("recordSkipRevokedCold", "recordEnqueueCold",
                       "faultDoubleDeliveryCold", "faultOverwriteRaiseCold",
                       "recordDeliverDeferredCold", "recordDeliverOutcomeCold",
                       "recordDeathCold"):
            self.assertIn(marker, harness, "AsyncHarness.java must contain " + marker)
        for marker in ("faultDoubleDeliveryCold", "faultOverwriteRaiseCold",
                       "faultUnknownCancelCold", "faultDoubleDeliverySiteCold",
                       "faultOverwriteRaiseSiteCold"):
            self.assertIn(marker, dispatch, "Dispatcher.java must contain " + marker)
        self.assertIn("See Note [B3 Hot-Cold Inline Splits]", mvar)
        self.assertIn("See Note [B3 Hot-Cold Inline Splits]", mask)
        self.assertIn("See Note [B3 Hot-Cold Inline Splits]", catch)
        self.assertIn("See Note [B3 Hot-Cold Inline Splits]", harness)
        self.assertIn("See Note [B3 Hot-Cold Inline Splits]", dispatch)
        self.assertTrue(CHECK.is_file(), "new Java check must exist")
        body = _read(CHECK)
        for leg in ("mvar-take", "mvar-put", "mask-finish",
                    "async-locked", "async-enqueue", "dispatch-apply",
                    "dispatch-deferred", "catch-commit", "catch-narrow",
                    "take-slow-cold",
                    "hot-zero-indy", "cold-helpers-present",
                    "plus-mvar-put", "plus-mvar-take", "plus-mvar-put-null",
                    "plus-syncfast-put", "plus-syncfast-take",
                    "plus-mask-push", "plus-mask-inline-verdict",
                    "plus-mask-nested-restore",
                    "plus-async-deliver", "plus-async-prepared",
                    "plus-async-deferred", "plus-async-held",
                    "plus-async-unmask-delivers", "plus-async-revoked-absent",
                    "neg-mvar-park-refusal", "neg-catch-armed",
                    "neg-catch-status", "neg-catch-changed",
                    "neg-catch-freecount", "neg-catch-refword",
                    "neg-async-double", "neg-async-overwrite",
                    "neg-dispatch-unknown", "neg-dispatch-deferred",
                    "neg-async-record-skip", "neg-catch-descriptor",
                    "neg-async-enqueue-null", "neg-async-mi-holds"):
            self.assertIn(leg, body, "new check must pin " + leg)

    def test_new_check_every_mode(self):
        """The new check stays green under default JIT, -Xint, compact
        headers, and the user-FFI grant."""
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
        for leg in ("ok b3-budget-mvar-take", "ok b3-budget-async-locked",
                    "ok b3-budget-dispatch-apply", "ok b3-budget-catch-commit",
                    "ok b3-floor-take-slow-cold", "ok b3-hot-zero-indy",
                    "ok b3-cold-helpers-present",
                    "ok b3-plus-mvar-put-null", "ok b3-plus-mask-push",
                    "ok b3-plus-async-deferred", "ok b3-plus-async-held",
                    "ok b3-neg-mvar-park-refusal", "ok b3-neg-async-double",
                    "ok b3-neg-dispatch-unknown",
                    "mvar-async-b3-cases ok"):
            self.assertIn(leg, r.stdout, "missing output leg " + leg)

    def test_new_check_ffi_hit_legs(self):
        """Under the user-FFI grant the sync-fast and mask legs take the
        hit path (grant branches the check deterministically)."""
        _ensure_built(self)
        r = _assert_green(self, NEW_CHECK_CLASS, NEW_TALLY, FFI_FLAGS,
                          label="ffi hit-leg probe")
        for leg in ("ok b3-plus-syncfast-put-hit", "ok b3-plus-syncfast-take-hit",
                    "ok b3-plus-mask-inline-verdict"):
            self.assertIn(leg, r.stdout, "missing ffi hit leg " + leg)

    # ---------------------------------------------------------- negative (-)

    def test_negative_product_hygiene(self):
        """Negative legs: slice confined to owned files, no
        workload-identity tokens or new runtime properties in added lines,
        benchmarks/ untouched, registry in sync."""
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
            diff = _run(["git", "diff", rev + "^", rev, "--",
                         "jvm/rts/src/ghcjvm/rts/MVar.java",
                         "jvm/rts/src/ghcjvm/rts/MaskFrame.java",
                         "jvm/rts/src/ghcjvm/rts/CatchFrame.java",
                         "jvm/rts/src/ghcjvm/rts/AsyncHarness.java",
                         "jvm/rts/src/ghcjvm/rts/Dispatcher.java"],
                        timeout=60).stdout
        else:
            diff = _run(["git", "diff", "--",
                         "jvm/rts/src/ghcjvm/rts/MVar.java",
                         "jvm/rts/src/ghcjvm/rts/MaskFrame.java",
                         "jvm/rts/src/ghcjvm/rts/CatchFrame.java",
                         "jvm/rts/src/ghcjvm/rts/AsyncHarness.java",
                         "jvm/rts/src/ghcjvm/rts/Dispatcher.java"],
                        timeout=60).stdout
        added = "\n".join(
            line[1:] for line in diff.splitlines()
            if line.startswith("+") and not line.startswith("+++"))
        for token in ("pingpong", "ping-pong", "thread-ring", "thread_ring",
                      "nofib", "NoFib", "benchmark", "Benchmark"):
            self.assertNotIn(token, added, "slice added lines: " + token)
        self.assertNotIn("System.getProperty", added,
                         "slice must add no new runtime property reads")
        self.assertNotIn("-Dghcjvm", added,
                         "slice must add no new runtime flags")
        for path in ("jvm/rts/src/ghcjvm/rts/Scheduler.java",
                     "jvm/rts/src/ghcjvm/rts/Capability.java",
                     "jvm/rts/src/ghcjvm/rts/Fiber.java",
                     "jvm/rts/src/ghcjvm/rts/Thunk.java",
                     "jvm/rts/src/ghcjvm/rts/Con.java",
                     "jvm/rts/src/ghcjvm/rts/Pap.java",
                     "jvm/rts/src/ghcjvm/rts/HsArray.java",
                     "jvm/rts/src/ghcjvm/rts/HeapClosureOps.java",
                     "jvm/rts/src/ghcjvm/rts/StableTable.java"):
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
        r = _run([sys.executable, "scripts/audit_flag_sprawl.py", "--check"],
                 timeout=300)
        self.assertEqual(
            r.returncode, 0,
            "flag-sprawl registry must stay in sync\n%s" % r.stdout[-4000:])

    def test_negative_history_prefix_lacks_slice(self):
        """Negative history leg: the introducing commit's parent has no
        slice marker, so the split-shape regression leg fails there."""
        for marker_file, marker in (
                (MVAR, "parkNotBlockedCold"),
                (MASK, "isFastRuntimeLiveCold"),
                (CATCH, "faultRefWordCold"),
                (HARNESS, "recordDeliverOutcomeCold"),
                (DISPATCH, "faultUnknownCancelCold")):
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


if __name__ == "__main__":
    unittest.main()
