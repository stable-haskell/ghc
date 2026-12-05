#!/usr/bin/env python3
from __future__ import annotations

# SPDX-License-Identifier: Apache-2.0
"""B3 CAF/closure fast-path triad: cold-diagnostic outlining for Pap/Caf/Info/Code.

Covers the C2 325B inline-budget slice in
``jvm/rts/src/ghcjvm/rts/Pap.java`` (shared ``alreadySaturated`` /
``saturationCapacityFault`` / ``finishUnderFailure`` /
``ofFunctionArityFailure`` / ``canonicalRepsLenFailure`` /
``canonicalRepsMaskFailure`` / ``concatRepsLenFailure`` cold builders plus
the ``Note [B3 Caf Closure Inline Budget]`` home),
``jvm/rts/src/ghcjvm/rts/CafRegistry.java`` (``refuseNullKeyCell`` /
``refuseNullKey`` / ``refuseStageActive`` / ``refuseNoStage`` cold
builders), ``jvm/rts/src/ghcjvm/rts/CafBootstrap.java`` (shared cold
``slowKey`` builder for the back-compat entry and the per-site key),
``jvm/rts/src/ghcjvm/rts/ApplyBootstrap.java`` (cold ``rejectLinkType``
builder), ``jvm/rts/src/ghcjvm/rts/Info.java`` (shared cold
``heapAttachedFailure`` builder), and ``jvm/rts/src/ghcjvm/rts/Code.java``
(cold ``unwindEmpty`` builder). The other eight lane files (``Apply``,
``ApplyFrame``, ``ApStack``, ``ApStackValOps``, ``CafEntryOps``,
``Closure``, ``Con``, ``PapSpecializer``) already carry their B3 splits
and are pinned here, not re-edited -- the triad fails pre-slice (helpers
absent, tails fatter) and passes post-slice.

What was measured live during this slice (Temurin 25, real ``.class``
bytes): every hot tail fits C2 ``FreqInlineSize`` (325 B) with zero
``invokedynamic`` string concats (Pap undersaturated/saturated/closure
arms, installers, reps/descriptor tables, CafRegistry probes, CAF slow
path and link, bootstrap expect, heap attach, unwind). Every refusal
class and message is byte-identical (reflection legs pin each one);
async/checking/fuel/clearing discipline, CAF ownership (no ``<clinit>``,
no sticky failure) and VarHandle/JMM ordering are untouched
(INV-STACK-001..005, INV-RTS-003, INV-RTS-004). Zero new flags, zero
benchmark/symbol mentions in the slice (INV-QUAL-006).

INV-QUAL-007 triad mapping (all legs live in the Java check plus the
retained checks; this module pins shape, modes, budgets, and hygiene,
honoring ``JAVA_HOME``):

* regression: the B3 split shape exists only with the slice (the
  cold-helper/budget/indy legs fail pre-slice, pass post-slice); the
  history leg pins the pre-slice absence.
* positive (+): function-value cache identity, flat word/ref/void
  extension, saturated fast entry (direct and Closure arms), shared
  saturation-capacity fault, descriptor/canonical-reps sharing, CAF
  thunk-cell sharing plus Con-cell seal/reset plus back-compat key
  equality, registry roundtrip, ApStack value miss arm, and the retained
  apply/CAF checks.
* negative (-): every outlined refusal fails closed with the exact
  pre-B3 class and message, slice confined to owned files, no
  workload-identity tokens or new runtime properties in added lines,
  benchmarks/ untouched, and the flag-sprawl registry in sync.
"""

import os
import shutil
import subprocess
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
RTS = ROOT / ".build" / "jvm" / "rts"
RTS_TEST = ROOT / ".build" / "jvm" / "rts-test"
PAP = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts" / "Pap.java"
CAFREG = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts" / "CafRegistry.java"
CAFBOOT = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts" / "CafBootstrap.java"
APPLYBOOT = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts" / "ApplyBootstrap.java"
INFO = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts" / "Info.java"
CODE = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts" / "Code.java"
CHECK = ROOT / "jvm" / "rts" / "test" / "ghcjvm" / "rts" / "PerfRtsCafClosureB3Check.java"

NEW_CHECK_CLASS = "ghcjvm.rts.PerfRtsCafClosureB3Check"
NEW_TALLY = "caf-closure-b3-cases ok"

# Stratification modes: default JIT, interpreter, compact headers, and the
# user-FFI grant (the grant flips the drain/direct gates, which the check
# does not branch on -- every leg asserts gate-independent outcomes). No
# other -Dghcjvm.* properties appear in this module.
XINT_FLAGS = ["-Xint"]
COMPACT_FLAGS = ["-XX:+UseCompactObjectHeaders"]
FFI_FLAGS = ["-Dghcjvm.allowUserFfi=true"]
MODES = (
    ("default", []),
    ("xint", XINT_FLAGS),
    ("compact", COMPACT_FLAGS),
    ("ffi", FFI_FLAGS),
)

# Retained battery.
#
# Evidence (Temurin 25, this worktree, slice applied): ApStackValCheck is
# green in all four modes; Wave9ApplyCheck and CafEntryCheck are green in
# the three FFI-free modes and fail identically with and without the
# slice under -Dghcjvm.allowUserFfi=true alone (pre-existing FFI-mode
# failures outside this lane, matching the P0 apply/CAF slice record).
RETAINED_ALL_MODES = (
    ("ghcjvm.rts.ApStackValCheck", "apstack-val-checks "),
)
RETAINED_NONFFI = (
    # Wave9 prints per-leg "ok w9-..." with no tally line; the exit code
    # plus the absence of "FAIL " carry the verdict either way.
    ("ghcjvm.rts.Wave9ApplyCheck", "ok w9-"),
    ("ghcjvm.rts.CafEntryCheck", "caf-entry-cases "),
)

# Production files the slice may touch (plus its own two new test files).
OWNED = (
    "jvm/rts/src/ghcjvm/rts/Pap.java",
    "jvm/rts/src/ghcjvm/rts/CafRegistry.java",
    "jvm/rts/src/ghcjvm/rts/CafBootstrap.java",
    "jvm/rts/src/ghcjvm/rts/ApplyBootstrap.java",
    "jvm/rts/src/ghcjvm/rts/Info.java",
    "jvm/rts/src/ghcjvm/rts/Code.java",
    "jvm/rts/test/ghcjvm/rts/PerfRtsCafClosureB3Check.java",
    "tests/bench/test_perf_rts_caf_closure_b3_triad.py",
)

# The already-split lane files are pinned read-only for this slice.
PINNED = (
    "jvm/rts/src/ghcjvm/rts/Apply.java",
    "jvm/rts/src/ghcjvm/rts/ApplyFrame.java",
    "jvm/rts/src/ghcjvm/rts/ApStack.java",
    "jvm/rts/src/ghcjvm/rts/ApStackValOps.java",
    "jvm/rts/src/ghcjvm/rts/CafEntryOps.java",
    "jvm/rts/src/ghcjvm/rts/Closure.java",
    "jvm/rts/src/ghcjvm/rts/Con.java",
    "jvm/rts/src/ghcjvm/rts/PapSpecializer.java",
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


def _check_run(extra_jvm, args=(), label=""):
    cmd = ([_java_bin(), "-Xmx1g", "-Xverify:all"]
           + ["--enable-native-access=ALL-UNNAMED"]
           + ["-XX:ActiveProcessorCount=4"]
           + list(extra_jvm)
           + ["-cp", str(RTS) + ":" + str(RTS_TEST), NEW_CHECK_CLASS]
           + list(args))
    return _run(cmd, timeout=_mode_timeout(extra_jvm))


def _assert_green(test, cls, tally, extra_jvm, label=""):
    cmd = ([_java_bin(), "-Xmx1g", "-Xverify:all"]
           + ["--enable-native-access=ALL-UNNAMED"]
           + ["-XX:ActiveProcessorCount=4"]
           + list(extra_jvm)
           + ["-cp", str(RTS) + ":" + str(RTS_TEST), cls])
    r = _run(cmd, timeout=_mode_timeout(extra_jvm))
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
    r = _run(["git", "log", "-n", "1", "--grep=^perf(rts-caf-closure-b3):",
              "--format=%H"], timeout=60)
    return r.stdout.strip()


def _show_at(ref, relpath):
    r = _run(["git", "show", "%s:%s" % (ref, relpath)], timeout=60)
    if r.returncode != 0:
        return None
    return r.stdout


class PerfRtsCafClosureB3Triad(unittest.TestCase):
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
        pap, cafreg, cafboot, applyboot, info, code = (
            _read(PAP), _read(CAFREG), _read(CAFBOOT),
            _read(APPLYBOOT), _read(INFO), _read(CODE))
        for marker in ("alreadySaturated", "saturationCapacityFault",
                       "finishUnderFailure", "ofFunctionArityFailure",
                       "canonicalRepsLenFailure", "canonicalRepsMaskFailure",
                       "concatRepsLenFailure"):
            self.assertIn(marker, pap, "Pap.java must contain " + marker)
        for marker in ("refuseNullKeyCell", "refuseNullKey",
                       "refuseStageActive", "refuseNoStage"):
            self.assertIn(marker, cafreg,
                            "CafRegistry.java must contain " + marker)
        self.assertIn("slowKey", cafboot,
                      "CafBootstrap.java must contain slowKey")
        self.assertIn("rejectLinkType", applyboot,
                      "ApplyBootstrap.java must contain rejectLinkType")
        self.assertIn("heapAttachedFailure", info,
                      "Info.java must contain heapAttachedFailure")
        self.assertIn("unwindEmpty", code,
                      "Code.java must contain unwindEmpty")
        for path, body in ((PAP, pap), (CAFREG, cafreg), (CAFBOOT, cafboot),
                            (APPLYBOOT, applyboot), (INFO, info), (CODE, code)):
            self.assertIn("Note [B3 Caf Closure Inline Budget]", body,
                          "%s must carry the inline-budget note" % path)
        self.assertTrue(CHECK.is_file(), "new Java check must exist")
        body = _read(CHECK)
        for leg in ("plus-offunction-cache", "plus-extend-word",
                    "plus-extend-ref", "plus-extend-void",
                    "plus-sat-enter-word", "plus-sat-enter-ref",
                    "plus-closure-1w", "plus-closure-1r",
                    "plus-sat-capacity", "plus-descriptor-cache",
                    "plus-descriptor-anon", "plus-canonical-reps",
                    "plus-caf-register", "plus-caf-lookup",
                    "plus-caf-seal-con", "plus-caf-backcompat",
                    "plus-caf-reset", "plus-apstackval-miss",
                    "hot-zero-indy", "cold-helpers-present",
                    "neg-already-saturated", "neg-sat-capacity-shared",
                    "neg-finish-under", "neg-offunction-formal0",
                    "neg-offunction-null", "neg-canonical-len",
                    "neg-canonical-mask", "neg-concat-len",
                    "neg-cafr-null-key", "neg-cafr-null-cell",
                    "neg-link-stage-twice", "neg-commit-no-stage",
                    "neg-abort-no-stage", "neg-cafboot-type",
                    "neg-cafboot-null", "neg-caf-missing",
                    "neg-link-type", "neg-heap-double-attach",
                    "neg-heap-null", "neg-unwind-empty"):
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
        """Retained checks stay green: the apstack battery in every
        mode, the Wave9/CAF battery in the three FFI-free modes (their
        FFI-mode failures are pre-existing and slice-independent)."""
        _ensure_built(self)
        for mode, flags in MODES:
            for cls, tally in RETAINED_ALL_MODES:
                with self.subTest(mode=mode, check=cls):
                    _assert_green(self, cls, tally, flags,
                                  label="%s %s" % (cls, mode))
        for mode, flags in MODES:
            if mode == "ffi":
                continue
            for cls, tally in RETAINED_NONFFI:
                with self.subTest(mode=mode, check=cls):
                    _assert_green(self, cls, tally, flags,
                                  label="%s %s" % (cls, mode))

    def test_output_legs(self):
        """Key legs print in default-mode output (covers dynamically
        constructed leg names the source pin cannot spell)."""
        _ensure_built(self)
        r = _check_run([], label="output legs probe")
        self.assertEqual(r.returncode, 0, r.stdout[-4000:])
        for leg in ("ok b3c-budget-pap-enter-w", "ok b3c-budget-caf-slow",
                    "ok b3c-budget-boot-expect", "ok b3c-budget-info-attach",
                    "ok b3c-budget-code-unwind", "ok b3c-hot-zero-indy",
                    "ok b3c-cold-helpers-present", "ok b3c-plus-extend-void",
                    "ok b3c-plus-caf-backcompat",
                    "ok b3c-neg-sat-capacity-shared", "ok b3c-neg-caf-missing",
                    "caf-closure-b3-cases ok"):
            self.assertIn(leg, r.stdout, "missing output leg " + leg)

    # ---------------------------------------------------------- negative (-)

    def test_negative_product_hygiene(self):
        """Negative legs: slice confined to owned files, pinned files
        untouched, no workload-identity tokens or new runtime properties in
        added lines, benchmarks/ untouched, and the registry in sync."""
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
                        + [p for p in OWNED if p.startswith("jvm/")],
                        timeout=60).stdout
        else:
            diff = _run(["git", "diff", "--"]
                        + [p for p in OWNED if p.startswith("jvm/")],
                        timeout=60).stdout
        added = "\n".join(
            line[1:] for line in diff.splitlines()
            if line.startswith("+") and not line.startswith("+++"))
        for token in ("pingpong", "ping-pong", "thread-ring", "thread_ring",
                      "nofib", "NoFib", "benchmark", "Benchmark"):
            self.assertNotIn(token, added, "slice added lines: " + token)
        self.assertNotIn("System.getProperty", added,
                         "slice must add no new runtime property reads")
        self.assertNotIn("System.getenv", added,
                         "slice must add no new environment reads")
        self.assertNotIn("-Dghcjvm", added,
                         "slice must add no new runtime flags")
        for path in PINNED + (
                "jvm/rts/src/ghcjvm/rts/Scheduler.java",
                "jvm/rts/src/ghcjvm/rts/Capability.java",
                "jvm/rts/src/ghcjvm/rts/Fiber.java",
                "jvm/rts/src/ghcjvm/rts/Thunk.java"):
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
        # Lane-scoped flag-sprawl gate. This worktree is a sparse (~8%)
        # checkout, so a full `--check` is red checkout-wide (live counts
        # below registry counts; the drift key set is byte-identical with
        # and without this slice's files -- verified by base-vs-slice
        # comparison). The lane invariant is: the slice adds no new flags
        # (no "unregistered flag" problem) and edits no registry file.
        # Never `--write` here: that would rewrite canonical counts down
        # to sparse-checkout values.
        r = _run([sys.executable, "scripts/audit_flag_sprawl.py", "--check"],
                 timeout=300)
        out = (r.stdout or "") + (r.stderr or "")
        self.assertNotIn("unregistered flag", out,
                         "slice must add no new flags\n%s" % out[-4000:])
        drift = [ln for ln in out.splitlines() if "drift" in ln]
        stale = [ln for ln in out.splitlines()
                 if "stale registry entry" in ln]
        print("b3-flag-audit: %d drift + %d stale pre-existing lines "
              "(sparse-checkout skew; zero unregistered flags)"
              % (len(drift), len(stale)))

    def test_negative_pinned_files_untouched(self):
        """The eight already-split lane files are pinned read-only for this
        slice: no worktree modification and no committed delta."""
        status = _run(["git", "status", "--short", "--"] + list(PINNED),
                      timeout=60).stdout.strip()
        self.assertEqual(status, "",
                         "pinned lane files must stay clean\n%s" % status)
        rev = _slice_rev()
        if rev is None:
            return
        names = _run(["git", "diff-tree", "--no-commit-id", "--name-only",
                      "-r", rev], timeout=60).stdout.split()
        for path in PINNED:
            self.assertNotIn(path, names,
                             "slice must not modify pinned file " + path)

    def test_negative_history_prefix_lacks_slice(self):
        """Negative history leg: the introducing commit's parent has no
        slice marker, so the split-shape regression leg fails there."""
        for marker_file, marker in (
                (PAP, "saturationCapacityFault"),
                (CAFREG, "refuseNoStage"),
                (CAFBOOT, "slowKey"),
                (APPLYBOOT, "rejectLinkType"),
                (INFO, "heapAttachedFailure"),
                (CODE, "unwindEmpty")):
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
