#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P0 RTS signal-handling/bound-task/blocker/timer/top-handler hot-path B3 triad.

The slice (only ``SignalIngressDrain.java`` and ``SignalHandlerStore.java``
change, plus the new Java check) moves cold error/message assembly,
diagnostic throws, and the native poll/read body verbatim out of the hot
entries so every owned method fits C2 ``FreqInlineSize`` (325 B, real
``.class`` bytes) with zero string concatenation on the hot entries; the
non-delivered ingress outcomes share one empty payload array instead of a
per-drain ``new byte[0]``; the store refusals move to cold builders over the
retained single bound load. CString
scan/copy, Delay, and BoundTask transitions were already in B3 shape and are
pinned unchanged (``SignalInstallOps.installNullMask`` keeps its inline
refusals by design: its committed surface test pins a single-method shape,
and at 169 B it is already under budget).

Pure code motion plus two buffer cuts: same signal/errno/install/store/
bound-task/timer/top-handler contracts, same self-pipe discipline, same
slot/phase/epoch transfer semantics, same verdict matrices
(INV-RTS-001..004, INV-FFI-001/002, INV-STACK-001..005). Zero new flags,
zero benchmark, symbol, or posture special-casing (INV-QUAL-006).

What was measured live during this slice (Temurin 25, real ``.class``
bytes):

* every owned method is at most 244 B (worst: ``KillThreadOps``
  ``killThread`` at 244 B); the one pre-slice OVER method
  (``SignalIngressDrain`` ``drain`` at 518 B) is small now.
* every hot entry carries zero ``makeConcat`` in its own bytecode; the
  refusal text lives in the cold helpers the size oracle pins.
* verdict/store/probe fast paths allocate nothing steady-state; the
  non-delivered ingress outcomes share one payload array.

INV-QUAL-007 triad mapping (all legs live in this module plus the Java
check; the Java legs run whenever a JDK is present, honoring
``JAVA_HOME``):

* regression: the B3 outline shape exists only with the slice
  (reflective + source-shape legs fail pre-slice, verified against
  ``git show HEAD`` without stashing); every owned method stays under
  C2 ``FreqInlineSize`` (325 B); every hot entry stays concatenation
  free; the verdict/store/probe fast paths allocate nothing.
* positive (+): valid general behavior that must stay green - the delay
  ceilings (including the overflow boundary), CString scan/copy
  byte-identity, the store constants and round-trip, the slot transfer
  lifecycle, eligibility/search verdicts, budget charging, park
  classification, virtual timer arm/fire/cancel, the handler-table shared
  winner, top-handler rendering, the stop-frame cache, bound-thread
  identity, and the retained signal/bound/delay/timer checks on all four
  JVM modes.
* negative (-): fail-closed behavior - null/out-of-range/foreign/pure-profile
  refusals on every owned entry (delay, install, store, ingress, transfer,
  budget, park, timer, shared, top-handler, belch, kill, strerror, terminal,
  libdw), no new runtime properties, owned files untouched outside the slice,
  and the slice confined to its owned files.
"""

from __future__ import annotations

import os
import re
import shutil
import subprocess
import unittest

ROOT = os.path.abspath(os.path.join(os.path.dirname(os.path.abspath(__file__)), "..", ".."))
RTS = os.path.join(ROOT, ".build", "jvm", "rts")
RTS_TEST = os.path.join(ROOT, ".build", "jvm", "rts-test")
CHECK = os.path.join(
    ROOT, "jvm", "rts", "test", "ghcjvm", "rts", "PerfRtsSignalsConcB3Check.java")

NEW_CHECK_CLASS = "ghcjvm.rts.PerfRtsSignalsConcB3Check"

OWNED = (
    "jvm/rts/src/ghcjvm/rts/Blocker.java",
    "jvm/rts/src/ghcjvm/rts/BoundTask.java",
    "jvm/rts/src/ghcjvm/rts/BoundTaskEligibility.java",
    "jvm/rts/src/ghcjvm/rts/BoundTaskHelper.java",
    "jvm/rts/src/ghcjvm/rts/BoundTaskPark.java",
    "jvm/rts/src/ghcjvm/rts/BoundThread.java",
    "jvm/rts/src/ghcjvm/rts/CStringOps.java",
    "jvm/rts/src/ghcjvm/rts/Delay.java",
    "jvm/rts/src/ghcjvm/rts/ErrorBelchOps.java",
    "jvm/rts/src/ghcjvm/rts/KillThreadOps.java",
    "jvm/rts/src/ghcjvm/rts/LibdwDisabled.java",
    "jvm/rts/src/ghcjvm/rts/SignalHandlerStore.java",
    "jvm/rts/src/ghcjvm/rts/SignalIngressDrain.java",
    "jvm/rts/src/ghcjvm/rts/SignalInstallOps.java",
    "jvm/rts/src/ghcjvm/rts/SignalSharedCaf.java",
    "jvm/rts/src/ghcjvm/rts/SignalTerminal.java",
    "jvm/rts/src/ghcjvm/rts/Stop.java",
    "jvm/rts/src/ghcjvm/rts/StrerrorOps.java",
    "jvm/rts/src/ghcjvm/rts/TimerService.java",
    "jvm/rts/src/ghcjvm/rts/TopHandler.java",
    "jvm/rts/src/ghcjvm/rts/TopHandlerOps.java",
)

# Only these two owned files change in this slice (the other nineteen
# already fit the budget with zero hot-path concatenation and stay
# untouched; installNullMask keeps its inline refusals under its
# committed single-method surface pin).
CHANGED = (
    "jvm/rts/src/ghcjvm/rts/SignalHandlerStore.java",
    "jvm/rts/src/ghcjvm/rts/SignalIngressDrain.java",
)

ALLOWED_FILES = frozenset(set(OWNED) | set(CHANGED) | {
    "jvm/rts/test/ghcjvm/rts/PerfRtsSignalsConcB3Check.java",
    "tests/bench/test_perf_rts_signals_conc_b3_triad.py",
})

# Retained neighbor checks (all carry their own mains and pass on the
# pristine tree in this JDK; SignalInstallOpsCheck pins the
# single-method surface this slice deliberately preserves).
NEIGHBORS_DEFAULT = (
    "ghcjvm.rts.BoundTaskCheck",
    "ghcjvm.rts.BoundTaskParkCheck",
    "ghcjvm.rts.CStringLengthCheck",
    "ghcjvm.rts.DelayCheck",
    "ghcjvm.rts.ErrorBelchOpsCheck",
    "ghcjvm.rts.KillThreadCheck",
    "ghcjvm.rts.LibdwDisabledCheck",
    "ghcjvm.rts.SignalInstallOpsCheck",
    "ghcjvm.rts.SignalSharedCafCheck",
    "ghcjvm.rts.SignalStoreCheck",
    "ghcjvm.rts.SignalTerminalCheck",
    "ghcjvm.rts.StrerrorCheck",
    "ghcjvm.rts.StrerrorReqCheck",
    "ghcjvm.rts.StrerrorSpanCheck",
    "ghcjvm.rts.TimerBlockerCheck",
)

# Four JVM modes for the retained-check verification.
MODES = {
    "default": [],
    "xint": ["-Xint", "-Xverify:all"],
    "tier1": ["-XX:TieredStopAtLevel=1"],
    "compact": ["-XX:+UseCompactObjectHeaders"],
}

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


def _show_at(ref, path):
    rel = os.path.relpath(path, ROOT)
    try:
        r = subprocess.run(
            ["git", "show", "%s:%s" % (ref, rel)],
            stdout=subprocess.PIPE, stderr=subprocess.DEVNULL,
            cwd=ROOT, check=False, timeout=60)
    except subprocess.TimeoutExpired:
        return None
    if r.returncode != 0:
        return None
    return r.stdout.decode("utf-8", "replace")


def _method_region(src, sig):
    """Slice the method starting at ``sig`` through its closing brace."""
    start = src.find(sig)
    if start < 0:
        return None
    depth = 0
    seen = False
    for i in range(start, len(src)):
        ch = src[i]
        if ch == "{":
            depth += 1
            seen = True
        elif ch == "}":
            depth -= 1
            if seen and depth == 0:
                return src[start:i + 1]
    return None


def _baseline_parent(marker, path):
    """Pristine baseline for ``marker``: HEAD when HEAD lacks the marker
    (the uncommitted-slice case; avoids pickaxe quirks when history
    mentions the marker elsewhere), else the parent of the commit that
    introduced it."""
    head_src = _show_at("HEAD", path)
    if head_src is not None and marker not in head_src:
        return "HEAD"
    rel = os.path.relpath(path, ROOT)
    r = subprocess.run(
        ["git", "log", "--format=%H", "-S", marker, "--", rel],
        stdout=subprocess.PIPE, stderr=subprocess.DEVNULL,
        cwd=ROOT, check=False, text=True, timeout=60)
    commits = [c for c in (r.stdout or "").split() if c] if r.returncode == 0 else []
    if not commits:
        return "HEAD"
    intro = commits[-1]
    p = subprocess.run(
        ["git", "log", "--format=%P", "-1", intro],
        stdout=subprocess.PIPE, stderr=subprocess.DEVNULL,
        cwd=ROOT, check=False, text=True, timeout=60)
    parents = (p.stdout or "").split() if p.returncode == 0 else []
    return parents[0] if parents else "HEAD"


def _tally_ok(text, tally):
    return ("FAIL " not in text) and (tally in text)


def _git_scoped(*args, timeout=60):
    r = subprocess.run(
        ["git"] + list(args),
        stdout=subprocess.PIPE, stderr=subprocess.DEVNULL,
        cwd=ROOT, check=False, text=True, timeout=timeout)
    if r.returncode != 0:
        raise AssertionError("git %s failed" % " ".join(args))
    return r.stdout


class PerfRtsSignalsConcB3Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        jb = _java_bin()
        r = _run([jb, "-version"], timeout=60)
        v = r.stdout or ""
        if "25" not in v:
            raise unittest.SkipTest(
                "JDK 25 required, saw: %s" % v.strip().splitlines()[:2])
        if not (os.path.isdir(RTS) and os.path.isdir(RTS_TEST)):
            raise unittest.SkipTest("rts build outputs missing; run make first")

    def _check(self, extra_jvm_flags, cls, args=(), label="", timeout=600):
        cmd = ([_java_bin(), "-Xmx1g", "-Xverify:all"]
               + ["--enable-native-access=ALL-UNNAMED"]
               + extra_jvm_flags
               + ["-cp", RTS + ":" + RTS_TEST, cls]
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
        """Regression leg 1 (fails pre-slice): the B3 outline shape and the
        new check exist only with the slice."""
        drain = _read(os.path.join(
            ROOT, "jvm/rts/src/ghcjvm/rts/SignalIngressDrain.java"))
        self.assertIn("See Note [B3 Signals Conc Inline Budget]", drain,
                      "SignalIngressDrain.java must carry the B3 note")
        for marker in ("refuseNoProfile", "refuseBadMaxBytes", "refuseNonOwner",
                       "refuseInFlight", "drainNative", "pollOnce", "readReady",
                       "refuseForeignOwner", "unknownOsEagain", "EMPTY_BYTES"):
            self.assertIn(marker, drain,
                          "SignalIngressDrain.java must contain " + marker)
        store = _read(os.path.join(
            ROOT, "jvm/rts/src/ghcjvm/rts/SignalHandlerStore.java"))
        for marker in ("refuseUnknownOs", "refuseSig", "refuseSpi",
                       "int bound = nsig();"):
            self.assertIn(marker, store,
                          "SignalHandlerStore.java must contain " + marker)
        # installNullMask keeps its committed single-method surface: no
        # cold builders may be added there.
        install = _read(os.path.join(
            ROOT, "jvm/rts/src/ghcjvm/rts/SignalInstallOps.java"))
        for marker in ("refuseSigRange", "refuseSpiRange", "refuseMaskShape",
                       "refuseMaskToken"):
            self.assertNotIn(marker, install,
                             "SignalInstallOps.java must not gain " + marker)
        self.assertTrue(os.path.isfile(CHECK), "new Java check must exist")
        body = _read(CHECK)
        # Leg-name stems the Java check emits, quoted as they appear
        # verbatim in source (the "b3-" prefix and "shape-"/"pos-"/"neg-"
        # family prefixes are interpolated at runtime).
        for leg in ('"budget-all-under-325"', '"concat-free-"',
                    '"drain-native"', '"shape-shared-empty"',
                    '"shape-empty-shared"', '"zeroalloc-bound-verdict"',
                    '"pos-delay-max-never-early"', '"pos-park-live"',
                    '"pos-store-roundtrip"', '"pos-timer-fired"',
                    '"neg-drain-pure"', '"neg-store-untouched"',
                    '"neg-ingress-foreign"', '"neg-timer-real-advance"',
                    '"neg-terminal-pure"', '"neg-libdw-sibling"'):
            self.assertIn(leg, body, "new check must pin " + leg)
        # Concat-oracle rows: the exact hot entries the check pins.
        for row in ('{"ghcjvm.rts.SignalIngressDrain", "drain"}',
                    '{"ghcjvm.rts.SignalIngressDrain", "claimOwner"}',
                    '{"ghcjvm.rts.BoundTaskEligibility", "search"}',
                    '{"ghcjvm.rts.BoundTaskPark", "classify"}',
                    '{"ghcjvm.rts.Delay", "delayUs"}',
                    '{"ghcjvm.rts.SignalHandlerStore", "record"}',
                    '{"ghcjvm.rts.TimerService", "hasDueFast"}',
                    '{"ghcjvm.rts.TopHandler", "report"}',
                    '{"ghcjvm.rts.CStringOps", "strlen"}'):
            self.assertIn(row, body, "new check must pin hot entry " + row)

    def test_source_shape_ab_vs_pristine(self):
        """Deterministic before/after: the pristine tree carries the drain
        guards and the outcome bytes inline; the slice moves each behind a
        cold helper (no stash used)."""
        drain_path = os.path.join(
            ROOT, "jvm/rts/src/ghcjvm/rts/SignalIngressDrain.java")
        ref = _baseline_parent("drainNative", drain_path)
        old = _show_at(ref, drain_path)
        if old is None:
            self.skipTest("no baseline bytes available")
        new = _read(drain_path)
        self.assertNotIn("drainNative", old,
                         "pristine tree has no drain-native helper")
        self.assertIn("return drainNative(binding, want);", new)
        self.assertNotIn("EMPTY_BYTES", old,
                         "pristine outcomes allocate per drain")
        old_empty = _method_region(old, "static Outcome empty()")
        new_empty = _method_region(new, "static Outcome empty()")
        self.assertIsNotNone(old_empty)
        self.assertIsNotNone(new_empty)
        self.assertIn("new byte[0]", old_empty,
                      "pristine empty outcome allocates")
        self.assertNotIn("new byte[0]", new_empty,
                         "new empty outcome shares the payload")
        self.assertIn("EMPTY_BYTES", new_empty)
        old_drain = _method_region(old, "public static Outcome drain(int maxBytes)")
        new_drain = _method_region(new, "public static Outcome drain(int maxBytes)")
        self.assertIsNotNone(old_drain)
        self.assertIsNotNone(new_drain)
        self.assertIn("pure profile has no libc binding", old_drain,
                      "pristine drain refuses inline")
        self.assertNotIn("pure profile has no libc binding", new_drain,
                         "new drain refuses behind the helper")
        self.assertIn("throw refuseNoProfile();", new_drain)

        store_path = os.path.join(
            ROOT, "jvm/rts/src/ghcjvm/rts/SignalHandlerStore.java")
        ref_s = _baseline_parent("refuseSig(", store_path)
        old_s = _show_at(ref_s, store_path)
        if old_s is None:
            self.skipTest("no baseline bytes available")
        new_s = _read(store_path)
        for helper in ("refuseSig(", "refuseSpi(", "refuseUnknownOs("):
            self.assertNotIn(helper, old_s,
                             "pristine tree has no " + helper + " helper")
            self.assertIn(helper, new_s)
        self.assertIn("throw refuseSig(what, sig, bound);", new_s)
        self.assertIn("throw refuseSpi(what, spi);", new_s)
        self.assertIn("throw refuseUnknownOs(os);", new_s)
        old_check = _method_region(old_s, "private static void checkSig(")
        new_check = _method_region(new_s, "private static void checkSig(")
        self.assertIsNotNone(old_check)
        self.assertIsNotNone(new_check)
        self.assertIn('"REFUSED: SignalHandlerStore " + what + " signo "',
                      old_check, "pristine checkSig refuses inline")
        self.assertNotIn('"REFUSED: SignalHandlerStore " + what + " signo "',
                         new_check, "new checkSig refuses behind the helper")
        self.assertIn("throw refuseSig(what, sig, bound);", new_check)

    def test_positive_checks_default_flags(self):
        """Positive legs, default flags: the full B3 triad plus retained
        signal/bound/delay/timer checks."""
        r = self._check([], NEW_CHECK_CLASS,
                        label=r"PerfRtsSignalsConcB3Check default flags")
        self.assertTrue(
            _tally_ok(r.stdout, "perf-rts-signals-conc-b3-cases ok"),
            "new check must pass default flags\n%s" % r.stdout[-4000:])
        for cls in NEIGHBORS_DEFAULT:
            r = self._check([], cls, label=cls)
            self.assertNotIn("FAIL ", r.stdout, "%s printed FAIL" % cls)

    def test_positive_checks_all_modes(self):
        """Positive legs, all four JVM modes: the new check stays green
        under -Xint, TieredStopAtLevel=1, and compact headers."""
        for mode, flags in MODES.items():
            r = self._check(flags, NEW_CHECK_CLASS,
                            label=r"PerfRtsSignalsConcB3Check %s" % mode,
                            timeout=900)
            self.assertTrue(
                _tally_ok(r.stdout, "perf-rts-signals-conc-b3-cases ok"),
                "new check must pass %s flags\n%s" % (mode, r.stdout[-4000:]))

    def test_neighbors_all_modes(self):
        """Retained signal/bound/delay/timer checks across default JIT,
        -Xint -Xverify:all, TieredStopAtLevel=1, and compact headers."""
        core = (
            "ghcjvm.rts.BoundTaskCheck",
            "ghcjvm.rts.BoundTaskParkCheck",
            "ghcjvm.rts.DelayCheck",
            "ghcjvm.rts.SignalStoreCheck",
            "ghcjvm.rts.SignalInstallOpsCheck",
            "ghcjvm.rts.TimerBlockerCheck",
            "ghcjvm.rts.StrerrorCheck",
        )
        for mode, flags in MODES.items():
            for cls in core:
                r = self._check(flags, cls, label="%s %s" % (cls, mode),
                                timeout=900)
                self.assertNotIn("FAIL ", r.stdout, "%s printed FAIL on %s"
                                 % (cls, mode))

    # ---------------------------------------------------------- negative

    def test_no_new_flags(self):
        """Zero new flags: every System property key read by the slice or
        the new check already exists in HEAD; added lines set no
        properties and name no new -D keys. Scoped to slice sources
        (never the triad itself)."""
        key_re = re.compile(r'System\.(?:get|set|clear)Property\s*\(\s*"([^"]+)"')
        head_keys: set[str] = set()
        new_keys: set[str] = set()
        for rel in list(OWNED) + [
                "jvm/rts/test/ghcjvm/rts/PerfRtsSignalsConcB3Check.java"]:
            path = os.path.join(ROOT, rel)
            new_src = _read(path) if os.path.isfile(path) else ""
            new_keys |= set(key_re.findall(new_src))
            old_src = _show_at("HEAD", path) or ""
            head_keys |= set(key_re.findall(old_src))
        extra = new_keys - head_keys - {"os.name", "java.home", "java.class.path"}
        self.assertEqual(extra, set(), "new property keys: %s" % sorted(extra))
        diff = _git_scoped("diff", "--unified=0", "--",
                           *list(OWNED),
                           "jvm/rts/test/ghcjvm/rts/PerfRtsSignalsConcB3Check.java")
        added = "\n".join(
            line[1:] for line in diff.splitlines()
            if line.startswith("+") and not line.startswith("+++"))
        self.assertNotIn("System.setProperty", added,
                         "added lines must not set properties")
        self.assertNotIn("System.clearProperty", added,
                         "added lines must not clear properties")
        added_keys = set(key_re.findall(added))
        added_extra = added_keys - head_keys - {"os.name", "java.home",
                                                "java.class.path"}
        self.assertEqual(added_extra, set(),
                         "added lines read new property keys: %s"
                         % sorted(added_extra))
        for m in re.finditer(r"-Dghcjvm\.[A-Za-z0-9_.]+", added):
            self.fail("added lines name a new -D key: %s" % m.group(0))

    def test_no_workload_special_casing(self):
        """INV-QUAL-006: added lines carry no benchmark, symbol, or posture
        special-casing. Scoped to slice sources (never the triad itself)."""
        diff = _git_scoped("diff", "--unified=0", "--",
                           *list(OWNED),
                           "jvm/rts/test/ghcjvm/rts/PerfRtsSignalsConcB3Check.java")
        added = "\n".join(
            line[1:] for line in diff.splitlines()
            if line.startswith("+") and not line.startswith("+++"))
        lowered = added.lower()
        for token in ("nofib", "benchmark", "criterion", "sun.misc.unsafe",
                      "workload", "benchmarks/suite"):
            self.assertNotIn(token, lowered,
                             "added lines must not mention " + token)
        # Symbol/shape special-casing: no benchmark-kernel names smuggled
        # in. `tak` matches word-wise only: English prose ("takes", "task",
        # "mistake") is not a kernel reference.
        for token in ("spectral", "fibheaps", "nofib"):
            self.assertNotIn(token, lowered,
                             "added lines must not special-case " + token)
        self.assertIsNone(re.search(r"\btak\b", lowered),
                          "added lines must not special-case tak")

    def test_slice_confinement(self):
        """The slice touches only its owned files plus the two new files;
        no scheduler, capability, disposition, or benchmark files move."""
        # Scoped status (never a bare unscoped `git status`): untracked
        # names under the source trees must be exactly the two new files.
        out = _git_scoped("status", "--short", "--untracked-files=all", "--",
                          "jvm", "tests", "scripts", "docs", "config", "Makefile")
        untracked = sorted(
            line.split()[-1] for line in out.splitlines()
            if line.startswith("??"))
        new_names = [p for p in ALLOWED_FILES
                     if p not in set(_git_scoped(
                         "ls-files", "--", "jvm", "tests").split())]
        self.assertEqual(sorted(untracked), sorted(new_names),
                         "untracked names: %s" % untracked)
        tracked = _git_scoped("diff", "--name-only", "--",
                              "jvm", "tests", "scripts", "docs", "config")
        tracked_names = set(t for t in tracked.split() if t)
        for name in tracked_names:
            self.assertIn(name, ALLOWED_FILES, "out-of-slice move: " + name)
        for banned in ("benchmarks/suite", "jvm/rts/src/ghcjvm/rts/Scheduler.java",
                       "jvm/rts/src/ghcjvm/rts/Capability.java",
                       "jvm/rts/src/ghcjvm/rts/PosixSignalOps.java",
                       "jvm/rts/src/ghcjvm/rts/PosixTermOps.java",
                       "jvm/rts/src/ghcjvm/rts/RaiseOps.java"):
            self.assertNotIn(banned, tracked, "banned path moved: " + banned)


if __name__ == "__main__":
    unittest.main()
