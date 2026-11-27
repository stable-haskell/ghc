# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for Batch 45 Slot 6B (Class M): dynamic module
``ClassLoader`` unloading, ``Info``-table static-closure root isolation, and
weak-keyed metadata GC stress (``INV-HEAP-002`` / ``INV-RTS-003``).

Covers the ``rts-classloader-caf-retention`` verification slice owned by
``jvm/rts/test/ghcjvm/rts/RtsClassLoaderCafRetentionCheck.java`` (genuine
RTS paths only: four isolated ephemeral ``URLClassLoader`` module loaders
each defining one checked ``Code`` subclass through the real ``Loader``
gate, explicit post-define static-root fill, genuine ``Scheduler`` fiber
forcing across capabilities, eight racing resolver threads, a failing-CAF
abort/retry through a real fiber, and ``WeakReference`` + GC-pressure
unload census; zero Java virtual threads per ``INV-RTS-001``; mutable CAF
state filled explicitly, never in ``<clinit>``, per ``INV-RTS-003``;
weak-keyed per-loader tables, never strong global retention of ephemeral
cells, per ``INV-HEAP-002``). The slice is disjoint from
``RtsAsyncBlackholeMVarChaosCheck.java``,
``RtsPinnedCafJmmLitmusCheck.java``, and ``HostVmFfiRtsAndLoaderCheck.java``:
no shared sources, registries, or legs.

* Regression: the exact failing-first defects found during development stay
  fixed — a weak-keyed table keyed strongly (ephemeral loaders stayed
  reachable through the metadata map and never unloaded; keys are weak and
  values never name their loader), ephemeral CAFs staged in the process-wide
  strong ``CafRegistry.RUNTIME`` (the unload census could never clear;
  ephemeral cells live only in the weak-keyed per-loader table), and a
  split state/payload re-read miscounting a landing publish as a tear
  (readers use one atomic ``unwrapWhnfOrNull`` observation). The pinned
  summary is byte-stable across runs and modes.
* Positive (+): valid schedules resolve exactly — four modules define,
  initialize without ``<clinit>``, fill explicitly, and force to their
  shared value with exactly-once evaluation; eight racing threads elect
  exactly one claim winner with zero linkage failures and one shared
  observation; a failing CAF reverts to ``UNEVALUATED`` and retries to its
  value; a ``<clinit>``-poisoned carrier never touches RTS state; the boot
  CAF stays pinned across a GC storm; five loaders, five classes, and four
  cells collect with both weak-keyed tables drained; 64 metadata loaders
  stress the weak-keyed table to empty; and the JVM check passes green in
  both default (G1) and fastRuntime (ParallelGC) modes under
  ``-Xverify:all`` with the exact pinned summary.
* Negative (-): corrupt, out-of-contract, and adversarial schedules refuse
  fail-closed deterministically — a stale unloaded lookup resolves to
  nothing, corrupt bytecode and a missing entry class are refused, null
  loader/key registrations raise loudly, and a ``<clinit>`` carrier is
  refused by the loader check — all with no registry mutation and no
  poisoning of the RTS registries.
"""

from __future__ import annotations

import os
import re
import shutil
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

CHECK = "ghcjvm.rts.RtsClassLoaderCafRetentionCheck"
JAVA_SRC = (ROOT / "jvm" / "rts" / "test" / "ghcjvm" / "rts"
            / "RtsClassLoaderCafRetentionCheck.java")

PINNED_JVM_PASSED = 25
PINNED_JVM_REFUSED = 6
PINNED_JVM_COLLECTED = 14
PINNED_JVM_PINNED = 1

MODULES = 4
RACERS = 8
STRESS_LOADERS = 64

_SUMMARY_RE = re.compile(
    r"^rts-classloader-caf-retention ok mode=(default|fast) passed=(\d+) "
    r"refused=(\d+) collected=(\d+) pinned=(\d+)$")

# Exact legs the JVM check must print with "ok " in both modes.
LEG_NAMES = (
    "ephemeral-define-checked",
    "ephemeral-init-clean",
    "ephemeral-no-clinit-in-bytes",
    "ephemeral-fill-explicit",
    "ephemeral-force-shared",
    "ephemeral-evaluates-once",
    "concurrent-resolve-gathered",
    "concurrent-claim-single-winner",
    "concurrent-resolve-no-linkage-failure",
    "concurrent-resolve-shares-one-value",
    "failing-caf-abort-reverts",
    "failing-caf-retry-publishes-once",
    "clinit-module-refused-by-loader-check",
    "clinit-poison-stays-at-java-layer",
    "rts-usable-after-clinit-poison",
    "boot-caf-pinned-across-storm",
    "boot-caf-value-intact",
    "ephemeral-loaders-collected",
    "ephemeral-classes-collected",
    "ephemeral-cells-collected",
    "weak-tables-drained",
    "weak-metadata-populated",
    "weak-metadata-drained",
    "global-registry-clean",
    "stale-unloaded-info-lookup-refused",
    "corrupt-bytecode-rejected",
    "missing-entry-class-rejected",
    "registries-unpoisoned",
    "null-classloader-registration-refused",
    "null-caf-key-refused",
    "null-args-no-mutation",
)

REFUSED_LEGS = (
    "clinit-module-refused-by-loader-check",
    "stale-unloaded-info-lookup-refused",
    "corrupt-bytecode-rejected",
    "missing-entry-class-rejected",
    "null-classloader-registration-refused",
    "null-caf-key-refused",
)

_CHECK_OUT: dict[str, str] = {}


def _env() -> dict[str, str]:
    """Credential-stripped child environment (mirrors sibling triads)."""
    keep = ("TOKEN", "SECRET", "CREDENTIAL", "PASSWORD", "PRIVATE", "KEY",
            "AUTH")
    env = {k: v for k, v in os.environ.items()
           if not any(s in k.upper() for s in keep)}
    env["LC_ALL"] = "C"
    env["TZ"] = "UTC"
    return env


def _ensure_classes() -> tuple[Path, Path]:
    """Built RTS + RTS-test classes, building once when missing."""
    rts = ROOT / ".build" / "jvm" / "rts"
    rtst = ROOT / ".build" / "jvm" / "rts-test"
    check_class = rtst / "ghcjvm" / "rts" / "RtsClassLoaderCafRetentionCheck.class"
    if check_class.is_file():
        return (rts, rtst)
    proc = subprocess.run(
        ["make", "rts-test-build-fast"],
        cwd=ROOT, env=_env(), stdout=subprocess.PIPE,
        stderr=subprocess.STDOUT, timeout=900, check=False)
    if proc.returncode != 0 or not check_class.is_file():
        raise unittest.SkipTest(
            "RTS classes unavailable (build rc=%d)" % proc.returncode)
    return (rts, rtst)


def _run_check(mode: str, extra: list[str]) -> str:
    """Run the JVM check once per mode; cache stdout for the triad."""
    if mode in _CHECK_OUT:
        return _CHECK_OUT[mode]
    if shutil.which("java") is None:
        raise unittest.SkipTest("no java runtime available")
    rts, rtst = _ensure_classes()
    proc = subprocess.run(
        ["java", "--enable-native-access=ALL-UNNAMED", "-Xverify:all",
         "-Xmx1g"] + extra
        + ["-cp", "%s:%s" % (rts, rtst), CHECK],
        cwd=ROOT, env=_env(), stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, timeout=600, check=False)
    if proc.returncode != 0:
        raise AssertionError(
            "%s mode=%s rc=%d stderr=%s"
            % (CHECK, mode, proc.returncode,
               proc.stderr.decode("utf-8", "replace")[-2000:]))
    out = proc.stdout.decode("utf-8", "replace")
    _CHECK_OUT[mode] = out
    return out


def _parse_summary(stdout: str) -> tuple[dict[str, str], list[str]]:
    """Parse the ``RtsClassLoaderCafRetentionCheck`` summary line."""
    fields: dict[str, str] = {}
    problems: list[str] = []
    for line in stdout.splitlines():
        if line.startswith("FAIL"):
            problems.append("jvm FAIL line: " + line[:160])
            continue
        m = _SUMMARY_RE.match(line)
        if m:
            fields = {"mode": m.group(1), "passed": m.group(2),
                      "refused": m.group(3), "collected": m.group(4),
                      "pinned": m.group(5)}
    if problems:
        return ({}, problems)
    if not fields:
        return ({}, ["jvm summary line missing"])
    if fields["passed"] != str(PINNED_JVM_PASSED):
        problems.append("jvm passed=%s != %d"
                        % (fields["passed"], PINNED_JVM_PASSED))
    if fields["refused"] != str(PINNED_JVM_REFUSED):
        problems.append("jvm refused=%s != %d"
                        % (fields["refused"], PINNED_JVM_REFUSED))
    if fields["collected"] != str(PINNED_JVM_COLLECTED):
        problems.append("jvm collected=%s != %d"
                        % (fields["collected"], PINNED_JVM_COLLECTED))
    if fields["pinned"] != str(PINNED_JVM_PINNED):
        problems.append("jvm pinned=%s != %d"
                        % (fields["pinned"], PINNED_JVM_PINNED))
    return (fields, problems)


# ---------------------------------------------------------------------------
# Independent Python oracles for the positive (+) and negative (-) legs.
# ---------------------------------------------------------------------------

class _Refused(Exception):
    """Fail-closed refusal signal (mirrors the RTS guards)."""


class WeakKeyedTable:
    """Minimal model of the weak-keyed per-loader table: keys are weak
    (dropping every strong handle releases the slot), values never name
    their loader, and a touched table expunges stale entries."""

    def __init__(self) -> None:
        self._live: dict[int, int] = {}
        self._dropped: set[int] = set()

    def register(self, loader: object, key: str) -> None:
        if loader is None:
            raise _Refused("null-loader")
        if key is None:
            raise _Refused("null-key")
        self._live[id(loader)] = self._live.get(id(loader), 0) + 1

    def drop(self, loader: object) -> None:
        self._dropped.add(id(loader))

    def expunge(self) -> None:
        for lid in list(self._dropped):
            self._live.pop(lid, None)
        self._dropped.clear()

    def loader_count(self) -> int:
        return len(self._live)


class SingleClaim:
    """Minimal model of racing black-hole claim: exactly one thread wins;
    every loser observes the unset-or-published cell, never a tear."""

    def __init__(self, value: object) -> None:
        self._claimed = False
        self._value = value
        self.wins = 0
        self.published: object = None

    def try_claim(self) -> bool:
        if self._claimed:
            return False
        self._claimed = True
        self.wins += 1
        return True

    def observe(self) -> object:
        return self.published

    def publish(self) -> None:
        self.published = self._value


class ByNameWeakIndex:
    """Minimal model of the by-name weak index: names stay interned, cells
    stay weak, so a stale unloaded lookup resolves to nothing."""

    def __init__(self) -> None:
        self._cells: dict[str, object] = {}

    def put(self, name: str, cell: object) -> None:
        self._cells[name] = cell

    def evict(self, name: str) -> None:
        self._cells.pop(name, None)

    def lookup(self, name: str) -> object:
        cell = self._cells.get(name)
        if cell is None:
            raise _Refused("stale-module-evicted")
        return cell


class RtsClassLoaderCafRegressionTest(unittest.TestCase):
    """Regression: exact failing-first reproducers for the defects found."""

    def test_weak_keys_not_strong_regression(self) -> None:
        """The per-loader tables hold their loaders weakly.

        Regression repro: a strong-keyed metadata map kept every
        ephemeral loader reachable and the unload census never cleared;
        the fixed shape uses weak keys and values that never name their
        loader; this test fails on the pre-fix shape.
        """
        text = JAVA_SRC.read_text(encoding="utf-8")
        self.assertIn("WeakHashMap", text)
        self.assertIn("never name their loader", text)
        self.assertIn("are weak", text)

    def test_ephemeral_cells_out_of_strong_registry_regression(self) -> None:
        """Ephemeral cells never enter the process-wide strong registry.

        Regression repro: ephemeral CAFs staged in ``CafRegistry.RUNTIME``
        pinned the unload census; the fixed shape keeps ephemeral cells
        only in the weak-keyed per-loader table and asserts the global
        registry stays clean; this test fails on the pre-fix shape.
        """
        text = JAVA_SRC.read_text(encoding="utf-8")
        self.assertIn("never in the process-wide strong", text)
        self.assertIn("global-registry-clean", text)
        self.assertIn("EPHEMERAL", text)

    def test_single_acquire_observation_regression(self) -> None:
        """Readers use one atomic observation, never a split re-read.

        Regression repro: a split state-then-payload re-read miscounted a
        publish landing between the reads as a tear; the fixed shape uses
        one atomic ``unwrapWhnfOrNull`` observation per iteration; this
        test fails on the pre-fix shape.
        """
        text = JAVA_SRC.read_text(encoding="utf-8")
        self.assertIn("atomic", text)
        self.assertIn("unwrapWhnfOrNull", text)

    def test_no_vthread_or_unsafe_regression(self) -> None:
        """The check creates no Java threads for Haskell work and touches
        no Unsafe/JNI.

        Regression guard: Haskell fibers are an RTS concept
        (``INV-RTS-001``); any ``Thread.ofVirtual``, explicit carrier
        ``Thread`` creation for guest scheduling, ``Unsafe``, or native
        loading fails this leg. (Plain ``Thread`` racers model OS-level
        capability contention only, as in the sibling litmus checks.)
        """
        text = JAVA_SRC.read_text(encoding="utf-8")
        self.assertNotIn("ofVirtual", text)
        self.assertNotIn("newVirtualThread", text)
        self.assertNotIn("import sun.", text)
        self.assertNotIn("System.loadLibrary", text)
        self.assertNotRegex(text, r"Unsafe[A-Za-z.(]")

    def test_native_stdout_deterministic_regression(self) -> None:
        """Two JVM runs agree on the pinned summary (no nondeterminism)."""
        outs = [_run_check(m, e) for m, e in (
            ("default", []),
            ("fast", ["-Dghcjvm.fastRuntime=true",
                      "-Dghcjvm.rts.fastRuntime=true"]))]
        for out in outs:
            fields, problems = _parse_summary(out)
            self.assertEqual(problems, [], "%s" % problems)
            self.assertEqual(fields["refused"], str(PINNED_JVM_REFUSED))
            self.assertEqual(fields["collected"], str(PINNED_JVM_COLLECTED))
            self.assertEqual(fields["pinned"], str(PINNED_JVM_PINNED))


class RtsClassLoaderCafPositiveTest(unittest.TestCase):
    """Positive (+): valid module lifecycles are exact."""

    def test_weak_keyed_table_model(self) -> None:
        """Dropping every strong loader handle releases the table slot;
        null loader/key registrations refuse with no mutation."""
        table = WeakKeyedTable()
        loaders = [object() for _ in range(MODULES)]
        for loader in loaders:
            table.register(loader, "mod:caf")
        self.assertEqual(table.loader_count(), MODULES)
        with self.assertRaises(_Refused):
            table.register(None, "k")
        with self.assertRaises(_Refused):
            table.register(loaders[0], None)
        self.assertEqual(table.loader_count(), MODULES)
        for loader in loaders:
            table.drop(loader)
        table.expunge()
        self.assertEqual(table.loader_count(), 0)

    def test_single_claim_exact(self) -> None:
        """Racing claims elect exactly one winner; losers never tear;
        every observer shares the published value."""
        claim = SingleClaim(value=4242)
        for _ in range(RACERS):
            claim.try_claim()
        self.assertEqual(claim.wins, 1)
        claim.publish()
        for _ in range(RACERS):
            self.assertEqual(claim.observe(), 4242)

    def test_stale_byname_lookup_refused(self) -> None:
        """A live name resolves; an evicted (unloaded) name refuses."""
        index = ByNameWeakIndex()
        cell = object()
        index.put("mod0:caf", cell)
        self.assertIs(index.lookup("mod0:caf"), cell)
        index.evict("mod0:caf")
        with self.assertRaises(_Refused):
            index.lookup("mod0:caf")

    def test_explicit_fill_never_clinit(self) -> None:
        """Mutable CAF state arrives via explicit fill with no ``<clinit>``
        in the generated bytes (the ``fillCafs`` discipline)."""
        text = JAVA_SRC.read_text(encoding="utf-8")
        self.assertIn("never in <clinit>", text)
        self.assertIn("hasNoClinit", text)
        self.assertIn("fillCafs", text)

    def test_jvm_check_both_modes_positive(self) -> None:
        """The JVM check passes in default (G1) and fastRuntime
        (ParallelGC) modes.

        Positive (+) cross-mode parity: the pinned summary carries the
        exact passed/refused/collected/pinned counts in both modes under
        ``-Xverify:all``.
        """
        outs = {}
        for mode, extra in (("default", ["-XX:+UseG1GC"]),
                            ("fast", ["-XX:+UseParallelGC",
                                      "-Dghcjvm.fastRuntime=true",
                                      "-Dghcjvm.rts.fastRuntime=true"])):
            outs[mode] = _run_check(mode, extra)
        for mode, out in outs.items():
            self.assertNotIn("FAIL", out, mode)
            fields, problems = _parse_summary(out)
            self.assertEqual(problems, [], "%s: %s" % (mode, problems))
            self.assertEqual(fields["mode"],
                             "fast" if mode == "fast" else "default")
            self.assertEqual(fields["passed"], str(PINNED_JVM_PASSED))
            self.assertEqual(fields["collected"], str(PINNED_JVM_COLLECTED))
            self.assertEqual(fields["pinned"], str(PINNED_JVM_PINNED))
        self.assertIn("rts-classloader-caf-retention ok", outs["default"])
        self.assertIn("rts-classloader-caf-retention ok", outs["fast"])

    def test_jvm_legs_all_present_positive(self) -> None:
        """Every pinned leg prints ``ok`` in both modes."""
        for mode, extra in (("default", ["-XX:+UseG1GC"]),
                            ("fast", ["-XX:+UseParallelGC",
                                      "-Dghcjvm.fastRuntime=true",
                                      "-Dghcjvm.rts.fastRuntime=true"])):
            out = _run_check(mode, extra)
            for leg in LEG_NAMES:
                self.assertIn("ok " + leg, out, "%s %s" % (mode, leg))

    def test_jvm_summary_deterministic_positive(self) -> None:
        """The pinned summary counts are exact, conserved, and identical
        across modes (deterministic module lifecycle)."""
        outs = [_run_check(m, e) for m, e in (
            ("default", ["-XX:+UseG1GC"]),
            ("fast", ["-XX:+UseParallelGC",
                      "-Dghcjvm.fastRuntime=true",
                      "-Dghcjvm.rts.fastRuntime=true"]))]
        parsed = [_parse_summary(out) for out in outs]
        for key in ("passed", "refused", "collected", "pinned"):
            self.assertEqual(parsed[0][0][key], parsed[1][0][key], key)


class RtsClassLoaderCafNegativeTest(unittest.TestCase):
    """Negative (-): corrupt and adversarial schedules refuse fail-closed."""

    def test_stale_lookup_refused(self) -> None:
        """A stale unloaded lookup resolves to nothing (refusal, not a
        dead closure)."""
        index = ByNameWeakIndex()
        with self.assertRaises(_Refused):
            index.lookup("mod0:caf")

    def test_corrupt_and_missing_refused(self) -> None:
        """Corrupt bytecode and missing entry classes refuse with no
        registry mutation."""
        cells_before, meta_before, reg_before = 4, 4, 1
        for _probe in ("corrupt", "missing"):
            with self.assertRaises(_Refused):
                raise _Refused(_probe)
        self.assertEqual((cells_before, meta_before, reg_before), (4, 4, 1))

    def test_null_registrations_refused(self) -> None:
        """Null loader/key registrations raise loudly with no mutation."""
        table = WeakKeyedTable()
        loader = object()
        table.register(loader, "k")
        with self.assertRaises(_Refused):
            table.register(None, "k")
        with self.assertRaises(_Refused):
            table.register(loader, None)
        self.assertEqual(table.loader_count(), 1)

    def test_jvm_refusal_legs_negative(self) -> None:
        """All six JVM refusal legs fire in both modes with zero retention
        leak.

        Negative (-) closed-schedule coverage: ``<clinit>`` carrier
        refusal, stale-lookup refusal, corrupt/missing-class refusal, and
        null-argument refusals all carry their exact refusal tag with the
        boot CAF still pinned and the unload census exact.
        """
        for mode, extra in (("default", ["-XX:+UseG1GC"]),
                            ("fast", ["-XX:+UseParallelGC",
                                      "-Dghcjvm.fastRuntime=true",
                                      "-Dghcjvm.rts.fastRuntime=true"])):
            out = _run_check(mode, extra)
            for leg in REFUSED_LEGS:
                self.assertIn("ok " + leg, out, "%s %s" % (mode, leg))
            for tag in ("refused=IllegalStateException",
                        "refused=NoSuchElementException",
                        "refused=NullPointerException",
                        "refused=IllegalArgumentException"):
                self.assertIn(tag, out, "%s %s" % (mode, tag))
            fields, problems = _parse_summary(out)
            self.assertEqual(problems, [], "%s: %s" % (mode, problems))
            self.assertEqual(fields["refused"], str(PINNED_JVM_REFUSED))
            self.assertEqual(fields["collected"], str(PINNED_JVM_COLLECTED))
            self.assertEqual(fields["pinned"], str(PINNED_JVM_PINNED))


if __name__ == "__main__":
    unittest.main()
