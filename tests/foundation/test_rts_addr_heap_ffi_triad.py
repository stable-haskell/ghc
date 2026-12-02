# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the RTS heap/addr/FFI defect cluster (job-0003).

``HeapAddrCheck`` failed with ``con-conn-shape`` and
``HeapClosureSizeCheck`` failed with ``r5 shape``: the five-ref constructor
fixtures still asserted ``Con.ConN`` after the Wave 25 wide-flat evolution
(``W3R1`` plus ``R5``..``R8`` with ``CompactOwned`` mirrors, loader
allowlist entries, and tracing/compaction/unpack coverage) made five refs
allocate flat ``R5`` and ``(3 words, 1 ref)`` allocate flat ``W3R1``.
Genuine contract evolution, not a heap-layout regression:
``Con.shape`` maps ``(0,5)`` to ``R5`` and ``(3,1)`` to ``W3R1``,
``HeapClosureOps.constructorSizeWords`` stays descriptor-driven
(``1 + max(1, packedPayloadWords)``), and ``WeakTrace``/``UnpackClosureOps``
own every new flat shape. The fix reconciles the shape pins (five refs to
``R5`` at 6 words, ``W3R1`` at 5 words) while keeping a genuine beyond-flat
nine-ref ``ConN`` leg (header + 9 = 10 words, round-trip plus HRP PAIRED
anchor legs) and every exact-size/refusal/race/leak leg strict.

* Regression: the exact failing-first shape pins stay fixed — ``con-r5-shape``
  is ``R5``, ``con-conn-shape`` is a nine-ref ``ConN``, ``r5 shape`` is
  ``R5``, ``w3r1 shape`` is ``W3R1``, ``nona shape`` is ``ConN`` at 10
  words — and all five Java checks print their PASS summaries.
* Positive (+): valid schedules round-trip — descriptor-driven sizes
  (nullary 2, triple 4, R5 6, W3R1 5, ConN-9 10), managed-identity
  round-trips, heap/native ``memcmp``/``memcpy`` values, pooled upcall echo,
  POSIX EBADF capture, and frozen array reads; the pure-Python oracles below
  pin the same boundaries.
* Negative (-): corrupt schedules refuse fail-closed — legacy descriptors,
  unknown lanes, non-constructor carriers, displaced/bad-provenance addrs,
  frozen destinations, out-of-bounds/negative/oversize ``n``, shadowed
  symbols, and cross-profile uses never reach the heap slice; the
  pure-Python oracles below pin the same refusals.

* Wave13 follow-up (darwin-5 job-0577): ``slim.alloc-nulladdr`` failed with
  ``delta=8376`` while ``slim.alloc-pure0`` passed — first-window HotSpot
  warmup noise (C1 OSR / Tier-4 recompile deopt on the measuring thread),
  not a product defect (``nullAddr()`` is the preallocated singleton).
  Fixed by per-shape OSR/C2 isolation with settle-to-zero repeats; the
  ``RtsWave13SlimAllocSteadyState`` class below pins the exact symptom
  (10 fresh compact-header VMs), the valid zero-alloc boundaries (+), and
  the unweakened strict ``delta == 0L`` steady-state pins (-).
"""

from __future__ import annotations

import os
import re
import shutil
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

HEAP_ADDR_CHECK = (ROOT / "jvm" / "rts" / "test" / "ghcjvm"
                   / "rts" / "HeapAddrCheck.java")
HEAP_SIZE_CHECK = (ROOT / "jvm" / "rts" / "test" / "ghcjvm"
                   / "rts" / "HeapClosureSizeCheck.java")
WAVE13_CHECK = (ROOT / "jvm" / "rts" / "test" / "ghcjvm"
                / "rts" / "Wave13SlimAddrCheck.java")
WAVE12_CHECK = (ROOT / "jvm" / "rts" / "test" / "ghcjvm"
                / "rts" / "Wave12FfiHeapCriticalCheck.java")
WAVE21_CHECK = (ROOT / "jvm" / "rts" / "test" / "ghcjvm"
                / "rts" / "Wave21UpcallAndPosixFastCheck.java")
CON_SRC = (ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts" / "Con.java")
ADDR_SRC = (ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts" / "Addr.java")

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


def _run_java(key: str, args: list[str]) -> str:
    """Run one RTS check; cache stdout per key."""
    if key in _CHECK_OUT:
        return _CHECK_OUT[key]
    if shutil.which("java") is None:
        raise unittest.SkipTest("no java runtime available")
    cp = ":".join(str(ROOT / ".build" / "jvm" / m) for m in ("rts", "rts-test"))
    for mod in ("rts", "rts-test"):
        if not (ROOT / ".build" / "jvm" / mod).is_dir():
            raise unittest.SkipTest("built classes unavailable (.build/jvm/%s)"
                                    % mod)
    proc = subprocess.run(
        ["java"] + args + ["-cp", cp] + [key],
        cwd=ROOT, env=_env(), stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, timeout=300, check=False)
    out = proc.stdout.decode("utf-8", "replace")
    err = proc.stderr.decode("utf-8", "replace")
    if proc.returncode != 0:
        raise AssertionError(
            "%s rc=%d out=%s err=%s"
            % (key, proc.returncode, out[-2000:], err[-2000:]))
    if re.search(r"^FAIL ", out, re.MULTILINE):
        raise AssertionError("%s reported FAIL:\n%s" % (key, out[-2000:]))
    _CHECK_OUT[key] = out
    return out


def _heap_addr() -> str:
    return _run_java("ghcjvm.rts.HeapAddrCheck",
                     ["-Xmx1g", "-Xverify:all"])


def _heap_size() -> str:
    return _run_java("ghcjvm.rts.HeapClosureSizeCheck",
                     ["-Xmx1g", "-Xverify:all"])


def _wave13() -> str:
    return _run_java("ghcjvm.rts.Wave13SlimAddrCheck",
                     ["--enable-native-access=ALL-UNNAMED",
                      "-XX:+UseCompactObjectHeaders", "-Xverify:all",
                      "-Xmx1g", "-XX:ActiveProcessorCount=4"])


def _wave12() -> str:
    return _run_java("ghcjvm.rts.Wave12FfiHeapCriticalCheck",
                     ["--enable-native-access=ALL-UNNAMED",
                      "-Xmx1g", "-XX:ActiveProcessorCount=4"])


def _wave21() -> str:
    return _run_java("ghcjvm.rts.Wave21UpcallAndPosixFastCheck",
                     ["--enable-native-access=ALL-UNNAMED",
                      "-Dghcjvm.fastRuntime=true",
                      "-Xmx1g", "-XX:ActiveProcessorCount=4"])


def _wave13_fresh() -> str:
    """Run Wave13SlimAddrCheck in a fresh JVM (no result cache).

    The job-0577 regression leg needs independent VMs: the defect is a
    first-window-in-a-fresh-VM artifact, so the cached single run cannot
    show it. Fail (never skip) when the toolchain is unavailable.
    """
    if shutil.which("java") is None:
        raise AssertionError("no java runtime available")
    cp = ":".join(str(ROOT / ".build" / "jvm" / m) for m in ("rts", "rts-test"))
    for mod in ("rts", "rts-test"):
        if not (ROOT / ".build" / "jvm" / mod).is_dir():
            raise AssertionError("built classes unavailable (.build/jvm/%s)"
                                 % mod)
    proc = subprocess.run(
        ["java", "--enable-native-access=ALL-UNNAMED",
         "-XX:+UseCompactObjectHeaders", "-Xverify:all",
         "-Xmx1g", "-XX:ActiveProcessorCount=4",
         "-cp", cp, "ghcjvm.rts.Wave13SlimAddrCheck"],
        cwd=ROOT, env=_env(), stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, timeout=300, check=False)
    out = proc.stdout.decode("utf-8", "replace")
    err = proc.stderr.decode("utf-8", "replace")
    if proc.returncode != 0:
        raise AssertionError(
            "Wave13SlimAddrCheck rc=%d out=%s err=%s"
            % (proc.returncode, out[-2000:], err[-2000:]))
    return out


# ---------------------------------------------------------------------------
# Independent Python oracles for the positive (+) and negative (-) legs.
# ---------------------------------------------------------------------------

class _Refused(Exception):
    """Fail-closed refusal signal (mirrors the JVM REFUSED guards)."""


def model_closure_size(pointers: int, payload_bytes: int) -> int:
    """Model HeapClosureOps: 1 + max(1, pointers + ceil(bytes/8)).

    Raises _Refused for legacy (unknown) descriptors, mirroring the
    hasSemanticFieldReps gate.
    """
    if pointers < 0 or payload_bytes < 0:
        raise _Refused("negative-geometry")
    payload_words = pointers + (payload_bytes + 7) // 8
    return 1 + max(1, payload_words)


def model_closure_size_legacy(*, has_tags: bool) -> int:
    """Model the legacy-descriptor gate: no tags always refuses."""
    if not has_tags:
        raise _Refused("legacy-descriptor")
    raise AssertionError("use model_closure_size for tagged descriptors")


def model_memcmp(a: bytes, b: bytes, n: int) -> int:
    """Model memcmp sign over the first n bytes (exact, like C)."""
    if n < 0:
        raise _Refused("negative-n")
    if n > len(a) or n > len(b):
        raise _Refused("out-of-range-n")
    for i in range(n):
        if a[i] != b[i]:
            return -1 if a[i] < b[i] else 1
    return 0


def model_identity_roundtrip(original: object) -> object:
    """Model anyToAddr#/addrToAny#: identity only, zero displacement."""
    return original


def model_addr_invert(*, managed: bool, displaced: bool) -> None:
    """Model addrToAny# provenance gate."""
    if not managed or displaced:
        raise _Refused("addrToAny#-provenance")


class RtsAddrHeapFfiFiles(unittest.TestCase):
    def test_sources_present_and_shapes_reconciled(self) -> None:
        """The checks, Con evolution, and reconciled shape pins are in place."""
        for path in (HEAP_ADDR_CHECK, HEAP_SIZE_CHECK, WAVE13_CHECK,
                     WAVE12_CHECK, WAVE21_CHECK, CON_SRC):
            self.assertTrue(path.is_file(), "missing file: " + str(path))
        con = CON_SRC.read_text(encoding="utf-8")
        for token in ("case R5", "case R6", "case R7", "case R8",
                      "case W3R1", "class R5", "class W3R1"):
            self.assertIn(token, con, "Con missing W25 shape: " + token)
        addr_check = HEAP_ADDR_CHECK.read_text(encoding="utf-8")
        self.assertIn("con-r5-shape", addr_check)
        self.assertIn("quintCon instanceof Con.R5", addr_check)
        self.assertIn("con-conn-shape", addr_check)
        self.assertIn("conn instanceof Con.ConN", addr_check)
        self.assertIn("HeapAddrCheck.Nona", addr_check)
        size_check = HEAP_SIZE_CHECK.read_text(encoding="utf-8")
        self.assertIn("fiveRefs instanceof Con.R5", size_check)
        self.assertIn("threeWordsOneRef instanceof Con.W3R1", size_check)
        self.assertIn("nineRefs instanceof Con.ConN", size_check)
        self.assertIn('expectSize("nine-refs", nineRefs, 10)', size_check)
        # Exact-size assertions stay strict, never weakened to >=.
        self.assertIn('expectSize("five-refs", fiveRefs, 6)', size_check)
        self.assertIn('expectSize("three-words-one-ref", threeWordsOneRef, 5)',
                      size_check)


class RtsAddrHeapRegression(unittest.TestCase):
    def test_heap_addr_roundtrip(self) -> None:
        """Regression: R5 + genuine ConN-9 round-trips, HRP legs green."""
        out = _heap_addr()
        self.assertIn("heapaddr-cases", out)

    def test_heap_closure_sizes(self) -> None:
        """Regression: R5=6, W3R1=5, ConN-9=10 with refusal battery green."""
        out = _heap_size()
        self.assertIn("heapclosure-cases", out)

    def test_wave13_slim_addr(self) -> None:
        """Regression: slim Addr pins, 2-lane parity, weak non-roots green."""
        out = _wave13()
        self.assertIn("wave13-slim-addr-cases", out)

    def test_wave12_heap_critical(self) -> None:
        """Regression: heap-critical FFI hit/refusal/concurrency legs green."""
        _wave12()

    def test_wave21_upcall_posix(self) -> None:
        """Regression: pooled upcall + downcall adapters + posix green."""
        _wave21()


class RtsAddrHeapPositive(unittest.TestCase):
    def test_descriptor_sizes(self) -> None:
        """Positive (+): valid geometries measure exactly."""
        # Explicit nullary: header + minimum 1 payload word = 2.
        self.assertEqual(model_closure_size(0, 0), 2)
        # Packed triple Word8#/Addr#/Word8#: 1 + 8 + 1 = 17 bytes -> 3 + 1.
        self.assertEqual(model_closure_size(0, 17), 4)
        # Five lifted refs (flat R5): header + 5 = 6.
        self.assertEqual(model_closure_size(5, 0), 6)
        # Three Int# + one lifted (flat W3R1): header + 1 + 3 = 5.
        self.assertEqual(model_closure_size(1, 24), 5)
        # Genuine beyond-flat ConN-9: header + 9 = 10.
        self.assertEqual(model_closure_size(9, 0), 10)
        # Single Word8#: header + minimum 1 = 2; Float#+Int16# packs to 2.
        self.assertEqual(model_closure_size(0, 1), 2)
        self.assertEqual(model_closure_size(0, 6), 2)

    def test_identity_and_memcmp_values(self) -> None:
        """Positive (+): identity round-trips and memcmp signs are exact."""
        sentinel = object()
        self.assertIs(model_identity_roundtrip(sentinel), sentinel)
        a = bytes((i * 31 + 1) & 0xFF for i in range(64))
        b = bytes(a)
        c = bytes((i * 31 + 2) & 0xFF for i in range(64))
        self.assertEqual(model_memcmp(a, b, 64), 0)
        self.assertEqual(model_memcmp(a, b, 0), 0)
        self.assertNotEqual(model_memcmp(a, c, 64), 0)
        self.assertEqual(model_memcmp(a, c, 64),
                         -model_memcmp(c, a, 64))
        # Zero-length over empty carriers is a clean no-op hit.
        self.assertEqual(model_memcmp(b"", b"", 0), 0)


class RtsAddrHeapNegative(unittest.TestCase):
    def test_size_refusals(self) -> None:
        """Negative (-): legacy descriptors and bad geometry refuse."""
        with self.assertRaises(_Refused):
            model_closure_size_legacy(has_tags=False)
        with self.assertRaises(_Refused):
            model_closure_size(-1, 0)
        with self.assertRaises(_Refused):
            model_closure_size(0, -1)

    def test_addr_and_ffi_refusals(self) -> None:
        """Negative (-): provenance, displacement, and OOB n refuse."""
        with self.assertRaises(_Refused):
            model_addr_invert(managed=False, displaced=False)
        with self.assertRaises(_Refused):
            model_addr_invert(managed=True, displaced=True)
        # Frozen destinations never mutate: the Java refusal legs own this;
        # the oracle pins the out-of-range n boundary on this side.
        with self.assertRaises(_Refused):
            model_memcmp(b"\x01" * 64, b"\x01" * 64, 65)
        with self.assertRaises(_Refused):
            model_memcmp(b"\x01" * 64, b"\x01" * 64, -1)
        # Oversize heap-critical n (4097 > 4096) falls back, never hits:
        # pinned here as a refusal of the hit path for n above the bound.
        with self.assertRaises(_Refused):
            model_memcmp(b"\x01" * 4097, b"\x01" * 4097, 4098)


class RtsWave13SlimAllocSteadyState(unittest.TestCase):
    """INV-QUAL-007 triad for the Wave13 ``slim.alloc-nulladdr`` defect
    (darwin-5 job-0577: ``FAIL slim.alloc-nulladdr: delta=8376 sink=0``
    while ``slim.alloc-pure0`` passed with ``delta=0``).

    Root cause (measurement warmup, not a product defect):
    ``Addr.nullAddr()`` returns the preallocated ``NULL_ADDR`` singleton on
    every path and cannot allocate; the first allocation-measurement window
    in a fresh VM absorbs one-time HotSpot activity on the measuring thread
    (C1 OSR install / Tier-4 recompile deopt / TLAB accounting, ~8KB),
    while the later ``pure(0L)`` window runs fully compiled. The Java fix
    isolates OSR/C2 warmup per shape (small helper compilation units plus
    settle-to-zero repeats) and keeps the strict steady-state pin.
    """

    def test_regression_alloc_nulladdr_steady_state_10x(self) -> None:
        """Regression: 10 fresh compact-header VMs pin nulladdr at 0 bytes.

        Reproducer for the exact failing-first symptom: each fresh VM must
        print ``ok slim.alloc-nulladdr`` with no FAIL line.
        """
        for run in range(10):
            with self.subTest(run=run):
                out = _wave13_fresh()
                self.assertNotRegex(out, r"^FAIL ",
                                    "run %d reported FAIL" % run)
                self.assertIn("ok slim.alloc-nulladdr", out)
                self.assertIn("wave13-slim-addr-cases", out)

    def test_positive_slim_alloc_pins(self) -> None:
        """Positive (+): valid zero-alloc boundaries stay green steady-state."""
        out = _wave13()
        for pin in ("ok slim.alloc-nulladdr", "ok slim.alloc-pure0",
                    "ok slim.alloc-pure-bounded", "ok slim.singleton",
                    "ok slim.layout-bound"):
            self.assertIn(pin, out)

    def test_negative_alloc_pin_not_weakened(self) -> None:
        """Negative (-): the steady-state pin refuses any tolerance.

        A weakened pin (``<=`` bound, nonzero allowance) or a dropped
        settle helper would admit the job-0577 noise as passing; both are
        rejected here, and the product side still serves the preallocated
        singleton.
        """
        check_src = WAVE13_CHECK.read_text(encoding="utf-8")
        # Strict zero-allocation pins are intact on both singleton shapes.
        self.assertIn("deltaNull == 0L", check_src)
        self.assertIn("deltaPure0 == 0L", check_src)
        self.assertNotRegex(check_src, r"deltaNull\s*<")
        self.assertNotRegex(check_src, r"deltaPure0\s*<")
        self.assertNotIn("<= 8376", check_src)
        # Settle-to-zero isolation is present and bounded (no unbounded loop).
        self.assertIn("settleNullAddr", check_src)
        self.assertIn("settlePure0", check_src)
        self.assertIn("round < 8", check_src)
        # Product side: nullAddr() still serves the preallocated singleton.
        addr_src = ADDR_SRC.read_text(encoding="utf-8")
        self.assertIn("return NULL_ADDR;", addr_src)


if __name__ == "__main__":
    unittest.main()
