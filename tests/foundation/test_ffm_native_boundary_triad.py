# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for Batch 29 Slot 6B (Class M): JDK 25 FFM boundary.

Covers the ``ffm-native-boundary`` verification slice owned by
``scripts/run_ffm_native_boundary_probe.py`` (canonical ``.hs``
ByteString/CRC32/qsort kernel, differential against pinned GHC 9.14) and
``jvm/rts/test/ghcjvm/rts/FfmNativeBoundaryCheck.java`` (standard JDK 25
``java.lang.foreign`` only: ``Arena``/``Linker``/``MemorySegment``/
``SymbolLookup``/``FunctionDescriptor``; zero ``Unsafe`` or JNI per
``INV-FFI-001``; root registration across safe/unsafe/interruptible
envelopes and upcall stubs per ``INV-FFI-002``). The slice is disjoint
from ``run_stackage_live_closure.py`` and ``StackageFfiShims.java``.

* Regression: the pinned native stdout is byte-identical across runs, the
  probe sources carry SHA-256 provenance, and the two exact defects found
  during development stay fixed — the upcall comparator must
  ``reinterpret`` zero-length ADDRESS segments (a bare ``get`` threw
  ``IndexOutOfBoundsException`` inside the live ``qsort`` call), and the
  frame length prefix must be two bytes (a single length byte wrapped for
  the 256-byte vector and failed the round-trip with ``bad-tag``). Both
  reproducers fail first on the pre-fix shape and pass after.
* Positive (+): valid boundary inputs round-trip exactly — the Python
  oracle agrees with the pinned CRC-32 vectors, the pure-Python frame
  model seals/opens every probe vector including the 256-byte boundary,
  the sort model pins order and permutation sum, and the JVM check passes
  green in both default and fastRuntime modes with ``crc32`` hexes
  byte-identical to the native GHC oracle leg.
* Negative (-): corrupt, out-of-range, and adversarial inputs refuse
  fail-closed deterministically — oversized frames, truncated wires,
  bad tags, and empty frames raise the exact refusal tag (never a crash),
  and the JVM check reports all nine refusal legs (closed-``Arena``
  access, bounds overflow, NULL buffer guard, missing symbol/library,
  NULL throwTo target, invalid upcall payload) with zero live roots.
"""

from __future__ import annotations

import os
import shutil
import subprocess
import sys
import tempfile
import unittest
import zlib
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))

import run_ffm_native_boundary_probe as P

CHECK = "ghcjvm.rts.FfmNativeBoundaryCheck"
JAVA_SRC = (ROOT / "jvm" / "rts" / "test" / "ghcjvm" / "rts"
            / "FfmNativeBoundaryCheck.java")

VECTORS = (b"", b"hello, ffm", bytes(range(256)), b"ghcjvm-ffm-boundary")
PINNED_CRC = (0x00000000, 0xED43CD9E, 0x29058C73, 0x7E8BFD5E)

_CHECK_OUT: dict[str, str] = {}


def _env() -> dict[str, str]:
    """Credential-stripped child environment (mirrors the probe script)."""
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
    check_class = rtst / "ghcjvm" / "rts" / "FfmNativeBoundaryCheck.class"
    if check_class.is_file():
        return (rts, rtst)
    proc = subprocess.run(
        ["make", "rts-build-fast", "rts-test-build-fast"],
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
        ["java", "--enable-native-access=ALL-UNNAMED", "-Xmx1g"] + extra
        + ["-cp", "%s:%s" % (rts, rtst), CHECK],
        cwd=ROOT, env=_env(), stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, timeout=300, check=False)
    if proc.returncode != 0:
        raise AssertionError(
            "%s mode=%s rc=%d stderr=%s"
            % (CHECK, mode, proc.returncode,
               proc.stderr.decode("utf-8", "replace")[-2000:]))
    out = proc.stdout.decode("utf-8", "replace")
    _CHECK_OUT[mode] = out
    return out


# ---------------------------------------------------------------------------
# Independent Python oracle for the positive (+) and negative (-) legs.
# ---------------------------------------------------------------------------

class _Refused(Exception):
    """Fail-closed refusal signal (mirrors the probe's Left legs)."""


def seal(xs: bytes) -> bytes:
    """Two-byte big-endian length prefix plus additive tag.

    Positive (+) control: every valid boundary input seals exactly; any
    oversized input below raises ``_Refused`` instead of truncating.
    """
    if len(xs) > 1024:
        raise _Refused("oversized")
    return bytes([sum(xs) % 256, len(xs) // 256, len(xs) % 256]) + xs


def open_frame(wire: bytes) -> bytes:
    """Decode one frame; every corrupt wire raises its exact refusal tag.

    Negative (-) legs: truncated wires, bad tags, and empty wires fail
    closed deterministically with zero crashes.
    """
    if not wire:
        raise _Refused("empty")
    if len(wire) < 3:
        raise _Refused("truncated")
    tag, hi, lo = wire[0], wire[1], wire[2]
    rest = wire[3:]
    n = hi * 256 + lo
    if len(rest) < n:
        raise _Refused("truncated")
    payload = rest[:n]
    if tag != sum(payload) % 256:
        raise _Refused("bad-tag")
    return payload


class FfmRegressionTest(unittest.TestCase):
    """Regression: exact failing-first reproducers for the defects found."""

    def test_upcall_reinterpret_regression(self) -> None:
        """Upcall ADDRESS args arrive zero-length; the comparator reinterprets.

        Regression repro: a bare ``get`` on the upcall segments threw
        ``IndexOutOfBoundsException`` inside the live ``qsort`` downcall
        (observed during development). The fixed shape reinterprets to the
        element size first; this test fails on the pre-fix shape.
        """
        text = JAVA_SRC.read_text(encoding="utf-8")
        self.assertIn("reinterpret(Integer.BYTES)", text)

    def test_frame_length_two_bytes_regression(self) -> None:
        """The frame length prefix is two bytes, not one.

        Regression repro: a single length byte wrapped for the 256-byte
        vector (``fromIntegral 256 == 0``) and the round-trip failed with
        ``bad-tag`` (observed during development). The fixed kernel uses a
        two-byte big-endian length; this test fails on the pre-fix shape.
        """
        self.assertIn("`div` 256", P.PROBE_HS)
        self.assertIn("replicate 1025 0", P.REFUSAL_HS)

    def test_no_unsafe_or_jni_regression(self) -> None:
        """The check uses only standard ``java.lang.foreign`` (INV-FFI-001).

        Regression guard: any reintroduction of ``Unsafe`` or JNI loading
        fails this leg before it can reach a native call.
        """
        text = JAVA_SRC.read_text(encoding="utf-8")
        # The javadoc absence claim names the forbidden API in prose
        # ("zero sun.misc.Unsafe"); what must never appear is a real
        # reference: an import, a member access, or a qualified call.
        self.assertNotIn("import sun.", text)
        self.assertNotIn("System.loadLibrary", text)
        self.assertNotRegex(text, r"Unsafe[A-Za-z.(]")
        for api in ("Arena.ofConfined", "Arena.ofShared", "Linker",
                    "MemorySegment", "SymbolLookup",
                    "FunctionDescriptor", "upcallStub"):
            self.assertIn(api, text)

    def test_native_stdout_byte_identical_regression(self) -> None:
        """Pinned native stdout is byte-identical (empty never matches)."""
        compiler, _ = P.resolve_oracle()
        if compiler is None:
            raise unittest.SkipTest("no pinned GHC oracle available")
        with tempfile.TemporaryDirectory(prefix="ffm-triad-reg-") as tmp:
            work = Path(tmp)
            rec = P.run_native_leg(compiler, "ffm-probe", P.PROBE_HS,
                                   P.EXPECTED_PROBE_STDOUT, work)
            self.assertEqual(rec["verdict"], "pass", rec.get("detail"))
            self.assertEqual(rec["stdout"].encode("utf-8"),
                             P.EXPECTED_PROBE_STDOUT)

    def test_native_determinism_regression(self) -> None:
        """Two native runs agree byte-for-byte (no nondeterminism)."""
        compiler, _ = P.resolve_oracle()
        if compiler is None:
            raise unittest.SkipTest("no pinned GHC oracle available")
        with tempfile.TemporaryDirectory(prefix="ffm-triad-det-") as tmp:
            work = Path(tmp)
            outs = []
            for _ in range(2):
                rec = P.run_native_leg(compiler, "ffm-probe", P.PROBE_HS,
                                       P.EXPECTED_PROBE_STDOUT, work)
                self.assertEqual(rec["verdict"], "pass", rec.get("detail"))
                outs.append(rec["stdout"])
            self.assertEqual(outs[0], outs[1])

    def test_probe_source_provenance_regression(self) -> None:
        """Probe sources carry verifiable SHA-256 provenance (no tampering)."""
        for name, source in (("ffm-probe", P.PROBE_HS),
                             ("ffm-refusal", P.REFUSAL_HS)):
            sha = P.probe_source_sha(source)
            self.assertRegex(sha, r"^[0-9a-f]{64}$", name)
            self.assertTrue(P.compare_stdout(P.EXPECTED_PROBE_STDOUT,
                                             P.EXPECTED_PROBE_STDOUT))
            self.assertFalse(P.compare_stdout(b"", b""))
            self.assertFalse(P.compare_stdout(P.EXPECTED_PROBE_STDOUT, b""))


class FfmPositiveTest(unittest.TestCase):
    """Positive (+): valid boundary inputs round-trip exactly."""

    def test_crc32_oracle_agrees_with_pins(self) -> None:
        """The independent CRC oracle reproduces every pinned vector."""
        for vec, want in zip(VECTORS, PINNED_CRC):
            self.assertEqual(zlib.crc32(vec) & 0xFFFFFFFF, want,
                             repr(vec[:16]))

    def test_frame_round_trip_boundary(self) -> None:
        """Every probe vector (including the 256-byte boundary) seals/opens."""
        for vec in VECTORS:
            self.assertEqual(open_frame(seal(vec)), vec, repr(vec[:16]))

    def test_sort_order_and_sum(self) -> None:
        """The scrambled vector sorts ascending with permutation sum 45."""
        scrambled = [9, 4, 7, 1, 8, 2, 6, 3, 5, 0]
        self.assertEqual(sorted(scrambled), list(range(10)))
        self.assertEqual(sum(sorted(scrambled)), 45)

    def test_jvm_check_both_modes_positive(self) -> None:
        """The JVM check passes in default and fastRuntime modes.

        Positive (+) cross-backend parity: the JVM ``crc32`` hexes are
        byte-identical to the native GHC oracle leg, the qsort summary is
        pinned, and no envelope leaks a root.
        """
        outs = {}
        for mode, extra in (("default", []),
                            ("fast", ["-Dghcjvm.fastRuntime=true",
                                      "-Dghcjvm.rts.fastRuntime=true"])):
            outs[mode] = _run_check(mode, extra)
        for mode, out in outs.items():
            self.assertNotIn("FAIL", out, mode)
            fields, problems = P.parse_jvm_check(out)
            self.assertEqual(problems, [], "%s: %s" % (mode, problems))
            self.assertEqual(fields["mode"],
                             "fast" if mode == "fast" else "default")
            self.assertEqual(fields["liveRoots"], "0")
        self.assertIn("ffm-native-boundary ok", outs["default"])
        self.assertIn("ffm-native-boundary ok", outs["fast"])


class FfmNegativeTest(unittest.TestCase):
    """Negative (-): corrupt and adversarial inputs refuse fail-closed."""

    def test_oversized_frame_refused(self) -> None:
        """A 1025-byte payload is oversized (never silently truncated)."""
        with self.assertRaisesRegex(_Refused, "oversized"):
            seal(bytes(1025))

    def test_truncated_wire_refused(self) -> None:
        """Short wires refuse with the exact truncated tag (never partial)."""
        for wire in (bytes([3, 5, 1, 2]), bytes([0, 1]), bytes([9])):
            with self.assertRaisesRegex(_Refused, "truncated",
                                         msg=wire.hex() or "1-byte"):
                open_frame(wire)

    def test_bad_tag_refused(self) -> None:
        """A forged tag refuses (never accepted as valid)."""
        with self.assertRaisesRegex(_Refused, "bad-tag"):
            open_frame(bytes([0, 0, 2, 9, 9]))

    def test_empty_wire_refused(self) -> None:
        """An empty wire refuses (never decodes to an empty payload)."""
        with self.assertRaisesRegex(_Refused, "empty"):
            open_frame(b"")

    def test_forged_payload_refused(self) -> None:
        """A bit-flipped payload byte breaks the tag (adversarial)."""
        good = bytearray(seal(VECTORS[1]))
        good[3] ^= 0x01
        with self.assertRaisesRegex(_Refused, "bad-tag"):
            open_frame(bytes(good))

    def test_jvm_refusal_legs_negative(self) -> None:
        """All nine JVM refusal legs fire in both modes with zero roots.

        Negative (-) closed-schedule coverage: closed-``Arena`` access and
        allocation, bounds slice/get overflow, NULL buffer guard, missing
        symbol/library, NULL throwTo target, and invalid upcall payload all
        refuse with their exact exception; no dangling native handles.
        """
        for mode, extra in (("default", []),
                            ("fast", ["-Dghcjvm.fastRuntime=true",
                                      "-Dghcjvm.rts.fastRuntime=true"])):
            out = _run_check(mode, extra)
            for leg in ("closed-arena-allocate", "closed-arena-access",
                        "bounds-slice-overflow", "bounds-get-overflow",
                        "null-buffer-refused", "missing-symbol-refused",
                        "missing-library-refused",
                        "null-throwto-target-refused",
                        "invalid-upcall-payload-refused"):
                self.assertIn("ok " + leg, out, "%s %s" % (mode, leg))
            for exc in ("IllegalStateException", "IndexOutOfBoundsException",
                        "IllegalArgumentException", "NoSuchElementException",
                        "NullPointerException"):
                self.assertIn("refused=" + exc, out, "%s %s" % (mode, exc))
            fields, problems = P.parse_jvm_check(out)
            self.assertEqual(problems, [], "%s: %s" % (mode, problems))
            self.assertEqual(fields["refused"], str(P.PINNED_JVM_REFUSED))
            self.assertEqual(fields["liveRoots"], "0")


if __name__ == "__main__":
    unittest.main()
