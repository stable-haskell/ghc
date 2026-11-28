#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Wave-6 CBOR uint64 triad: 8-byte high-bit-set ``uint`` (2^63..2^64-1).

Regression for the ``1bffffffffffffffff`` mismatch diagnosed in
``6beccb9eb``: ``StackageFfiShims`` decoded every high-bit-set 8-byte
CBOR ``uint`` as ``REFUSED cbor: non-shortest-form argument`` (the
signed-``long`` accumulator went negative) and had no encoder for
``2^63..2^64-1``. The fix carries full-range ``uint64`` as raw 64-bit
patterns (``encodeUint64`` / unsigned shortest-form validation /
``uintValue`` magnitude; see Note [Unsigned 64-bit CBOR integers]).

- regression: the Java self-check exits 0 with ``SHIMSCHECK PASS``;
  the pinned high-bit goldens (``1b8000000000000000``,
  ``1bffffffffffffffff``) match this file's independent RFC 8949
  oracle byte-for-byte, and the exact ``1bffffffffffffffff``
  reproducer decodes to ``int(18446744073709551615)``;
- positive (+): valid boundary inputs across the repaired path --
  every ``0..2^64-1`` width edge encodes (``--cbor-encode-uint64``)
  and decodes (``--cbor-decode-hex``) byte-identically against the
  independent oracle, unsigned roundtrips hold on both sides of
  ``2^63``, and the live Wave-6 ``cborg``/``bytestring``/``text``/
  ``containers`` probes agree byte-identically on real ``ghc`` legs;
- negative (-): corrupt, out-of-range, and non-shortest-form inputs
  fail closed deterministically -- out-of-range ``nint`` arguments,
  over-cap high-bit lengths, wide-but-small uint heads, and truncated
  8-byte heads are all refused fail-closed (nonzero exit, one
  ``REFUSED`` line, zero crashes/hangs).

Real tools only; a missing ``javac``/``java`` skips (never fakes).
``ghc``-leg probes skip when ``ghc`` is absent from ``PATH``.
"""

from __future__ import annotations

import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path


ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))

import run_stackage_w6_diff as driver

SRC = ROOT / "jvm/rts/src/ghcjvm/rts/StackageFfiShims.java"
CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/StackageFfiShimsCheck.java"

JAVAC = shutil.which("javac")
JAVA = shutil.which("java")
GHC = shutil.which("ghc")

NEEDS_JAVA = unittest.skipUnless(
    JAVAC is not None and JAVA is not None, "needs javac/java on PATH")
NEEDS_GHC = unittest.skipUnless(GHC is not None, "needs ghc on PATH")


# -- independent CBOR oracle (RFC 8949 deterministic subset) -----------------

def _cbor_head(major: int, arg: int) -> bytes:
    """Independent RFC 8949 deterministic head encoder (test oracle)."""
    assert 0 <= arg < 1 << 64
    if arg < 24:
        return bytes((major | arg,))
    if arg < 256:
        return bytes((major | 24, arg))
    if arg < 65536:
        return bytes((major | 25, arg >> 8, arg & 0xFF))
    if arg < 4294967296:
        return bytes((major | 26, (arg >> 24) & 0xFF, (arg >> 16) & 0xFF,
                      (arg >> 8) & 0xFF, arg & 0xFF))
    return bytes((major | 27,)) + arg.to_bytes(8, "big")


def _cbor_int(v: int) -> bytes:
    if v >= 0:
        return _cbor_head(0x00, v)
    assert v >= -(1 << 64)
    return _cbor_head(0x20, -1 - v)


# Width edges across the repaired path, as unsigned decimal strings.
UINT_BOUNDARIES = [
    "0", "1", "23", "24", "255", "256", "65535", "65536",
    "4294967295", "4294967296",
    "9223372036854775807", "9223372036854775808", "9223372036854775809",
    "18446744073709551614", "18446744073709551615",
]

# Signed negatives covered by the same decoder (major type 1).
NINT_BOUNDARIES = ["-1", "-24", "-25", "-256", "-257", "-9223372036854775808"]

# Exact regression reproducer from the diagnosed mismatch.
REPRODUCER_HEX = "1bffffffffffffffff"
REPRODUCER_DECIMAL = "18446744073709551615"


@NEEDS_JAVA
class Regression(unittest.TestCase):
    """Regression: the exact high-bit-set failure now decodes; goldens match."""

    @classmethod
    def setUpClass(cls) -> None:
        assert JAVAC is not None and JAVA is not None
        cls._tmp = tempfile.TemporaryDirectory(prefix="w6-cbor-uint64-")
        cls.workdir = Path(cls._tmp.name)
        cls.classes = cls.workdir / "classes"
        cls.classes.mkdir()
        build = subprocess.run(
            [JAVAC, "--release", "25", "-Xlint:all", "-Werror",
             "-d", str(cls.classes), str(SRC), str(CHECK)],
            capture_output=True, text=True, timeout=300)
        assert build.returncode == 0, build.stderr
        run = subprocess.run(
            [JAVA, "--enable-native-access=ALL-UNNAMED",
             "-cp", str(cls.classes),
             "ghcjvm.rts.StackageFfiShimsCheck"],
            capture_output=True, text=True, timeout=300)
        cls.selfcheck = run
        cls.goldens: dict[str, str] = {}
        for line in run.stdout.splitlines():
            if line.startswith("CBOR_GOLDEN") and "=" in line:
                key, _, value = line.partition("=")
                cls.goldens[key.strip()] = value.strip()

    @classmethod
    def tearDownClass(cls) -> None:
        cls._tmp.cleanup()

    def _java(self, *args: str) -> subprocess.CompletedProcess[str]:
        assert JAVA is not None
        return subprocess.run(
            [JAVA, "--enable-native-access=ALL-UNNAMED",
             "-cp", str(self.classes),
             "ghcjvm.rts.StackageFfiShimsCheck", *args],
            capture_output=True, text=True, timeout=120)

    def test_regression_selfcheck_passes(self) -> None:
        self.assertEqual(self.selfcheck.returncode, 0,
                         self.selfcheck.stderr)
        self.assertIn("SHIMSCHECK PASS", self.selfcheck.stdout)

    def test_regression_reproducer_decodes_to_uint64max(self) -> None:
        """The exact diagnosed input decodes instead of refusing."""
        probe = self._java("--cbor-decode-hex", REPRODUCER_HEX)
        self.assertEqual(probe.returncode, 0, probe.stdout)
        self.assertEqual(probe.stdout.strip(),
                         "int(%s)" % REPRODUCER_DECIMAL)

    def test_regression_high_bit_goldens_match_oracle(self) -> None:
        cases = {
            "CBOR_GOLDEN uint(9223372036854775808)":
                _cbor_int(9223372036854775808),
            "CBOR_GOLDEN uint(18446744073709551615)":
                _cbor_int(18446744073709551615),
            "CBOR_GOLDEN int(0)": _cbor_int(0),
            "CBOR_GOLDEN int(23)": _cbor_int(23),
            "CBOR_GOLDEN int(24)": _cbor_int(24),
            "CBOR_GOLDEN int(1000)": _cbor_int(1000),
            "CBOR_GOLDEN int(-1)": _cbor_int(-1),
            "CBOR_GOLDEN int(-25)": _cbor_int(-25),
            "CBOR_GOLDEN int(-257)": _cbor_int(-257),
            "CBOR_GOLDEN int(4294967295)": _cbor_int(4294967295),
        }
        for key, expected in cases.items():
            self.assertIn(key, self.goldens, key)
            self.assertEqual(bytes.fromhex(self.goldens[key]), expected,
                             key)


@NEEDS_JAVA
class Positive(unittest.TestCase):
    """Positive (+): valid boundary and real-corpus inputs agree."""

    @classmethod
    def setUpClass(cls) -> None:
        assert JAVAC is not None and JAVA is not None
        cls._tmp = tempfile.TemporaryDirectory(prefix="w6-cbor-uint64-pos-")
        cls.workdir = Path(cls._tmp.name)
        cls.classes = cls.workdir / "classes"
        cls.classes.mkdir()
        build = subprocess.run(
            [JAVAC, "--release", "25", "-Xlint:all", "-Werror",
             "-d", str(cls.classes), str(SRC), str(CHECK)],
            capture_output=True, text=True, timeout=300)
        assert build.returncode == 0, build.stderr

    @classmethod
    def tearDownClass(cls) -> None:
        cls._tmp.cleanup()

    def _java(self, *args: str) -> subprocess.CompletedProcess[str]:
        assert JAVA is not None
        return subprocess.run(
            [JAVA, "--enable-native-access=ALL-UNNAMED",
             "-cp", str(self.classes),
             "ghcjvm.rts.StackageFfiShimsCheck", *args],
            capture_output=True, text=True, timeout=120)

    def test_positive_encode_matches_oracle_across_widths(self) -> None:
        """Every 0..2^64-1 width edge encodes oracle-identically."""
        for decimal in UINT_BOUNDARIES:
            probe = self._java("--cbor-encode-uint64", decimal)
            self.assertEqual(probe.returncode, 0, decimal)
            self.assertEqual(bytes.fromhex(probe.stdout.strip()),
                             _cbor_int(int(decimal)), decimal)

    def test_positive_decode_matches_oracle_across_widths(self) -> None:
        """Every width edge decodes to its unsigned magnitude."""
        for decimal in UINT_BOUNDARIES + NINT_BOUNDARIES:
            probe = self._java("--cbor-decode-hex",
                               _cbor_int(int(decimal)).hex())
            self.assertEqual(probe.returncode, 0, decimal)
            self.assertEqual(probe.stdout.strip(), "int(%s)" % decimal,
                             decimal)

    def test_positive_roundtrip_preserves_bit_patterns(self) -> None:
        """Encode/decode roundtrips preserve patterns across 2^63."""
        for decimal in ("9223372036854775807", "9223372036854775808",
                        "18446744073709551615"):
            enc = self._java("--cbor-encode-uint64", decimal)
            self.assertEqual(enc.returncode, 0, decimal)
            dec = self._java("--cbor-decode-hex", enc.stdout.strip())
            self.assertEqual(dec.returncode, 0, decimal)
            self.assertEqual(dec.stdout.strip(), "int(%s)" % decimal,
                             decimal)

    @NEEDS_GHC
    def test_positive_live_wave_probes_agree_on_ghc_legs(self) -> None:
        """Real-corpus positive: the enriched cborg/bytestring/text/
        containers probes agree byte-identically on two real legs."""
        assert GHC is not None
        with tempfile.TemporaryDirectory() as tmp:
            probe_dir = Path(tmp) / "probes"
            manifest = driver.emit_probes(probe_dir)
            self.assertEqual(len(manifest["suites"]), 11)
            wanted = {"W6CborMini.hs", "W6BytestringText.hs"}
            files = {entry["file"]: entry for entry in manifest["suites"]}
            self.assertTrue(wanted <= set(files))
            work = Path(tmp) / "work"
            rep = Path(tmp) / "rep"
            for filename in sorted(wanted):
                entry = files[filename]
                doc, code = driver.run_suite(
                    entry["package"], entry["suite"], probe_dir / filename,
                    GHC, GHC, work / filename, rep, "42", 120, 300,
                    profile=entry["profile"], origin="probe")
                self.assertEqual(code, 0, filename)
                self.assertEqual(doc["classification"], "pass", filename)
            self.assertEqual(driver.check_report_dir(rep), [])

    @NEEDS_GHC
    def test_positive_live_cbor_probe_pins_high_bit_vectors(self) -> None:
        """Boundary positive: the live CBOR leg prints the pinned
        high-bit-set vectors, unsigned roundtrip, and containers
        shapes deterministically."""
        assert GHC is not None
        with tempfile.TemporaryDirectory() as tmp:
            probe_dir = Path(tmp) / "probes"
            driver.emit_probes(probe_dir)
            out = Path(tmp) / "cbor.bin"
            cc = driver.compile_leg(GHC, probe_dir / "W6CborMini.hs",
                                    out, 300)
            self.assertTrue(cc["ok"], cc["stderr"])
            leg = driver.run_leg(out, "42", Path(tmp) / "run", 60)
            self.assertEqual(leg["rc"], 0, leg["stderr"])
            lines = leg["stdout"].splitlines()
            self.assertIn("w6-cbor-uint64: max32=1affffffff", lines)
            self.assertIn("w6-cbor-uint64: first64=1b0000000100000000",
                          lines)
            self.assertIn("w6-cbor-uint64: int63max=1b7fffffffffffffff",
                          lines)
            self.assertIn("w6-cbor-uint64: uint63min=1b8000000000000000",
                          lines)
            self.assertIn("w6-cbor-uint64: uint64max=1bffffffffffffffff",
                          lines)
            self.assertIn("w6-cbor-uint64: nint64min=3b7fffffffffffffff",
                          lines)
            self.assertIn("w6-cbor-uint64: roundtrip=True", lines)
            self.assertIn("w6-containers: map-size=3", lines)
            self.assertIn("w6-containers: map-keys="
                          "[0,9223372036854775808,18446744073709551615]",
                          lines)
            self.assertIn("w6-containers: map-lookup-hibit=Just \"hibit\"",
                          lines)
            self.assertIn("w6-containers: set-size=3", lines)
            self.assertIn("w6-containers: set-elems=[1,2,3]", lines)


@NEEDS_JAVA
class Negative(unittest.TestCase):
    """Negative (-): corrupt, out-of-range, and non-shortest inputs refused."""

    @classmethod
    def setUpClass(cls) -> None:
        assert JAVAC is not None and JAVA is not None
        cls._tmp = tempfile.TemporaryDirectory(prefix="w6-cbor-uint64-neg-")
        cls.workdir = Path(cls._tmp.name)
        cls.classes = cls.workdir / "classes"
        cls.classes.mkdir()
        build = subprocess.run(
            [JAVAC, "--release", "25", "-Xlint:all", "-Werror",
             "-d", str(cls.classes), str(SRC), str(CHECK)],
            capture_output=True, text=True, timeout=300)
        assert build.returncode == 0, build.stderr

    @classmethod
    def tearDownClass(cls) -> None:
        cls._tmp.cleanup()

    def assertRefused(self, *args: str) -> str:
        probe = subprocess.run(
            [JAVA, "--enable-native-access=ALL-UNNAMED",
             "-cp", str(self.classes),
             "ghcjvm.rts.StackageFfiShimsCheck", *args],
            capture_output=True, text=True, timeout=120)
        self.assertNotEqual(probe.returncode, 0, " ".join(args))
        self.assertTrue(probe.stdout.startswith("REFUSED"),
                        probe.stdout)
        return probe.stdout

    def test_negative_nint_argument_out_of_long_range_refused(self) -> None:
        self.assertRefused("--cbor-decode-hex", "3bffffffffffffffff")

    def test_negative_huge_length_refused_over_cap(self) -> None:
        self.assertRefused("--cbor-decode-hex", "5bffffffffffffffff")

    def test_negative_non_shortest_8byte_head_refused(self) -> None:
        self.assertRefused("--cbor-decode-hex", "1b00000000ffffffff")

    def test_negative_wide_zero_head_refused(self) -> None:
        self.assertRefused("--cbor-decode-hex", "1b0000000000000000")

    def test_negative_truncated_8byte_head_refused(self) -> None:
        self.assertRefused("--cbor-decode-hex", "1bffffffff")

    def test_negative_malformed_high_bit_length_refused(self) -> None:
        self.assertRefused("--cbor-decode-hex", "5bffffffff")
        self.assertRefused("--cbor-decode-hex", "1800")
        self.assertRefused("--cbor-decode-hex", "5f")


if __name__ == "__main__":
    unittest.main()
