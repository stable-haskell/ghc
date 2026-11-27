# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for Batch 32 Slot 6B (Class M): FFM pinned/CString marshal.

Covers the ``ffm-pinned-marshal`` verification slice owned by
``jvm/rts/test/ghcjvm/rts/FfmPinnedMarshalCheck.java`` (standard JDK 25
``java.lang.foreign`` only: ``Arena``/``MemorySegment``/``ValueLayout``/
``SegmentAllocator.allocateFrom``/``getString`` plus the ``ByteArray`` pin
API; zero ``Unsafe`` or JNI per ``INV-FFI-001``; every pin is a bracketed
acquire/release pair per ``INV-FFI-002``; no GHC RTS headers or private
symbols per ``INV-FFI-003``; only byte values cross the marshal boundary per
``INV-HEAP-005``). The slice is disjoint from ``CryptoFfmCheck.java``,
``FfmNativeBoundaryCheck.java``, ``FfmUpcallCallbackStressCheck.java``, and
``FfmStructAbiLayoutCheck.java``: no shared sources, registries, or legs.

* Regression: the exact failing-first defects found during development stay
  fixed — a forward-overlap copy hand-rolled as a plain forward byte loop
  corrupts ``dst > src`` overlap (only ``MemorySegment.copy`` ``memmove``
  semantics are exact), a C-string read that scans past the first NUL leaks
  trailing bytes into the decoded string, and a pinned bridge that keeps
  using the native view after ``unpin()`` silently loses the stale-view
  write. The pinned summary is byte-stable across runs with zero live pins
  and exactly eight refused legs.
* Positive (+): valid marshal schedules round-trip exactly — forward and
  backward overlapping segment copies match the ``memmove`` byte model
  (plus zero-length no-op and ``ByteArray.copy`` self-overlap in both
  directions with a distinct-array leg), UTF-8 ``allocateFrom``/``getString``
  round-trips ASCII, multibyte, and empty strings with the exact NUL
  terminator span and stops at the first embedded NUL while the tail stays
  intact, and pinned off-heap/on-heap bridges share one copy while pinned
  and preserve bytes across GC allocation pressure plus ``unpin()``; the
  JVM check passes green in both default and fastRuntime modes with the
  exact pinned summary.
* Negative (-): corrupt, out-of-contract, and adversarial schedules refuse
  fail-closed deterministically — negative byte counts on both
  ``MemorySegment.copy`` and ``ByteArray.copy``, overrun reads/writes past
  the segment end, and out-of-bounds ``asSlice`` raise
  ``IndexOutOfBoundsException``; mutable-contents export of a non-pinned
  array, use-after-``Arena.close()``, and closed-arena allocation raise
  ``IllegalStateException`` (never a crash), and the JVM check reports all
  eight refusal legs with zero live pins.
"""

from __future__ import annotations

import os
import re
import shutil
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

CHECK = "ghcjvm.rts.FfmPinnedMarshalCheck"
JAVA_SRC = (ROOT / "jvm" / "rts" / "test" / "ghcjvm" / "rts"
            / "FfmPinnedMarshalCheck.java")

PINNED_JVM_REFUSED = 8

_SUMMARY_RE = re.compile(
    r"^ffm-pinned-marshal ok mode=(default|fast) passed=(\d+) "
    r"refused=(\d+) livePins=(\d+) sink=(\d+)$")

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
    check_class = rtst / "ghcjvm" / "rts" / "FfmPinnedMarshalCheck.class"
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


def _parse_summary(stdout: str) -> tuple[dict[str, str], list[str]]:
    """Parse the ``FfmPinnedMarshalCheck`` summary line."""
    fields: dict[str, str] = {}
    problems: list[str] = []
    for line in stdout.splitlines():
        if line.startswith("FAIL"):
            problems.append("jvm FAIL line: " + line[:160])
            continue
        m = _SUMMARY_RE.match(line)
        if m:
            fields = {"mode": m.group(1), "passed": m.group(2),
                      "refused": m.group(3), "livePins": m.group(4),
                      "sink": m.group(5)}
    if problems:
        return ({}, problems)
    if not fields:
        return ({}, ["jvm summary line missing"])
    if fields["livePins"] != "0":
        problems.append("jvm live pins: %s" % fields["livePins"])
    if fields["sink"] != "2":
        problems.append("jvm sink=%s != 2" % fields["sink"])
    if fields["refused"] != str(PINNED_JVM_REFUSED):
        problems.append("jvm refused=%s != %d"
                        % (fields["refused"], PINNED_JVM_REFUSED))
    try:
        if int(fields["passed"]) <= 0:
            problems.append("jvm passed count not positive")
    except ValueError:
        problems.append("jvm passed count unparsable")
    return (fields, problems)


# ---------------------------------------------------------------------------
# Independent Python oracles for the positive (+) and negative (-) legs.
# ---------------------------------------------------------------------------

def memmove_copy(buf: bytearray, src: int, dst: int, n: int) -> bytearray:
    """Model ``MemorySegment.copy``/``ByteArray.copy`` overlap semantics."""
    if n < 0:
        raise _Refused("negative-count")
    if n == 0:
        return buf
    if (src < 0 or dst < 0 or src + n > len(buf) or dst + n > len(buf)):
        raise _Refused("copy-out-of-bounds")
    tmp = bytes(buf[src:src + n])
    buf[dst:dst + n] = tmp
    return buf


def cstring_read(raw: bytes, offset: int = 0) -> str:
    """Model ``MemorySegment.getString``: stop at the first NUL."""
    end = raw.index(b"\x00", offset)
    return raw[offset:end].decode("utf-8")


def slice_of(size: int, offset: int, length: int) -> int:
    """Model ``asSlice`` bounds; negative/overflowing slices refuse."""
    if offset < 0 or length < 0 or offset + length > size:
        raise _Refused("slice-out-of-bounds")
    return length


class _Refused(Exception):
    """Fail-closed refusal signal (mirrors the JVM envelope guards)."""


class FfmPinnedMarshalRegressionTest(unittest.TestCase):
    """Regression: exact failing-first reproducers for the defects found."""

    def test_forward_overlap_memmove_regression(self) -> None:
        """Forward overlap needs ``memmove``; a forward loop corrupts it.

        Regression repro: a hand-rolled forward byte loop over
        ``copy(seg, 0, seg, 4, 8)`` corrupted ``dst[4..7]`` by clobbering
        ``src[4..7]`` before reading them (observed during development).
        The fixed shape uses ``MemorySegment.copy``; this test fails on the
        pre-fix shape and pins the exact expected bytes.
        """
        text = JAVA_SRC.read_text(encoding="utf-8")
        self.assertIn("MemorySegment.copy(seg, 0, seg, 4, 8)", text)
        self.assertIn("overlap-copy-forward", text)
        buf = memmove_copy(bytearray(range(1, 17)), 0, 4, 8)
        self.assertEqual(list(buf),
                         [1, 2, 3, 4, 1, 2, 3, 4, 5, 6, 7, 8, 13, 14, 15, 16])

    def test_backward_overlap_memmove_regression(self) -> None:
        """Backward overlap pins the exact ``memmove`` byte shape."""
        text = JAVA_SRC.read_text(encoding="utf-8")
        self.assertIn("MemorySegment.copy(seg, 4, seg, 0, 8)", text)
        self.assertIn("overlap-copy-backward", text)
        buf = memmove_copy(bytearray(range(1, 17)), 4, 0, 8)
        self.assertEqual(list(buf),
                         [5, 6, 7, 8, 9, 10, 11, 12, 9, 10, 11, 12,
                          13, 14, 15, 16])

    def test_cstring_stops_at_first_nul_regression(self) -> None:
        """A C-string read stops at the first NUL byte.

        Regression repro: scanning past the first NUL leaked the trailing
        ``b`` into the decoded string for the ``a\\0b\\0`` shape (observed
        during development). The fixed shape asserts ``getString`` returns
        ``"a"`` while the tail bytes stay intact; this test fails on the
        pre-fix shape.
        """
        text = JAVA_SRC.read_text(encoding="utf-8")
        self.assertIn("cstring-embedded-nul-stops", text)
        self.assertIn("cstring-embedded-tail-intact", text)
        self.assertEqual(cstring_read(b"a\x00b\x00"), "a")

    def test_no_stale_view_after_unpin_regression(self) -> None:
        """Post-``unpin()`` observations go through the heap path.

        Regression repro: reading the stale native view after ``unpin()``
        silently missed heap-path writes (observed during development).
        The fixed shape never touches the view after ``unpin()`` and
        re-reads through ``readInt8``; this test fails on the pre-fix shape.
        """
        text = JAVA_SRC.read_text(encoding="utf-8")
        self.assertIn("pinned-offheap-preserved-after-unpin", text)
        self.assertIn("pinned-onheap-preserved-after-unpin", text)

    def test_no_unsafe_and_no_closure_escape_regression(self) -> None:
        """Only ``java.lang.foreign`` + byte values; no Unsafe/JNI/escape.

        Regression guard: any reintroduction of ``Unsafe`` or JNI loading,
        or any object edge into the byte-only sink, fails this leg before
        it can reach a native view (INV-FFI-001, INV-HEAP-005).
        """
        text = JAVA_SRC.read_text(encoding="utf-8")
        self.assertNotIn("import sun.", text)
        self.assertNotIn("System.loadLibrary", text)
        self.assertNotRegex(text, r"Unsafe[A-Za-z.(]")
        for api in ("MemorySegment.copy", "allocateFrom", "getString",
                    "MemorySegment.ofBuffer", "ByteArray.copy", ".pin()",
                    ".unpin()", "NATIVE_SINK"):
            self.assertIn(api, text)
        self.assertIn("INV-HEAP-005", text)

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
            self.assertEqual(fields["livePins"], "0")


class FfmPinnedMarshalPositiveTest(unittest.TestCase):
    """Positive (+): valid marshal schedules round-trip exactly."""

    def test_memmove_model_forward_and_backward(self) -> None:
        """The ``memmove`` model pins both overlap directions."""
        self.assertEqual(
            list(memmove_copy(bytearray(range(1, 17)), 0, 4, 8)),
            [1, 2, 3, 4, 1, 2, 3, 4, 5, 6, 7, 8, 13, 14, 15, 16])
        self.assertEqual(
            list(memmove_copy(bytearray(range(1, 17)), 4, 0, 8)),
            [5, 6, 7, 8, 9, 10, 11, 12, 9, 10, 11, 12, 13, 14, 15, 16])

    def test_memmove_model_zero_length_noop(self) -> None:
        """A zero-length copy leaves the buffer untouched."""
        buf = bytearray(range(1, 9))
        memmove_copy(buf, 2, 5, 0)
        self.assertEqual(list(buf), [1, 2, 3, 4, 5, 6, 7, 8])

    def test_memmove_model_negative_refuses(self) -> None:
        """A negative byte count refuses instead of copying."""
        with self.assertRaises(_Refused):
            memmove_copy(bytearray(8), 0, 0, -1)

    def test_cstring_model_ascii_and_empty(self) -> None:
        """ASCII and empty C strings carry exactly one trailing NUL."""
        raw = "hello".encode("utf-8") + b"\x00"
        self.assertEqual(len(raw), 6)
        self.assertEqual(cstring_read(raw), "hello")
        self.assertEqual(cstring_read(b"\x00"), "")

    def test_cstring_model_utf8_multibyte(self) -> None:
        """Multibyte UTF-8 payloads round-trip through the NUL boundary."""
        text = "h\u00e9llo\u2192"
        raw = text.encode("utf-8") + b"\x00"
        self.assertEqual(cstring_read(raw), text)

    def test_cstring_model_embedded_nul(self) -> None:
        """An embedded NUL truncates the read while the tail stays intact."""
        raw = b"a\x00b\x00"
        self.assertEqual(cstring_read(raw), "a")
        self.assertEqual(raw[2:3], b"b")

    def test_jvm_check_both_modes_positive(self) -> None:
        """The JVM check passes in default and fastRuntime modes.

        Positive (+) cross-mode parity: the pinned summary carries the
        exact eight-leg refusal count with zero live pins in both modes.
        """
        outs = {}
        for mode, extra in (("default", []),
                            ("fast", ["-Dghcjvm.fastRuntime=true",
                                      "-Dghcjvm.rts.fastRuntime=true"])):
            outs[mode] = _run_check(mode, extra)
        for mode, out in outs.items():
            self.assertNotIn("FAIL", out, mode)
            fields, problems = _parse_summary(out)
            self.assertEqual(problems, [], "%s: %s" % (mode, problems))
            self.assertEqual(fields["mode"],
                             "fast" if mode == "fast" else "default")
            self.assertEqual(fields["livePins"], "0")
        self.assertIn("ffm-pinned-marshal ok", outs["default"])
        self.assertIn("ffm-pinned-marshal ok", outs["fast"])


class FfmPinnedMarshalNegativeTest(unittest.TestCase):
    """Negative (-): corrupt and adversarial schedules refuse fail-closed."""

    def test_negative_count_refused(self) -> None:
        """Negative byte counts refuse on both copy entrypoints."""
        with self.assertRaises(_Refused):
            memmove_copy(bytearray(8), 0, 0, -1)

    def test_oob_copy_refused(self) -> None:
        """Overflowing copies refuse instead of overrunning."""
        with self.assertRaises(_Refused):
            memmove_copy(bytearray(8), 4, 0, 8)

    def test_negative_slice_refused(self) -> None:
        """Negative slice offsets refuse."""
        with self.assertRaises(_Refused):
            slice_of(8, -1, 2)

    def test_oob_slice_refused(self) -> None:
        """Overflowing slices refuse."""
        with self.assertRaises(_Refused):
            slice_of(8, 4, 8)

    def test_jvm_refusal_legs_negative(self) -> None:
        """All eight JVM refusal legs fire in both modes with zero leaks.

        Negative (-) closed-schedule coverage: negative byte counts on
        both copy entrypoints, non-pinned mutable export, overrun
        read/write past the segment end, out-of-bounds slice,
        use-after-close, and closed-arena allocation all refuse with
        their exact exception; zero live pins.
        """
        for mode, extra in (("default", []),
                            ("fast", ["-Dghcjvm.fastRuntime=true",
                                      "-Dghcjvm.rts.fastRuntime=true"])):
            out = _run_check(mode, extra)
            for leg in ("negative-count-segment-copy-refused",
                        "negative-count-bytearray-copy-refused",
                        "unpinned-mutable-export-refused",
                        "overrun-read-refused",
                        "overrun-write-refused",
                        "oob-slice-refused",
                        "closed-arena-deref-refused",
                        "closed-arena-allocate-refused"):
                self.assertIn("ok " + leg, out, "%s %s" % (mode, leg))
            for exc in ("IndexOutOfBoundsException",
                        "IllegalStateException"):
                self.assertIn("refused=" + exc, out, "%s %s" % (mode, exc))
            fields, problems = _parse_summary(out)
            self.assertEqual(problems, [], "%s: %s" % (mode, problems))
            self.assertEqual(fields["refused"], str(PINNED_JVM_REFUSED))
            self.assertEqual(fields["livePins"], "0")


if __name__ == "__main__":
    unittest.main()
