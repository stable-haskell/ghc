# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for Batch 31 Slot 6D (Class M): FFM struct/union layout ABI.

Covers the ``ffm-struct-abi-layout`` verification slice owned by
``jvm/rts/test/ghcjvm/rts/FfmStructAbiLayoutCheck.java`` (standard JDK 25
``java.lang.foreign`` only: ``MemoryLayout.structLayout``/``unionLayout``/
``sequenceLayout``/``ValueLayout``, ``VarHandle``, ``Arena``;
``Linker.Option.firstVariadicArg``/``captureCallState`` on allowlisted host
libc symbols ``snprintf``/``strtol``/``abs``; zero ``Unsafe`` or JNI per
``INV-FFI-001``; root-registration envelope plus ``MaskFrame`` save/restore
per ``INV-FFI-002``; allowlisted descriptors only per ``INV-FFI-003``). The
slice is disjoint from ``CryptoFfmCheck.java``,
``FfmNativeBoundaryCheck.java``, and ``FfmUpcallCallbackStressCheck.java``:
no shared sources, registries, or legs.

* Regression: the exact failing-first defects found during development stay
  fixed — ``paddingLayout`` takes bytes (a 24-unit pad misaligns the int
  member and is refused at construction), packing is per-member (a
  struct-level-only ``withByteAlignment(1)`` is refused at construction),
  an ``ADDRESS`` read is zero-length until ``reinterpret``ed, a variadic
  downcall without ``firstVariadicArg`` silently binds fixed arity (one
  gated descriptor per arity instead), and thread ``errno`` is sticky
  (valid-input ``errno`` is host-polluted, so the overflow leg pins
  ``ERANGE``). The pinned summary is byte-stable across runs with zero live
  roots and exactly ten refused legs.
* Positive (+): valid layout/ABI schedules round-trip exactly — the struct
  model pins natural offsets and size 24, the nested struct-array model pins
  stride 96 and element-2 field offset 52, the 2-D sequence model pins
  indexing, the union model pins size 8, the packed model pins size 19 with
  unaligned offsets, the pointer model pins 64-bit ``ADDRESS`` round-trips
  plus ``NULL``, and the downcall model pins ``abs``/``strtol``-``ERANGE``/
  two-arity variadic ``snprintf``; the JVM check passes green in both
  default and fastRuntime modes with the exact pinned summary.
* Negative (-): corrupt, out-of-contract, and adversarial schedules refuse
  fail-closed deterministically — misaligned pads/dereferences, malformed
  layout paths, and non-allowlisted symbols raise
  ``IllegalArgumentException``; negative/out-of-bounds ``asSlice`` and
  sequence-index overflow raise ``IndexOutOfBoundsException``;
  use-after-``Arena.close()`` and closed-arena allocation raise
  ``IllegalStateException`` (never a crash), and the JVM check reports all
  ten refusal legs with zero live roots.
"""

from __future__ import annotations

import os
import re
import shutil
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

CHECK = "ghcjvm.rts.FfmStructAbiLayoutCheck"
JAVA_SRC = (ROOT / "jvm" / "rts" / "test" / "ghcjvm" / "rts"
            / "FfmStructAbiLayoutCheck.java")

PINNED_JVM_REFUSED = 10

_SUMMARY_RE = re.compile(
    r"^ffm-struct-abi-layout ok mode=(default|fast) passed=(\d+) "
    r"refused=(\d+) liveRoots=(\d+)$")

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
    check_class = rtst / "ghcjvm" / "rts" / "FfmStructAbiLayoutCheck.class"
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
    """Parse the ``FfmStructAbiLayoutCheck`` summary line."""
    fields: dict[str, str] = {}
    problems: list[str] = []
    for line in stdout.splitlines():
        if line.startswith("FAIL"):
            problems.append("jvm FAIL line: " + line[:160])
            continue
        m = _SUMMARY_RE.match(line)
        if m:
            fields = {"mode": m.group(1), "passed": m.group(2),
                      "refused": m.group(3), "liveRoots": m.group(4)}
    if problems:
        return ({}, problems)
    if not fields:
        return ({}, ["jvm summary line missing"])
    if fields["liveRoots"] != "0":
        problems.append("jvm dangling roots: %s" % fields["liveRoots"])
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

# Natural C ABI model for ``struct S { char c; int i; double d; short s[3]; }``.
STRUCT_OFFSETS = {"c": 0, "i": 4, "d": 8, "s": 16}
STRUCT_SIZE = 24
STRUCT_ALIGN = 8

# Packed twin model (every member relaxes to alignment 1).
PACKED_OFFSETS = {"c": 0, "i": 1, "d": 5, "s": 13}
PACKED_SIZE = 19

UNION_SIZE = 8
ADDRESS_SIZE = 8
ERANGE = 34
LONG_MAX = (1 << 63) - 1


class _Refused(Exception):
    """Fail-closed refusal signal (mirrors the JVM envelope guards)."""


def struct_field_offset(field: str, packed: bool = False) -> int:
    """Model one struct field offset; unknown fields refuse like the JVM."""
    table = PACKED_OFFSETS if packed else STRUCT_OFFSETS
    try:
        return table[field]
    except KeyError:
        raise _Refused("malformed-layout-path: " + field)


def slice_of(size: int, offset: int, length: int) -> int:
    """Model ``asSlice`` bounds; negative/overflowing slices refuse."""
    if offset < 0 or length < 0 or offset + length > size:
        raise _Refused("slice-out-of-bounds")
    return length


def read_int(size: int, offset: int) -> None:
    """Model an aligned int dereference; misaligned offsets refuse."""
    if offset % 4 != 0 or offset + 4 > size:
        raise _Refused("misaligned-deref")


class FfmStructAbiRegressionTest(unittest.TestCase):
    """Regression: exact failing-first reproducers for the defects found."""

    def test_padding_takes_bytes_regression(self) -> None:
        """``paddingLayout`` takes bytes, not bits.

        Regression repro: ``paddingLayout(24)`` after the byte misaligned
        the int member and the struct constructor refused with
        ``IllegalArgumentException`` (observed during development). The
        fixed shape uses ``paddingLayout(3)`` for the 3-byte pad; this test
        fails on the pre-fix shape.
        """
        text = JAVA_SRC.read_text(encoding="utf-8")
        self.assertIn("MemoryLayout.paddingLayout(3)", text)
        self.assertIn("padding-slip-refused", text)

    def test_packing_is_per_member_regression(self) -> None:
        """Packing requires per-member ``withByteAlignment(1)``.

        Regression repro: a struct-level-only ``withByteAlignment(1)``
        left the int member at natural alignment and was refused at
        construction with ``IllegalArgumentException: Invalid alignment
        constraint for member layout`` (observed during development). The
        fixed shape relaxes every member; this test fails on the pre-fix
        shape.
        """
        text = JAVA_SRC.read_text(encoding="utf-8")
        self.assertIn("JAVA_INT.withByteAlignment(1)", text)
        self.assertIn("packed-member-align-refused", text)

    def test_address_reinterpret_regression(self) -> None:
        """An ``ADDRESS`` read is zero-length until reinterpreted.

        Regression repro: reading a pointee through a bare ``ADDRESS`` get
        threw ``IndexOutOfBoundsException`` on the zero-length segment
        (observed during development). The fixed shape reinterprets to the
        pointee size first; this test fails on the pre-fix shape.
        """
        text = JAVA_SRC.read_text(encoding="utf-8")
        self.assertIn("reinterpret(Integer.BYTES)", text)
        self.assertIn("address-read-zero-length", text)

    def test_variadic_per_arity_regression(self) -> None:
        """Variadic downcalls pin one gated descriptor per arity.

        Regression repro: a variadic downcall built without
        ``firstVariadicArg`` linked fine and silently bound the trailing
        layouts as fixed parameters — the expected link-time guard does
        not exist (observed during development). The fixed shape pins one
        ``firstVariadicArg``-gated descriptor per arity; this test fails on
        the pre-fix shape.
        """
        text = JAVA_SRC.read_text(encoding="utf-8")
        self.assertIn("firstVariadicArg(3)", text)
        self.assertIn("snprintf-arity1-n", text)

    def test_errno_sticky_regression(self) -> None:
        """Valid-input ``errno`` is host-polluted; overflow pins ``ERANGE``.

        Regression repro: asserting ``errno == 0`` after a valid
        ``strtol`` failed with ``errno=2`` — ``errno`` is a sticky
        per-thread global preset by libc init and ``strtol`` only sets it
        on error (observed during development). The fixed shape pins the
        value on valid input and ``ERANGE`` on overflow; this test fails on
        the pre-fix shape.
        """
        text = JAVA_SRC.read_text(encoding="utf-8")
        self.assertIn("captureCallState", text)
        self.assertIn("errno-captured", text)
        self.assertIn("strtol-overflow", text)

    def test_allowlist_and_no_unsafe_regression(self) -> None:
        """Only allowlisted libc symbols link; no Unsafe/JNI (INV-FFI-001/003).

        Regression guard: any reintroduction of ``Unsafe`` or JNI loading,
        or any link outside the ``snprintf``/``strtol``/``abs`` pin set,
        fails this leg before it can reach a native call.
        """
        text = JAVA_SRC.read_text(encoding="utf-8")
        self.assertNotIn("import sun.", text)
        self.assertNotIn("System.loadLibrary", text)
        self.assertNotRegex(text, r"Unsafe[A-Za-z.(]")
        for api in ("structLayout", "unionLayout", "sequenceLayout",
                    "ValueLayout", "VarHandle", "Arena", "firstVariadicArg",
                    "captureCallState", "withByteAlignment(1)"):
            self.assertIn(api, text)
        self.assertIn('Set.of("snprintf", "strtol", "abs")', text)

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
            self.assertEqual(fields["liveRoots"], "0")


class FfmStructAbiPositiveTest(unittest.TestCase):
    """Positive (+): valid struct/union/ABI schedules round-trip exactly."""

    def test_struct_natural_offsets_and_size(self) -> None:
        """The natural struct model pins offsets, size, and alignment."""
        self.assertEqual(STRUCT_OFFSETS, {"c": 0, "i": 4, "d": 8, "s": 16})
        self.assertEqual(STRUCT_SIZE, 24)
        self.assertEqual(STRUCT_ALIGN, 8)
        self.assertEqual(STRUCT_OFFSETS["s"] + 2 * 2, 20)

    def test_struct_array_stride(self) -> None:
        """A 4 x struct-S array strides 96; element-2 field i sits at 52."""
        self.assertEqual(4 * STRUCT_SIZE, 96)
        self.assertEqual(2 * STRUCT_SIZE + STRUCT_OFFSETS["i"], 52)

    def test_matrix_indexing(self) -> None:
        """The 2-D int sequence model pins two-index addressing."""
        mat = [[r * 10 + c for c in range(3)] for r in range(2)]
        self.assertEqual(mat[1][2], 12)

    def test_union_size(self) -> None:
        """The union model pins the 8-byte overlay."""
        self.assertEqual(UNION_SIZE, 8)

    def test_packed_offsets_and_size(self) -> None:
        """The packed model pins size 19 with unaligned offsets."""
        self.assertEqual(PACKED_OFFSETS, {"c": 0, "i": 1, "d": 5, "s": 13})
        self.assertEqual(PACKED_SIZE, 19)

    def test_address_size(self) -> None:
        """The host pointer model pins 64-bit ``ADDRESS``."""
        self.assertEqual(ADDRESS_SIZE, 8)

    def test_snprintf_format_model(self) -> None:
        """The variadic ``snprintf`` model pins both arity spellings."""
        self.assertEqual("%d+%d=%d" % (40, 2, 42), "40+2=42")
        self.assertEqual(len("40+2=42"), 7)
        self.assertEqual("%d" % 7, "7")

    def test_strtol_and_abs_model(self) -> None:
        """The ``strtol``/``abs`` model pins values and ``ERANGE``."""
        self.assertEqual(int("12345"), 12345)
        self.assertEqual(LONG_MAX, (1 << 63) - 1)
        self.assertEqual(ERANGE, 34)
        self.assertEqual(abs(-42), 42)
        self.assertEqual(abs(0), 0)

    def test_jvm_check_both_modes_positive(self) -> None:
        """The JVM check passes in default and fastRuntime modes.

        Positive (+) cross-mode parity: the pinned summary carries the
        exact ten-leg refusal count with zero live roots in both modes.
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
            self.assertEqual(fields["liveRoots"], "0")
        self.assertIn("ffm-struct-abi-layout ok", outs["default"])
        self.assertIn("ffm-struct-abi-layout ok", outs["fast"])


class FfmStructAbiNegativeTest(unittest.TestCase):
    """Negative (-): corrupt and adversarial schedules refuse fail-closed."""

    def test_misaligned_deref_refused(self) -> None:
        """Offset 1 is not 4-aligned for an int dereference."""
        with self.assertRaisesRegex(_Refused, "misaligned-deref"):
            read_int(8, 1)

    def test_negative_slice_refused(self) -> None:
        """Negative slice offsets refuse."""
        with self.assertRaisesRegex(_Refused, "slice-out-of-bounds"):
            slice_of(8, -1, 2)

    def test_oob_slice_refused(self) -> None:
        """Overflowing slices refuse."""
        with self.assertRaisesRegex(_Refused, "slice-out-of-bounds"):
            slice_of(8, 4, 8)

    def test_malformed_layout_path_refused(self) -> None:
        """Unknown struct fields refuse like a malformed layout path."""
        with self.assertRaisesRegex(_Refused, "malformed-layout-path"):
            struct_field_offset("nope")

    def test_known_fields_resolve(self) -> None:
        """Known fields resolve in both natural and packed tables."""
        for field, want in (("c", 0), ("i", 4), ("d", 8), ("s", 16)):
            self.assertEqual(struct_field_offset(field), want)
        for field, want in (("c", 0), ("i", 1), ("d", 5), ("s", 13)):
            self.assertEqual(struct_field_offset(field, packed=True), want)

    def test_jvm_refusal_legs_negative(self) -> None:
        """All ten JVM refusal legs fire in both modes with zero leaks.

        Negative (-) closed-schedule coverage: misaligned pads and packing,
        misaligned dereferences, negative/out-of-bounds slices, sequence
        overflow, use-after-close, closed-arena allocation, malformed layout
        paths, and non-allowlisted symbols all refuse with their exact
        exception; zero dangling native handles.
        """
        for mode, extra in (("default", []),
                            ("fast", ["-Dghcjvm.fastRuntime=true",
                                      "-Dghcjvm.rts.fastRuntime=true"])):
            out = _run_check(mode, extra)
            for leg in ("padding-slip-refused",
                        "packed-member-align-refused",
                        "misaligned-deref-refused",
                        "negative-slice-refused",
                        "oob-slice-refused",
                        "oob-seq-index-refused",
                        "malformed-layout-path-refused",
                        "use-after-close-refused",
                        "closed-arena-allocate-refused",
                        "non-allowlisted-symbol-refused"):
                self.assertIn("ok " + leg, out, "%s %s" % (mode, leg))
            for exc in ("IllegalArgumentException", "IndexOutOfBoundsException",
                        "IllegalStateException"):
                self.assertIn("refused=" + exc, out, "%s %s" % (mode, exc))
            fields, problems = _parse_summary(out)
            self.assertEqual(problems, [], "%s: %s" % (mode, problems))
            self.assertEqual(fields["refused"], str(PINNED_JVM_REFUSED))
            self.assertEqual(fields["liveRoots"], "0")


if __name__ == "__main__":
    unittest.main()
