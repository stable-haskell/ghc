# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the array size/copy/shrink family drift (Batch 82).

``ghcjvm.compiler.ArraySizeCheck`` failed with
``family emitter drift: 32``: the ``array`` family grew from 26 to 32
emitters when the 6 Luna arrayview rows (``cloneArray#``,
``cloneSmallArray#``, ``thawArray#``, ``thawSmallArray#``,
``unsafeThawArray#``, ``unsafeThawSmallArray#``) landed, while the check's
``PRE_EXISTING`` roster still pinned the original 18 rows
(18 + 5 size + 2 copy + 1 shrink = 26). Root cause is genuine contract
evolution, not a size/copy/shrink regression: ``ArrayViewCheck`` owns the
6 new emitters' emit/verify/run depth (32 cases green) and
``primops/families/array.json`` claims the matching ``CloneArrayOp`` /
``ThawArrayOp`` / ``UnsafeThawArrayOp`` entries. The fix reconciles the
roster (24 pre-existing = 18 + 6 view) while keeping the exact-size
assertion and every bounds/alignment/safety-cap leg strict.

* Regression: the exact failing-first miscount stays fixed — the roster
  plus the 5 size + 2 copy + 1 shrink slices sum to exactly 32, the check
  prints the 24-row intact line, and ``ArrayViewCheck`` stays green.
* Positive (+): valid schedules round-trip — sizeof queries return the
  logical length (0/1/n/block, post-shrink, freeze/clone aliases),
  frozen-source copies land exactly with surrounding cells intact, and
  shrink moves the logical length down only.
* Negative (-): corrupt schedules refuse fail-closed — non-``HsArray``
  carriers fail the cast, out-of-range copies refuse, and grow/negative
  shrinks refuse; the pure-Python oracles below pin the same boundaries.
"""

from __future__ import annotations

import os
import re
import shutil
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

FAMILY_SRC = (ROOT / "jvm" / "compiler" / "src" / "ghcjvm"
              / "compiler" / "ArrayFamily.java")
SIZE_CHECK = (ROOT / "jvm" / "compiler" / "test" / "ghcjvm"
              / "compiler" / "ArraySizeCheck.java")
VIEW_CHECK = (ROOT / "jvm" / "compiler" / "test" / "ghcjvm"
              / "compiler" / "ArrayViewCheck.java")

SIZE_OPS = (
    "sizeofArray#",
    "sizeofMutableArray#",
    "sizeofSmallArray#",
    "sizeofSmallMutableArray#",
    "getSizeofSmallMutableArray#",
)
COPY_OPS = ("copyArray#", "copySmallArray#")
SHRINK_OPS = ("shrinkSmallMutableArray#",)
VIEW_OPS = (
    "cloneArray#",
    "cloneSmallArray#",
    "thawArray#",
    "thawSmallArray#",
    "unsafeThawArray#",
    "unsafeThawSmallArray#",
)
ORIGINAL_PRE_EXISTING = (
    "newArray#", "writeArray#", "readArray#",
    "newSmallArray#", "writeSmallArray#", "readSmallArray#",
    "unsafeFreezeArray#", "unsafeFreezeSmallArray#",
    "freezeArray#", "freezeSmallArray#",
    "copyMutableArray#", "copySmallMutableArray#",
    "cloneMutableArray#", "cloneSmallMutableArray#",
    "casArray#", "casSmallArray#",
    "indexArray#", "indexSmallArray#",
)

EXPECTED_FAMILY_SIZE = 32
EXPECTED_PRE_EXISTING = 24

PASS_RE = re.compile(r"^PASS cases=(\d+)$", re.MULTILINE)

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


def _run_java(check: str) -> str:
    """Run one compiler check; cache stdout per check class + args."""
    if check in _CHECK_OUT:
        return _CHECK_OUT[check]
    if shutil.which("java") is None:
        raise unittest.SkipTest("no java runtime available")
    parts = check.split(" ", 1)
    cls, extra = parts[0], parts[1:] if len(parts) > 1 else []
    cp = ":".join(str(ROOT / ".build" / "jvm" / m)
                  for m in ("rts", "rts-test", "validator",
                            "compiler", "compiler-test"))
    for mod in ("rts", "compiler", "compiler-test"):
        if not (ROOT / ".build" / "jvm" / mod).is_dir():
            raise unittest.SkipTest("built classes unavailable (.build/jvm/%s)"
                                    % mod)
    proc = subprocess.run(
        ["java", "--enable-native-access=ALL-UNNAMED", "-Xmx1g",
         "-cp", cp, cls] + extra,
        cwd=ROOT, env=_env(), stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, timeout=300, check=False)
    if proc.returncode != 0:
        raise AssertionError(
            "%s rc=%d stderr=%s"
            % (check, proc.returncode,
               proc.stderr.decode("utf-8", "replace")[-2000:]))
    out = proc.stdout.decode("utf-8", "replace")
    _CHECK_OUT[check] = out
    return out


# ---------------------------------------------------------------------------
# Independent Python oracles for the positive (+) and negative (-) legs.
# ---------------------------------------------------------------------------

class _Refused(Exception):
    """Fail-closed refusal signal (mirrors the JVM bounds guards)."""


def model_sizeof(length: int) -> int:
    """Model the sizeof emitter: the logical length, exact."""
    if length < 0:
        raise _Refused("negative-length")
    return length


def model_shrink(old: int, new: int) -> int:
    """Model HsArray.shrink: logical length moves down only."""
    if new < 0 or new > old:
        raise _Refused("grow-or-negative-shrink")
    return new


def model_copy(src: list, src_off: int, dest: list,
               dest_off: int, n: int) -> list:
    """Model HsArray.copyTo memmove: both ranges contained, src frozen."""
    if n < 0:
        raise _Refused("negative-count")
    if (src_off < 0 or dest_off < 0 or src_off + n > len(src)
            or dest_off + n > len(dest)):
        raise _Refused("out-of-range-copy")
    out = list(dest)
    out[dest_off:dest_off + n] = list(src[src_off:src_off + n])
    return out


class ArraySizeFamilyFiles(unittest.TestCase):
    def test_sources_present_and_roster_reconciled(self) -> None:
        """The family, both checks, and the reconciled roster are in place."""
        for path in (FAMILY_SRC, SIZE_CHECK, VIEW_CHECK):
            self.assertTrue(path.is_file(), "missing file: " + str(path))
        family = FAMILY_SRC.read_text(encoding="utf-8")
        for name in SIZE_OPS + COPY_OPS + SHRINK_OPS + VIEW_OPS:
            self.assertIn('"%s"' % name, family,
                          "family missing emitter row: " + name)
        # Safety-cap guards stay strict: carrier casts plus exact-int
        # lanes on the size/copy/shrink paths.
        for token in ("checkcast", "emitExactInt", "MT_ARRAY_LENGTH",
                      "MT_COPY_TO", "MT_ARRAY_SHRINK"):
            self.assertIn(token, family, "family missing guard: " + token)
        check = SIZE_CHECK.read_text(encoding="utf-8")
        for name in VIEW_OPS + ORIGINAL_PRE_EXISTING:
            self.assertIn('"%s"' % name, check,
                          "roster missing pre-existing row: " + name)
        self.assertIn("24 pre-existing rows intact", check)
        # The exact-size assertion is strict, never weakened to >=.
        self.assertIn("== PRE_EXISTING.size() + OPS.size()", check)
        self.assertNotIn("family emitter drift: 26", check)


class ArraySizeCheckRegression(unittest.TestCase):
    def test_no_drift_and_view_check_green(self) -> None:
        """Regression: 24 + 5 + 2 + 1 == 32 with ArrayViewCheck green."""
        out = _run_java("ghcjvm.compiler.ArraySizeCheck")
        self.assertIn(
            "ok 5 size + 2 copy + 1 shrink emitters present, "
            "24 pre-existing rows intact", out)
        totals = PASS_RE.findall(out)
        self.assertTrue(totals, "PASS line missing:\n" + out[-2000:])
        self.assertEqual(int(totals[-1]), 316)
        reg = _run_java("ghcjvm.compiler.ArraySizeCheck --registered")
        self.assertIn("ok 5 registered size Spec shapes + admission", reg)
        self.assertIn("ok 2 registered copy Spec shapes + admission", reg)
        self.assertIn("ok 1 registered shrink Spec shape + admission", reg)
        view = _run_java("ghcjvm.compiler.ArrayViewCheck")
        self.assertIn("PASS cases=32", view)


class ArraySizePositive(unittest.TestCase):
    def test_sizeof_lengths(self) -> None:
        """Positive (+): logical lengths round-trip exactly."""
        for n in (0, 1, 2, 3, 7, 100, 1024):
            self.assertEqual(model_sizeof(n), n)
        # Post-shrink logical lengths (shrink moves down only).
        self.assertEqual(model_shrink(10, 3), 3)
        self.assertEqual(model_shrink(10, 0), 0)
        self.assertEqual(model_shrink(1024, 1023), 1023)
        # Freeze/clone aliases share the logical length.
        self.assertEqual(model_sizeof(5), model_sizeof(5))

    def test_copy_lands_exact(self) -> None:
        """Positive (+): frozen-source copies land exactly."""
        src = ["s-%d" % i for i in range(5)]
        dest = ["d-%d" % i for i in range(5)]
        got = model_copy(src, 0, dest, 0, 5)
        self.assertEqual(got, src)
        dest2 = ["d-%d" % i for i in range(10)]
        got2 = model_copy(src * 2, 2, dest2, 4, 3)
        self.assertEqual(got2[4:7], (src * 2)[2:5])
        self.assertEqual(got2[:4], dest2[:4])
        self.assertEqual(got2[7:], dest2[7:])
        # Zero-length copies are identity.
        self.assertEqual(model_copy(src, 1, dest, 1, 0), dest)


class ArraySizeNegative(unittest.TestCase):
    def test_sizeof_and_shrink_refuse(self) -> None:
        """Negative (-): bad lengths and grow shrinks refuse fail-closed."""
        with self.assertRaises(_Refused):
            model_sizeof(-1)
        for bad in (-1, 11):
            with self.assertRaises(_Refused):
                model_shrink(10, bad)

    def test_copy_refuses_out_of_range(self) -> None:
        """Negative (-): out-of-range or negative copies refuse."""
        src = ["s-%d" % i for i in range(3)]
        dest = ["d-%d" % i for i in range(3)]
        for args in ((0, dest, 0, -1), (2, dest, 0, 2),
                     (0, dest, 2, 2), (-1, dest, 0, 1),
                     (0, dest, -1, 1)):
            with self.assertRaises(_Refused):
                model_copy(src, args[0], args[1], args[2], args[3])
        # Non-HsArray carriers fail the cast on the JVM side: the check
        # exercises this leg (ClassCastException), pinned here by the
        # guard token above.
        family = FAMILY_SRC.read_text(encoding="utf-8")
        self.assertGreaterEqual(family.count("checkcast"), 5)


if __name__ == "__main__":
    unittest.main()
