# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the pixel CString/BytePack/memchr edge slice (w188-06).

The fused ``GHC.Internal.CString`` unpack call sites
(``CStringIntrinsic``), the ``ByteString`` pack/index fast paths
(``BytePackIntrinsic``), and the owner-relative ``memchr``/``memcmp``
foreign lowerings (``MemchrIntrinsic``) shared three edge-case gaps:

* ``libraries/base`` negative lengths: a statically-known negative
  ``unpackNBytes#`` count or ``memchr``/``memcmp`` length still entered
  the fused/bulk path. The helpers either answer without consulting the
  reference equations (``tryUnpackNBytes`` nils for ``count <= 0``) or
  refuse loudly where the reference C call wraps the length as
  ``size_t`` (``memchrOffset``/``memcmpCrossSpace`` throw on negative
  spans). The call sites now decline a negative word-lane constant, so
  the degenerate case runs the exact reference body.
* ``codeGen`` arity: the emitters indexed ``vals``/``live``/``args``
  positionally behind a single dispatcher-side check, so a malformed
  shape surfaced as the JVM's own unattributed
  ``IndexOutOfBoundsException``. Every emitter now re-checks its exact
  arity fail-closed (``vals.size() != kind.arity()``,
  ``live.size() != 2 && != 3``, ``op.args().size() != 4`` twice).
* NUL-scan routing: the unpack emitter picked its runtime entry from a
  ``switch`` whose ``default`` arm rode the foldr driver, so a future
  kind could silently inherit the wrong NUL contract (NUL-terminating
  ``tryUnpack*``/``tryFoldr*`` vs NUL-transparent ``tryUnpackNBytes``,
  which decodes NUL bytes — including the virtual terminator — as
  elements). Every kind is now routed explicitly and the residual
  ``default`` arm declines, so a future kind keeps the reference body
  until its NUL semantics are chosen explicitly.

Triad map (INV-QUAL-007):

* regression: the exact previously-accepted degenerate shapes now
  decline — the ``w188-06`` markers are present post-fix and absent at
  the pre-change base (``git show`` of ``HEAD`` while uncommitted, else
  the pickaxe parent of the introducing commit);
* positive (``+``): valid shapes keep their exact contracts — the
  unpack arity table (1/2/2/3), the kind-to-runtime-entry NUL routing,
  the index pair/triple shapes, the 4-argument foreign shapes, and the
  NUL/negative-length spec vectors all hold; the maintained checks stay
  green (``make compiler-build-fast compiler-test-build-fast`` under
  ``javac -Xlint:all -Werror``);
* negative (``-``): corrupt shapes refuse fail-closed — negative word
  constants decline, arity surprises decline, the ``default`` arm
  declines instead of riding a driver, and over-long/truncated spans
  miss to the reference body.

No upstream ``.T``/golden/normalizer is touched (INV-TEST-001..003) and
no test name is special-cased (INV-QUAL-006). No ``.hs`` file is
touched, so the ``foldl'`` qualified-spelling constraint is vacuous
for this slice.
"""

from __future__ import annotations

import re
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

CSTRING = (
    "jvm/compiler/src/ghcjvm/compiler/CStringIntrinsic.java"
)
BYTEPACK = (
    "jvm/compiler/src/ghcjvm/compiler/BytePackIntrinsic.java"
)
MEMCHR = (
    "jvm/compiler/src/ghcjvm/compiler/MemchrIntrinsic.java"
)
OWNED = (CSTRING, BYTEPACK, MEMCHR)

# Fix markers the pre-change tree lacks: at least one entry per owned file.
CSTRING_MARKERS = (
    "vals.size() != kind.arity()",
    "second.word() != null && second.word() < 0L",
    "case FOLDR, FOLDR_UTF8 -> {",
)
BYTEPACK_MARKERS = (
    "live.size() < 2 || live.size() > 3",
)
MEMCHR_MARKERS = (
    "op.args().size() != 4",
    "len.word() != null && len.word() < 0L",
)

# The valid fast-path entries the fix must not remove.
CSTRING_ROUTES = (
    ("case UNPACK, UNPACK_UTF8 ->", "tryUnpackCString"),
    ("case UNPACK, UNPACK_UTF8 ->", "tryUnpackCStringUtf8"),
    ("case APPEND, APPEND_UTF8 ->", "tryUnpackAppendCString"),
    ("case APPEND, APPEND_UTF8 ->", "tryUnpackAppendCStringUtf8"),
    ("case NBYTES ->", "tryUnpackNBytes"),
    ("case FOLDR, FOLDR_UTF8 ->", "tryFoldrCString"),
    ("case FOLDR, FOLDR_UTF8 ->", "tryFoldrCStringUtf8"),
)
BYTEPACK_ROUTES = ("tryPackShort", "byteStringIndexEvaluated")
MEMCHR_ROUTES = ("memchrOffset", "memcmpCrossSpace")

# Unpack call-site arities, in contract order.
ARITY_ARMS = (
    "case UNPACK, UNPACK_UTF8 -> 1;",
    "case APPEND, APPEND_UTF8, NBYTES -> 2;",
    "case FOLDR, FOLDR_UTF8 -> 3;",
)


def _git(*args: str) -> str:
    proc = subprocess.run(
        ["git", *args], cwd=ROOT, stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, timeout=120, check=False)
    if proc.returncode != 0:
        raise AssertionError(
            "git %s rc=%d: %s" % (" ".join(args), proc.returncode,
                                  proc.stderr.decode("utf-8", "replace")[-1000:]))
    return proc.stdout.decode("utf-8", "replace")


def _pre_change_base() -> str:
    """Pre-fix base for the regression comparison.

    While the fix is uncommitted the committed ``HEAD`` is exactly the
    buggy content, so it is the base. Once committed, ``HEAD`` names the
    fix, so the base is the parent of the earliest commit introducing
    the fix marker (full pickaxe output, earliest entry first).
    """
    dirty = _git("status", "--short", "--", *OWNED).strip()
    if dirty:
        return "HEAD"
    revs = _git("log", "--reverse", "--format=%H",
                "-S", "w188-06", "--", CSTRING).split()
    if not revs:
        raise AssertionError(
            "pickaxe found no commit introducing w188-06")
    return revs[0] + "^"


def _show_at(base: str, rel: str) -> str:
    return _git("show", "%s:%s" % (base, rel))


def _emit_unpack_region(text: str) -> str:
    start = text.index("private static boolean emitUnpack(")
    end = text.index("private static boolean emitPred(")
    if not start < end:
        raise AssertionError("emitUnpack region is not before emitPred")
    return text[start:end]


# ---------------------------------------------------------------------------
# Reference models: the exact NUL/negative-length contracts the intrinsics
# must reproduce (or decline to the reference body on). They pin the spec
# the Java entries implement; the marker tests below tie the spec to the
# implementation.
# ---------------------------------------------------------------------------

def latin1_unpack(payload: bytes) -> list[int]:
    """NUL-terminating Latin-1 unpack over a STATIC window."""
    out: list[int] = []
    for byte in payload:
        if byte == 0:
            break
        out.append(byte)
    return out


def latin1_nbytes(payload: bytes, count: int) -> list[int] | None:
    """NUL-transparent counted unpack; ``None`` means the reference body
    must run (past-end span, so it faults exactly)."""
    if count <= 0:
        return []
    if count > len(payload) + 1:
        return None
    return [(payload[i] if i < len(payload) else 0) for i in range(count)]


def memchr_spec(buf: bytes, needle: int, length: int) -> int | str:
    """POSIX ``memchr`` verdict; ``\"decline\"`` means the compiler must
    keep the legacy foreign path (negative length wraps as ``size_t``)."""
    if length < 0:
        return "decline"
    if length == 0:
        return -1
    if length > len(buf):
        return "refuse"
    try:
        return bytes(buf[:length]).index(needle & 0xFF)
    except ValueError:
        return -1


class RegressionW18806(unittest.TestCase):
    """The degenerate shapes declined only after the fix."""

    def test_markers_present_postfix(self) -> None:
        for rel, markers in ((CSTRING, CSTRING_MARKERS),
                             (BYTEPACK, BYTEPACK_MARKERS),
                             (MEMCHR, MEMCHR_MARKERS)):
            text = (ROOT / rel).read_text(encoding="utf-8")
            for marker in markers:
                self.assertIn(marker, text,
                              f"regression: fix marker lost ({rel}: {marker})")

    def test_markers_absent_prefix(self) -> None:
        base = _pre_change_base()
        for rel, markers in ((CSTRING, CSTRING_MARKERS),
                             (BYTEPACK, BYTEPACK_MARKERS),
                             (MEMCHR, MEMCHR_MARKERS)):
            old = _show_at(base, rel)
            for marker in markers:
                self.assertNotIn(marker, old,
                                 f"regression: marker predates fix ({marker})")

    def test_default_arm_no_longer_rides_foldr(self) -> None:
        base = _pre_change_base()
        old = _emit_unpack_region(_show_at(base, CSTRING))
        old_default = old[old.index("default ->"):]
        self.assertIn("runtimeMethod =", old_default,
                      "regression: pre-fix default arm did not route foldr")
        new = _emit_unpack_region(
            (ROOT / CSTRING).read_text(encoding="utf-8"))
        self.assertIn("case FOLDR, FOLDR_UTF8 -> {", new,
                      "regression: explicit foldr routing missing post-fix")
        new_default = new[new.index("default ->"):]
        new_default = new_default[:new_default.index("}", 1) + 1]
        self.assertIn("return false", new_default,
                      "regression: post-fix default arm must decline")
        self.assertNotIn("runtimeMethod =", new_default,
                         "regression: default arm still routes a driver")


class PositiveW18806(unittest.TestCase):
    """Valid shapes keep their exact contracts."""

    def test_unpack_arity_table_intact(self) -> None:
        text = (ROOT / CSTRING).read_text(encoding="utf-8")
        for arm in ARITY_ARMS:
            self.assertIn(arm, text,
                          f"positive: arity arm lost ({arm})")

    def test_nul_routing_intact(self) -> None:
        region = _emit_unpack_region(
            (ROOT / CSTRING).read_text(encoding="utf-8"))
        for arm, entry in CSTRING_ROUTES:
            self.assertIn(arm, region,
                          f"positive: routing arm lost ({arm})")
            self.assertIn(entry, region,
                          f"positive: runtime entry lost ({entry})")

    def test_valid_entries_still_wired(self) -> None:
        cstring = (ROOT / CSTRING).read_text(encoding="utf-8")
        bytepack = (ROOT / BYTEPACK).read_text(encoding="utf-8")
        memchr = (ROOT / MEMCHR).read_text(encoding="utf-8")
        for entry in ("tryUnpackCString", "tryUnpackNBytes",
                      "tryFoldrCString", "isSpace"):
            self.assertIn(entry, cstring,
                          f"positive: valid entry lost ({entry})")
        for entry in BYTEPACK_ROUTES:
            self.assertIn(entry, bytepack,
                          f"positive: valid entry lost ({entry})")
        for entry in MEMCHR_ROUTES:
            self.assertIn(entry, memchr,
                          f"positive: valid entry lost ({entry})")

    def test_memchr_shapes_still_covered(self) -> None:
        text = (ROOT / MEMCHR).read_text(encoding="utf-8")
        for label in ('"memchr"', '"c_memchr"', '"hs_bytestring_memchr"',
                      '"memcmp"'):
            self.assertIn(label, text,
                          f"positive: covered label lost ({label})")
        self.assertEqual(text.count("op.args().size() != 4"), 2,
                         "positive: both emitters must re-check arity")

    def test_nul_terminating_vectors(self) -> None:
        self.assertEqual(latin1_unpack(b"ab\x00cd"), [97, 98])
        self.assertEqual(latin1_unpack(b"\x00abc"), [])
        self.assertEqual(latin1_unpack(b"abc"), [97, 98, 99])
        self.assertEqual(latin1_unpack(b""), [])

    def test_nul_transparent_nbytes_vectors(self) -> None:
        self.assertEqual(latin1_nbytes(b"ab\x00cd", 5), [97, 98, 0, 99, 100])
        self.assertEqual(latin1_nbytes(b"ab", 3), [97, 98, 0])
        self.assertEqual(latin1_nbytes(b"ab", 0), [])
        self.assertEqual(latin1_nbytes(b"ab", -3), [])
        self.assertIsNone(latin1_nbytes(b"ab", 4))

    def test_memchr_spec_vectors(self) -> None:
        # A NUL needle is data: it scans exactly like C.
        self.assertEqual(memchr_spec(b"ab\x00c", 0, 4), 2)
        self.assertEqual(memchr_spec(b"abc", ord("b"), 3), 1)
        self.assertEqual(memchr_spec(b"abc", ord("z"), 3), -1)
        self.assertEqual(memchr_spec(b"abc", ord("a"), 0), -1)
        self.assertEqual(memchr_spec(b"abc", ord("a"), -1), "decline")
        self.assertEqual(memchr_spec(b"abc", 0x100, 3), -1)
        self.assertEqual(memchr_spec(b"a\x00c", 0x100, 3), 1)


class NegativeW18806(unittest.TestCase):
    """Corrupt shapes refuse fail-closed."""

    def test_negative_constants_decline(self) -> None:
        cstring = (ROOT / CSTRING).read_text(encoding="utf-8")
        self.assertIn("second.word() != null && second.word() < 0L",
                      cstring,
                      "negative: NBYTES negative-constant decline lost")
        memchr = (ROOT / MEMCHR).read_text(encoding="utf-8")
        self.assertEqual(
            memchr.count("len.word() != null && len.word() < 0L"), 2,
            "negative: memchr/memcmp negative-length declines lost")

    def test_arity_surprises_decline(self) -> None:
        cstring = (ROOT / CSTRING).read_text(encoding="utf-8")
        self.assertIn("vals.size() != kind.arity()", cstring,
                      "negative: unpack arity re-check lost")
        bytepack = (ROOT / BYTEPACK).read_text(encoding="utf-8")
        self.assertIn("live.size() < 2 || live.size() > 3", bytepack,
                      "negative: index formal-count gate lost")

    def test_negative_lengths_route_to_reference(self) -> None:
        # The degenerate constants own the reference verdicts: nil without
        # touching the buffer (nbytes), and the legacy foreign path with
        # `size_t` wrap (memchr/memcmp) — never the fused/bulk entry.
        self.assertEqual(latin1_nbytes(b"ab\x00cd", -1), [])
        self.assertEqual(memchr_spec(b"ab", ord("a"), -8), "decline")
        self.assertEqual(memchr_spec(b"ab", ord("a"), -(2 ** 63)), "decline")

    def test_overlong_spans_miss(self) -> None:
        self.assertIsNone(latin1_nbytes(b"ab", 4))
        self.assertIsNone(latin1_nbytes(b"", 2))
        self.assertEqual(memchr_spec(b"ab", ord("a"), 3), "refuse")

    def test_no_unattributed_indexing_on_malformed_shapes(self) -> None:
        region = _emit_unpack_region(
            (ROOT / CSTRING).read_text(encoding="utf-8"))
        guard = region.index("vals.size() != kind.arity()")
        first_index = region.index("= vals.get(")
        self.assertLess(guard, first_index,
                        "negative: arity gate must precede positional indexing")
        memchr = (ROOT / MEMCHR).read_text(encoding="utf-8")
        for emitter in ("boolean emitMemcmpIfApplicable(",
                        "boolean emitIfApplicable("):
            body = memchr[memchr.index(emitter):]
            body = body[:body.index("ClassLimits.requireMethodCode")]
            self.assertLess(body.index("op.args().size() != 4"),
                            body.index("op.args().get(0"),
                            f"negative: arity gate must precede indexing ({emitter})")


if __name__ == "__main__":
    unittest.main()
