# SPDX-License-Identifier: Apache-2.0
"""Pixel W159 StaticPtr / RTS boundary triad.

Regression
  ``hs_spt_keys`` in ``jvm/rts/src/ghcjvm/rts/MallocOps.java`` allocated a
  fresh 16-byte key buffer out of the process-lifetime ``SPT_ARENA`` for
  every key on every enumeration call. Upstream (``rts/StaticPtrTable.c``)
  instead hands out pointers to the table's own per-key storage: zero
  allocation per call, and the same key keeps the same address across
  calls for the table's lifetime. The old shape therefore leaked 16 bytes
  per key per ``staticPtrKeys`` call and moved every key's address on
  every call, so no caller could retain a key pointer across calls.

Fix (owned: ``jvm/rts/src/ghcjvm/rts/MallocOps.java`` only):
``SPT_KEY_IMAGES`` mints each fingerprint's 16-byte native-order
``(w0, w1)`` image once (8-aligned, arena lifetime; see Note [SPT key
images]) and ``hs_spt_keys`` publishes those stable addresses.
``registerStaticPtr`` (first registration wins), ``hs_spt_lookup``
(null key / miss -> ``NULL``, hit -> ``HeapAddrOps`` identity address so
``addrToAny#`` inverts), ``hs_spt_key_count``, truncation, degenerate
arguments, and concurrent registration already matched upstream and are
unchanged; the new ``ghcjvm.rts.StaticPtrTableCheck`` pins all of them.

INV-QUAL-007 triad mapping (all legs live in this module):

* regression: the pre-fix ``hs_spt_keys`` body (per-call
  ``SPT_ARENA.allocate`` replayed from the fixed source) fails the
  stable-image predicate, while the fixed source passes it; the
  ``stable image address across calls`` legs of
  ``StaticPtrTableCheck`` go red on the replayed shape by construction.
* positive (+): the fixed source carries exactly one
  ``Note [SPT key images]`` definition with ``See`` references at both
  use sites; ``putIfAbsent`` first-wins registration, all three
  ``hs_spt_*`` intercepts, and the ``NULL``/``0`` fail-closed returns
  are present; ``StaticPtrTableCheck`` passes end to end with 0
  failures (hit/miss/null-key lookup, managed roundtrip, duplicate
  first-wins, full/truncated/stable enumeration, zero fingerprint,
  8-thread x 32-key concurrent registration with a shared duplicate).
* negative (-): corrupt and degenerate inputs fail closed
  deterministically at runtime (null key pointer, missing key
  argument, and unknown fingerprint all answer ``NULL``; null out
  pointer, zero/negative ``max``, and missing arguments all answer
  ``0``; a ``MANAGED`` identity address as key/out carrier refuses
  loudly with ``REFUSED`` instead of misreading memory); the ``See
  Note`` cross-references in ``MallocOps.java`` resolve
  bidirectionally through ``lint_ghc_quality.scan_notes``.
"""

from __future__ import annotations

import os
import re
import subprocess
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"

MALLOPS = ROOT / "jvm/rts/src/ghcjvm/rts/MallocOps.java"
CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/StaticPtrTableCheck.java"

NOTE_TITLE = "SPT key images"

if os.environ.get("BUILD_ROOT"):
    _br = Path(os.environ["BUILD_ROOT"])
    BUILD_ROOT = _br if _br.is_absolute() else ROOT / _br
else:
    BUILD_ROOT = ROOT / ".build"
RTS = BUILD_ROOT / "jvm" / "rts"
RTS_TEST = BUILD_ROOT / "jvm" / "rts-test"

JAVA_HOME = Path(os.environ.get(
    "JAVA_HOME", "/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3"
    "/Library/Java/JavaVirtualMachines/temurin-25.jdk/Contents/Home"))
JAVA = JAVA_HOME / "bin" / "java"


def _load(name: str):
    import importlib.util

    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


lint = _load("lint_ghc_quality")


def _run_java(main_class: str) -> subprocess.CompletedProcess:
    return subprocess.run(
        [str(JAVA), "-Xmx1g", "-Xverify:all",
         "-cp", str(RTS) + os.pathsep + str(RTS_TEST), main_class],
        cwd=str(ROOT), capture_output=True, text=True, timeout=600)


def _extract_case_body(source: str, symbol: str) -> str:
    """Return the brace-matched ``case "<symbol>" -> { ... }`` body."""
    marker = 'case "%s" -> {' % symbol
    start = source.find(marker)
    if start < 0:
        raise AssertionError("intercept case %s not found" % symbol)
    depth = 0
    for pos in range(source.index("{", start), len(source)):
        ch = source[pos]
        if ch == "{":
            depth += 1
        elif ch == "}":
            depth -= 1
            if depth == 0:
                return source[start:pos + 1]
    raise AssertionError("unbalanced braces in case %s" % symbol)


def _stable_image_predicate(source: str) -> bool:
    """True when ``hs_spt_keys`` publishes stable per-key images.

    The fixed shape reads each address from ``sptKeyImage`` (backed by
    Note [SPT key images]) and performs no per-call arena allocation in
    the enumeration loop.
    """
    body = _extract_case_body(source, "hs_spt_keys")
    return "sptKeyImage(" in body and "SPT_ARENA.allocate" not in body


def _pre_fix_synthesis(source: str) -> str:
    """Replay the per-call allocator shape from the fixed source.

    Replaces the stable-image publication with a fresh 16-byte arena
    buffer per key per call, mirroring the pre-fix bytes. The replay
    must fail the stability predicate, proving the test observes the
    defect rather than the fix.
    """
    fixed = (
        "              sptKeyImage(k).address());"
    )
    if fixed not in source:
        raise AssertionError(
            "stable publication changed; update the synthesis replay")
    replay = source.replace(
        "          out.set(\n"
        "              java.lang.foreign.ValueLayout.JAVA_LONG_UNALIGNED,\n"
        "              (long) count * 8L,\n"
        + fixed,
        "          java.lang.foreign.MemorySegment keySeg = SPT_ARENA.allocate(16, 8);\n"
        "          keySeg.set(java.lang.foreign.ValueLayout.JAVA_LONG_UNALIGNED, 0, k.w0());\n"
        "          keySeg.set(java.lang.foreign.ValueLayout.JAVA_LONG_UNALIGNED, 8, k.w1());\n"
        "          out.set(\n"
        "              java.lang.foreign.ValueLayout.JAVA_LONG_UNALIGNED,\n"
        "              (long) count * 8L,\n"
        "              keySeg.address());",
        1)
    if _stable_image_predicate(replay):
        raise AssertionError("synthesis replay still passes the predicate")
    return replay


class StaticPtrTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        missing = [p for p in (RTS, RTS_TEST) if not p.is_dir()]
        if missing or not JAVA.is_file():
            raise unittest.SkipTest(
                "missing build inputs (run $MAKE rts-build-fast "
                "rts-test-build-fast): %s" % missing)
        cls.source = MALLOPS.read_text(encoding="utf-8")

    def test_regression_prefixed_shape_fails_predicate(self):
        """Pre-fix per-call allocation fails; fixed source passes."""
        replay = _pre_fix_synthesis(self.source)
        self.assertFalse(_stable_image_predicate(replay),
                         "predicate must fail on the pre-fix replay")
        self.assertTrue(_stable_image_predicate(self.source),
                        "predicate must pass on the fixed source")
        self.assertIn("SPT_KEY_IMAGES", replay,
                      "replay keeps the table; only the loop shape regresses")

    def test_positive_note_discipline(self):
        """Exactly one Note definition with See references at use sites."""
        defs, refs = lint.scan_notes(
            MALLOPS, "jvm/rts/src/ghcjvm/rts/MallocOps.java", ".java")
        mine_defs = [d for d in defs if d["title"] == NOTE_TITLE]
        mine_refs = [r for r in refs if r["title"] == NOTE_TITLE]
        self.assertEqual(
            len(mine_defs), 1,
            "expected exactly one Note [%s], got %s" % (NOTE_TITLE, mine_defs))
        self.assertGreaterEqual(
            len(mine_refs), 2,
            "expected See references at cache and enumeration sites, got %s"
            % mine_refs)

    def test_positive_boundary_shape(self):
        """Registration, intercepts, and fail-closed returns are present."""
        self.assertIn("STATIC_PTR_TABLE.putIfAbsent(new SptKey(w0, w1), con)",
                      self.source)
        for symbol in ("hs_spt_lookup", "hs_spt_key_count", "hs_spt_keys"):
            with self.subTest(symbol=symbol):
                self.assertIn('case "%s" -> {' % symbol, self.source)
                self.assertIn(symbol, self.source)
        self.assertIn('"hs_spt_lookup", "hs_spt_key_count", "hs_spt_keys"',
                      self.source)
        lookup = _extract_case_body(self.source, "hs_spt_lookup")
        self.assertGreaterEqual(
            lookup.count("return Addr.nullAddr();"), 3,
            "lookup must fail closed on missing arg, null key, and miss")
        keys = _extract_case_body(self.source, "hs_spt_keys")
        self.assertGreaterEqual(
            keys.count("return 0L;"), 3,
            "keys must fail closed on missing args, null out, and max<=0")

    def test_positive_check_green(self):
        """StaticPtrTableCheck passes end to end with 0 failures."""
        proc = _run_java("ghcjvm.rts.StaticPtrTableCheck")
        self.assertEqual(
            proc.returncode, 0,
            "StaticPtrTableCheck failed:\n" + proc.stdout + proc.stderr)
        match = re.search(r"staticptrtable-cases (\d+)", proc.stdout)
        self.assertIsNotNone(
            match, "missing summary line:\n" + proc.stdout + proc.stderr)
        count = int(match.group(1))
        self.assertGreaterEqual(
            count, 100,
            "expected the full lookup/enumerate/boundary/refusal/concurrent "
            "coverage, got %d cases" % count)

    def test_negative_fail_closed_runtime(self):
        """Degenerate inputs answer NULL/0 and bad carriers refuse."""
        proc = _run_java("ghcjvm.rts.StaticPtrTableCheck")
        self.assertEqual(proc.returncode, 0, proc.stdout + proc.stderr)
        self.assertIn("staticptrtable-cases", proc.stdout)
        check_src = CHECK.read_text(encoding="utf-8")
        for leg in ("miss returns nullAddr",
                    "null key pointer returns nullAddr",
                    "null out pointer yields 0",
                    "negative max yields 0",
                    "managed key carrier refuses",
                    "managed out carrier refuses",
                    "racy duplicate is one contender"):
            with self.subTest(leg=leg):
                self.assertIn('"%s"' % leg, check_src)

    def test_lane_owns_only_its_files(self):
        """This lane's diff stays inside its three owned files."""
        allowed = {
            "jvm/rts/src/ghcjvm/rts/MallocOps.java",
            "jvm/rts/test/ghcjvm/rts/StaticPtrTableCheck.java",
            "tests/foundation/test_pixel_w159_rts_staticptr_triad.py",
        }
        owned_dirty = subprocess.run(
            ["git", "status", "--short", "-uno", "--", *sorted(allowed)],
            cwd=str(ROOT), capture_output=True, text=True, timeout=60)
        self.assertEqual(owned_dirty.returncode, 0, owned_dirty.stderr)
        if not owned_dirty.stdout.strip():
            # Already committed on history: verify the introducing commit scope.
            commit = subprocess.run(
                ["git", "log", "-n", "1", "--name-only", "--format=",
                 "-S", "Note [SPT key images]", "--",
                 "jvm/rts/src/ghcjvm/rts/MallocOps.java"],
                cwd=str(ROOT), capture_output=True, text=True, timeout=60)
            self.assertEqual(commit.returncode, 0, commit.stderr)
            lines = [p.strip() for p in commit.stdout.splitlines() if p.strip()]
            self.assertTrue(lines, "expected commit introducing Note [SPT key images]")
            for path in lines:
                self.assertIn(
                    path, allowed,
                    "lane w159 owns only its three files, found: %s" % path)
            return
        proc = subprocess.run(
            ["git", "status", "--short", "-uno"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=60)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        for line in proc.stdout.splitlines():
            path = line.strip().split()[-1]
            self.assertIn(
                path, allowed,
                "lane w159 owns only its three files, found: %s" % line)


if __name__ == "__main__":
    unittest.main()
