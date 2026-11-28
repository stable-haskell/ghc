# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for deterministic ``.pkg-cas`` bundle emission and
parallel cache writes under reproducible ``-jN`` DeclSCC builds (Slot 10).

The ``-j1`` vs ``-jN`` pipeline proved identical schemes, digests, and
manifests, but the ``.pkg-cas`` archive emission underneath had no
canonical order of its own: entry order, archive timestamps/mtime,
temp-dir path leaks, and parallel cache write races could still drift
the sealed archive bytes and SHA-256 digests between schedules.
(Witness: a throwaway pre-fix probe showed a naive arrival-order
concat of entry frames drifting across threaded runs while the
canonical merge stayed fixed, and an unsorted archive parsing without
complaint.)

The fix seals a canonical bundle writer
(``native-hs/declscc/PkgCasBundle.hs``: label-sorted entries, zeroed
``mode:0``/``uid:0``/``gid:0``/``mtime:0`` metadata, length-prefixed
content-blind framing, no absolute paths) plus a deterministic
parallel cache write barrier (``native-hs/declscc/DeclSccCachePar.hs``:
round-robin ``forkIO`` pool, barrier, canonical task-order merge,
schedule-blind content keys, reporting-only worker evidence), wired
end to end into the real ``.hs -> MSTG`` pipeline
(``DeclSccToMstg.compileDeclUnit`` on ``-j1`` vs ``-j8`` seals
identical bundle bytes, manifests, and cache receipts).
``PkgCasJnCheck.hs`` pins the + / - / regression triad (94 legs) and
the Python test below gates it live on ``-N8`` and ``-N1``.

Regression: an arrival-order frame concat drifts the digest (the
schedule-order hazard is real and now guarded); the canonical merge
stays fixed across input permutations and repeated threaded runs;
``-j8`` provably engages parallel cache lanes (the dropped-barrier
defect); ``-j1`` vs ``-j8`` seal identical bundle bytes on the real
pipeline; shuffled input-file order keeps canonical bundle bytes and
manifest digests.

Positive (+): diamond (one cross-file mutual-recursion SCC, one
bundle entry), wide (24 independent declarations, 24 entries with
pairwise-distinct keys), and deep unsigned chain corpora seal
identical bundle bytes, bundle digests, manifest digests, and cache
receipts on ``-j1``/``-j2``/``-j4``/``-j8`` plus repeated ``-j8``
runs; boundary coverage: the empty bundle verifies to no entries with
a stable digest, a single entry round-trips with its payload intact,
and manifest rendering ignores pair order.

Negative (-): short/uppercase keys, empty/absolute-path/dotdot
labels, duplicate cache labels (sequential and parallel), unsorted,
truncated, non-zero-metadata, size-mismatched, trailing-byte,
key-tampered, and bad-tag archives are all refused loudly; a
tampered manifest key and a newline-carrying cache payload fail
closed; a drifted cache receipt is refused; ill-typed bodies,
duplicate occurrences, and empty sources never address a bundle
(adversarial refusal, no silent miscompilation).

The Haskell check under test is
``native-hs/declscc/PkgCasJnCheck.hs``: it is named here so the
gating test observes a whole-token mention. It builds and runs live
via direct ``ghc --make -Wall -Werror`` (no new Makefile recipe, no
new product flags), with object files in a temporary directory so the
repository tree keeps zero build artefacts.
"""

from __future__ import annotations

import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
BUNDLE = ROOT / "native-hs/declscc/PkgCasBundle.hs"
CACHE = ROOT / "native-hs/declscc/DeclSccCachePar.hs"
CHECK = ROOT / "native-hs/declscc/PkgCasJnCheck.hs"
MAKEFILE = ROOT / "Makefile"


def _load(name):
    import importlib.util

    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


lint = _load("lint_ghc_quality")

# New .hs files owned by this slice: lint-clean means no NEW violation
# classes beyond the repo's accepted declscc style.
NEW_HS_FILES = [BUNDLE, CACHE, CHECK]


class PkgCasJnFiles(unittest.TestCase):
    def test_slice_files_present(self) -> None:
        """The bundle writer, the cache barrier, and the check exist."""
        for path in NEW_HS_FILES:
            self.assertTrue(path.is_file(), "missing slice file: " + str(path))

    def test_regression_leg_present(self) -> None:
        """The regression reproducer is in place: drift oracle, lanes, wiring."""
        bundle = BUNDLE.read_text(encoding="utf-8")
        for token in ("renderBundle", "verifyBundle",
                      "Note [Deterministic PkgCas -jN Bundle]"):
            self.assertIn(token, bundle, "regression leg missing: " + token)
        cache = CACHE.read_text(encoding="utf-8")
        for token in ("writeCacheSeq", "writeCachePar",
                      "Note [Deterministic DeclScc Parallel Cache]"):
            self.assertIn(token, cache, "regression leg missing: " + token)
        check = CHECK.read_text(encoding="utf-8")
        for token in ("regression: arrival-order merge drifts the digest",
                      "regression: -j8 engages parallel cache lanes",
                      "regression: -j1 vs -j8 seal identical cache digests",
                      "regression: shuffled inputs keep bundle bytes",
                      "regression: canonical merge ignores input order"):
            self.assertIn(token, check, "regression leg missing: " + token)

    def test_positive_legs_present(self) -> None:
        """Positive (+) corpus and boundary legs: diamond, wide, chain."""
        check = CHECK.read_text(encoding="utf-8")
        for token in ("positive: diamond bundle has one entry",
                      "positive: wide bundle has 24 entries",
                      "positive: wide bundle keys are pairwise distinct",
                      " -j1 vs -j8 bundle bytes",
                      " -j1 vs -j8 cache digests",
                      " -j1 vs -j8 manifest digest",
                      "positive: repeated -j8 seals identical bundles",
                      "positive: empty cache seals nothing",
                      "positive: single entry round-trips",
                      "positive: manifest digest ignores pair order"):
            self.assertIn(token, check, "positive (+) leg missing: " + token)

    def test_negative_legs_present(self) -> None:
        """Negative (-) refusal legs: labels, keys, tamper, pipeline."""
        check = CHECK.read_text(encoding="utf-8")
        for token in ("negative: absolute-path label refused",
                      "negative: dotdot label refused",
                      "negative: unsorted bundle refused",
                      "negative: truncated bundle refused",
                      "negative: non-zero mode metadata refused",
                      "negative: size mismatch refused",
                      "negative: trailing bytes refused",
                      "negative: tampered bundle key refused",
                      "negative: tampered manifest key refused",
                      "negative: cache payload newline refused",
                      "negative: ill-typed body refused",
                      "negative: empty source refused"):
            self.assertIn(token, check, "negative (-) leg missing: " + token)

    def test_zero_new_flags(self) -> None:
        """The slice adds no product flags: no new CLI option literals."""
        for path in NEW_HS_FILES:
            flags = set(re.findall(r'"(--[A-Za-z][A-Za-z0-9_-]*)"',
                                   path.read_text(encoding="utf-8")))
            self.assertEqual(flags, set(), "new flag literal in " + path.name
                             + ": " + repr(flags))

    def test_new_files_introduce_no_new_lint_classes(self) -> None:
        """No partial-prelude or note-linkage findings on slice files."""
        findings, _ = lint.lint_roots(NEW_HS_FILES)
        bad = [item for item in findings
               if item["rule"] in ("partial", "note-dangling", "note-duplicate",
                                   "synthetic-kernel-emitter", "flags")]
        self.assertEqual(bad, [], "new lint violations: %r" % (bad,))

    def test_notes_defined_once_and_cross_referenced(self) -> None:
        """Both determinism Notes are defined once and See-referenced."""
        bundle = BUNDLE.read_text(encoding="utf-8")
        bare = re.sub(r"See\s+Note\s*\[[^\]\n]+\]", "", bundle)
        self.assertEqual(len(re.findall(r"Note \[Deterministic PkgCas -jN Bundle\]",
                                        bare)), 1,
                         "bundle Note must be defined exactly once")
        cache = CACHE.read_text(encoding="utf-8")
        bare = re.sub(r"See\s+Note\s*\[[^\]\n]+\]", "", cache)
        self.assertEqual(len(re.findall(r"Note \[Deterministic DeclScc Parallel Cache\]",
                                        bare)), 1,
                         "cache Note must be defined exactly once")
        text = re.sub(r"--", " ", CHECK.read_text(encoding="utf-8"))
        flat = re.sub(r"\s+", " ", text)
        self.assertIn("See Note [Deterministic PkgCas -jN Bundle]", flat,
                      "missing bundle See-reference in " + CHECK.name)
        self.assertIn("See Note [Deterministic DeclScc Parallel Cache]", flat,
                      "missing cache See-reference in " + CHECK.name)


def _pinned_ghc() -> str | None:
    text = MAKEFILE.read_text(encoding="utf-8")
    match = re.search(r"PINNED_GHC\s*\?*=\s*(\S+)", text)
    if match and Path(match.group(1)).is_file():
        return match.group(1)
    return shutil.which("ghc")


class PkgCasJnLive(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if _pinned_ghc() is None:
            raise unittest.SkipTest("no pinned GHC on PATH: pkgcas run deferred")
        cls._tmp = tempfile.TemporaryDirectory(prefix="pkgcas-jn-")
        tmp = Path(cls._tmp.name)
        cls._obj = tmp / "obj"
        cls._exe = tmp / "pkgcas-jn-check"
        build = subprocess.run(
            [_pinned_ghc(), "--make", "-O1", "-Wall", "-Werror",
             "-Wcompat", "-Wincomplete-uni-patterns",
             "-Wincomplete-record-updates", "-Widentities",
             "-Wredundant-constraints", "-Wmissing-export-lists",
             "-threaded", "-rtsopts", "-hide-all-packages",
             "-package", "base", "-package", "bytestring",
             "-package", "containers",
             "-inative-hs/declscc", "-inative-hs/mstg", "-inative-hs/jstg",
             "-main-is", "Main", str(CHECK),
             "-outputdir", str(cls._obj), "-o", str(cls._exe)],
            cwd=str(ROOT), stdout=subprocess.PIPE, stderr=subprocess.PIPE,
            text=True, timeout=590)
        assert build.returncode == 0, (
            "ghc --make -Wall -Werror failed:\n%s\n%s"
            % (build.stdout, build.stderr))
        assert cls._exe.is_file()
        cls.outputs = {}
        for rts in ("-N8", "-N1"):
            proc = subprocess.run(
                [str(cls._exe), "+RTS", rts, "-RTS"],
                cwd=str(ROOT), stdout=subprocess.PIPE,
                stderr=subprocess.PIPE, text=True, timeout=590)
            assert proc.returncode == 0, (
                "check failed under %s:\n%s\n%s"
                % (rts, proc.stdout[-2000:], proc.stderr[-4000:]))
            cls.outputs[rts] = proc.stdout + proc.stderr

    @classmethod
    def tearDownClass(cls) -> None:
        cls._tmp.cleanup()

    def test_no_build_artefacts_leak_into_sources(self) -> None:
        leftovers = [
            p for name in ("PkgCasBundle", "DeclSccCachePar", "PkgCasJnCheck")
            for suffix in (".o", ".hi")
            for p in [ROOT / "native-hs" / "declscc" / (name + suffix)]
            if p.is_file()
        ]
        self.assertEqual(leftovers, [])

    def test_live_tally_clean_on_both_schedules(self) -> None:
        for rts, output in self.outputs.items():
            match = re.search(r"passed (\d+)/(\d+) checks", output)
            self.assertIsNotNone(match, "missing tally in output " + rts)
            assert match is not None
            self.assertEqual(match.group(1), match.group(2),
                             "tally not clean under " + rts)
            self.assertGreaterEqual(int(match.group(1)), 90,
                                    "leg count regressed under " + rts)

    def test_live_regression_leg_markers(self) -> None:
        output = self.outputs["-N8"]
        for marker in ("regression: arrival-order merge drifts the digest",
                       "regression: -j8 engages parallel cache lanes",
                       "regression: -j1 vs -j8 seal identical cache digests",
                       "regression: shuffled inputs keep bundle bytes",
                       "regression: canonical merge ignores input order"):
            self.assertIn(marker, output, "regression marker missing: " + marker)

    def test_live_positive_leg_markers(self) -> None:
        output = self.outputs["-N8"]
        for marker in ("positive: diamond bundle has one entry",
                       "positive: wide bundle has 24 entries",
                       "positive: diamond -j1 vs -j8 bundle bytes",
                       "positive: repeated -j8 seals identical bundles",
                       "positive: empty cache seals nothing"):
            self.assertIn(marker, output, "positive (+) marker missing: " + marker)

    def test_live_negative_leg_markers(self) -> None:
        output = self.outputs["-N8"]
        for marker in ("negative: unsorted bundle refused",
                       "negative: truncated bundle refused",
                       "negative: tampered bundle key refused",
                       "negative: trailing bytes refused",
                       "negative: ill-typed body refused"):
            self.assertIn(marker, output, "negative (-) marker missing: " + marker)


if __name__ == "__main__":
    unittest.main()
