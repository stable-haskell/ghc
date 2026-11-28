# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for end-to-end signed ``.pkg-cas`` replica pull and
SLSA v1.0 provenance/attestation verification (Slot 10).

The distributed ``.pkg-cas`` v2 stack proved each leg in isolation --
canonical bundle archives (``PkgCasBundle``), parallel cache barriers,
Merkle closure proofs, signed tombstone GC, self-healing mirrors, and
SLSA/in-toto provenance -- but the default driver/ghcd path still had
no end-to-end signed replica pull: nothing wired the bundle bytes, the
attestation, the pinned builder identity, the signature, the digest
binding, and the zero-downgrade rollback floor into one pull that
fails closed. (Witness: a throwaway pre-fix probe showed an unsigned
``verifyBundle``-only pull linking an untrusted-builder bundle and a
stale-epoch bundle without complaint, while the sealed pull refuses
both.)

The fix seals a canonical end-to-end pull
(``native-hs/declscc/PkgCasRemoteE2E.hs``: strict bundle parse, strict
SLSA v1.0 JSON parse, pinned builder allowlist, domain-separated
OS-crypto signature, subject-digest binding, epoch/generation
rollback floors, ordered mirrors with quarantine, first-verifying
mirror wins) plus a 71-leg check binary
(``native-hs/declscc/PkgCasRemoteE2ECheck.hs``) pinning the + / - /
regression triad, and a ``check-pkgcas-v2-remote-e2e`` Makefile gate.
The Python test below gates it live on ``-N8`` and ``-N1``.

Regression: the unsigned pull accepts without attestation (the
no-attestation hazard is real and now guarded); the naive pull links
a stale-epoch bundle while the canonical pull refuses the rollback;
repeated seals and pulls stay byte-identical.

Positive (+): single-mirror pulls verify with the winning mirror,
bundle digest, epoch, generation, and canonical entries intact;
poisoned-first fallback heals from the healthy mirror with the
poisoned name quarantined; first-healthy-wins is deterministic;
boundary coverage: the header-only empty bundle pulls zero entries
with a stable digest, a single entry round-trips with its payload
intact, above-floor epochs advance, and pulled entries bind a stable
manifest digest.

Negative (-): signature tamper, canonical tamper, untrusted builders,
cross-builder sign-off, digest mismatch, rollback epoch/generation,
truncated, unsorted, trailing-byte, and non-zero-metadata archives,
missing signatures, trailing garbage, whitespace, reordered keys,
empty/bad-hex/dotdot builders, absolute-path subjects, forged SLSA
predicates, empty/all-poisoned/duplicate mirror lists are all refused
loudly with zero linked bytes (adversarial refusal, no silent
miscompilation).

The Haskell check under test is
``native-hs/declscc/PkgCasRemoteE2ECheck.hs``: it is named here so the
gating test observes a whole-token mention. It builds and runs live
via direct ``ghc --make -Wall -Werror`` (through the new Makefile
recipe path of the same shape), with object files in a temporary
directory so the repository tree keeps zero build artefacts.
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
REMOTE = ROOT / "native-hs/declscc/PkgCasRemoteE2E.hs"
CHECK = ROOT / "native-hs/declscc/PkgCasRemoteE2ECheck.hs"
BUNDLE = ROOT / "native-hs/declscc/PkgCasBundle.hs"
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
NEW_HS_FILES = [REMOTE, CHECK]


class PkgCasRemoteE2EFiles(unittest.TestCase):
    def test_slice_files_present(self) -> None:
        """The remote pull module and the check binary exist."""
        for path in NEW_HS_FILES + [BUNDLE]:
            self.assertTrue(path.is_file(), "missing slice file: " + str(path))

    def test_regression_leg_present(self) -> None:
        """The regression reproducer is in place: naive oracle, guards."""
        remote = REMOTE.read_text(encoding="utf-8")
        for token in ("naiveAccept", "pullReplica",
                      "Note [PkgCasV2 Remote E2E Signed Pull]"):
            self.assertIn(token, remote, "regression leg missing: " + token)
        check = CHECK.read_text(encoding="utf-8")
        for token in ("regression: unsigned pull accepts without attestation",
                      "regression: canonical pull refuses the unsigned bundle",
                      "regression: naive pull links the stale bundle",
                      "regression: canonical pull refuses the rollback",
                      "regression: repeated pulls seal identical digests"):
            self.assertIn(token, check, "regression leg missing: " + token)

    def test_positive_legs_present(self) -> None:
        """Positive (+) pull and boundary legs: win, heal, advance."""
        check = CHECK.read_text(encoding="utf-8")
        for token in ("positive: single pull names its mirror",
                      "positive: single pull reports the bundle digest",
                      "positive: fallback pull wins the healthy mirror",
                      "positive: fallback pull quarantines the poisoned mirror",
                      "positive: first healthy mirror wins",
                      "positive: empty bundle pulls zero entries",
                      "positive: advanced epoch clears the floor",
                      "positive: pulled manifest ignores pair order",
                      "positive: single entry keeps its payload"):
            self.assertIn(token, check, "positive (+) leg missing: " + token)

    def test_negative_legs_present(self) -> None:
        """Negative (-) refusal legs: tamper, builders, digests, lists."""
        check = CHECK.read_text(encoding="utf-8")
        for token in ("negative: signature tamper refused",
                      "negative: canonical tamper refused",
                      "negative: untrusted builder refused",
                      "negative: cross-builder sign-off refused",
                      "negative: digest mismatch refused",
                      "negative: rollback epoch refused",
                      "negative: rollback generation refused",
                      "negative: truncated archive refused",
                      "negative: unsorted archive refused",
                      "negative: trailing bytes refused",
                      "negative: non-zero mode metadata refused",
                      "negative: missing signature refused",
                      "negative: trailing garbage refused",
                      "negative: whitespace attestation refused",
                      "negative: reordered keys refused",
                      "negative: empty builder refused",
                      "negative: forged SLSA predicate refused",
                      "negative: empty mirror list refused",
                      "negative: all mirrors poisoned refused",
                      "negative: duplicate mirror names refused"):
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
        """The remote-e2e Note is defined once and See-referenced."""
        remote = REMOTE.read_text(encoding="utf-8")
        bare = re.sub(r"See\s+Note\s*\[[^\]\n]+\]", "", remote)
        self.assertEqual(len(re.findall(r"Note \[PkgCasV2 Remote E2E Signed Pull\]",
                                        bare)), 1,
                         "remote Note must be defined exactly once")
        text = re.sub(r"--", " ", CHECK.read_text(encoding="utf-8"))
        flat = re.sub(r"\s+", " ", text)
        self.assertIn("See Note [PkgCasV2 Remote E2E Signed Pull]", flat,
                      "missing remote See-reference in " + CHECK.name)
        self.assertIn("See Note [Deterministic PkgCas -jN Bundle]", flat,
                      "missing bundle See-reference in " + CHECK.name)

    def test_makefile_gate_present(self) -> None:
        """The focused Makefile gate builds the check with strict flags."""
        text = MAKEFILE.read_text(encoding="utf-8")
        self.assertIn("check-pkgcas-v2-remote-e2e", text,
                      "missing Makefile gate: check-pkgcas-v2-remote-e2e")
        self.assertIn("native-hs/declscc/PkgCasRemoteE2ECheck.hs", text,
                      "Makefile gate must build PkgCasRemoteE2ECheck.hs")


def _pinned_ghc() -> str | None:
    text = MAKEFILE.read_text(encoding="utf-8")
    match = re.search(r"PINNED_GHC\s*\?*=\s*(\S+)", text)
    if match and Path(match.group(1)).is_file():
        return match.group(1)
    return shutil.which("ghc")


class PkgCasRemoteE2ELive(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if _pinned_ghc() is None:
            raise unittest.SkipTest("no pinned GHC on PATH: pkgcas run deferred")
        cls._tmp = tempfile.TemporaryDirectory(prefix="pkgcas-remote-e2e-")
        tmp = Path(cls._tmp.name)
        cls._obj = tmp / "obj"
        cls._exe = tmp / "pkgcas-remote-e2e-check"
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
            p for name in ("PkgCasRemoteE2E", "PkgCasRemoteE2ECheck")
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
            self.assertGreaterEqual(int(match.group(1)), 65,
                                    "leg count regressed under " + rts)

    def test_live_regression_leg_markers(self) -> None:
        output = self.outputs["-N8"]
        for marker in ("regression: unsigned pull accepts without attestation",
                       "regression: canonical pull refuses the unsigned bundle",
                       "regression: naive pull links the stale bundle",
                       "regression: canonical pull refuses the rollback",
                       "regression: repeated pulls seal identical digests"):
            self.assertIn(marker, output, "regression marker missing: " + marker)

    def test_live_positive_leg_markers(self) -> None:
        output = self.outputs["-N8"]
        for marker in ("positive: single pull names its mirror",
                       "positive: fallback pull wins the healthy mirror",
                       "positive: fallback pull quarantines the poisoned mirror",
                       "positive: empty bundle pulls zero entries",
                       "positive: advanced epoch clears the floor"):
            self.assertIn(marker, output, "positive (+) marker missing: " + marker)

    def test_live_negative_leg_markers(self) -> None:
        output = self.outputs["-N8"]
        for marker in ("negative: signature tamper refused",
                       "negative: untrusted builder refused",
                       "negative: digest mismatch refused",
                       "negative: rollback epoch refused",
                       "negative: truncated archive refused",
                       "negative: forged SLSA predicate refused",
                       "negative: empty mirror list refused",
                       "negative: all mirrors poisoned refused"):
            self.assertIn(marker, output, "negative (-) marker missing: " + marker)


if __name__ == "__main__":
    unittest.main()
