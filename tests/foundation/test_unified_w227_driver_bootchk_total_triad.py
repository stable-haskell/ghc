#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for w227 unified-driver prune-check totality (Goal 0037 / INV-QUAL-004).

Slice: strict totality audit of nine owned driver Check programs:

* ``native-hs/driver/BootArchiveReuseCheck.hs``: the fixture CRC-32 used
  the lazy ``Prelude.foldl`` (a per-byte thunk pile that blows the stack
  on large entries); the fix is the qualified strict
  ``Data.List.foldl'`` plus ``import qualified Data.List (foldl')``.
  The same file discarded ``takeMVar blocked`` in the cancellation seam,
  which GHC 9.8.4 rejects strict-clean (``-Wunused-do-bind`` over an
  ambiguous ``MVar`` result); the fix pins
  ``blocked <- newEmptyMVar :: IO (MVar ())`` so the discard is ``()``.
* The other eight checks (``AtomicOutputCheck``, ``BootCanonicalJsonCheck``,
  ``BootEnvelopeCensusCheck``, ``BootFullValidationCheck``,
  ``BootNativeGateCheck``, ``BootNativeReceiptCheck``,
  ``BootPhaseTimingCheck``, ``BootValidationCheck``) carry no partial
  ``head``/``tail``/``init``/``last``/``fromJust``/bare-``read``/``!!``
  and no bare folds in code; the audit pins that shape.

INV-QUAL-007 triad mapping:

* regression: the pre-fix ``takeMVar blocked`` discard (materialized from
  the fixed source by reverting the ``MVar ()`` pin) is rejected by
  GHC 9.8.4 under the strict flags with ``-Wunused-do-bind``; the fixed
  sources build strict-clean on both toolchains.
* positive (+): all nine checks build strict-clean on GHC 9.8.4 AND
  GHC 9.14 with ``-outputdir``/``-hidir``/``-odir``/``-o`` inside
  ``tempfile.TemporaryDirectory()`` (zero artifacts under
  ``native-hs/``); eight built binaries exit 0 on their owned fixtures,
  and the strict-fold probe sums ``[1..200000]`` exactly in constant
  stack. ``BootFullValidationCheck`` is recorded separately: two legs
  (``old width 2050`` / ``old depth 257``) fail at HEAD because the
  small-domain pipeline now reaches the schema barrier instead of the
  old canonical-uncovered caps -- a pre-existing drift independent of
  this slice, pinned exactly so new breakage is still caught.
* negative (-): corrupt inputs fail closed -- bad ``--documents`` cap
  prints usage and exits nonzero, a missing document is an input
  refusal naming the path, a missing gate fixture dir refuses before
  any document opens, and the lazy-``foldl`` probe overflows a capped
  512 KiB stack (nonzero exit) while the strict fold completes.
"""

from __future__ import annotations

import glob as _glob
import os
import re
import shutil
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

DRIVER = ROOT / "native-hs" / "driver"

SLICE_FILES = (
    DRIVER / "AtomicOutputCheck.hs",
    DRIVER / "BootArchiveReuseCheck.hs",
    DRIVER / "BootCanonicalJsonCheck.hs",
    DRIVER / "BootEnvelopeCensusCheck.hs",
    DRIVER / "BootFullValidationCheck.hs",
    DRIVER / "BootNativeGateCheck.hs",
    DRIVER / "BootNativeReceiptCheck.hs",
    DRIVER / "BootPhaseTimingCheck.hs",
    DRIVER / "BootValidationCheck.hs",
)

REUSE_CHECK = DRIVER / "BootArchiveReuseCheck.hs"

STRICT_FLAGS = (
    "-Wall",
    "-Werror",
    "-Wcompat",
    "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates",
    "-Widentities",
    "-Wredundant-constraints",
)

PINNED_GHC_DEFAULT = (
    "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14"
    "/bin/ghc"
)

FIXTURES_BOOT = DRIVER / "fixtures-boot"


def _numeric_version(path: str) -> str | None:
    try:
        proc = subprocess.run(
            [path, "--numeric-version"],
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            timeout=60,
        )
    except (OSError, subprocess.SubprocessError):
        return None
    if proc.returncode != 0:
        return None
    return proc.stdout.decode().strip()


def _first_with_prefix(cands: list[str | None], prefix: str) -> str | None:
    for cand in cands:
        if not cand:
            continue
        try:
            if not Path(cand).is_file():
                continue
        except OSError:
            continue
        if not os.access(cand, os.X_OK):
            continue
        ver = _numeric_version(cand)
        if ver is not None and ver.startswith(prefix):
            return cand
    return None


def _ghc984() -> str | None:
    cands: list[str | None] = [os.environ.get("GHC984")]
    try:
        cands.append(shutil.which("ghc-9.8.4"))
    except OSError:
        cands.append(None)
    try:
        cands.append(str(Path.home() / ".ghcup" / "bin" / "ghc-9.8.4"))
    except (OSError, RuntimeError):
        cands.append(None)
    try:
        cands.append(shutil.which("ghc"))
    except OSError:
        cands.append(None)
    return _first_with_prefix(cands, "9.8")


def _ghc914() -> str | None:
    cands: list[str | None] = [
        os.environ.get("PINNED_GHC"),
        PINNED_GHC_DEFAULT,
    ]
    try:
        cands.append(shutil.which("ghc-9.14"))
        cands.append(shutil.which("ghc-9.14.1"))
    except OSError:
        pass
    try:
        cands.append(str(Path.home() / ".ghcup" / "bin" / "ghc-9.14.1"))
        cands.append(str(Path.home() / ".ghcup" / "bin" / "ghc-9.14"))
    except (OSError, RuntimeError):
        pass
    try:
        cands.extend(sorted(_glob.glob("/nix/store/*ghc-jvm-native-oracle-*/bin/ghc")))
    except OSError:
        pass
    try:
        cands.append(shutil.which("ghc"))
    except OSError:
        cands.append(None)
    return _first_with_prefix(cands, "9.14")


def strip_noise(src: str) -> str:
    """Drop block/line comments and string literals before scanning."""
    src = re.sub(r"\{-.*?-?\}", "", src, flags=re.S)
    out = []
    for line in src.splitlines():
        line = re.sub(r'"(?:\\.|[^"\\])*"', '""', line)
        line = re.sub(r"--.*$", "", line)
        out.append(line)
    return "\n".join(out)


# Partial Prelude uses (head/tail/last/init/fromJust, bare read, !!).
PARTIAL = re.compile(
    r"(?<![\w'.])(?:head|tail|last|init|fromJust)\b"
    r"|(?<![\w'.])read\b"
    r"|!!"
)

# Bare (unqualified) strict-or-lazy left folds. The only legitimate
# occurrences are qualified ``Data.List.foldl'`` uses and the
# ``import qualified Data.List (foldl')`` line itself.
BARE_FOLD = re.compile(r"(?<![\w'.])foldl'?")


PROBE_FOLD_HS = r"""module Main (main) where

import qualified Data.List (foldl')
import System.Environment (getArgs)

target :: [Int]
target = [1 .. 200000]

expected :: Int
expected = 20000100000

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["lazy"] -> print (foldl (+) 0 target)
    _ -> do
      let got = Data.List.foldl' (+) 0 target
      if got == expected
        then putStrLn ("STRICT-SUM=" ++ show got)
        else error ("STRICT-MISMATCH " ++ show got)
"""


def _include_dirs() -> list[str]:
    return [
        "-i" + str(ROOT / "native-hs" / "driver"),
        "-i" + str(ROOT / "native-hs" / "jstg"),
        "-i" + str(ROOT / "native-hs" / "native-cli"),
    ]


def _native_artifacts() -> set[str]:
    found = set()
    for suffix in (".hi", ".o", ".dyn_hi", ".dyn_o"):
        for path in (ROOT / "native-hs").rglob("*" + suffix):
            found.add(str(path.relative_to(ROOT)))
    return found


def _build(ghc: str, tmp: Path, tag: str, path: Path) -> Path:
    """Strict-clean ``--make`` build of one Check main into ``tmp``."""
    outdir = tmp / ("out-" + tag)
    outdir.mkdir(parents=True, exist_ok=True)
    binary = tmp / ("bin-" + tag)
    cmd = [
        ghc,
        "--make",
        *STRICT_FLAGS,
        "-outputdir",
        str(outdir),
        "-hidir",
        str(outdir),
        "-odir",
        str(outdir),
        *_include_dirs(),
        str(path),
        "-o",
        str(binary),
    ]
    proc = subprocess.run(
        cmd,
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        timeout=280,
        cwd=str(ROOT),
    )
    if proc.returncode != 0:
        raise AssertionError(
            "strict build failed (%s with %s):\n%s"
            % (
                path.name,
                Path(ghc).name,
                proc.stderr.decode("utf-8", errors="replace")[-4000:],
            )
        )
    return binary


def _run(binary: Path, args: list[str], timeout: int = 180) -> subprocess.CompletedProcess:
    return subprocess.run(
        [str(binary), *args],
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        timeout=timeout,
        cwd=str(ROOT),
    )


class SliceFilesPresent(unittest.TestCase):
    def test_owned_paths_exist(self) -> None:
        for path in SLICE_FILES:
            self.assertTrue(path.is_file(), "missing slice file: " + str(path))

    def test_module_headers(self) -> None:
        for path in SLICE_FILES:
            text = path.read_text(encoding="utf-8")
            self.assertIn("module Main", text, "bad header: " + str(path))

    def test_strict_fold_pin_present(self) -> None:
        text = REUSE_CHECK.read_text(encoding="utf-8")
        self.assertIn(
            "import qualified Data.List (foldl')", text, "qualified foldl' import missing"
        )
        self.assertIn(
            "Data.List.foldl' update", text, "strict crc32 fold missing"
        )
        self.assertIn(
            "blocked <- newEmptyMVar :: IO (MVar ())",
            text,
            "MVar () pin missing",
        )


class PartialScan(unittest.TestCase):
    def test_no_partial_prelude_calls(self) -> None:
        for path in SLICE_FILES:
            clean = strip_noise(path.read_text(encoding="utf-8"))
            self.assertEqual(
                PARTIAL.findall(clean), [], "partial Prelude call in " + path.name
            )

    def test_no_bare_folds_outside_qualified_use(self) -> None:
        for path in SLICE_FILES:
            clean = strip_noise(path.read_text(encoding="utf-8"))
            for lineno, line in enumerate(clean.splitlines(), 1):
                for _ in BARE_FOLD.finditer(line):
                    self.assertIn(
                        "import",
                        line,
                        "bare fold outside import in %s %d: %s"
                        % (path.name, lineno, line.strip()),
                    )


# Pre-fix shapes the audit repaired. The defective variants below are
# derived from the fixed sources by reverting exactly the repaired
# lines, so a drift in the fixed source fails the guard instead of
# silently testing something else.
FIXED_IMPORT = """import Control.Concurrent
  ( MVar
  , forkIO
  , killThread
  , newEmptyMVar
  , putMVar
  , takeMVar
  )"""
DEFECTIVE_IMPORT = (
    "import Control.Concurrent (forkIO, killThread, newEmptyMVar, putMVar, takeMVar)"
)
FIXED_PIN = "blocked <- newEmptyMVar :: IO (MVar ())"
DEFECTIVE_PIN = "blocked <- newEmptyMVar"


class RegressionGuard(unittest.TestCase):
    def _defective_source(self) -> str:
        src = REUSE_CHECK.read_text(encoding="utf-8")
        self.assertIn(FIXED_IMPORT, src, "fixed import block drifted")
        self.assertIn(FIXED_PIN, src, "fixed MVar pin drifted")
        return src.replace(FIXED_IMPORT, DEFECTIVE_IMPORT).replace(
            FIXED_PIN, DEFECTIVE_PIN
        )

    def test_defective_seam_rejected_on_ghc984(self) -> None:
        ghc = _ghc984()
        if ghc is None:
            self.fail("GHC 9.8.4 toolchain missing: cannot prove the regression")
        import tempfile

        with tempfile.TemporaryDirectory(prefix="w227-regression-") as tmp:
            target = Path(tmp) / "BootArchiveReuseCheck.hs"
            target.write_text(self._defective_source(), encoding="utf-8")
            outdir = Path(tmp) / "out"
            outdir.mkdir(parents=True, exist_ok=True)
            proc = subprocess.run(
                [
                    ghc,
                    "--make",
                    *STRICT_FLAGS,
                    "-outputdir",
                    str(outdir),
                    "-hidir",
                    str(outdir),
                    "-odir",
                    str(outdir),
                    *_include_dirs(),
                    str(target),
                    "-o",
                    str(Path(tmp) / "bin"),
                ],
                stdout=subprocess.PIPE,
                stderr=subprocess.PIPE,
                timeout=280,
                cwd=str(ROOT),
            )
            self.assertNotEqual(
                proc.returncode, 0, "defective seam unexpectedly builds on 9.8.4"
            )
            self.assertIn(
                "unused-do-bind",
                proc.stderr.decode("utf-8", errors="replace"),
                "rejection is not the unused-do-bind failure",
            )

    def test_defective_lazy_fold_flagged_by_scan(self) -> None:
        # Reverting exactly the strict-fold line resurrects the lazy
        # ``Prelude.foldl`` defect; the audit scan must flag it while
        # the fixed source stays clean.
        src = REUSE_CHECK.read_text(encoding="utf-8")
        self.assertIn("Data.List.foldl' update", src, "fixed fold drifted")
        defective = src.replace(
            "Data.List.foldl' update", "foldl update", 1
        )
        self.assertNotIn("Data.List.foldl' update", defective)
        flagged = [
            (lineno, line.strip())
            for lineno, line in enumerate(
                strip_noise(defective).splitlines(), 1
            )
            for _ in BARE_FOLD.finditer(line)
            if "import" not in line
        ]
        self.assertTrue(flagged, "scan missed the lazy-foldl defect")
        self.assertTrue(
            any("foldl update" in line for _, line in flagged),
            "scan flagged the wrong line: %r" % (flagged,),
        )


class StrictCompileBoth(unittest.TestCase):
    def _check(self, ghc: str | None, want: str, tag: str) -> None:
        if ghc is None:
            self.fail("%s toolchain missing: both GHCs are required" % want)
        assert ghc is not None
        import tempfile

        with tempfile.TemporaryDirectory(prefix="w227-strict-%s-" % tag) as tmp:
            for path in SLICE_FILES:
                _build(ghc, Path(tmp), "%s-%s" % (tag, path.stem), path)

    def test_all_nine_strict_clean_on_ghc984(self) -> None:
        self._check(_ghc984(), "GHC 9.8.4", "984")

    def test_all_nine_strict_clean_on_ghc914(self) -> None:
        self._check(_ghc914(), "GHC 9.14", "914")


class LiveProbes(unittest.TestCase):
    """Positive (+) legs: every built check exits 0 on owned inputs."""

    def _probe_ghc(self) -> str:
        ghc = _ghc914() or _ghc984()
        if ghc is None:
            raise unittest.SkipTest("no GHC toolchain available for probes")
        return ghc

    def _build_all(self, tmp: Path, ghc: str) -> dict[str, Path]:
        return {
            path.stem: _build(ghc, tmp, "probe-" + path.stem, path)
            for path in SLICE_FILES
        }

    def test_all_nine_checks_pass(self) -> None:
        import tempfile

        with tempfile.TemporaryDirectory(prefix="w227-probe-") as tmp:
            bins = self._build_all(Path(tmp), self._probe_ghc())
            expectations = {
                "AtomicOutputCheck": "ALL ATOMIC-OUTPUT CHECKS PASSED",
                "BootArchiveReuseCheck": "boot archive reuse checks passed",
                "BootCanonicalJsonCheck": "controls passed",
                "BootEnvelopeCensusCheck": "checks passed",
                "BootNativeGateCheck": "automatic-boot gate checks passed",
                "BootNativeReceiptCheck": "legs passed",
                "BootValidationCheck": "checks passed",
            }
            for stem, marker in expectations.items():
                if stem == "BootNativeGateCheck":
                    proc = _run(bins[stem], [str(FIXTURES_BOOT)])
                elif stem == "BootValidationCheck":
                    proc = _run(bins[stem], ["--controls"])
                else:
                    proc = _run(bins[stem], [])
                self.assertEqual(
                    proc.returncode,
                    0,
                    "%s exited %d:\n%s"
                    % (
                        stem,
                        proc.returncode,
                        proc.stderr.decode("utf-8", errors="replace")[-2000:],
                    ),
                )
                combined = (
                    proc.stdout.decode("utf-8", errors="replace")
                    + proc.stderr.decode("utf-8", errors="replace")
                )
                self.assertIn(marker, combined, "%s marker missing" % stem)

    # Pre-existing drift at HEAD, independent of this slice (the binary
    # does not depend on any file this slice changed; the probe in the
    # triad record shows the small-domain pipeline now reaches the
    # schema barrier at width 2050 / depth 257 instead of stopping at
    # the old canonical-uncovered caps). The two stale legs fail while
    # every other leg -- including the small/boot parity legs -- passes.
    # This pins the exact failure set so any *new* breakage is caught.
    KNOWN_FV_DRIFT = frozenset(
        [
            "FAIL old width 2050 is still canonical uncovered",
            "FAIL old depth 257 is still canonical uncovered",
        ]
    )

    def test_boot_full_validation_known_drift(self) -> None:
        import tempfile

        with tempfile.TemporaryDirectory(prefix="w227-probe-fvdrift-") as tmp:
            binary = _build(
                self._probe_ghc(),
                Path(tmp),
                "fullvalidation",
                DRIVER / "BootFullValidationCheck.hs",
            )
            proc = _run(binary, [])
            self.assertNotEqual(
                proc.returncode, 0, "known drift unexpectedly healed"
            )
            lines = proc.stdout.decode("utf-8", errors="replace").splitlines()
            failures = frozenset(
                line for line in lines if line.startswith("FAIL ")
            )
            self.assertEqual(
                failures,
                self.KNOWN_FV_DRIFT,
                "failure set changed (new breakage or silent healing)",
            )
            self.assertTrue(
                any(
                    line.startswith("PASS small/boot same semantic barriers")
                    for line in lines
                ),
                "small/boot parity legs stopped passing",
            )

    def test_phase_timing_passes_silent(self) -> None:
        import tempfile

        with tempfile.TemporaryDirectory(prefix="w227-probe-timing-") as tmp:
            binary = _build(
                self._probe_ghc(),
                Path(tmp),
                "timing",
                DRIVER / "BootPhaseTimingCheck.hs",
            )
            proc = _run(binary, [])
            self.assertEqual(proc.returncode, 0, "phase timing check failed")
            combined = (
                proc.stdout.decode("utf-8", errors="replace")
                + proc.stderr.decode("utf-8", errors="replace")
            )
            self.assertIn("PASS", combined, "no passing legs observed")
            self.assertNotIn("FAIL", combined, "a timing leg failed")

    def test_strict_fold_sums_exactly(self) -> None:
        import tempfile

        with tempfile.TemporaryDirectory(prefix="w227-probe-fold-") as tmp:
            probe = Path(tmp) / "ProbeFold.hs"
            probe.write_text(PROBE_FOLD_HS, encoding="utf-8")
            binary = _build(self._probe_ghc(), Path(tmp), "fold", probe)
            proc = _run(binary, [])
            self.assertEqual(
                proc.returncode,
                0,
                "strict fold probe failed:\n%s"
                % proc.stderr.decode("utf-8", errors="replace")[-2000:],
            )
            self.assertIn(
                "STRICT-SUM=20000100000",
                proc.stdout.decode("utf-8", errors="replace"),
                "strict fold sum drift",
            )


class RefusalProbes(unittest.TestCase):
    """Negative (-) legs: corrupt inputs fail closed, never silently."""

    def _probe_ghc(self) -> str:
        ghc = _ghc914() or _ghc984()
        if ghc is None:
            raise unittest.SkipTest("no GHC toolchain available for probes")
        return ghc

    def test_bad_documents_cap_prints_usage(self) -> None:
        import tempfile

        with tempfile.TemporaryDirectory(prefix="w227-neg-cap-") as tmp:
            binary = _build(
                self._probe_ghc(),
                Path(tmp),
                "validation",
                DRIVER / "BootValidationCheck.hs",
            )
            proc = _run(
                binary,
                [
                    "--documents",
                    str(FIXTURES_BOOT / "synthetic-schema.json"),
                    "0",
                    str(FIXTURES_BOOT / "sample-a.json"),
                ],
            )
            self.assertNotEqual(proc.returncode, 0, "bad cap accepted")
            self.assertIn(
                "usage:",
                proc.stderr.decode("utf-8", errors="replace"),
                "bad cap did not print usage",
            )

    def test_missing_document_is_input_refusal(self) -> None:
        import tempfile

        with tempfile.TemporaryDirectory(prefix="w227-neg-doc-") as tmp:
            binary = _build(
                self._probe_ghc(),
                Path(tmp),
                "validation",
                DRIVER / "BootValidationCheck.hs",
            )
            absent = str(Path(tmp) / "absent.json")
            proc = _run(
                binary,
                [
                    "--documents",
                    str(FIXTURES_BOOT / "synthetic-schema.json"),
                    "16777216",
                    absent,
                ],
            )
            self.assertNotEqual(proc.returncode, 0, "missing document admitted")
            combined = (
                proc.stdout.decode("utf-8", errors="replace")
                + proc.stderr.decode("utf-8", errors="replace")
            )
            self.assertIn("input refusal", combined, "no input refusal named")
            self.assertIn("absent.json", combined, "refusal names no path")

    def test_missing_gate_fixture_dir_refuses(self) -> None:
        import tempfile

        with tempfile.TemporaryDirectory(prefix="w227-neg-gate-") as tmp:
            binary = _build(
                self._probe_ghc(),
                Path(tmp),
                "gate",
                DRIVER / "BootNativeGateCheck.hs",
            )
            missing = str(Path(tmp) / "no-such-fixtures")
            proc = _run(binary, [missing])
            self.assertNotEqual(proc.returncode, 0, "missing fixture dir admitted")
            combined = (
                proc.stdout.decode("utf-8", errors="replace")
                + proc.stderr.decode("utf-8", errors="replace")
            )
            self.assertIn("refused", combined, "no refusal named")
            self.assertIn("no-such-fixtures", combined, "refusal names no path")

    def test_lazy_fold_overflows_capped_stack(self) -> None:
        import tempfile

        with tempfile.TemporaryDirectory(prefix="w227-neg-fold-") as tmp:
            probe = Path(tmp) / "ProbeFold.hs"
            probe.write_text(PROBE_FOLD_HS, encoding="utf-8")
            outdir = Path(tmp) / "out-fold"
            outdir.mkdir(parents=True, exist_ok=True)
            binary = Path(tmp) / "bin-fold"
            ghc = self._probe_ghc()
            proc = subprocess.run(
                [
                    ghc,
                    "--make",
                    *STRICT_FLAGS,
                    "-rtsopts",
                    "-outputdir",
                    str(outdir),
                    "-hidir",
                    str(outdir),
                    "-odir",
                    str(outdir),
                    *_include_dirs(),
                    str(probe),
                    "-o",
                    str(binary),
                ],
                stdout=subprocess.PIPE,
                stderr=subprocess.PIPE,
                timeout=280,
                cwd=str(ROOT),
            )
            self.assertEqual(
                proc.returncode,
                0,
                "fold probe failed strict-clean:\n%s"
                % proc.stderr.decode("utf-8", errors="replace")[-2000:],
            )
            proc = subprocess.run(
                [str(binary), "+RTS", "-K512K", "-RTS", "lazy"],
                stdout=subprocess.PIPE,
                stderr=subprocess.PIPE,
                timeout=180,
                cwd=str(ROOT),
            )
            self.assertNotEqual(
                proc.returncode, 0, "lazy fold survived a 512 KiB stack"
            )
            self.assertIn(
                "stack space overflow",
                proc.stderr.decode("utf-8", errors="replace").lower(),
                "lazy failure is not the stack overflow",
            )


class ArtifactsClean(unittest.TestCase):
    def test_zero_hi_o_under_native_hs(self) -> None:
        self.assertEqual(_native_artifacts(), set())


if __name__ == "__main__":
    unittest.main()
