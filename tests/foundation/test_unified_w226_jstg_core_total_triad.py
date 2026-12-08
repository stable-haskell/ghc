#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for w226 unified JSTG core validators (Goal 0037 / INV-QUAL-004).

Slice: strict totality audit of twelve owned ``native-hs/jstg`` modules:

* ``CanonicalValidate`` / ``Composer`` / ``EncoderMain`` /
  ``ExternalValidate`` / ``FeatureValidate`` / ``FullValidation`` /
  ``HeaderValidate`` / ``JstgTypecheck`` / ``LowerAddLiteral`` /
  ``Lowerer`` / ``MetadataValidate`` / ``Main``.

Audit result: the slice is already total. No bare ``foldl'`` (neither the
unqualified Prelude use nor a qualified ``Data.List.foldl'`` import) and no
real partial Prelude call (``head``, ``tail``, ``init``, ``last``,
``fromJust``, ``!!``, bare ``read``) remains in code. Every remaining
sighting is a comment, a ``Note [...]`` block, or a string literal (e.g.
``"cannot read doc"``, ``"JSTG read error"``), which the noise-stripping
scanner below excludes exactly as the compiler sees it. ``LowerAddLiteral``
uses the lazy ``foldl`` accumulator for the canonical ``int64`` magnitude
and a total guarded pattern (``'0' : _ : _``) for the leading-zero refusal;
no partial use. All owned comments and ``Note [...]`` blocks are preserved
byte-exact: this slice changes no ``.hs`` file.

INV-QUAL-007 triad mapping:

* regression: a defective partial-pattern variant (the pre-fix shape a
  reintroduced partial would take) is rejected strict-clean by BOTH GHCs
  under the same ``-Wall -Werror ...`` flags, while the committed sources
  build strict-clean; and a defective ``head []`` probe fails closed --
  compile-time rejection (``-Wx-partial`` on GHC 9.14) or a non-zero exit
  at runtime -- where the total validators refuse with exit 0.
* positive (+): canonical-text admission goldens, ``int64`` literal
  admission goldens (bounds, canonical shapes), ``IrV0`` render goldens,
  and gate-first refusal goldens, all run through probes built
  strict-clean.
* negative (-): BOM/whitespace/empty/truncated documents, non-canonical
  and out-of-range literals, mistyped literals, empty and garbage binary
  frames all fail closed (``Fail``/``Left``, never ``Pass``/``Right``,
  exit code 0, no exception escapes).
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

JSTG = ROOT / "native-hs" / "jstg"

SLICE_FILES = (
    JSTG / "CanonicalValidate.hs",
    JSTG / "Composer.hs",
    JSTG / "EncoderMain.hs",
    JSTG / "ExternalValidate.hs",
    JSTG / "FeatureValidate.hs",
    JSTG / "FullValidation.hs",
    JSTG / "HeaderValidate.hs",
    JSTG / "JstgTypecheck.hs",
    JSTG / "LowerAddLiteral.hs",
    JSTG / "Lowerer.hs",
    JSTG / "MetadataValidate.hs",
    JSTG / "Main.hs",
)

MAIN_MODULES = {"EncoderMain.hs", "Main.hs"}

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


def _is_file_guarded(cand: str | None) -> bool:
    """OSError-guarded executable-file probe (e.g. stale ``.ghcup`` shims)."""
    if not cand:
        return False
    try:
        return Path(cand).is_file() and os.access(cand, os.X_OK)
    except OSError:
        return False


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
        if not _is_file_guarded(cand):
            continue
        assert cand is not None
        ver = _numeric_version(cand)
        if ver is not None and ver.startswith(prefix):
            return cand
    return None


def _ghc984() -> str | None:
    try:
        home_ghc = str(Path.home() / ".ghcup" / "bin" / "ghc-9.8.4")
    except (OSError, RuntimeError):
        home_ghc = None
    return _first_with_prefix(
        [
            os.environ.get("GHC984"),
            shutil.which("ghc-9.8.4"),
            home_ghc,
            shutil.which("ghc"),
        ],
        "9.8",
    )


def _ghc914() -> str | None:
    try:
        home_ghc = str(Path.home() / ".ghcup" / "bin" / "ghc-9.14.1")
        home_ghc2 = str(Path.home() / ".ghcup" / "bin" / "ghc-9.14")
    except (OSError, RuntimeError):
        home_ghc = None
        home_ghc2 = None
    try:
        store_cands = _glob.glob("/nix/store/*ghc-jvm-native-oracle-*/bin/ghc")
    except OSError:
        store_cands = []
    return _first_with_prefix(
        [
            os.environ.get("PINNED_GHC"),
            PINNED_GHC_DEFAULT,
            shutil.which("ghc-9.14.1"),
            shutil.which("ghc-9.14"),
            home_ghc,
            home_ghc2,
            *store_cands,
            shutil.which("ghc"),
        ],
        "9.14",
    )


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

# Bare (unqualified) strict left fold. Qualified ``Data.List.foldl'`` uses
# are total and permitted; the audit finds neither shape in this slice.
BARE_FOLDL_PRIME = re.compile(r"(?<![\w'.])foldl'")


def _include_dirs() -> list[str]:
    return [
        "-i" + str(ROOT / "native-hs" / "jstg"),
        "-i" + str(ROOT / "native-hs" / "mstg"),
        "-i" + str(ROOT / "native-hs" / "driver"),
    ]


def _native_artifacts() -> set[str]:
    found = set()
    for suffix in (".hi", ".o", ".dyn_hi", ".dyn_o"):
        for path in (ROOT / "native-hs").rglob("*" + suffix):
            found.add(str(path.relative_to(ROOT)))
    return found


def _compile_one(ghc: str, tmp: Path, tag: str, path: Path) -> None:
    """Strict-clean compile of one owned file into a tempdir outputdir.

    Non-``Main`` modules compile with ``-c``; the two ``Main`` modules
    link to a tempdir binary. Either way ``-outputdir``/``-hidir``/
    ``-odir``/``-o`` all stay under ``tmp``: zero artifacts under
    ``native-hs/``.
    """
    outdir = tmp / ("out-" + tag)
    outdir.mkdir(parents=True, exist_ok=True)
    if path.name in MAIN_MODULES:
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
            str(outdir / "prog"),
        ]
    else:
        cmd = [
            ghc,
            "--make",
            "-c",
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
            str(outdir / "x.o"),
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
            "strict compile failed (%s with %s):\n%s"
            % (
                path.name,
                Path(ghc).name,
                proc.stderr.decode("utf-8", errors="replace")[-4000:],
            )
        )


def _build_and_run(tmp: Path, ghc: str, name: str, src: str) -> tuple[int, list[str]]:
    """Compile a probe ``main`` strict-clean and run it."""
    probe = tmp / (name + ".hs")
    probe.write_text(src, encoding="utf-8")
    binary = tmp / name
    cmd = [
        ghc,
        "--make",
        "-O0",
        *STRICT_FLAGS,
        "-outputdir",
        str(tmp),
        "-hidir",
        str(tmp),
        "-odir",
        str(tmp),
        *_include_dirs(),
        str(probe),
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
            "probe %s failed to build strict-clean:\n%s"
            % (name, proc.stderr.decode("utf-8", errors="replace")[-4000:])
        )
    run = subprocess.run(
        [str(binary)],
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        timeout=120,
    )
    return run.returncode, run.stdout.decode("utf-8", errors="replace").splitlines()


PROBE_CANON_HS = r"""module Main (main) where

import CanonicalValidate (validateCanonical)
import Validate (Verdict (..))

line :: String -> Verdict -> IO ()
line name verdict = putStrLn (name ++ "=" ++ tag verdict)
  where
    tag Pass = "Pass"
    tag (Fail _) = "Fail"
    tag (Uncovered _) = "Uncovered"

main :: IO ()
main = do
  line "canonical-obj" (validateCanonical "{\"a\":1}")
  line "canonical-arr" (validateCanonical "[1,2]")
  line "spaced-arr" (validateCanonical "[1, 2]")
  line "empty" (validateCanonical "")
  line "bom" (validateCanonical "\xfeff{\"a\":1}")
  line "truncated" (validateCanonical "{\"a\"")
"""

EXPECTED_CANON_LINES = [
    "canonical-obj=Pass",
    "canonical-arr=Pass",
    "spaced-arr=Fail",
    "empty=Fail",
    "bom=Fail",
    "truncated=Fail",
]

PROBE_LITERAL_HS = r"""module Main (main) where

import Jstg.Json (JVal (..))
import LowerAddLiteral (checkLitInt64, int64Max, int64Min)
import Lowerer (IrNode (..), lowerPlusOneWorker, renderIr)

check :: String -> Bool -> IO ()
check name True = putStrLn (name ++ "=OK")
check name False = putStrLn (name ++ "=MISMATCH")

isLeft :: Either String Integer -> Bool
isLeft (Left _) = True
isLeft _ = False

litArg :: String -> JVal
litArg v = JObj
  [ ("lit", JObj
      [ ("l", JStr "number")
      , ("type", JStr "int")
      , ("value", JStr v)
      ])
  ]

litArgTy :: String -> String -> JVal
litArgTy ty v = JObj
  [ ("lit", JObj
      [ ("l", JStr "number")
      , ("type", JStr ty)
      , ("value", JStr v)
      ])
  ]

main :: IO ()
main = do
  check "lit-42" (checkLitInt64 (litArg "42") == Right 42)
  check "lit-max" (checkLitInt64 (litArg "9223372036854775807") == Right 9223372036854775807)
  check "lit-min" (checkLitInt64 (litArg "-9223372036854775808") == Right (-9223372036854775808))
  check "lit-leading-zero" (isLeft (checkLitInt64 (litArg "007")))
  check "lit-neg-zero" (isLeft (checkLitInt64 (litArg "-0")))
  check "lit-plus" (isLeft (checkLitInt64 (litArg "+1")))
  check "lit-empty" (isLeft (checkLitInt64 (litArg "")))
  check "lit-space" (isLeft (checkLitInt64 (litArg " 1")))
  check "lit-frac" (isLeft (checkLitInt64 (litArg "1.0")))
  check "lit-range-hi" (isLeft (checkLitInt64 (litArg "9223372036854775808")))
  check "lit-range-lo" (isLeft (checkLitInt64 (litArg "-9223372036854775809")))
  check "lit-wrong-type" (isLeft (checkLitInt64 (litArgTy "word" "42")))
  check "bounds" (int64Min == -9223372036854775808 && int64Max == 9223372036854775807)
  check "render"
    (renderIr [Param 0, ConstI64 1, PrimAddInt 0 1]
      == ["0: Param 0", "1: ConstI64 1", "2: PrimAddInt(0,1)"])
  check "gate-refuses" (case lowerPlusOneWorker JNull of
    Left _ -> True
    Right _ -> False)
"""

EXPECTED_LITERAL_LINES = [
    "lit-42=OK",
    "lit-max=OK",
    "lit-min=OK",
    "lit-leading-zero=OK",
    "lit-neg-zero=OK",
    "lit-plus=OK",
    "lit-empty=OK",
    "lit-space=OK",
    "lit-frac=OK",
    "lit-range-hi=OK",
    "lit-range-lo=OK",
    "lit-wrong-type=OK",
    "bounds=OK",
    "render=OK",
    "gate-refuses=OK",
]

PROBE_SEAM_HS = r"""module Main (main) where

import qualified Data.ByteString as BS
import Composer (validateComposedJson)
import JstgTypecheck (checkBinaryFrame, checkCanonicalText)
import Validate (Verdict (..))

check :: String -> Bool -> IO ()
check name True = putStrLn (name ++ "=OK")
check name False = putStrLn (name ++ "=MISMATCH")

notPass :: Verdict -> Bool
notPass Pass = False
notPass _ = True

main :: IO ()
main = do
  check "bad-json" (case validateComposedJson "{" of
    Fail _ -> True
    _ -> False)
  check "empty-composed" (notPass (validateComposedJson "{}"))
  check "canon-empty" (notPass (checkCanonicalText ""))
  check "frame-empty" (case checkBinaryFrame BS.empty of
    Left _ -> True
    Right _ -> False)
  check "frame-garbage" (case checkBinaryFrame (BS.pack [0, 1, 2, 3]) of
    Left _ -> True
    Right _ -> False)
"""

EXPECTED_SEAM_LINES = [
    "bad-json=OK",
    "empty-composed=OK",
    "canon-empty=OK",
    "frame-empty=OK",
    "frame-garbage=OK",
]

# Defective shape: a partial pattern match with no empty-list leg, the
# exact class of defect INV-QUAL-004 forbids. Must be rejected by the
# strict flags on both toolchains.
DEFECTIVE_PARTIAL_HS = r"""module DefectivePartial (firstOrZero) where

firstOrZero :: [Int] -> Int
firstOrZero (x : _) = x
"""

# Defective runtime shape: bare partial ``head`` applied to ``[]`` dies
# with a non-zero exit, where the total validators refuse with exit 0.
DEFECTIVE_HEAD_HS = r"""module Main (main) where

main :: IO ()
main = print (head ([] :: [Int]))
"""


class SliceFilesPresent(unittest.TestCase):
    def test_owned_paths_exist(self) -> None:
        for path in SLICE_FILES:
            self.assertTrue(path.is_file(), "missing slice file: " + str(path))

    def test_module_headers_and_export_lists(self) -> None:
        for path in SLICE_FILES:
            text = path.read_text(encoding="utf-8")
            # Headers span lines (e.g. "module Composer" then the export
            # list); the two ``Main`` drivers use "module Main where".
            lines = text.splitlines()
            idx = next(
                (i for i, line in enumerate(lines) if re.match(r"^module\s+\S+", line)),
                None,
            )
            self.assertIsNotNone(idx, "bad header: " + str(path))
            assert idx is not None
            end = idx
            while end < len(lines) and not re.search(r"\bwhere\s*$", lines[end]):
                end += 1
            self.assertLess(end, len(lines), "unterminated header: " + str(path))
            block = "\n".join(lines[idx : end + 1])
            self.assertTrue(
                "(" in block or lines[idx].rstrip().endswith("where"),
                "bad header (no export list): " + str(path),
            )

    def test_totality_notes_preserved(self) -> None:
        canon = (JSTG / "CanonicalValidate.hs").read_text(encoding="utf-8")
        self.assertIn("Note [Canonical validation bounds]", canon)
        composer = (JSTG / "Composer.hs").read_text(encoding="utf-8")
        self.assertIn("Note [W189 seam composer arity walk]", composer)
        lower = (JSTG / "LowerAddLiteral.hs").read_text(encoding="utf-8")
        self.assertIn("Total guarded-head", lower)


class PartialScan(unittest.TestCase):
    def test_no_partial_prelude_calls_in_slice(self) -> None:
        for path in SLICE_FILES:
            clean = strip_noise(path.read_text(encoding="utf-8"))
            self.assertEqual(
                PARTIAL.findall(clean), [], "partial Prelude call in " + path.name
            )

    def test_no_bare_foldl_prime_in_slice(self) -> None:
        for path in SLICE_FILES:
            clean = strip_noise(path.read_text(encoding="utf-8"))
            leftovers = [
                "%d: %s" % (lineno, line.strip())
                for lineno, line in enumerate(clean.splitlines(), 1)
                for _ in BARE_FOLDL_PRIME.finditer(line)
                if "import" not in line
            ]
            self.assertEqual(leftovers, [], "bare foldl' in " + path.name)


class RegressionPartialRejected(unittest.TestCase):
    """Failing-first proof: the partial shape is rejected strict-clean on
    BOTH GHCs, while the committed total sources build strict-clean."""

    def _rejects(self, ghc: str | None, want: str) -> None:
        if ghc is None:
            self.fail("%s toolchain missing: cannot prove the regression" % want)
        assert ghc is not None
        import tempfile

        with tempfile.TemporaryDirectory(prefix="w226-regression-") as tmp:
            target = Path(tmp) / "DefectivePartial.hs"
            target.write_text(DEFECTIVE_PARTIAL_HS, encoding="utf-8")
            outdir = Path(tmp) / "out"
            outdir.mkdir(parents=True, exist_ok=True)
            proc = subprocess.run(
                [
                    ghc,
                    "-c",
                    *STRICT_FLAGS,
                    "-outputdir",
                    str(outdir),
                    "-hidir",
                    str(outdir),
                    "-odir",
                    str(outdir),
                    str(target),
                    "-o",
                    str(outdir / "x.o"),
                ],
                stdout=subprocess.PIPE,
                stderr=subprocess.PIPE,
                timeout=280,
                cwd=str(ROOT),
            )
            self.assertNotEqual(
                proc.returncode, 0, "partial pattern unexpectedly builds strict-clean"
            )
            self.assertIn(
                "non-exhaustive",
                proc.stderr.decode("utf-8", errors="replace").lower(),
                "rejection is not the incomplete-pattern failure",
            )

    def test_defective_partial_rejected_on_ghc984(self) -> None:
        self._rejects(_ghc984(), "GHC 9.8.4")

    def test_defective_partial_rejected_on_ghc914(self) -> None:
        self._rejects(_ghc914(), "GHC 9.14")

    def test_defective_head_crashes_where_total_refuses(self) -> None:
        ghc = _ghc914() or _ghc984()
        if ghc is None:
            self.fail("no GHC toolchain available for probes")
        import tempfile

        with tempfile.TemporaryDirectory(prefix="w226-regression-") as tmp:
            probe = Path(tmp) / "ProbeHead.hs"
            probe.write_text(DEFECTIVE_HEAD_HS, encoding="utf-8")
            binary = Path(tmp) / "ProbeHead"
            proc = subprocess.run(
                [
                    ghc,
                    "--make",
                    "-O0",
                    *STRICT_FLAGS,
                    "-outputdir",
                    str(Path(tmp)),
                    "-hidir",
                    str(Path(tmp)),
                    "-odir",
                    str(Path(tmp)),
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
            if proc.returncode != 0:
                # GHC >= 9.14 rejects the partial at compile time
                # (-Wx-partial under -Werror): fail-closed, as required.
                self.assertIn(
                    "partial",
                    proc.stderr.decode("utf-8", errors="replace").lower(),
                    "defective head rejected for the wrong reason",
                )
                return
            run = subprocess.run(
                [str(binary)],
                stdout=subprocess.PIPE,
                stderr=subprocess.PIPE,
                timeout=120,
            )
            self.assertNotEqual(run.returncode, 0, "bare head [] unexpectedly survived")


class StrictCompileBoth(unittest.TestCase):
    def _check(self, ghc: str | None, want: str, tag: str) -> None:
        if ghc is None:
            self.fail("%s toolchain missing: both GHCs are required" % want)
        assert ghc is not None
        import tempfile

        with tempfile.TemporaryDirectory(prefix="w226-strict-%s-" % tag) as tmp:
            for path in SLICE_FILES:
                _compile_one(ghc, Path(tmp), "%s-%s" % (tag, path.stem), path)

    def test_all_twelve_strict_clean_on_ghc984(self) -> None:
        self._check(_ghc984(), "GHC 9.8.4", "984")

    def test_all_twelve_strict_clean_on_ghc914(self) -> None:
        self._check(_ghc914(), "GHC 9.14", "914")


class LiveProbes(unittest.TestCase):
    def _probe_ghc(self) -> str:
        ghc = _ghc914() or _ghc984()
        if ghc is None:
            raise unittest.SkipTest("no GHC toolchain available for probes")
        return ghc

    def _run_probe(self, name: str, src: str, expected: list[str]) -> None:
        import tempfile

        with tempfile.TemporaryDirectory(prefix="w226-probe-") as tmp:
            code, lines = _build_and_run(Path(tmp), self._probe_ghc(), name, src)
        self.assertEqual(code, 0, "probe %s crashed (exception, not a refusal)" % name)
        self.assertEqual(lines, expected, "probe %s output drift" % name)

    def test_canonical_admission_goldens_and_refusals(self) -> None:
        self._run_probe("ProbeCanon", PROBE_CANON_HS, EXPECTED_CANON_LINES)

    def test_literal_and_lowerer_goldens_and_refusals(self) -> None:
        self._run_probe("ProbeLiteral", PROBE_LITERAL_HS, EXPECTED_LITERAL_LINES)

    def test_seam_refusals_fail_closed(self) -> None:
        self._run_probe("ProbeSeam", PROBE_SEAM_HS, EXPECTED_SEAM_LINES)


class ArtifactsClean(unittest.TestCase):
    def test_zero_hi_o_under_native_hs(self) -> None:
        self.assertEqual(_native_artifacts(), set())


if __name__ == "__main__":
    unittest.main()
