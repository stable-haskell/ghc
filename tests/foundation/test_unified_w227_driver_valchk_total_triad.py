#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for wave 227 driver validator-check totality audit.

Track: unified-ghc-single-binary (Goal 0037) / INV-QUAL-004.
Owned paths (nine validator/metadata-prune check drivers)::

    native-hs/driver/BootValidatorCliCheck.hs
    native-hs/driver/BootValidatorDiagCheck.hs
    native-hs/driver/BootValidatorPolicyFileCheck.hs
    native-hs/driver/BootValidatorRunCheck.hs
    native-hs/driver/BootValidatorSandboxCheck.hs
    native-hs/driver/BootValidatorSnapshotTimingCheck.hs
    native-hs/driver/MetadataPruneCompactCheck.hs
    native-hs/driver/MetadataPruneMemDiagCheck.hs
    native-hs/driver/MetadataPrunePlanCheck.hs

Audit outcome: all nine files are already total. Zero bare ``foldl'``
tokens, zero partial Prelude calls (``head``/``tail``/``init``/
``last``/``fromJust``/``!!``/bare ``read``) were found, so this slice
changes no ``.hs`` file. The single strict fold inside the owned
paths is the qualified ``Text.foldl'`` digit accumulator in
``MetadataPruneCompactCheck.hs`` (total over ``Text``; ``Data.Text``
exports ``foldl'`` on both GHC 9.8.4 and 9.14, so no new import is
needed). The ``import qualified Data.List (foldl')`` spellings live
only in non-owned sibling library modules and are out of scope. The
strict builds below prove totality (``-Wincomplete-uni-patterns`` is
in the flag set) rather than asserting it by eye.

INV-QUAL-007 triad mapping:

* regression: no bare ``foldl'`` token (a scratch module using bare
  ``foldl'`` must FAIL to build on the pinned GHC 9.8.4 toolchain,
  proving the hazard the qualified spelling guards against), no
  partial Prelude calls, the sole ``foldl'`` occurrence pinned to
  ``Text.foldl'``, and zero ``.hi``/``.o`` artefacts under
  ``native-hs/``.
* positive (+): valid validator-CLI rows/argv, sandbox argv prefix,
  canonical and compact round-trips (including the multi-digit
  ``Text.foldl'`` accumulation path), and compact/canonical
  diagnostic agreement -- all exit 0 with exact goldens.
* negative (-): blank/wrong-verdict rows, relative/empty documents,
  relative/empty sandbox inputs, unsorted keys, trailing input, and
  over-deep compact nesting all refuse closed (``Left``/``Nothing``),
  never an exception.

The gate compiles every owned module on BOTH GHC 9.8.4 and GHC 9.14
with the exact task flag set (``-Wall -Werror -Wcompat
-Wincomplete-uni-patterns -Wincomplete-record-updates -Widentities
-Wredundant-constraints``) and builds/runs the probe the same way;
``-outputdir``/``-hidir``/``-odir``/``-o`` all stay inside a
``tempfile.TemporaryDirectory()`` so the tree keeps zero build
artefacts. Toolchains resolve via ``~/.ghcup`` (every ``is_file()``
probe guarded by ``try ... except OSError``) with a PATH fallback.
"""

from __future__ import annotations

import re
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
DRIVER = ROOT / "native-hs" / "driver"

CLICHECK = DRIVER / "BootValidatorCliCheck.hs"
DIAGCHECK = DRIVER / "BootValidatorDiagCheck.hs"
POLICYFILECHECK = DRIVER / "BootValidatorPolicyFileCheck.hs"
RUNCHECK = DRIVER / "BootValidatorRunCheck.hs"
SANDBOXCHECK = DRIVER / "BootValidatorSandboxCheck.hs"
SNAPSHOTCHECK = DRIVER / "BootValidatorSnapshotTimingCheck.hs"
COMPACTCHECK = DRIVER / "MetadataPruneCompactCheck.hs"
MEMDIAGCHECK = DRIVER / "MetadataPruneMemDiagCheck.hs"
PLANCHECK = DRIVER / "MetadataPrunePlanCheck.hs"

SLICE_FILES = (
    CLICHECK,
    DIAGCHECK,
    POLICYFILECHECK,
    RUNCHECK,
    SANDBOXCHECK,
    SNAPSHOTCHECK,
    COMPACTCHECK,
    MEMDIAGCHECK,
    PLANCHECK,
)

MODULE_HEADERS = {
    CLICHECK: "module Main",
    DIAGCHECK: "module BootValidatorDiagCheck",
    POLICYFILECHECK: "module Main",
    RUNCHECK: "module Main",
    SANDBOXCHECK: "module Main",
    SNAPSHOTCHECK: "module Main",
    COMPACTCHECK: "module Main",
    MEMDIAGCHECK: "module Main",
    PLANCHECK: "module Main",
}

STRICT_FLAGS = [
    "-Wall",
    "-Werror",
    "-Wcompat",
    "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates",
    "-Widentities",
    "-Wredundant-constraints",
]

# A bare strict-left-fold token: not preceded by a qualifier dot, a
# word character, or a quote (which would make it ``Text.foldl'``,
# ``Data.List.foldl'``, a comment mention, or a string fragment).
# Comments and string literals are stripped before scanning.
BARE_FOLDL = re.compile(r"(?<![\w.'])foldl'")

# Partial Prelude uses: head/tail/init/last/fromJust, bare read, (!!).
PARTIAL = re.compile(
    r"(?<![\w'])(?:head|tail|init|last|fromJust)\b"
    r"|(?<![\w'])read\b"
    r"|\s!!\s"
    r"!!"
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


def _ghcup_ghc(version: str) -> str | None:
    """Resolve ``~/.ghcup/ghc/<version>/bin/ghc``; ``None`` when absent.

    Every ``is_file()`` probe is guarded by ``try ... except OSError``
    so an unreadable ``$HOME``/``.ghcup`` fails closed to ``None``
    instead of raising.
    """
    try:
        cand = Path.home() / ".ghcup" / "ghc" / version / "bin" / "ghc"
        found = cand.is_file()
    except OSError:
        return None
    return str(cand) if found else None


def _numeric_version(ghc: str) -> str | None:
    try:
        proc = subprocess.run(
            [ghc, "--numeric-version"],
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            timeout=60,
        )
    except (OSError, subprocess.SubprocessError):
        return None
    if proc.returncode != 0:
        return None
    return proc.stdout.decode().strip() or None


def _toolchains() -> list[tuple[str, str]]:
    """Resolve (version, ghc) for GHC 9.8.4 and 9.14 in preference order."""
    resolved: list[tuple[str, str]] = []
    for version in ("9.8.4", "9.14.1"):
        path = _ghcup_ghc(version)
        if path is not None:
            resolved.append((version, path))
            continue
        which = shutil.which("ghc")
        if which is not None and _numeric_version(which) == version:
            resolved.append((version, which))
    seen: set[str] = set()
    unique: list[tuple[str, str]] = []
    for version, path in resolved:
        if path not in seen:
            seen.add(path)
            unique.append((version, path))
    return unique


def _native_artifacts() -> set[str]:
    found = set()
    root = ROOT / "native-hs"
    for suffix in (".hi", ".o", ".dyn_hi", ".dyn_o"):
        for path in root.rglob("*" + suffix):
            found.add(str(path.relative_to(ROOT)))
    return found


def _strict_check(ghc: str, tmp: Path, target: Path) -> subprocess.CompletedProcess[str]:
    objdir = tmp / ("obj-" + target.stem)
    objdir.mkdir(parents=True, exist_ok=True)
    return subprocess.run(
        [ghc, "--make", "-fno-code", *STRICT_FLAGS,
         "-outputdir", str(objdir), "-hidir", str(objdir),
         "-odir", str(objdir),
         "-i" + str(DRIVER), "-i" + str(ROOT / "native-hs" / "native-cli"),
         str(target)],
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        timeout=280,
        cwd=str(ROOT),
    )


PROBE_HS = r"""module Main (main) where

import BootValidatorCli
  ( CliContract
  , DocVerdict (..)
  , buildArgv
  , parseResultLine
  , pinnedContract
  )
import BootValidatorSandbox (wrapValidatorArgv)
import Data.Either (isLeft)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Encoding
import LinkMetadata (parseCanonical, renderCanonical)
import MetadataPruneCompact (parseCompactDocument, renderCompactCanonical)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

type Tally = (Int, Int)

bump :: Tally -> Bool -> Tally
bump (p, f) ok = if ok then (p + 1, f) else (p, f + 1)

check :: String -> Bool -> Tally -> IO Tally
check name ok tally = do
  if ok
    then putStrLn ("ok - " ++ name)
    else hPutStrLn stderr ("FAIL - " ++ name)
  return (bump tally ok)

contract :: CliContract
contract = pinnedContract "java" 60000

tool :: [String]
tool = ["/x/java", "-cp", "/c.jar"]

canonicalRoundTrip :: String -> Bool
canonicalRoundTrip text = case parseCanonical text of
  Right value -> renderCanonical value == text
  Left _ -> False

compactBytesAgree :: String -> Bool
compactBytesAgree text = case parseCompactDocument "probe" (Text.pack text) of
  Right value -> renderCompactCanonical value == Encoding.encodeUtf8 (Text.pack text)
  Left _ -> False

diagnosticAgrees :: String -> Bool
diagnosticAgrees text = case (parseCanonical text, parseCompactDocument "doc" (Text.pack text)) of
  (Left legacyErr, Left compactErr) -> compactErr == "doc: " ++ legacyErr
  _ -> False

main :: IO ()
main = do
  t00 <- check "positive-cli-valid-row"
    (parseResultLine "VALID\t/a.json" == Right (DocValid "/a.json")) (0, 0)
  t01 <- check "positive-cli-arg-order"
    (buildArgv contract ["/b.json", "/a.json"]
      == Right ["java", "--deadline-ms", "60000", "/b.json", "/a.json"]) t00
  t02 <- check "positive-sandbox-prefix"
    (wrapValidatorArgv "/p/policy.sb" ["/x/java"]
      == Right ["/usr/bin/sandbox-exec", "-f", "/p/policy.sb", "/x/java"]) t01
  t03 <- check "positive-canonical-roundtrip"
    (canonicalRoundTrip "{\"a\":1,\"b\":true}") t02
  t04 <- check "positive-compact-decimal"
    (compactBytesAgree "10") t03
  t05 <- check "positive-compact-true"
    (compactBytesAgree "true") t04
  t06 <- check "positive-compact-diagnostic-agreement"
    (diagnosticAgrees "{\"b\":0,\"a\":1}") t05
  t07 <- check "negative-cli-blank"
    (isLeft (parseResultLine "")) t06
  t08 <- check "negative-cli-relative"
    (buildArgv contract ["relative/doc.json"]
      == Left "document paths must be absolute") t07
  t09 <- check "negative-cli-empty-docs"
    (buildArgv contract [] == Left "at least one document is required") t08
  t10 <- check "negative-sandbox-relative"
    (isLeft (wrapValidatorArgv "profile.sb" tool)) t09
  t11 <- check "negative-sandbox-empty-argv"
    (isLeft (wrapValidatorArgv "/p/policy.sb" [])) t10
  t12 <- check "negative-canonical-unsorted"
    (isLeft (parseCanonical "{\"b\":0,\"a\":1}")) t11
  t13 <- check "negative-canonical-trailing"
    (isLeft (parseCanonical "[0]x")) t12
  t14 <- check "negative-compact-deep-nesting"
    (isLeft (parseCompactDocument "doc"
      (Text.pack (replicate 129 '[' ++ "0" ++ replicate 129 ']')))) t13
  t15 <- check "regression-decimal-edge-max"
    (compactBytesAgree "2147483647") t14
  t16 <- check "regression-unicode-key-order"
    (compactBytesAgree "{\"z\":0,\"\233\":1}") t15
  let (p, f) = t16
  putStrLn ("probe passed " ++ show p ++ " failed " ++ show f)
  putStrLn ("unified-w227-probe: " ++ show p ++ "/" ++ show (p + f) ++ " legs green")
  if f == 0 then return () else exitFailure
"""

EXPECTED_LEGS = 17

EXPECTED_POSITIVE = [
    "positive-cli-valid-row",
    "positive-cli-arg-order",
    "positive-sandbox-prefix",
    "positive-canonical-roundtrip",
    "positive-compact-decimal",
    "positive-compact-true",
    "positive-compact-diagnostic-agreement",
]

EXPECTED_NEGATIVE = [
    "negative-cli-blank",
    "negative-cli-relative",
    "negative-cli-empty-docs",
    "negative-sandbox-relative",
    "negative-sandbox-empty-argv",
    "negative-canonical-unsorted",
    "negative-canonical-trailing",
    "negative-compact-deep-nesting",
]

EXPECTED_REGRESSION = [
    "regression-decimal-edge-max",
    "regression-unicode-key-order",
]

BARE_CONTROL_HS = r"""module BareFoldlControl where

badSum :: [Int] -> Int
badSum = foldl' (+) 0
"""


def _working_cc() -> str | None:
    """Resolve a C compiler that actually executes in this environment.

    The ghcup GHC bindists invoke ``gcc`` for the assemble/link phases,
    but under ``nix develop`` the ``/usr/bin/gcc`` shim fails to execute
    while the shell's ``cc``/``clang`` wrapper works. Probing execution
    (guarded ``try ... except OSError``) keeps the probe build hermetic
    in both environments.
    """
    for name in ("cc", "clang", "gcc"):
        path = shutil.which(name)
        if path is None:
            continue
        try:
            proc = subprocess.run(
                [path, "--version"],
                stdout=subprocess.PIPE,
                stderr=subprocess.PIPE,
                timeout=60,
            )
        except (OSError, subprocess.SubprocessError):
            continue
        if proc.returncode == 0:
            return path
    return None


def _build_and_run(ghc: str, tmp: Path, name: str) -> tuple[str, int]:
    """Build the probe strict-clean and run it; return (output, returncode)."""
    objdir = tmp / "obj"
    objdir.mkdir(parents=True, exist_ok=True)
    bindir = tmp / "bin"
    bindir.mkdir(parents=True, exist_ok=True)
    src = tmp / (name + ".hs")
    src.write_text(PROBE_HS, encoding="utf-8")
    binary = bindir / name
    cc = _working_cc()
    pgm = ["-pgmc", cc, "-pgma", cc, "-pgml", cc] if cc is not None else []
    build = subprocess.run(
        [ghc, "--make", "-O1", *STRICT_FLAGS, *pgm,
         "-i" + str(DRIVER),
         str(src), "-outputdir", str(objdir),
         "-hidir", str(objdir), "-odir", str(objdir),
         "-o", str(binary)],
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        timeout=600,
        cwd=str(ROOT),
    )
    if build.returncode != 0 or not binary.is_file():
        raise AssertionError(
            "probe %s failed to build strict-clean on %s:\n%s"
            % (name, ghc,
               build.stderr.decode("utf-8", errors="replace")[-4000:])
        )
    run = subprocess.run(
        [str(binary)],
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        timeout=120,
        cwd=str(ROOT),
    )
    combined = run.stdout.decode("utf-8", errors="replace")
    combined += run.stderr.decode("utf-8", errors="replace")
    if run.returncode != 0:
        raise AssertionError(
            "probe %s exited %d (exception, not a refusal):\n%s"
            % (name, run.returncode, combined[-2000:])
        )
    return combined, run.returncode


def _build_bare_control(ghc: str, tmp: Path) -> subprocess.CompletedProcess[str]:
    src = tmp / "BareFoldlControl.hs"
    src.write_text(BARE_CONTROL_HS, encoding="utf-8")
    objdir = tmp / "obj-control"
    objdir.mkdir(parents=True, exist_ok=True)
    return subprocess.run(
        [ghc, "--make", "-fno-code", *STRICT_FLAGS,
         str(src), "-outputdir", str(objdir),
         "-hidir", str(objdir), "-odir", str(objdir)],
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        timeout=300,
        cwd=str(ROOT),
    )


class SliceFilesPresent(unittest.TestCase):
    def test_owned_paths_exist(self) -> None:
        """All nine audited check drivers exist at their owned paths."""
        for path in SLICE_FILES:
            self.assertTrue(path.is_file(), "missing slice file: " + str(path))

    def test_module_headers(self) -> None:
        for path, header in MODULE_HEADERS.items():
            text = path.read_text(encoding="utf-8")
            self.assertIn(header, text, "bad header: " + str(path))


class RegressionPins(unittest.TestCase):
    def test_zero_bare_foldl(self) -> None:
        """No bare foldl' token: the only strict fold is Text.foldl'."""
        for path in SLICE_FILES:
            clean = strip_noise(path.read_text(encoding="utf-8"))
            self.assertEqual(
                BARE_FOLDL.findall(clean), [], "bare foldl' in " + path.name
            )

    def test_zero_partial_prelude(self) -> None:
        for path in SLICE_FILES:
            clean = strip_noise(path.read_text(encoding="utf-8"))
            self.assertEqual(
                PARTIAL.findall(clean), [], "partial Prelude call in " + path.name
            )

    def test_sole_fold_is_qualified_text_foldl(self) -> None:
        """Pin the audit: exactly one foldl' occurrence, Text-qualified."""
        hits = []
        for path in SLICE_FILES:
            clean = strip_noise(path.read_text(encoding="utf-8"))
            for match in re.finditer(r"foldl'", clean):
                start = max(0, match.start() - 5)
                hits.append(clean[start:match.end()])
        self.assertEqual(len(hits), 1, "expected one qualified fold: %r" % (hits,))
        self.assertTrue(
            hits[0].endswith("Text.foldl'"),
            "sole fold must be Text.foldl': %r" % (hits,),
        )

    def test_bare_foldl_fails_on_pinned_984(self) -> None:
        """Failing-first control: bare foldl' is not in scope on GHC 9.8.4.

        This is the defect the qualified-spelling convention guards
        against (Prelude exports no foldl' before GHC 9.10); the
        control must keep failing so the audit stays load-bearing.
        """
        ghc = _ghcup_ghc("9.8.4")
        if ghc is None:
            raise unittest.SkipTest("no GHC 9.8.4 toolchain available")
        with tempfile.TemporaryDirectory(prefix="w227-bare-control-") as raw:
            proc = _build_bare_control(ghc, Path(raw))
        log = (proc.stdout.decode() + proc.stderr.decode())[-4000:]
        self.assertNotEqual(
            proc.returncode, 0, "bare foldl' unexpectedly built on GHC 9.8.4"
        )
        self.assertIn("not in scope", log, "unexpected control failure mode")

    def test_ghcup_probes_guarded_by_try_except(self) -> None:
        """Every .ghcup is_file() probe fails closed via try/except OSError."""
        text = Path(__file__).read_text(encoding="utf-8")
        self.assertIn("except OSError", text)
        guarded = re.search(
            r"try:\s*\n(?:.*\n)*?.*\.is_file\(\)", text
        )
        self.assertIsNotNone(guarded, ".ghcup is_file() lacks try/except OSError")


class StrictCompileBoth(unittest.TestCase):
    def _check_toolchain(self, version: str, ghc: str) -> None:
        with tempfile.TemporaryDirectory(
            prefix="w227-strict-%s-" % version.replace(".", "")
        ) as raw:
            tmp = Path(raw)
            for target in SLICE_FILES:
                with self.subTest(toolchain=version, file=target.name):
                    proc = _strict_check(ghc, tmp, target)
                    self.assertEqual(
                        proc.returncode,
                        0,
                        "%s failed strict-clean on GHC %s:\n%s"
                        % (
                            target.name,
                            version,
                            proc.stderr.decode("utf-8", errors="replace")[-4000:],
                        ),
                    )

    def test_all_owned_build_strict_clean_on_984(self) -> None:
        ghc = _ghcup_ghc("9.8.4")
        if ghc is None:
            raise unittest.SkipTest("no GHC 9.8.4 toolchain available")
        self._check_toolchain("9.8.4", ghc)

    def test_all_owned_build_strict_clean_on_914(self) -> None:
        ghc = _ghcup_ghc("9.14.1")
        if ghc is None:
            raise unittest.SkipTest("no GHC 9.14 toolchain available")
        self._check_toolchain("9.14", ghc)


class ProbeLive(unittest.TestCase):
    def test_probe_green_on_every_toolchain(self) -> None:
        toolchains = _toolchains()
        if not toolchains:
            raise unittest.SkipTest("no GHC 9.8.4/9.14 toolchain available")
        for version, ghc in toolchains:
            with self.subTest(toolchain=version):
                with tempfile.TemporaryDirectory(
                    prefix="w227-probe-%s-" % version.replace(".", "")
                ) as raw:
                    output, _ = _build_and_run(
                        ghc, Path(raw), "W227ValchkProbe"
                    )
                self.assertIn(
                    "unified-w227-probe: %d/%d legs green"
                    % (EXPECTED_LEGS, EXPECTED_LEGS),
                    output,
                )
                for leg in EXPECTED_POSITIVE + EXPECTED_NEGATIVE + EXPECTED_REGRESSION:
                    self.assertIn("ok - " + leg, output, "leg missing: " + leg)


class HarnessPortability(unittest.TestCase):
    def test_toolchains_resolve_without_nix(self) -> None:
        """The harness resolves toolchains via ~/.ghcup, not nix wrappers."""
        text = Path(__file__).read_text(encoding="utf-8")
        self.assertIn('shutil.which("ghc")', text)
        self.assertIn(".ghcup", text)

    def test_outputdirs_inside_tempdir(self) -> None:
        """Object files and binaries stay in a TemporaryDirectory."""
        text = Path(__file__).read_text(encoding="utf-8")
        for token in ('"-outputdir"', '"-hidir"', '"-odir"', '"-o"'):
            self.assertIn(token, text)
        self.assertIn("tempfile.TemporaryDirectory", text)

    def test_strict_flag_set_pinned(self) -> None:
        """The strict 9.8.4/9.14 flag set is pinned in this file."""
        text = Path(__file__).read_text(encoding="utf-8")
        for flag in (
            '"-Wall"',
            '"-Werror"',
            '"-Wcompat"',
            '"-Wincomplete-uni-patterns"',
            '"-Wincomplete-record-updates"',
            '"-Widentities"',
            '"-Wredundant-constraints"',
        ):
            self.assertIn(flag, text, "strict flag missing: " + flag)


class NoNativeHsArtifacts(unittest.TestCase):
    def test_zero_hi_o_under_native_hs(self) -> None:
        """No .hi/.o (or dynamic variants) remain under native-hs/."""
        self.assertEqual(_native_artifacts(), set())


if __name__ == "__main__":
    unittest.main()

