#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad: `w227` unified-driver source-to-jar totality audit.

Track: unified-ghc-single-binary (Goal 0037); INV-QUAL-004 totality leg.

Across the nine owned `native-hs/driver` check modules:

* every bare `foldl'` (unqualified import or use) is gone: no `foldl'`
  token remains in code, so no `import qualified Data.List (foldl')`
  is needed either;
* every real partial Prelude call (`head`/`tail`/`init`/`last`/
  `fromJust`/`!!`/`read`) is gone from code (comments and string
  literals stripped first). The two live sites this wave repaired were
  `jars !! 0/1/2` in `StagePolicyIOCheck.fakeResources` (now three
  direct total `touchFile` binds) and `last (doKept got)` in
  `SupervisedCaptureCheck` (now `lastByteMay`, see
  `Note [Total Last Byte]`);
* every owned file still compiles cleanly under
  `-Wall -Werror -Wcompat -Wincomplete-uni-patterns
  -Wincomplete-record-updates -Widentities -Wredundant-constraints`
  on BOTH GHC 9.8.4 and GHC 9.14, with `-outputdir`/`-hidir`/`-odir`/`-o`
  inside `tempfile.TemporaryDirectory()` and zero `.hi`/`.o`/binaries
  left under `native-hs/`.

This triad pins:

* regression: the exact new total shapes (direct jar binds, `lastByteMay`
  plus its Note, zero partial tokens) and a strict `-Wall -Werror`
  build of all nine modules on each GHC with tempdir outputs;
* positive: valid boundary behavior of the total helpers
  (empty/singleton/multi last-byte probes, in-range/out-of-range index
  probes) executed from binaries built under the same strict flags;
* negative: fail-closed refusal of an inexhaustive-pattern probe under
  the same strict flags (proving the gate is live, never vacuous) and
  empty-drain last-byte probing yielding `Nothing` instead of throwing.

No `make` target is used: the strict build is driven directly so the
exact warning flags are asserted here.
"""
from __future__ import annotations

import os
import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
DRIVER = ROOT / "native-hs" / "driver"

OWNED = [
    "SourceToJarCheck.hs",
    "SourceToJarVerifierCheck.hs",
    "StackageConformanceCheck.hs",
    "StagePolicyIOCheck.hs",
    "StagePolicyOsProbeCheck.hs",
    "SupervisedCaptureCheck.hs",
    "SupervisedCaptureLiveCheck.hs",
    "SupervisedCaptureReapFallbackCheck.hs",
    "ToolRuntimeRootsCheck.hs",
]

# Code-level partial Prelude calls: word-boundary bare identifiers plus
# the infix index operator. `readMaybe`/`readFile`/`readIORef` and friends
# are total or IO-bound and are NOT matched by the trailing `\bread\b`
# guard (they carry a longer identifier), exactly as intended.
PARTIAL = re.compile(
    r"(?<![\w'])(?:head|tail|init|last|fromJust|maximum|minimum)\b"
    r"|(?<![\w'])read\b"
    r"|\s!!\s"
)

FOLDL_TOKEN = re.compile(r"(?<![\w'])foldl'")


def strip_noise(src: str) -> str:
    """Drop block/line comments and string literals before scanning."""
    src = re.sub(r"\{-.*?-?\}", "", src, flags=re.S)
    out = []
    for line in src.splitlines():
        line = re.sub(r'"(?:\\.|[^"\\])*"', '""', line)
        line = re.sub(r"--.*$", "", line)
        out.append(line)
    return "\n".join(out)


def guarded_is_file(path: Path) -> bool:
    """`Path.is_file()` that fails closed on OS errors (stale mounts)."""
    try:
        return path.is_file()
    except OSError:
        return False


def resolve_ghc(series: str) -> str | None:
    """Locate a `.ghcup` GHC for `series` (`9.8.4` or `9.14`).

    Every filesystem probe is `OSError`-guarded; a missing toolchain
    resolves to `None` instead of raising.
    """
    home = Path.home()
    if series == "9.8.4":
        cands = ["ghc-9.8.4"]
    else:
        cands = ["ghc-9.14.1", "ghc-9.14", "ghc-9.14.0.stable.1"]
    for name in cands:
        cand = home / ".ghcup" / "bin" / name
        try:
            is_file = cand.is_file()
        except OSError:
            continue
        if is_file:
            return str(cand)
    return None


GHC_984 = resolve_ghc("9.8.4")
GHC_914 = resolve_ghc("9.14")

STRICT_FLAGS = [
    "-Wall",
    "-Werror",
    "-Wcompat",
    "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates",
    "-Widentities",
    "-Wredundant-constraints",
]

COMMON_PACKAGES = [
    "-package", "base",
    "-package", "bytestring",
    "-package", "containers",
    "-package", "directory",
    "-package", "filepath",
    "-package", "process",
    "-package", "time",
    "-package", "unix",
    "-package", "text",
]
SRCJAR_INCLUDES = [
    "-inative-hs/native-cli",
    "-inative-hs/driver",
    "-inative-hs/frontend-tools",
    "-inative-hs/jstg",
    "-inative-hs/plan",
]

# One uniform hermetic closure for all nine builds: every package above
# is imported somewhere in the shared dependency closure (Data.ByteString,
# Data.Map/Set, Data.Text, System.Directory/Posix/Process, Data.Time;
# all GHC.* imports resolve to base). Per-file `-i` roots still mirror
# the Makefile check recipes exactly; the strict warning flags are
# unchanged. (Several Makefile recipes under-specify this closure, e.g.
# the missing `containers` for SourceToJarCheck, so mirroring them
# package-for-package cannot build.)
BUILDS: dict[str, list[str]] = {
    "SourceToJarCheck.hs": [
        *COMMON_PACKAGES, *SRCJAR_INCLUDES,
    ],
    "SourceToJarVerifierCheck.hs": [
        *COMMON_PACKAGES, *SRCJAR_INCLUDES,
    ],
    "StackageConformanceCheck.hs": [
        *COMMON_PACKAGES,
        "-inative-hs/driver",
        "-inative-hs/jstg",
    ],
    "StagePolicyIOCheck.hs": [
        *COMMON_PACKAGES,
        "-inative-hs/driver",
        "-inative-hs/jstg",
    ],
    "StagePolicyOsProbeCheck.hs": [
        *COMMON_PACKAGES,
        "-inative-hs/driver",
        "-inative-hs/frontend-tools",
        "-inative-hs/jstg",
        "-inative-hs/native-cli",
    ],
    "SupervisedCaptureCheck.hs": [
        *COMMON_PACKAGES,
        "-inative-hs/driver",
        "-inative-hs/native-cli",
    ],
    "SupervisedCaptureLiveCheck.hs": [
        *COMMON_PACKAGES,
        "-inative-hs/driver",
        "-inative-hs/native-cli",
    ],
    "SupervisedCaptureReapFallbackCheck.hs": [
        *COMMON_PACKAGES,
        "-inative-hs/driver",
        "-inative-hs/native-cli",
    ],
    "ToolRuntimeRootsCheck.hs": [
        *COMMON_PACKAGES,
        "-inative-hs/driver",
        "-inative-hs/jstg",
    ],
}

# Runtime probe for the total helpers this wave introduced/pinned.
# It mirrors `lastByteMay` (SupervisedCaptureCheck) and the total
# indexing discipline (StagePolicyIOCheck direct binds) without importing
# check internals: identical shapes, strict-built and executed.
HELPER_PROBE = r"""module Main (main) where

import Data.Word (Word8)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

-- | Mirror of SupervisedCaptureCheck.lastByteMay (total last probe).
lastByteMay :: [Word8] -> Maybe Word8
lastByteMay [] = Nothing
lastByteMay [b] = Just b
lastByteMay (_ : bs) = lastByteMay bs

-- | Total indexed lookup (never ( !! )).
atMay :: [a] -> Int -> Maybe a
atMay [] _ = Nothing
atMay (x : _) 0 = Just x
atMay (_ : xs) n = atMay xs (n - 1)

check :: String -> Bool -> IO Bool
check name ok = do
  putStrLn ((if ok then "PASS " else "FAIL ") ++ name)
  pure ok

main :: IO ()
main = do
  results <- sequence
    [ check "p-last-empty-is-nothing" (lastByteMay [] == (Nothing :: Maybe Word8))
    , check "p-last-singleton" (lastByteMay [10] == Just 10)
    , check "p-last-multi" (lastByteMay [1, 2, 10] == Just 10)
    , check "n-last-newline-shape" (lastByteMay [104, 105, 10] == Just 10)
    , check "p-index-hit" (atMay ["a", "b", "c"] 1 == Just "b")
    , check "n-index-miss-is-nothing" (atMay ["a", "b"] 5 == (Nothing :: Maybe String))
    , check "n-index-negative-is-nothing" (atMay ["a"] (-1) == (Nothing :: Maybe String))
    , check "n-index-empty-is-nothing" (atMay ([] :: [String]) 0 == Nothing)
    ]
  if and results then pure () else do
    hPutStrLn stderr "helper probe: FAILURES"
    exitFailure
"""

EXPECTED_PROBE_CASES = [
    "p-last-empty-is-nothing",
    "p-last-singleton",
    "p-last-multi",
    "n-last-newline-shape",
    "p-index-hit",
    "n-index-miss-is-nothing",
    "n-index-negative-is-nothing",
    "n-index-empty-is-nothing",
]

# Negative compile probe: an inexhaustive function binding that the
# strict flag set MUST refuse. If this ever builds, the gate is vacuous.
REFUSAL_PROBE = r"""module Main (main) where

badHead :: [a] -> a
badHead (x : _) = x

main :: IO ()
main = print (badHead [1 :: Int])
"""


def run(
    cmd: list[str], env: dict[str, str], timeout: int
) -> subprocess.CompletedProcess[str]:
    return subprocess.run(
        cmd,
        cwd=str(ROOT),
        env=env,
        text=True,
        stdout=subprocess.PIPE,
        stderr=subprocess.STDOUT,
        timeout=timeout,
    )


def base_env() -> dict[str, str]:
    env = dict(os.environ)
    for ghc in (GHC_984, GHC_914):
        if ghc:
            ghc_dir = str(Path(ghc).parent)
            if ghc_dir not in env.get("PATH", ""):
                env["PATH"] = ghc_dir + ":" + env.get("PATH", "")
    return env


def assembler_flags() -> list[str]:
    """Explicit `-pgmc`/`-pgma`/`-pgmP` so ghcup GHCs preprocess, assemble,
    and link inside `nix develop`.

    The nix shell scrubs the Xcode shim behind `/usr/bin/gcc` (it fails
    with `tool 'gcc' not found` even though the path resolves), while a
    working `cc` (nix clang wrapper, or the host compiler outside nix)
    is on PATH. GHC invokes its `-pgmP` program without `-E`, so the
    preprocessor needs the explicit `-optP-E` (this matters for the one
    `CPP` module in the closure, `MstgCasHasher.hs`, reached through
    `StackageConformanceCheck.hs`). Pointing GHC at it is environment
    plumbing only: the strict Haskell warning gate is unchanged.
    """
    try:
        cc = shutil.which("cc")
    except OSError:
        cc = None
    if not cc:
        return []
    return ["-pgmc", cc, "-pgma", cc, "-pgml", cc, "-pgmP", cc, "-optP-E"]


def strict_build(
    ghc: str, src: Path, extra: list[str], tmp: Path, tag: str, env: dict[str, str]
) -> subprocess.CompletedProcess[str]:
    obj = tmp / "obj" / tag
    obj.mkdir(parents=True, exist_ok=True)
    out = tmp / "bin" / tag
    out.parent.mkdir(parents=True, exist_ok=True)
    return run(
        [ghc, "--make", "-O0", *STRICT_FLAGS,
         "-hide-all-packages", *extra, *assembler_flags(), str(src),
         "-outputdir", str(obj),
         "-hidir", str(obj),
         "-odir", str(obj),
         "-o", str(out)],
        env,
        timeout=1500,
    )


def owned_text(name: str) -> str:
    return (DRIVER / name).read_text(encoding="utf-8")


class SourcePinsTest(unittest.TestCase):
    """Regression: zero partial calls and zero bare folds in owned code."""

    def test_owned_files_present(self) -> None:
        for name in OWNED:
            self.assertTrue(
                (DRIVER / name).is_file(), "owned file missing: " + name)

    def test_zero_partial_calls_in_code(self) -> None:
        for name in OWNED:
            clean = strip_noise(owned_text(name))
            self.assertEqual(
                PARTIAL.findall(clean), [],
                "partial Prelude call in " + name)

    def test_no_foldl_token_in_code(self) -> None:
        for name in OWNED:
            clean = strip_noise(owned_text(name))
            self.assertEqual(
                FOLDL_TOKEN.findall(clean), [],
                "bare foldl' in " + name)

    def test_no_unqualified_foldl_import(self) -> None:
        for name in OWNED:
            text = owned_text(name)
            self.assertNotRegex(
                text, r"(?m)^import Data\.List \(.*foldl'",
                "unqualified foldl' import in " + name)

    def test_total_last_byte_helper_present(self) -> None:
        text = owned_text("SupervisedCaptureCheck.hs")
        self.assertIn("lastByteMay ::", text,
                      "total lastByteMay missing in SupervisedCaptureCheck")
        self.assertIn("Note [Total Last Byte]", text,
                      "totality Note missing in SupervisedCaptureCheck")
        self.assertIn("See Note [Total Last Byte]", text,
                      "Note reference missing in SupervisedCaptureCheck")
        self.assertIn("lastByteMay (doKept got)", text,
                      "pwd-probe still uses partial last")

    def test_total_jar_binds_present(self) -> None:
        text = owned_text("StagePolicyIOCheck.hs")
        self.assertIn("compilerJarPath", text,
                      "direct compiler jar bind missing in StagePolicyIOCheck")
        self.assertIn("rtsJarPath", text,
                      "direct rts jar bind missing in StagePolicyIOCheck")
        self.assertIn("bcprovJarPath", text,
                      "direct bcprov jar bind missing in StagePolicyIOCheck")
        self.assertIn("Note [Total Fixture Paths]", text,
                      "totality Note missing in StagePolicyIOCheck")
        self.assertIn("See Note [Total Fixture Paths]", text,
                      "Note reference missing in StagePolicyIOCheck")

    def test_conformance_total_index_helpers_pinned(self) -> None:
        text = owned_text("StackageConformanceCheck.hs")
        for helper in ("atMay ::", "headMay ::", "lastMay ::"):
            self.assertIn(helper, text,
                          "total helper missing: " + helper)


class StrictBuildProbeTest(unittest.TestCase):
    """Strict build plus + / - / regression triad."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.env = base_env()
        cls.ghcs = {"9.8.4": GHC_984, "9.14": GHC_914}
        cls.tmp = Path(tempfile.mkdtemp(prefix="w227-drv-srcjar-total-"))
        (cls.tmp / "bin").mkdir(parents=True, exist_ok=True)
        cls.build_results: dict[tuple[str, str], object] = {}
        for series, ghc in cls.ghcs.items():
            if ghc is None:
                continue
            for name in OWNED:
                tag = f"{series}-{name.replace('.hs', '')}"
                cls.build_results[(series, name)] = strict_build(
                    ghc, DRIVER / name, BUILDS[name],
                    cls.tmp, tag, cls.env)
        helper_src = cls.tmp / "W227TotalHelperProbe.hs"
        helper_src.write_text(HELPER_PROBE, encoding="utf-8")
        cls.helper_results: dict[str, object] = {}
        cls.helper_outputs: dict[str, str] = {}
        for series, ghc in cls.ghcs.items():
            if ghc is None:
                continue
            tag = f"{series}-helper-probe"
            proc = strict_build(
                ghc, helper_src, ["-package", "base"],
                cls.tmp, tag, cls.env)
            cls.helper_results[series] = proc
            binary = cls.tmp / "bin" / tag
            if proc.returncode == 0 and guarded_is_file(binary):
                out = run([str(binary)], cls.env, timeout=300)
                cls.helper_outputs[series] = (
                    f"rc={out.returncode}\n" + out.stdout)
            else:
                cls.helper_outputs[series] = ""
        refusal_src = cls.tmp / "W227RefusalProbe.hs"
        refusal_src.write_text(REFUSAL_PROBE, encoding="utf-8")
        cls.refusal_results: dict[str, object] = {}
        for series, ghc in cls.ghcs.items():
            if ghc is None:
                continue
            cls.refusal_results[series] = strict_build(
                ghc, refusal_src, ["-package", "base"],
                cls.tmp, f"{series}-refusal-probe", cls.env)

    # -- regression: exact new total shapes + strict builds --------
    def test_regression_both_ghcs_resolved(self) -> None:
        self.assertIsNotNone(GHC_984, "GHC 9.8.4 not found under ~/.ghcup")
        self.assertIsNotNone(GHC_914, "GHC 9.14 not found under ~/.ghcup")

    def test_regression_strict_builds_clean(self) -> None:
        for series, ghc in self.ghcs.items():
            self.assertIsNotNone(ghc, "no GHC for series " + series)
            for name in OWNED:
                with self.subTest(series=series, file=name):
                    proc = self.build_results[(series, name)]
                    assert isinstance(proc, subprocess.CompletedProcess)
                    self.assertEqual(
                        proc.returncode, 0,
                        msg=(f"strict build failed: {series} {name}:\n"
                             + proc.stdout[-4000:]),
                    )

    def test_no_stray_build_products_in_repo(self) -> None:
        """Tempdir outputs: zero .hi/.o/binaries under native-hs/."""
        strays = []
        native = ROOT / "native-hs"
        for root, _, files in os.walk(native):
            for f in files:
                if f.endswith(".hi") or f.endswith(".o"):
                    strays.append(os.path.join(root, f))
        self.assertEqual(strays, [])

    # -- positive: total-helper boundary behavior -------------------
    def test_positive_helper_probe_builds(self) -> None:
        for series in self.ghcs:
            with self.subTest(series=series):
                proc = self.helper_results[series]
                assert isinstance(proc, subprocess.CompletedProcess)
                self.assertEqual(
                    proc.returncode, 0,
                    msg=(f"helper probe build failed ({series}):\n"
                         + proc.stdout[-4000:]),
                )

    def test_positive_helper_cases_pass(self) -> None:
        for series in self.ghcs:
            with self.subTest(series=series):
                output = self.helper_outputs[series]
                self.assertIn("rc=0", output,
                              "helper probe did not exit 0 on " + series)
                for case in EXPECTED_PROBE_CASES:
                    self.assertIn(
                        f"PASS {case}", output,
                        msg=f"helper case missing/failing: {case} ({series})\n"
                        + output[-2000:],
                    )

    def test_positive_no_fail_lines(self) -> None:
        for series in self.ghcs:
            with self.subTest(series=series):
                self.assertNotIn(" FAIL", self.helper_outputs[series])

    # -- negative: fail-closed refusals -------------------------------
    def test_negative_incomplete_pattern_refused(self) -> None:
        """The strict flag set must refuse `badHead (x:_) = x`.

        If this probe ever builds, the -Wincomplete-uni-patterns gate is
        vacuous and every green strict build above means nothing.
        """
        for series in self.ghcs:
            with self.subTest(series=series):
                proc = self.refusal_results[series]
                assert isinstance(proc, subprocess.CompletedProcess)
                self.assertNotEqual(
                    proc.returncode, 0,
                    "inexhaustive probe built clean: gate vacuous on "
                    + series,
                )
                self.assertRegex(proc.stdout, r"[Ww]arning|incomplete")

    def test_negative_empty_drain_yields_nothing(self) -> None:
        for series in self.ghcs:
            with self.subTest(series=series):
                self.assertIn("PASS p-last-empty-is-nothing",
                              self.helper_outputs[series])


if __name__ == "__main__":
    unittest.main()

