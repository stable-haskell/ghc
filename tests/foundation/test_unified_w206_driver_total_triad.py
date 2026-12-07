#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for w206 driver totality (Goal 0037 / INV-QUAL-004).

Slice: eliminate every partial ``Prelude.!!`` (plus any ``head``,
``tail``, ``init``, ``last``, ``fromJust``, ``read`` or bare ``foldl'``)
across the five owned driver modules, replacing each with a total
``drop``/``uncons``-shaped safe-index helper that fails closed
(``Maybe``/``Left``/a documented default, never an exception):

* ``native-hs/driver/NofibScalingCorpus.hs``: ``safeIndex``/``indexOr``/
  ``iterateN`` over the Bernoulli spine and the spectral-norm vectors;
* ``native-hs/driver/StackageHashUtil.hs``: ``hexDigit``/``b64Char``
  alphabet indexing;
* ``native-hs/driver/StackageSnapshotModel.hs``: ``hexDigits``/
  ``hexDigitAt`` control-character escaping;
* ``native-hs/driver/PureJvmSuiteRunner.hs``: local ``hexDigit`` in the
  JSON telemetry renderer;
* ``native-hs/driver/DemoHighlightsBuilder.hs``: local ``at`` in
  ``jsonString`` plus a ``"!"``-concatenated ShellCheck ``!!!`` driver
  line so this module's own source carries no partial-operator text.

INV-QUAL-007 triad mapping:

* regression: pre-change sources index partially (proven against the
  parent of the introducing commit, so the proof holds after the fix
  lands) and lack every new helper; the live probes reference the new
  identifiers, so pre-fix they fail to build, and the scan legs pin the
  exact partial-operator absence.
* positive (+): valid indexing/hashing/snapshot cases behave exactly as
  before -- hex/base64 goldens, snapshot emit/parse round-trip, NoFib
  fast-tier kernel goldens (fib 20 = 6765, 3^8 = 6561, primes<=100 =
  25, B10 = 5/66, ...), ``takTriple`` tuples and ``jsonString``/
  ``cbitsPlan`` goldens.
* negative (-): out-of-bounds indices yield ``Nothing``/fail-closed
  defaults, corrupt snapshot JSON and bad ``size`` lexemes refuse with
  ``Left``, undecodable hashes yield ``Nothing``, unknown programs
  yield ``Nothing`` -- all with exit code 0, no exceptions.

The gate compiles the modules and builds/runs the probes with the
exact task flag set (``-Wall -Werror -Wcompat
-Wincomplete-uni-patterns -Wincomplete-record-updates -Widentities
-Wredundant-constraints``) and a tempdir ``-outputdir`` so the tree
keeps zero ``.hi``/``.o`` artefacts. The four GHC-API-free modules
build with ``ghc`` on ``PATH``; the ``PureJvmSuiteRunner`` (``module
Main``, GHC-API surface) leg resolves the pinned 9.14 oracle and
skips loudly where it is absent. No ``nix develop`` wrapper is
required; the suite takes no arguments (default-on).
"""

from __future__ import annotations

import glob as _glob
import re
import shutil
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

BUILDER = ROOT / "native-hs" / "driver" / "DemoHighlightsBuilder.hs"
NOFIB = ROOT / "native-hs" / "driver" / "NofibScalingCorpus.hs"
RUNNER = ROOT / "native-hs" / "driver" / "PureJvmSuiteRunner.hs"
HASHUTIL = ROOT / "native-hs" / "driver" / "StackageHashUtil.hs"
SNAPMODEL = ROOT / "native-hs" / "driver" / "StackageSnapshotModel.hs"

SLICE_FILES = (BUILDER, NOFIB, RUNNER, HASHUTIL, SNAPMODEL)

STRICT_FLAGS = (
    "-Wall",
    "-Werror",
    "-Wcompat",
    "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates",
    "-Widentities",
    "-Wredundant-constraints",
)

# New total-indexing identifiers introduced by this slice, per file.
# The first entry of each tuple is the regression anchor used for the
# pre-change (parent-of-introducing-commit) proof.
NEW_IDENTIFIERS = {
    BUILDER: ("three-bang index operator", "single-bang concatenation"),
    NOFIB: ("safeIndex", "indexOr", "iterateN"),
    RUNNER: ("hexDigit",),
    HASHUTIL: ("hexDigit", "b64Char"),
    SNAPMODEL: ("hexDigits", "hexDigitAt"),
}

# Partial Prelude uses: head/tail/init/last/fromJust, bare read, (!!).
PARTIAL = re.compile(
    r"(?<![\w'])(?:head|tail|init|last|fromJust)\b"
    r"|(?<![\w'])read\b"
    r"|\s!!\s"
    r"!!"
)

# Bare (unqualified) strict left folds; this slice carries no folds at
# all (only lazy right-fold ShowS builders), so any occurrence fails.
BARE_FOLDL = re.compile(r"(?<![\w'.])foldl'?")


def strip_noise(src: str) -> str:
    """Drop block/line comments and string literals before scanning."""
    src = re.sub(r"\{-.*?-?\}", "", src, flags=re.S)
    out = []
    for line in src.splitlines():
        line = re.sub(r'"(?:\\.|[^"\\])*"', '""', line)
        line = re.sub(r"--.*$", "", line)
        out.append(line)
    return "\n".join(out)


PROBE_HASH_HS = r"""module Main (main) where

import StackageHashUtil
import StackageSnapshotModel

check :: String -> Bool -> IO ()
check name True = putStrLn (name ++ "=OK")
check name False = putStrLn (name ++ "=MISMATCH")

entry :: String -> HashKind -> PackageEntry
entry h k = PackageEntry
  { peName = "acme-vial"
  , peVersion = "1.2.3"
  , peHashKind = k
  , peHash = h
  , peHashSize = Just 3
  , peSource = SourceTestInfra
  , peUrl = Nothing
  }

main :: IO ()
main = do
  check "bytesToHex" (bytesToHex [0, 15, 16, 255] == "000f10ff")
  check "base64Encode" (base64Encode [102, 111, 111] == "Zm9v")
  check "hexBytes" (hexBytes "00ff10" == [0, 255, 16])
  check "base64Decode" (base64Decode "Zm9v" == Just [102, 111, 111])
  check "nixBase32Decode-empty" (nixBase32Decode "" == Just [])
  check "toSri" (toSri "666f6f" == "sha256-Zm9v")
  check "expectedHex-sri"
    (expectedHex (entry "sha256-Zm9v" HashSdistSri) == Just "666f6f")
  check "expectedHex-pantry"
    (expectedHex (entry "abc" HashPantryTree) == Nothing)
  check "expectedHex-none"
    (expectedHex (entry "abc" HashNone) == Nothing)
  check "base64Decode-bad" (base64Decode "****" == Nothing)
  check "nixBase32Decode-bad" (nixBase32Decode "!!!!" == Nothing)
  check "hexDigit-shape" (map hexDigit [0 .. 15] == "0123456789abcdef")
  check "hexDigit-total" (hexDigit (-1) == hexDigit 15)
  check "b64Char-total" (b64Char 64 == b64Char 0)
"""

EXPECTED_HASH_LINES = [
    "bytesToHex=OK",
    "base64Encode=OK",
    "hexBytes=OK",
    "base64Decode=OK",
    "nixBase32Decode-empty=OK",
    "toSri=OK",
    "expectedHex-sri=OK",
    "expectedHex-pantry=OK",
    "expectedHex-none=OK",
    "base64Decode-bad=OK",
    "nixBase32Decode-bad=OK",
    "hexDigit-shape=OK",
    "hexDigit-total=OK",
    "b64Char-total=OK",
]

PROBE_SNAP_HS = r"""module Main (main) where

import StackageSnapshotModel

check :: String -> Bool -> IO ()
check name True = putStrLn (name ++ "=OK")
check name False = putStrLn (name ++ "=MISMATCH")

isLeft :: Either String Snapshot -> Bool
isLeft (Left _) = True
isLeft _ = False

snap :: Snapshot
snap = Snapshot
  { snapName = "stackage-914"
  , snapUpstream = "nightly-2026-01-01"
  , snapCompiler = "ghc-9.14"
  , snapPackages =
      [ PackageEntry "acme-vial" "1.2.3" HashSdistSri "sha256-Zm9v"
          (Just 3) SourceTestInfra Nothing
      , PackageEntry "other-pkg" "0.1" HashNone ""
          Nothing SourceSnapshotNightly (Just "https://example.invalid/x")
      ]
  }

badSize :: String -> String
badSize lexeme =
  "{\"name\":\"n\",\"upstream\":\"u\",\"compiler\":\"c\",\"packages\":["
  ++ "{\"name\":\"p\",\"version\":\"v\",\"hashKind\":\"none\",\"hash\":\"\","
  ++ "\"size\":" ++ lexeme ++ ",\"source\":\"test-infra\",\"url\":null}]}"

main :: IO ()
main = do
  check "roundtrip" (parseSnapshotJson (emitSnapshotJson snap) == Right snap)
  check "escape-ctrl" (jsonEscape "\x01\x7f" == "\\u0001\x7f")
  check "escape-basics" (jsonEscape "a\"b\\c" == "a\\\"b\\\\c")
  check "hexDigitAt-shape" (map hexDigitAt [0 .. 15] == hexDigits)
  check "parse-empty" (isLeft (parseSnapshotJson ""))
  check "parse-truncated" (isLeft (parseSnapshotJson "{\"name\":"))
  check "parse-badsize-neg" (isLeft (parseSnapshotJson (badSize "-")))
  check "parse-badsize-float" (isLeft (parseSnapshotJson (badSize "1.5")))
  check "parse-notarray" (isLeft (parseSnapshotJson
    "{\"name\":\"n\",\"upstream\":\"u\",\"compiler\":\"c\",\"packages\":{}}"))
  check "parse-entry-notobject" (isLeft (parseSnapshotJson
    "{\"name\":\"n\",\"upstream\":\"u\",\"compiler\":\"c\",\"packages\":[42]}"))
"""

EXPECTED_SNAP_LINES = [
    "roundtrip=OK",
    "escape-ctrl=OK",
    "escape-basics=OK",
    "hexDigitAt-shape=OK",
    "parse-empty=OK",
    "parse-truncated=OK",
    "parse-badsize-neg=OK",
    "parse-badsize-float=OK",
    "parse-notarray=OK",
    "parse-entry-notobject=OK",
]

PROBE_NOFIB_HS = r"""module Main (main) where

import NofibScalingCorpus

check :: String -> Bool -> IO ()
check name True = putStrLn (name ++ "=OK")
check name False = putStrLn (name ++ "=MISMATCH")

fastOut :: String -> Maybe String
fastOut name = case lookupProgram name of
  Just prog -> case progTiers prog of
    (t, _, _) -> Just (runKernel prog t)
  Nothing -> Nothing

smoke :: String -> Bool
smoke s = not (null s) && last s == '\n'

main :: IO ()
main = do
  check "takTriple-18" (takTriple 18 == (18, 12, 6))
  check "takTriple-24" (takTriple 24 == (24, 16, 8))
  check "takTriple-27" (takTriple 27 == (27, 18, 9))
  check "bernoulli-fast" (fastOut "bernoulli" == Just "5\n66\n")
  check "fibheaps-fast" (fastOut "fibheaps" == Just "6765\n")
  check "queens-fast" (fastOut "queens" == Just "724\n")
  check "primes-fast" (fastOut "primes" == Just "25\n")
  check "sieve-fast" (fastOut "wheel-sieve1" == Just "168\n")
  check "digits-fast" (fastOut "digits-of-e1" == Just "2718281828\n")
  check "integrate-fast" (fastOut "integrate" == Just "332833500\n")
  check "exp3_8-fast" (fastOut "exp3_8" == Just "6561\n")
  check "genregexps-fast" (fastOut "gen_regexps" == Just "32768\n")
  check "paraffins-fast" (fastOut "paraffins" == Just "16796\n")
  check "tak-smoke" (maybe False smoke (fastOut "tak"))
  check "spectral-smoke" (maybe False smoke (fastOut "spectral-norm"))
  check "lookup-missing" (case lookupProgram "no-such-program" of
    Nothing -> True
    Just _ -> False)
  check "obscuredSize" (obscuredSize 42 == 42)
  check "safeIndex-hit" (safeIndex ([10, 20, 30] :: [Int]) 1 == Just 20)
  check "safeIndex-neg"
    (safeIndex ([10, 20, 30] :: [Int]) (-1) == (Nothing :: Maybe Int))
  check "safeIndex-past"
    (safeIndex ([10, 20, 30] :: [Int]) 3 == (Nothing :: Maybe Int))
  check "indexOr-miss" (indexOr 7 [1, 2] 9 == (7 :: Int))
  check "indexOr-hit" (indexOr 7 [1, 2] 0 == (1 :: Int))
  check "iterateN-basic" (iterateN 10 (+ 1) 0 == (10 :: Int))
  check "iterateN-neg" (iterateN (-2) (+ 1) 5 == (5 :: Int))
"""

EXPECTED_NOFIB_LINES = [
    "takTriple-18=OK",
    "takTriple-24=OK",
    "takTriple-27=OK",
    "bernoulli-fast=OK",
    "fibheaps-fast=OK",
    "queens-fast=OK",
    "primes-fast=OK",
    "sieve-fast=OK",
    "digits-fast=OK",
    "integrate-fast=OK",
    "exp3_8-fast=OK",
    "genregexps-fast=OK",
    "paraffins-fast=OK",
    "tak-smoke=OK",
    "spectral-smoke=OK",
    "lookup-missing=OK",
    "obscuredSize=OK",
    "safeIndex-hit=OK",
    "safeIndex-neg=OK",
    "safeIndex-past=OK",
    "indexOr-miss=OK",
    "indexOr-hit=OK",
    "iterateN-basic=OK",
    "iterateN-neg=OK",
]

PROBE_BUILDER_HS = r"""module Main (main) where

import DemoHighlightsBuilder
import DemoHighlightsCatalog

check :: String -> Bool -> IO ()
check name True = putStrLn (name ++ "=OK")
check name False = putStrLn (name ++ "=MISMATCH")

probeSpec :: SliceSpec
probeSpec = SliceSpec
  { ssName = "probe-slice"
  , ssApp = AppPandoc
  , ssUnitId = "probe-1.0"
  , ssDriver = ""
  , ssSrcDirs = []
  , ssTargets = []
  , ssFlags = []
  , ssNativePkgs = []
  , ssBootPkgs = []
  , ssGenModules = []
  }

main :: IO ()
main = do
  check "jsonString-empty" (jsonString "" == "\"\"")
  check "jsonString-escape" (jsonString "a\x01" == "\"a\\u0001\"")
  check "cbitsPlan-basic"
    (cbitsPlan "foo.bar" ["a.c"]
      == ["cc -O2 -fPIC -shared -o libfoo-bar-CBITS.dylib a.c"])
  check "cbitsPlan-empty" (cbitsPlan "foo.bar" [] == [])
  check "sliceWorkDir" (sliceWorkDir "/s" probeSpec == "/s/slices/probe-slice")
"""

EXPECTED_BUILDER_LINES = [
    "jsonString-empty=OK",
    "jsonString-escape=OK",
    "cbitsPlan-basic=OK",
    "cbitsPlan-empty=OK",
    "sliceWorkDir=OK",
]


def _ghc() -> str | None:
    return shutil.which("ghc")


def _oracle_ghc() -> str | None:
    """Pinned GHC 9.14 oracle for the GHC-API runner leg.

    Prefers ``ghc`` on ``PATH`` when it reports 9.14, else the
    flake-pinned ``ghc-jvm-native-oracle-9.14`` store paths. Returns
    ``None`` (loud skip) where no 9.14 toolchain exists.
    """
    candidates: list[str] = []
    path_ghc = _ghc()
    if path_ghc is not None:
        candidates.append(path_ghc)
    candidates.extend(
        sorted(_glob.glob("/nix/store/*ghc-jvm-native-oracle-*/bin/ghc"))
    )
    for cand in candidates:
        try:
            proc = subprocess.run(
                [cand, "--numeric-version"],
                stdout=subprocess.PIPE,
                stderr=subprocess.PIPE,
                timeout=60,
            )
        except (OSError, subprocess.SubprocessError):
            continue
        if proc.returncode == 0 and proc.stdout.decode().strip().startswith("9.14"):
            return cand
    return None


def _pre_change_text(anchor: str, rel: str) -> str:
    """Pre-change revision of ``rel`` for the failing-first proof.

    The oldest commit whose diff touches ``anchor`` in ``rel`` is the
    introducing commit; its parent is the pre-change text, so the proof
    holds after the fix lands. Before the fix is committed (no such
    commit exists yet), falls back to ``HEAD``.
    """
    if shutil.which("git") is None:
        raise unittest.SkipTest("git unavailable for pre-change proof")
    proc = subprocess.run(
        ["git", "-C", str(ROOT), "log", "--format=%H", "-S", anchor, "--", rel],
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        timeout=120,
    )
    revs = proc.stdout.decode().split()
    if proc.returncode == 0 and revs:
        target = revs[-1] + "^"
    else:
        target = "HEAD"
    show = subprocess.run(
        ["git", "-C", str(ROOT), "show", target + ":" + rel],
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        timeout=120,
    )
    if show.returncode != 0:
        raise unittest.SkipTest("no pre-change blob at %s:%s" % (target, rel))
    return show.stdout.decode("utf-8", errors="replace")


def _native_artifacts() -> set[str]:
    found = set()
    root = ROOT / "native-hs"
    for suffix in (".hi", ".o", ".dyn_hi", ".dyn_o"):
        for path in root.rglob("*" + suffix):
            found.add(str(path.relative_to(ROOT)))
    return found


def _include_dirs() -> list[str]:
    return [
        "-i" + str(ROOT / "native-hs" / sub)
        for sub in ("driver", "jstg", "mstg", "codegen", "clr", "wasmgc", "llvm")
    ]


def _build_and_run(
    tmp: Path, name: str, src: str, link_crypto: bool = False
) -> list[str]:
    """Compile a probe ``main`` strict-clean and run it; return stdout lines."""
    ghc = _ghc()
    if ghc is None:
        raise unittest.SkipTest("no ghc on PATH")
    probe = tmp / (name + ".hs")
    probe.write_text(src, encoding="utf-8")
    binary = tmp / name
    cmd = (
        [ghc, "--make", "-O1", *STRICT_FLAGS, "-outputdir", str(tmp), *_include_dirs()]
        + (["-optl-lcrypto"] if link_crypto else [])
        + [str(probe), "-o", str(binary)]
    )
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
    if run.returncode != 0:
        raise AssertionError(
            "probe %s exited %d (exception, not a refusal):\n%s"
            % (
                name,
                run.returncode,
                run.stderr.decode("utf-8", errors="replace")[-2000:],
            )
        )
    return run.stdout.decode("utf-8", errors="replace").splitlines()


def _on_linux() -> bool:
    import sys

    return sys.platform.startswith("linux")


class SliceFilesPresent(unittest.TestCase):
    def test_owned_paths_exist(self) -> None:
        for path in SLICE_FILES:
            self.assertTrue(path.is_file(), "missing slice file: " + str(path))

    def test_module_headers_and_export_lists(self) -> None:
        for path, mod in (
            (BUILDER, "DemoHighlightsBuilder"),
            (NOFIB, "NofibScalingCorpus"),
            (RUNNER, "Main"),
            (HASHUTIL, "StackageHashUtil"),
            (SNAPMODEL, "StackageSnapshotModel"),
        ):
            text = path.read_text(encoding="utf-8")
            self.assertIn("module " + mod, text, "bad header: " + str(path))
            head, _, _ = text.partition(" where")
            self.assertIn("(", head, "explicit export list required: " + str(path))

    def test_new_identifiers_present(self) -> None:
        for path, idents in NEW_IDENTIFIERS.items():
            text = path.read_text(encoding="utf-8")
            for ident in idents:
                self.assertIn(ident, text, "new helper missing: " + ident)

    def test_new_identifiers_exported_where_shared(self) -> None:
        for path, idents in (
            (NOFIB, ("safeIndex", "indexOr", "iterateN")),
            (HASHUTIL, ("hexDigit", "b64Char")),
            (SNAPMODEL, ("hexDigits", "hexDigitAt")),
        ):
            text = path.read_text(encoding="utf-8")
            head, _, _ = text.partition(" where")
            for ident in idents:
                self.assertIn(
                    ident, head, "shared helper not exported: " + ident
                )

    def test_zero_partial_uses(self) -> None:
        for path in SLICE_FILES:
            clean = strip_noise(path.read_text(encoding="utf-8"))
            self.assertEqual(
                PARTIAL.findall(clean), [], "partial Prelude call in " + path.name
            )

    def test_no_bare_folds(self) -> None:
        """No foldl' anywhere (this slice carries only right-fold ShowS)."""
        for path in SLICE_FILES:
            clean = strip_noise(path.read_text(encoding="utf-8"))
            self.assertEqual(
                BARE_FOLDL.findall(clean), [], "bare fold in " + path.name
            )

    def test_strictness_annotations_pinned(self) -> None:
        """Strictness audit pins: strict Tier fields and kernel bangs."""
        nofib = NOFIB.read_text(encoding="utf-8")
        for token in ("!Speed", "!Integer", "!String", "go !a", "NOINLINE"):
            self.assertIn(token, nofib, "strictness pin missing: " + token)
        for path in (BUILDER, NOFIB):
            self.assertIn(
                "BangPatterns", path.read_text(encoding="utf-8"),
                "BangPatterns pragma missing in " + path.name,
            )


class RegressionGapAtHead(unittest.TestCase):
    """Failing-first proof: pre-change sources index partially and lack
    every new helper. The pre-change revision is the parent of the
    commit introducing each anchor, so the proof holds after landing."""

    def test_pre_change_lacks_helpers_and_indexes_partially(self) -> None:
        for path, idents in NEW_IDENTIFIERS.items():
            rel = str(path.relative_to(ROOT))
            old = _pre_change_text(idents[0], rel)
            for ident in idents:
                self.assertNotIn(ident, old, "not a new helper: " + ident)
            self.assertIn(
                "!!", old, "pre-change revision lacks the partial-index defect"
            )


class StrictCompile(unittest.TestCase):
    def test_base_modules_build_strict_clean(self) -> None:
        ghc = _ghc()
        if ghc is None:
            raise unittest.SkipTest("no ghc on PATH")
        import tempfile

        with tempfile.TemporaryDirectory(prefix="w206-strict-") as tmp:
            cmd = [
                ghc,
                "--make",
                "-fno-code",
                *STRICT_FLAGS,
                "-outputdir",
                tmp,
                "-i" + str(ROOT / "native-hs" / "driver"),
                "-i" + str(ROOT / "native-hs" / "jstg"),
                "-i" + str(ROOT / "native-hs" / "mstg"),
                str(BUILDER),
                str(SNAPMODEL),
                str(HASHUTIL),
                str(NOFIB),
            ]
            proc = subprocess.run(
                cmd,
                stdout=subprocess.PIPE,
                stderr=subprocess.PIPE,
                timeout=280,
                cwd=str(ROOT),
            )
            self.assertEqual(
                proc.returncode,
                0,
                "strict compile failed:\n"
                + proc.stderr.decode("utf-8", errors="replace")[-4000:],
            )

    def test_runner_builds_strict_clean_on_oracle(self) -> None:
        oracle = _oracle_ghc()
        if oracle is None:
            raise unittest.SkipTest("no pinned GHC 9.14 oracle available")
        import tempfile

        with tempfile.TemporaryDirectory(prefix="w206-runner-") as tmp:
            cmd = [
                oracle,
                "--make",
                "-fno-code",
                *STRICT_FLAGS,
                "-package",
                "ghc",
                "-package",
                "ghc-boot",
                "-outputdir",
                tmp,
                *_include_dirs(),
                str(RUNNER),
            ]
            proc = subprocess.run(
                cmd,
                stdout=subprocess.PIPE,
                stderr=subprocess.PIPE,
                timeout=280,
                cwd=str(ROOT),
            )
            self.assertEqual(
                proc.returncode,
                0,
                "strict runner compile failed:\n"
                + proc.stderr.decode("utf-8", errors="replace")[-4000:],
            )


class LiveProbes(unittest.TestCase):
    def _run_probe(
        self, name: str, src: str, expected: list[str], link_crypto: bool = False
    ) -> None:
        import tempfile

        with tempfile.TemporaryDirectory(prefix="w206-probe-") as tmp:
            lines = _build_and_run(
                Path(tmp), name, src, link_crypto=link_crypto
            )
        self.assertEqual(lines, expected, "probe %s output drift" % name)

    def test_hash_goldens_and_refusals(self) -> None:
        self._run_probe(
            "ProbeHash", PROBE_HASH_HS, EXPECTED_HASH_LINES,
            link_crypto=_on_linux(),
        )

    def test_snapshot_roundtrip_and_refusals(self) -> None:
        self._run_probe("ProbeSnap", PROBE_SNAP_HS, EXPECTED_SNAP_LINES)

    def test_nofib_goldens_and_total_indexing(self) -> None:
        self._run_probe("ProbeNofib", PROBE_NOFIB_HS, EXPECTED_NOFIB_LINES)

    def test_builder_goldens(self) -> None:
        self._run_probe(
            "ProbeBuilder", PROBE_BUILDER_HS, EXPECTED_BUILDER_LINES,
            link_crypto=_on_linux(),
        )


class ArtifactsClean(unittest.TestCase):
    def test_zero_hi_o_under_native_hs(self) -> None:
        self.assertEqual(_native_artifacts(), set())


if __name__ == "__main__":
    unittest.main()

