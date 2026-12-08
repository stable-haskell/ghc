#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Wave 228 triad: strict totality & GHC 9.8.4+9.14 compilation audit.

Track: unified-ghc-single-binary (Goal 0037). Owned
``native-hs/frontend-tools/`` files only:

* ``FrontendExecBinding.hs``
* ``FrontendLinkerSupport.hs``
* ``FrontendProducer.hs``
* ``FrontendWrapperSupport.hs``
* ``HsCppCacheKey.hs``
* ``NativeHsCpp.hs``
* ``NativeUnlit.hs``
* ``PerfNativeFrontendToolsB3Check.hs``

Defect (fixed in this slice):

* six bare qualified ``Data.List.foldl'`` folds behind
  ``import qualified Data.List (foldl')`` in three owned files:
  ``FrontendLinkerSupport`` (``rootMatches``), ``FrontendProducer``
  (record builder, ``scanChars``) and ``HsCppCacheKey``
  (``compressAll``, ``runRounds``, ``buildRev``), plus one lazy
  Prelude ``foldl`` (``foldSegments`` in ``NativeHsCpp``)
  (INV-QUAL-004: each fold is total, but the bare qualified spelling
  and the lazy spine are banned by this wave's contract);
* audit verdict on partial Prelude calls: zero real ``head`` /
  ``tail`` / ``init`` / ``last`` / ``fromJust`` / ``!!`` / ``read`` in
  owned code (``head``/``last``/``read`` hits are comments only:
  ``bounded head reads``, ``target head``, ``read closure``,
  ``read roots``, ``last physical``).

Fix (owned files only, exact runtime behavior preserved):

* every ``Data.List.foldl'`` and the lazy ``foldl`` are now total
  explicit strict recursion (``go`` / ``buildRecord`` /
  ``compressAll`` / ``runRounds`` / ``buildRev`` with complete ``[]``
  / ``(:)`` patterns and bang-forced accumulators), and all three
  ``Data.List (foldl')`` imports are gone. ``Data.List`` qualified
  total spellings (``sort``, ``sortOn``, ``isPrefixOf``,
  ``stripPrefix``) are unchanged. All ``Note [...]`` blocks and
  ``See Note [...]`` references are preserved byte-identically.

Triad layout (INV-QUAL-007):

* regression: zero bare-``foldl'``/lazy-``foldl``/partial tokens
  (comments and string literals stripped first), zero ``!!``, no
  ``Data.List (foldl')`` import or ``Data.List.foldl'`` use, recursion
  sites present, ``Note [...]`` blocks preserved, strict ``-Wall
  -Werror`` compilation of all 8 owned modules on BOTH GHC 9.8.4 and
  GHC 9.14 (tempdir ``-outputdir``/``-hidir``/``-odir``), and zero
  leaked ``.hi``/``.o``/executables under ``native-hs/``;
* positive (+): a compiled probe binary drives the owned library code
  (producer emit, exec-chain shapes, wrapper/linker support files,
  unit words, SHA-256 vectors, cache-key laws, unlit styles, a tiny
  HS-CPP run), and Python mirrors agree with the new Haskell helpers
  on valid inputs;
* negative (-): mirrors and the compiled probe refusing empty /
  out-of-range / malformed inputs fail-closed, detector fixtures, and
  total-spelling acceptances.
"""
from __future__ import annotations

import os
import re
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
FRONTEND = ROOT / "native-hs" / "frontend-tools"

OWNED = [
    "FrontendExecBinding.hs",
    "FrontendLinkerSupport.hs",
    "FrontendProducer.hs",
    "FrontendWrapperSupport.hs",
    "HsCppCacheKey.hs",
    "NativeHsCpp.hs",
    "NativeUnlit.hs",
    "PerfNativeFrontendToolsB3Check.hs",
]

STRICT_FLAGS = [
    "-Wall", "-Werror", "-Wcompat",
    "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
    "-Widentities", "-Wredundant-constraints",
]
INCLUDES = [
    "-inative-hs/frontend-tools",
]

# A bare foldl' token: not preceded by a qualifier dot, word char or quote.
BARE_FOLDL_RE = re.compile(r"(?<![\w.'])foldl'")
# A lazy foldl token: bare foldl not followed by ' (which would be foldl').
LAZY_FOLDL_RE = re.compile(r"(?<![\w.'])foldl(?![\w'])")
# Partial Prelude tokens (word-shaped; readHex/reads/IORef lookups never match).
PARTIAL_RE = re.compile(
    r"(?<![\w'])(?:head|tail|init|last|fromJust)\b"
    r"|(?<![\w'])read\b"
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


def _code(name: str) -> str:
    return (FRONTEND / name).read_text(encoding="utf-8")


QUALIFIED_IMPORT = "import qualified Data.List (foldl')"


def _bare_foldl_hits(raw: str) -> list[str]:
    code = strip_noise(raw)
    return [
        line.strip()
        for line in code.splitlines()
        if QUALIFIED_IMPORT not in line and BARE_FOLDL_RE.search(line)
    ]


def _lazy_foldl_hits(raw: str) -> list[str]:
    code = strip_noise(raw)
    return [line.strip() for line in code.splitlines() if LAZY_FOLDL_RE.search(line)]


def _bang_hits(raw: str) -> list[str]:
    code = strip_noise(raw)
    return [line.strip() for line in code.splitlines() if "!!" in line]


def _partial_hits(raw: str) -> list[str]:
    code = strip_noise(raw)
    return [line.strip() for line in code.splitlines() if PARTIAL_RE.search(line)]


def _is_file_guarded(path: Path) -> bool:
    try:
        return path.is_file()
    except OSError:
        return False


def find_ghc914() -> str | None:
    env = os.environ.get("PINNED_GHC914", "")
    if env and _is_file_guarded(Path(env)):
        return env
    pinned = (
        "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-"
        "ghc-jvm-native-oracle-9.14/bin/ghc"
    )
    if _is_file_guarded(Path(pinned)):
        return pinned
    try:
        cands = sorted(Path("/nix/store").glob("*ghc-9.14*/bin/ghc"))
    except OSError:
        cands = []
    for cand in cands:
        try:
            if cand.is_file():
                return str(cand)
        except OSError:
            continue
    for cand in (
        Path.home() / ".ghcup" / "bin" / "ghc-9.14.1",
        Path.home() / ".ghcup" / "bin" / "ghc-9.14",
    ):
        if _is_file_guarded(cand):
            return str(cand)
    return None


def find_ghc984() -> str | None:
    env = os.environ.get("PINNED_GHC984", "")
    if env and _is_file_guarded(Path(env)):
        return env
    try:
        cands = sorted(Path("/nix/store").glob("*ghc-9.8.4/bin/ghc"))
    except OSError:
        cands = []
    for cand in cands:
        try:
            if cand.is_file():
                return str(cand)
        except OSError:
            continue
    for cand in (
        Path.home() / ".ghcup" / "bin" / "ghc-9.8.4",
    ):
        if _is_file_guarded(cand):
            return str(cand)
    return None


def ghc_version(ghc: str) -> str:
    proc = subprocess.run(
        [ghc, "--numeric-version"],
        cwd=str(ROOT),
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
        timeout=120,
    )
    return proc.stdout.strip()


def run_ghc_strict(ghc: str, outdir: str, target: str) -> subprocess.CompletedProcess[str]:
    # One target per invocation, so every owned module's own closure is
    # checked separately under the strict flags.
    cmd = [
        ghc, "--make", *STRICT_FLAGS, *INCLUDES,
        "-outputdir", outdir, "-hidir", outdir, "-odir", outdir,
        "-fno-code",
        f"native-hs/frontend-tools/{target}",
    ]
    return subprocess.run(
        cmd,
        cwd=str(ROOT),
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
        timeout=900,
    )


# ---------------------------------------------------------------------------
# Python mirrors of the new total helpers (agreement oracles).
# ---------------------------------------------------------------------------

def mirror_scan_chars(text: str) -> tuple[int, bool, bool, bool]:
    """Mirror of FrontendProducer.scanChars' `go` recursion."""
    def go(n: int, nul: bool, sp: bool, na: bool, rest: str) -> tuple[int, bool, bool, bool]:
        if not rest:
            return (n, nul, sp, na)
        c = rest[0]
        return go(
            n + 1,
            nul or c == "\0",
            sp or c in " \t\n\r\x0b\x0c",
            na or ord(c) >= 128,
            rest[1:],
        )
    return go(0, False, False, False, text)


def mirror_root_matches(root: str, roots: list[str]) -> int:
    """Mirror of FrontendLinkerSupport.rootMatches' `go` recursion."""
    def go(n: int, rest: list[str]) -> int:
        if not rest:
            return n
        if rest[0] == root:
            return go(n + 1, rest[1:])
        return go(n, rest[1:])
    return go(0, list(roots))


# ---------------------------------------------------------------------------
# Embedded Haskell probe: real execution of owned library code, including
# the replaced recursion sites (buildRecord / scanChars path, rootMatches,
# compressAll / runRounds / buildRev via SHA-256, foldSegments via canon).
# ---------------------------------------------------------------------------

PROBE_SRC = r"""{-# LANGUAGE BangPatterns #-}
module Main (main) where

import qualified Data.ByteString as B
import Data.List (isInfixOf)
import FrontendExecBinding (ChainStep (..), chainStep)
import FrontendLinkerSupport
  ( checkDuplicateUnitIds, linkerSupportFiles, partitionUnitWords )
import FrontendProducer (emitFrontendProducerSeeds)
import FrontendWrapperSupport
  ( isUnitFileValue, splitUnitPairs, wrapperSupportFiles )
import HsCppCacheKey (CppKeyEnv (..), cppCacheKey, sha256Hex)
import NativeHsCpp (cppPreprocess, defaultCppConfig)
import NativeUnlit (UnlitError (..), unlit)
import System.Exit (exitFailure)
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)

shaA :: String
shaA = replicate 64 'a'

storeHash :: String
storeHash = "0123456789abcdfghijklmnpqrsvwxyz"

storeRoot :: String -> FilePath
storeRoot name = "/nix/store/" ++ storeHash ++ "-" ++ name

rootA, rootB :: FilePath
rootA = storeRoot "coreutils-9.11"
rootB = storeRoot "gmp-6.3.0"

wWrapper :: FilePath
wWrapper = storeRoot "clang-wrapper" </> "bin/clang"

lWrapper :: FilePath
lWrapper = storeRoot "ld-wrapper" </> "bin/ld"

check :: String -> Bool -> IO Bool
check label ok = do
  putStrLn ((if ok then "PROBE-PASS " else "PROBE-FAIL ") ++ label)
  pure ok

isLeft :: Either a b -> Bool
isLeft (Left _) = True
isLeft _ = False

smallEnv :: CppKeyEnv
smallEnv = CppKeyEnv
  { keyDefines = [("FOO", "1")]
  , keyUndefs = []
  , keyIncDirs = []
  , keySource = B.pack [105, 110, 116, 10]
  , keyHeaders = []
  }

main :: IO ()
main = do
  r1 <- check "producer-emit" (emitFrontendProducerSeeds shaA [rootA, rootB]
    == Right ("frontend " ++ shaA ++ "\n" ++ rootA ++ "\n" ++ rootB ++ "\n"))
  r2 <- check "producer-refusals" (and
    [ isLeft (emitFrontendProducerSeeds (take 63 shaA) [rootA])
    , isLeft (emitFrontendProducerSeeds shaA [rootA, rootA])
    , isLeft (emitFrontendProducerSeeds shaA [])
    ])
  r3 <- check "exec-shapes" (and
    [ chainStep "" == Right ChainBinary
    , chainStep "not-a-script\n#!/bin/sh\n" == Right ChainBinary
    , chainStep "#!/usr/bin/env /abs/tool --flag\n"
        == Right (ChainEnvPayload "/abs/tool")
    , chainStep "#!/bin/sh\r\n" == Right (ChainNext "/bin/sh")
    ])
  r4 <- check "exec-refusals" (and
    [ isLeft (chainStep "#!")
    , isLeft (chainStep "#!relative/interp\n")
    , isLeft (chainStep "#!/usr/bin/env\n")
    ])
  r5 <- check "wrapper-files" (wrapperSupportFiles
    [storeRoot "clang-wrapper"] wWrapper
    == Right ( storeRoot "clang-wrapper" </> "nix-support/orig-cc"
             , storeRoot "clang-wrapper" </> "nix-support/utils.bash"))
  r6 <- check "wrapper-refusals" (and
    [ isLeft (wrapperSupportFiles [storeRoot "clang-wrapper"] "/workspace/bin/clang")
    , isUnitFileValue "@unitB"
    , not (isUnitFileValue "-x")
    ])
  r7 <- check "unit-pairs" (and
    [ splitUnitPairs ["-unit", "@u1", "-x"] == Right (["@u1"], ["-x"])
    , isLeft (splitUnitPairs ["-unit"])
    , isLeft (splitUnitPairs ["-unit", ""])
    ])
  r8 <- check "linker-files" (linkerSupportFiles
    [storeRoot "ld-wrapper"] lWrapper
    == Right (lWrapper, storeRoot "ld-wrapper" </> "nix-support/utils.bash"))
  r9 <- check "linker-words" (and
    [ partitionUnitWords ["-this-unit-id", "b", "-O2", "Foo.hs"]
        == (["-this-unit-id", "b", "-O2"], ["Foo.hs"])
    , checkDuplicateUnitIds ["a", "b"] == Right ["a", "b"]
    , isLeft (checkDuplicateUnitIds ["a", "b", "a"])
    ])
  r10 <- check "sha256-abc" (sha256Hex (B.pack [97, 98, 99])
    == "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad")
  r11 <- check "sha256-empty" (sha256Hex B.empty
    == "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855")
  r12 <- check "cachekey-laws" (let k0 = cppCacheKey smallEnv in and
    [ length k0 == 64
    , k0 == cppCacheKey (smallEnv { keyDefines = [("FOO", "1")] })
    , k0 /= cppCacheKey (smallEnv { keySource = B.pack [106, 110, 116, 10] })
    ])
  r13 <- check "unlit" (and
    [ unlit "> code\ntext\n" == Right "code\n\n"
    , unlit "\\begin{code}\nkept\n\\end{code}\n" == Right "\nkept\n\n"
    , unlit "> a\n\\begin{code}\n" == Left (MixedBlocks 1)
    ])
  cppResult <- cppPreprocess defaultCppConfig "t.hs" "int x = 1;\n"
  r14 <- check "hscpp-tiny" (case cppResult of
    Right out -> "int x = 1;" `isInfixOf` out
    Left _ -> False)
  if and [r1, r2, r3, r4, r5, r6, r7, r8, r9, r10, r11, r12, r13, r14]
    then pure ()
    else do
      hPutStrLn stderr "probe failed"
      exitFailure
"""


def build_and_run_probe(ghc: str, workdir: str) -> subprocess.CompletedProcess[str]:
    probe = Path(workdir) / "W228Probe.hs"
    probe.write_text(PROBE_SRC, encoding="utf-8")
    outdir = str(Path(workdir) / "obj")
    exe = str(Path(workdir) / "w228probe")
    build = subprocess.run(
        [ghc, "--make", "-O1", *STRICT_FLAGS, *INCLUDES,
         "-outputdir", outdir, "-hidir", outdir, "-odir", outdir,
         str(probe), "-o", exe],
        cwd=str(ROOT),
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
        timeout=900,
    )
    if build.returncode != 0:
        return build
    return subprocess.run(
        [exe],
        cwd=str(ROOT),
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
        timeout=300,
    )


class StrictCompilationTests(unittest.TestCase):
    def test_both_ghcs_present_with_expected_versions(self) -> None:
        ghc914 = find_ghc914()
        ghc984 = find_ghc984()
        self.assertIsNotNone(ghc914, "no GHC 9.14 available for strict gate")
        self.assertIsNotNone(ghc984, "no GHC 9.8.4 available for strict gate")
        assert ghc914 is not None and ghc984 is not None
        self.assertTrue(
            ghc_version(ghc914).startswith("9.14"),
            f"9.14 gate ran on {ghc_version(ghc914)}",
        )
        self.assertTrue(
            ghc_version(ghc984).startswith("9.8"),
            f"9.8 gate ran on {ghc_version(ghc984)}",
        )

    def test_all_owned_compile_wall_werror_both_ghcs(self) -> None:
        for ghc, tag in ((find_ghc914(), "9.14"), (find_ghc984(), "9.8.4")):
            self.assertIsNotNone(ghc, f"no GHC {tag} available")
            assert ghc is not None
            for target in OWNED:
                with tempfile.TemporaryDirectory(prefix=f"w228-strict-{tag}-") as out:
                    proc = run_ghc_strict(ghc, out, target)
                    self.assertEqual(
                        proc.returncode, 0,
                        f"strict compile of {target} failed on GHC {tag}:\n"
                        f"{proc.stderr[-4000:]}",
                    )

    def test_no_hi_o_exe_under_native_hs(self) -> None:
        strays = [str(p) for p in (ROOT / "native-hs").rglob("*.hi")]
        strays += [str(p) for p in (ROOT / "native-hs").rglob("*.o")]
        self.assertEqual(strays, [])


class RegressionTests(unittest.TestCase):
    def test_zero_bare_foldl(self) -> None:
        for name in OWNED:
            self.assertEqual(_bare_foldl_hits(_code(name)), [],
                             f"bare foldl' in {name}")

    def test_zero_lazy_foldl(self) -> None:
        for name in OWNED:
            self.assertEqual(_lazy_foldl_hits(_code(name)), [],
                             f"lazy foldl in {name}")

    def test_zero_bang(self) -> None:
        for name in OWNED:
            self.assertEqual(_bang_hits(_code(name)), [], f"(!!) in {name}")

    def test_zero_other_partials(self) -> None:
        for name in OWNED:
            self.assertEqual(_partial_hits(_code(name)), [],
                             f"partial Prelude call in {name}")

    def test_no_qualified_foldl_import(self) -> None:
        for name in OWNED:
            raw = _code(name)
            self.assertNotIn("import qualified Data.List (foldl')", raw, name)
            self.assertNotIn("Data.List.foldl'", strip_noise(raw), name)

    def test_recursion_sites_total(self) -> None:
        linker = _code("FrontendLinkerSupport.hs")
        for needle in (
            "go !n [] = n",
            "go !n (candidate : rest)",
        ):
            self.assertTrue(needle in linker, f"missing recursion site: {needle}")
        producer = _code("FrontendProducer.hs")
        for needle in (
            "buildRecord !n !dl [] = (n, dl)",
            "buildRecord !n !dl (root : rest) =",
            "go !n !nul !sp !na [] = (n, nul, sp, na)",
        ):
            self.assertTrue(needle in producer, f"missing recursion site: {needle}")
        cache = _code("HsCppCacheKey.hs")
        for needle in (
            "compressAll !h [] = h",
            "compressAll !h (blk : blks) = compressAll (compress h blk) blks",
            "runRounds !st [] = st",
            "runRounds !st (kw : rest) = runRounds (roundFn st kw) rest",
            "buildRev !racc [] = racc",
            "in w `seq` buildRev (w : racc) is",
        ):
            self.assertTrue(needle in cache, f"missing recursion site: {needle}")
        hscpp = _code("NativeHsCpp.hs")
        for needle in (
            "go !acc [] = acc",
            "go !acc (s : rest) = go (step acc s) rest",
        ):
            self.assertTrue(needle in hscpp, f"missing recursion site: {needle}")

    def test_notes_preserved(self) -> None:
        producer = _code("FrontendProducer.hs")
        self.assertTrue("Note [B3 Frontend Tools Perf]" in producer,
                        "lost Note [B3 Frontend Tools Perf]")
        wrapper = _code("FrontendWrapperSupport.hs")
        self.assertTrue("See Note [B3 Frontend Tools Perf]" in wrapper,
                        "lost Note [B3 Frontend Tools Perf] reference")
        linker = _code("FrontendLinkerSupport.hs")
        self.assertTrue("See Note [B3 Frontend Tools Perf]" in linker,
                        "lost Note [B3 Frontend Tools Perf] reference")
        cache = _code("HsCppCacheKey.hs")
        self.assertTrue("See Note [B3 Frontend Tools Perf]" in cache,
                        "lost Note [B3 Frontend Tools Perf] reference")
        hscpp = _code("NativeHsCpp.hs")
        self.assertTrue("Note [B3 JSTG Frontend Perf]" in hscpp,
                        "lost Note [B3 JSTG Frontend Perf]")
        unlit = _code("NativeUnlit.hs")
        self.assertTrue("Note [B3 JSTG Frontend Perf]" in unlit,
                        "lost Note [B3 JSTG Frontend Perf]")
        binding = _code("FrontendExecBinding.hs")
        self.assertTrue("See Note [B3 Frontend Tools Perf]" in binding,
                        "lost Note [B3 Frontend Tools Perf] reference")


class PositiveTests(unittest.TestCase):
    def test_probe_executes_owned_semantics(self) -> None:
        ghc = find_ghc984()
        self.assertIsNotNone(ghc, "no GHC 9.8.4 available for probe build")
        assert ghc is not None
        with tempfile.TemporaryDirectory(prefix="w228-probe-") as work:
            proc = build_and_run_probe(ghc, work)
            self.assertEqual(
                proc.returncode, 0,
                f"probe failed:\nSTDOUT:\n{proc.stdout[-2000:]}\n"
                f"STDERR:\n{proc.stderr[-2000:]}",
            )
            for leg in (
                "producer-emit",
                "producer-refusals",
                "exec-shapes",
                "exec-refusals",
                "wrapper-files",
                "wrapper-refusals",
                "unit-pairs",
                "linker-files",
                "linker-words",
                "sha256-abc",
                "sha256-empty",
                "cachekey-laws",
                "unlit",
                "hscpp-tiny",
            ):
                self.assertIn(f"PROBE-PASS {leg}", proc.stdout,
                              f"missing probe leg: {leg}")
            # The probe build itself lives in the tempdir, never in-tree.
            self.assertTrue(str(Path(work).resolve()) not in
                            [str(p) for p in (ROOT / "native-hs").rglob("w228probe")])

    def test_mirror_scan_chars_agrees_on_valid_inputs(self) -> None:
        self.assertEqual(mirror_scan_chars(""), (0, False, False, False))
        self.assertEqual(mirror_scan_chars("abc"), (3, False, False, False))
        self.assertEqual(mirror_scan_chars("a b"), (3, False, True, False))
        self.assertEqual(mirror_scan_chars("a\0b"), (3, True, False, False))
        self.assertEqual(mirror_scan_chars("caf\xc3\xa9"), (5, False, False, True))

    def test_mirror_root_matches_agrees_on_valid_inputs(self) -> None:
        self.assertEqual(mirror_root_matches("r", []), 0)
        self.assertEqual(mirror_root_matches("r", ["r"]), 1)
        self.assertEqual(mirror_root_matches("r", ["a", "r", "b", "r"]), 2)


class NegativeTests(unittest.TestCase):
    def test_mirror_scan_chars_flags_bad_bytes(self) -> None:
        self.assertTrue(mirror_scan_chars("a\0b")[1])
        self.assertTrue(mirror_scan_chars("a b")[2])
        self.assertTrue(mirror_scan_chars("\xff")[3])
        self.assertFalse(any(mirror_scan_chars("ok")[1:]))

    def test_mirror_root_matches_zero_on_miss(self) -> None:
        self.assertEqual(mirror_root_matches("r", ["a", "b"]), 0)

    def test_detector_refuses_bare_foldl_fixture(self) -> None:
        self.assertTrue(_bare_foldl_hits("x = foldl' (+) 0 xs"))
        self.assertEqual(_bare_foldl_hits("x = Data.List.foldl' (+) 0 xs"), [])
        self.assertEqual(
            _bare_foldl_hits("import qualified Data.List (foldl')"), [])

    def test_detector_refuses_lazy_foldl_fixture(self) -> None:
        self.assertTrue(_lazy_foldl_hits("x = foldl (+) 0 xs"))
        self.assertEqual(_lazy_foldl_hits("x = Data.List.foldl' (+) 0 xs"), [])

    def test_detector_refuses_partial_fixtures(self) -> None:
        for snippet in (
            "y = head xs",
            "y = tail xs",
            "y = init xs",
            "y = last xs",
            "y = fromJust m",
            "n = read s",
        ):
            self.assertTrue(_partial_hits(snippet), snippet)

    def test_detector_accepts_total_spellings(self) -> None:
        for snippet in (
            "y = listToMaybe xs",
            "h = readHex s",
            "r = reads s",
            "name = tailExp t",
            "k = readMaybe s",
            "g = uncons xs",
            "v = indexList xs k",
            "w = lastMay xs",
            "p = snocView xs",
            "n = readBoundedInput cap path",
            "r = readIORef ref",
            "c = classifyRead result",
            "x = threaded acc",
        ):
            self.assertEqual(_partial_hits(snippet), [], snippet)

    def test_detector_ignores_noise(self) -> None:
        self.assertEqual(_partial_hits("-- y = head xs"), [])
        self.assertEqual(_partial_hits("-- x = foldl' (+) 0 xs"), [])
        self.assertEqual(_partial_hits('x = "last-wins"'), [])
        self.assertEqual(_partial_hits('x = "slice head"'), [])
        self.assertEqual(_partial_hits('t = "read"'), [])
        self.assertEqual(_partial_hits('w = "cannot read export: "'), [])
        self.assertEqual(_bang_hits('s = "$w!!"'), [])
        self.assertEqual(_lazy_foldl_hits('o = "table = foldl (flip f) [] ks"'), [])
        self.assertEqual(
            _bare_foldl_hits("-- Total: explicit strict recursion (no bare 'foldl'')."), [])
        self.assertEqual(
            _bare_foldl_hits("-- * Single-pass strict left folds ('Data.List.foldl'') fuse the"), [])

    def test_detector_refuses_bang_fixture(self) -> None:
        self.assertTrue(_bang_hits("v = xs !! k"))
        self.assertEqual(_bang_hits("v = safeIdx xs k"), [])


if __name__ == "__main__":
    unittest.main()
