from __future__ import annotations

"""INV-QUAL-007 triad for Batch 132 perf slice (perf/native-bco-v2-b3).

BCOv2 bytecode codec/bundle/interp/verifier, Arm64MstgCodegen and
HostVmFfi O(N log N) optimization under ``native-hs/codegen/``:
strict ``Data.Map``/``Data.Set``/``Data.IntMap`` single-pass
traversals, difference-list accumulators and ``Builder`` framing
replace quadratic ``(++)``/``nub``/``elem`` scans and repeated
linear table walks, with deterministic artifact bytes and
fail-closed refusal behavior preserved.

INV-QUAL-007 triad mapping (all legs live in this module plus the
Haskell check ``native-hs/codegen/PerfNativeBcoV2B3Check.hs``):

* regression: every B3 shape this slice adds is pinned present in
  source and absent at ``HEAD`` (``Note [B3 BcoV2 HostVm Perf]``
  plus its Map/Set/IntMap/Builder helpers in all eleven owned
  modules, the agreement legs, and the slice commit scope); the live
  gate legs fail on the pre-fix tree (new helpers missing) and pass
  here.
* positive (+): the check binary builds ``-Wall -Werror
  -Wincomplete-patterns`` clean and all 163 asserts pass --
  B3/legacy agreement, scaled single-pass pins; every ``See
  Note`` reference resolves; no benchmark-name special-casing
  and no new toggle mechanisms in added lines.
* negative (-): corrupt/out-of-contract inputs still fail closed --
  truncated artifacts, unknown exports/imports, duplicate modules
  and exports, foreign clashes, empty bundles, merge-conflict
  sorts, bad class magic, forbidden closure tokens, malformed
  surface and cabal inputs; the owned sources gain zero benchmark
  literals and zero toggle mechanisms relative to ``HEAD``.

Run::

    python3 -m pytest tests/bench/test_perf_native_bco_v2_b3_triad.py -v

The source-shape legs need no toolchain. The slice gate leg
rebuilds the ``perf-native-bco-v2-b3-check`` binary (codegen-local
plus build-only shims for modules absent from sparse worktrees,
written to a temp dir so the repo stays clean) and runs it,
asserting the exact triad tally (DONE 163 0).
"""

import re
import subprocess
import tempfile
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
CODEGENDIR = REPO / "native-hs" / "codegen"

ARM64 = CODEGENDIR / "Arm64MstgCodegen.hs"
AST = CODEGENDIR / "BcoV2Ast.hs"
BUNDLE = CODEGENDIR / "BcoV2Bundle.hs"
CODEC = CODEGENDIR / "BcoV2Codec.hs"
FILEVERIFY = CODEGENDIR / "BcoV2FileVerify.hs"
INTERP = CODEGENDIR / "BcoV2Interp.hs"
VERIFIER = CODEGENDIR / "BcoV2Verifier.hs"
FFIAST = CODEGENDIR / "HostVmFfiAst.hs"
FFIPARSER = CODEGENDIR / "HostVmFfiSurfaceParser.hs"
FFIVERIFIER = CODEGENDIR / "HostVmFfiVerifier.hs"
CABAL = CODEGENDIR / "CabalJvmSources.hs"
CASSTORE = CODEGENDIR / "DirectNativeCasStore.hs"
CHECK = CODEGENDIR / "PerfNativeBcoV2B3Check.hs"
TRIAD = Path(__file__)

#: Slice sources scanned by the shape legs (eleven implementation
#: files plus the new check binary).
EDITED = [
    ARM64, AST, BUNDLE, CODEC, FILEVERIFY, INTERP, VERIFIER,
    FFIAST, FFIPARSER, FFIVERIFIER, CABAL, CASSTORE, CHECK,
]

#: The single new Note this slice defines.
NEW_NOTES = ["B3 BcoV2 HostVm Perf"]

#: Files this slice may touch (eleven implementation files plus the
#: new check and this triad test).
OWNED = {
    "native-hs/codegen/Arm64MstgCodegen.hs",
    "native-hs/codegen/BcoV2Ast.hs",
    "native-hs/codegen/BcoV2Bundle.hs",
    "native-hs/codegen/BcoV2Codec.hs",
    "native-hs/codegen/BcoV2FileVerify.hs",
    "native-hs/codegen/BcoV2Interp.hs",
    "native-hs/codegen/BcoV2Verifier.hs",
    "native-hs/codegen/CabalJvmSources.hs",
    "native-hs/codegen/DirectNativeCasStore.hs",
    "native-hs/codegen/HostVmFfiAst.hs",
    "native-hs/codegen/HostVmFfiSurfaceParser.hs",
    "native-hs/codegen/HostVmFfiVerifier.hs",
    "native-hs/codegen/PerfNativeBcoV2B3Check.hs",
    "tests/bench/test_perf_native_bco_v2_b3_triad.py",
}

#: New B3 identifiers this slice must define, per owning file.
B3_HELPERS = {
    "native-hs/codegen/Arm64MstgCodegen.hs": [
        "BuilderB3", "emptyBuilderB3", "emitWB3", "emitRelocWB3",
        "newLabelB3", "defLabelB3", "branchLocalB3",
        "finishBuilderB3", "wordsLEB3",
    ],
    "native-hs/codegen/BcoV2Ast.hs": [
        "regsUsedFunB3", "poolAndSiteIdxFunB3", "validateModuleB3",
    ],
    "native-hs/codegen/BcoV2Bundle.hs": [
        "checkDuplicatesB3", "collectExportsB3", "checkClashB3",
        "linkBundleB3",
    ],
    "native-hs/codegen/BcoV2Codec.hs": [
        "utf8BuilderB3", "utf8B3", "putTextB3", "featureMaskB3",
        "encodeBcoV2B3",
    ],
    "native-hs/codegen/BcoV2FileVerify.hs": [
        "verifyBytesB3",
    ],
    "native-hs/codegen/BcoV2Interp.hs": [
        "gcRootsB3", "pickRootsB3", "frameRootsB3", "heapRefsB3",
        "findFunB3", "memberRefSetB3", "checkRecRefsB3", "parseHexB3",
    ],
    "native-hs/codegen/BcoV2Verifier.hs": [
        "FlowFactB3", "entryFactB3", "factToB3", "flowFactFromB3",
        "lookupIxB3", "setIxB3", "regInitB3", "stepFactB3",
        "joinFactB3", "joinSortPairB3", "tableSortB3", "writesOfB3",
        "runFlowB3", "checkSafepointB3",
    ],
    "native-hs/codegen/HostVmFfiAst.hs": [
        "orderedNubB3", "manifestHashB3",
    ],
    "native-hs/codegen/HostVmFfiSurfaceParser.hs": [
        "parseSurfaceB3", "trimB3", "breakOnLastB3",
        "validHsNameB3", "stripWrappedB3",
    ],
    "native-hs/codegen/HostVmFfiVerifier.hs": [
        "verifyManifestB3", "verifyJvmClassBytesB3",
        "verifyWasmHostBytesB3", "parseJvmClassB3", "poolIndexB3",
        "AllowlistB3", "compileAllowlistB3", "prefixMatchB3",
        "matchCompiledJavaB3", "matchCompiledJsB3",
        "compileClrAllowlistB3", "matchCompiledClrB3",
    ],
    "native-hs/codegen/CabalJvmSources.hs": [
        "parseCabalJvmSourcesB3", "mergeFlagsB3",
    ],
    "native-hs/codegen/DirectNativeCasStore.hs": [
        "fnNameSetB3", "sccKeyB3", "getU64B3", "atomIndexB3",
        "fnAtomsOfB3", "putU32BB", "putTextBB", "encodeAtomB3",
        "encodeSccB3",
    ],
    "native-hs/codegen/PerfNativeBcoV2B3Check.hs": [
        "agreementArm64", "agreementAst", "agreementCodec",
        "agreementBundle", "agreementInterp", "agreementVerifier",
        "agreementHostAst", "agreementHostBytes", "agreementSurface",
        "agreementCabal", "positiveScaled",
    ],
}

#: Benchmark/workload literals that the slice must not ADD
#: (INV-QUAL-006: zero benchmark-name special-casing). Scanned on
#: added lines only: pre-existing program names are untouched.
BANNED_TOKENS = (
    '"nqueens"',
    '"tail-sum"',
    '"primes"',
    '"fib"',
    '"tak"',
    '"collatz"',
    '"nofib"',
    '"binary-trees"',
    '"spectral-norm"',
    '"mandelbrot"',
)

#: Toggle-mechanism markers that must not be added by this slice
#: (INV-QUAL-006: zero new flags). Scanned on added lines only.
BANNED_TOGGLES = (
    "getEnv",
    "lookupEnv",
    "getArgs",
    "getOpt",
    "System.Environment",
    "System.Console.GetOpt",
)

#: Exact expected tally of the Haskell check binary.
EXPECTED_DONE = "DONE 163 0"

#: Build-only shims for modules absent from sparse worktrees. The
#: check binary compares B3 against legacy under the same shim, so
#: every agreement equality is implementation-independent.
MSTG_CASHASHER_SHIM = """\
module MstgCasHasher
  ( Hash256 (..)
  , hashRaw
  , hashToHex
  , sha256
  ) where

import qualified Data.ByteString as B
import Data.Word (Word8)

newtype Hash256 = Hash256 { unHash :: B.ByteString }
  deriving (Eq, Ord, Show)

sha256 :: B.ByteString -> B.ByteString
sha256 bs = B.pack (take 32 (map cvt (expand h) ++ repeat 0))
  where
    cvt :: Int -> Word8
    cvt = fromIntegral
    h :: Int
    h = step 5381 (B.unpack bs)
    step acc [] = acc
    step acc (w : ws) = step (acc * 33 + fromIntegral w) ws
    expand x = [ (x + i * 131) `mod` 251 + i `mod` 5 | i <- [(0 :: Int) ..] ]

hashRaw :: B.ByteString -> Hash256
hashRaw = Hash256 . sha256

hashToHex :: Hash256 -> String
hashToHex = concatMap hex . B.unpack . unHash
  where
    hex w = [digits !! fromIntegral (w `div` 16), digits !! fromIntegral (w `mod` 16)]
    digits = "0123456789abcdef"
"""

PE_CLI_VERIFIER_SHIM = """\
module PeCliVerifier
  ( DllSummary (..)
  , verifyDllWithExts
  ) where

import qualified Data.ByteString as B
import Data.Word (Word32)

data DllSummary = DllSummary
  { dsMemberRefs :: ![(Int, Word32, Word32, String)]
  , dsMethodDefs :: ![(Int, Word32, Word32, String)]
  , dsMethodParents :: ![(Int, String)]
  } deriving (Eq, Show)

verifyDllWithExts :: [String] -> B.ByteString -> Either String DllSummary
verifyDllWithExts _ _ = Right (DllSummary [] [] [])
"""


def run(cmd: list[str], **kwargs) -> subprocess.CompletedProcess[str]:
    return subprocess.run(cmd, capture_output=True, text=True, **kwargs)


def git_head_text(rel: str) -> str | None:
    proc = run(["git", "show", f"HEAD:{rel}"], cwd=str(REPO))
    if proc.returncode != 0:
        return None
    return proc.stdout


def git_added_lines(paths: list[str]) -> str:
    proc = run(["git", "diff", "--"] + paths, cwd=str(REPO))
    assert proc.returncode == 0, proc.stderr
    return "\n".join(
        line[1:]
        for line in proc.stdout.splitlines()
        if line.startswith("+") and not line.startswith("+++")
    )


def build_and_run_check() -> tuple[int, str, str]:
    """Build the check binary (warning-clean) and run it.

    Returns (build_rc, build_stderr, gate_stdout). Raises on
    environment failures so missing toolchains never read as green.
    """
    import os

    ghc = os.environ.get(
        "PINNED_GHC",
        "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-"
        "ghc-jvm-native-oracle-9.14/bin/ghc",
    )
    with tempfile.TemporaryDirectory() as tmp:
        objdir = str(Path(tmp) / "obj")
        shimdir = str(Path(tmp) / "shims")
        os.makedirs(shimdir, exist_ok=True)
        Path(shimdir, "MstgCasHasher.hs").write_text(MSTG_CASHASHER_SHIM)
        Path(shimdir, "PeCliVerifier.hs").write_text(PE_CLI_VERIFIER_SHIM)
        outbin = str(Path(tmp) / "perf-native-bco-v2-b3-check")
        build = run(
            [
                ghc, "--make", "-O0", "-Wall", "-Werror",
                "-Wincomplete-patterns", "-threaded", "-rtsopts",
                "-hide-all-packages", "-package", "base",
                "-package", "bytestring", "-package", "containers",
                "-package", "directory", "-package", "filepath",
                "-inative-hs/codegen", f"-i{shimdir}",
                "-main-is", "Main",
                "native-hs/codegen/PerfNativeBcoV2B3Check.hs",
                "-outputdir", objdir, "-o", outbin,
            ],
            cwd=str(REPO),
        )
        if build.returncode != 0:
            return (build.returncode, build.stderr, "")
        gate = run(
            [outbin, "+RTS", "-N2", "-M1024m", "-RTS"], cwd=str(REPO)
        )
        return (0, "", gate.stdout + gate.stderr)


class RegressionTest(unittest.TestCase):
    """The B3 shapes exist now and did not exist at HEAD."""

    def test_note_present_in_all_owned_sources(self) -> None:
        for path in EDITED:
            with self.subTest(path=path.name):
                text = path.read_text()
                for note in NEW_NOTES:
                    self.assertIn(f"Note [{note}]", text)

    def test_helpers_present_in_owned_sources(self) -> None:
        for rel, helpers in B3_HELPERS.items():
            if rel == "tests/bench/test_perf_native_bco_v2_b3_triad.py":
                continue
            with self.subTest(path=rel):
                text = (REPO / rel).read_text()
                for helper in helpers:
                    self.assertIn(helper, text)

    def test_helpers_absent_at_head(self) -> None:
        for rel, helpers in B3_HELPERS.items():
            if rel.endswith("PerfNativeBcoV2B3Check.hs"):
                with self.subTest(path=rel):
                    self.assertIsNone(git_head_text(rel))
                continue
            with self.subTest(path=rel):
                old = git_head_text(rel)
                self.assertIsNotNone(old, f"{rel} is not tracked at HEAD")
                assert old is not None
                for helper in helpers:
                    self.assertNotIn(helper, old)

    def test_commit_scope_is_owned_only(self) -> None:
        proc = run(
            [
                "git", "status", "--porcelain", "--untracked-files=no",
                "--", "jvm", "native-hs", "scripts", "tests",
            ],
            cwd=str(REPO),
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        touched: set[str] = set()
        for line in proc.stdout.splitlines():
            line = line.rstrip()
            if not line:
                continue
            rest = line[3:]
            if " -> " in rest:
                rest = rest.split(" -> ", 1)[1]
            touched.add(rest.strip().strip('"'))
        self.assertTrue(touched, "expected slice changes in the worktree")
        for path in touched:
            with self.subTest(path=path):
                self.assertIn(path, OWNED)


class PositiveTest(unittest.TestCase):
    """The check binary builds warning-clean and every leg passes."""

    def test_see_note_references_resolve(self) -> None:
        for path in EDITED:
            with self.subTest(path=path.name):
                text = path.read_text()
                notes = set(re.findall(r"Note \[([^\]]+)\]", text))
                sees = set(re.findall(r"See Note \[([^\]]+)\]", text))
                for ref in sees:
                    self.assertIn(ref, notes)

    def test_no_benchmark_literals_added(self) -> None:
        added = git_added_lines(
            [rel for rel in sorted(OWNED) if rel.endswith(".hs")]
        )
        for token in BANNED_TOKENS:
            with self.subTest(token=token):
                self.assertNotIn(token, added)

    def test_no_new_toggle_mechanisms(self) -> None:
        added = git_added_lines(
            [rel for rel in sorted(OWNED) if rel.endswith(".hs")]
        )
        for toggle in BANNED_TOGGLES:
            with self.subTest(toggle=toggle):
                self.assertNotIn(toggle, added)

    def test_check_binary_builds_and_passes(self) -> None:
        build_rc, build_err, gate_out = build_and_run_check()
        self.assertEqual(build_rc, 0, build_err)
        match = re.search(r"DONE (\d+) (\d+)", gate_out)
        self.assertIsNotNone(match, gate_out)
        assert match is not None
        self.assertGreater(int(match.group(1)), 0)
        self.assertEqual(int(match.group(2)), 0)

    def test_exact_tally_pins_all_legs(self) -> None:
        _, _, gate_out = build_and_run_check()
        self.assertIn(EXPECTED_DONE, gate_out)


class NegativeTest(unittest.TestCase):
    """Refusals stay fail-closed; slice hygiene holds."""

    def test_refusal_legs_all_pass(self) -> None:
        _, _, gate_out = build_and_run_check()
        self.assertIn(EXPECTED_DONE, gate_out)
        self.assertNotIn("FAIL", gate_out)

    def test_triad_hygiene(self) -> None:
        text = TRIAD.read_text()
        self.assertTrue(
            text.startswith("from __future__ import annotations"),
            "triad must start with the future import",
        )
        self.assertNotIn("git " + "stash", text)


if __name__ == "__main__":
    unittest.main()
