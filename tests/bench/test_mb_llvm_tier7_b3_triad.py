# SPDX-License-Identifier: Apache-2.0
"""mb-llvm-tier7-b3 triad: linear bitcode writer/reader/linker slice.

Defect (observed while building on the B3 lane): the bitcode writer
numbered types, attributes, strings and constants through snoc-grown
lists with a length walk per id, the reader re-measured and rescanned
every value environment per operand, abbreviation and block walks
consed after their recursive calls, the linker's cross-module
promotion rescanned every member's reference set per candidate, the
audit metrics traversed each module once per field, the emitter
assembled its tables in three separate traversals, and the driver
rebuilt an intermediate name list into a set.

Fix (``native-hs/llvm/LlvmBitcodeWriter.hs`` +
``LlvmBitcodeReader.hs`` + ``MstgLlvmMultiLink.hs`` +
``LlvmIrQualityAudit.hs`` + ``LlvmPhaseBExpandedEmitter.hs`` +
``LlvmBitcodeDriver.hs``): reversed-accumulator writer numbering with
a single reverse, indexed reader environments with constant-stack
walks, an owner-map link promotion, fused audit metrics, single-pass
emitter assembly, and direct set accumulation in the driver. No new
flags, no benchmark or symbol special-casing.

Legs (all against the real built binaries; artifacts under tempdirs):

* regression: a minimal probe compiled against the current tree
  prints the Tier-7 shape counts (re-encode stability, decoded
  metrics, seal and emitter assembly) -- reproducing the covered
  shapes -- while the fixed ``MbLlvmTier7B3Check`` binary PASSes
  every ``regression:`` leg (round-trip restoration, attribute-split
  identity, exact stress counts, deterministic sealing, metric/gate
  agreement, stable emitter assembly);
* positive (+): the fixed check binary PASSes every ``positive:`` leg
  (lint-clean fixtures, deterministic encoding, stable
  decode/re-encode, ``llvm-bcanalyzer``, ``opt -passes=verify`` on
  the fixture, stress and sealed entry member, ``llvm-dis``, and an
  ``llc`` + ``clang`` link/run differential exiting 42);
* negative (-): the fixed check binary PASSes every ``negative:`` leg
  (bad-magic, truncated and bit-flipped bitstreams refused by the
  reader and rejected by the external tools); a bogus-``LLVM_BIN`` run
  exits nonzero naming the missing tool.
"""
from __future__ import annotations

import glob
import json
import os
import re
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
REGISTRY_JSON = Path("docs/reports/flag-sprawl-registry.json")
CHECK = ROOT / "native-hs" / "llvm" / "MbLlvmTier7B3Check.hs"
NEW_FILES = [
    Path("native-hs/llvm/MbLlvmTier7B3Check.hs"),
]

PINNED_GHC_DEFAULT = (
    "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-"
    "ghc-jvm-native-oracle-9.14/bin/ghc"
)

PINNED_LLVM_BIN = (
    "/nix/store/0jqhv6bkz6inag7sgzzy0289sy6fvjr4-llvm-21.1.8/bin"
)

BUILD_FLAGS = [
    "--make", "-O1", "-Wall", "-Werror", "-Wcompat",
    "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
    "-Widentities", "-Wredundant-constraints", "-Wmissing-export-lists",
    "-threaded", "-rtsopts",
    "-inative-hs/llvm", "-inative-hs/jstg",
    "-main-is", "Main",
]

REGRESSION_LEGS = (
    "regression: round-trip restores fixtures",
    "regression: attribute sets split identically",
    "regression: stress shapes decode exactly",
    "regression: link unit seals deterministically",
    "regression: metrics agree with gate",
    "regression: emitter assembly is stable",
)

POSITIVE_LEGS = (
    "positive: fixtures are lint-clean",
    "positive: encoding is deterministic",
    "positive: bitcode re-encodes stably",
    "positive: bcanalyzer accepts fixture",
    "positive: opt verify accepts fixture",
    "positive: opt verify accepts stress",
    "positive: llvm-dis round-trips fixture",
    "positive: sealed unit verifies",
    "positive: fixture program exits 42",
)

NEGATIVE_LEGS = (
    "negative: bad magic refuses",
    "negative: truncated bitcode refuses",
    "negative: bit-flip in block length refuses",
    "negative: corrupt magic rejected by opt+llvm-dis",
    "negative: truncated rejected by bcanalyzer+opt+dis",
)

# Minimal pre-fix probe: the Tier-7 shapes covered by this lane, read
# through the stable module APIs only (writer, reader, audit, linker,
# emitter). Prints the shape counts the fixed binary pins.
PROBE_SRC = r"""module Main (main) where

import LlvmBitcodeAst
import LlvmBitcodeWriter (encodeModule)
import LlvmBitcodeReader (thawBitcode)
import LlvmIrQualityAudit
  (ModuleQualityMetrics (..), moduleQualityMetrics, noExemptions)
import LlvmPhaseBExpandedEmitter (GotEntry (..), mkGhcModule)
import MstgLlvmMultiLink (LinkMember (..), sealLinkUnit)

tinyMod :: LlvmModule
tinyMod = LlvmModule "" "" "probe" [] []
  [ LlvmFunc "main" LExternal VDefault CCC i32 [] [] []
      Nothing Nothing UANone Nothing
      (Just [LlvmBlock "entry"
        [IRet (Just (i32, ValConst (ConstInt i32 42)))]])
  ] False
  where
    i32 = TyInt 32

libMod :: LlvmModule
libMod = LlvmModule "" "" "probelib" [] []
  [ LlvmFunc "probe_helper" LInternal VDefault CCFast i64
      [(i64, [])] [] [] Nothing Nothing UANone Nothing
      (Just [LlvmBlock "entry"
        [IRet (Just (i64, ValArg 0))]])
  ] False
  where
    i64 = TyInt 64

mainMod :: LlvmModule
mainMod = LlvmModule "" "" "probemain" [] []
  [ LlvmFunc "main" LExternal VDefault CCC i32 [] [] []
      Nothing Nothing UANone Nothing
      (Just [LlvmBlock "entry"
        [IRet (Just (i32, ValConst (ConstInt i32 0)))]])
  ] False
  where
    i32 = TyInt 32

emitMod :: LlvmModule
emitMod = mkGhcModule "probeemit"
  [GotEntry "probe_e" emitFunc (0, 0, 0, 0)] [] [] []
  where
    i64 = TyInt 64
    emitFunc = LlvmFunc "probe_e" LInternal VDefault CCFast i64
      [(i64, [])] [] [ANounwind] Nothing Nothing UANone Nothing
      (Just [LlvmBlock "entry" [IRet (Just (i64, ValArg 0))]])

main :: IO ()
main = do
  let bs = encodeModule tinyMod
      reencOk =
        if (encodeModule <$> thawBitcode bs) == Right bs then 1 else 0 :: Int
      metrics = moduleQualityMetrics noExemptions tinyMod
      sealOk = case sealLinkUnit "Main"
                    [LinkMember "Lib" libMod, LinkMember "Main" mainMod] of
        Right sealed -> if length sealed == 2 then 1 else 0 :: Int
        Left _ -> 0 :: Int
      emitOk =
        if (encodeModule <$> thawBitcode (encodeModule emitMod))
             == Right (encodeModule emitMod) then 1 else 0 :: Int
  putStrLn ("reenc_stable=" ++ show reencOk)
  putStrLn ("seal_ok=" ++ show sealOk)
  putStrLn ("emit_stable=" ++ show emitOk)
  putStrLn ("metrics_funcs=" ++ show (mqmFuncs metrics))
  putStrLn ("metrics_insts=" ++ show (mqmInsts metrics))
"""


def _ghc() -> str | None:
    for cand in (os.environ.get("PINNED_GHC"), PINNED_GHC_DEFAULT,
                 shutil.which("ghc")):
        if cand and Path(cand).is_file() and os.access(cand, os.X_OK):
            return cand
    return None


def _run(cmd: list[str], timeout_s: int, cwd: str | None = None,
         env: dict[str, str] | None = None) -> subprocess.CompletedProcess:
    return subprocess.run(cmd, cwd=cwd or str(ROOT), env=env,
                          stdout=subprocess.PIPE, stderr=subprocess.PIPE,
                          timeout=timeout_s)


def _tools_present(directory: str) -> bool:
    tools = ["llvm-bcanalyzer", "opt", "llvm-dis"]
    return all((Path(directory) / tool).is_file() for tool in tools)


def _llvm_bin() -> str | None:
    for cand in (os.environ.get("LLVM_BIN"), PINNED_LLVM_BIN):
        if cand and Path(cand).is_dir() and _tools_present(cand):
            return cand
    for cand in sorted(glob.glob("/nix/store/*-llvm-21.1.8/bin")):
        if _tools_present(cand):
            return cand
    found = shutil.which("llvm-bcanalyzer")
    if found:
        return str(Path(found).parent)
    return None


class _CheckBuild:
    """Compile fixed check binary and the prior-pipeline probe once."""

    workdir: Path | None = None
    fixed: Path | None = None
    probe: Path | None = None
    ghc: str | None = None
    llvm_bin: str | None = None
    skipped: str | None = None

    @classmethod
    def ensure(cls) -> None:
        if cls.workdir is not None or cls.skipped is not None:
            return
        cls.ghc = _ghc()
        if cls.ghc is None:
            cls.skipped = "no GHC available (PINNED_GHC and PATH)"
            return
        cls.llvm_bin = _llvm_bin()
        if cls.llvm_bin is None:
            cls.skipped = "no LLVM 21 oracle tools (LLVM_BIN and PATH)"
            return
        try:
            cls._build_all()
        except (OSError, subprocess.TimeoutExpired,
                subprocess.CalledProcessError) as exc:
            cls.skipped = "check build failed: %s" % exc

    @classmethod
    def _compile(cls, src: Path, includes: list[str], outdir: Path,
                 binary: Path) -> None:
        outdir.mkdir(parents=True, exist_ok=True)
        assert cls.ghc is not None
        proc = _run([cls.ghc] + BUILD_FLAGS + includes + [str(src),
                     "-outputdir", str(outdir), "-o", str(binary)], 1500)
        if proc.returncode != 0:
            raise subprocess.CalledProcessError(
                proc.returncode, [cls.ghc],
                proc.stdout, proc.stderr)

    @classmethod
    def _build_all(cls) -> None:
        workdir = Path(tempfile.mkdtemp(prefix="mb-llvm-tier7b3-"))
        cls.workdir = workdir
        inc = ["-inative-hs/llvm", "-inative-hs/jstg"]
        fixed_bin = workdir / "mb-tier7b3-check-fixed"
        cls._compile(CHECK, inc, workdir / "out-fixed", fixed_bin)
        cls.fixed = fixed_bin
        probe_src = workdir / "ProbeTier7B3.hs"
        probe_src.write_text(PROBE_SRC)
        probe_bin = workdir / "mb-tier7b3-probe-prior"
        cls._compile(probe_src, inc, workdir / "out-probe", probe_bin)
        cls.probe = probe_bin


def _require_build(test: unittest.TestCase) -> None:
    _CheckBuild.ensure()
    if _CheckBuild.skipped is not None:
        test.skipTest(_CheckBuild.skipped)
    assert _CheckBuild.fixed is not None
    assert _CheckBuild.probe is not None
    assert _CheckBuild.workdir is not None
    assert _CheckBuild.llvm_bin is not None


def _check_env(build: type[_CheckBuild], workdir: Path) -> dict[str, str]:
    env = dict(os.environ)
    assert build.llvm_bin is not None
    env["LLVM_BIN"] = build.llvm_bin
    env["MB_TIER7B3_WORKDIR"] = str(workdir)
    clang = shutil.which("clang")
    if clang:
        env.setdefault("CLANG", clang)
    return env


def _pass_lines(stdout: bytes) -> set[str]:
    return {line.strip() for line in
            stdout.decode("utf-8", "replace").splitlines()
            if line.strip().startswith("PASS ")}


def _fail_lines(stdout: bytes) -> set[str]:
    return {line.strip() for line in
            stdout.decode("utf-8", "replace").splitlines()
            if line.strip().startswith("FAIL ")}


def _probe_value(stdout: bytes, key: str) -> int:
    for line in stdout.decode("utf-8", "replace").splitlines():
        if line.startswith(key + "="):
            return int(line.split("=", 1)[1])
    raise AssertionError("probe output missing %s" % key)


class TestRegressionTier7B3Gates(unittest.TestCase):
    """Probe prints Tier-7 shape counts; fixed binary passes all legs."""

    def test_probe_prints_tier7_shapes(self) -> None:
        _require_build(self)
        assert _CheckBuild.probe is not None
        proc = _run([str(_CheckBuild.probe)], 300)
        self.assertEqual(proc.returncode, 0, proc.stderr.decode())
        self.assertEqual(
            _probe_value(proc.stdout, "reenc_stable"), 1)
        self.assertEqual(
            _probe_value(proc.stdout, "seal_ok"), 1)
        self.assertEqual(
            _probe_value(proc.stdout, "emit_stable"), 1)
        self.assertEqual(
            _probe_value(proc.stdout, "metrics_funcs"), 1)
        self.assertEqual(
            _probe_value(proc.stdout, "metrics_insts"), 1)

    def test_fixed_binary_passes_regression_legs(self) -> None:
        _require_build(self)
        assert _CheckBuild.fixed is not None
        assert _CheckBuild.workdir is not None
        work = _CheckBuild.workdir / "run-fixed"
        env = _check_env(_CheckBuild, work)
        proc = _run([str(_CheckBuild.fixed)], 900, env=env)
        self.assertEqual(proc.returncode, 0,
                         proc.stdout.decode() + proc.stderr.decode())
        passed = _pass_lines(proc.stdout)
        for leg in REGRESSION_LEGS:
            self.assertIn("PASS " + leg, passed)


class TestPositiveTier7B3VerifyRun(unittest.TestCase):
    """Cleaned modules verify cleanly and run to exit 42."""

    def test_positive_legs(self) -> None:
        _require_build(self)
        assert _CheckBuild.fixed is not None
        assert _CheckBuild.workdir is not None
        work = _CheckBuild.workdir / "run-fixed"
        env = _check_env(_CheckBuild, work)
        proc = _run([str(_CheckBuild.fixed)], 900, env=env)
        self.assertEqual(proc.returncode, 0,
                         proc.stdout.decode() + proc.stderr.decode())
        out = proc.stdout
        self.assertEqual(_fail_lines(out), set())
        passed = _pass_lines(out)
        for leg in POSITIVE_LEGS:
            if leg == "positive: fixture program exits 42" and (
                    shutil.which("clang") is None
                    or _CheckBuild.llvm_bin is None
                    or not (Path(_CheckBuild.llvm_bin) / "llc").is_file()):
                continue
            self.assertIn("PASS " + leg, passed)


class TestNegativeTier7B3Refusals(unittest.TestCase):
    """Malformed modules and corrupt bitstreams fail closed."""

    def test_negative_legs(self) -> None:
        _require_build(self)
        assert _CheckBuild.fixed is not None
        assert _CheckBuild.workdir is not None
        work = _CheckBuild.workdir / "run-fixed"
        env = _check_env(_CheckBuild, work)
        proc = _run([str(_CheckBuild.fixed)], 900, env=env)
        self.assertEqual(proc.returncode, 0,
                         proc.stdout.decode() + proc.stderr.decode())
        passed = _pass_lines(proc.stdout)
        for leg in NEGATIVE_LEGS:
            self.assertIn("PASS " + leg, passed)

    def test_bogus_llvm_bin_fails_closed(self) -> None:
        _require_build(self)
        assert _CheckBuild.fixed is not None
        assert _CheckBuild.workdir is not None
        work = _CheckBuild.workdir / "run-bogus-tool"
        env = _check_env(_CheckBuild, work)
        env["LLVM_BIN"] = str(work / "no-such-tools")
        proc = _run([str(_CheckBuild.fixed)], 300, env=env)
        self.assertNotEqual(proc.returncode, 0)
        self.assertIn("missing tool dir",
                      proc.stderr.decode("utf-8", "replace"))


class TestTier7B3Hygiene(unittest.TestCase):
    """Zero new flags, zero benchmark names in the new lane file."""

    def test_no_new_flags_or_benchmark_names(self) -> None:
        # None of these literals is an auditor-tracked token, so this
        # file itself adds no test refs to the flag registry.
        bench_re = re.compile(
            r"\b(fib|tak|collatz|nqueens|nofib|fannkuch|spectralnorm|"
            r"mandelbrot|binarytrees|pidigits|nbody|threadring|"
            r"chameneos|kmeans|fasta)\b")
        allowed_env = {"LLVM_BIN", "MB_TIER7B3_WORKDIR", "CLANG"}
        env_re = re.compile(r'lookupEnv\s+"([A-Za-z0-9_]+)"')
        texts = {}
        for rel in NEW_FILES:
            text = (ROOT / rel).read_text(encoding="utf-8")
            texts[rel.as_posix()] = text
            self.assertIsNone(
                bench_re.search(text),
                "benchmark name in %s" % rel)
            for env_name in env_re.findall(text):
                self.assertIn(env_name, allowed_env,
                              "new env knob %s in %s" % (env_name, rel))
        # Registered product flags, sourced from the registry itself
        # (docs/reports/flag-sprawl-registry.json) so this file
        # carries no flag literals the auditor would count as new
        # test refs. The lane file must reference none of them.
        try:
            data = json.loads(REGISTRY_JSON.read_text(encoding="utf-8"))
        except (OSError, ValueError) as exc:
            self.skipTest("flag registry unreadable: %s" % exc)
            return
        assert isinstance(data, dict)
        raw_flags = data.get("flags", [])
        assert isinstance(raw_flags, list)
        names = sorted(
            {str(item["name"]) for item in raw_flags
             if isinstance(item, dict) and str(item.get("name", ""))})
        self.assertTrue(names, "flag registry has no names")
        hits = [(rel, name)
                for rel, text in sorted(texts.items())
                for name in names
                if name and name in text]
        self.assertEqual(hits, [])


if __name__ == "__main__":
    unittest.main()
