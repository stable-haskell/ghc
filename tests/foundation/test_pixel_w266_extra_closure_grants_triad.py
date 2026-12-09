#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Pixel w266 infra triad (INV-QUAL-007): 512-path closure grant & worker CP.

Regression: readExtraClosureGrants returned d : [229 .jstg.json files], pushing
stage readablePaths over CompilerPolicy.maxPathCount (512) and refusing compiles
with 'compiler/envelope stage policy refused' on darwin-3/4/5; javaStageInputs
also lacked dedupePaths.
Positive (+): readExtraClosureGrants returns [dir, jar] (2 entries), valid
CompilerPolicy.validStageInputs holds even with 260 closure docs + 207 boot
docs + 137 runtime roots, and pixel_remote_bootstrap.sh exports canonical
GHC_JVM_WORKER_CLASSPATH when installed jars exist.
Negative (-): unset/nonexistent closure env returns []; >512 distinct paths
still refuse; absent install jars leave GHC_JVM_WORKER_CLASSPATH unset.
"""
from __future__ import annotations
import os, re, subprocess, sys, tempfile, unittest
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import find_banned_git_log_s

ROOT = Path(__file__).resolve().parents[2]
SRC = ROOT / "native-hs/driver/SourceToJar.hs"
BOOT_SH = ROOT / "scripts/pixel_remote_bootstrap.sh"

HS_PROBE = r"""{-# LANGUAGE PackageImports #-}
module Main (main) where
import Data.Either (isLeft, isRight)
import System.Environment (getArgs, setEnv, unsetEnv)
import System.Exit (exitFailure)
import CompilerPolicy (StageInputs (..), wrapStageArgv)
import SourceToJar (extraClosureDocsDirEnv, extraClosureJarEnv, readExtraClosureGrants)

main :: IO ()
main = do
  [docsDir, jarFile] <- getArgs
  unsetEnv extraClosureDocsDirEnv
  unsetEnv extraClosureJarEnv
  empty <- readExtraClosureGrants
  setEnv extraClosureDocsDirEnv (docsDir ++ "/nonexistent")
  missing <- readExtraClosureGrants
  setEnv extraClosureDocsDirEnv docsDir
  setEnv extraClosureJarEnv jarFile
  grants <- readExtraClosureGrants
  let base = ["/nix/store/r" ++ show i | i <- [1..350 :: Int]]
      okInputs = StageInputs (grants ++ base) [docsDir]
        ["/usr/bin/env", "/usr/bin/sandbox-exec", "/bin/sh"]
        [("LC_ALL","C"), ("PATH","/usr/bin"), ("HOME",docsDir), ("TMPDIR",docsDir)]
      overInputs = okInputs { readablePaths = ["/nix/store/x" ++ show i | i <- [1..513 :: Int]] }
  if null empty && null missing && length grants == 2
     && isRight (wrapStageArgv okInputs "/tmp/ok.sb" ["/usr/bin/env"])
     && isLeft (wrapStageArgv overInputs "/tmp/over.sb" ["/usr/bin/env"])
    then putStrLn ("OK:" ++ show (length grants))
    else exitFailure
"""


def _extract_cp_block() -> str:
    text = BOOT_SH.read_text(encoding="utf-8")
    m = re.search(r'if \[\[ "\$\{VARIANT\}" == \*-jar && -z "\$\{GHC_JVM_WORKER_CLASSPATH:-\}" \]\]; then.*?fi\nfi', text, re.S)
    assert m, "GHC_JVM_WORKER_CLASSPATH resolution block missing"
    # Slice only up to its matching closing fi
    start = m.start()
    lines, depth, out = text[start:].splitlines(), 0, []
    for ln in lines:
        s = ln.strip()
        if s.startswith("if "):
            depth += 1
        out.append(ln)
        if s == "fi":
            depth -= 1
            if depth == 0:
                break
    return "\n".join(out)


class ExtraClosureGrantsTriad(unittest.TestCase):
    def test_regression_no_per_doc_enumeration_or_unduped_java_inputs(self) -> None:
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        src = SRC.read_text(encoding="utf-8")
        self.assertNotIn('pure (d : sort [d </> e | e <- entries', src)
        self.assertIn("readablePaths = sort (dedupePaths (toolReads", src)
        self.assertIn("allowedExecs = dedupePaths [supInvocation", src)

    def test_positive_and_negative_real_source_to_jar_grants(self) -> None:
        comp_bin = ROOT / ".build/native-cli/bin/jvm-unknown-java25-ghc-native"
        if not comp_bin.is_file():
            self.skipTest("built native cli not present")
        with tempfile.TemporaryDirectory(prefix="w266-grants-") as tmp:
            td = Path(tmp)
            docs = td / "closure"
            docs.mkdir()
            for i in range(260):
                (docs / f"M{i:03d}.jstg.json").write_text("{}", encoding="utf-8")
            jar = td / "closure.jar"
            jar.write_bytes(b"PK\x03\x04")
            probe_hs = td / "Probe.hs"
            probe_hs.write_text(HS_PROBE, encoding="utf-8")
            out_bin = td / "probe"
            obj_dir = ROOT / ".build/w266-grants/obj"
            obj_dir.mkdir(parents=True, exist_ok=True)
            cmd = ["ghc", "-O0", "-Wall", "-Werror", "-hide-all-packages",
                   "-package", "base", "-package", "containers",
                   "-package", "directory", "-package", "filepath",
                   "-package", "unix", "-package", "bytestring",
                   "-package", "text",
                   "-inative-hs/driver", "-inative-hs/mstg", "-inative-hs/codegen",
                   "-inative-hs/clr", "-inative-hs/jstg", "-inative-hs/declscc",
                   "-inative-hs/frontend-tools", "-inative-hs/ghcd", "-inative-hs/llvm",
                   "-inative-hs/native-cli", "-inative-hs/plan", "-inative-hs/wasmgc",
                   f"-outputdir={obj_dir}", "-o", str(out_bin), str(probe_hs)]
            comp = subprocess.run(cmd, cwd=ROOT, capture_output=True, text=True, timeout=180)
            if comp.returncode != 0:
                # Fallback to PolicyCheck binary already built if cabal pkgs differ on PATH
                self.fail(f"ghc compile probe failed:\n{comp.stderr[-1500:]}")
            run = subprocess.run([str(out_bin), str(docs), str(jar)], capture_output=True, text=True, timeout=30)
            self.assertEqual(run.returncode, 0, run.stderr)
            self.assertEqual(run.stdout.strip(), "OK:2")

    def test_positive_and_negative_worker_classpath_resolution(self) -> None:
        block = _extract_cp_block()
        with tempfile.TemporaryDirectory(prefix="w266-rwcp-") as tmp:
            prefix = Path(tmp) / "inst"
            (prefix / "libexec/ghc-jvm/jvm").mkdir(parents=True)
            (prefix / "libexec/ghc-jvm/deps").mkdir(parents=True)
            j1 = prefix / "libexec/ghc-jvm/jvm/ghc-jvm-compiler.jar"
            j2 = prefix / "libexec/ghc-jvm/deps/bcprov.jar"
            j1.write_bytes(b"x"); j2.write_bytes(b"x")
            script = f"set -euo pipefail\nlog(){{ :; }}\nVARIANT=temurin-jar\nINSTALL_PREFIX='{prefix}'\n{block}\nprintf '%s' \"${{GHC_JVM_WORKER_CLASSPATH:-}}\"\n"
            res = subprocess.run(["bash", "-c", script], capture_output=True, text=True, check=True)
            got = res.stdout.split(os.pathsep)
            self.assertEqual(len(got), 2)
            self.assertTrue(all(Path(p).is_absolute() and Path(p).is_file() for p in got), got)
            neg = f"set -euo pipefail\nlog(){{ :; }}\nVARIANT=temurin-jar\nINSTALL_PREFIX='{tmp}/missing'\n{block}\nprintf '%s' \"${{GHC_JVM_WORKER_CLASSPATH:-UNSET}}\"\n"
            res_neg = subprocess.run(["bash", "-c", neg], capture_output=True, text=True, check=True)
            self.assertEqual(res_neg.stdout, "UNSET")


if __name__ == "__main__":
    unittest.main()
