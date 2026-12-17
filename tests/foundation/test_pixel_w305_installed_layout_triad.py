#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad (w305): symlink/libdir parity, fail-closed.

Regression: a dangling ``libexec`` symlink stat-followed as absent, so
InstalledLayout silently took the dev-build no-op; a missing ``bin/ghc``
via a symlinked staging dir (``/tmp`` vs ``/private/tmp``, Nix alias)
was reported against the non-canonical alias prefix; BootValidation
duplicate detection compared raw spellings (``d.json`` vs ``./d.json``
pure, same document via symlinked dir in IO) admitting one document
twice; the pure 16 MiB bound counted characters (9M two-byte chars =
18 MiB passed).

Positive (+): complete layout via symlinked dir and via relative
``bin/ghc`` binds canonical libdir; absent root stays dev no-op;
distinct documents keep first-refusal-in-order; in-bound multi-byte
text is not bounds-refused. Negative (-): dangling ``libexec``
refuses naming the parent and binds nothing; absent exe via alias
refuses naming only the canonical prefix; lexical/canonical
duplicates refuse ``duplicate`` pre-stage; over-bound UTF-8 refuses
``bounds``. Fixture: generated Haskell probe, pinned GHC, temp dir.
"""
import os, shutil, subprocess, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
GHC = os.environ.get("PINNED_GHC") or "/Users/angerman/.ghcup/bin/ghc-9.14.1"
PROBE = r"""
module Main (main) where
import BootValidation (validateBootTexts, validateBootDocuments)
import GHC.Driver.InstalledLayout (configureInstalledLayoutAt)
import Jstg.Json (JVal (..))
import System.Directory (createDirectoryIfMissing, removeFile)
import System.Environment (getArgs, lookupEnv)
import System.FilePath ((</>), takeDirectory)
import System.Posix.Files (createSymbolicLink)
schema :: JVal
schema = JObj [("const", JNull)]
w :: FilePath -> String -> IO ()
w p c = createDirectoryIfMissing True (takeDirectory p) >> writeFile p c
fullLayout :: FilePath -> IO ()
fullLayout prefix = do
  let r = prefix </> "libexec" </> "ghc-jvm"
  w (prefix </> "bin" </> "ghc") "ghc\n" >> w (r </> "lib" </> "settings") "s\n"
  w (r </> "lib" </> "package.conf.d" </> "package.cache") "c\n" >> w (r </> "boot.jar") "b\n"
  w (r </> "rts-classes" </> "ghcjvm" </> "rts" </> "JarMain.class") "j\n" >> w (r </> "deps" </> "bcprov-jdk18on-1.83.jar") "d\n"
  w (r </> "nativedir" </> "native.json") "{}\n" >> w (r </> "licenses" </> "LICENSE") "L\n"
main :: IO ()
main = do
  args <- getArgs
  case args of
    ["texts"] -> mapM_ print [validateBootTexts schema [("d.json", "0"), ("./d.json", "0")], validateBootTexts schema [("d.json", "0"), ("x/../d.json", "0")], validateBootTexts schema [("big.json", replicate 9000000 '\233')], validateBootTexts schema [("ok.json", replicate 1000 '\233')], validateBootTexts schema [("a", "nul"), ("b", "null")]]
    ["docs", base] -> do
      let real = base </> "real"; doc = real </> "d.json"
      w doc "0" >> createSymbolicLink real (base </> "alias")
      print =<< validateBootDocuments schema 1048576 [doc, base </> "alias" </> "d.json"]
      print =<< validateBootDocuments schema 1048576 [base </> "missing.json", doc]
    ["layout", mode, base] -> do
      let prefix = base </> "prefix"; exe = prefix </> "bin" </> "ghc"
      case mode of
        "dangling-libexec" -> w exe "ghc\n" >> createSymbolicLink "no-such-target" (prefix </> "libexec")
        "dev-absent" -> w exe "ghc\n"
        _ -> fullLayout prefix
      case mode of
        "absent-alias" -> removeFile exe >> createSymbolicLink prefix (base </> "alias")
        "alias-exe" -> createSymbolicLink prefix (base </> "alias")
        _ -> pure ()
      let target = case mode of
            "relative" -> "bin/ghc"
            "absent-alias" -> base </> "alias" </> "bin" </> "ghc"
            "alias-exe" -> base </> "alias" </> "bin" </> "ghc"
            _ -> exe
      print =<< configureInstalledLayoutAt target
      lookupEnv "GHC_JVM_GHC_LIBDIR" >>= print . (,) "LIBDIR"
    _ -> putStrLn "usage"
"""

class W305InstalledLayoutTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.tmp = Path(tempfile.mkdtemp(prefix="w305-triad-"))
        src = cls.tmp / "Probe.hs"; src.write_text(PROBE)
        cls.env = {k: v for k, v in os.environ.items() if k != "GHCRTS" and not k.startswith("GHC_JVM_")}
        pkgs = ["base", "bytestring", "directory", "filepath", "unix", "text"]
        cmd = [GHC, "--make", "-Wall", "-Werror", "-hide-all-packages"]
        for p in pkgs: cmd += ["-package", p]
        cmd += [f"-i{ROOT}/native-hs/ghcd", f"-i{ROOT}/native-hs/driver", f"-i{ROOT}/native-hs/jstg",
                str(src), "-outputdir", str(cls.tmp / "obj"), "-o", str(cls.tmp / "probe")]
        subprocess.run(cmd, check=True, cwd=ROOT, env=cls.env, stdout=subprocess.PIPE, stderr=subprocess.STDOUT, text=True)
        cls.probe = str(cls.tmp / "probe")
    @classmethod
    def tearDownClass(cls): shutil.rmtree(cls.tmp, ignore_errors=True)

    def run_probe(self, *args, cwd=None):
        r = subprocess.run([self.probe, *args], cwd=cwd or ROOT, env=self.env, stdout=subprocess.PIPE, stderr=subprocess.STDOUT, text=True, timeout=120)
        self.assertEqual(r.returncode, 0, r.stdout)
        return r.stdout

    def layout_case(self, mode):
        base = Path(tempfile.mkdtemp(prefix="w305-layout-", dir=self.tmp))
        (base / "prefix").mkdir(exist_ok=True)
        out = self.run_probe("layout", mode, str(base), cwd=base / "prefix" if mode == "relative" else None)
        return base, (base / "prefix").resolve(), out

    def test_pure_duplicate_lexical_spellings(self):
        lines = self.run_probe("texts").splitlines()
        self.assertIn('"duplicate"', lines[0]); self.assertIn("./d.json", lines[0]); self.assertIn('"duplicate"', lines[1])

    def test_utf8_byte_bound_not_char_bound(self):
        lines = self.run_probe("texts").splitlines()
        self.assertIn('"bounds"', lines[2]); self.assertNotIn('"bounds"', lines[3])

    def test_distinct_documents_first_refusal_wins(self):
        self.assertIn('BootSemantic "a"', self.run_probe("texts").splitlines()[4])

    def test_io_duplicate_via_symlinked_dir(self):
        base = Path(tempfile.mkdtemp(prefix="w305-docs-", dir=self.tmp))
        lines = self.run_probe("docs", str(base)).splitlines()
        self.assertIn('"duplicate"', lines[0]); self.assertIn("alias", lines[0]); self.assertIn("missing.json", lines[1])

    def test_regression_dangling_libexec_fails_closed(self):
        _, prefix, out = self.layout_case("dangling-libexec")
        self.assertIn("dangling symbolic link", out); self.assertIn(str(prefix / "libexec"), out); self.assertIn('("LIBDIR",Nothing)', out)

    def test_regression_absent_exe_reports_canonical_prefix(self):
        base, prefix, out = self.layout_case("absent-alias")
        self.assertIn(str(prefix / "bin" / "ghc"), out); self.assertNotIn(str(base / "alias"), out); self.assertIn('("LIBDIR",Nothing)', out)

    def test_positive_alias_dir_and_relative_exe_bind_canonical(self):
        _, prefix, out = self.layout_case("alias-exe")
        self.assertIn("Right ()", out); self.assertIn(str(prefix / "libexec" / "ghc-jvm" / "lib"), out)
        _, prefix2, out2 = self.layout_case("relative")
        self.assertIn("Right ()", out2); self.assertIn(str(prefix2 / "libexec" / "ghc-jvm" / "lib"), out2)

    def test_positive_dev_absent_root_is_noop(self):
        out = self.layout_case("dev-absent")[2]
        self.assertIn("Right ()", out); self.assertIn('("LIBDIR",Nothing)', out)


if __name__ == "__main__": unittest.main()
