#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 ctrusted234: descriptor-path trust coverage (astra233 MODERATE).
Regression: ctrust229 exercised only verifyTrustedEntry (lstat), so temp cases refused on the writable/non-root parent before loadBinding's descriptor reader; its fstat pre/post identity branch never ran. Fix factories that reader's post-open half (unexported trustedOpenVerdict/inspectTrustedFd/readTrustedWith, production wiring only trustedStatus). This test builds a test-local copy differing only by export list (asserted), probes the private functions on real fds/local files, and drives production readTrustedBoundedRegular/loadBinding on the immutable real store.
Positive (+): real-store descriptor read/verdict/loadBinding, matching local inspect. Negative (-): real-fd pre/post identity mismatch, fd-status mode/owner change vs trusted controls, trusted-shape identity swap, wrong size (verdict+reader), parent identity change, FIFO, fd-count cleanup over repeated refusals."""
from __future__ import annotations
import glob, hashlib, json, os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
OLD_EXPORTS = "module GHC.Driver.CheckedCompanion\n  ( loadBinding\n  , loadBindingInWorkingDir\n  , loadBindings\n  , loadBindingsInWorkingDir\n  , validSignature\n  , verifyTrustedEntry\n  ) where"
NEW_EXPORTS = OLD_EXPORTS.replace(", verifyTrustedEntry\n", ", verifyTrustedEntry\n  , inspectTrustedFd\n  , readTrustedBoundedRegular\n  , readTrustedWith\n  , trustedOpenVerdict\n  , trustedStatus\n")
PROBE_HS = r"""
{-# LANGUAGE ScopedTypeVariables #-}
module Main (main) where
import Control.Exception (IOException, bracket, try)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as BC
import GHC.Driver.CheckedCompanion (inspectTrustedFd, loadBinding, readTrustedBoundedRegular, readTrustedWith, trustedOpenVerdict, trustedStatus)
import System.Directory (listDirectory)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.FilePath (takeDirectory)
import System.IO (hPutStrLn, stderr)
import System.Posix.Files (FileStatus, fileMode, fileOwner, getSymbolicLinkStatus, groupWriteMode, intersectFileModes, isDirectory, isRegularFile, isSymbolicLink, nullFileMode, otherWriteMode, ownerWriteMode, unionFileModes)
import System.Posix.IO (OpenFileFlags (..), OpenMode (..), closeFd, defaultFileFlags, openFd)
import System.Posix.Types (Fd, FileMode, UserID)
import System.Posix.User (getRealUserID)
import Text.Read (readMaybe)
writeModesT :: FileMode; writeModesT = unionFileModes ownerWriteMode (unionFileModes groupWriteMode otherWriteMode)
localTrusted :: UserID -> String -> Bool -> FileStatus -> Either String ()
localTrusted uid what expectDirectory status
  | isSymbolicLink status = Left ("checked-companion: " ++ what ++ " is a symbolic link")
  | expectDirectory && not (isDirectory status) = Left ("checked-companion: " ++ what ++ " is not a directory")
  | not expectDirectory && not (isRegularFile status) = Left ("checked-companion: " ++ what ++ " is not a regular file")
  | (fileMode status `intersectFileModes` writeModesT) /= nullFileMode = Left ("checked-companion: " ++ what ++ " is writable and therefore not immutable")
  | fileOwner status /= uid = Left ("checked-companion: " ++ what ++ " is not owned by test uid")
  | otherwise = Right ()
verdictB :: Either String B.ByteString -> String; verdictB (Right bs) = "RIGHT " ++ show (B.length bs) ++ " " ++ BC.unpack bs; verdictB (Left e) = "LEFT " ++ e
closeQuietlyT :: Fd -> IO (); closeQuietlyT fd = do r <- try (closeFd fd); case r of Left (_ :: IOException) -> pure (); Right () -> pure ()
countOr :: FilePath -> IO (Maybe Int); countOr p = do r <- (try (listDirectory p) :: IO (Either IOException [String])); pure (either (const Nothing) (Just . length) r)
fdCount :: IO Int; fdCount = do n <- countOr "/proc/self/fd"; case n of Just c -> pure c; Nothing -> do m <- countOr "/dev/fd"; pure (maybe (-1) id m)
inspectMode :: FilePath -> FilePath -> Int -> UserID -> IO ()
inspectMode path prePath bound uid = do dirBefore <- getSymbolicLinkStatus (takeDirectory path); pre <- getSymbolicLinkStatus prePath; payload <- bracket (openFd path ReadOnly defaultFileFlags { nonBlock = True, cloexec = True }) closeQuietlyT (inspectTrustedFd (localTrusted uid) path bound "index" dirBefore pre); putStrLn (verdictB payload)
verdictMode :: (String -> Bool -> FileStatus -> Either String ()) -> FilePath -> FilePath -> FilePath -> FilePath -> Int -> IO ()
verdictMode predicate db preP stP da bound = do
  dbS <- getSymbolicLinkStatus db; preS <- getSymbolicLinkStatus preP; stS <- getSymbolicLinkStatus stP; daS <- getSymbolicLinkStatus da
  case trustedOpenVerdict predicate "index" dbS preS stS daS bound of
    Right () -> putStrLn "RIGHT ok"
    Left e -> putStrLn ("LEFT " ++ e)
eitherLast :: [Either String B.ByteString] -> String
eitherLast = foldl (\_ v -> verdictB v) "EMPTY"
loopMode :: FilePath -> Int -> Int -> UserID -> IO ()
loopMode path bound n uid = do before <- fdCount; results <- mapM (\_ -> readTrustedWith (localTrusted uid) path bound "index") [1 .. n]; after <- fdCount; putStrLn ("COUNTS " ++ show before ++ " " ++ show after ++ " " ++ eitherLast results)
main :: IO ()
main = do
  cli <- getArgs; uid <- getRealUserID
  let number = readMaybe :: String -> Maybe Int
  case cli of
    ["load", path] -> loadBinding path >>= \v -> putStrLn (case v of Right x -> "RIGHT " ++ x; Left e -> "LEFT " ++ e)
    ["readtrusted", path, bs] | Just bound <- number bs -> readTrustedBoundedRegular path bound "index" >>= \v -> putStrLn (verdictB v)
    ["readlocal", path, bs] | Just bound <- number bs -> readTrustedWith (localTrusted uid) path bound "index" >>= \v -> putStrLn (verdictB v)
    ["inspect", path, prePath, bs] | Just bound <- number bs -> inspectMode path prePath bound uid
    ["verdictprod", db, pre, st, da, bs] | Just bound <- number bs -> verdictMode trustedStatus db pre st da bound
    ["verdictlocal", db, pre, st, da, bs] | Just bound <- number bs -> verdictMode (localTrusted uid) db pre st da bound
    ["loopread", path, bs, ns] | Just bound <- number bs, Just n <- number ns -> loopMode path bound n uid
    _ -> hPutStrLn stderr "usage: probe" >> exitFailure
"""
def find_index():
    env = os.environ.get("GHC_JVM_TEST_C_INDEX", "")
    if env and Path(env).is_file(): return Path(env)
    hits = sorted(glob.glob("/nix/store/*-ghc-jvm-pixel-c-companions/manifest.json")); return Path(hits[-1]) if hits else None
def find_source(name, want):
    ghc_src = os.environ.get("GHC_SRC", ""); roots = [Path(ghc_src) / "testsuite"] if ghc_src else []
    cands = sorted(p for r in roots for p in r.rglob(name)) if roots else [Path(p) for p in sorted(glob.glob(f"/nix/store/*raw-src/testsuite/**/{name}", recursive=True))]
    return next((p for p in cands if p.is_file() and hashlib.sha256(p.read_bytes()).hexdigest() == want), None)
class Ctrusted234TriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        ghc = os.environ.get("GHC_JVM_STANDALONE_GHC") or os.environ.get("GHC_JVM_HOST_GHC") or shutil.which("ghc")
        if not ghc: raise unittest.SkipTest("no host ghc (set GHC_JVM_STANDALONE_GHC)")
        cls.tmp = tempfile.TemporaryDirectory(prefix="g37-ctrusted234-"); cls.addClassCleanup(cls.tmp.cleanup)
        cls.work = Path(cls.tmp.name) / "work"; cls.work.mkdir()
        prod = (ROOT / "native-hs/ghcd/GHC/Driver/CheckedCompanion.hs").read_text(encoding="utf-8")
        if prod.count(OLD_EXPORTS) != 1: raise AssertionError("production export block changed; update copy harness")
        cls.prod, cls.copy_text = prod, prod.replace(OLD_EXPORTS, NEW_EXPORTS)
        dest = cls.work / "src/GHC/Driver/CheckedCompanion.hs"; dest.parent.mkdir(parents=True); dest.write_text(cls.copy_text, encoding="utf-8")
        (cls.work / "Probe.hs").write_text(PROBE_HS, encoding="utf-8")
        includes = [f"-i{cls.work}/src"] + [f"-i{ROOT}/native-hs/{d}" for d in ("codegen", "mstg", "driver", "jstg", "ghcd")]
        cmd = [ghc, "--make", "-O0", "-outputdir", ".", "-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates", "-Wmissing-export-lists", "-cpp", *includes, "Probe.hs", "-o", "probe"]
        if sys.platform.startswith("linux"): cmd += ["-lcrypto"]
        res = subprocess.run(cmd, cwd=cls.work, timeout=900, capture_output=True, text=True)
        if res.returncode != 0: raise AssertionError(f"probe build refused:\n{res.stderr[-4000:]}")
        cls.probe = cls.work / "probe"
    @classmethod
    def run_probe(cls, argv, index=None, timeout=60):
        env = dict(os.environ); env["GHC_JVM_TEST_C_INDEX"] = str(index) if index else ""
        return subprocess.run([str(cls.probe), *[str(a) for a in argv]], cwd=cls.work, env=env, capture_output=True, text=True, timeout=timeout)
    def out(self, argv, index=None): return self.run_probe(argv, index=index).stdout.strip()
    def need_index(self):
        index = find_index()
        if index is None: raise unittest.SkipTest("no provisioned C index (set GHC_JVM_TEST_C_INDEX to an existing manifest)")
        return index
    def make_local(self, name, data=b"hello\n", mode=0o444):
        d = Path(self.tmp.name) / name; d.mkdir(parents=True); f = d / "data.txt"; f.write_bytes(data); os.chmod(f, mode); os.chmod(d, 0o555); self.addCleanup(os.chmod, d, 0o755); return d, f
    def left_with(self, out, needle): self.assertTrue(out.startswith("LEFT ") and needle in out, out)
    def test_source_no_exported_bypass_copy_only_exports(self):
        exports = OLD_EXPORTS
        for name in ("readTrustedWith", "inspectTrustedFd", "trustedOpenVerdict", "trustedStatus"): self.assertNotIn(name, exports)
        self.assertEqual(self.copy_text.replace(NEW_EXPORTS, OLD_EXPORTS), self.prod)
        self.assertIn("readTrustedBoundedRegular = readTrustedWith trustedStatus", self.prod); self.assertIn("sameIdentity pre status", self.prod)
    def test_regression_real_fd_pre_post_identity_mismatch(self):
        _, fa = self.make_local("ida", b"AAAA\n"); _, fb = self.make_local("idb", b"BBBB\n")
        self.assertNotEqual(fa.stat().st_ino, fb.stat().st_ino)
        _, fc = self.make_local("idc", b"longer\n")
        self.left_with(self.out(["inspect", fa, fc, "100"]), "changed identity during open")
        self.left_with(self.out(["inspect", fa, fb, "100"]), "changed identity during open")
    def test_positive_descriptor_reads_real_and_local(self):
        index = self.need_index(); store = index.parent; out = self.out(["readtrusted", index, "1048576"]); parts = out.split(" ", 2)
        self.assertEqual(parts[0], "RIGHT", out); self.assertEqual(int(parts[1]), index.stat().st_size, out)
        self.assertEqual(self.out(["verdictprod", store, index, index, store, "1048576"]), "RIGHT ok")
        _, f = self.make_local("ok"); self.assertEqual(self.out(["readlocal", f, "100"]), "RIGHT 6 hello"); self.assertEqual(self.out(["inspect", f, f, "100"]), "RIGHT 6 hello")
    def test_positive_loadbinding_real_store(self):
        index = self.need_index(); doc = json.loads(index.read_text(encoding="utf-8")); lib = doc["libraries"][0]
        c_name = next(n for n in lib["sources"] if n.endswith(".c")); src = find_source(c_name, lib["sources"][c_name])
        if src is None: raise unittest.SkipTest(f"pinned source {c_name} hash-matching not found")
        for name in lib["sources"]:
            target = self.work / name
            if target.exists() or target.is_symlink(): target.unlink()
            member = src if name == c_name else src.parent / name
            if not member.is_file(): raise unittest.SkipTest(f"pinned source {name} missing beside {c_name}")
            os.symlink(member, target)
        sym, sig = next(iter(lib["symbols"].items())); self.assertEqual(self.out(["load", c_name], index=index), f"RIGHT {lib['sha256']}:{sym}:{sig}")
        (self.work / c_name).unlink(); (self.work / c_name).write_bytes(b"tampered\n"); self.assertTrue(self.out(["load", c_name], index=index).startswith("LEFT "))
    def test_negative_verdict_fd_status_vs_trusted_controls(self):
        index = self.need_index(); store = index.parent; _, fw = self.make_local("vw", mode=0o644); _, fr = self.make_local("vr")
        self.left_with(self.out(["verdictprod", store, index, fw, store, "1048576"]), "is writable")
        self.left_with(self.out(["verdictprod", store, index, fr, store, "1048576"]), "not owned by UID 0")
        image = store / json.loads(index.read_text(encoding="utf-8"))["libraries"][0]["image"]
        self.left_with(self.out(["verdictprod", store, index, image, store, "1048576"]), "changed identity during open")
        self.left_with(self.out(["verdictprod", store, index, index, store, "1"]), "exceeds size bound")
        os.chmod(fw.parent, 0o755); self.left_with(self.out(["verdictprod", store, index, index, fw.parent, "1048576"]), "index directory is writable")
        da, fa = self.make_local("dira"); db, _ = self.make_local("dirb")
        self.left_with(self.out(["verdictlocal", da, fa, fa, db, "100"]), "directory changed identity")
    def test_negative_reader_wrong_size_fifo_and_fd_cleanup(self):
        _, f = self.make_local("rd"); self.left_with(self.out(["readlocal", f, "2"]), "exceeds size bound")
        fifo_dir = Path(self.tmp.name) / "fifo-local"; fifo_dir.mkdir(); fifo = fifo_dir / "fifo"; os.mkfifo(fifo); os.chmod(fifo_dir, 0o555); self.addCleanup(os.chmod, fifo_dir, 0o755)
        self.left_with(self.out(["readlocal", fifo, "100"]), "not a regular file")
        for bound, want in (("2", "exceeds size bound"), ("100", "RIGHT 6")):
            out = self.out(["loopread", f, bound, "40"]); p = out.split(" ", 3); self.assertEqual(p[0], "COUNTS", out); self.assertGreaterEqual(int(p[1]), 0); self.assertEqual(p[1], p[2], out); self.assertIn(want, out)
if __name__ == "__main__": unittest.main()
