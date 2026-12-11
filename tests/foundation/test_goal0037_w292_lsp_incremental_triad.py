#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w292-g05: diagnostics, incremental epoch sealing, LSP isolation.

Regression: empty-file skolem spans and empty AST patches passed
validateDiagnostic; an embedded NUL shifted epochFingerprint
components so one toolchain's diag-cache key hit fresh under another;
reads-based file://N parsing wrapped huge ids onto real files and
accepted alias spellings; folder URIs accepted %2e%2e and controls.
Positive (+): valid diagnostics round-trip (incl. deletion fixes);
canonical SymId/file/folder spellings parse; the plain-input epoch
fingerprint still equals the legacy SHA-256 payload (Java oracle).
Negative (-): escape, alias, malformed-key and non-atomic folder
batches all fail closed."""
from __future__ import annotations
import shutil, subprocess, tempfile, unittest, sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]; GHCD = ROOT / "native-hs/ghcd"
BIN = ROOT / ".build/w292-g05/harness"; OBJ = ROOT / ".build/w292-g05/obj"
PINNED = Path("/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc")
JAVA_SRC = r'''
import java.security.MessageDigest;
public class Sha256 {
  public static void main(String[] args) throws Exception {
    byte[] d = MessageDigest.getInstance("SHA-256").digest(System.in.readAllBytes());
    StringBuilder sb = new StringBuilder();
    for (byte x : d) sb.append(String.format("%02x", x));
    System.out.println(sb);
  }
}
'''
HARNESS = r'''
module Main (main) where
import Data.List (isPrefixOf)
import GhcDiagnosticsJson (Diagnostic (..), DiagCode (..), QuickFix (..), parseJsonlDiagnostics, renderJsonl, renderJsonlChecked, validateDiagnostic)
import GhcdMcpTypes (NameSpaceTag (..), Severity (..), Span (..), SymId (..))
import IncrementalChecker (DiagCacheVerdict (..), classifyDiagCache, diagCacheKey, epochFingerprint)
import LspServer (FolderDelta (..), diagCacheKeyOf, emptyWorkspace, isDiagCacheStaleFor, parseFileUri, parseFolderUri, parseWatchedUri, workspaceApplyFolders, workspaceFoldersOf)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
failWith :: String -> IO ()
failWith m = hPutStrLn stderr m >> exitFailure
chk :: String -> Bool -> IO ()
chk n ok = if ok then putStrLn ("OK " ++ n) else failWith ("FAIL " ++ n)
isLeft :: Either a b -> Bool
isLeft (Left _) = True; isLeft (Right _) = False
spA, spDel :: Span
spA = Span "A.hs" 1 1 1 5; spDel = Span "A.hs" 2 1 2 3
sym :: SymId
sym = SymId 1 2 NsValue 3
goodDiag :: Diagnostic
goodDiag = Diagnostic GhcTypeMismatch SevError "A.hs" spA "type mismatch msg" (Just "Int") (Just "Char") [("a", spA)] [FixAstPatch "inc" sym "(+ x 1)" 0, FixEdit "A.hs" spDel "" 1]
swapSym :: String -> String
swapSym = rep "\"symbol\":\"1.2.0.3\""
  where rep _ [] = []; rep n s@(c : cs) | n `isPrefixOf` s = "\"symbol\":\"01.2.0.3\"" ++ rep n (drop (length n) s) | otherwise = c : rep n cs
items :: [(String, Int, String)]
items = [("A.hs", 1, "type mismatch msg")]
main :: IO ()
main = do
  let wire = renderJsonl [goodDiag]
  chk "regression-empty-skolem-span-refused" (isLeft (validateDiagnostic goodDiag { diagSkolems = [("a", Span "" 1 1 1 2)] }) && isLeft (renderJsonlChecked [goodDiag { diagSkolems = [("a", Span "" 1 1 1 2)] }]))
  chk "regression-empty-astpatch-refused" (isLeft (validateDiagnostic goodDiag { diagFixes = [FixAstPatch "" sym "(+ x 1)" 0, FixEdit "A.hs" spDel "" 1] }) && isLeft (validateDiagnostic goodDiag { diagFixes = [FixAstPatch "inc" sym "" 0, FixEdit "A.hs" spDel "" 1] }))
  chk "regression-epoch-nul-boundary-sealed" (epochFingerprint 1 "a" "b\NULc" /= epochFingerprint 1 "a\NULb" "c" && diagCacheKey 1 "a" "b\NULc" items /= diagCacheKey 1 "a\NULb" "c" items && classifyDiagCache (diagCacheKey 1 "a" "b\NULc" items) 1 "a\NULb" "c" items == DiagStaleEpochToolchain)
  chk "regression-fileuri-overflow-no-alias" (parseFileUri "file://99999999999999999999999" == Nothing && isLeft (parseWatchedUri "file://99999999999999999999999") && parseFileUri "file://4294967296" == Nothing)
  chk "positive-diag-roundtrip" (validateDiagnostic goodDiag == Right () && renderJsonlChecked [goodDiag] == Right wire && parseJsonlDiagnostics wire == Right [goodDiag] && parseJsonlDiagnostics (swapSym wire) /= Right [goodDiag])
  chk "positive-plain-epoch-deterministic" (epochFingerprint 3 "rtsA" "casA" == epochFingerprint 3 "rtsA" "casA" && length (epochFingerprint 3 "rtsA" "casA") == 64 && epochFingerprint 3 "rtsA" "casA" /= epochFingerprint 3 "rtsB" "casA")
  chk "positive-folder-and-file-uris" (parseFolderUri "file:///tmp/ws-a" == Right "/tmp/ws-a" && parseFolderUri "file:///tmp/%252e%252e" == Right "/tmp/%252e%252e" && parseFileUri "file://0" == Just 0 && parseFileUri "file://4294967295" == Just 4294967295 && parseWatchedUri "file://7" == Right 7)
  chk "positive-workspace-folders-apply" (case workspaceApplyFolders emptyWorkspace [FolderAdd "file:///tmp/ws-a"] of Right (ws, fs) -> fs == ["/tmp/ws-a"] && workspaceFoldersOf ws == ["/tmp/ws-a"]; Left _ -> False)
  chk "negative-folder-escapes-refused" (all isLeft (map parseFolderUri ["file:///tmp/%2e%2e/etc", "file:///tmp/%2E%2e/etc", "file:///tmp/%2e./etc", "file:///tmp/../etc", "file:///tmp/a\nb", "file:///tmp/a\DELb"]))
  chk "negative-fileuri-aliases-refused" (all (== Nothing) (map parseFileUri ["file://01", "file:// 1", "file://+1", "file://-1", "file://", "file://4294967296"]) && isLeft (parseWatchedUri "file://0") && isLeft (parseWatchedUri "file://01"))
  chk "negative-symid-leading-zero-refused" (isLeft (parseJsonlDiagnostics (swapSym wire)))
  chk "negative-diagcache-classifier-agrees" (classifyDiagCache "diag-XYZ" 1 "a" "b" items == DiagMalformedKey && isDiagCacheStaleFor "diag-XYZ" 1 "a" "b" [(1, 1, "x")] && isDiagCacheStaleFor (diagCacheKeyOf 1 "a" "b\NULc" [(1, 1, "x")]) 1 "a\NULb" "c" [(1, 1, "x")] && not (isDiagCacheStaleFor (diagCacheKeyOf 1 "a" "b" [(1, 1, "x")]) 1 "a" "b" [(1, 1, "x")]))
  chk "negative-folder-batch-atomic" (isLeft (workspaceApplyFolders emptyWorkspace [FolderAdd "file:///tmp/ws-a", FolderAdd "file:///tmp/%2e%2e/x"]) && isLeft (workspaceApplyFolders emptyWorkspace [FolderRemove "file:///tmp/never-added"]))
  putStrLn ("FP3 " ++ epochFingerprint 3 "rtsA" "casA")
'''
def run(cmd, timeout=1200, inp=None):
    return subprocess.run(cmd, capture_output=True, timeout=timeout, input=inp)
def build():
    ghc = str(PINNED) if PINNED.is_file() else (shutil.which("ghc") or "")
    assert ghc, "pinned GHC 9.14 not found"
    owned = [GHCD / n for n in ("GhcDiagnosticsJson.hs", "IncrementalChecker.hs", "LspServer.hs")] + [Path(__file__)]
    if BIN.is_file() and all(BIN.stat().st_mtime >= p.stat().st_mtime for p in owned): return
    BIN.parent.mkdir(parents=True, exist_ok=True); OBJ.mkdir(parents=True, exist_ok=True)
    src = OBJ / "Harness.hs"; src.write_text(HARNESS, encoding="utf-8")
    pkgs = [x for p in ("base", "containers", "directory", "filepath") for x in ("-package", p)]
    r = run([ghc, "--make", "-j4", "-O1", "-Wall", "-Werror", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates", "-hide-all-packages", *pkgs, f"-i{GHCD}", "-main-is", "Main", str(src), "-outputdir", str(OBJ), "-o", str(BIN)], 3600)
    assert r.returncode == 0, (r.stdout + r.stderr)[-4000:].decode(errors="ignore")
class LspIncrementalTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        build(); r = run([str(BIN)], 600)
        assert r.returncode == 0, r.stderr[-3000:].decode(errors="ignore")
        cls.out = r.stdout.decode(errors="ignore")
    def test_regression_holes_closed(self):
        for n in ("regression-empty-skolem-span-refused", "regression-empty-astpatch-refused", "regression-epoch-nul-boundary-sealed", "regression-fileuri-overflow-no-alias"):
            self.assertIn("OK " + n, self.out, n)
        lsp = (GHCD / "LspServer.hs").read_text(encoding="utf-8"); inc = (GHCD / "IncrementalChecker.hs").read_text(encoding="utf-8")
        self.assertIn("strictFileId", lsp); self.assertIn("escapeSealed", inc)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        self.assertLessEqual(len(Path(__file__).read_text(encoding="utf-8").splitlines()), 140)
    def test_positive_valid_paths(self):
        for n in ("positive-diag-roundtrip", "positive-plain-epoch-deterministic", "positive-folder-and-file-uris", "positive-workspace-folders-apply"):
            self.assertIn("OK " + n, self.out, n)
    def test_negative_refusals_fail_closed(self):
        for n in ("negative-folder-escapes-refused", "negative-fileuri-aliases-refused", "negative-symid-leading-zero-refused", "negative-diagcache-classifier-agrees", "negative-folder-batch-atomic"):
            self.assertIn("OK " + n, self.out, n)
    def test_java_oracle_plain_epoch_payload(self):
        m = __import__("re").search(r"^FP3 ([0-9a-f]{64})$", self.out, __import__("re").M)
        self.assertIsNotNone(m); java = shutil.which("java"); self.assertIsNotNone(java)
        with tempfile.TemporaryDirectory() as td:
            src = Path(td) / "Sha256.java"; src.write_text(JAVA_SRC, encoding="utf-8")
            classes = cached_javac([src])
        payload = b"EPOCH\x003\x00rtsA\x00casA"
        r = run([java, "-cp", str(classes), "Sha256"], 120, payload)
        self.assertEqual(r.returncode, 0, r.stderr.decode(errors="ignore"))
        self.assertEqual(r.stdout.decode().strip(), m.group(1))
if __name__ == "__main__":
    unittest.main()
