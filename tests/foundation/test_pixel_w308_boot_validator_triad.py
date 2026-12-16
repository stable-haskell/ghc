#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad (w308 slot 04): boot-validator admission gates.

Regression (failed before the fix): the sandbox argv gate counted the
executable twice (exactly-256-entry / exactly-65536-char argv refused);
the profile gate accepted "/" and trailing-slash profiles; the CLI
gate accepted a mutated schema digest, empty java and NUL documents;
the launch builder accepted empty java, a colon classpath entry and a
heap token with an embedded flag; the sandbox plan only refused a
policy directory exactly equal to the stage, not nested inside it.
Positive (+): boundary-valid shapes, pinned contract, outside/sibling
policy dir, and boot-archive bindings (incl. producer inputs) matching.
Negative (-): over-bound argv, bad profiles, unpinned/empty/NUL fields,
colon classpath, bad heap tokens, nested policy dirs, duplicate or
unknown manifest keys, and RTS producer-input drift refused as stale.
"""
import os, subprocess, tempfile, unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
GHC = os.environ.get("PINNED_GHC", "/Users/angerman/.ghcup/bin/ghc-9.14.1")

PROBE = r'''
{-# OPTIONS_GHC -Wno-missing-signatures #-}
import BootArchiveReuse (ArchiveRefusalCode(..), BootArchiveExpectation(..), BootArchiveManifest(..), BootArchiveRefusal(..), ProducerKind(..), checkManifestBindings, parseBootArchiveManifest)
import BootValidatorCli (CliContract(..), DocVerdict(..), ExitMeaning(..), aggregateResults, buildArgv, interpretExit, pinnedContract, validateContractInputs)
import BootValidatorLaunch (LaunchSpec(..), buildLaunchArgv, validateLaunchSpec)
import BootValidatorRun (RunRefusal(..), sandboxPlan)
import BootValidatorSandbox (wrapValidatorArgv)
import Control.Monad (unless)
import System.Exit (exitFailure)
sha c = replicate 64 c
prodIn c = [("bcprov.jar", sha 'b'), ("compiler.jar", sha 'c'), ("rts.jar", sha c)]
expect0 = BootArchiveExpectation "/fix/boot.jar" (sha 'a') "/fix/boot.index" (sha 'i') (sha 'f') "9.14" "temurin-25" "w1" NativeProducer (sha 'r') [("ghc_jvm_link_schema", "3")] (sha 't') [] (prodIn 'd')
manifest0 = BootArchiveManifest "/fix/boot.jar" (sha 'a') "/fix/boot.index" (sha 'i') [("/fix/doc.jstg", sha 'e')] (sha 'f') "9.14" "temurin-25" "w1" NativeProducer (sha 'r') [("ghc_jvm_link_schema", "3")] (sha 't') [] ["A.class"] ["A.link.json"] (prodIn 'd')
stale needle r = case r of Left (BootArchiveRefusal ArchiveStale _ d) -> needle `elem` words d || needle `isIn` d; _ -> False
  where isIn n h = n `elem` [take (length n) (drop i h) | i <- [0 .. length h - length n]]
ok r = case r of Right _ -> True; Left _ -> False
main = do
  let c = pinnedContract "/jdk/bin/java" 60000
      spec = LaunchSpec "/jdk/bin/java" "512m" ["/cli/classes"]
      argv256 = "/bin/java" : replicate 255 "a"
      argvChars n = "/j" : replicate 15 (replicate 4096 'a') ++ [replicate (n - 61442) 'b']
      results =
        [ ("argv-256-accepted", ok (wrapValidatorArgv "/tmp/p.sb" argv256))
        , ("argv-65536-chars-accepted", ok (wrapValidatorArgv "/tmp/p.sb" (argvChars 65536)))
        , ("argv-257-refused", not (ok (wrapValidatorArgv "/tmp/p.sb" ("/bin/java" : replicate 256 "a"))))
        , ("argv-65537-chars-refused", not (ok (wrapValidatorArgv "/tmp/p.sb" (argvChars 65537))))
        , ("profile-root-refused", not (ok (wrapValidatorArgv "/" ["/bin/java"])))
        , ("profile-trailing-slash-refused", not (ok (wrapValidatorArgv "/tmp/p.sb/" ["/bin/java"])))
        , ("profile-dotdot-substring-accepted", ok (wrapValidatorArgv "/tmp/a..b/p.sb" ["/bin/java"]))
        , ("contract-pinned-accepted", validateContractInputs c ["/a.json"] == Right ())
        , ("contract-schema-drift-refused", not (ok (validateContractInputs c {cliSchemaSha256 = sha '0'} ["/a.json"])))
        , ("contract-engine-drift-refused", not (ok (buildArgv c {cliEngine = "evil"} ["/a.json"])))
        , ("empty-java-launch-refused", not (ok (buildLaunchArgv spec {launchJava = ""} c ["/a.json"])))
        , ("nul-doc-refused", not (ok (buildArgv c ["/a\0b.json"])))
        , ("empty-java-cli-refused", not (ok (buildArgv (pinnedContract "" 1000) ["/a.json"])))
        , ("colon-classpath-refused", not (ok (validateLaunchSpec spec {launchClasspath = ["/good.jar:/evil.jar"]})))
        , ("colon-classpath-launch-refused", not (ok (buildLaunchArgv spec {launchClasspath = ["/good.jar:/evil.jar"]} c ["/a.json"])))
        , ("heap-flag-refused", not (ok (validateLaunchSpec spec {launchMaxHeap = "1g -Xdebug"})))
        , ("heap-zero-refused", not (ok (validateLaunchSpec spec {launchMaxHeap = "0g"})))
        , ("heap-valid-shapes", all (ok . validateLaunchSpec . (\h -> spec {launchMaxHeap = h})) ["512m", "2G", "1073741824", "1k"])
        , ("launch-valid-exact", buildLaunchArgv spec c ["/a.json"] == Right ["/jdk/bin/java", "-Xmx512m", "-cp", "/cli/classes", "ghcjvm.compiler.driver.ValidatorCli", "--deadline-ms", "60000", "/a.json"])
        , ("exit1-timeout-distinct", interpretExit 1 [DocRefused "/a.json" "TIMEOUT" "#" "t"] == ExitTimeout)
        , ("aggregate-missing-refused", not (ok (aggregateResults 0 ["/a.json"] [])))
        , ("policy-outside-accepted", sandboxPlan "darwin" (Just "/pol") "/stage" == Right (Just "/pol"))
        , ("policy-sibling-accepted", sandboxPlan "darwin" (Just "/stage2") "/stage" == Right (Just "/stage2"))
        , ("policy-nested-refused", sandboxPlan "darwin" (Just "/stage/policy") "/stage" == Left (RunPolicy "policy directory must be outside the snapshot stage"))
        , ("policy-deep-nested-refused", not (ok (sandboxPlan "darwin" (Just "/stage/a/b") "/stage")))
        , ("policy-stage-trailing-refused", not (ok (sandboxPlan "darwin" (Just "/stage/") "/stage")))
        , ("archive-bindings-match", checkManifestBindings expect0 "/fix/boot.index" [("/fix/doc.jstg", sha 'e')] manifest0 == Right ())
        , ("archive-rts-drift-stale", stale "producer inputs" (checkManifestBindings expect0 "/fix/boot.index" [("/fix/doc.jstg", sha 'e')] manifest0 {manifestProducerInputs = prodIn 'x'}))
        , ("archive-frontend-drift-stale", stale "frontend digest" (checkManifestBindings expect0 "/fix/boot.index" [("/fix/doc.jstg", sha 'e')] manifest0 {manifestFrontendSha256 = sha 'x'}))
        , ("manifest-duplicate-key-refused", show (parseBootArchiveManifest "/m.json" "{\"archive\":{},\"archive\":{}}") /= "Right ()" && not (ok (parseBootArchiveManifest "/m.json" "{\"archive\":{},\"archive\":{}}")))
        , ("manifest-unknown-field-refused", not (ok (parseBootArchiveManifest "/m.json" "{\"bogus\":1}")))
        ]
  mapM_ (\(n, b) -> putStrLn ((if b then "PASS " else "FAIL ") ++ n)) results
  unless (all snd results) exitFailure
'''


@unittest.skipUnless(Path(GHC).is_file(), "pinned GHC 9.14.1 unavailable")
class BootValidatorTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.tmp = tempfile.mkdtemp(prefix="w308-boot-validator-")
        src = Path(cls.tmp) / "Probe.hs"
        src.write_text(PROBE, encoding="utf-8")
        cls.exe = str(Path(cls.tmp) / "probe")
        env = {k: v for k, v in os.environ.items() if k != "GHCRTS"}
        cmd = [GHC, "-Wall", "-Werror",
               "-i" + str(ROOT / "native-hs/driver"),
               "-i" + str(ROOT / "native-hs/native-cli"),
               "-i" + str(ROOT / "native-hs/jstg"),
               "-outputdir", cls.tmp, "-o", cls.exe, str(src)]
        p = subprocess.run(cmd, capture_output=True, text=True, timeout=600, env=env)
        if p.returncode != 0:
            raise AssertionError(f"probe compile failed:\n{p.stdout}\n{p.stderr}")

    def _out(self):
        env = {k: v for k, v in os.environ.items() if k != "GHCRTS"}
        p = subprocess.run([self.exe], capture_output=True, text=True, timeout=120, env=env)
        self.assertEqual(p.returncode, 0, p.stdout + p.stderr)
        self.assertNotIn("FAIL ", p.stdout)
        return p.stdout

    def test_regression_boundaries_now_exact(self):
        out = self._out()
        for label in ("argv-256-accepted", "argv-65536-chars-accepted",
                      "profile-root-refused", "profile-trailing-slash-refused",
                      "contract-schema-drift-refused", "empty-java-launch-refused",
                      "colon-classpath-launch-refused", "policy-nested-refused"):
            self.assertIn("PASS " + label, out)

    def test_positive_valid_shapes_bind(self):
        out = self._out()
        for label in ("profile-dotdot-substring-accepted", "contract-pinned-accepted",
                      "heap-valid-shapes", "launch-valid-exact",
                      "policy-outside-accepted", "policy-sibling-accepted",
                      "archive-bindings-match", "exit1-timeout-distinct"):
            self.assertIn("PASS " + label, out)

    def test_negative_refusals_fail_closed(self):
        out = self._out()
        for label in ("argv-257-refused", "argv-65537-chars-refused",
                      "contract-engine-drift-refused", "nul-doc-refused",
                      "empty-java-cli-refused", "colon-classpath-refused",
                      "heap-flag-refused", "heap-zero-refused",
                      "aggregate-missing-refused", "policy-deep-nested-refused",
                      "policy-stage-trailing-refused", "archive-rts-drift-stale",
                      "archive-frontend-drift-stale", "manifest-duplicate-key-refused",
                      "manifest-unknown-field-refused"):
            self.assertIn("PASS " + label, out)


if __name__ == "__main__":
    unittest.main()
