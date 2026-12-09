-- SPDX-License-Identifier: Apache-2.0
-- | Default-on gate for the Phase B1 @JVM@ backend hook
-- (@GHC.Driver.Backend.JVM@, Goal 0037).
--
-- Exercises the in-process descriptor end to end: canonical leg
-- names, managed\/subprocess character, strict dispatch with
-- roundtrip re-rendering, default configuration validation, the
-- deterministic manifest golden bytes, order independence, the
-- strict-verification gate, and every fail-closed refusal. Takes no
-- arguments; object files stay in a temporary directory (see the
-- @test_goal0037_w254_jvm_backend_hook_triad@ companion). Any failed
-- leg prints @\<leg\>-FAILED@ and exits nonzero.
module Main (main) where

import GHC.Driver.Backend.JVM
  ( BackendKind (..)
  , JvmBackendConfig (..)
  , JvmClassArtifact (..)
  , backendKindEmitsSubprocess
  , backendKindIsManaged
  , backendKindName
  , backendKindTriple
  , backendUsesHadrian
  , checkJvmVerifyArgv
  , defaultJvmBackendConfig
  , dispatchBackends
  , emitJvmModuleArtifact
  , parseBackendKind
  , renderBackendDispatch
  , validateJvmBackendConfig
  )
import System.Exit (exitFailure)

-- | Assert a positive leg: print @<leg>-ok@, or @<leg>-FAILED@ and
-- exit nonzero.
check :: String -> Bool -> IO ()
check leg True = putStrLn (leg ++ "-ok")
check leg False = do
  putStrLn (leg ++ "-FAILED")
  exitFailure

-- | Assert a refusal leg: the value must be 'Left'.
checkLeft :: String -> Either String value -> IO ()
checkLeft leg result = case result of
  Left _ -> putStrLn (leg ++ "-ok")
  Right _ -> do
    putStrLn (leg ++ "-FAILED")
    exitFailure

-- | First golden class artifact.
artA :: JvmClassArtifact
artA =
  JvmClassArtifact
    { artifactPath = "com/acme/A.class"
    , artifactDigest = replicate 64 'a'
    }

-- | Second golden class artifact.
artB :: JvmClassArtifact
artB =
  JvmClassArtifact
    { artifactPath = "com/acme/B.class"
    , artifactDigest = replicate 64 '0'
    }

-- | Pinned manifest bytes for @[artA, artB]@ under the default
-- configuration: fixed header field order, sorted class rows.
expectedManifest :: String
expectedManifest =
  "jvm-module-manifest-version: 1\n"
    ++ "module: Main\n"
    ++ "backend: jvm\n"
    ++ "target-release: 25\n"
    ++ "strict-verify: true\n"
    ++ "class-count: 2\n"
    ++ "classes:\n"
    ++ "com/acme/A.class  "
    ++ replicate 64 'a'
    ++ "\n"
    ++ "com/acme/B.class  "
    ++ replicate 64 '0'
    ++ "\n"

-- | An invalid configuration: empty module name.
emptyModuleConfig :: JvmBackendConfig
emptyModuleConfig =
  JvmBackendConfig
    { jvmConfigBackend = JVM
    , jvmConfigModuleName = ""
    , jvmConfigTargetRelease = "25"
    , jvmConfigStrictVerify = True
    }

-- | An invalid configuration: leading-digit module name.
badModuleConfig :: JvmBackendConfig
badModuleConfig =
  JvmBackendConfig
    { jvmConfigBackend = JVM
    , jvmConfigModuleName = "9lives"
    , jvmConfigTargetRelease = "25"
    , jvmConfigStrictVerify = True
    }

-- | An invalid configuration: unpinned release.
badReleaseConfig :: JvmBackendConfig
badReleaseConfig =
  JvmBackendConfig
    { jvmConfigBackend = JVM
    , jvmConfigModuleName = "Main"
    , jvmConfigTargetRelease = "11"
    , jvmConfigStrictVerify = True
    }

-- | A cross-leg configuration: the native leg cannot drive @JVM@
-- emission.
nativeDrivenConfig :: JvmBackendConfig
nativeDrivenConfig =
  JvmBackendConfig
    { jvmConfigBackend = NCG
    , jvmConfigModuleName = "Main"
    , jvmConfigTargetRelease = "25"
    , jvmConfigStrictVerify = True
    }

-- | An invalid artifact: non-hex digest.
badDigestArtifact :: JvmClassArtifact
badDigestArtifact =
  JvmClassArtifact
    { artifactPath = "com/acme/A.class"
    , artifactDigest = "xyz"
    }

-- | An invalid artifact: non-class path with a valid digest.
nonClassArtifact :: JvmClassArtifact
nonClassArtifact =
  JvmClassArtifact
    { artifactPath = "com/acme/A.txt"
    , artifactDigest = replicate 64 'a'
    }

-- | An invalid artifact: parent reference escaping the archive.
parentArtifact :: JvmClassArtifact
parentArtifact =
  JvmClassArtifact
    { artifactPath = "../evil/A.class"
    , artifactDigest = replicate 64 'a'
    }

main :: IO ()
main = do
  mapM_
    putStrLn
    [ "backend-kind " ++ backendKindName leg ++ " " ++ backendKindTriple leg
        ++ " managed=" ++ show (backendKindIsManaged leg)
        ++ " subprocess=" ++ show (backendKindEmitsSubprocess leg)
        ++ " hadrian=" ++ show (backendUsesHadrian leg)
    | leg <- [NCG, LLVM, JVM, CLR, WasmGC]
    ]
  check
    "names-canonical"
    (map backendKindName [NCG, LLVM, JVM, CLR, WasmGC]
      == ["ncg", "llvm", "jvm", "clr", "wasmgc"])
  check
    "managed-legs"
    (map backendKindIsManaged [NCG, LLVM, JVM, CLR, WasmGC]
      == [False, False, True, True, True])
  check
    "in-process-legs"
    ( all
        (\leg -> not (backendKindEmitsSubprocess leg) && not (backendUsesHadrian leg))
        [NCG, LLVM, JVM, CLR, WasmGC]
    )
  let mixed = ["wasmgc", "jvm25", "ncg", "clr10", "llvm-phaseB"]
  check
    "dispatch-roundtrip"
    (dispatchBackends mixed == Right [NCG, LLVM, JVM, CLR, WasmGC])
  case dispatchBackends mixed of
    Left err -> do
      putStrLn ("dispatch-render-FAILED: " ++ err)
      exitFailure
    Right legs -> do
      putStr (renderBackendDispatch legs)
      check
        "dispatch-rerender-stable"
        (dispatchBackends (map backendKindName legs) == Right legs)
  check
    "default-config-valid"
    (validateJvmBackendConfig defaultJvmBackendConfig == Right defaultJvmBackendConfig)
  let forward = emitJvmModuleArtifact defaultJvmBackendConfig [artA, artB]
      reversed = emitJvmModuleArtifact defaultJvmBackendConfig [artB, artA]
  check "manifest-order-independent" (forward == reversed)
  case forward of
    Left err -> do
      putStrLn ("manifest-golden-FAILED: " ++ err)
      exitFailure
    Right text -> do
      putStr text
      check "manifest-golden" (text == expectedManifest)
  check
    "verify-accept"
    (checkJvmVerifyArgv ["-Xverify:all", "-jar", "app.jar"] == Right ())
  checkLeft
    "refuse-verify-none"
    (checkJvmVerifyArgv ["-Xverify:all", "-Xverify:none"])
  checkLeft "refuse-verify-lax" (checkJvmVerifyArgv ["-jar", "app.jar"])
  checkLeft "refuse-unknown-backend" (parseBackendKind "cobol")
  checkLeft "refuse-empty-item" (dispatchBackends ["jvm", ""])
  checkLeft "refuse-unknown-item" (dispatchBackends ["jvm", "cobol"])
  checkLeft "refuse-duplicate-backend" (dispatchBackends ["jvm", "jvm25"])
  checkLeft "refuse-empty-dispatch" (dispatchBackends [])
  checkLeft "refuse-empty-module" (validateJvmBackendConfig emptyModuleConfig)
  checkLeft "refuse-bad-module" (validateJvmBackendConfig badModuleConfig)
  checkLeft "refuse-bad-release" (validateJvmBackendConfig badReleaseConfig)
  checkLeft
    "refuse-non-jvm-backend"
    (emitJvmModuleArtifact nativeDrivenConfig [artA])
  checkLeft
    "refuse-empty-classes"
    (emitJvmModuleArtifact defaultJvmBackendConfig [])
  checkLeft
    "refuse-bad-digest"
    (emitJvmModuleArtifact defaultJvmBackendConfig [badDigestArtifact])
  checkLeft
    "refuse-non-class-path"
    (emitJvmModuleArtifact defaultJvmBackendConfig [nonClassArtifact])
  checkLeft
    "refuse-duplicate-path"
    (emitJvmModuleArtifact defaultJvmBackendConfig [artA, artA])
  checkLeft
    "refuse-parent-path"
    (emitJvmModuleArtifact defaultJvmBackendConfig [parentArtifact])
  putStrLn "ALL GREEN (25 legs)"
