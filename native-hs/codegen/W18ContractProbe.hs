-- SPDX-License-Identifier: Apache-2.0
-- | Wave 18 Track W18-2a contract probe: standalone assertions over
-- 'ModuleFastPathMethods' (kept on a classfile-writer-only include
-- path so it resolves uniquely). Built with
-- @ghc --make -Wall -Werror -inative-hs/codegen@ only.
--
-- Note [B3 W18 Probe Perf]
--  ~~~~~~~~~~~~~~~~~~~~~~~~~
--  Every assertion below is a constant-time single-pass check:
--  allowlist/descriptor equalities compare fixed short literals once,
--  and 'length' tallies run once over fixed shape lists. No list
--  is appended in a loop and no membership scan nests, so there is
--  no quadratic behavior to remove; the Note pins the single-pass
--  character of this probe next to its 'MstgR*N' and fast-path
--  siblings. Assertions and refusal behavior are unchanged.
--  See Note [B3 W18 Probe Perf].
module Main (main) where

import ModuleFastPathMethods
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

assert :: String -> Bool -> IO ()
assert label True = putStrLn ("PASS " ++ label)
assert label False = do
  hPutStrLn stderr ("FAIL " ++ label)
  exitFailure

main :: IO ()
main = do
  -- ApplyBootstrap allowlist and linkage.
  assert "apply-owner" (applyBootstrapOwner == "ghcjvm/rts/ApplyBootstrap")
  assert "allowlist-7"
    (allowedBootstraps
      == ["bootstrapVoid", "bootstrapRef", "bootstrapWord", "bootstrapRR", "bootstrapRW", "bootstrapWR", "bootstrapWW"])
  assert "linkage-desc"
    (bootstrapBsmDescriptor
      == "(Ljava/lang/invoke/MethodHandles$Lookup;Ljava/lang/String;Ljava/lang/invoke/MethodType;)Ljava/lang/invoke/CallSite;")
  assert "site-desc-word"
    (applySiteDescriptor "applyWord" == Just "(Lghcjvm/rts/Fiber;Ljava/lang/Object;J)I")
  assert "site-desc-void"
    (applySiteDescriptor "applyVoid" == Just "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I")
  assert "site-desc-unknown" (applySiteDescriptor "applyXYZ" == Nothing)
  assert "bootstrap-for" (bootstrapForApply "applyWW" == Just "bootstrapWW")
  assert "site-name" (applySiteName 1 1 == Just "applyWord")
  assert "site-name-bad" (applySiteName 4 0 == Nothing)
  assert "indy-sites-7" (length admittedIndySites == 7)
  assert "indy-kind" (refInvokeStaticKind == 6)
  -- ImportBootstrap linkage and coordinates (ADR 0012 §1c).
  assert "import-owner" (importBootstrapOwner == "ghcjvm/rts/ImportBootstrap")
  assert "import-method" (importBootstrapMethod == "bootstrap")
  assert "import-desc"
    (importBootstrapDescriptor
      == "(Ljava/lang/invoke/MethodHandles$Lookup;Ljava/lang/String;Ljava/lang/invoke/MethodType;Ljava/lang/String;Ljava/lang/String;Ljava/lang/String;I)Ljava/lang/invoke/CallSite;")
  assert "import-site" (importSiteName == "runDirect")
  assert "import-is" (isImportBootstrap "ghcjvm/rts/ImportBootstrap" "bootstrap")
  assert "import-is-apply" (not (isImportBootstrap "ghcjvm/rts/ApplyBootstrap" "bootstrap"))
  assert "import-is-name" (not (isImportBootstrap "ghcjvm/rts/ImportBootstrap" "bootstrapWord"))
  assert "import-ok"
    (importSiteOk "base" "GHC.Base" "map" 2 "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)I")
  assert "import-ok-arity0"
    (importSiteOk "base" "GHC.Base" "f" 0 "(Lghcjvm/rts/Fiber;)I")
  assert "import-bad-unit" (not (importSiteOk "" "GHC.Base" "map" 2 "(Lghcjvm/rts/Fiber;)I"))
  assert "import-bad-module" (not (importSiteOk "base" "" "map" 2 "(Lghcjvm/rts/Fiber;)I"))
  assert "import-bad-symbol" (not (importSiteOk "base" "GHC.Base" "" 2 "(Lghcjvm/rts/Fiber;)I"))
  assert "import-bad-arity" (not (importSiteOk "base" "GHC.Base" "map" (-1) "(Lghcjvm/rts/Fiber;)I"))
  assert "import-bad-desc" (not (importSiteOk "base" "GHC.Base" "map" 2 "(Lghcjvm/rts/Fiber;JJJJ)I"))
  assert "import-bad-void" (not (importSiteOk "base" "GHC.Base" "map" 2 "(Lghcjvm/rts/Fiber;)V"))
  assert "suffix-direct" (workerSuffix "b7$direct" == Just ("b7", "$direct"))
  assert "suffix-pure" (workerSuffix "b7$pure" == Just ("b7", "$pure"))
  assert "suffix-base" (workerSuffix "b7" == Just ("b7", ""))
  assert "suffix-bad" (workerSuffix "xyz" == Nothing)
  -- $direct shapes.
  assert "direct-shapes-10" (length runDirectShapes == 10)
  assert "direct-shape-30" (isDirectShape 3 0)
  assert "direct-shape-12" (isDirectShape 1 2)
  assert "direct-shape-00" (isDirectShape 0 0)
  assert "direct-shape-40" (not (isDirectShape 4 0))
  assert "direct-shape-22" (not (isDirectShape 2 2))
  assert "direct-desc"
    (directDescriptor 2 1 == "(Lghcjvm/rts/Fiber;JJLjava/lang/Object;)I")
  assert "direct-desc-ok" (isDirectDescriptor "(Lghcjvm/rts/Fiber;JJLjava/lang/Object;)I")
  assert "direct-desc-wide" (not (isDirectDescriptor "(Lghcjvm/rts/Fiber;JJJJ)I"))
  assert "direct-name" (directMethodName "b7" == "b7$direct")
  assert "direct-name-ok" (isDirectMethodName "b7$direct")
  assert "direct-name-base" (isBaseWorkerName "b7")
  assert "direct-name-bad" (not (isDirectMethodName "b7$pure"))
  assert "saturated-ok" (saturatedDirectOk "function" 2 1 2 1)
  assert "saturated-kind" (not (saturatedDirectOk "thunk" 2 1 2 1))
  assert "saturated-lanes" (not (saturatedDirectOk "function" 2 1 1 1))
  -- $pure clones.
  assert "pure-name" (pureMethodName "b7" == "b7$pure")
  assert "pure-name-ok" (isPureMethodName "b7$pure")
  assert "pure-word-desc"
    (pureWordDescriptor 2 1 == "(Lghcjvm/rts/Fiber;JJLjava/lang/Object;)J")
  assert "pure-desc-ok" (isPureDescriptor "(Lghcjvm/rts/Fiber;JJLjava/lang/Object;)J")
  assert "pure-desc-ref" (isPureDescriptor "(Lghcjvm/rts/Fiber;JLjava/lang/Object;)Ljava/lang/Object;")
  assert "pure-desc-wide"
    (not (isPureDescriptor "(Lghcjvm/rts/Fiber;JJJJJJJ)J"))
  assert "pure-sig" (isPureSignature ["INT", "WORD", "LIFTED"] "INT")
  assert "pure-sig-many" (not (isPureSignature (replicate 7 "INT") "INT"))
  assert "pure-sig-void" (not (isPureSignature ["INT"] "VOID"))
  -- Wave 23 multi-result $unboxed siblings.
  assert "suffix-unboxed" (workerSuffix "b7$unboxed" == Just ("b7", "$unboxed"))
  assert "unboxed-name" (unboxedMethodName "b7" == "b7$unboxed")
  assert "unboxed-name-ok" (isUnboxedMethodName "b7$unboxed")
  assert "unboxed-name-pure" (not (isUnboxedMethodName "b7$pure"))
  assert "unboxed-carriers" (length unboxedCarrierNames == 8)
  assert "unboxed-desc"
    (unboxedDescriptor ["INT", "WORD"] ["INT", "WORD"] False
      == Just "(Lghcjvm/rts/Fiber;JJ)Lghcjvm/rts/UnboxedRet$RetWW;")
  assert "unboxed-desc-guard"
    (unboxedDescriptor ["INT"] ["INT", "DOUBLE"] True
      == Just "(Lghcjvm/rts/Fiber;J[I)Lghcjvm/rts/UnboxedRet$RetWD;")
  assert "unboxed-desc-bad" (unboxedDescriptor ["INT"] ["INT"] False == Nothing)
  assert "unboxed-desc-ok"
    (isUnboxedDescriptor "(Lghcjvm/rts/Fiber;JJ)Lghcjvm/rts/UnboxedRet$RetWW;")
  assert "unboxed-desc-guard-ok"
    (isUnboxedDescriptor "(Lghcjvm/rts/Fiber;J[I)Lghcjvm/rts/UnboxedRet$RetWD;")
  assert "unboxed-desc-wide"
    (not (isUnboxedDescriptor "(Lghcjvm/rts/Fiber;JJJJJJJ)Lghcjvm/rts/UnboxedRet$RetWW;"))
  assert "unboxed-desc-base"
    (not (isUnboxedDescriptor "(Lghcjvm/rts/Fiber;JJ)Lghcjvm/rts/UnboxedRet;"))
  assert "unboxed-sig" (isUnboxedSignature ["INT", "LIFTED"] ["INT", "LIFTED"])
  assert "unboxed-sig-many" (not (isUnboxedSignature (replicate 7 "INT") ["INT", "INT"]))
  assert "unboxed-sig-single" (not (isUnboxedSignature ["INT"] ["INT"]))
  assert "unboxed-sig-float-res" (not (isUnboxedSignature ["FLOAT"] ["FLOAT", "FLOAT"]))
  -- Total primops.
  assert "total-add" (isTotalPrimop "+#")
  assert "total-unchecked" (isTotalPrimop "uncheckedShiftL#")
  assert "total-narrow" (isTotalPrimop "narrow32Word#")
  assert "total-not-div" (not (isTotalPrimop "divInt#"))
  assert "total-not-raise" (not (isTotalPrimop "raise#"))
  assert "partial-div" (isPartialPrimop "divInt#")
  assert "partial-quot" (isPartialPrimop "quotInt#")
  assert "partial-rem" (isPartialPrimop "remWord#")
  assert "partial-raise" (isPartialPrimop "raise#")
  assert "partial-tag" (isPartialPrimop "tagToEnum#")
  assert "partial-not-add" (not (isPartialPrimop "+#"))
  -- Tier-1 classification.
  assert "tier1-con"
    (classifyTier1Rhs ["x"] [] (RhsCon "Pair" [RhsLocalRef "x", RhsLit]) == Tier1Unbox)
  assert "tier1-self"
    (classifyTier1Rhs ["x"] ["x"] (RhsLocalRef "x") == Tier1Lazy "self-reference")
  assert "tier1-unproven"
    (classifyTier1Rhs [] [] (RhsLocalRef "q") == Tier1Lazy "unproven-selector")
  assert "tier1-prim"
    (classifyTier1Rhs ["a", "b"] [] (RhsPrim "+#" [RhsLocalRef "a", RhsLocalRef "b"]) == Tier1Unbox)
  assert "tier1-partial"
    (classifyTier1Rhs ["a", "b"] [] (RhsPrim "divInt#" [RhsLocalRef "a", RhsLocalRef "b"])
      == Tier1Lazy "partial-primop")
  assert "tier1-case"
    (classifyTier1Rhs ["s"] []
      (RhsCase (RhsLocalRef "s") [(0, RhsLit), (1, RhsLit)] (Just RhsLit)) == Tier1Unbox)
  assert "tier1-no-default"
    (classifyTier1Rhs ["s"] [] (RhsCase (RhsLocalRef "s") [(0, RhsLit)] Nothing)
      == Tier1Lazy "no-default")
  assert "tier1-other"
    (classifyTier1Rhs [] [] RhsOther == Tier1Lazy "non-total-shape")
  putStrLn "W18-CONTRACT-PROBE-DONE"
