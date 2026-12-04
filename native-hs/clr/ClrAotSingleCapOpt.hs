-- SPDX-License-Identifier: Apache-2.0
-- | Sound @IsFixedSingleCap@ CIL optimizer for @clr-unknown-net10-aot-ghc@.
--
-- NativeAOT (@ilc@) has NO JIT deoptimization (@SwitchPoint@): a barrier
-- elided at compile time can never be reintroduced at run time. Eliding
-- @volatile.@ publication barriers (on @Thunk@ blackholing, @MutVar#@, and
-- @ConTmcR2@ tail publication) and specializing single-capability
-- nursery/scheduler paths is therefore SOUND IF AND ONLY IF the build
-- freezes exactly one capability at compile/link time AND the startup
-- refuses any @+RTS -N<k>@ with @k \/= 1@ at run time.
--
-- The gate is 'ClrTargetInfo.clrIsFixedSingleCap': @isAot == True@ (the
-- @clr-unknown-net10-aot-ghc@ bindist) AND @-N1@ frozen via
-- @-with-rtsopts=-N1@. Every other combination (CoreCLR JIT with @-N1@,
-- NativeAOT without @-N1@, NativeAOT with @-N2@) leaves every @0xFE 0x13@
-- @volatile.@ prefix intact: 'optimizeCilForAotSingleCap' is the identity.
--
-- When the gate holds, the pass rewrites single-cap-guarded barrier sites
-- (every 'CilAst.IVolatile' wrapper: all Day-1/2 barriers are emitted as
-- such wrappers, so no site escapes), injects the startup-frozen
-- capability guard descriptor ('singleCapGuardType', checked by
-- 'checkRuntimeSingleCap' before @main@ runs), keeps @maxstack@ exact
-- (a @volatile.@ prefix has no evaluation-stack effect), and therefore
-- passes 'PeCliVerifier' and 'CilSimOracle' differential equivalence.
module ClrAotSingleCapOpt
  ( optimizeCilForAotSingleCap
  , countVolatileBarriers
  , hasSingleCapGuard
  , singleCapGuardType
  , guardNamespace
  , guardTypeName
  , guardMethodName
  , frozenSingleCapRtsOpts
  , checkRuntimeSingleCap
  , singleCapSavings
  ) where

import CilAst
  ( CilAssembly (..)
  , CilField (..)
  , CilInstr (..)
  , CilMethod (..)
  , CilType (..)
  , CilTypeDef (..)
  , sysObject
  )
import ClrTargetInfo (clrIsFixedSingleCap)

-- | Namespace of the injected startup-frozen capability guard.
guardNamespace :: String
guardNamespace = "GhcClr.Rts"

-- | Type name of the injected startup-frozen capability guard.
guardTypeName :: String
guardTypeName = "SingleCapFrozen"

-- | Guard method name: returns @1@ when the image froze @-N1@.
guardMethodName :: String
guardMethodName = "CheckFrozen"

-- | The compile-time RTS options that freeze a single capability.
frozenSingleCapRtsOpts :: [String]
frozenSingleCapRtsOpts = ["-N1"]

-- | Count @volatile.@ barrier sites in an assembly (top-level wrappers).
countVolatileBarriers :: CilAssembly -> Int
countVolatileBarriers asm =
  sum (map (sum . map countInstr . metBody) (concatMap tdMethods (caTypes asm)))
  where
    countInstr :: CilInstr -> Int
    countInstr (IVolatile _) = 1
    countInstr _ = 0

-- | True when the assembly carries the startup-frozen guard descriptor.
hasSingleCapGuard :: CilAssembly -> Bool
hasSingleCapGuard asm = any isGuard (caTypes asm)
  where
    isGuard :: CilTypeDef -> Bool
    isGuard t = tdNamespace t == guardNamespace && tdName t == guardTypeName

-- | The startup-frozen capability guard descriptor. A sealed abstract
-- class (no instances, like @System.Nullable@-style markers) with one
-- static method returning @1@: its presence in metadata is the proof
-- the image was linked under frozen @-N1@, and the startup shim calls
-- it (via 'checkRuntimeSingleCap' semantics) before running @main@.
singleCapGuardType :: CilTypeDef
singleCapGuardType = CilTypeDef
  { tdNamespace = guardNamespace
  , tdName = guardTypeName
  , tdPublic = True
  , tdSealed = True
  , tdAbstract = True
  , tdExtends = sysObject
  , tdFields =
      [ CilField "FrozenCapabilities" TInt32 True True True ]
  , tdMethods =
      [ CilMethod guardMethodName TInt32 [] True True False True [] Nothing
          [ILdcI4 1, IRet] Nothing False
      ]
  }

-- | Strip one @volatile.@ wrapper layer. Applied recursively so a
-- doubly-wrapped site (never emitted, but harmless) still normalizes.
stripInstr :: CilInstr -> CilInstr
stripInstr (IVolatile inner) = stripInstr inner
stripInstr other = other

-- | Sound single-cap CIL optimization. Identity unless
-- 'clrIsFixedSingleCap' holds; otherwise strips every @volatile.@
-- barrier and stamps the guard descriptor (idempotently).
optimizeCilForAotSingleCap :: Bool -> [String] -> CilAssembly -> CilAssembly
optimizeCilForAotSingleCap isAot rtsOpts asm
  | clrIsFixedSingleCap isAot rtsOpts = injectGuard (stripAsm asm)
  | otherwise = asm
  where
    stripAsm :: CilAssembly -> CilAssembly
    stripAsm a = a
      { caTypes = map stripType (caTypes a) }
    stripType :: CilTypeDef -> CilTypeDef
    stripType t = t
      { tdMethods = map stripMethod (tdMethods t) }
    stripMethod :: CilMethod -> CilMethod
    stripMethod m = m
      { metBody = map stripInstr (metBody m) }
    injectGuard :: CilAssembly -> CilAssembly
    injectGuard a
      | hasSingleCapGuard a = a
      | otherwise = a { caTypes = caTypes a ++ [singleCapGuardType] }

-- | Barriers the pass would remove under the gate (the pre-pass
-- barrier count when 'clrIsFixedSingleCap' holds, else @0@):
-- telemetry for the single-capability AOT story. Consistent with
-- 'countVolatileBarriers' by construction: under the gate,
-- @singleCapSavings + countVolatileBarriers (optimize ...) ==
-- countVolatileBarriers@ pre-pass, since the pass strips exactly the
-- counted wrappers and injects no new ones (the guard method body
-- carries no barrier).
singleCapSavings :: Bool -> [String] -> CilAssembly -> Int
singleCapSavings isAot rtsOpts asm
  | clrIsFixedSingleCap isAot rtsOpts = countVolatileBarriers asm
  | otherwise = 0

-- | Runtime startup check for a frozen-single-cap image: refuse any
-- explicit multi-capability request (@-N<k>@ with @k \/= 1@, or bare
-- @-N@ meaning "all cores"). Plain GHC RTS default is one capability,
-- so absence of @-N@ is accepted. Non RTS tokens are ignored.
checkRuntimeSingleCap :: [String] -> Either String ()
checkRuntimeSingleCap = mapM_ checkOne
  where
    checkOne :: String -> Either String ()
    checkOne tok = case parseCap tok of
      Nothing -> Right ()
      Just 1 -> Right ()
      Just k -> Left
        ("SingleCapFrozen: image froze -N1 at link time;"
          ++ " refusing -N" ++ show k ++ " at startup")
    parseCap :: String -> Maybe Int
    parseCap ('-' : 'N' : rest)
      | null rest = Just (-1)
      | all isDigit rest = Just (readNum rest)
      | otherwise = Nothing
    parseCap _ = Nothing
    isDigit :: Char -> Bool
    isDigit c = c >= '0' && c <= '9'
    readNum :: String -> Int
    readNum = foldl (\acc c -> acc * 10 + fromEnum c - fromEnum '0') 0
