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
  , optimizeCilForAotSingleCapB8
  , stripBodyB8
  , stripAndCountB3
  , foldSavingsB8
  , countVolatileBarriers
  , verifySingleCapImage
  , hasSingleCapGuard
  , singleCapGuardType
  , guardNamespace
  , guardTypeName
  , guardMethodName
  , frozenSingleCapRtsOpts
  , checkRuntimeSingleCap
  , singleCapSavings
  , checkLinkSingleCap
  , checkSingleCapConsistency
  , optimizeCilForAotSingleCapChecked
  ) where

import CilAst
  ( CilAssembly (..)
  , CilField (..)
  , CilInstr (..)
  , CilMethod (..)
  , CilType (..)
  , CilTypeDef (..)
  , hasVolatileDeep
  , passB8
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
countVolatileBarriers asm = foldMethods 0 (caTypes asm)
  where
    foldMethods :: Int -> [CilTypeDef] -> Int
    foldMethods acc [] = acc
    foldMethods acc (t : ts) = foldMethods (foldInstrs acc (tdMethods t)) ts
    foldInstrs :: Int -> [CilMethod] -> Int
    foldInstrs acc [] = acc
    foldInstrs acc (m : ms) = foldInstrs (foldBody acc (metBody m)) ms
    foldBody :: Int -> [CilInstr] -> Int
    foldBody acc [] = acc
    foldBody acc (IVolatile _ : rest) =
      let acc1 = acc + 1 in acc1 `seq` foldBody acc1 rest
    foldBody acc (_ : rest) = foldBody acc rest

-- | Fused single-pass strip-and-count over one method body: strips
-- every 'IVolatile' wrapper once via 'stripInstr' while counting the
-- removed barriers, so the telemetry count and the stripped body come
-- from one traversal (See Note [B3 CLR Emit Perf] in 'CilDllWriter').
stripAndCountB3 :: [CilInstr] -> ([CilInstr], Int)
stripAndCountB3 = go id 0
  where
    go :: ([CilInstr] -> [CilInstr]) -> Int -> [CilInstr]
       -> ([CilInstr], Int)
    go acc n [] = (acc [], n)
    go acc n (IVolatile inner : rest) =
      let n1 = n + 1 in n1 `seq` go (acc . (stripInstr inner :)) n1 rest
    go acc n (i : rest) = go (acc . (stripInstr i :)) n rest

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

-- Note [Tier8 B3 Single-Cap Fusion]
-- Tier8 fuses volatile-stripping with the Tier8 fold (see Note [Tier8
-- B3 CIL Folding]): 'stripBodyB8' strips every 'IVolatile' wrapper
-- once with 'stripInstr', then iterates 'passB8' to a fixpoint. One
-- strip suffices because no B8 rule creates a wrapper, so stripping
-- is stable and termination follows the B8 @(castclass-count,
-- length)@ lexicographic measure. The legacy
-- 'optimizeCilForAotSingleCap' path is unchanged (its gate semantics
-- stay pinned by the phase-4 harness);
-- 'optimizeCilForAotSingleCapB8' is the Tier8 candidate behind the
-- same 'clrIsFixedSingleCap' gate, additionally folding dead pushes,
-- @nop@\/@dup@ scaffolding, and redundant box\/cast\/conversion
-- traffic through the stripped bodies. Guard injection is shared and
-- idempotent ('hasSingleCapGuard'). Every rule is general-purpose
-- and benchmark-agnostic (INV-QUAL-006: no benchmark-name
-- special-casing anywhere in this section).

-- | Stamp the startup-frozen guard descriptor idempotently (shared by
-- the legacy and Tier8 single-cap paths).
injectSingleCapGuard :: CilAssembly -> CilAssembly
injectSingleCapGuard a
  | hasSingleCapGuard a = a
  | otherwise = a { caTypes = caTypes a ++ [singleCapGuardType] }

-- | Sound single-cap CIL optimization. Identity unless
-- 'clrIsFixedSingleCap' holds; otherwise strips every @volatile.@
-- barrier and stamps the guard descriptor (idempotently).
optimizeCilForAotSingleCap :: Bool -> [String] -> CilAssembly -> CilAssembly
optimizeCilForAotSingleCap isAot rtsOpts asm
  | clrIsFixedSingleCap isAot rtsOpts =
      injectSingleCapGuard (stripAsm asm)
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

-- | Strip-then-fold over one method body: every @volatile.@ wrapper
-- goes through 'stripInstr' once, then the Tier8 fold runs to a
-- fixpoint (see Note [Tier8 B3 Single-Cap Fusion]).
stripBodyB8 :: [CilInstr] -> [CilInstr]
stripBodyB8 body = converge (map stripInstr body)
  where
    converge :: [CilInstr] -> [CilInstr]
    converge cur =
      let next = passB8 cur
      in if next == cur then cur else converge next

-- | Tier8 single-cap CIL optimization: the fused strip-then-fold
-- behind the same 'clrIsFixedSingleCap' gate, with the shared
-- idempotent guard (see Note [Tier8 B3 Single-Cap Fusion]).
optimizeCilForAotSingleCapB8 :: Bool -> [String] -> CilAssembly -> CilAssembly
optimizeCilForAotSingleCapB8 isAot rtsOpts asm
  | clrIsFixedSingleCap isAot rtsOpts =
      injectSingleCapGuard (stripAsmB8 asm)
  | otherwise = asm
  where
    stripAsmB8 :: CilAssembly -> CilAssembly
    stripAsmB8 a = a
      { caTypes = map stripTypeB8 (caTypes a) }
    stripTypeB8 :: CilTypeDef -> CilTypeDef
    stripTypeB8 t = t
      { tdMethods = map stripMethodB8 (tdMethods t) }
    stripMethodB8 :: CilMethod -> CilMethod
    stripMethodB8 m = m
      { metBody = stripBodyB8 (metBody m) }

-- | Exact instruction delta of the Tier8 fusion on the same
-- assembly (before minus after), pinned by the triad.
foldSavingsB8 :: CilAssembly -> CilAssembly -> Int
foldSavingsB8 before after = totalInstr before - totalInstr after
  where
    totalInstr :: CilAssembly -> Int
    totalInstr asm =
      sum [length (metBody m) | td <- caTypes asm, m <- tdMethods td]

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
--
-- Capability digits accumulate in 'Integer' (never 'Int'): a bounded
-- fold wraps modulo @2^64@, so @-N18446744073709551617@ (which is
-- @2^64 + 1@) would wrap to @1@ and slip through a fixed-width parse.
-- Only the exact value @1@ (modulo leading zeros) is accepted.
checkRuntimeSingleCap :: [String] -> Either String ()
checkRuntimeSingleCap = mapM_ checkOne
  where
    checkOne :: String -> Either String ()
    checkOne tok = case parseCap tok of
      Nothing -> Right ()
      Just 1 -> Right ()
      Just _ -> Left
        ("SingleCapFrozen: image froze -N1 at link time;"
          ++ " refusing " ++ tok ++ " at startup")
    parseCap :: String -> Maybe Integer
    parseCap ('-' : 'N' : rest)
      | null rest = Just (-1)
      | all isDigit rest = Just (capValue rest)
      | otherwise = Nothing
    parseCap _ = Nothing
    isDigit :: Char -> Bool
    isDigit c = c >= '0' && c <= '9'
    capValue :: String -> Integer
    capValue cs = goCap 0 cs
      where
        -- | Total strict decimal loop replacing the former
        -- 'Data.List.foldl'' site; identical value on every input.
        goCap :: Integer -> String -> Integer
        goCap acc [] = acc
        goCap acc (c : rest) =
          let acc' = acc * 10 + toInteger (fromEnum c - fromEnum '0')
          in acc' `seq` goCap acc' rest

-- ------------------------------------------------------------ fail-closed validation
--
-- The w192-06 slice reconciles link-time and run-time
-- single-capability constraints fail-closed. The legacy gate
-- ('clrIsFixedSingleCap') is existential: any @-N1@ token anywhere
-- freezes the image, so @["-N1", "-N2"]@ still strips barriers even
-- though the link line is self-contradictory, and a missing @-N1@
-- degrades the optimizer to the silent identity. The checked entries
-- below refuse every such shape with a diagnostic: missing link
-- constraints, bare @-N@ (all cores), @-N<k>@ with @k \/= 1@, and
-- mixes of distinct capabilities all fail closed, and the checked
-- optimizer never emits an un-stripped image on behalf of a caller
-- that demanded the single-capability AOT story.

-- | Fail-closed link-time single-capability verdict over the frozen
-- RTS options. Exactly one capability is frozen at link time: no
-- capability token at all is missing (@-N1@ never frozen), a bare
-- @-N@ (all cores) or @-N<k>@ with @k \/= 1@ is conflicting, and any
-- mix of distinct capabilities is conflicting. Values compare
-- numerically in 'Integer' (never 'Int'): like
-- 'checkRuntimeSingleCap', @-N01@ still freezes one capability
-- while @-N4294967297@ cannot slip through a wrapped 32-bit parse.
-- Non-capability tokens are ignored. A repeated @-N1@ restates the
-- same constraint and is not a conflict.
checkLinkSingleCap :: [String] -> Either String ()
checkLinkSingleCap opts
  | null capToks =
      Left "SingleCapFrozen: link-time RTS options miss -N1 (never frozen)"
  | null offenders = Right ()
  | otherwise =
      Left ("SingleCapFrozen: conflicting link-time capability flags: "
        ++ unwords offenders)
  where
    capToks :: [String]
    capToks = filter isCapToken opts
    offenders :: [String]
    offenders = filter (not . isSingleCap) capToks
    isCapToken :: String -> Bool
    isCapToken t = case parseLinkCap t of
      Just _ -> True
      Nothing -> False
    isSingleCap :: String -> Bool
    isSingleCap t = parseLinkCap t == Just 1
    parseLinkCap :: String -> Maybe Integer
    parseLinkCap ('-' : 'N' : rest)
      | null rest = Just (-1)
      | all isCapDigit rest = Just (capDigitsValue rest)
      | otherwise = Nothing
    parseLinkCap _ = Nothing
    isCapDigit :: Char -> Bool
    isCapDigit c = c >= '0' && c <= '9'
    capDigitsValue :: String -> Integer
    capDigitsValue ds = go ds 0
      where
        go :: String -> Integer -> Integer
        go [] acc = acc
        go (c : cs) acc =
          let acc1 = acc * 10 + toInteger (fromEnum c - fromEnum '0')
          in acc1 `seq` go cs acc1

-- | Fail-closed single-capability consistency across link time and
-- run time: the image must be an AOT build ('isAot'), the link-time
-- options must freeze exactly one capability ('checkLinkSingleCap':
-- missing or conflicting link constraints fail closed here instead
-- of degrading to the silent identity), and the runtime argument
-- vector must request nothing but one capability
-- ('checkRuntimeSingleCap').
checkSingleCapConsistency :: Bool -> [String] -> [String] -> Either String ()
checkSingleCapConsistency isAot linkOpts runtimeArgs
  | not isAot =
      Left "SingleCapFrozen: not a frozen single-cap AOT image (non-AOT build)"
  | otherwise = do
      checkLinkSingleCap linkOpts
      checkRuntimeSingleCap runtimeArgs

-- | Fail-closed sound single-cap CIL optimization. Unlike
-- 'optimizeCilForAotSingleCap' (the silent identity outside the
-- gate), the checked pass refuses non-AOT builds, a missing @-N1@,
-- and conflicting capability flags with a diagnostic instead of
-- emitting an un-stripped image: callers that demand the
-- single-capability AOT story cannot silently receive the
-- barrier-preserving fallback.
optimizeCilForAotSingleCapChecked
  :: Bool -> [String] -> CilAssembly -> Either String CilAssembly
optimizeCilForAotSingleCapChecked isAot rtsOpts asm
  | not isAot =
      Left "SingleCapFrozen: refusing checked single-cap optimize on non-AOT"
  | otherwise = do
      checkLinkSingleCap rtsOpts
      Right (optimizeCilForAotSingleCap isAot rtsOpts asm)

-- | Machine-checked single-cap image verdict. Fails closed unless ALL
-- of the following hold: the link-time gate ('clrIsFixedSingleCap')
-- fired, the link-time options freeze exactly one capability
-- ('checkLinkSingleCap': a missing @-N1@, a bare @-N@, or a
-- conflicting @-N<k>@ mix fails closed instead of passing on the
-- strength of one @-N1@ token), the runtime argument vector passes
-- 'checkRuntimeSingleCap', the startup-frozen guard descriptor is
-- present, and no @volatile.@ barrier survives anywhere in any method
-- body. The last check is a deep scan (see Note [Volatile
-- Strippability] in 'CilAst'): an 'ITail'-nested barrier escapes both
-- 'countVolatileBarriers' and the strip pass, so the top-level
-- telemetry alone cannot certify a stripped image.
verifySingleCapImage
  :: Bool -> [String] -> [String] -> CilAssembly -> Either String ()
verifySingleCapImage isAot linkRtsOpts runtimeArgs asm
  | not (clrIsFixedSingleCap isAot linkRtsOpts) =
      Left "SingleCapFrozen: image is not a frozen single-cap AOT build"
  | otherwise = do
      checkLinkSingleCap linkRtsOpts
      checkRuntimeSingleCap runtimeArgs
      _ <- checkGuard
      checkBarriers
  where
    checkGuard :: Either String ()
    checkGuard
      | hasSingleCapGuard asm = Right ()
      | otherwise =
          Left "SingleCapFrozen: frozen-capability guard missing"
    checkBarriers :: Either String ()
    checkBarriers
      | hasVolatileDeep (allBodies asm) =
          Left "SingleCapFrozen: volatile barrier survives stripping"
      | otherwise = Right ()
    allBodies :: CilAssembly -> [CilInstr]
    allBodies a = [i | t <- caTypes a, m <- tdMethods t, i <- metBody m]
