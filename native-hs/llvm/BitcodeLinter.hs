-- SPDX-License-Identifier: Apache-2.0
-- | SSA scope/dominance and structural lint for 'LlvmModule' bitcode ASTs.
--
-- 'lintModule' checks one module and reports every violation as
-- 'LintIssue': value scoping (out-of-range 'ValArg', out-of-range
-- 'ValTmp', unknown 'ValGlobal', including 'ConstGlobalAddr' payloads),
-- standard CFG dominance for 'ValTmp' uses (entry is the head block;
-- successors come from block terminators; a non-phi use must be
-- defined earlier in the same block or in a block strictly dominating
-- the use block, and each phi incoming arm must be valid at the end of
-- its predecessor block), unknown branch/phi labels, missing or
-- misplaced block terminators, direct-call prototype mismatches against
-- known module functions (the vararg flag is ignored: 'LlvmFunc' has no
-- vararg marker, so a vararg call type with matching return and fixed
-- parameters is the only encoding of a vararg call), spurious
-- pointer/integer casts (instruction and global-init level, mirroring
-- 'LlvmIrQualityAudit'), and malformed shapes the optimizer pipeline
-- cannot repair (non-constant or out-of-range struct-step
-- @getelementptr@ indices, indices past a scalar element type, empty
-- @phi@s, duplicate @switch@ cases, duplicate block names, empty or
-- NUL-bearing symbol names, invalid alignments, misplaced or
-- duplicate-predecessor @phi@s, and illegal cast shapes (wrong
-- widening\/narrowing direction, float-kind or bitcast width
-- mismatch), illegal overflow-flag shapes (@nsw@\\/@nuw@ off
-- add\\/sub\\/mul\\/shl, @exact@ off div\\/rem\\/shifts, duplicates) and
-- @musttail@ sites that are not penultimate carrying @ret@s in the
-- caller's convention with the caller's exact prototype (W286),
-- whose carrying @ret@ disagrees with the call's result lane
-- (@ret void@ after a non-void call, a valued @ret@ after a
-- @void@ call, or a @ret@ type other than the call's return type;
-- W289), the optional single-bitcast lane (the bitcast must consume
-- the call result, land on the call's return type, and be what the
-- @ret@ carries; the @ret@ must carry the call result itself, never
-- a same-typed argument or earlier temporary; W291), and negative
-- @CCOther@ calling-convention ids on a
-- function or call (mirroring the writer's emission bound), which
-- fail closed as 'LintMalformed' instead of passing silent garbage
-- downstream, duplicate module-level symbol names across functions,
-- globals and aliases (W296, See Note [W296 Symbol Uniqueness] in
-- 'MstgToLlvm'), and operand-type lanes (W293, See Note [W293
-- Operand-Type Lanes]): @ret@ vs the function's return lane, call
-- arity/argument types vs its own prototype, phi incoming types,
-- @condbr@ @i1@ conditions, and @binop@\/@icmp@\/@fcmp@ operand types.
--
-- Remote build (GHC 9.14; execute on the remote host, never locally here):
--
-- @
-- GHC=/nix/store/yvg3dxx4hl7dn6r4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc
-- $GHC -O1 -Wall -Werror -inative-hs/llvm \
--   -c native-hs/llvm/BitcodeLinter.hs \
--   -outputdir /tmp/wt-llvm-bc-pipe-build
-- @
--
-- The @-inative-hs/llvm@ include supplies 'LlvmCastEliminator',
-- whose 'instResultTypeOf'/'producesResult' classifiers this linter
-- reuses so redundant-cast detection agrees with the quality audit.
module BitcodeLinter
  ( LintIssue (..)
  , lintModule
  ) where

import LlvmBitcodeAst
import LlvmCastEliminator (constTypeOf, instResultTypeOf, producesResult)
import MstgToLlvm (duplicateModuleSymbols)

import Data.Array (Array, accumArray, bounds, inRange, listArray, (//), (!))
import Data.Bits ((.&.))
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Set (Set)
import qualified Data.Set as Set

-- ---------------------------------------------------------------------------
-- * Issues
-- ---------------------------------------------------------------------------

-- | One lint violation. The first field names the holder: the function
-- name, or @"\@global:name"@ for a module global initializer.
data LintIssue
  = LintScopeViolation !String !String
    -- ^ holder, detail: out-of-range argument\/temporary, use before
    -- definition, use without dominance, or unknown global reference
  | LintUnknownLabel !String !String
    -- ^ function, unknown branch\/switch\/phi-predecessor label
  | LintBadTerminator !String !String
    -- ^ function, block detail: empty block, missing terminator, or a
    -- terminator before the end of the block
  | LintCallMismatch !String !String
    -- ^ caller function, detail (@callee: expected ... got ...@)
  | LintSpuriousCast !String !String
    -- ^ holder, detail: @ptrtoint@, @inttoptr@, redundant
    -- pointer-to-pointer @bitcast@, or laundering constants
  | LintMalformed !String !String
    -- ^ holder, detail: malformed shape the optimizer cannot repair
    -- (bad @getelementptr@ struct-step index, index past a scalar
    -- element type, empty @phi@, duplicate @switch@ case, duplicate
    -- block name, empty or NUL-bearing symbol name, invalid alignment)
  deriving (Eq, Show)

-- | Lint one module. The empty list means lint-clean.
lintModule :: LlvmModule -> [LintIssue]
lintModule m =
  concatMap (lintFunc fnMap syms funcNames) (modFuncs m)
    ++ concatMap (lintGlobal syms) (modGlobals m)
    ++ nameIssues
    ++ dupSymbolIssues
  where
    fnMap :: Map String LlvmFunc
    fnMap = Map.fromList [(funName f, f) | f <- modFuncs m]
    funcNames :: Set String
    funcNames = Map.keysSet fnMap
    syms :: Set String
    syms = Set.fromList
      (map funName (modFuncs m)
        ++ map globName (modGlobals m)
        ++ map aliasName (modAliases m))
    -- Empty or NUL-bearing symbol names fail closed: empty names
    -- collide with the writer's interned partition marker and NUL
    -- bytes corrupt its NUL-free string-table blob, so neither may
    -- reach emission. Alias holders use the same '@'-qualified shape
    -- as globals.
    nameIssues :: [LintIssue]
    nameIssues =
      [ LintMalformed holder detail
      | (holder, n) <- [("@global:" ++ globName g, globName g)
                       | g <- modGlobals m]
          ++ [(funName f, funName f) | f <- modFuncs m]
          ++ [("@alias:" ++ aliasName a, aliasName a)
             | a <- modAliases m]
      , detail <- nameDetail n
      ]
    nameDetail :: String -> [String]
    nameDetail n
      | null n        = ["empty symbol name"]
      | '\0' `elem` n = ["null byte in symbol name: " ++ show n]
      | otherwise     = []
    -- One name, one definition (See Note [W296 Symbol Uniqueness]
    -- in 'MstgToLlvm'): functions, globals and aliases share the
    -- module symbol table, so a name bound twice -- in any mixture
    -- of kinds, declaration or definition -- fails closed here
    -- instead of collapsing silently in 'fnMap'/'syms' above and
    -- reaching the writer as a duplicate definition.
    dupSymbolIssues :: [LintIssue]
    dupSymbolIssues =
      [ LintMalformed ("@symbol:" ++ n)
          ("W296 linter: duplicate module symbol: " ++ show n)
      | n <- duplicateModuleSymbols m ]

-- ---------------------------------------------------------------------------
-- * Per-function lint
-- ---------------------------------------------------------------------------

-- | Negative 'CCOther' ids carried by one convention, if any
-- (top-level so both the per-function 'where' call-site scan and
-- the declaration check in 'lintFunc' share one total classifier;
-- see the W289 note on call-site bounds below).
ccOtherNegative :: CallConv -> [Int]
ccOtherNegative cc = case cc of
  CCOther n
    | n < 0 -> [n]
    | otherwise -> []
  CCC -> []
  CCFast -> []
  CCGhc -> []
  CCTail -> []

-- | Refuse a negative 'CCOther' convention id on one function
-- (W289): the writer refuses it at emission, so even a bodiless
-- declaration spelling one must not lint clean.
lintCcBad :: String -> CallConv -> [LintIssue]
lintCcBad fname cc =
  [ LintMalformed fname
      ("W289 linter: calling convention out of range: " ++ show n)
  | n <- ccOtherNegative cc ]

-- | Lint one function body. Declarations (no body) are trivially
-- clean apart from the convention-id bound above.
lintFunc :: Map String LlvmFunc -> Set String -> Set String -> LlvmFunc
         -> [LintIssue]
lintFunc fnMap syms funcNames f = lintCcBad (funName f) (funCallConv f) ++ case funBody f of
  Nothing -> []
  Just blocks ->
    concatMap (checkTerm fname) blocks
      ++ [LintUnknownLabel fname lab | lab <- Set.toList unknownLabs]
      ++ checkAllBlocks (zip [0 ..] blocks)
      ++ protoIssues
      ++ callCcIssues
      ++ tailIssues
      ++ concatMap checkInstCasts flat
      ++ concatMap checkStructural flat
      ++ dupBlockIssues
      ++ phiIssues
      ++ alignIssues
      ++ laneIssues
    where
      fname :: String
      fname = funName f
      flat :: [LlvmInst]
      flat = concatMap blockInsts blocks
      blkIndex :: Map String Int
      blkIndex = Map.fromList (zip (map blockName blocks) [0 ..])
      unknownLabs :: Set String
      unknownLabs =
        Set.difference (usedLabels blocks) (Set.fromList (map blockName blocks))
      nargs :: Int
      nargs = length (funParams f)
      argTys :: Map Int LlvmType
      argTys = Map.fromList (zip [0 ..] (map fst (funParams f)))
      poss :: [[Maybe Int]]
      poss = assignPos (map blockInsts blocks)
      instTys :: Map Int LlvmType
      instTys =
        buildTypes (map fst (funParams f)) funcNames flat (concat poss)
      defSite :: Map Int (Int, Int)
      defSite = defSiteOf poss
      doms :: Array Int (Set Int)
      doms = dominators (length blocks) (predLists blocks blkIndex)
      -- Total dominator lookup (see Note [B3 array dominators]): the
      -- index always ranges over block indices, and the empty-set
      -- default only fires on an unreachable internal mismatch
      -- (reported downstream, never a crash).
      domSet :: Int -> Set Int
      domSet i
        | inRange (bounds doms) i = doms ! i
        | otherwise = Set.empty
      protoIssues :: [LintIssue]
      protoIssues =
        [ LintCallMismatch fname detail
        | blk <- blocks
        , ICall _ cc ty (ValGlobal callee) _ _ <- blockInsts blk
        , detail <- checkProto callee cc ty
        ]
      -- | Direct calls to known module functions must agree on the call
      -- type and convention (mirroring the quality audit; calls to
      -- undeclared symbols are out of scope here but ARE scope-checked
      -- as unknown globals elsewhere). 'LlvmFunc' carries no vararg
      -- marker, so a vararg call type with matching return and fixed
      -- parameters is the only encoding of a vararg call and is
      -- accepted; any other return or parameter mismatch is reported.
      checkProto :: String -> CallConv -> LlvmType -> [String]
      checkProto callee cc ty = case Map.lookup callee fnMap of
        Just target
          | cc /= funCallConv target ->
              ["callee " ++ callee ++ ": callconv " ++ show cc
                ++ " /= " ++ show (funCallConv target)]
          | ty /= TyFun (funRetType target)
                        (map fst (funParams target)) False
            && ty /= TyFun (funRetType target)
                           (map fst (funParams target)) True ->
              ["callee " ++ callee ++ ": call type " ++ show ty
                ++ " /= "
                ++ show (TyFun (funRetType target)
                               (map fst (funParams target)) False)]
          | otherwise -> []
        Nothing -> []
      -- | Calling-convention id bounds (W289): the writer refuses
      -- a negative 'CCOther' id at emission ('encCC'), so a module
      -- spelling one on a declaration, a definition, or a call site
      -- can never re-thaw; refuse it here as malformed instead.
      -- Declarations are checked too: 'funBody' being 'Nothing'
      -- must not smuggle an unencodable convention past the lint.
      callCcIssues :: [LintIssue]
      callCcIssues =
        [ LintMalformed fname
            ("W289 linter: calling convention out of range: " ++ show n)
        | blk <- blocks
        , ICall _ cc _ _ _ _ <- blockInsts blk
        , n <- ccOtherNegative cc ]
      -- | Overflow-flag legality (See Note [Fast Integer Flags
      -- Discipline] in 'MstgToLlvm'): LLVM admits @nsw@\\/@nuw@ only
      -- on add\\/sub\\/mul\\/shl and @exact@ only on div\\/rem\\/shifts,
      -- never duplicated. Shapes the verifier rejects must not pass
      -- the linter silently.
      flagIssues :: Binop -> [OverflowFlag] -> [LintIssue]
      flagIssues op flags = concat
        [ [LintMalformed fname ("duplicate overflow flag: " ++ show fl)]
        | fl <- [NoUnsignedWrap, NoSignedWrap, Exact]
        , length (filter (== fl) flags) > 1
        ]
        ++ [ LintMalformed fname
               ("overflow flag " ++ show fl ++ " illegal on " ++ show op)
           | fl <- flags
           , not (flagLegal fl op)
           ]
      flagLegal :: OverflowFlag -> Binop -> Bool
      flagLegal Exact op =
        op `elem` [BSDiv, BUDiv, BSRem, BURem, BShl, BAShr, BLShr]
      flagLegal _ op = op `elem` [BAdd, BSub, BMul, BShl]
      -- | Strict-tail discipline (W286): a @musttail@ call must sit
      -- penultimately before the @ret@ that carries its result, use
      -- the caller's own convention, and spell the caller's exact
      -- (non-variadic) prototype -- the three facts the LLVM
      -- verifier demands of a guaranteed tail call. Anything else
      -- refuses here, before encoding.
      --
      -- Note [W289 Musttail Ret-Lane Discipline]: the carrying
      -- terminator must also agree with the call's result lane --
      -- a @void@ call is carried by @ret void@ ('IRet Nothing'),
      -- never a valued @ret@, and a non-void call is carried only
      -- by a @ret@ whose type is the call's return type. The
      -- pre-W289 check accepted any @IRet (Just _)@, so a fastcc
      -- worker returning @i32@ through an @i64@ frame (or a valued
      -- @ret@ after a @void@ call) linted clean and failed only
      -- at the external verifier, while a correct @void@ musttail
      -- pair was spuriously refused. This mirrors
      -- 'carriesRet' in 'MstgToLlvm' (See Note [W289 Musttail
      -- Void and Ret-Type Discipline] there).
      tailIssues :: [LintIssue]
      tailIssues =
        [ LintMalformed fname detail
        | (blk, rids) <- zip blocks poss
        , (inst, mrid, nxt, nxt2) <- instTriples rids (blockInsts blk)
        , ICall TailMustTail cc ty _ _ _ <- [inst]
        , detail <- musttailDetail cc ty mrid nxt nxt2
        ]
      -- | Each instruction with its result index ('poss' row) and the
      -- two successors in its block (W291): the musttail lane check
      -- needs the second successor for the optional-bitcast shape.
      instTriples :: [Maybe Int] -> [LlvmInst]
                  -> [(LlvmInst, Maybe Int, Maybe LlvmInst, Maybe LlvmInst)]
      instTriples rids insts = go rids insts
        where
          go _ [] = []
          go (r : rs) (i : is) = (i, r, nextAt 0 is, nextAt 1 is) : go rs is
          go [] (i : is) = (i, Nothing, nextAt 0 is, nextAt 1 is) : go [] is
          nextAt :: Int -> [LlvmInst] -> Maybe LlvmInst
          nextAt _ [] = Nothing
          nextAt 0 (j : _) = Just j
          nextAt n (_ : js) = nextAt (n - 1) js
      musttailDetail :: CallConv -> LlvmType -> Maybe Int
                     -> Maybe LlvmInst -> Maybe LlvmInst -> [String]
      musttailDetail cc ty mrid nxt nxt2 = concat
        [ [ "musttail call convention disagrees with caller: "
              ++ show cc ++ " /= " ++ show (funCallConv f)
          | cc /= funCallConv f ]
        , [ "musttail prototype disagrees with caller: " ++ show ty
          | ty /= TyFun (funRetType f) (map fst (funParams f)) False ]
        , retLaneDetail ty mrid nxt nxt2
        ]
      -- | The carrying-@ret@ lane check for one @musttail@ call
      -- type (Note [W289 Musttail Ret-Lane Discipline]): total
      -- over the call-type shape -- a non-function type, a
      -- variadic type, and each void\/non-void mismatch refuses
      -- with its own detail instead of falling through a wildcard.
      retLaneDetail :: LlvmType -> Maybe Int
                    -> Maybe LlvmInst -> Maybe LlvmInst -> [String]
      retLaneDetail ty mrid nxt nxt2 = case ty of
        TyFun ret _ vararg
          | vararg ->
              ["musttail call to a variadic function type"]
          | ret == TyVoid -> case nxt of
              Just (IRet Nothing) -> []
              Just (IRet (Just _)) ->
                ["musttail void call followed by valued ret"]
              _ -> ["musttail call not followed by carrying ret"]
          | otherwise -> case nxt of
              Just (IRet (Just (rty, v)))
                | rty /= ret ->
                    [ "musttail ret type disagrees with call: "
                        ++ show rty ++ " /= " ++ show ret ]
                | isTmp v -> []
                | otherwise -> [carryingDetail v "the call result"]
              Just (IRet Nothing) ->
                ["musttail non-void call followed by ret void"]
              Just (ICast CBitCast arg dest) ->
                bitcastLaneDetail ret arg dest nxt2
              _ -> ["musttail call not followed by carrying ret"]
        _ -> ["musttail call with a non-function type: " ++ show ty]
        where
          -- Note [W291 Musttail Bitcast Lane and Carried Identity]:
          -- the writer's validity pass (and LLVM 21, confirmed on
          -- llvm-as: a bitcast does NOT rescue mismatched return
          -- types) admits exactly two lanes -- the @ret@ carries the
          -- call's own result, or one @bitcast@ step to the call's
          -- return type carries it. The pre-W291 lane check compared
          -- only the @ret@ type, so a @ret@ of the right type
          -- carrying an argument or an earlier temporary linted
          -- clean and failed at the verifier, while the legal
          -- bitcast lane was refused as "not followed by ret". The
          -- carried value is now compared against the call's result
          -- index ('mrid' from 'poss'), and the bitcast lane checks
          -- its operand, destination, and carried value in turn.
          isTmp :: LlvmValue -> Bool
          isTmp v = case mrid of
            Just rid -> v == ValTmp rid
            Nothing -> False
          isBcTmp :: LlvmValue -> Bool
          isBcTmp v = case mrid of
            Just rid -> v == ValTmp (rid + 1)
            Nothing -> False
          carryingDetail :: LlvmValue -> String -> String
          carryingDetail v what =
            "musttail call not followed by carrying ret: ret carries "
              ++ show v ++ " instead of " ++ what
          bitcastLaneDetail :: LlvmType -> LlvmValue -> LlvmType
                            -> Maybe LlvmInst -> [String]
          bitcastLaneDetail ret arg dest after = concat
            [ [ "musttail call not followed by carrying ret: bitcast consumes "
                  ++ show arg ++ " instead of the call result"
              | not (isTmp arg) ]
            , [ "musttail bitcast destination disagrees with call: "
                  ++ show dest ++ " /= " ++ show ret
              | dest /= ret ]
            , case after of
                Just (IRet (Just (rty, v)))
                  | isTmp arg && dest == ret && rty == dest && isBcTmp v -> []
                  | rty /= dest ->
                      [ "musttail ret type disagrees with call: "
                          ++ show rty ++ " /= " ++ show dest ]
                  | isBcTmp v -> []
                  | otherwise -> [carryingDetail v "the bitcast result"]
                Just (IRet Nothing) ->
                  ["musttail non-void call followed by ret void"]
                _ -> ["musttail call not followed by carrying ret"]
            ]
      -- | Check every block's uses with per-block positions.
      checkAllBlocks :: [(Int, LlvmBlock)] -> [LintIssue]
      checkAllBlocks = concatMap (uncurry checkBlockUses)
      -- | Check the value uses of one block's instructions.
      checkBlockUses :: Int -> LlvmBlock -> [LintIssue]
      checkBlockUses bi blk = concat
        [ checkInstUses bi j inst
        | (j, inst) <- zip [0 ..] (blockInsts blk)
        ]
      -- | Check one instruction's operand uses. Phi arms are checked at
      -- their predecessor edge; every other operand at the home block.
      checkInstUses :: Int -> Int -> LlvmInst -> [LintIssue]
      checkInstUses bi j i = case i of
        IPhi _ arms ->
          concatMap (\(v, lab) -> checkArmVal lab v) arms
            ++ concatMap checkConstGlobals
                 (concatMap constsInVal (map fst arms))
        _ ->
          concatMap (checkPlainVal bi j) (instOperands i)
            ++ concatMap checkConstGlobals
                 (concatMap constsInVal (instOperands i))
      -- | Check a non-phi operand.
      checkPlainVal :: Int -> Int -> LlvmValue -> [LintIssue]
      checkPlainVal bi j v = case v of
        ValTmp k -> checkDomUse bi j k
        _ -> checkNonTmp v
      -- | Check a phi incoming arm at its predecessor edge: the value
      -- must be valid at the end of the predecessor block. Unknown
      -- labels are reported separately as 'LintUnknownLabel'.
      checkArmVal :: String -> LlvmValue -> [LintIssue]
      checkArmVal lab v = case v of
        ValTmp k -> case Map.lookup lab blkIndex of
          Just p -> checkDomArm p k
          Nothing -> []
        _ -> checkNonTmp v
      -- | Check argument/global operands (shared by plain and phi uses).
      checkNonTmp :: LlvmValue -> [LintIssue]
      checkNonTmp v = case v of
        ValArg n
          | n < 0 || n >= nargs ->
              [LintScopeViolation fname
                ("argument %" ++ show n ++ ": out of range")]
          | otherwise -> []
        ValGlobal g
          | Set.member g syms -> []
          | otherwise ->
              [LintScopeViolation fname ("unknown global @" ++ g)]
        _ -> []
      -- | Check one non-phi 'ValTmp' use: the temporary must be in
      -- range, and either defined earlier in the same block or defined
      -- in a block strictly dominating the use block.
      checkDomUse :: Int -> Int -> Int -> [LintIssue]
      checkDomUse bi j k = case Map.lookup k defSite of
        Nothing ->
          [LintScopeViolation fname ("tmp %" ++ show k ++ ": out of range")]
        Just (db, dj)
          | db == bi && dj < j -> []
          | db == bi ->
              [LintScopeViolation fname
                ("tmp %" ++ show k ++ ": used before definition")]
          -- See Note [B3 array dominators]: O(1) lookup.
          | Set.member db (domSet bi) -> []
          | otherwise ->
              [LintScopeViolation fname
                ("tmp %" ++ show k
                  ++ ": definition does not dominate use")]
      -- | Check one phi incoming 'ValTmp' arm against its predecessor
      -- block: the definition must sit in the predecessor block itself
      -- (any position there is valid at the block end) or in a block
      -- strictly dominating it.
      checkDomArm :: Int -> Int -> [LintIssue]
      checkDomArm p k = case Map.lookup k defSite of
        Nothing ->
          [LintScopeViolation fname ("tmp %" ++ show k ++ ": out of range")]
        Just (db, _)
          | db == p -> []
          -- See Note [B3 array dominators]: O(1) lookup.
          | Set.member db (domSet p) -> []
          | otherwise ->
              [LintScopeViolation fname
                ("tmp %" ++ show k
                  ++ ": definition does not dominate use")]
      -- | Check 'ConstGlobalAddr' payloads resolve to module symbols.
      checkConstGlobals :: LlvmConst -> [LintIssue]
      checkConstGlobals c =
        [ LintScopeViolation fname ("unknown global @" ++ g)
        | g <- constGlobals c
        , not (Set.member g syms)
        ]
      -- | Check one instruction for spurious casts, including laundering
      -- constants embedded in its operands.
      checkInstCasts :: LlvmInst -> [LintIssue]
      checkInstCasts i = case i of
        ICast CPtrToInt _ _ ->
          [LintSpuriousCast fname ("ptrtoint in: " ++ show i)]
        ICast CIntToPtr _ _ ->
          [LintSpuriousCast fname ("inttoptr in: " ++ show i)]
        ICast CBitCast v dt
          | isPtrDest dt && isPtrOperand argTys instTys v ->
              [LintSpuriousCast fname ("redundant bitcast in: " ++ show i)]
          | otherwise -> constCasts
        _ -> constCasts
        where
          constCasts :: [LintIssue]
          constCasts =
            [ LintSpuriousCast fname ("laundering constant in: " ++ show c)
            | c <- concatMap constsInVal (instOperands i)
            , constLaunders c || constRedundant c
            ]
      -- | Refuse malformed shapes the optimizer pipeline cannot
      -- repair: only the writer's normalization fixes a wide struct
      -- index, so a non-constant or out-of-range struct-step index,
      -- an index past a scalar element type, an empty @phi@ or a
      -- duplicate @switch@ case fails closed here instead of passing
      -- silent garbage downstream.
      checkStructural :: LlvmInst -> [LintIssue]
      checkStructural i = case i of
        -- Every other constructor is an explicit '[]' (no wildcard)
        -- so a future 'LlvmInst' constructor fails the '-Wall -Werror'
        -- gate until it is classified here.
        IGetElementPtr _ st _ idxs -> gepIssues st idxs
        IPhi _ [] ->
          [LintMalformed fname "empty phi: no incoming arms"]
        IPhi _ _ -> []
        ISwitch _ _ _ cases -> case dupCase cases of
          Just c ->
            [LintMalformed fname ("duplicate switch case: " ++ show c)]
          Nothing -> []
        IBinop op flags _ _ _ -> flagIssues op flags
        IFNeg {} -> []
        ICast op v dt -> castIssues op v dt
        ICmp {} -> []
        FCmp {} -> []
        ISelect {} -> []
        IAlloca {} -> []
        ILoad {} -> []
        IStore {} -> []
        ILoadAtomic {} -> []
        IStoreAtomic {} -> []
        IFence {} -> []
        ICmpXchg {} -> []
        IAtomicRMW {} -> []
        IExtractValue {} -> []
        IInsertValue {} -> []
        IExtractElement {} -> []
        IInsertElement {} -> []
        IShuffleVector {} -> []
        ICall {} -> []
        IRet {} -> []
        IBr {} -> []
        ICondBr {} -> []
        IUnreachable -> []
      -- | @getelementptr@ element-type walk: the first index is the
      -- pointer step (any value); the rest descend the source
      -- element type exactly like the writer's normalization, so only
      -- shapes normalization cannot repair are reported.
      gepIssues :: LlvmType -> [LlvmValue] -> [LintIssue]
      gepIssues _ [] = []
      gepIssues _ [_] = []
      gepIssues st (_ : steps) = walkElem st steps
        where
          walkElem :: LlvmType -> [LlvmValue] -> [LintIssue]
          walkElem _ [] = []
          walkElem (TyStruct _ ets) (v : vs) = case stepConst v of
            Just (32, k)
              | k >= 0 && k < fromIntegral (length ets) ->
                  case indexList ets (fromIntegral k) of
                    Just t -> walkElem t vs
                    Nothing ->
                      [LintMalformed fname
                        ("struct index out of range: " ++ show k)]
              | otherwise ->
                  [LintMalformed fname
                    ("struct index out of range: " ++ show k)]
            Just _ ->
              [LintMalformed fname ("struct index width: " ++ show v)]
            Nothing ->
              [LintMalformed fname
                ("non-constant struct index: " ++ show v)]
          walkElem (TyArray _ e) (_ : vs) = walkElem e vs
          walkElem (TyVector _ e) (_ : vs) = walkElem e vs
          walkElem t (_ : _) =
            [ LintMalformed fname
                ("index past scalar element type: " ++ show t)
            | isScalarElem t
            ]
      -- | Constant struct-step index with its width, if any.
      stepConst :: LlvmValue -> Maybe (Int, Integer)
      stepConst v = case v of
        -- Only constant indices step into structs (no wildcard) so a
        -- future 'LlvmValue' constructor fails the '-Wall -Werror'
        -- gate until it is classified here.
        ValConst (ConstInt (TyInt w) k) -> Just (w, k)
        ValConst _ -> Nothing
        ValConstTy _ _ -> Nothing
        ValArg _ -> Nothing
        ValTmp _ -> Nothing
        ValGlobal _ -> Nothing
      -- | True for element types a further index cannot step into.
      -- Struct, array and vector steps descend instead (no wildcard)
      -- so a future 'LlvmType' constructor fails the '-Wall -Werror'
      -- gate until it is classified here.
      isScalarElem :: LlvmType -> Bool
      isScalarElem (TyStruct _ _) = False
      isScalarElem (TyArray _ _) = False
      isScalarElem (TyVector _ _) = False
      isScalarElem TyVoid = True
      isScalarElem (TyInt _) = True
      isScalarElem TyFloat = True
      isScalarElem TyDouble = True
      isScalarElem TyPtr = True
      isScalarElem (TyPtrAddr _) = True
      isScalarElem (TyFun _ _ _) = True
      isScalarElem TyLabel = True
      isScalarElem TyMetadata = True
      -- | First duplicated @switch@ case value, if any.
      --
      -- Note [B6 linear duplicates]: the old comprehension re-counted
      -- the whole case list per case (quadratic comparisons). One
      -- strict left-to-right scan remembers every case value seen so
      -- far and reports the first repeat: the same first-duplicated
      -- value the counting version returned, in a single pass with no
      -- per-case rescan.
      dupCase :: [(LlvmConst, String)] -> Maybe LlvmConst
      dupCase cases = go Set.empty cases
        where
          go :: Set LlvmConst -> [(LlvmConst, String)] -> Maybe LlvmConst
          go _ [] = Nothing
          go seen ((c, _) : rest)
            | Set.member c seen = Just c
            | otherwise = go (Set.insert c seen) rest
      -- | Duplicate block names fail closed: two definitions for one
      -- label make every branch to it ambiguous, and the optimizer
      -- (which files edges by label) cannot repair the shape.
      dupBlockIssues :: [LintIssue]
      dupBlockIssues = case dupName (map blockName blocks) of
        Just n -> [LintMalformed fname ("duplicate block: " ++ n)]
        Nothing -> []
      -- | First duplicated block name, if any (same single-pass
      -- discipline as 'dupCase').
      dupName :: [String] -> Maybe String
      dupName = go Set.empty
        where
          go :: Set String -> [String] -> Maybe String
          go _ [] = Nothing
          go seen (x : xs)
            | Set.member x seen = Just x
            | otherwise = go (Set.insert x seen) xs
      -- | PHI placement and uniqueness (W284): LLVM requires every
      -- @phi@ at the head of its block (before any non-phi) and at
      -- most one incoming arm per predecessor block; the verifier
      -- rejects both shapes, so they fail closed here as malformed
      -- instead of reaching emission (see 'checkStructural').
      phiIssues :: [LintIssue]
      phiIssues = concatMap checkBlockPhi blocks
      checkBlockPhi :: LlvmBlock -> [LintIssue]
      checkBlockPhi blk =
        [ LintMalformed fname "phi at block head required (misplaced phi)"
        | IPhi _ _ <- dropWhile isPhiInst (blockInsts blk) ]
          ++ [ LintMalformed fname ("duplicate phi predecessor: " ++ n)
             | IPhi _ arms <- blockInsts blk
             , Just n <- [dupName (map snd arms)] ]
      isPhiInst :: LlvmInst -> Bool
      isPhiInst (IPhi _ _) = True
      isPhiInst _ = False
      -- | Best-known type of a cast source operand, exactly when the
      -- existing argument\/result\/constant environments resolve it;
      -- unresolved sources defer to the writer (never misfire).
      valTyOf :: LlvmValue -> Maybe LlvmType
      valTyOf v = case v of
        ValArg n -> Map.lookup n argTys
        ValTmp k -> Map.lookup k instTys
        ValGlobal g
          | Set.member g syms -> Just TyPtr
          | otherwise -> Nothing
        ValConst c -> constTypeOf c
        ValConstTy t _ -> Just t
      -- | Structural cast shapes (W284): integer widening\/narrowing
      -- direction, float-kind pairing and bitcast width agreement
      -- mirror the verifier rules @opt -passes=verify@ enforces, so
      -- illegal shapes fail closed as 'LintMalformed' here instead of
      -- reaching the writer; an identity @bitcast@ over a known type
      -- is a spurious cast. Aggregate\/vector operands defer.
      castIssues :: CastOp -> LlvmValue -> LlvmType -> [LintIssue]
      castIssues op v dt = case valTyOf v of
        Nothing -> []
        Just st -> case castVerdict op st dt of
          Just iss -> [iss]
          Nothing -> []
      castVerdict :: CastOp -> LlvmType -> LlvmType -> Maybe LintIssue
      castVerdict op st dt
        | isAgg st || isAgg dt = Nothing
        | otherwise = case op of
            CTrunc -> intDirOp "trunc destination must be narrower integer" narrow
            CZExt -> intDirOp "zext destination must be wider integer" wide
            CSExt -> intDirOp "sext destination must be wider integer" wide
            CFPTrunc -> fpPairOp "fptrunc expects double source and float destination" TyDouble TyFloat
            CFPExt -> fpPairOp "fpext expects float source and double destination" TyFloat TyDouble
            CFPToUI -> fpToIntOp "fptoui expects float source and integer destination"
            CFPToSI -> fpToIntOp "fptosi expects float source and integer destination"
            CUIToFP -> intToFpOp "uitofp expects integer source and float destination"
            CSIToFP -> intToFpOp "sitofp expects integer source and float destination"
            CPtrToInt
              | isPtrT st && intW dt /= Nothing -> Nothing
              | otherwise -> malf "ptrtoint expects pointer source and integer destination"
            CIntToPtr
              | intW st /= Nothing && isPtrT dt -> Nothing
              | otherwise -> malf "inttoptr expects integer source and pointer destination"
            CBitCast
              | st == dt -> Just (LintSpuriousCast fname
                  ("identity bitcast on known type: " ++ show st))
              | isPtrT st && isPtrT dt -> Nothing
              | scalarW st /= Nothing && scalarW st == scalarW dt -> Nothing
              | otherwise -> malf "bitcast width mismatch between source and destination"
        where
          malf d = Just (LintMalformed fname d)
          narrow w w2 = w2 < w && w2 >= 1
          wide w w2 = w2 > w
          intDirOp d ok = case (intW st, intW dt) of
            (Just w, Just w2) | ok w w2 -> Nothing
            _ -> malf d
          fpPairOp d sTy dTy
            | st == sTy && dt == dTy = Nothing
            | otherwise = malf d
          fpToIntOp d
            | (st == TyFloat || st == TyDouble) && intW dt /= Nothing = Nothing
            | otherwise = malf d
          intToFpOp d
            | intW st /= Nothing && (dt == TyFloat || dt == TyDouble) = Nothing
            | otherwise = malf d
      intW :: LlvmType -> Maybe Int
      intW (TyInt w) = Just w
      intW _ = Nothing
      scalarW :: LlvmType -> Maybe Int
      scalarW (TyInt w) = Just w
      scalarW TyFloat = Just 32
      scalarW TyDouble = Just 64
      scalarW _ = Nothing
      isPtrT :: LlvmType -> Bool
      isPtrT TyPtr = True
      isPtrT (TyPtrAddr _) = True
      isPtrT _ = False
      isAgg :: LlvmType -> Bool
      isAgg (TyStruct _ _) = True
      isAgg (TyArray _ _) = True
      isAgg (TyVector _ _) = True
      isAgg _ = False
      -- | Invalid alignments fail closed: LLVM alignments are
      -- positive powers of two (the writer refuses anything else at
      -- emission), so a non-positive or non-power-of-two optional or
      -- attribute alignment never reaches the writer.
      alignIssues :: [LintIssue]
      alignIssues =
        [ LintMalformed fname "invalid alignment"
        | mal <- funOptAligns
        , badAlignOpt mal
        ]
        ++
        [ LintMalformed fname "invalid attribute alignment"
        | a <- funAttrAligns
        , badAlignInt a
        ]
      -- | Every optional alignment the function declares: its own
      -- plus every instruction-level one.
      funOptAligns :: [Maybe Int]
      funOptAligns = funAlign f : concatMap instOptAligns flat
      -- | Every integer attribute alignment the function declares:
      -- return, function and parameter attributes plus call-site
      -- attributes.
      funAttrAligns :: [Int]
      funAttrAligns =
        concatMap attrAlignVals
          (funRetAttrs f : funAttrs f : map snd (funParams f)
            ++ [attrs | ICall _ _ _ _ _ attrs <- flat])
          ++ concatMap instIntAligns flat
      -- | Note [W293 Operand-Type Lanes]: the verifier's operand-type
      -- rules the earlier lanes did not spell -- every @ret@ must carry
      -- the function's own return lane, every call must supply exactly
      -- its (non-variadic) prototype arity with known-typed arguments
      -- agreeing positionally, every @phi@ incoming value of known type
      -- must agree with the phi type, a @condbr@ condition must be
      -- @i1@, and @binop@\/@icmp@\/@fcmp@ operand types must agree with
      -- the instruction's declared operand type (@icmp@ on integers,
      -- @fcmp@ on floats). Unknown operand types defer (never misfire
      -- on forward phi backedge values); pointer-family types are
      -- mutually compatible (opaque @ptr@ vs typed @ptr addrspace@).
      laneIssues :: [LintIssue]
      laneIssues =
        retLaneIssues ++ callLaneIssues ++ phiLaneIssues
          ++ condLaneIssues ++ operandLaneIssues
      tyCompat :: LlvmType -> LlvmType -> Bool
      tyCompat a b
        | a == b = True
        | isPtrLane a && isPtrLane b = True
        | otherwise = case (a, b) of
            (TyVector n e, TyVector m e') -> n == m && tyCompat e e'
            _ -> False
      laneBad :: String -> LintIssue
      laneBad d = LintMalformed fname ("W293 linter: " ++ d)
      retLaneIssues :: [LintIssue]
      retLaneIssues =
        [ laneBad detail
        | blk <- blocks
        , IRet mr <- blockInsts blk
        , detail <- retDetail mr
        ]
      retDetail :: Maybe (LlvmType, LlvmValue) -> [String]
      retDetail mr = case mr of
        Nothing
          | funRetType f == TyVoid -> []
          | otherwise ->
              ["ret void in non-void function returning "
                ++ show (funRetType f)]
        Just (rty, v)
          | funRetType f == TyVoid -> ["valued ret in void function"]
          | rty /= funRetType f ->
              ["ret type disagrees with function: " ++ show rty
                ++ " /= " ++ show (funRetType f)]
          | otherwise -> case valTyOf v of
              Just vt
                | not (tyCompat vt rty) ->
                    ["ret value type disagrees: " ++ show vt
                      ++ " /= " ++ show rty]
              _ -> []
      callLaneIssues :: [LintIssue]
      callLaneIssues = concatMap callDetail flat
      callDetail :: LlvmInst -> [LintIssue]
      callDetail inst = case inst of
        ICall _ _ ft _ args _ -> case ft of
          TyFun _ ps va ->
            [ laneBad ("call arity disagrees with prototype: want "
                ++ show (length ps) ++ " args, got "
                ++ show (length args))
            | arityBad va ps args ]
              ++ [ laneBad ("call argument type disagrees at "
                    ++ show n ++ ": " ++ show at ++ " /= " ++ show pt)
                 | (n, (at, pt)) <- zip [(0 :: Int) ..]
                     [(at, pt) | (arg, pt) <- zip args ps
                     , Just at <- [valTyOf arg]]
                 , not (tyCompat at pt) ]
          _ -> [laneBad ("call with a non-function type: " ++ show ft)]
        _ -> []
      arityBad :: Bool -> [LlvmType] -> [LlvmValue] -> Bool
      arityBad va ps args
        | va = length args < length ps
        | otherwise = length args /= length ps
      phiLaneIssues :: [LintIssue]
      phiLaneIssues =
        [ laneBad ("phi incoming type disagrees: " ++ show vt
            ++ " /= phi type " ++ show ty)
        | IPhi ty arms <- flat
        , (v, _) <- arms
        , Just vt <- [valTyOf v]
        , not (tyCompat vt ty)
        ]
      condLaneIssues :: [LintIssue]
      condLaneIssues =
        [ laneBad ("condbr condition must be i1: " ++ show t)
        | ICondBr c _ _ <- flat
        , Just t <- [valTyOf c]
        , not (isI1Ty t)
        ]
      isI1Ty :: LlvmType -> Bool
      isI1Ty (TyInt 1) = True
      isI1Ty (TyVector _ (TyInt 1)) = True
      isI1Ty _ = False
      operandLaneIssues :: [LintIssue]
      operandLaneIssues = concatMap operandDetail flat
      operandDetail :: LlvmInst -> [LintIssue]
      operandDetail inst = case inst of
        IBinop _ _ ty a b -> operandTyIssues ty [a, b]
        IFNeg ty a -> operandTyIssues ty [a]
        ICmp _ ty a b ->
          [ laneBad ("icmp operand type must be integer: " ++ show ty)
          | not (isIntTy ty) ] ++ operandTyIssues ty [a, b]
        FCmp _ ty a b ->
          [ laneBad ("fcmp operand type must be floating-point: " ++ show ty)
          | not (isFloatTy ty) ] ++ operandTyIssues ty [a, b]
        _ -> []
      operandTyIssues :: LlvmType -> [LlvmValue] -> [LintIssue]
      operandTyIssues ty vs =
        [ laneBad ("operand type disagrees: " ++ show vt
            ++ " /= " ++ show ty)
        | v <- vs, Just vt <- [valTyOf v], not (tyCompat vt ty) ]
      isIntTy :: LlvmType -> Bool
      isIntTy (TyInt _) = True
      isIntTy (TyVector _ (TyInt _)) = True
      isIntTy _ = False
      isFloatTy :: LlvmType -> Bool
      isFloatTy TyFloat = True
      isFloatTy TyDouble = True
      isFloatTy (TyVector _ e) = isFloatTy e
      isFloatTy _ = False
      isPtrLane :: LlvmType -> Bool
      isPtrLane TyPtr = True
      isPtrLane (TyPtrAddr _) = True
      isPtrLane _ = False

-- ---------------------------------------------------------------------------
-- * Global initializers
-- ---------------------------------------------------------------------------

-- | Lint one global initializer: embedded addresses must resolve to
-- module symbols, pointer/integer laundering constants are refused,
-- and invalid alignments fail closed.
lintGlobal :: Set String -> LlvmGlobal -> [LintIssue]
lintGlobal syms g =
  (case globInit g of
    Nothing -> []
    Just c ->
      [ LintScopeViolation holder ("unknown global @" ++ x)
      | x <- constGlobals c
      , not (Set.member x syms)
      ]
        ++ [ LintSpuriousCast holder ("laundering constant in: " ++ show c)
           | constLaunders c
           ])
    ++ [ LintMalformed holder "invalid alignment"
       | badAlignOpt (globAlign g)
       ]
    ++ [ LintMalformed holder "invalid attribute alignment"
       | a <- attrAlignVals (globAttrs g)
       , badAlignInt a
       ]
  where
    holder :: String
    holder = "@global:" ++ globName g

-- | True for an optional alignment LLVM rejects: anything but a
-- positive power of two (mirrors the writer's emission gate).
badAlignOpt :: Maybe Int -> Bool
badAlignOpt Nothing = False
badAlignOpt (Just a) = badAlignInt a

-- | True for an integer alignment LLVM rejects: non-positive or not
-- a power of two.
badAlignInt :: Int -> Bool
badAlignInt a = a <= 0 || a .&. (a - 1) /= 0

-- | Optional alignments declared by one instruction. Every
-- constructor is explicit (no wildcard) so a future 'LlvmInst'
-- constructor fails the '-Wall -Werror' gate until it is classified
-- here.
instOptAligns :: LlvmInst -> [Maybe Int]
instOptAligns i = case i of
  IAlloca _ _ mal -> [mal]
  ILoad _ _ mal _ -> [mal]
  IStore _ _ mal _ -> [mal]
  ICmpXchg _ _ _ _ _ _ _ mal -> [mal]
  IAtomicRMW _ _ _ _ _ _ mal -> [mal]
  IBinop {} -> []
  IFNeg {} -> []
  ICast {} -> []
  ICmp {} -> []
  FCmp {} -> []
  ISelect {} -> []
  IGetElementPtr {} -> []
  ILoadAtomic {} -> []
  IStoreAtomic {} -> []
  IFence {} -> []
  IPhi {} -> []
  IExtractValue {} -> []
  IInsertValue {} -> []
  IExtractElement {} -> []
  IInsertElement {} -> []
  IShuffleVector {} -> []
  ICall {} -> []
  IRet {} -> []
  IBr {} -> []
  ICondBr {} -> []
  ISwitch {} -> []
  IUnreachable -> []

-- | Mandatory integer alignments declared by one instruction (atomic
-- operations). Every constructor is explicit (no wildcard) so a
-- future 'LlvmInst' constructor fails the '-Wall -Werror' gate until
-- it is classified here.
instIntAligns :: LlvmInst -> [Int]
instIntAligns i = case i of
  ILoadAtomic _ _ al _ _ -> [al]
  IStoreAtomic _ _ al _ _ -> [al]
  IBinop {} -> []
  IFNeg {} -> []
  ICast {} -> []
  ICmp {} -> []
  FCmp {} -> []
  ISelect {} -> []
  IAlloca {} -> []
  IGetElementPtr {} -> []
  ILoad {} -> []
  IStore {} -> []
  IFence {} -> []
  ICmpXchg {} -> []
  IAtomicRMW {} -> []
  IPhi {} -> []
  IExtractValue {} -> []
  IInsertValue {} -> []
  IExtractElement {} -> []
  IInsertElement {} -> []
  IShuffleVector {} -> []
  ICall {} -> []
  IRet {} -> []
  IBr {} -> []
  ICondBr {} -> []
  ISwitch {} -> []
  IUnreachable -> []

-- | Integer attribute alignments carried by an attribute list. Every
-- attribute is explicit (no wildcard) so a future 'LlvmAttr'
-- constructor fails the '-Wall -Werror' gate until it is classified
-- here.
attrAlignVals :: [LlvmAttr] -> [Int]
attrAlignVals [] = []
attrAlignVals (a : rest) = case a of
  AAlign n -> n : attrAlignVals rest
  ANounwind -> attrAlignVals rest
  ANoreturn -> attrAlignVals rest
  ANoInline -> attrAlignVals rest
  AAlwaysInline -> attrAlignVals rest
  AUwtable _ -> attrAlignVals rest
  ANoAlias -> attrAlignVals rest
  ANonNull -> attrAlignVals rest
  AReadOnly -> attrAlignVals rest
  AReadNone -> attrAlignVals rest
  AWriteOnly -> attrAlignVals rest
  AImmarg -> attrAlignVals rest
  ACapturesNone -> attrAlignVals rest
  ANoFree -> attrAlignVals rest
  AWillReturn -> attrAlignVals rest
  ASpeculatable -> attrAlignVals rest
  ANosync -> attrAlignVals rest
  ANoCallback -> attrAlignVals rest
  AZeroExt -> attrAlignVals rest
  ASignExt -> attrAlignVals rest

-- ---------------------------------------------------------------------------
-- * Positions, types, dominators
-- ---------------------------------------------------------------------------

-- | Per-block result assignment: the result index ('Nothing' for
-- non-producers) of each instruction in order. Result numbering itself
-- is function-wide in emission order ('ValTmp' names the Nth
-- result-producing instruction), mirroring the writer via
-- 'producesResult'.
assignPos :: [[LlvmInst]] -> [[Maybe Int]]
assignPos = go 0
  where
    go :: Int -> [[LlvmInst]] -> [[Maybe Int]]
    go _ [] = []
    go rid (is : rest) =
      let (ridNext, here) = assignBlock rid is
      in here : go ridNext rest
    assignBlock :: Int -> [LlvmInst] -> (Int, [Maybe Int])
    assignBlock rid [] = (rid, [])
    assignBlock rid (i : is)
      | producesResult i =
          let (ridNext, rs) = assignBlock (rid + 1) is
          in (ridNext, Just rid : rs)
      | otherwise =
          let (ridNext, rs) = assignBlock rid is
          in (ridNext, Nothing : rs)

-- | Map each result index to its defining block and position within
-- that block.
defSiteOf :: [[Maybe Int]] -> Map Int (Int, Int)
defSiteOf rids =
  Map.fromList
    [ (rid, (bi, j))
    | (bi, mrids) <- zip [0 ..] rids
    , (j, Just rid) <- zip [0 ..] mrids
    ]

-- | Declared result types per result index, resolved against argument
-- types and earlier indices only (forward references stay unknown, so
-- the gate cannot misfire on them). Mirrors the audit's environment.
buildTypes :: [LlvmType] -> Set String -> [LlvmInst] -> [Maybe Int]
           -> Map Int LlvmType
buildTypes argTs funcs insts rids = go Map.empty (zip rids insts)
  where
    go :: Map Int LlvmType -> [(Maybe Int, LlvmInst)] -> Map Int LlvmType
    go _ [] = Map.empty
    go env ((mrid, i) : rest) =
      let t = instResultTypeOf (resolver argTs funcs env) i
          envNext = case (mrid, t) of
            (Just rid, Just ty) -> Map.insert rid ty env
            _ -> env
          tailMap = go envNext rest
      in case (mrid, t) of
        (Just rid, Just ty) -> Map.insert rid ty tailMap
        _ -> tailMap

-- | Best-known type of a value: arguments by position, earlier results
-- from the environment, constants by ascription, and functions as
-- opaque pointers.
resolver :: [LlvmType] -> Set String -> Map Int LlvmType
         -> LlvmValue -> Maybe LlvmType
resolver argTs funcs env v = case v of
  -- See Note [Total Indexing]: total positional lookup with the same
  -- fail-closed 'Nothing' the old two-sided guard produced.
  ValArg n -> indexList argTs n
  ValTmp k -> Map.lookup k env
  ValConst c -> constTypeOf c
  ValConstTy t _ -> Just t
  ValGlobal g
    | Set.member g funcs -> Just TyPtr
    | otherwise -> Nothing

-- | Predecessor lists for every block index (unknown labels contribute
-- no edge; they are reported separately).
--
-- Note [B6 linear predecessors]: the old comprehension re-scanned
-- every successor list for every block (quadratic in the block
-- count, with an 'elem' walk per edge test). One left-to-right pass
-- files each edge under its target exactly once and then materializes
-- the per-block lists; per-target order stays ascending because
-- sources are filed in index order, so the result is identical.
predLists :: [LlvmBlock] -> Map String Int -> [[Int]]
predLists blocks idx = map lookupPred [0 .. n - 1]
  where
    n :: Int
    n = length blocks
    succs :: [[Int]]
    succs = map (succsOf idx) blocks
    predMap :: Map Int [Int]
    predMap = fileEdges Map.empty (zip [0 ..] succs)
    fileEdges :: Map Int [Int] -> [(Int, [Int])] -> Map Int [Int]
    fileEdges m [] = m
    fileEdges m ((i, ss) : rest) = fileEdges (fileTargets m i ss) rest
    fileTargets :: Map Int [Int] -> Int -> [Int] -> Map Int [Int]
    fileTargets m _ [] = m
    -- Prepend (O(1)): the old @(flip (++))@ snoc walked the whole
    -- target list per edge, quadratic in the fan-in of a join
    -- block. Targets are filed in ascending source order, so one
    -- 'reverse' at materialization restores the documented order
    -- for O(E) total.
    fileTargets m i (j : js) =
      fileTargets (Map.insertWith (++) j [i] m) i js
    lookupPred :: Int -> [Int]
    lookupPred j = reverse (fromMaybe [] (Map.lookup j predMap))

-- | Successor block indices of one block, read off its terminator (the
-- last instruction; misplaced terminators are reported separately by
-- 'checkTerm').
succsOf :: Map String Int -> LlvmBlock -> [Int]
succsOf idx blk = case lastMay (blockInsts blk) of
  -- 'lastMay' walks the block once with no intermediate list (the
  -- old 'reverse' allocated a full reversed copy per block).
  Just t -> case t of
    IBr d -> known d
    ICondBr _ x y -> known x ++ known y
    ISwitch _ _ d cs -> known d ++ concatMap (known . snd) cs
    _ -> []
  Nothing -> []
  where
    known :: String -> [Int]
    known l = case Map.lookup l idx of
      Just i -> [i]
      Nothing -> []

-- | Dominator sets per block index by standard iterative dataflow. The
-- entry block is the head block (index 0). Unreachable blocks are
-- dominated only by themselves.
dominators :: Int -> [[Int]] -> Array Int (Set Int)
dominators n preds
  | n <= 0 = listArray (0, -1) []
  | otherwise = fixpoint initial
  where
    allNodes :: Set Int
    allNodes = Set.fromList [0 .. n - 1]
    predsArr :: Array Int [Int]
    predsArr = listArray (0, n - 1) preds
    -- Note [B3 array dominators]: the old fixpoint kept
    -- dominator sets in a positional list and resolved every
    -- block, predecessor-set and use-site lookup with
    -- 'indexList' (an O(i) scan), costing O(n^3) per function.
    -- Sets now live in arrays indexed in O(1). The old round-robin
    -- additionally needed one full pass per CFG depth (a 3200-block
    -- chain iterated 3200 rounds); passes below run in reverse
    -- postorder with in-place (Gauss-Seidel) updates, so a
    -- loop-free region settles in a single pass and looping
    -- regions in loop-depth-plus-two. The equations and the
    -- greatest-fixpoint result are unchanged.
    --
    -- Successor lists by filing every predecessor edge once
    -- (linear); reverse postorder by an explicit two-stack walk
    -- (heap only, no call-stack depth limit).
    succArr :: Array Int [Int]
    succArr = accumArray (flip (:)) [] (0, n - 1)
      [(p, i) | (i, ps) <- zip [0 ..] preds, p <- ps]
    (reach, rpo) = twoStack (Set.singleton 0) [0] []
    twoStack :: Set Int -> [Int] -> [Int] -> (Set Int, [Int])
    twoStack seen [] s2 = (seen, reverse s2)
    twoStack seen (i : s1) s2
      | Set.member i seen = twoStack seen s1 s2
      | otherwise =
          twoStack (Set.insert i seen) (succArr ! i ++ s1) (i : s2)
    -- Pass order: reachable blocks in reverse postorder, then any
    -- entry-unreachable blocks in numeric order. Unreachable blocks
    -- keep their exact old treatment (their equations are
    -- self-contained: no reachable block branches into them, so
    -- their fixpoint is unaffected by the reachable pass).
    order :: [Int]
    order = rpo ++ [i | i <- [0 .. n - 1], not (Set.member i reach)]
    initial :: Array Int (Set Int)
    initial = listArray (0, n - 1)
      [if i == 0 then Set.singleton 0 else allNodes | i <- [0 .. n - 1]]
    fixpoint :: Array Int (Set Int) -> Array Int (Set Int)
    fixpoint ds =
      let (dsNext, changed) = foldOrder (ds, False) order
      in if changed then fixpoint dsNext else dsNext
      where
        -- Strict left-to-right pass over the block order (total
        -- explicit recursion replacing 'Data.List.foldl'').
        foldOrder :: (Array Int (Set Int), Bool) -> [Int]
                  -> (Array Int (Set Int), Bool)
        foldOrder acc [] = acc
        foldOrder acc (i : is) =
          let !accNext = apply acc i in foldOrder accNext is
        apply :: (Array Int (Set Int), Bool) -> Int
              -> (Array Int (Set Int), Bool)
        apply (arr, chg) i =
          let s = step arr i
          in if s == arr ! i then (arr, chg) else (arr // [(i, s)], True)
        step :: Array Int (Set Int) -> Int -> Set Int
        step _ 0 = Set.singleton 0
        step arr i = case predsArr ! i of
          (p : ps) ->
            -- Strict left fold so long predecessor lists cannot
            -- stack intersection suspensions (total explicit
            -- recursion replacing 'Data.List.foldl'').
            Set.insert i (foldInter (arr ! p) [arr ! q | q <- ps])
          _ -> Set.singleton i
        foldInter :: Set Int -> [Set Int] -> Set Int
        foldInter acc [] = acc
        foldInter acc (s : ss) =
          let !accNext = Set.intersection acc s in foldInter accNext ss

-- ---------------------------------------------------------------------------
-- * Terminators and labels
-- ---------------------------------------------------------------------------

-- | True for block terminators.
isTerminator :: LlvmInst -> Bool
isTerminator i = case i of
  -- Every terminator enumerates 'True'; every other constructor is an
  -- explicit 'False' (no wildcard) so a future 'LlvmInst' constructor
  -- fails the '-Wall -Werror' gate until it is classified here.
  IRet _ -> True
  IBr _ -> True
  ICondBr _ _ _ -> True
  ISwitch _ _ _ _ -> True
  IUnreachable -> True
  IBinop {} -> False
  IFNeg {} -> False
  ICast {} -> False
  ICmp {} -> False
  FCmp {} -> False
  ISelect {} -> False
  IAlloca {} -> False
  IGetElementPtr {} -> False
  ILoad {} -> False
  IStore {} -> False
  ILoadAtomic {} -> False
  IStoreAtomic {} -> False
  IFence {} -> False
  ICmpXchg {} -> False
  IAtomicRMW {} -> False
  IPhi {} -> False
  IExtractValue {} -> False
  IInsertValue {} -> False
  IExtractElement {} -> False
  IInsertElement {} -> False
  IShuffleVector {} -> False
  ICall {} -> False

-- | One block must end with exactly one terminator and hold none
-- elsewhere; empty blocks are missing-terminator violations.
checkTerm :: String -> LlvmBlock -> [LintIssue]
checkTerm fname blk = case snocView (blockInsts blk) of
  -- See Note [Total Indexing]: one total split covers both the empty
  -- block and the @(init, last)@ terminator checks.
  Nothing ->
    [LintBadTerminator fname
      (blockName blk ++ ": empty block, missing terminator")]
  Just (leading, term)
    | not (isTerminator term) ->
        [LintBadTerminator fname
          (blockName blk ++ ": does not end in a terminator")]
    | any isTerminator leading ->
        [LintBadTerminator fname
          (blockName blk ++ ": terminator before the end")]
    | otherwise -> []

-- | All referenced block labels: branch targets, switch cases and
-- default, and phi predecessor labels.
usedLabels :: [LlvmBlock] -> Set String
usedLabels blocks = Set.fromList (concatMap blockLabels blocks)

-- | Labels referenced by one block.
blockLabels :: LlvmBlock -> [String]
blockLabels blk = concatMap instLabels (blockInsts blk)

-- | Labels referenced by one instruction.
instLabels :: LlvmInst -> [String]
instLabels i = case i of
  -- Only control-flow instructions reference labels; every other
  -- constructor is an explicit '[]' (no wildcard) so a future
  -- 'LlvmInst' constructor fails the '-Wall -Werror' gate until it is
  -- classified here.
  IBr d -> [d]
  ICondBr _ x y -> [x, y]
  ISwitch _ _ d cs -> d : map snd cs
  IPhi _ arms -> map snd arms
  IBinop {} -> []
  IFNeg {} -> []
  ICast {} -> []
  ICmp {} -> []
  FCmp {} -> []
  ISelect {} -> []
  IAlloca {} -> []
  IGetElementPtr {} -> []
  ILoad {} -> []
  IStore {} -> []
  ILoadAtomic {} -> []
  IStoreAtomic {} -> []
  IFence {} -> []
  ICmpXchg {} -> []
  IAtomicRMW {} -> []
  IExtractValue {} -> []
  IInsertValue {} -> []
  IExtractElement {} -> []
  IInsertElement {} -> []
  IShuffleVector {} -> []
  ICall {} -> []
  IRet {} -> []
  IUnreachable -> []

-- ---------------------------------------------------------------------------
-- * Operands and constants
-- ---------------------------------------------------------------------------

-- | All operand values of an instruction, callee included.
instOperands :: LlvmInst -> [LlvmValue]
instOperands i = case i of
  IBinop _ _ _ a b -> [a, b]
  IFNeg _ a -> [a]
  ICast _ a _ -> [a]
  ICmp _ _ a b -> [a, b]
  FCmp _ _ a b -> [a, b]
  ISelect _ c t e -> [c, t, e]
  IAlloca _ n _ -> [n]
  IGetElementPtr _ _ b idxs -> b : idxs
  ILoad _ p _ _ -> [p]
  IStore v p _ _ -> [v, p]
  ILoadAtomic _ p _ _ _ -> [p]
  IStoreAtomic v p _ _ _ -> [v, p]
  IFence _ _ -> []
  ICmpXchg _ p c n _ _ _ _ -> [p, c, n]
  IAtomicRMW _ p v _ _ _ _ -> [p, v]
  IPhi _ arms -> map fst arms
  IExtractValue a _ -> [a]
  IInsertValue a v _ -> [a, v]
  IExtractElement v ix -> [v, ix]
  IInsertElement v e ix -> [v, e, ix]
  IShuffleVector a b msk -> [a, b, msk]
  ICall _ _ _ c args _ -> c : args
  IRet Nothing -> []
  IRet (Just (_, v)) -> [v]
  IBr _ -> []
  ICondBr c _ _ -> [c]
  ISwitch _ c _ _ -> [c]
  IUnreachable -> []

-- | Constants embedded directly in a value.
constsInVal :: LlvmValue -> [LlvmConst]
constsInVal v = case v of
  -- Only constant operands embed constants (no wildcard) so a future
  -- 'LlvmValue' constructor fails the '-Wall -Werror' gate until it is
  -- classified here.
  ValConst c -> [c]
  ValConstTy _ c -> [c]
  ValArg _ -> []
  ValTmp _ -> []
  ValGlobal _ -> []

-- | Global names addressed anywhere inside a constant.
constGlobals :: LlvmConst -> [String]
constGlobals c = case c of
  ConstGlobalAddr g -> [g]
  ConstArray cs -> concatMap constGlobals cs
  ConstVector cs -> concatMap constGlobals cs
  ConstStruct cs -> concatMap constGlobals cs
  ConstBitCast _ x -> constGlobals x
  ConstPtrToInt _ x -> constGlobals x
  ConstIntToPtr _ x -> constGlobals x
  ConstTrunc _ x -> constGlobals x
  ConstGep _ _ b idxs -> constGlobals b ++ concatMap constGlobals idxs
  ConstAdd a b -> constGlobals a ++ constGlobals b
  ConstSub a b -> constGlobals a ++ constGlobals b
  -- Leaf constants carry no globals (no wildcard) so a future
  -- 'LlvmConst' constructor fails the '-Wall -Werror' gate until it is
  -- classified here.
  ConstInt {} -> []
  ConstFloat {} -> []
  ConstDouble {} -> []
  ConstNull -> []
  ConstUndef -> []
  ConstPoison -> []
  ConstZeroInit -> []
  ConstCString {} -> []
  ConstDataArray {} -> []

-- | True when a constant launders a pointer through an integer
-- ('ConstPtrToInt'\/'ConstIntToPtr' anywhere inside).
constLaunders :: LlvmConst -> Bool
constLaunders c = case c of
  ConstPtrToInt _ _ -> True
  ConstIntToPtr _ _ -> True
  ConstBitCast _ x -> constLaunders x
  ConstTrunc _ x -> constLaunders x
  ConstGep _ _ b idxs -> constLaunders b || any constLaunders idxs
  ConstArray cs -> any constLaunders cs
  ConstVector cs -> any constLaunders cs
  ConstStruct cs -> any constLaunders cs
  ConstAdd a b -> constLaunders a || constLaunders b
  ConstSub a b -> constLaunders a || constLaunders b
  -- Non-composite constants launder nothing (no wildcard) so a future
  -- 'LlvmConst' constructor fails the '-Wall -Werror' gate until it is
  -- classified here.
  ConstInt {} -> False
  ConstFloat {} -> False
  ConstDouble {} -> False
  ConstNull -> False
  ConstUndef -> False
  ConstPoison -> False
  ConstZeroInit -> False
  ConstGlobalAddr {} -> False
  ConstCString {} -> False
  ConstDataArray {} -> False

-- | True for a redundant pointer-to-pointer constant bitcast over a
-- global address, mirroring the audit's constant gate.
constRedundant :: LlvmConst -> Bool
constRedundant c = case c of
  ConstBitCast TyPtr (ConstGlobalAddr _) -> True
  ConstBitCast (TyPtrAddr _) (ConstGlobalAddr _) -> True
  ConstBitCast _ x -> constRedundant x
  ConstTrunc _ x -> constRedundant x
  ConstGep _ _ b idxs -> constRedundant b || any constRedundant idxs
  ConstArray cs -> any constRedundant cs
  ConstVector cs -> any constRedundant cs
  ConstStruct cs -> any constRedundant cs
  ConstAdd a b -> constRedundant a || constRedundant b
  ConstSub a b -> constRedundant a || constRedundant b
  -- Non-bitcast constants are never redundant bitcasts (no wildcard)
  -- so a future 'LlvmConst' constructor fails the '-Wall -Werror' gate
  -- until it is classified here.
  ConstInt {} -> False
  ConstFloat {} -> False
  ConstDouble {} -> False
  ConstNull -> False
  ConstUndef -> False
  ConstPoison -> False
  ConstZeroInit -> False
  ConstGlobalAddr {} -> False
  ConstCString {} -> False
  ConstDataArray {} -> False
  ConstPtrToInt {} -> False
  ConstIntToPtr {} -> False

-- | True for opaque pointer destination types.
isPtrDest :: LlvmType -> Bool
isPtrDest TyPtr = True
isPtrDest (TyPtrAddr _) = True
-- Every other type is explicitly not a pointer destination (no
-- wildcard) so a future 'LlvmType' constructor fails the
-- '-Wall -Werror' gate until it is classified here.
isPtrDest TyVoid = False
isPtrDest (TyInt _) = False
isPtrDest TyFloat = False
isPtrDest TyDouble = False
isPtrDest (TyArray _ _) = False
isPtrDest (TyVector _ _) = False
isPtrDest (TyStruct _ _) = False
isPtrDest (TyFun _ _ _) = False
isPtrDest TyLabel = False
isPtrDest TyMetadata = False

-- | True when a value statically carries an opaque pointer, mirroring
-- the audit's operand classification (argument\/temporary types plus
-- global addresses).
isPtrOperand :: Map Int LlvmType -> Map Int LlvmType -> LlvmValue -> Bool
isPtrOperand atys itys v = case v of
  -- Only arguments, temporaries and global addresses count (no
  -- wildcard) so a future 'LlvmValue' constructor fails the
  -- '-Wall -Werror' gate until it is classified here.
  ValArg n -> isPtrTy (Map.lookup n atys)
  ValTmp k -> isPtrTy (Map.lookup k itys)
  ValGlobal _ -> False
  ValConst (ConstGlobalAddr _) -> True
  ValConst _ -> False
  ValConstTy _ _ -> False
  where
    isPtrTy :: Maybe LlvmType -> Bool
    isPtrTy (Just TyPtr) = True
    isPtrTy (Just (TyPtrAddr _)) = True
    isPtrTy _ = False
