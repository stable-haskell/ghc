-- SPDX-License-Identifier: Apache-2.0
-- | Canonical production-RTS lowering: @MSTG 3.0 -> ClassFile v69@
-- directly against @ghcjvm.rts.*@.
--
-- This is the @--rts-abi=production@ leg. The emitted Haskell class
-- extends the REAL production @ghcjvm.rts.Code@, carries a REAL
-- @ghcjvm.rts.Info@ descriptor (built with the canonical
-- @blockWithFormal@ constructor per ADR 0018 §8 R-6), and references
-- only Loader-allowlisted owners (@ghcjvm.rts.Code\/Info\/Fiber@ and
-- the @java.lang@ allowlist), so it passes the REAL
-- @ghcjvm.rts.Loader.check@ on the default profile (see Note
-- [Loader Compatibility of the Slice-1 Code Class]). The self-gate
-- below additionally refuses any @bridge\/rt@ split leak. Host
-- duties -- priming a @Fiber@, dispatching through the REAL
-- @ghcjvm.rts.Dispatcher@, printing the @Fiber.w[0]@ result through
-- @java.io@ -- live in a SEPARATE host launcher class
-- (@<code-class>$Host@, superclass @java.lang.Object@, never a guest
-- class and never passed to @Loader.check@), because the Loader
-- allowlist rightly refuses @java\/lang\/System@,
-- @java\/io\/PrintStream@ and @ghcjvm\/rts\/Dispatcher@ inside guest
-- code. The jar runs with @ghc-jvm-rts.jar@ on the class path,
-- launching the host class (the program's declared main class):
--
-- @
-- java -cp ghc-jvm-rts.jar:prog.jar 'mstg.prod.Main$Host'
-- @
--
-- Coverage (Slice 1): straight-line 64-bit integer kernels. The entry
-- body must reduce to nested @MLet@ (non-recursive), @MVar@,
-- @MLit@ (@NumberLit@), @MOp@ over the allowlisted @Int#@\/@Word#@
-- primops, single-alternative @MCase@ unboxing, 1-field @MCon@
-- unboxing, and @MTick@\/@MChargeBytes@ passthrough. Everything else
-- (closures, multi-alternative case, recursion, heap constructors,
-- foreign ops, double\/char\/string literals) is refused fail-closed
-- with the offending node named: full closure-converted lowering is
-- staged, not silently approximated. Long (64-bit) arithmetic matches
-- GHC @Int#@\/@Word#@ wrap semantics exactly; the kernel result rides
-- the @Fiber.w[0]@ word lane back to the host launcher, which prints
-- it with @PrintStream.println(long)@, so observed stdout is
-- identical to native output for in-range kernels.
--
-- Zero @java@ calls at compile time ('INV-COMP-006'): output is
-- verified structurally in pure Haskell (magic, version, owner gate)
-- and live with @java -cp@ execution.
module JvmProductionLower
  ( ProductionProgram (..)
  , lowerProductionModule
  , productionMainClass
  , productionCodeClass
  , productionHostClass
  , productionJar
  , kernelCoverage
  , supportedKernelPrimops
  -- * Track H Slice 2: multi-module closure tier
  , ProductionLink (..)
  , lowerProductionProgram
  , lowerProductionArchive
  , lowerProductionArchiveWith
  , productionModuleClass
  , packageProductionLink
  , closureCoverage
  ) where

import Control.Applicative ((<|>))
import qualified Data.Bifunctor as Bifunctor
import Data.Bits (shiftR, (.&.))
import Data.Char (ord)
import Data.Int (Int64)
import Data.List (sort, sortOn)
import Data.Word (Word8)
import qualified Data.ByteString as BS
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import JarWriter (writeJar)
import qualified JvmClosureLower as Closure
  ( checkCpLimit, checkFrameDelta, checkLocalSlot, checkU2Limit
  , checkUtf8Limit, escapeBase, localSlotSize, mutf8ByteLength )
import qualified JvmPrimopLower as Primop (unsignedDivRemCall)
import qualified LinkMetadata as LM
import JvmProductionStatics (pinnedDataLoad, heapConstructors, pinnedReadOnlyData, staticTables)
import PkgCasFormat (utf8Encode)
import MstgAst
  ( MstgAlt (..)
  , MstgAltCon (..)
  , MstgAltType (..)
  , MstgArg (..)
  , MstgBind (..)
  , MstgBinder (..)
  , MstgConLayout (..)
  , MstgDataCon (..)
  , MstgExpr (..)
  , MstgExternal (..)
  , MstgIdent (..)
  , MstgItem (..)
  , MstgLit (..)
  , MstgModule (..)
  , MstgOp (..)
  , MstgRep (..)
  , MstgRhs (..)
  , MstgTyCon (..)
  , miName
  , boundBindersItem
  )
import MstgTotal (indexList)

-- Note [Shared linear-dedup and classifier sets]
-- Several analyzers used to dedupe with a local quadratic @nubOn@
-- (@x : nubOn key (filter ...)@) and to filter by key with a nested
-- linear scan (@any ((== key ident) . key)@). Every site now shares
-- 'nubOnKey' (single pass, order-preserving, first occurrence wins)
-- and 'Set'-based membership: identical outputs, linear work, and no
-- per-call list allocation.

-- | Order-preserving dedup by key: first occurrence wins. Linear in
-- the input; the result is element-for-element the old quadratic
-- @nubOn@ result.
nubOnKey :: Ord k => (a -> k) -> [a] -> [a]
nubOnKey key = go Set.empty
  where
    go _ [] = []
    go seen (x : rest)
      | Set.member k seen = go seen rest
      | otherwise = x : go (Set.insert k seen) rest
      where k = key x

-- Word-lane representation spellings (see 'repLane').
wordLaneReps :: Set.Set String
wordLaneReps = Set.fromList
  ["int", "int8", "int16", "int32", "int64"
  , "word", "word8", "word16", "word32", "word64", "double", "float"]

-- Reference-lane representation spellings (see 'repLane').
refLaneReps :: Set.Set String
refLaneReps = Set.fromList ["lifted", "addr", "unlifted", "boxed"]

-- Linker-vocabulary representation spellings (see 'repValid').
validReps :: Set.Set String
validReps = Set.fromList
  ["lifted", "unlifted", "boxed", "addr", "int", "int64"
  , "word", "word64", "int8", "int16", "int32"
  , "word8", "word16", "word32", "double", "float"]

-- Kernel binary primops over 64-bit lanes (see 'lowerPrimop').
-- Unsigned word division\/remainder are deliberately absent: they
-- lower through 'Primop.unsignedDivRemCall' (see Note [Unsigned
-- word division in the production kernel] at 'lowerPrimop'), never
-- through the signed lane ops below.
kernelBinopNames :: Set.Set String
kernelBinopNames = Set.fromList
  [ "+#", "-#", "*#", "quotInt#", "remInt#", "and#", "or#", "xor#"
  , "plusWord#", "subWord#", "timesWord#" ]

-- Kernel conversion primops that erase to identity (see 'lowerPrimop').
kernelConvNames :: Set.Set String
kernelConvNames = Set.fromList ["int2Word#", "word2Int#"]

-- Kernel shift primops (see 'lowerPrimop').
kernelShiftNames :: Set.Set String
kernelShiftNames = Set.fromList ["uncheckedShiftL#", "uncheckedShiftRL#", "uncheckedShiftRA#"]

-- Unsigned comparison primops (see 'isUnsigned').
unsignedCmpNames :: Set.Set String
unsignedCmpNames = Set.fromList
  ["eqWord#", "neWord#", "ltWord#", "leWord#", "gtWord#", "geWord#"
  , "eqWord64#", "neWord64#", "ltWord64#", "leWord64#", "gtWord64#", "geWord64#"
  , "eqChar#", "neChar#", "ltChar#", "leChar#", "gtChar#", "geChar#"]

-- ---------------------------------------------------------------------------
-- Public surface
-- ---------------------------------------------------------------------------

-- | One compiled production program: the main class binary name plus
-- every emitted class file as @(binary-name, bytes)@ with @/@.
data ProductionProgram = ProductionProgram
  { prodMainClass :: String
  , prodClasses :: [(String, BS.ByteString)]
  } deriving (Eq, Show)

-- | Human-readable coverage boundary of this slice (also rendered by
-- the canonical-RTS check on refusal).
kernelCoverage :: String
kernelCoverage =
  "production slice 1: straight-line Int#/Word# kernels "
    ++ "(MLet/MVar/MLit/MOp/MApp-Int-class-op/MCase-1alt/MCon-1field/MTick/MChargeBytes, "
    ++ "top-level satellite binders inlined); "
    ++ "closures, recursion, multi-case, and heap constructors are staged"

-- | Allowlisted kernel primops (GHC @MPrimOp@ spellings, matching the
-- 'JvmPrimopLower' lane inventory for @Int#@\/@Word#@ arithmetic).
supportedKernelPrimops :: [String]
supportedKernelPrimops =
  [ "+#", "-#", "*#"
  , "plusWord#", "subWord#", "timesWord#"
  , "quotInt#", "remInt#", "quotWord#", "remWord#"
  , "quotWord64#", "remWord64#"
  , "negateInt#", "not#"
  , "and#", "or#", "xor#"
  , "uncheckedShiftL#", "uncheckedShiftRL#", "uncheckedShiftRA#"
  , "int2Word#", "word2Int#"
  ]

-- Note [Loader Compatibility of the Slice-1 Code Class]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The slice-1 @Code@ class previously carried its own
-- @main(String[])@ that primed a @Fiber@, dispatched through
-- @ghcjvm.rts.Dispatcher@, printed via @java.io.PrintStream@ and
-- exited via @java.lang.System.exit@. HotSpot accepted that class
-- (@-Xverify:all@ clean), but the REAL @ghcjvm.rts.Loader.check@
-- refused it on the default profile: its constant-pool allowlist
-- admits only the RTS guest list plus @java.lang.Object\/String\/
-- Long\/Integer\/Double\/Float\/Math\/ArithmeticException@, so
-- @java\/lang\/System@ (observed first), @java\/io\/PrintStream@ and
-- @ghcjvm\/rts\/Dispatcher@ are all outside it (the @allowed@
-- constant-pool scan over @RTS_ALLOWLIST@\/@JAVA_ALLOWLIST@ in
-- @Loader.java@; the production Loader is unchanged by this slice).
-- The repair keeps guest code guest-only: @run@ now deposits the
-- 64-bit result in the @Fiber.w[0]@ word lane and returns
-- @Abi.DONE@, referencing only allowlisted owners (@Code@, @Info@,
-- @Fiber@ including its @w@ word-bank field, @java.lang.String@,
-- and @java.lang.Long@ for unsigned word division); every host duty
-- moved verbatim into the separate @<code>$Host@ launcher class,
-- which extends
-- @java.lang.Object@, is launched by name, and is never presented
-- to @Loader.check@. Integrators therefore @Loader.check@ exactly
-- the code class -- @Loader.check(code, code, bytes)@ with the
-- module prefix equal to the class's own internal name -- and run
-- the host class on @ghc-jvm-rts.jar@ + the program jar.
-- See Note [Loader Compatibility of the Slice-1 Code Class].

-- | Binary name of the emitted Haskell @Code@ class for a module:
-- the class integrators pass to @ghcjvm.rts.Loader.check@ (with the
-- prefix equal to this name). Guest code lives under @mstg\/prod@,
-- never under the RTS-owned @ghcjvm\/rts@ namespace (the Loader
-- allowlist and package sealing stay intact).
productionCodeClass :: MstgModule -> String
productionCodeClass mm = "mstg/prod/" ++ Closure.escapeBase (mstgName mm)

-- | Binary name of the separate host launcher class for a module:
-- @productionCodeClass ++ "$Host"@. It extends @java.lang.Object@,
-- primes the @Fiber@, dispatches through @ghcjvm.rts.Dispatcher@
-- and prints @Fiber.w[0]@. It is host code, not a guest class:
-- never pass it to @Loader.check@ (which rightly requires every
-- checked class to extend @ghcjvm.rts.Code@).
productionHostClass :: MstgModule -> String
productionHostClass mm = productionCodeClass mm ++ "$Host"

-- | Binary name of the emitted main (launch) class for a module:
-- the host launcher. Launch it by this name, e.g.
-- @java -cp ghc-jvm-rts.jar:prog.jar mstg.prod.<Mod>$Host@ (quote
-- the @$@ for shells). The Haskell @Code@ class is
-- 'productionCodeClass'; 'ProductionProgram' carries the host name
-- in its main-class field so @java -cp ... <main>@ works as before.
productionMainClass :: MstgModule -> String
productionMainClass = productionHostClass

-- | Lower one module through the post-optimization kernel grammar to a
-- runnable production program. The named entry (or the first
-- top-level binder when it is absent) must be a nullary closure,
-- thunk, single-entry binding, or single-argument static constructor
-- whose body is a straight-line integer kernel.
lowerProductionModule :: MstgModule -> String -> Either String ProductionProgram
lowerProductionModule mm entry = do
  rhs <- resolveEntryRhs mm entry
  body <- unwrapRhs rhs
  let cls = productionCodeClass mm
      hostCls = productionHostClass mm
      st0 = freshLower cls (topKernelTable mm entry)
  (ops, st1) <- lowerKernelBody body st0
  bytes <- assembleProductionClass cls (mstgName mm ++ ".main") ops (lsNext st1)
  hostBytes <- assembleProductionHostClass hostCls cls
  let prog = ProductionProgram hostCls [(cls, bytes), (hostCls, hostBytes)]
  prodGate prog >> return prog

-- | Pack a production program as a deterministic @.jar@ (entries sort
-- by path; the writer fixes timestamps). No manifest @Main-Class@:
-- launch spells the main class explicitly -- the @prodMainClass@
-- host launcher (@java -cp ghc-jvm-rts.jar:prog.jar
-- 'mstg.prod.Main$Host'@) -- which needs @ghc-jvm-rts.jar@ (for
-- @Fiber@\/@Info@\/@Dispatcher@) plus this jar (guest @Code@ class
-- and host launcher) on the class path. The program
-- shape and the @bridge\/rt@ self-gate re-run here (see
-- Note [W293 Production Packaging Gate]): 'ProductionProgram' is
-- an exported constructor, so a hand-built program must never be
-- packed on the strength of a gate it never passed.
productionJar :: ProductionProgram -> Either String BS.ByteString
productionJar prog = do
  checkProgramShape prog
  prodGate prog
  writeJar Nothing entries
  where
    entries = [(name ++ ".class", bytes) | (name, bytes) <- sortOn fst (prodClasses prog)]

-- | Program-shape gate shared by every packaging path (see
-- Note [W293 Production Packaging Gate]): non-empty class set, no
-- empty or duplicate binary name, and the declared main class
-- present among the emitted classes.
checkProgramShape :: ProductionProgram -> Either String ()
checkProgramShape prog
  | null classes = Left "production-rts: empty program has no classes"
  | any (null . fst) classes =
      Left "production-rts: class with empty name in program"
  | otherwise = case firstDuplicate (map fst classes) of
      Just dup -> Left ("production-rts: duplicate class name " ++ dup)
      Nothing
        | prodMainClass prog `elem` map fst classes -> Right ()
        | otherwise -> Left ("production-rts: main class "
            ++ prodMainClass prog ++ " missing from program")
  where
    classes = prodClasses prog

-- | First duplicated name in a list, by sorting and scanning
-- adjacent pairs; 'Nothing' when every name is unique.
firstDuplicate :: [String] -> Maybe String
firstDuplicate names = go (sort names)
  where
    go (a : b : rest)
      | a == b = Just a
      | otherwise = go (b : rest)
    go _ = Nothing

-- ---------------------------------------------------------------------------
-- Entry resolution
-- ---------------------------------------------------------------------------
--
-- Note [W293 Production Packaging Gate]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'lowerProductionModule' and 'lowerProductionProgram' gate their
-- output with 'prodGate' at lowering time, but 'ProductionProgram'
-- and 'ProductionLink' are exported constructors: any caller can
-- assemble a program value directly. Every packaging path
-- ('productionJar', 'packageProductionLink') therefore re-runs
-- 'checkProgramShape' (non-empty, unique names, main present) and
-- 'prodGate' before writing a jar byte, and refuses duplicate jar
-- entry paths across the class and manifest rows. Duplicate input
-- modules are refused in 'lowerProductionProgram' before planning:
-- two same-named modules would otherwise emit two same-named owner
-- classes and silently shadow one another in the jar.
-- See Note [W293 Production Packaging Gate].

-- | Top-level binds across all binding groups, in module order.
topBinds :: MstgModule -> [(String, MstgRhs)]
topBinds mm =
  [ (miName (binderIdent binder), rhs)
  | MBindGroup _ binds <- mstgItems mm
  , MstgBind binder rhs <- binds
  ]

-- | Resolve the entry right-hand side: the requested binder when
-- bound, else the first top-level binder. Fails closed on
-- binder-less modules.
resolveEntryRhs :: MstgModule -> String -> Either String MstgRhs
resolveEntryRhs mm entry = case filter ((== entry) . fst) (topBinds mm) of
  ((_, rhs) : _) -> Right rhs
  [] -> case topBinds mm of
    ((_, rhs) : _) -> Right rhs
    [] -> Left "production-rts: module has no top-level bindings"

-- | Unwrap an entry right-hand side to its kernel body. Only nullary
-- closures, thunks, single-entry bindings, and single-argument static
-- constructors are kernels; anything applied or multi-argument is a
-- staged shape.
unwrapRhs :: MstgRhs -> Either String MstgExpr
unwrapRhs (MThunk e) = Right e
unwrapRhs (MSingleEntry e) = Right e
unwrapRhs (MConRhs _ _ [arg] _) = Right (argExpr arg)
unwrapRhs (MClosure _ _ _ [] body _ _) = Right body
unwrapRhs (MClosure _ _ _ args _ _ _) =
  Left ("production-rts: entry takes " ++ show (length args)
    ++ " arguments (" ++ kernelCoverage ++ ")")
unwrapRhs (MConRhs _ _ args _) =
  Left ("production-rts: entry constructor has " ++ show (length args)
    ++ " fields (" ++ kernelCoverage ++ ")")
unwrapRhs (MSelector _ _ _) =
  Left ("production-rts: selector entry (" ++ kernelCoverage ++ ")")

-- | Simple top-level kernel bodies addressable by name, for the
-- satellite binders GHC's StgToMstg lift generates at @-O0@ (e.g.
-- @entry_sat__v_..._u0 = I# 65536@ referenced from a boxed @Num@
-- class-op application; see Note [GHC-Generated Boxed Int Entries]).
-- Only bodies 'unwrapRhs' accepts enter the table, and the entry
-- itself is excluded so resolution can never cycle back into the
-- entry point. Anything else stays a free-variable refusal.
topKernelTable :: MstgModule -> String -> [(MstgIdent, MstgExpr)]
topKernelTable mm entry =
  [ (ident, body)
  | MBindGroup _ binds <- mstgItems mm
  , MstgBind b rhs <- binds
  , let ident = binderIdent b
  , miName ident /= entry
  , Right body <- [unwrapRhs rhs]
  ]

-- Note [GHC-Generated Boxed Int Entries]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Real pinned-GHC capture (--dump-bmstg) of a boxed @Int@ entry at
-- @-O0@ is NOT a bare primop: @entry = 65536 * 65536@ lowers to an
-- updatable CAF whose body is the @Num@ class-op application
-- @MApp (*) [$fNumInt, entry_sat_u1, entry_sat_u0]@, with each
-- satellite a top-level @I#@ constructor binder. At @-O1@ the same
-- source folds to a bare literal, which is why hand-built primop
-- kernels passed while real @-O0@ capture refused. The repair is
-- the general boxed-@Int@ shape, not a per-source shortcut: an
-- @MApp@ whose head is the @GHC.Internal.Num@ @+@\\/@-@\\/@*@ class
-- op applied to the @$fNumInt@ dictionary and two operands lowers
-- through the corresponding @Int#@ primop (64-bit wrap identical),
-- and a free variable naming a simple top-level satellite binder
-- ('topKernelTable') inlines that binder's kernel body under a
-- cycle guard. Any other dictionary, head, or free variable still
-- refuses fail-closed.
-- See Note [GHC-Generated Boxed Int Entries].

-- | The @Int#@ primop spelling for a boxed @Num@ class-op
-- application @f $fNumInt a b@, when @f@ is @+@\\/@-@\\/@*@.
intClassOpPrimop :: MstgIdent -> [MstgArg] -> Maybe (String, MstgArg, MstgArg)
intClassOpPrimop f [MVarArg d, a, b]
  | f == numName (miName f), d == numName "$fNumInt" = do
      prim <- lookup (miName f) [("+", "+#"), ("-", "-#"), ("*", "*#")]
      pure (prim, a, b)
  where
    numName n = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Num") "v" n Nothing Nothing
intClassOpPrimop _ _ = Nothing

argExpr :: MstgArg -> MstgExpr
argExpr (MVarArg ident) = MVar ident
argExpr (MLitArg lit) = MLit lit

-- ---------------------------------------------------------------------------
-- Kernel lowering (expression -> JVM long ops)
-- ---------------------------------------------------------------------------

-- | Lowering state: owner class plus the next free local slot. Slots
-- 0-4 of @run@ are taken (@this@, @label@, @fiber@, long temp);
-- let-bound longs allocate from slot 5 upward (two words each).
data LowerState = LowerState
  { lsOwner :: String
  , lsNext :: Int
  , lsTop :: Map.Map MstgIdent MstgExpr
  , lsActive :: Set.Set MstgIdent
  , lsComputed :: Map.Map MstgIdent Int
  } deriving (Eq, Show)

freshLower :: String -> [(MstgIdent, MstgExpr)] -> LowerState
freshLower cls tops = LowerState cls 5 (Map.fromList tops) Set.empty Map.empty

type Env = [(MstgIdent, Int)]

-- | Lower a kernel body to @run@ ops (leaves one JVM long on the
-- stack) while allocating let slots.
lowerKernelBody :: MstgExpr -> LowerState -> Either String ([Op], LowerState)
lowerKernelBody body st = lowerExpr [] body st

-- | Lower one kernel expression (result: one long on the stack).
lowerExpr :: Env -> MstgExpr -> LowerState -> Either String ([Op], LowerState)
lowerExpr _ (MLit lit) st = do
  value <- longLit lit
  Right ([OPushLong value], st)
lowerExpr env (MVar ident) st = case lookup ident env of
  Just slot -> Right ([OLoadLong slot], st)
  Nothing
    | Just slot <- Map.lookup ident (lsComputed st) -> Right ([OLoadLong slot], st)
    | Set.member ident (lsActive st) ->
        Left ("production-rts: recursive top-level variable " ++ miName ident)
    | Just body <- Map.lookup ident (lsTop st) -> do
        -- Top-level RHSs are closed over other tops, never the caller's
        -- local scope. This tier is straight-line, so a slot written at
        -- first use dominates all later uses, including shared DAGs.
        (ops, st1) <- lowerExpr [] body st {lsActive = Set.insert ident (lsActive st)}
        let slot = lsNext st1
            st2 = st1 {lsActive = lsActive st, lsNext = slot + 2,
                       lsComputed = Map.insert ident slot (lsComputed st1)}
        Right (ops ++ [OStoreLong slot, OLoadLong slot], st2)
    | otherwise -> Left ("production-rts: free variable " ++ miName ident
                         ++ " (" ++ kernelCoverage ++ ")")
lowerExpr env (MApp f args) st = case intClassOpPrimop f args of
  Just (prim, a, b) -> lowerPrimop env (MPrimOp prim) [a, b] st
  Nothing -> Left ("production-rts: unsupported application " ++ miName f
    ++ " (" ++ kernelCoverage ++ ")")
lowerExpr env (MOp op args _ _) st = lowerPrimop env op args st
lowerExpr env (MLet False binds body) st = lowerLets env binds body st
lowerExpr _ (MLet True _ _) _ =
  Left ("production-rts: recursive let (" ++ kernelCoverage ++ ")")
lowerExpr env (MLetNoEscape False binds body) st = lowerLets env binds body st
lowerExpr _ (MLetNoEscape True _ _) _ =
  Left ("production-rts: recursive let-no-escape (" ++ kernelCoverage ++ ")")
lowerExpr env (MTick _ e) st = lowerExpr env e st
lowerExpr env (MChargeBytes _ e) st = lowerExpr env e st
lowerExpr env (MCon _ [arg]) st = lowerExpr env (argExpr arg) st
lowerExpr _ (MCon con _) _ =
  Left ("production-rts: multi-field constructor " ++ miName con
    ++ " (" ++ kernelCoverage ++ ")")
lowerExpr env (MCase scrut _ _ [MstgAlt _ binders rhs]) st = do
  (scrutOps, st1) <- lowerExpr env scrut st
  case binders of
    [] -> do
      (rhsOps, st2) <- lowerExpr env rhs st1
      Right (scrutOps ++ [OPop2] ++ rhsOps, st2)
    [binder] -> do
      let slot = lsNext st1
          st2 = st1 {lsNext = slot + 2}
      (rhsOps, st3) <- lowerExpr ((binderIdent binder, slot) : env) rhs st2
      Right (scrutOps ++ [OStoreLong slot] ++ rhsOps, st3)
    _ -> Left ("production-rts: multi-binder case alternative ("
      ++ kernelCoverage ++ ")")
lowerExpr _ (MCase {}) _ =
  Left ("production-rts: multi-alternative case (" ++ kernelCoverage ++ ")")
lowerExpr _ node _ =
  Left ("production-rts: unsupported expression "
    ++ take 160 (show node) ++ " (" ++ kernelCoverage ++ ")")

-- | Lower sequential non-recursive lets: each right-hand side must
-- itself be a kernel (thunk\/single-entry\/nullary-closure unwrapped).
lowerLets :: Env -> [MstgBind] -> MstgExpr -> LowerState -> Either String ([Op], LowerState)
lowerLets env [] body st = lowerExpr env body st
lowerLets env (MstgBind binder rhs : rest) body st = do
  unwrapped <- unwrapRhs rhs
  (rhsOps, st1) <- lowerExpr env unwrapped st
  let slot = lsNext st1
      st2 = st1 {lsNext = slot + 2}
  (restOps, st3) <- lowerLets ((binderIdent binder, slot) : env) rest body st2
  Right (rhsOps ++ [OStoreLong slot] ++ restOps, st3)

-- | Lower an @MOp@ application: every argument lowers to a long; the
-- primop folds them with one JVM long op. @not#@ is bitwise
-- complement (@xor -1@); conversions are identity on 64-bit lanes;
-- shifts convert the amount with @l2i@ (JVM long shifts take an int
-- amount masked to six bits, matching the unchecked GHC primops on
-- small amounts).
lowerPrimop :: Env -> MstgOp -> [MstgArg] -> LowerState -> Either String ([Op], LowerState)
-- Note [Unsigned word division in the production kernel]
-- @Word#@ values ride the JVM @long@ lane, so a word with the sign
-- bit set is a negative @long@ bit pattern. Signed @ldiv@\/@lrem@
-- would therefore divide it as a negative number (e.g.
-- @quotWord#(2^64-1, 7)@ yielding 0 instead of 2635249153387078802),
-- diverging from native @Word#@ semantics. The slice-1 kernel now
-- resolves @quotWord#@\/@remWord#@\/@quotWord64#@\/@remWord64#@
-- through 'Primop.unsignedDivRemCall' -- the same total classifier
-- the closure tier uses -- and emits the unsigned JDK helper call,
-- exactly mirroring native unsigned division. Signed
-- @quotInt#@\/@remInt@# stay on the signed lane ops.
lowerPrimop env (MPrimOp name) args st
  | Just (owner, meth, desc) <- Primop.unsignedDivRemCall name = do
      checkArity name args 2
      a0 <- argAt name args 0
      a1 <- argAt name args 1
      (aOps, st1) <- lowerExpr env (argExpr a0) st
      (bOps, st2) <- lowerExpr env (argExpr a1) st1
      Right (aOps ++ bOps ++ [OInvokeStatic owner meth desc], st2)
  | Set.member name kernelBinopNames = do
      checkArity name args 2
      a0 <- argAt name args 0
      a1 <- argAt name args 1
      (aOps, st1) <- lowerExpr env (argExpr a0) st
      (bOps, st2) <- lowerExpr env (argExpr a1) st1
      op <- case binOp name of
        Just found -> Right found
        Nothing -> Left ("production-rts: internal: no binop for " ++ name)
      Right (aOps ++ bOps ++ [op], st2)
  | name == "negateInt#" = do
      checkArity name args 1
      a0 <- argAt name args 0
      (aOps, st1) <- lowerExpr env (argExpr a0) st
      Right (aOps ++ [OLongNeg], st1)
  | name == "not#" = do
      checkArity name args 1
      a0 <- argAt name args 0
      (aOps, st1) <- lowerExpr env (argExpr a0) st
      Right (aOps ++ [OPushLong (-1), OLongXor], st1)
  | Set.member name kernelConvNames = do
      checkArity name args 1
      a0 <- argAt name args 0
      lowerExpr env (argExpr a0) st
  | Set.member name kernelShiftNames = do
      checkArity name args 2
      a0 <- argAt name args 0
      a1 <- argAt name args 1
      (aOps, st1) <- lowerExpr env (argExpr a0) st
      (bOps, st2) <- lowerExpr env (argExpr a1) st1
      op <- case shiftOp name of
        Just found -> Right found
        Nothing -> Left ("production-rts: internal: no shiftop for " ++ name)
      Right (aOps ++ bOps ++ [OLongToInt, op], st2)
  | otherwise =
      Left ("production-rts: unsupported primop " ++ name
        ++ " (" ++ kernelCoverage ++ ")")
lowerPrimop _ op _ _ =
  Left ("production-rts: unsupported operation "
    ++ take 120 (show op) ++ " (" ++ kernelCoverage ++ ")")

checkArity :: String -> [MstgArg] -> Int -> Either String ()
checkArity name args want
  | length args == want = Right ()
  | otherwise = Left ("production-rts: primop " ++ name ++ " has "
    ++ show (length args) ++ " arguments, want " ++ show want)

-- Total primop argument lookup. See Note [Total indexing over guarded
-- lists] in MstgTotal: every caller runs 'checkArity' first, so the
-- 'Nothing' branch is unreachable and fails closed instead of throwing.
argAt :: String -> [MstgArg] -> Int -> Either String MstgArg
argAt name args i = case indexList args i of
  Just a -> Right a
  Nothing -> Left ("production-rts: primop " ++ name
    ++ " argument index out of range: " ++ show i)

-- Total kernel op lookup. The caller guards on 'kernelBinopNames'
-- membership first, so 'Nothing' is unreachable and fails closed with
-- 'Left' instead of throwing (INV-QUAL-004: no 'error' bottoms).
binOp :: String -> Maybe Op
binOp "+#" = Just OLongAdd
binOp "-#" = Just OLongSub
binOp "*#" = Just OLongMul
binOp "plusWord#" = Just OLongAdd
binOp "subWord#" = Just OLongSub
binOp "timesWord#" = Just OLongMul
binOp "quotInt#" = Just OLongDiv
binOp "remInt#" = Just OLongRem
binOp "and#" = Just OLongAnd
binOp "or#" = Just OLongOr
binOp "xor#" = Just OLongXor
binOp _ = Nothing

-- Total shift op lookup ('Nothing' is unreachable behind the
-- 'kernelShiftNames' guard; it fails closed, never throws).
shiftOp :: String -> Maybe Op
shiftOp "uncheckedShiftL#" = Just OLongShl
shiftOp "uncheckedShiftRL#" = Just OLongShrL
shiftOp "uncheckedShiftRA#" = Just OLongShr
shiftOp _ = Nothing

-- Note [Word Literal Bit Patterns (heaplit)]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The Java oracle admits a @number@ literal in two steps, mirrored
-- exactly here: @Admission.decimalLiteral@ requires canonical ASCII
-- decimal (no @+@, no leading zeros except @\"0\"@ itself, no @-0@,
-- digits only, length and lexicographic bound check -- an unsigned
-- type has a null negative bound, so any @-@ refuses) with per-type
-- bounds (@int@\/@int64@: 9223372036854775808\/9223372036854775807,
-- @int8@: 128\/127, @int16@: 32768\/32767, @int32@: 2147483648\/
-- 2147483647, @word@\/@word64@: 18446744073709551615, @word8@: 255,
-- @word16@: 65535, @word32@: 4294967295), then @Codegen.literal@
-- parses signed types with @Long.parseLong@ and unsigned types with
-- @Long.parseUnsignedLong@. The resulting JVM @long@ bit pattern is
-- the value for signed types and @value \u2264 2^64-1@ wrapped to signed
-- for unsigned types; narrow values are already canonical (signed
-- decimal in the narrow range, unsigned decimal masked by its range),
-- so no further narrowing is applied or needed. Anything else --
-- out-of-range magnitudes that a bare @wrap64@ would silently fold
-- (e.g. @word64@ @18446744073709551616@ to @0@, @int8@ @128@ to
-- @-128@), a negative unsigned spelling, a non-canonical spelling
-- (@007@, @+5@, @0x10@, @5#@), or an unknown type spelling -- refuses
-- fail-closed instead of emitting a wrong bit pattern.
-- See Note [Word Literal Bit Patterns (heaplit)].

-- | The 64-bit pattern of a numeric literal, with the exact Java
-- bounds and canonical spelling of Note [Word Literal Bit Patterns
-- (heaplit)]. Signed types answer their signed value; unsigned types
-- answer the signed @long@ carrying the same bits.
wordLitValue :: String -> String -> Either String Integer
wordLitValue typ raw = case lookup typ boundsTable of
  Just (isSigned, mNegBound, posBound)
    | Just n <- canonicalDecimal mNegBound posBound raw ->
        Right (if isSigned then n else wrap64 n)
  _ -> bad
  where
    bad = Left ("production-rts: bad numeric literal " ++ typ ++ " " ++ raw)
    wrap64 :: Integer -> Integer
    wrap64 value = toInteger (fromInteger value :: Int64)
    -- (signed?, negative bound, positive bound); 'Nothing' negative
    -- bound is the unsigned row of @Admission.decimalLiteral@.
    boundsTable =
      [ ("int",    (True,  Just "9223372036854775808", "9223372036854775807"))
      , ("int64",  (True,  Just "9223372036854775808", "9223372036854775807"))
      , ("int8",   (True,  Just "128", "127"))
      , ("int16",  (True,  Just "32768", "32767"))
      , ("int32",  (True,  Just "2147483648", "2147483647"))
      , ("word",   (False, Nothing, "18446744073709551615"))
      , ("word64", (False, Nothing, "18446744073709551615"))
      , ("word8",  (False, Nothing, "255"))
      , ("word16", (False, Nothing, "65535"))
      , ("word32", (False, Nothing, "4294967295"))
      ]

-- | Canonical ASCII decimal within the given magnitude bounds, as
-- @Admission.decimalLiteral@: the digit-length and lexicographic
-- checks bound the magnitude before (and exactly as) the Java
-- length-then-compare test, so no digits are ever parsed past their
-- bound. 'Nothing' is every refusal Java makes.
canonicalDecimal :: Maybe String -> String -> String -> Maybe Integer
canonicalDecimal mNegBound posBound raw
  | null raw = Nothing
  | negative && mNegBound == Nothing = Nothing
  | digitsLen == 0 || digitsLen > length bound = Nothing
  | startsZero && (negative || digitsLen /= 1) = Nothing
  | any (\c -> c < '0' || c > '9') digits = Nothing
  | digitsLen == length bound && digits > bound = Nothing
  | otherwise = Just (if negative then negate magnitude else magnitude)
  where
    negative = case raw of
      ('-' : _) -> True
      _ -> False
    bound = case mNegBound of
      Just negBound | negative -> negBound
      _ -> posBound
    digits = case raw of
      ('-' : ds) -> ds
      ds -> ds
    startsZero = case digits of
      ('0' : _) -> True
      _ -> False
    digitsLen = length digits
    magnitude = foldl (\acc c -> acc * 10 + toInteger (fromEnum c - fromEnum '0')) 0 digits

-- | Lower an integer literal to a 64-bit value, through
-- 'wordLitValue' (see Note [Word Literal Bit Patterns (heaplit)]):
-- in-range literals keep their exact @Int#@\/@Word#@ pattern and
-- out-of-range or non-canonical spellings refuse.
longLit :: MstgLit -> Either String Integer
longLit (NumberLit typ raw) = case wordLitValue typ raw of
  Right value -> Right value
  Left _ -> Left ("production-rts: non-integer literal " ++ raw
    ++ " (" ++ kernelCoverage ++ ")")
longLit lit =
  Left ("production-rts: non-integer literal "
    ++ take 80 (show lit) ++ " (" ++ kernelCoverage ++ ")")

-- ---------------------------------------------------------------------------
-- Production gate
-- ---------------------------------------------------------------------------

-- | Self-gate: no emitted class may reference the toy @bridge\/rt@
-- namespace (byte-substring scan over our own output, mirroring
-- 'MstgToJvmClass.hasStackMapTable'). A split leak is refused here
-- with the class named, never emitted.
prodGate :: ProductionProgram -> Either String ()
prodGate prog = mapM_ checkClass (prodClasses prog)
  where
    checkClass (name, bytes)
      | hasBridgeRt bytes = Left ("production-rts: bridge/rt reference in " ++ name)
      | otherwise = Right ()

hasBridgeRt :: BS.ByteString -> Bool
hasBridgeRt bytes =
  let text = map (toEnum . fromEnum) (BS.unpack bytes) :: String
      needle = "bridge/rt/"
  in contains needle text
  where
    contains _ [] = False
    contains n hay@(_ : rest)
      | take (length n) hay == n = True
      | otherwise = contains n rest

-- ---------------------------------------------------------------------------
-- Class file emission (ClassFile v69, production owners only)
-- ---------------------------------------------------------------------------

codeCls, infoCls, fiberCls, dispatcherCls :: String
codeCls = "ghcjvm/rts/Code"
infoCls = "ghcjvm/rts/Info"
fiberCls = "ghcjvm/rts/Fiber"
dispatcherCls = "ghcjvm/rts/Dispatcher"

infoDesc, fiberDesc :: String
infoDesc = "Lghcjvm/rts/Info;"
fiberDesc = "Lghcjvm/rts/Fiber;"

-- | Minimal op set for production kernels (one guarded status check
-- in @main@, which carries an explicit @full_frame@).
data Op
  = OLabel String
  | OIfIcmpEq String
  | OLoadInt Int
  | OStoreInt Int
  | OLoadRef Int
  | OStoreRef Int
  | OLoadLong Int
  | OStoreLong Int
  | OPushLong Integer
  | OLdcString String
  | OBipush Int
  | OIConst0
  | OLongAdd | OLongSub | OLongMul | OLongDiv | OLongRem
  | OLongNeg | OLongAnd | OLongOr | OLongXor
  | OLongShl | OLongShr | OLongShrL
  | OLongToInt
  | OLastore
  | OLALoad
  | OPop2
  | OGetStatic String String String
  | OGetField String String String
  | OPutField String String String
  | OInvokeStatic String String String
  | OInvokeVirtual String String String
  | OInvokeSpecial String String String
  | ONew String
  | ODup
  | OAReturn | OIReturn | OReturn
  deriving (Eq, Show)

-- | Assemble one production class: a @Code@ subclass with the
-- canonical @Info@ field, @\<init\>@, @info@ and @run@ (no host
-- @main@: see Note [Loader Compatibility of the Slice-1 Code Class]).
-- Every referenced pool entry (including the field name\/descriptor)
-- is interned BEFORE the pool freezes, so no emitted index dangles.
assembleProductionClass :: String -> String -> [Op] -> Int -> Either String BS.ByteString
assembleProductionClass cls entryName kernelOps maxLocals = do
  (methods, pool1) <- assembleMethods cls entryName kernelOps maxLocals emptyPool
  (thisIdx, pool2) <- internClass cls pool1
  (superIdx, pool3) <- internClass codeCls pool2
  (srcIdx, pool4) <- internUtf8 "SourceFile" pool3
  (fileIdx, pool5) <- internUtf8 (lastSegment cls ++ ".java") pool4
  (fieldNameIdx, pool6) <- internUtf8 "info0" pool5
  (fieldDescIdx, pool7) <- internUtf8 infoDesc pool6
  poolBytes <- freezePool pool7
  let body = putU2 (poolCount pool7)
        ++ poolBytes
        ++ putU2 0x0031
        ++ putU2 thisIdx ++ putU2 superIdx
        ++ putU2 0
        ++ putU2 1
        ++ putU2 0x0012 ++ putU2 fieldNameIdx ++ putU2 fieldDescIdx ++ putU2 0
        ++ putU2 (length methods)
        ++ concat methods
        ++ putU2 1
        ++ putU2 srcIdx ++ putU4 2 ++ putU2 fileIdx
  Right (BS.pack (0xCA : 0xFE : 0xBA : 0xBE : 0 : 0 : 0 : 69 : body))
  where
    lastSegment name = reverse (takeWhile (/= '/') (reverse name))

assembleMethods :: String -> String -> [Op] -> Int -> Pool -> Either String ([[Word8]], Pool)
assembleMethods cls entryName kernelOps maxRunLocals pool0 = do
  (initBytes, pool1) <- assembleInit cls entryName pool0
  (infoBytes, pool2) <- assembleInfo cls pool1
  (runBytes, pool3) <- assembleRun cls kernelOps maxRunLocals pool2
  Right ([initBytes, infoBytes, runBytes], pool3)

-- | @\<init\>@: @super()@ then @info0 =
-- Info.blockWithFormal(this, 0, FUNCTION, name, 0, 0, 0, 0, 0)@.
-- @blockWithFormal@ is used because ADR 0018 §8 R-6 requires it of
-- production codegen (the all-zero lanes give formal arity 0).
assembleInit :: String -> String -> Pool -> Either String ([Word8], Pool)
assembleInit cls entryName pool0 = do
  (code, pool1) <- encodeOps pool0
    [ OLoadRef 0
    , OInvokeSpecial codeCls "<init>" "()V"
    , OLoadRef 0
    , OLoadRef 0
    , OIConst0
    , OBipush 1
    , OLdcString entryName
    , OIConst0, OIConst0, OIConst0, OIConst0, OIConst0
    , OInvokeStatic infoCls "blockWithFormal"
        "(Lghcjvm/rts/Code;IILjava/lang/String;IIIII)Lghcjvm/rts/Info;"
    , OPutField cls "info0" infoDesc
    , OReturn
    ]
  (nameIdx, pool2) <- internUtf8 "<init>" pool1
  (descIdx, pool3) <- internUtf8 "()V" pool2
  methodBytes nameIdx descIdx 0x0001 16 1 code Nothing pool3

-- | @info(int)@: return the canonical descriptor.
assembleInfo :: String -> Pool -> Either String ([Word8], Pool)
assembleInfo cls pool0 = do
  (code, pool1) <- encodeOps pool0
    [ OLoadRef 0
    , OGetField cls "info0" infoDesc
    , OAReturn
    ]
  (nameIdx, pool2) <- internUtf8 "info" pool1
  (descIdx, pool3) <- internUtf8 ("(I)" ++ infoDesc) pool2
  methodBytes nameIdx descIdx 0x0001 2 2 code Nothing pool3

-- | @run(int, Fiber)@: evaluate the kernel (one long), deposit it
-- in the @Fiber.w[0]@ word lane, and return @Abi.DONE@ (8, inlined:
-- @static final@ constants are compile-time constants on the JVM).
-- No host references: guest code stays inside the Loader allowlist
-- (see Note [Loader Compatibility of the Slice-1 Code Class]). The
-- epilogue peaks at four stack words (@w@ arrayref, index, loaded
-- long); @max_stack@ is the exact simulated kernel peak (see
-- 'kernelStackPeak'), never a fixed guess a deep kernel could exceed.
assembleRun :: String -> [Op] -> Int -> Pool -> Either String ([Word8], Pool)
assembleRun _cls kernelOps maxRunLocals pool0 = do
  peak <- kernelStackPeak kernelOps
  (code, pool1) <- encodeOps pool0
    (kernelOps ++
      [ OStoreLong 3
      , OLoadRef 2
      , OGetField fiberCls "w" "[J"
      , OIConst0
      , OLoadLong 3
      , OLastore
      , OBipush 8
      , OIReturn
      ])
  _ <- if maxRunLocals > 65535 then Left "production-rts: locals overflow" else Right ()
  (nameIdx, pool2) <- internUtf8 "run" pool1
  (descIdx, pool3) <- internUtf8 ("(I" ++ fiberDesc ++ ")I") pool2
  methodBytes nameIdx descIdx 0x0001 (max peak 4) maxRunLocals code Nothing pool3

-- | Exact operand-stack peak (in words; a long counts two) of a
-- kernel op list, by simulation. Kernel ops are only long pushes,
-- loads and stores, long binary\/unary ops, @l2i@ shift-amount
-- conversion and the unsigned word-division call, so every height
-- is exact; any other op is refused fail-closed rather than guessed
-- (a too-small @max_stack@ is a verifier\/Loader refusal, a
-- too-large one is silently tolerated but hides deep kernels).
kernelStackPeak :: [Op] -> Either String Int
kernelStackPeak ops = go ops 0 0
  where
    go [] _ peak = Right peak
    go (op : rest) height peak = do
      next <- opHeight op height
      go rest next (max peak next)
    opHeight (OPushLong _) h = Right (h + 2)
    opHeight (OLoadLong _) h = Right (h + 2)
    opHeight (OStoreLong _) h = Right (h - 2)
    opHeight OPop2 h = Right (h - 2)
    opHeight OLongAdd h = Right (h - 2)
    opHeight OLongSub h = Right (h - 2)
    opHeight OLongMul h = Right (h - 2)
    opHeight OLongDiv h = Right (h - 2)
    opHeight OLongRem h = Right (h - 2)
    opHeight OLongAnd h = Right (h - 2)
    opHeight OLongOr h = Right (h - 2)
    opHeight OLongXor h = Right (h - 2)
    opHeight OLongShl h = Right (h - 1)
    opHeight OLongShr h = Right (h - 1)
    opHeight OLongShrL h = Right (h - 1)
    opHeight OLongNeg h = Right h
    opHeight OLongToInt h = Right (h - 1)
    opHeight (OInvokeStatic _ _ _) h = Right (h - 2)
    opHeight other _ = Left ("production-rts: internal: op "
      ++ take 80 (show other) ++ " outside kernel stack simulation")

-- | Assemble the separate host launcher class: a plain
-- @java.lang.Object@ subclass (NOT a @Code@ guest class) whose
-- static @main(String[])@ builds the guest @Code@ instance through
-- its @\<init\>@, primes a standalone @Fiber@
-- (@Abi.DEFAULT_FUEL@ = 65536 inlined) with the canonical @Info@
-- obtained through the public @info(0)@ accessor, dispatches
-- through the REAL @Dispatcher.run@, exits 1 unless the fiber
-- reports @DONE@, and otherwise prints @Fiber.w[0]@ -- the exact
-- host duties the guest class carried before the Loader split (see
-- Note [Loader Compatibility of the Slice-1 Code Class]). The
-- single forward branch carries an explicit @full_frame@
-- (@StackMapTable@) for v69 verification. This class is launched
-- by name and must never be presented to @Loader.check@.
assembleProductionHostClass :: String -> String -> Either String BS.ByteString
assembleProductionHostClass hostCls cls = do
  (initBytes, pool1) <- assembleHostInit emptyPool
  (mainBytes, pool2) <- assembleMain cls pool1
  (thisIdx, pool3) <- internClass hostCls pool2
  (superIdx, pool4) <- internClass "java/lang/Object" pool3
  (srcIdx, pool5) <- internUtf8 "SourceFile" pool4
  (fileIdx, pool6) <- internUtf8 (lastSegment hostCls ++ ".java") pool5
  poolBytes <- freezePool pool6
  let body = putU2 (poolCount pool6)
        ++ poolBytes
        ++ putU2 0x0021
        ++ putU2 thisIdx ++ putU2 superIdx
        ++ putU2 0
        ++ putU2 0
        ++ putU2 2
        ++ concat [initBytes, mainBytes]
        ++ putU2 1
        ++ putU2 srcIdx ++ putU4 2 ++ putU2 fileIdx
  Right (BS.pack (0xCA : 0xFE : 0xBA : 0xBE : 0 : 0 : 0 : 69 : body))
  where
    lastSegment name = reverse (takeWhile (/= '/') (reverse name))

-- | Host @\<init\>@: plain @Object()@ super call.
assembleHostInit :: Pool -> Either String ([Word8], Pool)
assembleHostInit pool0 = do
  (code, pool1) <- encodeOps pool0
    [ OLoadRef 0
    , OInvokeSpecial "java/lang/Object" "<init>" "()V"
    , OReturn
    ]
  (nameIdx, pool2) <- internUtf8 "<init>" pool1
  (descIdx, pool3) <- internUtf8 "()V" pool2
  methodBytes nameIdx descIdx 0x0001 1 1 code Nothing pool3

-- | Host @main(String[])@: the former guest @main@, verbatim except
-- the canonical @Info@ now comes through the public @info(0)@
-- accessor (the @info0@ field is private to the guest class) and
-- the @DONE@ arm prints the word-lane result @Fiber.w[0]@ instead
-- of returning silently (printing used to happen inside @run@).
assembleMain :: String -> Pool -> Either String ([Word8], Pool)
assembleMain cls pool0 = do
  (code, okOff, pool1) <- encodeOpsLabeled pool0
    [ ONew cls, ODup
    , OInvokeSpecial cls "<init>" "()V"
    , OStoreRef 1
    , ONew fiberCls, ODup
    , OPushLong 65536
    , OBipush 64
    , OIConst0
    , OInvokeSpecial fiberCls "<init>" "(JIZ)V"
    , OStoreRef 2
    , OLoadRef 2
    , OLoadRef 1
    , OIConst0
    , OInvokeVirtual cls "info" ("(I)" ++ infoDesc)
    , OPutField fiberCls "next" infoDesc
    , OLoadRef 2
    , OInvokeStatic dispatcherCls "run" ("(" ++ fiberDesc ++ ")I")
    , OStoreInt 3
    , OLoadInt 3
    , OBipush 8
    , OIfIcmpEq "ok"
    , OBipush 1
    , OInvokeStatic "java/lang/System" "exit" "(I)V"
    , OLabel "ok"
    , OGetStatic "java/lang/System" "out" "Ljava/io/PrintStream;"
    , OLoadRef 2
    , OGetField fiberCls "w" "[J"
    , OIConst0
    , OLALoad
    , OInvokeVirtual "java/io/PrintStream" "println" "(J)V"
    , OReturn
    ]
  ok <- case okOff of
    Just off -> Right off
    Nothing -> Left "production-rts: missing ok label"
  let frame = Frame ok [VArr "[Ljava/lang/String;", VRef cls, VRef fiberCls, VInt] []
  (nameIdx, pool2) <- internUtf8 "main" pool1
  (descIdx, pool3) <- internUtf8 "([Ljava/lang/String;)V" pool2
  methodBytes nameIdx descIdx 0x0009 16 4 code (Just frame) pool3

methodBytes :: Int -> Int -> Int -> Int -> Int -> [Word8] -> Maybe Frame
            -> Pool -> Either String ([Word8], Pool)
methodBytes nameIdx descIdx access maxStack maxLocals code frame pool0 = do
  Closure.checkU2Limit "production-rts: max_stack" maxStack
  Closure.checkU2Limit "production-rts: max_locals" maxLocals
  Closure.checkU2Limit "production-rts: code_length" (length code)
  (codeIdx, pool1) <- internUtf8 "Code" pool0
  (attrExtra, pool2) <- case frame of
    Nothing -> Right ([], pool1)
    Just fr -> do
      (smtIdx, poolF) <- internUtf8 "StackMapTable" pool1
      (frameBytes, poolG) <- encodeFrame poolF fr
      let smtBody = putU2 1 ++ frameBytes
      Right ([putU2 smtIdx ++ putU4 (length smtBody) ++ smtBody], poolG)
  let attrBody = putU2 maxStack ++ putU2 maxLocals
        ++ putU4 (length code) ++ code
        ++ putU2 0
        ++ putU2 (length attrExtra) ++ concat attrExtra
  Right ( putU2 access ++ putU2 nameIdx ++ putU2 descIdx
    ++ putU2 1 ++ putU2 codeIdx ++ putU4 (length attrBody) ++ attrBody
    , pool2)

-- ---------------------------------------------------------------------------
-- Verification types and frames
-- ---------------------------------------------------------------------------

-- | Verification types for the explicit @full_frame@.
data VType
  = VInt
  | VRef String
  | VArr String
  deriving (Eq, Show)

-- | One explicit @full_frame@: absolute code offset, locals, stack
-- (empty here: the branch consumes both ints).
data Frame = Frame
  { frameOffset :: Int
  , frameLocals :: [VType]
  , frameStack :: [VType]
  } deriving (Eq, Show)

-- | Encode one explicit @full_frame@, threading the pool (verification
-- classes may add entries, which must land before the pool freezes).
encodeFrame :: Pool -> Frame -> Either String ([Word8], Pool)
encodeFrame pool (Frame off locals stack) = do
  Closure.checkU2Limit "production-rts: frame offset" off
  Closure.checkU2Limit "production-rts: frame locals" (length locals)
  Closure.checkU2Limit "production-rts: frame stack" (length stack)
  (localBytes, pool1) <- encodeVTypes pool locals
  (stackBytes, pool2) <- encodeVTypes pool1 stack
  Right ( (255 : putU2 off ++ putU2 (length locals) ++ localBytes
    ++ putU2 (length stack) ++ stackBytes)
    , pool2)
  where
    encodeVTypes p [] = Right ([], p)
    encodeVTypes p (v : rest) = do
      (bytes, p1) <- encodeVType p v
      (tails, p2) <- encodeVTypes p1 rest
      Right (bytes ++ tails, p2)

encodeVType :: Pool -> VType -> Either String ([Word8], Pool)
encodeVType pool VInt = Right ([1], pool)
encodeVType pool (VRef cls) = do
  (idx, pool1) <- internClass cls pool
  Right ((7 : putU2 idx), pool1)
encodeVType pool (VArr name) = do
  (idx, pool1) <- internClass name pool
  Right ((7 : putU2 idx), pool1)

-- ---------------------------------------------------------------------------
-- Constant pool
-- ---------------------------------------------------------------------------

data Cp
  = CpUtf8 String
  | CpInt Int
  | CpLong Integer
  | CpString Int
  | CpClass Int
  | CpNameAndType Int Int
  | CpFieldref Int Int
  | CpMethodref Int Int
  | CpMethodHandle Int Int
  | CpDynamic Int Int
  deriving (Eq, Ord, Show)

data Pool = Pool
  { unPool :: Map.Map Cp Int
  , poolNextFree :: Int
  } deriving (Show)

emptyPool :: Pool
emptyPool = Pool Map.empty 1

cpSlots :: Cp -> Int
cpSlots (CpLong _) = 2
cpSlots _ = 1

intern :: Cp -> Pool -> (Int, Pool)
intern entry (Pool mapping next) = case Map.lookup entry mapping of
  Just idx -> (idx, Pool mapping next)
  Nothing -> (next, Pool (Map.insert entry next mapping) (next + cpSlots entry))

internUtf8 :: String -> Pool -> Either String (Int, Pool)
internUtf8 text pool
  | any (\c -> ord c > 127) text = Left "production-rts: non-ASCII pool string"
  | otherwise = do
      -- Byte-counted bound: NUL-bearing pool texts (closure-tier
      -- name tables) encode to more bytes than characters, and the
      -- @u2@ length field must carry the byte count (see
      -- 'Closure.checkUtf8Limit').
      Closure.checkUtf8Limit "production-rts: utf8 constant" text
      Right (intern (CpUtf8 text) pool)

-- | Modified UTF-8 pool bytes (JVMS @4.4.7@): pool strings here are
-- ASCII (enforced by 'internUtf8'), so only NUL needs its two-byte
-- @0xC0 0x80@ form -- a raw zero byte is rejected by HotSpot's
-- constant-pool reader. The closure tier packs name tables with
-- NUL separators, so this path is load-bearing there.
utf8Bytes :: String -> [Word8]
utf8Bytes = concatMap enc
  where
    enc '\0' = [0xC0, 0x80]
    enc c = [fromIntegral (ord c)]

internClass :: String -> Pool -> Either String (Int, Pool)
internClass name pool = do
  (utfIdx, pool1) <- internUtf8 name pool
  Right (intern (CpClass utfIdx) pool1)

poolCount :: Pool -> Int
poolCount = poolNextFree

freezePool :: Pool -> Either String [Word8]
freezePool pool = do
  Closure.checkCpLimit "production-rts" (poolCount pool)
  fmap concat (mapM freeze (sortOn snd (Map.toList (unPool pool))))
  where
    freeze (CpUtf8 text, _) = Right (1 : putU2 (Closure.mutf8ByteLength text) ++ utf8Bytes text)
    freeze (CpInt n, _) = Right (3 : putU4 n)
    freeze (CpLong n, _) = Right (5 : putU8 n)
    freeze (CpString idx, _) = Right (8 : putU2 idx)
    freeze (CpClass idx, _) = Right (7 : putU2 idx)
    freeze (CpNameAndType n d, _) = Right (12 : putU2 n ++ putU2 d)
    freeze (CpFieldref c n, _) = Right (9 : putU2 c ++ putU2 n)
    freeze (CpMethodref c n, _) = Right (10 : putU2 c ++ putU2 n)
    freeze (CpMethodHandle kind ref, _) = Right (15 : fromIntegral kind : putU2 ref)
    freeze (CpDynamic bsm nat, _) = Right (17 : putU2 bsm ++ putU2 nat)

putU2 :: Int -> [Word8]
putU2 n = [fromIntegral ((n `shiftR` 8) .&. 0xFF), fromIntegral (n .&. 0xFF)]

putU4 :: Int -> [Word8]
putU4 n =
  [ fromIntegral ((n `shiftR` 24) .&. 0xFF)
  , fromIntegral ((n `shiftR` 16) .&. 0xFF)
  , fromIntegral ((n `shiftR` 8) .&. 0xFF)
  , fromIntegral (n .&. 0xFF)
  ]

putU8 :: Integer -> [Word8]
putU8 n = concatMap byte [56, 48, 40, 32, 24, 16, 8, 0]
  where
    byte sh = [fromIntegral ((n `shiftR` sh) .&. 0xFF)]

-- ---------------------------------------------------------------------------
-- Op encoding with label layout
-- ---------------------------------------------------------------------------

-- | Encoded chunk: sized bytes, a branch placeholder, or a label.
data Chunk
  = Emit [Word8]
  | Jump String
  | Mark String
  deriving (Eq, Show)

chunkSize :: Chunk -> Int
chunkSize (Emit bytes) = length bytes
chunkSize (Jump _) = 3
chunkSize (Mark _) = 0

chunkBytes :: Chunk -> [Word8]
chunkBytes (Emit bytes) = bytes
chunkBytes (Jump _) = [0x9F, 0, 0]
chunkBytes (Mark _) = []

-- | Positioned chunk after layout: the chunk plus its code offset.
data Placed = At Chunk Int deriving (Eq, Show)

-- | Encode ops to bytes (no labels expected; labels and branches are
-- refused: @run@, @info@, and @\<init\>@ are branchless).
encodeOps :: Pool -> [Op] -> Either String ([Word8], Pool)
encodeOps pool ops = do
  (byteLists, pool1) <- encodeAll pool ops
  Right (concat byteLists, pool1)
  where
    encodeAll p [] = Right ([], p)
    encodeAll _ (OLabel name : _) =
      Left ("production-rts: unexpected label " ++ name)
    encodeAll _ (OIfIcmpEq target : _) =
      Left ("production-rts: unexpected branch to " ++ target)
    encodeAll p (op : rest) = do
      (chunk, p1) <- encodeOp p op
      (tails, p2) <- encodeAll p1 rest
      case chunk of
        Emit bytes -> Right ((bytes : tails), p2)
        _ -> Left "production-rts: internal: unlabeled op emitted a label"

-- | Encode ops to bytes with label offsets. Returns bytes, the offset
-- of the @ok@ label when present, and the threaded pool. Two passes:
-- encode every op (branches stay placeholders), record label
-- offsets, then patch each branch delta.
encodeOpsLabeled :: Pool -> [Op] -> Either String ([Word8], Maybe Int, Pool)
encodeOpsLabeled pool ops = do
  (chunks, pool1) <- encodeAll pool ops
  (placed, labels) <- layout chunks 0 []
  bytes <- concat <$> mapM (patch labels) placed
  Right (bytes, lookup "ok" labels, pool1)
  where
    encodeAll p [] = Right ([], p)
    encodeAll p (OLabel name : rest) = do
      (chunks, p1) <- encodeAll p rest
      Right (Mark name : chunks, p1)
    encodeAll p (OIfIcmpEq target : rest) = do
      (chunks, p1) <- encodeAll p rest
      Right (Jump target : chunks, p1)
    encodeAll p (op : rest) = do
      (chunk, p1) <- encodeOp p op
      (chunks, p2) <- encodeAll p1 rest
      case chunk of
        Emit bytes -> Right (Emit bytes : chunks, p2)
        _ -> Left "production-rts: internal: unlabeled op emitted a label"
    layout [] _ labels = Right ([], labels)
    layout (Mark name : rest) off labels = do
      _ <- if lookup name labels == Nothing then Right ()
        else Left ("production-rts: duplicate label " ++ name)
      layout rest off ((name, off) : labels)
    layout (chunk : rest) off labels = do
      (tailCode, labels1) <- layout rest (off + chunkSize chunk) labels
      Right (At chunk off : tailCode, labels1)
    patch labels (At (Jump target) pos) = case lookup target labels of
      Nothing -> Left ("production-rts: unknown label " ++ target)
      Just dest ->
        let delta = dest - pos
        in if delta >= -32768 && delta < 32768
          then Right (0x9F : putI2 delta)
          else Left "production-rts: branch out of range"
    patch _ (At chunk _) = Right (chunkBytes chunk)

putI2 :: Int -> [Word8]
putI2 n = [fromIntegral ((n `shiftR` 8) .&. 0xFF), fromIntegral (n .&. 0xFF)]

-- | Non-short local load\/store bytes for @opcode@ at @slot@: the
-- @u1@ form below 256, the @wide@ form (@0xC4 opcode u2@) at or past
-- it, and a refusal past the @u2@ slot bound (never a truncated
-- @u1@ index naming a different local).
localSlotBytes :: Word8 -> Int -> Either String [Word8]
localSlotBytes opcode slot
  | slot >= 0 && slot < 256 = Right [opcode, fromIntegral slot]
  | otherwise = do
      Closure.checkLocalSlot "production-rts" slot
      Right ([0xC4, opcode] ++ putU2 slot)

-- | Slice-1 local load\/store chunk through 'localSlotBytes'.
localOp :: Pool -> Word8 -> Int -> Either String (Chunk, Pool)
localOp pool opcode slot = do
  bytes <- localSlotBytes opcode slot
  Right (Emit bytes, pool)

-- | Encode one op to a chunk, threading the constant pool.
encodeOp :: Pool -> Op -> Either String (Chunk, Pool)
encodeOp pool (OLabel name) = Right (Mark name, pool)
encodeOp pool (OIfIcmpEq target) = Right (Jump target, pool)
encodeOp pool (OLoadInt 0) = Right (Emit [0x1A], pool)
encodeOp pool (OLoadInt 1) = Right (Emit [0x1B], pool)
encodeOp pool (OLoadInt 2) = Right (Emit [0x1C], pool)
encodeOp pool (OLoadInt 3) = Right (Emit [0x1D], pool)
encodeOp pool (OLoadInt n) = localOp pool 0x15 n
encodeOp pool (OStoreInt 0) = Right (Emit [0x3B], pool)
encodeOp pool (OStoreInt 1) = Right (Emit [0x3C], pool)
encodeOp pool (OStoreInt 2) = Right (Emit [0x3D], pool)
encodeOp pool (OStoreInt 3) = Right (Emit [0x3E], pool)
encodeOp pool (OStoreInt n) = localOp pool 0x36 n
encodeOp pool (OLoadRef 0) = Right (Emit [0x2A], pool)
encodeOp pool (OLoadRef 1) = Right (Emit [0x2B], pool)
encodeOp pool (OLoadRef 2) = Right (Emit [0x2C], pool)
encodeOp pool (OLoadRef 3) = Right (Emit [0x2D], pool)
encodeOp pool (OLoadRef n) = localOp pool 0x19 n
encodeOp pool (OStoreRef 0) = Right (Emit [0x4B], pool)
encodeOp pool (OStoreRef 1) = Right (Emit [0x4C], pool)
encodeOp pool (OStoreRef 2) = Right (Emit [0x4D], pool)
encodeOp pool (OStoreRef 3) = Right (Emit [0x4E], pool)
encodeOp pool (OStoreRef n) = localOp pool 0x3A n
encodeOp pool (OLoadLong n) = localOp pool 0x16 n
encodeOp pool (OStoreLong n) = localOp pool 0x37 n
encodeOp pool (OPushLong n) = do
  let (idx, pool1) = intern (CpLong n) pool
  Right (Emit (0x14 : putU2 idx), pool1)
encodeOp pool (OLdcString text) = do
  (utfIdx, pool1) <- internUtf8 text pool
  let (strIdx, pool2) = intern (CpString utfIdx) pool1
  _ <- if strIdx < 256 then Right () else Left "production-rts: string pool overflow"
  Right (Emit [0x12, fromIntegral strIdx], pool2)
encodeOp pool (OBipush n)
  | n >= -128 && n < 128 = Right (Emit [0x10, fromIntegral (n .&. 0xFF)], pool)
  | otherwise = Left "production-rts: bipush out of range"
encodeOp pool OIConst0 = Right (Emit [0x03], pool)
encodeOp pool OLongAdd = Right (Emit [0x61], pool)
encodeOp pool OLongSub = Right (Emit [0x65], pool)
encodeOp pool OLongMul = Right (Emit [0x69], pool)
encodeOp pool OLongDiv = Right (Emit [0x6D], pool)
encodeOp pool OLongRem = Right (Emit [0x71], pool)
encodeOp pool OLongNeg = Right (Emit [0x75], pool)
encodeOp pool OLongAnd = Right (Emit [0x7F], pool)
encodeOp pool OLongOr = Right (Emit [0x81], pool)
encodeOp pool OLongXor = Right (Emit [0x83], pool)
encodeOp pool OLongShl = Right (Emit [0x79], pool)
encodeOp pool OLongShr = Right (Emit [0x7B], pool)
encodeOp pool OLongShrL = Right (Emit [0x7D], pool)
encodeOp pool OLongToInt = Right (Emit [0x88], pool)
encodeOp pool OLastore = Right (Emit [0x50], pool)
encodeOp pool OLALoad = Right (Emit [0x2F], pool)
encodeOp pool OPop2 = Right (Emit [0x58], pool)
encodeOp pool (OGetStatic owner name desc) = do
  (ref, pool1) <- fieldRef pool owner name desc
  Right (Emit (0xB2 : putU2 ref), pool1)
encodeOp pool (OGetField owner name desc) = do
  (ref, pool1) <- fieldRef pool owner name desc
  Right (Emit (0xB4 : putU2 ref), pool1)
encodeOp pool (OPutField owner name desc) = do
  (ref, pool1) <- fieldRef pool owner name desc
  Right (Emit (0xB5 : putU2 ref), pool1)
encodeOp pool (OInvokeStatic owner name desc) = do
  (ref, pool1) <- methodRef pool owner name desc
  Right (Emit (0xB8 : putU2 ref), pool1)
encodeOp pool (OInvokeVirtual owner name desc) = do
  (ref, pool1) <- methodRef pool owner name desc
  Right (Emit (0xB6 : putU2 ref), pool1)
encodeOp pool (OInvokeSpecial owner name desc) = do
  (ref, pool1) <- methodRef pool owner name desc
  Right (Emit (0xB7 : putU2 ref), pool1)
encodeOp pool (ONew owner) = do
  (idx, pool1) <- internClass owner pool
  Right (Emit (0xBB : putU2 idx), pool1)
encodeOp pool ODup = Right (Emit [0x59], pool)
encodeOp pool OAReturn = Right (Emit [0xB0], pool)
encodeOp pool OIReturn = Right (Emit [0xAC], pool)
encodeOp pool OReturn = Right (Emit [0xB1], pool)

fieldRef :: Pool -> String -> String -> String -> Either String (Int, Pool)
fieldRef pool owner name desc = do
  (clsIdx, pool1) <- internClass owner pool
  (nameIdx, pool2) <- internUtf8 name pool1
  (descIdx, pool3) <- internUtf8 desc pool2
  let (natIdx, pool4) = intern (CpNameAndType nameIdx descIdx) pool3
      (refIdx, pool5) = intern (CpFieldref clsIdx natIdx) pool4
  Right (refIdx, pool5)

methodRef :: Pool -> String -> String -> String -> Either String (Int, Pool)
methodRef pool owner name desc = do
  (clsIdx, pool1) <- internClass owner pool
  (nameIdx, pool2) <- internUtf8 name pool1
  (descIdx, pool3) <- internUtf8 desc pool2
  let (natIdx, pool4) = intern (CpNameAndType nameIdx descIdx) pool3
      (refIdx, pool5) = intern (CpMethodref clsIdx natIdx) pool4
  Right (refIdx, pool5)

-- ---------------------------------------------------------------------------
-- Track H Slice 2: multi-module closure tier
-- ---------------------------------------------------------------------------
--
-- While Slice 1 lowers single-module straight-line integer kernels
-- ('lowerProductionModule'), this tier lowers REAL multi-module Haskell
-- programs linked against @boot-archive@ and the canonical
-- @ghcjvm.rts.*@: every module becomes one @hs\/main\/<Mod>@ class
-- extending the real @ghcjvm.rts.Code@, with per-binding @Info@
-- descriptors (built by @Info.initPackedInfos@ in @\<init\>@ exactly
-- like @boot-archive@ classes), a @run(int, Fiber)@ tableswitch entry
-- table, instance @b\<N\>$direct@ workers, static @b\<N\>$sdirect@
-- forwarders (condy-loaded through @LinkerCondyBootstrap@), scalar
-- @$unboxed@ multi-result siblings ('UnboxedRet' carriers) and
-- branch-free total @$jvmDirect@ leaf workers. Heap values use the
-- canonical factories (@Con.make@\/@Con.of0@\/@new Con$R1\/R2\/W1\/W2@,
-- @Thunk.of0@\/@Thunk.of@, @Pap.ofFunction@, @Apply.apply*@) with
-- update/thunk-enter semantics (@ThunkUpdate@ frame,
-- @Thunk.enterForCaseReturn@, @Pap.enter@) and register/stack transfer
-- (@Fiber@ @r@\/@w@ lanes, @pushR@\/@popR@\/@pushW@\/@popW@,
-- @pushContinuation@, @reserve@).
--
-- This tier supports mixed reference and word registers, tuple
-- returns, constructor and literal cases, local thunks, lifted CAFs
-- and calls through linked module tables. Unsupported shapes are
-- diagnosed at the binding or class that requires them.
--
-- Launch: the packaged jar carries @hs\/main\/<Mod>.class@ plus one
-- @hs\/main\/<Mod>.link.json@ per module (real 'LinkMetadata'
-- manifests, round-trip validated) with a @ghcjvm.rts.Main@
-- manifest. Programs run through the RTS launcher
-- (@java -cp ghc-jvm-rts.jar:boot-archive.jar:prog.jar ghcjvm.rts.Main
-- prog.jar Module.entry N@), which prints the @Int#@ result itself, so
-- guest classes reference no @java.io@ at all and pass
-- @ghcjvm.rts.Loader.check@ on the default profile.
--
-- Staged (documented, not silent): @META-INF\/ghcjvm\/entry.json@ and
-- @JarMain@ launch need an @IO ()@ @:Main.main@ entry ('runMainIO'
-- driving), which needs the @State#@\/IO lowering tier; @State#@
-- (and hence any @IO@) is refused here, so no @entry.json@ is emitted
-- and @JarMain@ is not a launch path yet.

-- | Human-readable coverage boundary of the closure tier (rendered by
-- the canonical-RTS check on refusal).
closureCoverage :: String
closureCoverage =
  "production closure lowering: see the failing node for the unsupported shape"

-- | One linked multi-module production program: the entry module class
-- plus every emitted class and manifest.
data ProductionLink = ProductionLink
  { plProgram :: ProductionProgram
  , plManifests :: [(String, String)]
  } deriving (Eq, Show)

-- | Binary name of a closure-tier module class. Guest code lives under
-- @hs\/main@, the same namespace @boot-archive@ user modules use
-- (@hs\/ghc-internal\/...@), never under the RTS-owned @ghcjvm\/rts@
-- namespace. Dots are @z@-escaped by 'Closure.escapeBase', so
-- hierarchical module names stay slash-free.
productionModuleClass :: MstgModule -> String
productionModuleClass mm = "hs/main/" ++ Closure.escapeBase (mstgName mm)

-- | Lower several modules with one entry (@"Module.name"@, dotted
-- module plus binder) to a linked program. Fails closed when the entry
-- module\/binder is missing or the entry is not a one-@Int#@-to-@Int#@
-- function (the @ghcjvm.rts.Main@ launcher passes one @int@ and prints
-- one @int@).
lowerProductionProgram :: [MstgModule] -> String -> Either String ProductionLink
lowerProductionProgram mods entry = do
  (modName, bindName) <- splitEntry entry
  case firstDuplicate (map mstgName mods) of
    Just dup -> Left ("production-rts: duplicate module in link: " ++ dup)
    Nothing -> Right ()
  plans <- planProgram mods
  entryPlan <- case filter ((== modName) . mstgName . mpModule) plans of
    [] -> Left ("production-rts: entry module not linked: " ++ modName)
    (p : _) -> Right p
  entryBind <- case filter ((== bindName) . miName . cbIdent) (mpBinds entryPlan) of
    [] -> Left ("production-rts: entry binding not linked: " ++ entry)
    (b : _) -> Right b
  _ <- checkEntryShape entry entryBind
  classes <- mapM (lowerModuleClass plans) plans
  let prog = ProductionProgram (mpOwner entryPlan) classes
  manifests <- mapM planManifest plans
  let texts = map LM.encodeManifest manifests
  mapM_ checkManifestRoundTrip (zip3 plans manifests texts)
  prodGate prog >> return (ProductionLink prog (zip (map mpOwner plans) texts))

-- | Split @"Module.name"@ into @(module, binder)@ on the last dot.
splitEntry :: String -> Either String (String, String)
splitEntry entry =
  case break (== '.') (reverse entry) of
    (_, []) -> Left ("production-rts: entry has no module qualifier: " ++ entry)
    (revName, _ : revMod) ->
      Right (reverse revMod, reverse revName)

-- | The entry must take exactly one @int@ and return one @int@ (the
-- @Main@ launcher contract).
checkEntryShape :: String -> CodeBind -> Either String ()
checkEntryShape entry cb
  | cbWords cb == 1 && cbRefs cb == 0 && cbRes cb == ResW
      && cbArgReps cb == ["int"] && cbResReps cb == Just ["int"] = Right ()
  | otherwise = Left ("production-rts: entry must be Int# -> Int# (" ++ closureCoverage
      ++ "): " ++ entry ++ " has " ++ show (cbWords cb) ++ " words, "
      ++ show (cbRefs cb) ++ " refs, " ++ show (cbArgReps cb)
      ++ " -> " ++ show (cbResReps cb) ++ ")")

-- | Emit whole modules with no launcher. Plan all identities first and
-- reject any unsupported binding before publishing any artifact.
lowerProductionArchive :: [MstgModule] -> Either String ([(String, BS.ByteString)], BS.ByteString)
lowerProductionArchive = lowerProductionArchiveWith []

-- | Like 'lowerProductionArchive', but cross-module metadata may be
-- supplied by validated precompiled archive manifests (for example
-- the real @boot-archive@ @.link.json@ documents) instead of
-- recompiling those modules in the same run. When the archive is
-- nonempty, function signatures, constructor tags\/field reps and
-- @addr@\/@static@\/@caf@ slots are taken from the exact manifest
-- identities there and pinned boot rows never mask a miss; when it
-- is empty the same-run\/pinned behaviour is preserved exactly.
lowerProductionArchiveWith :: [LM.Manifest] -> [MstgModule] -> Either String ([(String, BS.ByteString)], BS.ByteString)
lowerProductionArchiveWith _archive [] = Left "production-rts: no boot modules"
lowerProductionArchiveWith archive modules = do
  plans <- planProgramWith archive modules
  mapM_ checkExecutable [cb | plan <- plans, cb <- mpBinds plan]
  manifests <- mapM planManifest plans
  let texts = map LM.encodeManifest manifests
  mapM_ checkManifestRoundTrip (zip3 plans manifests texts)
  classes <- mapM (lowerModuleClass plans) plans
  let docs = [(mpOwner plan ++ ".link.json", utf8Encode t) | (plan, t) <- zip plans texts]
  jar <- productionJarWith (docs ++ [(n ++ ".class", bytes) | (n, bytes) <- classes]) Nothing
  pure (classes, jar)
  where
    -- Executable top-level binds are reentrant functions with at
    -- least one formal, or lifted CAFs (see Note [Top-level lifted
    -- CAF definition]). A CAF is never encoded as a zero-arity
    -- FUNCTION: the Linker refuses a KindCaf label that does not
    -- name a THUNK info.
    checkExecutable cb
      | isLiftedCafBind cb = Right ()
      | otherwise = case cbRhs cb of
          -- Saturated join points lifted to top level carry their
          -- former captures as explicit parameters. Qualified global
          -- references remain in the free list and need no environment.
          MClosure update _ free (_:_) _ _ _
            | update `elem` ["reentrant", "jumped-to"]
            , cbArity cb > 0, all qualifiedGlobal free -> Right ()
          _ -> Left ("production-rts: unsupported top-level closure " ++ show (cbIdent cb))

    qualifiedGlobal ident = case (miUnit ident, miModule ident) of
      (Just _, Just _) -> True
      _ -> False

-- | Pack a linked program as a deterministic @.jar@: every class plus
-- its @.link.json@, sorted by path. The optional manifest main class
-- is documentary (launch spells the RTS launcher explicitly).
packageProductionLink :: ProductionLink -> Maybe String -> Either String BS.ByteString
packageProductionLink link mMain = do
  checkProgramShape prog
  prodGate prog
  case firstDuplicate (map fst entries) of
    Just dup -> Left ("production-rts: duplicate jar entry " ++ dup)
    Nothing -> Right ()
  productionJarWith entries mMain
  where
    prog = plProgram link
    classRows = [(name ++ ".class", bytes) | (name, bytes) <- prodClasses prog]
    manifestRows = [(owner ++ ".link.json", utf8Encode text) | (owner, text) <- plManifests link]
    entries = sortOn fst (classRows ++ manifestRows)

-- | Pack @(path, bytes)@ rows as a deterministic @.jar@.
productionJarWith :: [(String, BS.ByteString)] -> Maybe String -> Either String BS.ByteString
productionJarWith rows mMain =
  writeJar mMain (sortOn fst rows)

-- ---------------------------------------------------------------------------
-- Closure-tier analysis
-- ---------------------------------------------------------------------------

-- | A register lane: word (@J@) or reference (@Object@).
data CLane = WL | RL deriving (Eq, Show)

-- | The RTS returns an ordered sequence of physical register lanes.
-- Keep void and multi-value shapes distinct from a single pointer.
data ResShape = ResW | ResR | ResTuple [CLane] | ResForward deriving (Eq, Show)

-- | One compiled top-level (or local) code block.
data CodeBind = CodeBind
  { cbIdent :: MstgIdent
  , cbLabel :: Int
  , cbWords :: Int
  , cbRefs :: Int
  , cbArity :: Int
  , cbArgReps :: [String]
  , cbResReps :: Maybe [String]
  , cbRes :: ResShape
  , cbRhs :: MstgRhs
  -- Non-lane lexical locations injected into the worker environment
  -- by 'paramEnv': shared nullary join points captured by this
  -- worker (see Note [Shared join workers]). Empty except on
  -- capture workers built by 'localPap' and the join workers.
  , cbJoinLocs :: [(LocKey, Loc)]
  } deriving (Eq, Show)

-- | One constructor row (local or pinned boot).
data CtorRow = CtorRow
  { crIdent :: MstgIdent
  , crTag :: Integer
  , crRepArity :: Integer
  , crReps :: [String]
  } deriving (Eq, Show)

-- | One cross-module function import row.
data ImportRow = ImportRow
  { irIdent :: MstgIdent
  , irArity :: Int
  , irArgReps :: [String]
  , irResReps :: Maybe [String]
  } deriving (Eq, Show)

-- | Linker-filled @statics[]@ slot kind, mirroring the manifest
-- @statics@ row spellings the RTS @Linker@ dispatches on: @addr@
-- (an @Addr@ over the binding's hex @bytes@), @static@ (the shared
-- constructor value built from the binding's @static_def@), and
-- @caf@ (the Linker-filled @Thunk.cafThunk@ cell; lazy uses load
-- it unevaluated, WHNF demand forces it -- see 'staticSlotLoad'
-- and 'lowerAppTail').
data StaticSlotKind = SlotAddr | SlotStatic | SlotCaf deriving (Eq, Show)

-- | Manifest spelling of a 'StaticSlotKind' (@Linker@ dispatch key).
staticSlotKindText :: StaticSlotKind -> String
staticSlotKindText SlotAddr = "addr"
staticSlotKindText SlotStatic = "static"
staticSlotKindText SlotCaf = "caf"

-- | One planned @statics[]@ slot: the exact manifest identity it
-- names, its index (the position in 'LM.manifestStatics', which is
-- the index class loads push), and its fill kind. Own-module slots
-- name this module's @addr@\/@static@ bindings; cross-module slots
-- name the foreign binding in the referencing module's own table
-- (a foreign @private final statics@ field is never accessed).
data StaticSlot = StaticSlot
  { ssId :: LM.Identity
  , ssIndex :: Int
  , ssKind :: StaticSlotKind
  } deriving (Eq, Show)

-- | One analyzed module.
data ModulePlan = ModulePlan
  { mpModule :: MstgModule
  , mpData :: LM.Manifest
  , mpOwner :: String
  , mpBinds :: [CodeBind]
  , mpCtors :: [CtorRow]
  , mpImports :: [ImportRow]
  , mpStatics :: [StaticSlot]
  -- Canonical identity keys of archive 'LM.KindBottomCaf' rows
  -- carried into this plan (see Note [Statically proven bottom
  -- CAFs]); slot identity itself stays 'SlotCaf' in 'mpStatics'.
  , mpBottomCafs :: Set.Set String
  } deriving (Eq, Show)

-- | Pinned @boot-archive@ constructor rows referenced by generated
-- code. Each entry is @(unit, module, name, tag, fieldReps)@ and is
-- re-verified against the real @boot-archive.jar@ by the
-- canonical-RTS check (any drift fails that gate loudly instead of
-- silently mislinking here).
bootPinnedCtors :: [(String, String, String, Integer, [String])]
bootPinnedCtors =
  [ ("ghc-internal", "GHC.Internal.Types", "I#", 1, ["int"])
  , ("ghc-internal", "GHC.Internal.Types", "C#", 1, ["word"])
  ]

-- | Classify one representation spelling to a register lane.
repLane :: String -> Either String CLane
repLane rep
  | Set.member rep wordLaneReps = Right WL
  | Set.member rep refLaneReps = Right RL
  | otherwise = Left ("production-rts: unsupported lane " ++ rep
      ++ " (" ++ closureCoverage ++ ")")

-- | Validate one representation spelling against the 'Linker'
-- vocabulary ('repCode').
repValid :: String -> Either String String
repValid rep
  | Set.member rep validReps = Right rep
  | otherwise = Left ("production-rts: unsupported rep " ++ rep
      ++ " (" ++ closureCoverage ++ ")")

-- | The zero-width state-token representation spelling. A void formal
-- counts one logical formal (manifest @arity@ and 'Info' formal arity,
-- ADR 0018 §1) but reads no physical register lane: the Java codegen
-- erases it from every method descriptor and slot array
-- (@JvmDirectWorkerLowering.isVoidFormal@: empty reps or @[void]@).
voidRepSpelling :: String
voidRepSpelling = "void"

-- | Whether a representation spelling is the zero-width state token.
isVoidRep :: String -> Bool
isVoidRep rep = rep == voidRepSpelling

-- | Split argument reps into @(words, refs)@ lane counts. Void reps
-- are zero-width and counted in neither lane (see 'voidRepSpelling');
-- every other rep must classify via 'repLane' or planning refuses.
laneCounts :: [String] -> Either String (Int, Int)
laneCounts reps = do
  lanes <- mapM repLane (filter (not . isVoidRep) reps)
  Right (length (filter (== WL) lanes), length (filter (== RL) lanes))

-- See Note [Frozen admitted-lane capacity] in ghcjvm.rts.Abi.
resultShape :: [String] -> Either String ResShape
resultShape reps = do
  lanes <- mapM repLane reps
  if any (\l -> length (filter (== l) lanes) > 64) [WL, RL]
    then Left "production-rts: result lane capacity exceeded"
    else case lanes of
      [WL] -> Right ResW
      [RL] -> Right ResR
      _ -> Right (ResTuple lanes)

resultLanes :: ResShape -> [CLane]
resultLanes ResW = [WL]
resultLanes ResR = [RL]
resultLanes (ResTuple lanes) = lanes
resultLanes ResForward = []  -- no fixed register layout at this call site

-- Note [Whole-module link planning]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Each binding is represented once. The data table holds address
-- literals and static constructors. Executable closures receive dense
-- labels independent of the number of data objects. Resolve imports
-- only after all modules have their complete callable signatures.
planTopBinds :: MstgModule -> [(MstgIdent, MstgRhs)]
planTopBinds mm =
  [ (binderIdent binder, rhs)
  | MBindGroup _ binds <- mstgItems mm
  , MstgBind binder rhs <- binds
  , case rhs of
      MConRhs {} -> False
      MClosure {} -> True
      MSelector {} -> True
      MThunk {} -> True
      MSingleEntry {} -> True
  ]

-- | Exact cross-module metadata indexed from validated precompiled
-- archive manifests, keyed by canonical 'LM.identityKey'. Present
-- only when the caller supplied a nonempty archive; absent means
-- the legacy same-run\/pinned planning path.
data BootArchiveIndex = BootArchiveIndex
  { baiPresent :: Bool
  , baiClasses :: [String]
  , baiFuns :: Map.Map String (Int, [String], Maybe [String])
  , baiSlots :: Map.Map String (LM.Identity, StaticSlotKind)
  , baiCtors :: Map.Map String LM.Constructor
  , baiSeen :: Set.Set String
  -- Canonical identity keys of 'LM.KindBottomCaf' rows (wire
  -- @kind:"caf"@ plus @dead_end:true@): the definition-side
  -- structural bottom proof, carried beside the 'SlotCaf' slot.
  , baiBottomCafs :: Set.Set String
  }

emptyBootArchiveIndex :: BootArchiveIndex
emptyBootArchiveIndex =
  BootArchiveIndex False [] Map.empty Map.empty Map.empty Set.empty Set.empty

-- | Validate and index archive manifests. Duplicate classes and
-- duplicate binding identities are ambiguous definitions and refuse;
-- identical constructor rows merge (each boot manifest lists the
-- constructors it uses) while conflicting tag\/rep descriptions
-- refuse, mirroring the RTS @Linker@. Function rows must carry an
-- arity covering their physical @arg_reps@ (logical arity counts
-- void formals the manifest erases) and valid rep spellings.
buildBootArchiveIndex :: [LM.Manifest] -> Either String BootArchiveIndex
buildBootArchiveIndex manifests = do
  case firstDuplicate (map LM.manifestClass manifests) of
    Just dup -> Left ("production-rts: duplicate precompiled class in archive: " ++ dup)
    Nothing -> Right ()
  mapM_ checkArchiveHeader manifests
  go emptyBootArchiveIndex { baiPresent = not (null manifests)
                           , baiClasses = map LM.manifestClass manifests } manifests
  where
    checkArchiveHeader mf
      | null (LM.manifestUnit mf) || null (LM.manifestModule mf)
          || null (LM.manifestClass mf) =
          Left "production-rts: malformed precompiled archive manifest header"
      | otherwise = Right ()
    go idx [] = Right idx
    go idx (mf : rest) = do
      idx1 <- foldlBindings idx (LM.manifestBindings mf)
      idx2 <- foldlCtors idx1 (LM.manifestConstructors mf)
      go idx2 rest
    foldlBindings idx [] = Right idx
    foldlBindings idx (b : bs) = do
      idx1 <- addArchiveBinding idx b
      foldlBindings idx1 bs
    foldlCtors idx [] = Right idx
    foldlCtors idx (c : cs) = do
      idx1 <- addArchiveCtor idx c
      foldlCtors idx1 cs

addArchiveBinding :: BootArchiveIndex -> LM.Binding -> Either String BootArchiveIndex
addArchiveBinding idx b = do
  let ident = LM.bindingId b
      key = LM.identityKey ident
      dup k = Left ("production-rts: duplicate binding definition in precompiled archive: " ++ k)
  case LM.bindingKind b of
    LM.KindFunction -> do
      (arity, argReps) <- case (LM.bindingArity b, LM.bindingArgReps b) of
        (Just a, Just rs) -> Right (a, rs)
        _ -> Left ("production-rts: malformed function binding in precompiled archive: " ++ key)
      _ <- if arity >= length argReps
             then Right ()
             else Left ("production-rts: function arity below arg_reps in precompiled archive: " ++ key)
      _ <- mapM repValid argReps
      _ <- mapM (mapM repValid) (LM.bindingResultReps b)
      if Set.member key (baiSeen idx)
        then dup key
        else Right idx { baiSeen = Set.insert key (baiSeen idx)
                       , baiFuns = Map.insert key (arity, argReps, LM.bindingResultReps b) (baiFuns idx) }
    LM.KindBottomCaf -> do
      -- A bottom-CAF row is a label-only caf row (wire @caf@ plus
      -- @dead_end:true@); any function/static payload is malformed
      -- and refuses fail-closed rather than being partially carried.
      _ <- if LM.bindingLabel b /= Nothing
              && LM.bindingArity b == Nothing
              && LM.bindingArgReps b == Nothing
              && LM.bindingResultReps b == Nothing
              && LM.bindingBytes b == Nothing
              && LM.bindingRefusal b == Nothing
             then Right ()
             else Left ("production-rts: malformed bottom CAF binding in precompiled archive: " ++ key)
      if Set.member key (baiSeen idx)
        then dup key
        else Right idx { baiSeen = Set.insert key (baiSeen idx)
                       , baiSlots = Map.insert key (ident, SlotCaf) (baiSlots idx)
                       , baiBottomCafs = Set.insert key (baiBottomCafs idx) }
    kind
      | Just slotKind <- bindingSlotKind kind ->
          if Set.member key (baiSeen idx)
            then dup key
            else Right idx { baiSeen = Set.insert key (baiSeen idx)
                           , baiSlots = Map.insert key (ident, slotKind) (baiSlots idx) }
      | otherwise ->
          if Set.member key (baiSeen idx)
            then dup key
            else Right idx { baiSeen = Set.insert key (baiSeen idx) }

addArchiveCtor :: BootArchiveIndex -> LM.Constructor -> Either String BootArchiveIndex
addArchiveCtor idx c = do
  let key = LM.identityKey (LM.ctorId c)
  _ <- if LM.ctorTag c < 0
         then Left ("production-rts: negative constructor tag in precompiled archive: " ++ key)
         else Right ()
  _ <- mapM repValid (LM.ctorFieldReps c)
  case Map.lookup key (baiCtors idx) of
    Nothing -> Right idx { baiCtors = Map.insert key c (baiCtors idx) }
    Just prior
      | LM.ctorTag prior == LM.ctorTag c
          && LM.ctorFieldReps prior == LM.ctorFieldReps c -> Right idx
      | otherwise -> Left ("production-rts: conflicting constructor in precompiled archive: " ++ key)

-- | A pinned boot constructor identity resolved from the archive
-- index instead of the hardcoded row: a miss fails closed rather
-- than falling back to the pinned table.
archiveCtorRow :: BootArchiveIndex -> (String, String, String, Integer, [String]) -> Either String CtorRow
archiveCtorRow idx (unit, modName, name, _tag, _reps) =
  case Map.lookup key (baiCtors idx) of
    Nothing -> Left ("production-rts: boot constructor not in precompiled archive: "
      ++ show (unit, modName, name) ++ " (" ++ closureCoverage ++ ")")
    Just c -> Right CtorRow
      { crIdent = MstgIdent (Just unit) (Just modName) "d" name Nothing Nothing
      , crTag = toInteger (LM.ctorTag c)
      , crRepArity = toInteger (length (LM.ctorFieldReps c))
      , crReps = LM.ctorFieldReps c
      }
  where
    key = LM.identityKey (manifestIdent
      (MstgIdent (Just unit) (Just modName) "d" name Nothing Nothing))

-- | A same-run local constructor row must agree exactly (tag and
-- field reps) with the archive description of the same identity.
checkCtorAgainstArchive :: BootArchiveIndex -> CtorRow -> Either String ()
checkCtorAgainstArchive idx row
  | not (baiPresent idx) = Right ()
  | otherwise = case Map.lookup (LM.identityKey (manifestIdent (crIdent row))) (baiCtors idx) of
      Nothing -> Right ()
      Just c
        | toInteger (LM.ctorTag c) == crTag row && LM.ctorFieldReps c == crReps row -> Right ()
        | otherwise -> Left ("production-rts: constructor conflicts with precompiled archive: "
            ++ show (miUnit (crIdent row), miModule (crIdent row), miName (crIdent row))
            ++ " (" ++ closureCoverage ++ ")")

-- | Analyze one module: assign labels, lanes and constructor rows.
-- Imports stay empty until 'planProgram' sees every linked
-- module. Local (let-bound) closures get labels during body
-- lowering; only top-level binds appear here.
planModuleWith :: BootArchiveIndex -> Forwarders -> MstgModule -> Either String ModulePlan
planModuleWith idx known mm = do
  tables <- staticTables manifestIdent mm
  let owner = LM.manifestClass tables
      binds = planTopBinds mm
  codeBinds <- planBinds known (mstgUnit mm) (mstgName mm) 0 binds
  ctorRows <- planLocalCtors mm
  mapM_ (checkCtorAgainstArchive idx) ctorRows
  let needBoot = needsBootCtor codeBinds
  bootRows <- if baiPresent idx
                then mapM (archiveCtorRow idx) (if needBoot then bootPinnedCtors else [])
                else mapM pinnedCtorRow (if needBoot then bootPinnedCtors else [])
  let ctors = nubOnKey crKey (ctorRows ++ bootRows)
  Right ModulePlan
    { mpModule = mm
    , mpData = tables
    , mpOwner = owner
    , mpBinds = codeBinds
    , mpCtors = ctors
    , mpImports = []
    , mpStatics = []
    , mpBottomCafs = baiBottomCafs idx
    }
  where
    crKey row = (miUnit (crIdent row), miModule (crIdent row), miName (crIdent row))

-- | Whether any analyzed bind boxes or unboxes through a pinned boot
-- constructor (numeric literals in lazy position, @MCon I#@\/@C#@).
needsBootCtor :: [CodeBind] -> Bool
needsBootCtor = any (rhsTouchesBoot . cbRhs)
  where
    rhsTouchesBoot (MClosure _ _ _ _ body _ _) = exprTouchesBoot body
    rhsTouchesBoot (MThunk body) = exprTouchesBoot body
    rhsTouchesBoot (MSingleEntry body) = exprTouchesBoot body
    rhsTouchesBoot (MConRhs _ con _ _) = conIsBoot con
    rhsTouchesBoot (MSelector _ _ _) = False
    exprTouchesBoot expr = case expr of
      MApp _ args -> any argTouchesBoot args
      MVar _ -> False
      MLit lit -> litTouchesBoot lit
      MCon con args -> conIsBoot con || any argTouchesBoot args
      MOp _ args _ _ -> any argTouchesBoot args
      MCase scrut _ _ alts ->
        exprTouchesBoot scrut || any (exprTouchesBoot . altBody) alts
      MLet _ binds body ->
        any (rhsTouchesBoot . bindRhs) binds || exprTouchesBoot body
      MLetNoEscape _ binds body ->
        any (rhsTouchesBoot . bindRhs) binds || exprTouchesBoot body
      MTick _ e -> exprTouchesBoot e
      MChargeBytes _ e -> exprTouchesBoot e
      _ -> True
    altBody (MstgAlt _ _ body) = body
    bindRhs (MstgBind _ rhs) = rhs
    argTouchesBoot (MVarArg _) = False
    argTouchesBoot (MLitArg lit) = litTouchesBoot lit
    litTouchesBoot (NumberLit _ _) = True
    -- A char literal in reference position boxes through the pinned
    -- @C#@ row (see 'lowerLitTail'), so it needs the boot rows too.
    litTouchesBoot (CharLit _) = True
    litTouchesBoot _ = False
    conIsBoot con = miName con == "I#" || miName con == "C#"

-- | Build a 'CtorRow' from a pinned boot entry.
pinnedCtorRow :: (String, String, String, Integer, [String]) -> Either String CtorRow
pinnedCtorRow (unit, modName, name, tag, reps) = do
  _ <- mapM repValid reps
  Right CtorRow
    { crIdent = MstgIdent (Just unit) (Just modName) "d" name Nothing Nothing
    , crTag = tag
    , crRepArity = toInteger (length reps)
    , crReps = reps
    }

-- Note [Top-level lifted CAF definition]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A top-level lifted CAF mirrors the Java compiler exactly
-- (@Admission.isThunkShape@: zero arguments, update @updatable@ or
-- @single-entry@; @Codegen@ manifest branch @kind = "caf"@ with only
-- a @label@; @Linker.cafCell@ requiring that label to name a
-- @THUNK@ info, @Abi.THUNK = 6@, whose cell is @Thunk.cafThunk@ in
-- @CafRegistry@). The MSTG @MThunk@\/@MSingleEntry@ top-level forms
-- are the same shape without the closure wrapper. Only the lifted
-- (single @lifted@ result, reference-lane) closed form is admitted:
-- word-result CAFs would need the scalar @PrimResult@ lane and open
-- closures would need captured thunk environments
-- (@Info.thunkBlock@ word\/ref captures), neither of which this
-- tier emits, so both fail closed in 'planBind'. Referenced CAF
-- uses (demand\/slot loading) are staged elsewhere; a direct call
-- to a CAF worker fails closed in 'resolveCallee'.
-- See Note [Top-level lifted CAF definition].

-- | True when a bind is a top-level lifted CAF under
-- Note [Top-level lifted CAF definition]: closed (no captures, no
-- physical lanes), zero formals, single @lifted@ result.
isLiftedCafBind :: CodeBind -> Bool
isLiftedCafBind cb =
  cbRes cb == ResR && cbWords cb == 0 && cbRefs cb == 0
    && cbArity cb == 0 && cbResReps cb == Just ["lifted"] && cafRhs (cbRhs cb)
  where
    cafRhs (MClosure upd _ free [] _ _ _) =
      (upd == "updatable" || upd == "single-entry") && null free
    cafRhs (MThunk _) = True
    cafRhs (MSingleEntry _) = True
    cafRhs _ = False

-- | Analyze top-level binds: functions, thunks and static
-- constructor values all become code blocks (a static value is a
-- nullary block that constructs it on demand; top-level lifted
-- CAFs are 'KindCaf'\/THUNK binds, see Note [Top-level lifted CAF
-- definition]).
-- Labels are dense from the given base.
planBinds :: Forwarders -> String -> String -> Int -> [(MstgIdent, MstgRhs)]
          -> Either String [CodeBind]
planBinds _ _unit _mod _ [] = Right []
planBinds known unit modName base ((ident, rhs) : rest) = do
  bind <- Bifunctor.first (atBinding unit modName ident) (planBind known unit modName base ident rhs)
  binds <- planBinds known unit modName (base + 1) rest
  Right (bind : binds)

-- Keep the original reason first so callers can classify it. A boot
-- archive may contain thousands of bindings with identical shapes.
atBinding :: String -> String -> MstgIdent -> String -> String
atBinding unit modName ident reason =
  reason ++ " in " ++ unit ++ ":" ++ modName ++ "." ++ miName ident

-- Note [Forwarded polymorphic results]
-- A missing result signature is not a zero-width tuple. A tail call
-- to a lifted formal can forward the result to the caller's existing
-- continuation without interpreting any slots. A saturated call to a
-- *proven* forwarder has the same property. Use a least fixed point:
-- an unknown global or a cycle cannot supply its own proof.
--
-- Nothing in this map denotes a lifted parameter with unknown arity.
-- Just n denotes a closure with n logical arguments (including voids).
type Forwarders = Map.Map MstgIdent (Maybe Int)

forwardingGroup :: Forwarders -> [(MstgIdent, MstgRhs)] -> Forwarders
forwardingGroup outer bindings = close outer
  where
    candidates = [(ident, args, body)
                 | (ident, MClosure _ _ _ args body Nothing _) <- bindings
                 , not (null args)]
    close known =
      let more = Map.fromList
            [(ident, Just (length args))
            | (ident, args, body) <- candidates
            , Map.notMember ident known
            , forwardsResult known args body]
      in if Map.null more then known else close (Map.union more known)

forwardsResult :: Forwarders -> [MstgBinder] -> MstgExpr -> Bool
forwardsResult outer args = go (foldr parameter outer args)
  where
    parameter b
      | binderReps b == [MstgRep "lifted"] = Map.insert (binderIdent b) Nothing
      | otherwise = Map.delete (binderIdent b)
    go bound (MApp f actual@(_:_)) = case Map.lookup f bound of
      Just Nothing -> True
      Just (Just arity) -> arity == length actual
      Nothing -> False
    go bound (MCase _ binder _ arms) =
      not (null arms) && all (arm (Map.delete (binderIdent binder) bound)) arms
    go bound (MLet rec bs e) = local bound rec bs e
    go bound (MLetNoEscape rec bs e) = local bound rec bs e
    go bound (MTick _ e) = go bound e
    go bound (MChargeBytes _ e) = go bound e
    go _ _ = False
    arm bound (MstgAlt _ fields e) =
      go (foldr (Map.delete . binderIdent) bound fields) e
    local bound rec bs e =
      let pairs = [(binderIdent b, rhs) | MstgBind b rhs <- bs]
          visible = foldr (Map.delete . fst) bound pairs
          -- Nonrecursive right-hand sides see only the enclosing scope.
          withLocals = if rec then forwardingGroup visible pairs
                       else foldr add visible pairs
          add (ident, MClosure _ _ _ params body Nothing _) scope
            | not (null params) && forwardsResult bound params body =
                Map.insert ident (Just (length params)) scope
          add _ scope = scope
      in go withLocals e

-- | Analyze one top-level bind.
planBind :: Forwarders -> String -> String -> Int -> MstgIdent -> MstgRhs
         -> Either String CodeBind
planBind known _unit _mod label ident rhs = case rhs of
  MClosure _ _ _ args body Nothing _ | not (null args), forwardsResult known args body -> do
    argReps <- planBinderReps args
    mkWorker argReps Nothing rhs
  MClosure upd _ free args _ typeReps _ -> do
    argReps <- planBinderReps args
    resReps <- planResultReps typeReps rhs
    -- Top-level CAF candidates (label >= 0; locals pass -1 and keep
    -- the recomputed-thunk reading) must be closed and lifted.
    _ <- if label >= 0 && cafUpdate upd && null args
      then checkTopCaf free resReps
      else Right ()
    mkFun argReps resReps rhs
  MThunk _ -> do
    resReps <- planResultReps Nothing rhs
    _ <- if label >= 0 then checkTopCaf [] resReps else Right ()
    mkFun [] resReps rhs
  MSingleEntry _ -> do
    resReps <- planResultReps Nothing rhs
    _ <- if label >= 0 then checkTopCaf [] resReps else Right ()
    mkFun [] resReps rhs
  MConRhs _ con conArgs _ -> do
    _ <- mapM conArgOk conArgs
    mkFun [] ["lifted"] (MThunk (MCon con conArgs))
  MSelector _ _ _ ->
    Left ("production-rts: selector binding " ++ miName ident
      ++ " (" ++ closureCoverage ++ ")")
  where
    cafUpdate upd = upd == "updatable" || upd == "single-entry"
    -- Fail closed on an unlifted or open top-level CAF candidate
    -- (see Note [Top-level lifted CAF definition]).
    checkTopCaf free resReps
      | not (null free) = Left ("production-rts: open CAF " ++ miName ident
          ++ " captures " ++ show (length free)
          ++ " free variables (" ++ closureCoverage ++ ")")
      | resReps /= ["lifted"] = Left ("production-rts: unlifted CAF "
          ++ miName ident ++ " result " ++ show resReps
          ++ " (" ++ closureCoverage ++ ")")
      | otherwise = Right ()
    mkFun argReps resReps = mkWorker argReps (Just resReps)
    mkWorker argReps resReps useRhs = do
      _ <- mapM repValid (filter (not . isVoidRep) argReps)
      _ <- mapM (mapM repValid) resReps
      (nw, nr) <- laneCounts argReps
      _ <- if nw <= 64 && nr <= 64 then Right ()
           else Left "production-rts: argument lane capacity exceeded"
      res <- maybe (Right ResForward) resultShape resReps
      Right CodeBind
        { cbIdent = ident
        , cbLabel = label
        , cbWords = nw
        , cbRefs = nr
        -- Logical formal arity (void formals count one, ADR 0018 §1);
        -- physical lanes are nw+nr. Manifest arity and Info formal
        -- arity carry the logical count, register lanes the physical.
        , cbArity = length argReps
        , cbArgReps = argReps
        , cbResReps = resReps
        , cbRes = res
        , cbRhs = useRhs
        , cbJoinLocs = []
        }
    conArgOk (MVarArg _) = Right ()
    conArgOk (MLitArg (NumberLit _ raw)) = case reads raw :: [(Integer, String)] of
      [(_, "")] -> Right ()
      _ -> Left ("production-rts: bad numeric literal " ++ raw
        ++ " (" ++ closureCoverage ++ ")")
    conArgOk (MLitArg lit) = Left ("production-rts: non-numeric static arg "
      ++ take 80 (show lit) ++ " (" ++ closureCoverage ++ ")")

-- | Argument reps from binder lanes ('unboxed' spellings stay as-is).
-- A void formal (empty binder reps, as some frontends emit for
-- @State#@, or an explicit @[void]@ rep) normalizes to one logical
-- @"void"@ entry: it keeps its manifest position and counts toward
-- logical arity, but occupies no physical lane (see 'laneCounts').
-- Void in any other shape (multi-rep binder) refuses fail-closed.
planBinderReps :: [MstgBinder] -> Either String [String]
planBinderReps = mapM one
  where
    one binder = case map repSpelling (binderReps binder) of
      [] -> Right voidRepSpelling
      ["void"] -> Right voidRepSpelling
      [rep] -> repValid rep
      reps -> Left ("production-rts: multi-rep binder " ++ miName (binderIdent binder)
        ++ " " ++ show reps ++ " (" ++ closureCoverage ++ ")")

-- Note [Result-Reps Inference (g37-result37)]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Production capture supplies exact reps, and this planner preserves
-- them verbatim (validated spelling only): closures carry
-- @type_reps@ (@StgToMstg.closureTypeReps@, raw JSTG @type_reps@),
-- operations carry their result reps in the 'MOp' rep field
-- (@StgToMstg.opResultReps@, raw JSTG @result_reps@), and numeric
-- literals carry their exact numeric type in 'NumberLit'. Inference
-- therefore runs ONLY for omitted reps: 'MThunk'\/'MSingleEntry'
-- bodies (the AST has no rep field for them) and hand-built
-- @Nothing@\/@[]@ fixtures. The old inference guessed @lifted@ for
-- every 'MApp'\/'MVar'\/'MCase' tail and @int@ for every 'MOp' and
-- numeric literal, which misplans any omitted-rep tail returning an
-- unlifted\/word64\/multi-lane value as a lifted or int result.
-- Inference is now restricted to unambiguous sources: a literal's
-- own numeric type, an 'MOp''s supplied reps, a signature-fixed
-- kernel primop name (see 'primopOmittedRep'), and a case whose
-- alternatives unanimously infer to one rep list. 'MApp' and 'MVar'
-- tails fail closed: the callee signature and binder reps are not
-- in scope here, so no rep can be known. Remaining stake: an 'MCon'
-- tail still plans @lifted@. That is exact for thunk\/single-entry
-- bodies (heap values) and unreachable for real closures (their
-- @type_reps@ are preserved above); only a hand-built
-- unboxed-tuple 'MCon' closure with omitted reps would misplan.
-- See Note [Result-Reps Inference (g37-result37)].

-- | Result reps for an 'MPrimOp' whose 'MOp' rep field is omitted,
-- from the fixed GHC primop signature alone (each entry verified
-- against raw JSTG @result_reps@ on the pinned corpus). The
-- polymorphic shifts @uncheckedShiftL#@\/@RL#@ are absent on
-- purpose: omitted, they may return @int@ or @word@, so they fail
-- closed instead of guessing. (@uncheckedShiftRA#@ is @Int#@-fixed.)
primopOmittedRep :: String -> Maybe String
primopOmittedRep name = lookup name table
  where
    table =
      [ ("+#", "int"), ("-#", "int"), ("*#", "int")
      , ("quotInt#", "int"), ("remInt#", "int"), ("negateInt#", "int")
      , ("word2Int#", "int"), ("uncheckedShiftRA#", "int")
      , ("plusWord#", "word"), ("subWord#", "word"), ("timesWord#", "word")
      , ("quotWord#", "word"), ("remWord#", "word")
      , ("and#", "word"), ("or#", "word"), ("xor#", "word"), ("not#", "word")
      , ("int2Word#", "word")
      , ("quotWord64#", "word64"), ("remWord64#", "word64")
      ]

-- | Result reps: the declared type reps when present (preserved
-- verbatim, see Note [Result-Reps Inference (g37-result37)]), else
-- the restricted unambiguous inference described there.
planResultReps :: Maybe [MstgRep] -> MstgRhs -> Either String [String]
planResultReps (Just reps) _ = mapM (repValid . repSpelling) reps
planResultReps Nothing rhs = case rhs of
  MThunk body -> inferBody body
  MSingleEntry body -> inferBody body
  MClosure _ _ _ _ body _ _ -> inferBody body
  MConRhs {} -> Right ["lifted"]
  MSelector {} -> Right ["lifted"]
  where
    uninferrable :: Either String [String]
    uninferrable = Left ("production-rts: uninferrable result reps ("
      ++ closureCoverage ++ ")")
    inferBody body = case body of
      MLit (NumberLit numType _)
        | Set.member numType validReps -> Right [numType]
        | otherwise -> uninferrable
      MLit _ -> uninferrable
      MVar _ -> uninferrable
      MCon _ _ -> Right ["lifted"]
      MApp _ _ -> uninferrable
      MCase _ _ _ alts -> inferCase alts
      MOp op _ reps _
        | not (null reps) -> mapM (repValid . repSpelling) reps
        | otherwise -> case op of
            MPrimOp name -> case primopOmittedRep name of
              Just rep -> Right [rep]
              Nothing -> uninferrable
            _ -> uninferrable
      MLet _ _ inner -> inferBody inner
      MLetNoEscape _ _ inner -> inferBody inner
      MTick _ e -> inferBody e
      MChargeBytes _ e -> inferBody e
      _ -> uninferrable
    inferCase [] = uninferrable
    inferCase (MstgAlt _ _ first : rest) = do
      firstReps <- inferBody first
      restReps <- mapM (inferBody . altBody) rest
      if all (== firstReps) restReps then Right firstReps else uninferrable
      where
        altBody (MstgAlt _ _ body) = body

-- | Local constructor rows from the module's data-con table.
-- Rows come from the shared heap selection
-- (@JvmProductionStatics.heapConstructors@, see Note [Heap
-- Constructor Selection (g37-ctortables)]): exactly the
-- @FieldReps@ descriptors the manifest emits, with erased-field
-- arities (@length fieldReps <= repArity@) admitted and malformed
-- layouts refused there. @UnboxedLayout@ rows (tuple\/sum) have no
-- heap row, so an executable @MCon@\/case over one still refuses by
-- name in 'findCtor' instead of silently dropping the use.
planLocalCtors :: MstgModule -> Either String [CtorRow]
planLocalCtors mm = do
  heaps <- heapConstructors manifestIdent mm
  mapM one heaps
  where
    one (MstgDataCon ident _ tag arity (FieldReps reps)) = do
      valid <- mapM (repValid . repSpelling) reps
      Right CtorRow { crIdent = ident, crTag = tag
                    , crRepArity = arity, crReps = valid }
    one (MstgDataCon ident _ _ _ (UnboxedLayout what)) =
      Left ("production-rts: unboxed constructor layout "
        ++ miName ident ++ " " ++ what ++ " (" ++ closureCoverage ++ ")")

-- | Cross-module function imports referenced by bodies: idents with an
-- explicit unit\/module that name a different module than our own.
-- Lanes come from the import's declared reps when the callee module is
-- linked alongside (same lowering run), else from the pinned boot
-- import table ('bootPinnedImports').
planProgram :: [MstgModule] -> Either String [ModulePlan]
planProgram = planProgramWith []

-- | Whole-program planning with an optional precompiled archive:
-- same-run siblings keep their analyzed signatures (cross-checked
-- against any archive definition of the same identity), foreign
-- functions\/constructors\/slots otherwise resolve from the exact
-- archive identities, and an archive class overlapping a linked
-- module's emitted class refuses.
planProgramWith :: [LM.Manifest] -> [MstgModule] -> Either String [ModulePlan]
planProgramWith archive modules = do
  -- See Note [Whole-module link planning].
  idx <- buildBootArchiveIndex archive
  let known = forwardingGroup Map.empty (concatMap planTopBinds modules)
  cores <- mapM (planModuleWith idx known) modules
  case firstDuplicate (map mpOwner cores) of
    Just name -> Left ("production-rts: duplicate boot module " ++ name)
    Nothing -> Right ()
  case [c | c <- baiClasses idx, c `elem` map mpOwner cores] of
    (c : _) -> Left ("production-rts: precompiled archive class overlaps linked module: " ++ c)
    [] -> Right ()
  let siblings = Map.fromList [(cbIdent cb, cb) | plan <- cores, cb <- mpBinds plan]
  targets <- slotTargetsWith idx cores
  resolved <- mapM (resolve idx targets siblings) cores
  -- Linker-filled statics slots (see 'planStatics'): indices are
  -- fixed here, before any class is lowered, so every emitted load
  -- and 'LM.manifestStatics' name the same slot.
  mapM (planStaticsOf targets) resolved
  where
    resolve idx targets siblings plan = do
      let mm = mpModule plan
          foreignId i = case (miUnit i, miModule i) of
            (Just u, Just m) -> (u,m) /= (mstgUnit mm, mstgName mm)
            _ -> False
          -- Linker-filled slots are never import rows: a foreign
          -- @addr@\/@static@\/@caf@ identity reaches this module
          -- through its own @statics[]@ slot (see 'planStatics'),
          -- and a CAF callee is entered through its cell, never
          -- called as a worker (see 'lowerAppTail').
          slotted i = Map.member (LM.identityKey (manifestIdent i)) targets
          -- Bare pinned function values need the same import as direct
          -- calls. With an archive only the recorded function table counts.
          pinnedValue i
            | baiPresent idx = False
            | otherwise = case importRow Map.empty i of
                Right _ -> True
                Left _ -> False
      -- coercionToken# has no code entry. Its exact declaration, arity
      -- and zero-width use are checked by erasedCoercionTail. proxy#
      -- is likewise erased (see Note [Erased proxy# in value
      -- position]) and gets no import row.
      imports <- mapM (importRowWith idx siblings)
        (filter (\i -> foreignId i && not (slotted i) && i /= coercionToken && i /= proxyHash) (nubOnKey id (freeIdents (mpBinds plan) ++
          [v | cb <- mpBinds plan
               , v <- staticRefIdentsOf (mstgUnit (mpModule plan)) (mstgName (mpModule plan)) (cbRhs cb)
               -- A bare function value still needs an import Info to
               -- construct its PAP, even when its defining module was
               -- compiled in an earlier invocation.
               , Map.member v siblings
                 || Map.member (LM.identityKey (manifestIdent v)) (baiFuns idx)
                 || pinnedValue v])))
      pure plan { mpImports = imports }
    planStaticsOf targets plan = do
      derived <- planStatics targets plan
      pure plan
        { mpStatics = derived
        , mpData = (mpData plan) { LM.manifestStatics =
            [LM.StaticEntry (ssId s) (staticSlotKindText (ssKind s)) | s <- derived] }
        }
-- | Every @addr@\/@static@ binding planned by 'staticTables' plus
-- every lifted CAF code bind across the linked program, keyed by
-- canonical identity key. 'staticTables' omits executable binds,
-- so without the CAF rows a cross-module CAF reference would
-- find no slot (and, before the import-row exclusion above, a
-- bogus import row instead). With a precompiled archive, its exact
-- @addr@\/@static@\/@caf@ bindings join the target set below the
-- linked rows: a same-identity definition of a different slot kind,
-- or an archive function over a linked slot identity, is an
-- ambiguous overlapping definition and refuses. The pinned boot
-- slot dictionary participates only when no archive was supplied.
slotTargetsWith :: BootArchiveIndex -> [ModulePlan]
                -> Either String (Map.Map String (LM.Identity, StaticSlotKind))
slotTargetsWith idx cores = do
  case [k | (k, (_, kind)) <- Map.toList linkedSlots
          , Just (_, archiveKind) <- [Map.lookup k (baiSlots idx)]
          , archiveKind /= kind ] of
    (k : _) -> Left ("production-rts: slot kind conflicts with precompiled archive: " ++ k)
    [] -> Right ()
  case [k | k <- Map.keys linkedSlots, Map.member k (baiFuns idx)] of
    (k : _) -> Left ("production-rts: archive function overlaps linked slot: " ++ k)
    [] -> Right ()
  Right (Map.union linkedSlots (Map.union (baiSlots idx) pinnedBootSlots))
  where
    linkedSlots = Map.fromList
      ( [ (LM.identityKey (LM.bindingId b), (LM.bindingId b, kind))
        | plan <- cores
        , b <- LM.manifestBindings (mpData plan)
        , Just kind <- [bindingSlotKind (LM.bindingKind b)]
        ]
      ++ [ (LM.identityKey (manifestIdent (cbIdent cb))
          , (manifestIdent (cbIdent cb), SlotCaf))
         | plan <- cores
         , cb <- mpBinds plan
         , isLiftedCafBind cb
         ]
      )
    -- Pinned boot dictionary for the canonical @Num@ selectors
    -- above: the real @boot-archive.jar@
    -- @GHC\/Internal\/Num.link.json@ records @$fNumInt@ (unit
    -- @ghc-internal@, namespace @v@, no parent\/ord) as kind
    -- @static@, so a referencing module fills its slot from the
    -- boot archive. 'Map.union' is left-biased: a linked
    -- in-program binding of the same canonical identity always
    -- wins over this pinned row, and a noncanonical identity
    -- (different unit, parent or ord) keys elsewhere and finds
    -- no slot.
    pinnedBootSlots
      | baiPresent idx = Map.empty
      | otherwise = Map.fromList
          [ (LM.identityKey pinnedNumInt, (pinnedNumInt, SlotStatic)) ]
    pinnedNumInt = manifestIdent
      (MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Num")
        "v" "$fNumInt" Nothing Nothing)

-- | Slot kind a manifest binding can fill (@addr@\/@static@\/@caf@);
-- functions, constructors-as-values and refused rows fill no slot.
bindingSlotKind :: LM.BindingKind -> Maybe StaticSlotKind
bindingSlotKind LM.KindAddr = Just SlotAddr
bindingSlotKind LM.KindStatic = Just SlotStatic
bindingSlotKind LM.KindCaf = Just SlotCaf
bindingSlotKind LM.KindBottomCaf = Just SlotCaf
bindingSlotKind _ = Nothing

-- | Slots are loads, distinct from static definitions. Keep exactly
-- the referenced entries, in deterministic first-use order. The RTS
-- resolves both own-module and imported identities from this array.
planStatics :: Map.Map String (LM.Identity, StaticSlotKind)
            -> ModulePlan -> Either String [StaticSlot]
planStatics targets plan = Right
  [StaticSlot ident idx kind | (idx, (ident, kind)) <- zip [0 ..] rows]
  where
    rows = nubOnKey (LM.identityKey . fst)
      [row | cb <- mpBinds plan
           , ident <- staticRefIdentsOf (mstgUnit (mpModule plan)) (mstgName (mpModule plan)) (cbRhs cb)
           , Just row <- [Map.lookup (LM.identityKey (manifestIdent ident)) targets]]

-- | Every variable identity referenced by a right-hand side, in
-- traversal order: tail variables, application callees, values in
-- argument\/scrutinee positions, and nested binds. Bound locals are
-- kept; callers filter by slot identity (locals carry ordinals, so
-- they never collide with top-level slot identities). An
-- expression @StringLit@ (in tail, scrutinee, or argument
-- position -- the @Codegen.loadExprLiteral@ and addr-load carrier
-- rows) references its synthetic @$lit@ identity
-- ('exprStringLitIdent'); 'planStatics' keeps it only when the
-- manifest plans that @addr@ binding (see Note [Expression string
-- literals (g37-stringpool)] in @JvmProductionStatics@). A static
-- constructor argument is not a slot load ('MConRhs' keeps variables
-- only), and a string literal alternative head references nothing.
staticRefIdentsOf :: String -> String -> MstgRhs -> [MstgIdent]
staticRefIdentsOf unit modName rhs = case rhs of
  (MClosure _ _ _ _ body _ _) -> staticRefIdentsExpr unit modName body
  (MThunk body) -> staticRefIdentsExpr unit modName body
  (MSingleEntry body) -> staticRefIdentsExpr unit modName body
  (MConRhs _ _ args _) -> [i | MVarArg i <- args]
  (MSelector _ _ _) -> []

staticRefIdentsExpr :: String -> String -> MstgExpr -> [MstgIdent]
staticRefIdentsExpr unit modName expr = case expr of
  MApp callee args -> callee : concatMap argRefs args
  MVar i -> [i]
  MLit (StringLit bytes) -> [exprStringLitIdent unit modName bytes]
  MLit lit -> maybe [] (: []) (pinnedDataLitIdent unit modName lit)
  MCon _ args -> concatMap argRefs args
  MUnboxedReturn _ args -> concatMap argRefs args
  MOp _ args _ _ -> concatMap argRefs args
  MCase scrut _ _ alts ->
    staticRefIdentsExpr unit modName scrut ++ concatMap altRefs alts
  MLet _ bs body ->
    concatMap (staticRefIdentsOf unit modName . bindRhsOf) bs
      ++ staticRefIdentsExpr unit modName body
  MLetNoEscape _ bs body ->
    concatMap (staticRefIdentsOf unit modName . bindRhsOf) bs
      ++ staticRefIdentsExpr unit modName body
  MTick _ e -> staticRefIdentsExpr unit modName e
  MChargeBytes _ e -> staticRefIdentsExpr unit modName e
  _ -> []
  where
    argRefs (MVarArg i) = [i]
    argRefs (MLitArg (StringLit bytes)) =
      [exprStringLitIdent unit modName bytes]
    argRefs (MLitArg lit) =
      maybe [] (: []) (pinnedDataLitIdent unit modName lit)
    altRefs (MstgAlt _ _ body) = staticRefIdentsExpr unit modName body
    bindRhsOf (MstgBind _ rhs) = rhs

-- | All free references that may need import rows: callees of 'MApp',
-- scrutinized constructors are local or pinned (handled separately).
freeIdents :: [CodeBind] -> [MstgIdent]
freeIdents binds = nubOnKey id (concatMap (freeRhs . cbRhs) binds)
  where
    freeRhs (MClosure _ _ _ _ body _ _) = freeExpr body
    freeRhs (MThunk body) = freeExpr body
    freeRhs (MSingleEntry body) = freeExpr body
    freeRhs (MConRhs _ _ _ _) = []
    freeRhs (MSelector _ _ _) = []
    freeExpr expr = case expr of
      MApp callee _ -> [callee]
      MVar _ -> []
      MLit _ -> []
      MCon _ _ -> []
      MOp _ _ _ _ -> []
      MCase scrut _ _ alts -> freeExpr scrut ++ concatMap freeAlt alts
      MLet _ bs body -> concatMap (freeRhs . bindRhsOf) bs ++ freeExpr body
      MLetNoEscape _ bs body -> concatMap (freeRhs . bindRhsOf) bs ++ freeExpr body
      MTick _ e -> freeExpr e
      MChargeBytes _ e -> freeExpr e
      _ -> []
    freeAlt (MstgAlt _ _ body) = freeExpr body
    bindRhsOf (MstgBind _ rhs) = rhs

-- | Pinned @boot-archive@ function imports referenced by generated
-- code: @(unit, module, name, arity, argReps, resultReps)@, re-verified
-- against the real @boot-archive.jar@ by the canonical-RTS check.
bootPinnedImports :: [(String, String, String, Int, [String], [String])]
bootPinnedImports =
  [ ("ghc-internal", "GHC.Internal.Char", "chr", 1, ["lifted"], ["lifted"])
  -- Canonical @Num@ class selectors (unit\/module\/name only; the
  -- matcher additionally requires namespace @v@ and no parent\/ord, so
  -- a noncanonical same-named identity never matches): each is the
  -- arity-1 dictionary selector returning the selected method, as
  -- recorded in the real @boot-archive.jar@
  -- @GHC\/Internal\/Num.link.json@ (kind @function@, @arity@ 1,
  -- @arg_reps@\/@result_reps@ @[lifted]@).
  , ("ghc-internal", "GHC.Internal.Num", "+", 1, ["lifted"], ["lifted"])
  , ("ghc-internal", "GHC.Internal.Num", "-", 1, ["lifted"], ["lifted"])
  , ("ghc-internal", "GHC.Internal.Num", "*", 1, ["lifted"], ["lifted"])
  , ("ghc-internal", "GHC.Internal.Num", "negate", 1, ["lifted"], ["lifted"])
  , ("ghc-internal", "GHC.Internal.Num", "abs", 1, ["lifted"], ["lifted"])
  , ("ghc-internal", "GHC.Internal.Num", "signum", 1, ["lifted"], ["lifted"])
  ]

-- | Build one import row with archive awareness. Without an
-- archive this is exactly 'importRow'. With one, a non-sibling
-- callee resolves only by its exact canonical identity in the
-- archive function table (pinned rows never mask a miss), and a
-- same-run sibling whose analyzed signature disagrees with an
-- archive definition of the same identity -- in arity, physical
-- argument reps, both-known result reps, or function-vs-slot kind
-- -- is an ambiguous overlapping definition and refuses. An
-- archive row with omitted result reps (a forwarder signature
-- the manifest does not record) does not override the analyzed
-- same-run result.
importRowWith :: BootArchiveIndex -> Map.Map MstgIdent CodeBind
              -> MstgIdent -> Either String ImportRow
importRowWith idx siblings ident
  | not (baiPresent idx) = importRow siblings ident
  | otherwise = case Map.lookup ident siblings of
      Just cb -> do
        checkSiblingAgainstArchive idx cb
        Right ImportRow
          { irIdent = ident, irArity = cbArity cb
          , irArgReps = cbArgReps cb, irResReps = cbResReps cb }
      Nothing -> case Map.lookup key (baiFuns idx) of
        Just (arity, argReps, resReps) -> Right ImportRow
          { irIdent = ident, irArity = arity
          , irArgReps = argReps, irResReps = resReps }
        Nothing -> Left ("production-rts: unknown import "
          ++ show (miUnit ident, miModule ident, miName ident)
          ++ " in precompiled archive (" ++ closureCoverage ++ ")")
  where
    key = LM.identityKey (manifestIdent ident)

-- | Cross-check one same-run sibling against the archive definition
-- of its exact identity, when one exists.
checkSiblingAgainstArchive :: BootArchiveIndex -> CodeBind -> Either String ()
checkSiblingAgainstArchive idx cb = do
  let key = LM.identityKey (manifestIdent (cbIdent cb))
      shown = show (miUnit (cbIdent cb), miModule (cbIdent cb), miName (cbIdent cb))
      conflict what = Left ("production-rts: " ++ what
        ++ " conflicts with precompiled archive: " ++ shown
        ++ " (" ++ closureCoverage ++ ")")
  _ <- if Map.member key (baiSlots idx)
         then conflict "linked function"
         else Right ()
  case Map.lookup key (baiFuns idx) of
    Nothing -> Right ()
    Just (arity, argReps, resReps) -> do
      _ <- if arity == cbArity cb
              && argReps == filter (not . isVoidRep) (cbArgReps cb)
             then Right () else conflict "linked signature"
      case (resReps, cbResReps cb) of
        (Just archiveRes, Just linkedRes)
          | archiveRes /= linkedRes -> conflict "linked signature"
        _ -> Right ()

-- | Build one import row: same-run modules contribute their analyzed
-- lanes; anything else must be pinned.
importRow :: Map.Map MstgIdent CodeBind
          -> MstgIdent -> Either String ImportRow
importRow siblings ident = case sibling of
    Just cb -> Right ImportRow
      { irIdent = ident, irArity = cbArity cb
      , irArgReps = cbArgReps cb, irResReps = cbResReps cb }
    Nothing -> case pinned of
      Just (_, _, _, arity, argReps, resReps) ->
        Right ImportRow
          { irIdent = ident, irArity = arity
          , irArgReps = argReps, irResReps = Just resReps }
      Nothing -> Left ("production-rts: unknown import "
        ++ show (miUnit ident, miModule ident, miName ident)
        ++ " (" ++ closureCoverage ++ ")")
  where
    sibling = Map.lookup ident siblings
    pinned
      | miNamespace ident == "v", miParent ident == Nothing, miOrdinal ident == Nothing =
          matchBoot (miUnit ident) (miModule ident) (miName ident)
      | otherwise = Nothing
    matchBoot (Just unit) (Just modName) name =
      case filter (\(u, m, n, _, _, _) -> u == unit && m == modName && n == name)
                 bootPinnedImports of
        (row : _) -> Just row
        [] -> Nothing
    matchBoot _ _ _ = Nothing

-- ---------------------------------------------------------------------------
-- Closure-tier manifests
-- ---------------------------------------------------------------------------

-- | Keep the code labels and static definitions in one manifest.
planManifest :: ModulePlan -> Either String LM.Manifest
planManifest plan = do
  let tables = mpData plan
      -- One linked-local context for the whole manifest: a lifted
      -- CAF is stamped 'LM.KindBottomCaf' only when 'isBottomCaf'
      -- proves its linked local declaration structurally bottom
      -- (see Note [Statically proven bottom CAFs]).
      ctx = mkCtx [plan] plan
      bindings = LM.manifestBindings tables
        ++ map (manifestBinding ctx plan) (mpBinds plan)
      declared = [LM.identityKey (manifestIdent (binderIdent b))
                 | item <- mstgItems (mpModule plan), b <- boundBindersItem item]
      -- Synthetic @$lit@ addr bindings planned by
      -- 'JvmProductionStatics' for expression string literals are
      -- manifest rows with no declared binder; every other
      -- non-declared table row would be one of those synthesized
      -- rows. Declared binders are still required exactly once
      -- (sort equality + the duplicate check below).
      synthetic = [k | b <- LM.manifestBindings tables
                     , let k = LM.identityKey (LM.bindingId b)
                     , k `notElem` declared]
      expected = declared ++ synthetic
      actual = map (LM.identityKey . LM.bindingId) bindings
  if sort actual /= sort expected || firstDuplicate actual /= Nothing
    then Left ("production-rts: incomplete or duplicate binding table " ++ mpOwner plan)
    else Right tables
      { LM.manifestBindings = bindings
      , LM.manifestImports = map manifestImport (mpImports plan)
      , LM.manifestConstructors = map manifestCtor (mpCtors plan)
      }

-- | Validate a manifest by decoding the shipped text back
-- (mirrors 'EnvelopePackager.manifestText'): a manifest the decoder
-- refuses, or that decodes to anything but the planned value, never
-- ships.
checkManifestRoundTrip :: (ModulePlan, LM.Manifest, String) -> Either String ()
checkManifestRoundTrip (plan, manifest, text) =
  case LM.decodeManifest text of
    Left why -> Left ("production-rts: manifest refused for "
      ++ mpOwner plan ++ ": " ++ why)
    Right back ->
      if back == manifest then Right ()
      else Left ("production-rts: manifest round-trip mismatch for "
        ++ mpOwner plan)

-- | One function binding row with direct references (called imports,
-- own top-level callees, referenced constructors, statics slots).
manifestBinding :: MCtx -> ModulePlan -> CodeBind -> LM.Binding
manifestBinding ctx plan cb
  -- KindCaf rows carry only a label (LinkMetadata 'bindingKeys';
  -- Java Codegen caf branch writes kind+label, no arity/reps).
  -- A structurally proven bottom CAF (linked local proof only)
  -- stamps 'LM.KindBottomCaf' instead: wire @caf@ plus
  -- @dead_end:true@, slot identity unchanged.
  | isLiftedCafBind cb = LM.Binding
      { LM.bindingId = manifestIdent (cbIdent cb)
      , LM.bindingRefs = map manifestIdent (bindRefs plan cb)
      , LM.bindingKind =
          if isBottomCaf ctx (cbIdent cb)
            then LM.KindBottomCaf else LM.KindCaf
      , LM.bindingLabel = Just (cbLabel cb)
      , LM.bindingArity = Nothing
      , LM.bindingArgReps = Nothing
      , LM.bindingResultReps = Nothing
      , LM.bindingBytes = Nothing
      , LM.bindingRefusal = Nothing
      }
  | otherwise = LM.Binding
      { LM.bindingId = manifestIdent (cbIdent cb)
      , LM.bindingRefs = map manifestIdent (bindRefs plan cb)
      , LM.bindingKind = LM.KindFunction
      , LM.bindingLabel = Just (cbLabel cb)
      , LM.bindingArity = Just (cbArity cb)
      , LM.bindingArgReps = Just (filter (not . isVoidRep) (cbArgReps cb))
      , LM.bindingResultReps = cbResReps cb
      , LM.bindingBytes = Nothing
      , LM.bindingRefusal = Nothing
      }

-- Note [Exact Identity Keys and Import Lookup]
-- The Linker walks binding references by canonical identity, including
-- parent, namespace and ordinal. Record direct calls to siblings and
-- local workers alike so that pruning preserves all reachable code.
bindRefs :: ModulePlan -> CodeBind -> [MstgIdent]
bindRefs plan cb = nubOnKey locKey (calls ++ cons ++ values)
  where
    rhs = cbRhs cb
    tops = Set.fromList (map cbIdent (mpBinds plan) ++ map irIdent (mpImports plan))
    ctors = Set.fromList (map crIdent (mpCtors plan))
    calls = filter (`Set.member` tops) (freeCallees rhs)
    cons = filter (`Set.member` ctors) (usedCtors rhs)
    slots = Set.fromList (map (LM.identityKey . ssId) (mpStatics plan))
    values = filter (\i -> Set.member i tops ||
      Set.member (LM.identityKey (manifestIdent i)) slots)
      (staticRefIdentsOf (mstgUnit (mpModule plan)) (mstgName (mpModule plan)) rhs)

-- | 'MApp' callees in a right-hand side.
freeCallees :: MstgRhs -> [MstgIdent]
freeCallees (MClosure _ _ _ _ body _ _) = exprCallees body
freeCallees (MThunk body) = exprCallees body
freeCallees (MSingleEntry body) = exprCallees body
freeCallees (MConRhs _ _ _ _) = []
freeCallees (MSelector _ _ _) = []

-- | 'MApp' callees in an expression.
exprCallees :: MstgExpr -> [MstgIdent]
exprCallees expr = case expr of
  MApp callee _ -> [callee]
  MVar _ -> []
  MLit _ -> []
  MCon _ _ -> []
  MOp _ _ _ _ -> []
  MCase scrut _ _ alts ->
    exprCallees scrut ++ concatMap altCallees alts
  MLet _ bs body ->
    concatMap (freeCallees . bindRhsOf) bs ++ exprCallees body
  MLetNoEscape _ bs body ->
    concatMap (freeCallees . bindRhsOf) bs ++ exprCallees body
  MTick _ e -> exprCallees e
  MChargeBytes _ e -> exprCallees e
  _ -> []
  where
    altCallees (MstgAlt _ _ body) = exprCallees body
    bindRhsOf (MstgBind _ rhs) = rhs

-- | Constructor idents in a right-hand side ('MCon' plus case
-- alternatives).
usedCtors :: MstgRhs -> [MstgIdent]
usedCtors (MClosure _ _ _ _ body _ _) = exprCtors body
usedCtors (MThunk body) = exprCtors body
usedCtors (MSingleEntry body) = exprCtors body
usedCtors (MConRhs _ con _ _) = [con]
usedCtors (MSelector _ _ _) = []

-- | Constructor idents in an expression.
exprCtors :: MstgExpr -> [MstgIdent]
exprCtors expr = case expr of
  MApp _ _ -> []
  MVar _ -> []
  MLit (NumberLit _ _) -> bootIntCtor
  MLit _ -> []
  MCon con _ -> [con]
  MOp _ _ _ _ -> []
  MCase scrut _ _ alts -> exprCtors scrut ++ concatMap altCtors alts
  MLet _ bs body ->
    concatMap (usedCtors . bindRhsOf) bs ++ exprCtors body
  MLetNoEscape _ bs body ->
    concatMap (usedCtors . bindRhsOf) bs ++ exprCtors body
  MTick _ e -> exprCtors e
  MChargeBytes _ e -> exprCtors e
  _ -> []
  where
    altCtors (MstgAlt (MDataAlt con) _ body) = con : exprCtors body
    altCtors (MstgAlt _ _ body) = exprCtors body
    bindRhsOf (MstgBind _ rhs) = rhs
    -- A numeric literal in lazy (constructor) position boxes through
    -- the pinned @I#@ row.
    bootIntCtor =
      [MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types")
        "d" "I#" Nothing Nothing]

-- | One import row.
manifestImport :: ImportRow -> LM.Import
manifestImport row = LM.Import
  { LM.importId = manifestIdent (irIdent row)
  , LM.importArity = irArity row
  , LM.importArgReps = filter (not . isVoidRep) (irArgReps row)
  , LM.importResultReps = irResReps row
  }

-- | One constructor row.
manifestCtor :: CtorRow -> LM.Constructor
manifestCtor row = LM.Constructor
  { LM.ctorId = manifestIdent (crIdent row)
  , LM.ctorTag = fromInteger (crTag row)
  , LM.ctorFieldReps = crReps row
  }

-- | Manifest identity from an 'MstgIdent' (top-level shape: unit and
-- module set, no ordinal; locals never reach manifests).
manifestIdent :: MstgIdent -> LM.Identity
manifestIdent ident = LM.Identity
  { LM.identEntity = if miNamespace ident == "d" then "constructor" else "binding"
  , LM.identUnit = maybe "" id (miUnit ident)
  , LM.identModule = maybe "" id (miModule ident)
  , LM.identName = miName ident
  , LM.identNs = miNamespace ident
  , LM.identOrd = miOrdinalAsInt (miOrdinal ident)
  , LM.identParent = miParent ident
  }
  where
    miOrdinalAsInt Nothing = Nothing
    miOrdinalAsInt (Just n) = Just (fromInteger n)

-- ---------------------------------------------------------------------------
-- Closure-tier lowering
-- ---------------------------------------------------------------------------

-- | Callee resolution for 'MApp'. The @[String]@ field is the logical
-- argument reps in formal order (void entries included); the two
-- 'Int's after the label are the physical word\/ref lane counts.
-- Imports also carry the logical arity. For a partial application of
-- an erased import, only the supplied prefix has known void positions.
data Callee
  = CalLabel Int Int Int [String] ResShape
  | CalImport Int Int Int Int [String] ResShape
  deriving (Eq, Show)

-- | Lexical value locations. Words live in long params, on the operand
-- stack, or as recomputable pure expressions (never in Java long
-- locals, keeping every frame long-free); references live in ref
-- params, Java Object locals, or as function descriptors.
data Loc
  = LWParam Int
  | LRParam Int
  | LWExpr MstgExpr
  | LRtsFlags Integer
  -- Shared nullary-join continuation (Note [Shared join workers]):
  -- the join bind's worker label and its captured lanes as
  -- @(key, rep)@ in worker formal order (void token included).
  -- The body is generated once, as that worker; a tail use is a
  -- transfer to the label, never a second expansion.
  | LJoin ResShape Int [(LocKey, String)]
  | LWField Int Int
  | LRJava Int
  | LFun Callee
  -- Zero-width state token: bound to void formals by 'paramEnv',
  -- recognized by 'argIsStateToken' at void call positions, and
  -- refused in every value lane. Carries no slot and no save.
  | LVoid
  deriving (Eq, Show)

-- | Lowering environment: lexical locations. Pushes and pops stay
-- paired at each block boundary by construction (saves are pushed by
-- the forcer and popped at the continuation entry).
data LEnv = LEnv
  { leLocs :: [(LocKey, Loc)]
  , leFormalReps :: [(LocKey, String)]
  -- Proven transparent forwarders in scope: lifted formals recorded
  -- by 'paramEnv' (@Nothing@: any saturated application forwards)
  -- and local binds already planned @ResForward@ (@Just@ logical
  -- arity), so a later local tail-calling such a sibling (the
  -- pinned @$j@ -> @fail1@ shape) plans transitively. Entries are
  -- deleted whenever a binder shadows the key (see the @extend*@
  -- helpers), carried for captures by 'capEnvOf', and filtered to
  -- the visible scope at join expansion.
  , leForwarders :: [(LocKey, Maybe Int)]
  } deriving (Eq, Show)

-- | Empty environment.
emptyEnv :: LEnv
emptyEnv = LEnv [] [] []

-- | Extend an environment (shadowing allowed: newest first).
extendEnv :: [(MstgIdent, Loc)] -> LEnv -> LEnv
extendEnv binds env = extendEnvKeys
  [(locKey ident, loc) | (ident, loc) <- binds] env

-- | Extend an environment with pre-keyed locations (sibling block
-- labels and save restores).
extendEnvKeys :: [(LocKey, Loc)] -> LEnv -> LEnv
extendEnvKeys pairs env = env
  { leLocs = pairs ++ leLocs env
  , leForwarders = filterForwarderKeys (map fst pairs) (leForwarders env)
  }

-- | Drop forwarder proofs for keys a new binder shadows.
filterForwarderKeys :: [LocKey] -> [(LocKey, Maybe Int)] -> [(LocKey, Maybe Int)]
filterForwarderKeys ks = filter ((`notElem` ks) . fst)

-- | Record a local bind planned @ResForward@ (logical arity) so
-- later locals in its scope can plan through it transitively.
extendForwarder :: MstgIdent -> Int -> LEnv -> LEnv
extendForwarder ident arity env = env
  { leForwarders = (locKey ident, Just arity)
      : filterForwarderKeys [locKey ident] (leForwarders env) }

-- | Exact single repetition carried by a binder: no reps is the
-- erased @void@ rep (as in 'planBinderReps'), one rep spells itself,
-- and a multi-rep binder has no single exact spelling to record
-- (callers keep the previous fallback for it, never a guess).
binderRepString :: MstgBinder -> Maybe String
binderRepString binder = case map repSpelling (binderReps binder) of
  [] -> Just voidRepSpelling
  [rep] -> Just rep
  _ -> Nothing

-- | Extend an environment with locations and their exact formal
-- repetitions. Case binders are not closure formals, so 'extendEnv'
-- alone left them without a 'leFormalReps' entry: a captured
-- @addr@ case binder was resynthesized by 'workerWithCaptures' as
-- @lifted@ and then refused by the exact signature check in
-- 'lowerRtsCall' (the @__hscore_fstat@ \/ @__hsbase_MD5Final@
-- saturation-closure failures). Recording the binder's own rep at
-- its binding site preserves it through capture synthesis without
-- widening any signature compatibility check.
extendEnvBinders :: [(MstgBinder, Loc)] -> LEnv -> LEnv
extendEnvBinders pairs env = env
  { leLocs = [(locKey (binderIdent binder), loc) | (binder, loc) <- pairs]
      ++ leLocs env
  , leFormalReps =
      [(locKey (binderIdent binder), rep)
       | (binder, _loc) <- pairs, Just rep <- [binderRepString binder]]
      ++ leFormalReps env
  , leForwarders = filterForwarderKeys
      (map (locKey . binderIdent . fst) pairs) (leForwarders env)
  }

-- | 'extendEnvBinders' for a binder whose exact repetition is
-- already planned as a spelling (multi-alternative arm binders,
-- planned by 'planBinderReps').
extendEnvReps :: [(MstgIdent, Loc, String)] -> LEnv -> LEnv
extendEnvReps pairs env = env
  { leLocs = [(locKey ident, loc) | (ident, loc, _rep) <- pairs]
      ++ leLocs env
  , leFormalReps = [(locKey ident, rep) | (ident, _loc, rep) <- pairs]
      ++ leFormalReps env
  , leForwarders = filterForwarderKeys
      (map (locKey . fst3) pairs) (leForwarders env)
  }
  where
    fst3 (a, _, _) = a

-- | Ident key: the exact identity (unit, module, namespace, name,
-- parent, ordinal). Ordinals distinguish shadowed locals and
-- parents distinguish same-named class methods; dropping either
-- field (or the namespace) silently collides distinct binders in
-- environments, save sets and global tables. See Note [Exact
-- Identity Keys and Import Lookup] at 'importKeyOf'.
locKey :: MstgIdent -> LocKey
locKey ident = (miUnit ident, miModule ident, miNamespace ident
  , miName ident, miParent ident, miOrdinal ident)

-- | Lowering state: next free label, accumulated info specs and
-- generated blocks, plus the current body's Java slot supply (reset
-- per body by 'withBody') and branch-label supply.
data GenSt = GenSt
  { gsNext :: Int
  , gsSpecs :: [(Int, InfoSpec)]
  , gsBlocks :: [GenBlock]
  , gsSlots :: Int
  , gsSlotKinds :: [(Int, SlotType)]
  , gsLabels :: Int
  }

-- | Fresh branch label with a readable prefix.
freshLabel :: String -> GenM String
freshLabel prefix = GenM (\st ->
  let n = gsLabels st
  in Right (prefix ++ show n, st { gsLabels = n + 1 }))

-- | One generated label body.
data GenBlock = GenBlock
  { gbLabel :: Int
  , gbWords :: Int
  , gbRefs :: Int
  , gbName :: String
  , gbRes :: ResShape
  , gbKind :: Int
  , gbOps :: [COp]
  , gbLocals :: [(Int, SlotType)]
  , gbUnboxed :: Maybe [COp]
  , gbLeaf :: Maybe [COp]
  } deriving (Eq, Show)

-- | One info-table row for @Info.initPackedInfos@.
data InfoSpec = InfoSpec
  { isLabel :: Int
  , isKind :: Int
  , isWords :: Int
  , isRefs :: Int
  , isArity :: Int
  , isWordSlots :: Int
  , isRefSlots :: Int
  , isFlags :: Int
  , isName :: String
  } deriving (Eq, Show)

-- | Allocate a fresh Java local of the given kind (longs take two
-- slots; the second half is never addressed directly).
--
-- Kinds accumulate newest-first and are reversed once by 'withBody',
-- so allocation stays constant-time per slot instead of quadratic.
freshSlot :: SlotType -> GenM Int
freshSlot kind = GenM (\st ->
  let slot = gsSlots st
  in Right (slot, st { gsSlots = slot + slotSize kind
                     , gsSlotKinds = (slot, kind) : gsSlotKinds st }))

-- | Run a body generator with a fresh slot supply starting at the
-- given base, capturing used slots and restoring the outer supply.
withBody :: Int -> GenM a -> GenM (a, [(Int, SlotType)])
withBody base (GenM run) = GenM (\st ->
  case run (st { gsSlots = base, gsSlotKinds = [] }) of
    Left why -> Left why
    Right (a, st1) -> Right ((a, reverse (gsSlotKinds st1)),
      st1 { gsSlots = gsSlots st, gsSlotKinds = gsSlotKinds st }))

-- | Record one generated block.
--
-- Blocks accumulate newest-first and are reversed once at the
-- 'lowerModuleClass' read sites, so recording stays constant-time per
-- block instead of quadratic in the block count.
recordBlock :: GenBlock -> GenM ()
recordBlock block = GenM (\st ->
  Right ((), st { gsBlocks = block : gsBlocks st }))

-- | Lowering monad: state plus fail-closed errors.
newtype GenM a = GenM { runGenM :: GenSt -> Either String (a, GenSt) }

instance Functor GenM where
  fmap f (GenM g) = GenM (\st -> case g st of
    Left why -> Left why
    Right (a, st1) -> Right (f a, st1))

instance Applicative GenM where
  pure a = GenM (\st -> Right (a, st))
  (GenM f) <*> (GenM g) = GenM (\st -> case f st of
    Left why -> Left why
    Right (h, st1) -> case g st1 of
      Left why -> Left why
      Right (a, st2) -> Right (h a, st2))

instance Monad GenM where
  (GenM g) >>= h = GenM (\st -> case g st of
    Left why -> Left why
    Right (a, st1) -> runGenM (h a) st1)

-- | Fail closed with the coverage boundary named.
refuseGen :: String -> GenM a
refuseGen why = GenM (\_ -> Left ("production-rts: " ++ why
  ++ " (" ++ closureCoverage ++ ")"))

-- | Allocate a fresh label with its info spec.
--
-- Specs accumulate newest-first (seed specs are stored reversed and
-- un-reversed once at the read site), so recording stays
-- constant-time per label instead of quadratic in the label count.
allocLabel :: Int -> Int -> Int -> Int -> String -> GenM Int
allocLabel kind nws refs arity name = allocInfo kind nws refs arity name 0 0

allocInfo :: Int -> Int -> Int -> Int -> String -> Int -> Int -> GenM Int
allocInfo kind nws refs arity name sw sr = GenM (\st ->
  let label = gsNext st
      spec = InfoSpec label kind nws refs arity sw sr (if kind == 6 then 1 else 0) name
  in Right (label, st { gsNext = label + 1
                      , gsSpecs = (label, spec) : gsSpecs st }))

-- | Look up a lexical location.
lookupLoc :: LEnv -> MstgIdent -> GenM Loc
lookupLoc env ident = case lookup (locKey ident) (leLocs env) of
  Just loc -> GenM (\st -> Right (loc, st))
  Nothing -> refuseGen ("unbound variable " ++ miName ident)

-- ---------------------------------------------------------------------------
-- Closure-tier module lowering
-- ---------------------------------------------------------------------------

-- | Per-module lowering context.
data MCtx = MCtx
  { mcOwner :: String
  , mcUnit :: String
  , mcMod :: String
  , mcTuples :: Map.Map MstgIdent Integer
  , mcCtors :: [CtorRow]
  , mcTyCons :: [MstgTyCon]
  , mcImports :: [ImportRow]
  , mcStatics :: Map.Map String StaticSlot
  , mcForwarders :: Forwarders
  , mcTops :: Map.Map LocKey CodeBind
  , mcOthers :: Map.Map LocKey (String, CodeBind)
  , mcExts :: [MstgExternal]
  , mcProofRows :: Map.Map String ([ImportRow], [MstgExternal])
  , mcBottomCafs :: Set.Set String
  } deriving (Eq, Show)

-- | Build the context: own top binds plus every other linked module's
-- top binds (for statically-bound cross-module calls).
mkCtx :: [ModulePlan] -> ModulePlan -> MCtx
mkCtx allPlans plan = MCtx
  { mcOwner = mpOwner plan
  , mcUnit = mstgUnit (mpModule plan)
  , mcMod = mstgName (mpModule plan)
  , mcTuples = Map.fromList
      [(con, arity) | MstgDataCon con _ _ arity (UnboxedLayout "tuple")
                         <- mstgDataCons (mpModule plan)]
  , mcCtors = mpCtors plan
  , mcTyCons = mstgTyCons (mpModule plan)
  , mcImports = mpImports plan
  , mcStatics = Map.fromList
      [(LM.identityKey (ssId s), s) | s <- mpStatics plan]
  -- See Note [Lifted forwarders in nested joins].
  , mcForwarders = Map.fromList
      [(cbIdent cb, Just (cbArity cb)) | cb <- mpBinds plan, cbRes cb == ResForward]
  , mcTops = Map.fromList
      [(locKey (cbIdent cb), cb) | cb <- mpBinds plan]
  , mcOthers = Map.fromList
      [ (locKey (cbIdent cb), (mpOwner other, cb))
      | other <- allPlans
      , mpOwner other /= mpOwner plan
      , cb <- mpBinds other
      ]
  , mcExts = mstgExternals (mpModule plan)
  , mcProofRows = Map.fromList
      [(mpOwner p, (mpImports p, mstgExternals (mpModule p))) | p <- allPlans]
  , mcBottomCafs = mpBottomCafs plan
  }

-- | Lower one analyzed module to its class bytes, given every linked
-- plan (for cross-module callee resolution).
lowerModuleClass :: [ModulePlan] -> ModulePlan -> Either String (String, BS.ByteString)
lowerModuleClass allPlans plan = do
  let ctx = mkCtx allPlans plan
      tops = mpBinds plan
      seedSpecs =
        [(cbLabel cb, topSpec ctx cb) | cb <- tops]
      -- Seeds are stored newest-first (reversed once here); 'allocLabel'
      -- conses on top and the full list is reversed once below, so the
      -- read sites observe insertion order (see the 'recordBlock' note).
      st0 = GenSt (length tops) (reverse seedSpecs) [] 0 [] 0
  -- Each top needs at least an instance and a static entry.
  -- Reject an impossible table before constructing its worker bodies.
  -- assembleClosureClass checks the final count with continuations.
  Closure.checkU2Limit "production-rts: method count" (2 * length tops + 3)
  (_, st1) <- runGenM (mapM_ (genTopBody ctx) tops) st0
  let allBlocks = reverse (gsBlocks st1)
      allSpecs = reverse (gsSpecs st1)
  methods <- mapM (emitBlockMethods ctx (length tops) (length allBlocks > runShardBlocks)) allBlocks
  let allMethods = concat methods
      bsm = BsmKey (mcUnit ctx) (mcMod ctx) (mcOwner ctx ++ "#$code")
      fields =
        [ ("infos", "[Lghcjvm/rts/Info;")
        , ("imports", "[Lghcjvm/rts/Info;")
        , ("statics", "[Ljava/lang/Object;")
        , ("cons", "[Lghcjvm/rts/Info;")
        ]
  initMethod <- emitInit ctx allSpecs
  runMethods <- emitRun ctx allBlocks
  infoMethod <- emitInfo ctx
  directMethods <- mapM (emitRunDirect ctx) (usedDirectShapes allBlocks)
  bytes <- assembleClosureClass (mcOwner ctx) fields
    (initMethod : runMethods ++ infoMethod : directMethods ++ allMethods) bsm
  Right (mcOwner ctx, bytes)

-- ---------------------------------------------------------------------------
-- Closure-tier method emitters
-- ---------------------------------------------------------------------------

-- | Static cross-module entry name for one label. Cross-module calls
-- are @invokestatic@ to this forwarder (the only static shape
-- 'Loader.isDirectWorkerRef' admits); the instance worker keeps the
-- @$direct@ name and @run@ supplies the physical lanes.
staticWorkerName :: Int -> String
staticWorkerName label = "b" ++ show label ++ "$sdirect"

-- | Java slot of word param @i@ (static layout: fiber@0).
swParamSlot :: Int -> Int
swParamSlot i = 1 + 2 * i

-- | Java slot of ref param @j@ (static layout: fiber@0, then words).
srParamSlot :: Int -> Int -> Int
srParamSlot nw j = 1 + 2 * nw + j

-- Note [Bounded block dispatch]
-- ~15k blocks fit in one class, but a separate private forwarder per
-- block would need a name, NameAndType and Methodref for each, in
-- addition to the worker entries. Inline short lane loads in the
-- dispatcher shards. Even at 10 bytes per lane, 256 arms of 16 lanes
-- plus the calls and switch fit in one Code attribute. Keep wider
-- forwarders separate. Only top-level labels occur in the link table,
-- so continuations in sharded classes need no static import entry.
runShardBlocks :: Int
runShardBlocks = 256

inlineLanes :: GenBlock -> Bool
inlineLanes gb = gbWords gb + gbRefs gb <= 16

-- Both paths consume reference lanes exactly once, in order.
forwardWorkerOps :: MCtx -> Int -> GenBlock -> [COp]
forwardWorkerOps ctx fiber gb =
  [CLoadRef 0, CLoadRef fiber]
  ++ concat
    [ [ CLoadRef fiber, CGetField "ghcjvm/rts/Fiber" "w" "[J"
      , CPushInt i, CALoadW ]
    | i <- [0 .. gbWords gb - 1] ]
  ++ concat
    [ [ CLoadRef fiber, CPushInt j
      , CInvokeVirtual "ghcjvm/rts/Fiber" "takeR" "(I)Ljava/lang/Object;" ]
    | j <- [0 .. gbRefs gb - 1] ]
  ++ [ CInvokeVirtual (mcOwner ctx) (workerName (gbLabel gb))
         (directDesc (gbWords gb) (gbRefs gb)), CIReturn ]

-- See Note [Bounded block dispatch].
emitBlockMethods :: MCtx -> Int -> Bool -> GenBlock -> Either String [CMethod]
emitBlockMethods ctx topCount sharded gb =
  Right (direct : [fwd | not (sharded && inlineLanes gb)]
           ++ [sd | not sharded || label < topCount])
  where
    label = gbLabel gb
    nw = gbWords gb
    nr = gbRefs gb
    owner = mcOwner ctx
    desc = directDesc nw nr
    direct = CMethod
      { cmName = workerName label
      , cmDesc = desc
      , cmAccess = 0x0011
      , cmParamSlots = instanceBase nw nr
      , cmLocals = gbLocals gb
      , cmOps = concatMap initialize (gbLocals gb) ++ gbOps gb
      }
    -- See Note [Worker locals at branch targets].
    initialize (slot, kind) = case kind of
      SInt -> [CPushInt 0, CStoreInt slot]
      SLong -> [CPushLong 0, CStoreLong slot]
      SRef -> [CNull, CStoreRef slot]
    fwd = CMethod
      { cmName = "b" ++ show label
      , cmDesc = "(Lghcjvm/rts/Fiber;)I"
      , cmAccess = 0x0002
      , cmParamSlots = 2
      , cmLocals = []
      , cmOps = forwardWorkerOps ctx 1 gb
      }
    sd = CMethod
      { cmName = staticWorkerName label
      , cmDesc = desc
      , cmAccess = 0x0019
      , cmParamSlots = staticBase nw nr
      , cmLocals = []
      , cmOps =
          [ CLdcCondy (mcUnit ctx) (mcMod ctx) (owner ++ "#$code")
          , CCheckCast owner
          , CLoadRef 0 ]
          ++ concat
            [ [CLoadLong (swParamSlot i)] | i <- [0 .. nw - 1] ]
          ++ concat
            [ [CLoadRef (srParamSlot nw j)] | j <- [0 .. nr - 1] ]
          ++ [CInvokeVirtual owner (workerName label) desc, CIReturn]
      }

-- Note [Owner CAF slots]
-- ~~~~~~~~~~~~~~~~~~~~~~
-- Linker.fillOneModule fills a slot imported from another module.
-- For the defining module it instead checks that the constructor
-- already put the registry resident in the slot. Use exactly the
-- defining module and canonical identity from Linker.cafKey, and
-- publish only after all labels have an Info. putIfAbsent returns the
-- shared cell even when an earlier import registered it first.
--
-- | @\<init\>(imports, statics, cons)@: the @Linker@ instantiation
-- shape (also accepted by @Loader.check@). Stores the three tables
-- and builds @infos@ through @Info.initPackedInfos@, exactly like
-- @boot-archive@ classes.
emitInit :: MCtx -> [(Int, InfoSpec)] -> Either String CMethod
emitInit ctx specs = do
  _ <- validateSpecs sorted
  Right CMethod
    { cmName = "<init>"
    , cmDesc = "([Lghcjvm/rts/Info;[Ljava/lang/Object;[Lghcjvm/rts/Info;)V"
    , cmAccess = 0x0001
    , cmParamSlots = 4
    , cmLocals = [(4, SRef)]
    , cmOps =
        [ CLoadRef 0
        , CInvokeSpecial "ghcjvm/rts/Code" "<init>" "()V"
        , CLoadRef 0, CLoadRef 1
        , CPutField owner "imports" "[Lghcjvm/rts/Info;"
        , CLoadRef 0, CLoadRef 2
        , CPutField owner "statics" "[Ljava/lang/Object;"
        , CLoadRef 0, CLoadRef 3
        , CPutField owner "cons" "[Lghcjvm/rts/Info;"
        , CPushInt (length ordered)
        , CNewRefArray "ghcjvm/rts/Info", CStoreRef 4
        ]
        ++ concatMap chunkOps chunks
        ++ [ CLoadRef 0, CLoadRef 4
           , CPutField owner "infos" "[Lghcjvm/rts/Info;"
           ]
        ++ concatMap ownCaf (Map.elems (mcTops ctx))
        ++ [CReturn]
    }
  where
    owner = mcOwner ctx
    -- See Note [Owner CAF slots]. No cell is needed here for an
    -- unreferenced own CAF without a slot in this module's manifest.
    ownCaf cb
      | isLiftedCafBind cb
      , Just slot <- lookupStaticSlot ctx (cbIdent cb)
      , ssKind slot == SlotCaf =
          [ CLoadRef 2, CPushInt (ssIndex slot)
          , CGetStatic "ghcjvm/rts/CafRegistry" "RUNTIME" "Lghcjvm/rts/CafRegistry;"
          , CPushString (mcMod ctx ++ "." ++ LM.identityKey (ssId slot))
          , CLoadRef 4, CPushInt (cbLabel cb), CALoadR
          , CInvokeStatic "ghcjvm/rts/Thunk" "cafThunk"
              "(Lghcjvm/rts/Info;)Lghcjvm/rts/Thunk;"
          , CInvokeVirtual "ghcjvm/rts/CafRegistry" "putIfAbsent"
              "(Ljava/lang/String;Ljava/lang/Object;)Ljava/lang/Object;"
          , CAStoreR ]
      | otherwise = []
    sorted = sortOn fst specs
    ordered = map snd sorted
    -- Fail closed on any row the RTS decoder or Java @Codegen@ would
    -- not emit: labels dense from 0 (the @infos@ index IS the label),
    -- kinds FUNCTION\/RETURN_POINT\/THUNK only ('Abi' 1\/2\/6), every
    -- packed field non-negative, flag 0\/1 and THUNK-only (Java
    -- @packedInfoFragment@), and no NUL inside a name (the names
    -- separator would corrupt the entry count).
    validateSpecs rows
      | map fst rows /= [0 .. length rows - 1] =
          Left "production-rts: info labels are not dense from 0"
      | otherwise = mapM_ validateSpec rows
    validateSpec (label, s)
      | isLabel s /= label = Left ("production-rts: info spec label mismatch at " ++ show label)
      | isKind s `notElem` [1, 2, 6] =
          Left ("production-rts: unsupported info kind " ++ show (isKind s)
            ++ " for " ++ isName s)
      | any (< 0) [isWords s, isRefs s, isArity s, isWordSlots s, isRefSlots s, isFlags s] =
          Left ("production-rts: negative packed info field for " ++ isName s)
      | isFlags s > 1 || (isFlags s == 1 && isKind s /= 6) =
          Left ("production-rts: packed info flag must be 0, or 1 on THUNK only, for " ++ isName s)
      | '\0' `elem` isName s =
          Left ("production-rts: NUL in info name " ++ show (isName s))
      | otherwise = Right ()
    packedSpec s =
      show (isLabel s) ++ "," ++ show (isKind s) ++ "," ++ show (isWords s)
        ++ "," ++ show (isRefs s) ++ "," ++ show (isArity s) ++ ","
        ++ show (isWordSlots s) ++ "," ++ show (isRefSlots s) ++ ","
        ++ show (isFlags s) ++ ";"
    -- Java @Codegen@ chunk bound: every @packed@\/@names@ @ldc@ chunk
    -- stays at or under 16000 chars, boundaries on entry boundaries
    -- (@PACKED_CHUNK_CHARS@). One oversized entry still forms its own
    -- chunk. The empty table keeps the single empty @initPackedInfos@
    -- call (count 0 returns at once in the RTS).
    chunkBound = 16000 :: Int
    chunks
      | null ordered = [(0, "", "")]
      | otherwise = go 0 0 0 [] ordered
      where
        go base _plen _nlen cur []
          | null cur = []
          | otherwise =
            [(base, concatMap packedSpec (reverse cur)
             , concatMap (\x -> isName x ++ "\0") (reverse cur))]
        go base plen nlen cur (s : rest)
          | not (null cur)
              && (plen + fragLen > chunkBound || nlen + nameLen > chunkBound) =
            (base, concatMap packedSpec (reverse cur)
            , concatMap (\x -> isName x ++ "\0") (reverse cur))
              : go (base + length cur) fragLen nameLen [s] rest
          | otherwise = go base (plen + fragLen) (nlen + nameLen) (s : cur) rest
          where
            fragLen = length (packedSpec s)
            nameLen = length (isName s) + 1
    chunkOps (base, packed, names) =
      [ CLoadRef 0, CLoadRef 4
      , CPushString packed, CPushString names, CPushInt base
      , CInvokeStatic "ghcjvm/rts/Info" "initPackedInfos"
          "(Lghcjvm/rts/Code;[Lghcjvm/rts/Info;Ljava/lang/String;Ljava/lang/String;I)V"
      ]

-- | @run(int, Fiber)@: tableswitch over block labels to the
-- lane-reading forwarders. Thunk forcing enters here through
-- @Code.run@, so no @runDirect*@ overrides are needed (the inherited
-- ones install lanes and delegate to @run@).
--
-- Large modules dispatch two-level (mirroring the Java emitter's
-- @runRange$k@ shards): @run@ tableswitches on the label's high bits
-- (@label >> 8@, via the long shift ops the @COp@ vocabulary carries)
-- to private @runRange$k@ helpers, each tableswitching on the low
-- bits (@label \& 255@) over at most 'runShardBlocks' arms. A single
-- tableswitch plus one 6-byte arm per block overflows the 65535-byte
-- @code_length@ limit past ~6500 blocks (Data.Sequence.Internal
-- reached 133714). See Note [Bounded block dispatch] for the per-shard
-- bound. Dense labels make the bit split exact: negative
-- labels arithmetic-shift to -1 and out-of-range labels fall off the
-- outer (or, in the last shard, inner) switch, all reaching the same
-- bad-run 'CFault'. Modules at or below one shard keep the original
-- single-switch body unchanged.
emitRun :: MCtx -> [GenBlock] -> Either String [CMethod]
emitRun ctx blocks
  | null sorted = Right [CMethod
      { cmName = "run"
      , cmDesc = "(ILghcjvm/rts/Fiber;)I"
      , cmAccess = 0x0001
      , cmParamSlots = 3
      , cmLocals = []
      , cmOps = [CFault 2 ("no blocks in " ++ mcMod ctx)]
      }]
  | length sorted <= runShardBlocks = Right [runFor sorted]
  | otherwise = Right (runForShards : shardMethods)
  where
    sorted = sortOn gbLabel blocks
    noMatch = "runNoMatch"
    badRun = CFault 2 ("bad run label in " ++ mcMod ctx)
    armLabel gb = "run" ++ show (gbLabel gb)
    armOps gb =
      [ CLabel (armLabel gb)
      , CLoadRef 0, CLoadRef 2
      , CInvokeVirtual (mcOwner ctx) ("b" ++ show (gbLabel gb))
          "(Lghcjvm/rts/Fiber;)I"
      , CIReturn
      ]
    runFor bs = CMethod
      { cmName = "run"
      , cmDesc = "(ILghcjvm/rts/Fiber;)I"
      , cmAccess = 0x0001
      , cmParamSlots = 3
      , cmLocals = []
      , cmOps =
          [CLoadInt 1, CTableSwitch noMatch (map armLabel bs)]
          ++ concatMap armOps bs
          ++ [CLabel noMatch, badRun]
      }
    -- One shard: 256-block chunks of the dense label space.
    chunked [] = []
    chunked xs = let (c, rest) = splitAt runShardBlocks xs
                 in c : chunked rest
    chunks = chunked sorted
    shardName, shardLabel :: Int -> String
    shardName k = "runRange$" ++ show k
    shardLabel k = "runShard" ++ show k
    runForShards = CMethod
      { cmName = "run"
      , cmDesc = "(ILghcjvm/rts/Fiber;)I"
      , cmAccess = 0x0001
      , cmParamSlots = 3
      , cmLocals = []
      , cmOps =
          [ CLoadInt 1, CI2L, CPushInt 8, CLShr, CL2I
          , CTableSwitch noMatch (map shardLabel [0 .. length chunks - 1]) ]
          ++ concatMap shardArm (zip [0 ..] chunks)
          ++ [CLabel noMatch, badRun]
      }
    shardArm (k, _) =
      [ CLabel (shardLabel k)
      , CLoadRef 0, CLoadInt 1, CLoadRef 2
      , CInvokeVirtual (mcOwner ctx) (shardName k) "(ILghcjvm/rts/Fiber;)I"
      , CIReturn
      ]
    shardOps gb
      | inlineLanes gb = CLabel (armLabel gb) : forwardWorkerOps ctx 2 gb
      | otherwise = armOps gb
    shardNoMatch = "runRangeNoMatch"
    shardMethod (k, chunk) = CMethod
      { cmName = shardName k
      , cmDesc = "(ILghcjvm/rts/Fiber;)I"
      , cmAccess = 0x0002
      , cmParamSlots = 3
      , cmLocals = []
      , cmOps =
          [ CLoadInt 1, CI2L, CPushLong 255, CLAnd, CL2I
          , CTableSwitch shardNoMatch (map armLabel chunk) ]
          ++ concatMap shardOps chunk
          ++ [CLabel shardNoMatch, badRun]
      }
    shardMethods = map shardMethod (zip [0 ..] chunks)

-- | @info(int)@: the descriptor table built by @\<init\>@.
emitInfo :: MCtx -> Either String CMethod
emitInfo ctx = Right CMethod
  { cmName = "info"
  , cmDesc = "(I)Lghcjvm/rts/Info;"
  , cmAccess = 0x0001
  , cmParamSlots = 2
  , cmLocals = []
  , cmOps =
      [ CLoadRef 0
      , CGetField (mcOwner ctx) "infos" "[Lghcjvm/rts/Info;"
      , CLoadInt 1, CALoadR, CAReturn
      ]
  }

-- | Direct-entry shapes needing @runDirect*@ overrides. None: the
-- inherited @Code.runDirect*@ methods install lanes and delegate to
-- @run@, and cross-module calls use @$sdirect@.
usedDirectShapes :: [GenBlock] -> [(Int, Int)]
usedDirectShapes _ = []

-- | @runDirect*@ override for one lane shape. Unreachable: see
-- 'usedDirectShapes'.
emitRunDirect :: MCtx -> (Int, Int) -> Either String CMethod
emitRunDirect _ _ =
  Left ("production-rts: direct-entry shapes staged (" ++ closureCoverage ++ ")")

-- | Branch-free @$jvmDirect@ leaf worker for one block. Staged: every
-- block runs through its @$direct@ worker.
genLeafFor :: MCtx -> CodeBind -> LEnv -> MstgExpr -> GenM (Maybe [COp])
genLeafFor _ _ _ _ = GenM (\st -> Right (Nothing, st))

-- | Info spec for a top-level bind, mirroring Java @Codegen@'s
-- entry-label pass exactly: a thunk-shaped bind (@Admission
-- .isThunkShape@: zero formals, @updatable@\/@single-entry@) is kind
-- 6 (@Abi.THUNK@); every other top bind is kind 1 (@Abi.FUNCTION@).
-- This tier admits thunk-shaped tops only as closed lifted CAFs
-- ('isLiftedCafBind', refused otherwise in 'planBind'), so the two
-- predicates coincide here. FUNCTION rows carry the explicit formal
-- arity ('cbArity': logical formals, void formals counting one,
-- ADR 0018 section 1) while word\/ref lanes exclude voids; slots are 0.
-- THUNK rows pack flag 1: a closed CAF captures nothing, so the
-- full-width capture proof holds vacuously (Java @Codegen@ CAF arm);
-- the RTS decodes THUNK through @thunkBlock@, which ignores the
-- packed formal arity (lanes sum, here 0).
topSpec :: MCtx -> CodeBind -> InfoSpec
topSpec ctx cb = InfoSpec
  { isLabel = cbLabel cb
  , isKind = if isLiftedCafBind cb then 6 else 1
  , isWords = cbWords cb
  , isRefs = cbRefs cb
  , isArity = cbArity cb
  , isWordSlots = 0, isRefSlots = 0
  , isFlags = if isLiftedCafBind cb then 1 else 0
  , isName = mcMod ctx ++ "." ++ Closure.escapeBase (miName (cbIdent cb))
  }

-- | Java slot where word param @i@ lives (instance layout: this@0,
-- fiber@1, words from 2).
wParamSlot :: Int -> Int
wParamSlot i = 2 + 2 * i

-- | Java slot where ref param @j@ lives (instance layout).
rParamSlot :: Int -> Int -> Int
rParamSlot nw j = 2 + 2 * nw + j

-- | First free slot after instance-layout params.
instanceBase :: Int -> Int -> Int
instanceBase nw nr = 2 + 2 * nw + nr

-- | First free slot after static-layout params (fiber@0).
staticBase :: Int -> Int -> Int
staticBase nw nr = 1 + 2 * nw + nr

-- | Environment binding function arguments (instance layout).
-- Physical slots follow lane order (words first, then refs), not
-- logical formal order: walk the logical reps, handing the next word
-- slot to each word rep and the next ref slot to each ref rep. Void
-- formals take no slot and bind to 'LVoid'.
paramEnv :: MCtx -> CodeBind -> LEnv
paramEnv _ctx cb =
  case cbRhs cb of
    MClosure _ _ _ args _ _ _ ->
      emptyEnv { leLocs = cbJoinLocs cb ++ go 0 0 (zip args (cbArgReps cb))
               , leFormalReps = zip (map (locKey . binderIdent) args) (cbArgReps cb)
               , leForwarders =
                   [(locKey (binderIdent b), Nothing)
                    | (b, rep) <- zip args (cbArgReps cb), rep == "lifted"] }
    _ -> emptyEnv
  where
    go _ _ [] = []
    go wi ri ((binder, rep) : rest)
      | isVoidRep rep = (locKey (binderIdent binder), LVoid) : go wi ri rest
      | Set.member rep wordLaneReps =
          (locKey (binderIdent binder), LWParam (wParamSlot wi)) : go (wi + 1) ri rest
      | Set.member rep refLaneReps =
          (locKey (binderIdent binder), LRParam (rParamSlot (cbWords cb) ri))
            : go wi (ri + 1) rest
      | otherwise = go wi ri rest

-- | Lift an 'Either' into the lowering monad.
liftEither :: Either String a -> GenM a
liftEither (Left why) = refuseGen why
liftEither (Right a) = GenM (\st -> Right (a, st))

-- | Fail closed unless an info row agrees with the bind shape it
-- labels, mirroring Java @Codegen@\/@Admission.isThunkShape@: a
-- thunk-shaped bind (zero formals, @updatable@\/@single-entry@ or
-- MSTG thunk form) must carry THUNK (6) -- a FUNCTION row there is
-- the misclassified-thunk defect 'Thunk.of0' would refuse at
-- runtime -- and THUNK needs zero formals. A nullary reentrant
-- FUNCTION (formal 0, entered-never-a-value) stays legal.
-- RETURN_POINT (2) never labels a 'genTopBody' block (return
-- frames are recorded by 'fillRet'); lanes and arity must match
-- the bind exactly (voids count in arity, not in lanes).
checkBlockSpec :: InfoSpec -> CodeBind -> Either String ()
checkBlockSpec s cb
  | thunkShaped cb && isKind s /= 6 =
      Left ("production-rts: thunk-shaped block labeled kind "
        ++ show (isKind s) ++ ": " ++ isName s
        ++ " (" ++ closureCoverage ++ ")")
  | isKind s == 6 && cbArity cb /= 0 =
      Left ("production-rts: THUNK block with formals " ++ show (isName s)
        ++ " (" ++ closureCoverage ++ ")")
  | isKind s `notElem` [1, 6] =
      Left ("production-rts: block info kind " ++ show (isKind s)
        ++ " for " ++ isName s ++ " (" ++ closureCoverage ++ ")")
  | isWords s /= cbWords cb || isRefs s /= cbRefs cb || isArity s /= cbArity cb =
      Left ("production-rts: info row disagrees with bind " ++ isName s
        ++ " (" ++ closureCoverage ++ ")")
  | otherwise = Right ()
  where
    thunkShaped c = cbArity c == 0 && case cbRhs c of
      MThunk _ -> True
      MSingleEntry _ -> True
      MClosure upd _ _ [] _ _ _ -> upd == "updatable" || upd == "single-entry"
      _ -> False

-- | Generate one top-level block body.
genTopBody :: MCtx -> CodeBind -> GenM ()
genTopBody ctx cb = GenM (Bifunctor.first (atBinding (mcUnit ctx) (mcMod ctx) (cbIdent cb))
                            . runGenM (emitBody ctx cb))

emitBody :: MCtx -> CodeBind -> GenM ()
emitBody ctx cb = do
  let label = cbLabel cb
      nw = cbWords cb
      nr = cbRefs cb
      env = paramEnv ctx cb
  -- The block kind IS the kind of the info row created for this
  -- label ('topSpec' seeds for tops, 'allocLabel' for locals):
  -- deriving it from the row makes block\/info disagreement
  -- impossible, and a missing or shape-mismatched row fails closed
  -- here instead of emitting a block its info would refuse
  -- (e.g. a local thunk cell built by 'Thunk.of0', which requires
  -- a THUNK info, over a FUNCTION row).
  spec <- GenM (\st -> case lookup label (gsSpecs st) of
    Just s -> Right (s, st)
    Nothing -> Left ("production-rts: no info spec for block label "
      ++ show label ++ " (" ++ closureCoverage ++ ")"))
  _ <- liftEither (checkBlockSpec spec cb)
  let blockKind = isKind spec
  body <- liftEither (case cbRhs cb of
    MClosure _ _ _ _ found _ _ -> Right found
    MThunk found -> Right found
    MSingleEntry found -> Right found
    MConRhs {} -> Left "MConRhs survived analysis"
    MSelector {} -> Left "MSelector survived analysis")
  (ops, kinds) <- withBodyGen (instanceBase nw nr)
    (lowerTail ctx env body (cbRes cb))
  leaf <- genLeafFor ctx cb env body
  recordBlock GenBlock
    { gbLabel = label, gbWords = nw, gbRefs = nr
    , gbName = gbNameOf ctx cb, gbRes = cbRes cb, gbKind = blockKind
    , gbOps = ops, gbLocals = kinds, gbUnboxed = Nothing
    , gbLeaf = leaf
    }

-- | Block display name.
gbNameOf :: MCtx -> CodeBind -> String
gbNameOf ctx cb = mcMod ctx ++ "." ++ Closure.escapeBase (miName (cbIdent cb))

-- | Syntactic free variables (by key), with bound keys removed.
--
-- The collector threads a difference list (linear, emission-ordered)
-- and a 'Set' of bound keys (logarithmic membership): the old version
-- rebuilt the bound list with @(++)@ at every binder and scanned it
-- with @`elem`@ per variable. The emitted key sequence is unchanged
-- (duplicates included).
freeVars :: MstgExpr -> [LocKey]
freeVars expr = go Set.empty expr []
  where
    go bound node rest = case node of
      MVar ident -> one bound ident rest
      MApp callee args ->
        one bound callee (argsFree bound args rest)
      MLit _ -> rest
      MCon _ args -> argsFree bound args rest
      MUnboxedReturn _ args -> argsFree bound args rest
      MOp _ args _ _ -> argsFree bound args rest
      MCase scrut b _ alts ->
        go bound scrut (altsFree (Set.insert (locKey (binderIdent b)) bound) alts rest)
        where
          altsFree _ [] tailAcc = tailAcc
          altsFree bound' (MstgAlt _ binders body : more) tailAcc =
            go (bindKeys binders bound') body (altsFree bound' more tailAcc)
      MLet _ binds body ->
        let bound' = bindKeys [b | MstgBind b _ <- binds] bound
        in rhssFree bound' [rhs | MstgBind _ rhs <- binds] (go bound' body rest)
      MLetNoEscape _ binds body ->
        let bound' = bindKeys [b | MstgBind b _ <- binds] bound
        in rhssFree bound' [rhs | MstgBind _ rhs <- binds] (go bound' body rest)
      MTick _ e -> go bound e rest
      MChargeBytes _ e -> go bound e rest
      _ -> rest
    one bound ident tailAcc =
      let k = locKey ident
       in if Set.member k bound then tailAcc else k : tailAcc
    bindKeys binders bound =
      foldr (Set.insert . locKey . binderIdent) bound binders
    argsFree _ [] tailAcc = tailAcc
    argsFree bound (MVarArg ident : more) tailAcc =
      one bound ident (argsFree bound more tailAcc)
    argsFree bound (MLitArg _ : more) tailAcc = argsFree bound more tailAcc
    rhssFree _ [] tailAcc = tailAcc
    rhssFree bound (rhs : more) tailAcc =
      rhsFree bound rhs (rhssFree bound more tailAcc)
    rhsFree bound rhs tailAcc = case rhs of
      MClosure _ _ _ args _ _ _ ->
        go (bindKeys args bound) (rhsBodyOf rhs) tailAcc
      MThunk body -> go bound body tailAcc
      MSingleEntry body -> go bound body tailAcc
      MConRhs _ _ args _ -> argsFree bound args tailAcc
      MSelector _ _ _ -> tailAcc
    rhsBodyOf (MClosure _ _ _ _ body _ _) = body
    rhsBodyOf _ = MLit (NumberLit "int" "0")

-- | Reference case: force the scrutinee to WHNF, check it is a @Con@,
-- and dispatch on its info tag with a default arm.
--
-- Default-only case (@dataAlts == []@, a default arm present): force
-- to WHNF and bind the case binder to the forced value as-is, with NO
-- @Con@ check. WHNF need not be a @Con@: 'Thunk.enterForCaseReturn'
-- also settles a @Pap@ (WHNF for polymorphic @seq@ \/@poly@ cases, and
-- a bare function @Pap@ for a single-method dictionary forced by an
-- algebraic default-only case), which a Con checkcast would fault on
-- (Java @Codegen.bindAndDispatch@: @poly@ and default-only @alg@ bind
-- the entered value and lower only the default RHS). The default body
-- lowers at the caller's result shape, so legal unboxed lanes
-- ('ResW'\/'ResTuple') ride a boxed scrutinee unchanged; illegal lane
-- combinations still refuse inside 'lowerTail'.
--
-- Any other scrutinee shape (nested case, let, tick, application,
-- ...) goes through 'forceScrutinee': install a return continuation,
-- lower the scrutinee at 'ResR' into it, then force its result to
-- WHNF in a second continuation before dispatch. Shapes 'lowerTail'
-- cannot deliver as a reference (word primops, multi-result bodies,
-- primitive cases) refuse there, fail-closed.
lowerRefCase :: MCtx -> LEnv -> MstgExpr -> MstgBinder
            -> [(MstgIdent, [MstgBinder], MstgExpr)] -> Maybe MstgExpr
            -> ResShape -> GenM [COp]
lowerRefCase ctx env scrut binder dataAlts defBody res =
  case (dataAlts, defBody) of
    ([], Just body) -> defaultOnly scrut body
    _ -> dispatch scrut
  where
    dispatch (MCon con args) = do
      conOps <- lowerConValue ctx env con args
      vSlot <- freshSlot SRef
      armOps <- analyzeRefInline ctx env binder dataAlts defBody res vSlot
      GenM (\st -> Right (conOps ++ [CStoreRef vSlot] ++ armOps, st))
    dispatch (MLit lit@(NumberLit _ _)) = do
      conOps <- lowerConValue ctx env intBoxIdent [MLitArg lit]
      vSlot <- freshSlot SRef
      armOps <- analyzeRefInline ctx env binder dataAlts defBody res vSlot
      GenM (\st -> Right (conOps ++ [CStoreRef vSlot] ++ armOps, st))
    dispatch (MVar v) = do
      vOps <- lowerRArg ctx env (MVarArg v)
      sSlot <- freshSlot SRef
      (prelude, _aLabel) <- continuationPrelude ctx DemandWHNF "caseA" env $ \envA ->
        analyzeRefForced ctx envA binder dataAlts defBody res
      forceOps <- forceEnter sSlot
      GenM (\st -> Right (vOps ++ [CStoreRef sSlot] ++ prelude ++ forceOps, st))
    dispatch scrutE =
      forceScrutinee scrutE $ \envA ->
        analyzeRefForced ctx envA binder dataAlts defBody res
    -- Force to WHNF, bind the binder as-is, lower only the default.
    defaultOnly (MCon con args) body = do
      conOps <- lowerConValue ctx env con args
      vSlot <- freshSlot SRef
      armOps <- lowerTail ctx (extendEnvBinders [(binder, LRJava vSlot)] env) body res
      GenM (\st -> Right (conOps ++ [CStoreRef vSlot] ++ armOps, st))
    defaultOnly (MLit lit@(NumberLit _ _)) body = do
      conOps <- lowerConValue ctx env intBoxIdent [MLitArg lit]
      vSlot <- freshSlot SRef
      armOps <- lowerTail ctx (extendEnvBinders [(binder, LRJava vSlot)] env) body res
      GenM (\st -> Right (conOps ++ [CStoreRef vSlot] ++ armOps, st))
    defaultOnly (MVar v) body = do
      vOps <- lowerRArg ctx env (MVarArg v)
      sSlot <- freshSlot SRef
      (prelude, _aLabel) <- continuationPrelude ctx DemandWHNF "caseA" env $ \envA ->
        bindForced envA body
      forceOps <- forceEnter sSlot
      GenM (\st -> Right (vOps ++ [CStoreRef sSlot] ++ prelude ++ forceOps, st))
    defaultOnly scrutE body =
      forceScrutinee scrutE $ \envA -> bindForced envA body
    bindForced envA body = do
      vSlot <- freshSlot SRef
      armOps <- lowerTail ctx (extendEnvBinders [(binder, LRJava vSlot)] envA) body res
      GenM (\st -> Right (takeR0Store vSlot ++ armOps, st))
    -- Two-continuation force: lower the scrutinee at 'ResR' into a
    -- return continuation, store its result, force that to WHNF into
    -- a second continuation, then run the forced-value generator.
    -- Always resume from restored locals. A second suspension must
    -- save the new slots, not aliases of the original worker arguments.
    unboxedArm (MstgAlt _ _ (MLit (NumberLit _ _))) = True
    unboxedArm (MstgAlt _ _ (MLit (CharLit _))) = True
    unboxedArm _ = False
    forceScrutinee scrutE contGen = do
      -- A nested case returning an unboxed literal cannot be forced as
      -- a closure. Do this before any literal boxing in return position.
      case scrutE of
        MCase _ _ _ arms | any unboxedArm arms ->
          refuseGen "word-valued nested scrutinee in reference case"
        _ -> pure ()
      (prelude, _) <- nonTailPrelude ctx ResR "caseR" env $ \envR -> do
        sSlot <- freshSlot SRef
        (cont, _) <- continuationPrelude ctx DemandWHNF "caseA" envR contGen
        forceOps <- forceEnter sSlot
        pure (takeR0Store sSlot ++ cont ++ forceOps)
      transfer <- lowerTail ctx env scrutE ResR
      pure (prelude ++ transfer)

-- | Take @f.r[0]@ into a local (clearing the register).
takeR0Store :: Int -> [COp]
takeR0Store slot =
  [ CLoadRef 1, CPushInt 0
  , CInvokeVirtual "ghcjvm/rts/Fiber" "takeR" "(I)Ljava/lang/Object;"
  , CStoreRef slot ]

-- | Enter a scrutinee for case return: @return
-- @Thunk.enterForCaseReturn(f, S)@@ (WHNF arrives with @RETURN@, thunks
-- with @ENTER@, both propagated to the dispatcher).
forceEnter :: Int -> GenM [COp]
forceEnter sSlot = GenM (\st -> Right
  ( [ CLoadRef 1, CLoadRef sSlot
    , CInvokeStatic "ghcjvm/rts/Thunk" "enterForCaseReturn"
        "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I"
    , CIReturn ]
  , st))

-- | Analyzer after forcing: take the WHNF value and dispatch.
analyzeRefForced :: MCtx -> LEnv -> MstgBinder
                -> [(MstgIdent, [MstgBinder], MstgExpr)] -> Maybe MstgExpr
                -> ResShape -> GenM [COp]
analyzeRefForced ctx env binder dataAlts defBody res = do
  vSlot <- freshSlot SRef
  armOps <- analyzeRefInline ctx env binder dataAlts defBody res vSlot
  GenM (\st -> Right (takeR0Store vSlot ++ armOps, st))

-- | Dispatch on a @Con@ in a local: check, tag, per-alt arms.
analyzeRefInline :: MCtx -> LEnv -> MstgBinder
                -> [(MstgIdent, [MstgBinder], MstgExpr)] -> Maybe MstgExpr
                -> ResShape -> Int -> GenM [COp]
analyzeRefInline ctx env binder dataAlts defBody res vSlot = do
  rows <- mapM (liftEither . findCtor ctx) [con | (con, _, _) <- dataAlts]
  tagSlot <- freshSlot SInt
  lOk <- freshLabel "con"
  let envB = extendEnvBinders [(binder, LRJava vSlot)] env
      check =
        [ CLoadRef vSlot, CInstanceOf "ghcjvm/rts/Con", CIfNe lOk
        , CFault 1 "case on non-constructor", CLabel lOk
        , CLoadRef vSlot, CCheckCast "ghcjvm/rts/Con"
        , CGetField "ghcjvm/rts/Con" "info" "Lghcjvm/rts/Info;"
        , CGetField "ghcjvm/rts/Info" "tag" "I", CStoreInt tagSlot ]
  arms <- mapM (dataArm envB tagSlot res) (zip rows dataAlts)
  defOps <- case defBody of
    Just body -> lowerTail ctx envB body res
    Nothing -> GenM (\st -> Right ([CFault 1 "no case alternative matched"], st))
  GenM (\st -> Right (check ++ concat arms ++ defOps, st))
  where
    -- One constructor arm: tag compare, field binds, body.
    dataArm envB tagSlot resA (row, (con, binders, body)) = do
      let tag = fromInteger (crTag row) :: Int
          reps = crReps row
      _ <- liftEither (if length binders == length reps then Right ()
        else Left ("production-rts: field arity mismatch for "
          ++ miName con))
      lNext <- freshLabel "csn"
      (binds, storeOps) <- fieldBinds envB vSlot row binders
      armOps <- lowerTail ctx binds body resA
      GenM (\st -> Right ([CLoadInt tagSlot, CPushInt tag, CIfCmpNe lNext]
        ++ storeOps ++ armOps ++ [CLabel lNext], st))
    -- Bind fields positionally: references stored once into fresh
    -- locals, words re-read from the (immutable) constructor per use.
    fieldBinds envB vSlotA row binders = do
      lanes <- liftEither (mapM repLane (crReps row))
      let idxs = fieldIndices lanes
      pairs <- mapM (bindOne vSlotA) (zip binders idxs)
      GenM (\st -> Right
        ((extendEnvBinders (concatMap fst pairs) envB, concatMap snd pairs), st))
      where
        bindOne slot (bnd, (WL, i)) = GenM (\st -> Right
          (([(bnd, LWField slot i)], []), st))
        bindOne _ (bnd, (RL, i)) = do
          s <- freshSlot SRef
          GenM (\st -> Right (([(bnd, LRJava s)],
            [CLoadRef vSlotA, CCheckCast "ghcjvm/rts/Con", CPushInt i
            , CInvokeVirtual "ghcjvm/rts/Con" "ref"
                "(I)Ljava/lang/Object;"
            , CStoreRef s]), st))

-- | Tail-position case. Word cases dispatch on literals; reference
-- cases force the scrutinee then dispatch on constructor tags with a
-- default arm. Every arm is itself tail-lowered.
lowerCaseTail :: MCtx -> LEnv -> MstgExpr -> MstgBinder -> MstgAltType -> [MstgAlt]
             -> ResShape -> GenM [COp]
-- As in lowerTail, annotations do not change the value or its lane.
lowerCaseTail ctx env (MTick _ e) binder ty@(MPrimAlt _) alts res =
  lowerCaseTail ctx env e binder ty alts res
lowerCaseTail ctx env (MChargeBytes _ e) binder ty@(MPrimAlt _) alts res =
  lowerCaseTail ctx env e binder ty alts res
lowerCaseTail ctx env scrut binder ty alts res = do
  let dataAlts =
        [(con, binders, body) | MstgAlt (MDataAlt con) binders body <- alts]
      litAlts =
        [(lit, binders, body) | MstgAlt (MLitAlt lit) binders body <- alts]
      defBodies = [body | MstgAlt MDefaultAlt _ body <- alts]
  _ <- liftEither (if length defBodies <= 1 then Right ()
    else Left "production-rts: multiple default arms")
  let defBody = case defBodies of
        [body] -> Just body
        _ -> Nothing
  -- Cross-kind alternatives are ambiguous: the Java admission check
  -- (Codegen.bindAndDispatch) refuses a data arm under a primitive
  -- case and a literal arm under a poly\/alg case. Silently dropping
  -- such an arm would miscompile, so fail closed here.
  case ty of
    MPrimAlt rep
      -- Addr# is unboxed, but an Addr carrier occupies a reference
      -- lane. Bind it without entering the carrier as a thunk.
      | repSpelling rep == "addr"
      , MOp (MPrimOp "plusAddr#") [base, MLitArg (NumberLit "int" raw)] [MstgRep "addr"] _ <- scrut
      , Just offset <- rtsFlagsOffset env base
      , [MstgAlt MDefaultAlt [] body] <- alts -> do
          delta <- liftEither (wordLitValue "int" raw)
          let loc = LRtsFlags (offset + delta)
          lowerTail ctx (extendEnvBinders [(binder, loc)] env) body res
      | repSpelling rep == "addr" -> case alts of
          [MstgAlt MDefaultAlt [] body] -> do
            (prelude, _) <- nonTailPrelude ctx ResR "addrCase" env $ \envA -> do
              slot <- freshSlot SRef
              rest <- lowerTail ctx (extendEnvBinders [(binder, LRJava slot)] envA) body res
              pure (takeR0Store slot ++ rest)
            transfer <- lowerTail ctx env scrut ResR
            pure (prelude ++ transfer)
          _ -> refuseGen "address case requires one default alternative"
      | null dataAlts -> lowerWordCase ctx env scrut binder litAlts defBody res
      | otherwise -> refuseGen "data alternative in primitive case"
    MPolyAlt
      | null litAlts -> lowerRefCase ctx env scrut binder dataAlts defBody res
      | otherwise -> refuseGen "literal alternative in reference case"
    MAlgAlt _
      | null litAlts -> lowerRefCase ctx env scrut binder dataAlts defBody res
      | otherwise -> refuseGen "literal alternative in reference case"
    MMultiAlt arity -> lowerMultiSingleTail ctx env scrut binder arity alts res

-- | Note [Four-result double decode primop]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Family (exact GHC spelling, bare 'MPrimOp' only):
-- @decodeDouble_2Int# :: Double# -> (# Int#, Word#, Word#, Int# #)@
-- (sign, man_high, man_low, exp), confirmed on the pinned JSTG
-- corpus (@result_reps [int,word,word,int]@ over a @double@
-- operand in @GHC.Internal.PrimopWrappers@) and the Java
-- @Primops@ spec (@decodeDouble_2Int#@: @[DOUBLE] -> [INT,WORD,
-- WORD,INT]@). Every other spelling stays outside ('Nothing').
--
-- Semantics are the Java compiler leg's @DoubleFamily@ emitter
-- verbatim, which transcribes pinned @StgPrimFloat.c@
-- @__decodeDouble_2Int@: the sign is the raw sign bit mapped to
-- @-1@ \/ @1@ for EVERY input (both zeros included: @+0@ decodes
-- to @(1,0,0,0)@ and @-0@ to @(-1,0,0,0)@, the @FPEXACT-001@ pin
-- the Java leg enforces; the C zero path leaves @man_sign@
-- unwritten, a native-oracle defect, not language semantics);
-- zero (either sign) has mantissa @(0,0)@ and exponent @0@;
-- normals gain the hidden bit; subnormals normalize with the
-- exponent decremented per shift; infinity\/NaN take the normal
-- mechanical path (exponent field @0x7FF@, hidden bit set,
-- fraction verbatim, exponent @972@). The two @Word#@ mantissa
-- lanes are the zero-extended high and low 32-bit halves of the
-- unsigned packed mantissa, in declaration order.
--
-- Emission prefers the existing production ABI already used by
-- 'lowerFpDecode': the operand rides 'fpOperandBits' (@False@:
-- binary64 raw bits) and is stored into a fresh long local
-- FIRST, so no @Fiber.w@ store below can clobber a word-bank
-- operand still to be read. The signed mantissa and exponent
-- come from @ghcjvm.rts.RealFastOps.decodeDoubleMantissa@ \/
-- @decodeDoubleExponent@ (@(J)J@, the pinned
-- @__decodeDouble_Int64@ decomposition); every further value is
-- computed into a fresh local before any bank store. The sign
-- is branchless from the raw bits (@s = bits >> 63@ arithmetic,
-- @sign = 1 xor (s << 1)@: @1@ for +, @-1@ for -), which keeps
-- the signed zero distinction the signed mantissa cannot carry.
-- The unsigned mantissa is the branchless absolute value
-- @(m xor s) - s@ of the signed mantissa (@s = m >> 63@); this
-- is exact because the decoded magnitude is below @2^53@, so
-- the signed mantissa is never @Long.MIN_VALUE@, and zero maps
-- to zero. Results are stored into @Fiber.w[0]@ (sign),
-- @Fiber.w[1]@ (man_high, @mag >>> 32@), @Fiber.w[2]@ (man_low,
-- @mag & 0xFFFFFFFF@) and @Fiber.w[3]@ (exponent), the @int@
-- results already denoting their widened long-lane values
-- exactly as 'lowerFpDecode' widens its @int@ exponent, leaving
-- the operand stack empty; exact result-lane admission, the
-- terminal status and the continuation\/reload are the
-- caller's (the integrator wiring at @MOp@, tail and multi,
-- mirroring the 'lowerFpDecode' group in 'primTransfer').
-- Declared result reps must be exactly @[int,word,word,int]@
-- (void-filtered, mirroring 'statePrimop'); any other list, or
-- an arity other than one, refuses fail-closed. A
-- reference-lane, wrong-width-literal or unbound operand
-- refuses in 'fpOperandBits'.
lowerDecodeDouble2 :: MCtx -> LEnv -> MstgOp -> [MstgArg] -> [MstgRep]
                   -> Maybe (GenM [COp])
lowerDecodeDouble2 ctx env op args reps = case op of
  MPrimOp name
    | name == "decodeDouble_2Int#" -> Just (lowerFam name)
  _ -> Nothing
  where
    physical = filter (not . isVoidRep) (map repSpelling reps)
    storeW :: Int -> [COp] -> [COp]
    storeW ix vals =
      [ CLoadRef 1, CGetField "ghcjvm/rts/Fiber" "w" "[J", CPushInt ix ]
        ++ vals ++ [CAStoreW]
    lowerFam name = do
      _ <- liftEither (if physical == ["int", "word", "word", "int"] then Right ()
        else Left ("production-rts: " ++ name ++ " declares result reps "
          ++ show reps ++ ", want [int,word,word,int]"
          ++ " (" ++ closureCoverage ++ ")"))
      case args of
        [arg] -> do
          bitsSlot <- freshSlot SLong
          mantSlot <- freshSlot SLong
          expSlot <- freshSlot SLong
          maskSlot <- freshSlot SLong
          magSlot <- freshSlot SLong
          signSlot <- freshSlot SLong
          bitsOps <- fpOperandBits ctx env "fp-decode" name False arg
          GenM (\st -> Right
            ( bitsOps ++ [CStoreLong bitsSlot]
            ++ [ CLoadLong bitsSlot
               , CInvokeStatic "ghcjvm/rts/RealFastOps"
                   "decodeDoubleMantissa" "(J)J"
               , CStoreLong mantSlot
               , CLoadLong bitsSlot
               , CInvokeStatic "ghcjvm/rts/RealFastOps"
                   "decodeDoubleExponent" "(J)J"
               , CStoreLong expSlot
               , CLoadLong bitsSlot, CPushInt 63, CLShr
               , CPushInt 1, CLShl, CPushLong 1, CLXor
               , CStoreLong signSlot
               , CLoadLong mantSlot, CPushInt 63, CLShr
               , CStoreLong maskSlot
               , CLoadLong mantSlot, CLoadLong maskSlot, CLXor
               , CLoadLong maskSlot, CLSub
               , CStoreLong magSlot ]
            ++ storeW 0 [CLoadLong signSlot]
            ++ storeW 1 [CLoadLong magSlot, CPushInt 32, CLShrL]
            ++ storeW 2 [CLoadLong magSlot, CPushLong 4294967295, CLAnd]
            ++ storeW 3 [CLoadLong expSlot]
            , st))
        _ -> refuseGen (name ++ " arity: want 1, saw "
          ++ show (length args) ++ " (" ++ closureCoverage ++ ")")

-- | Note [FP decode primops]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Family (exact GHC spellings, bare 'MPrimOp' only):
-- @decodeFloat_Int# :: Float# -> (# Int#, Int# #)@ and
-- @decodeDouble_Int64# :: Double# -> (# Int64#, Int# #)@, confirmed
-- on the pinned JSTG corpus (@result_reps [int,int]@ over a
-- @float@ operand in @GHC.Internal.Float@ \/
-- @GHC.Internal.Float.RealFracMethods@; @result_reps
-- [int64,int]@ over a @double@ operand likewise), and the Java
-- @Primops@ specs (@decodeFloat_Int#@: @[FLOAT] -> [INT,INT]@;
-- @decodeDouble_Int64#@: @[DOUBLE] -> [INT64,INT]@).
-- Four-result @decodeDouble_2Int#@ uses the dedicated
-- 'lowerDecodeDouble2' transfer above.
--
-- Emission delegates to the exact production RTS scalar decodes
-- @ghcjvm.rts.RealFastOps.decodeFloatMantissa@ \/ @decodeFloatExponent@
-- (@(I)I@) and @decodeDoubleMantissa@ \/ @decodeDoubleExponent@
-- (@(J)J@) -- Loader-allowlisted owners whose bodies are the pinned
-- @StgPrimFloat.c@ @__decodeFloat_Int@ \/ @__decodeDouble_Int64@
-- decompositions (@DoubleFamily@): zero (either sign) decodes to
-- @(0,0)@, normals gain the hidden bit, subnormals normalize,
-- infinity\/NaN take the normal mechanical path, and the signed
-- mantissa carries the raw sign. No reimplemented loop, no FP
-- instruction, and no approximation: mantissa and exponent are
-- bit-exact for every input pattern, and there is no fault path
-- in either RTS method to preserve.
--
-- The single operand rides the shared 'fpOperandBits' helper
-- ('True' for @Float#@: canonical @FloatBits@ literal or word-lane
-- variable as zero-extended binary32 bits; 'False' for @Double#@:
-- binary64 raw bits) and is stored into a fresh long local FIRST,
-- so both RTS calls read the same bits after the operand stack has
-- been drained. Results are stored into @Fiber.w[0]@ (mantissa)
-- and @Fiber.w[1]@ (exponent), the @int@ results sign-extended
-- @i2l@ to the 64-bit word lane exactly as the carry\/borrow flag
-- is widened in 'lowerCarryOps', leaving the operand stack empty;
-- exact result-lane admission and the continuation\/reload are
-- the caller's (the integrator wiring at @MOp@, tail and multi).
-- Declared result reps must be exactly the physical spec above
-- (void-filtered, mirroring 'statePrimop'); any other list, or an
-- arity other than one, refuses fail-closed. A reference-lane,
-- wrong-width-literal or unbound operand refuses in
-- 'fpOperandBits'.
lowerFpDecode :: MCtx -> LEnv -> MstgOp -> [MstgArg] -> [MstgRep]
              -> Maybe (GenM [COp])
lowerFpDecode ctx env op args reps = case op of
  MPrimOp name
    | name `elem` famNames -> Just (lowerFam name)
  _ -> Nothing
  where
    famNames = ["decodeFloat_Int#", "decodeDouble_Int64#"]
    physical = filter (not . isVoidRep) (map repSpelling reps)
    isFloatName nm = nm == "decodeFloat_Int#"
    expectedReps nm
      | isFloatName nm = ["int", "int"]
      | otherwise = ["int64", "int"]
    storeW :: Int -> [COp] -> [COp]
    storeW ix vals =
      [ CLoadRef 1, CGetField "ghcjvm/rts/Fiber" "w" "[J", CPushInt ix ]
        ++ vals ++ [CAStoreW]
    lowerFam name = do
      _ <- liftEither (if physical == expectedReps name then Right ()
        else Left ("production-rts: " ++ name ++ " declares result reps "
          ++ show reps ++ ", want " ++ show (expectedReps name)
          ++ " (" ++ closureCoverage ++ ")"))
      case args of
        [arg] -> do
          bitsSlot <- freshSlot SLong
          bitsOps <- fpOperandBits ctx env "fp-decode" name (isFloatName name) arg
          let narrow = [CLoadLong bitsSlot, CL2I]
              mantissaOps
                | isFloatName name =
                    narrow ++ [ CInvokeStatic "ghcjvm/rts/RealFastOps"
                                  "decodeFloatMantissa" "(I)I"
                              , CI2L ]
                | otherwise =
                    [ CLoadLong bitsSlot
                    , CInvokeStatic "ghcjvm/rts/RealFastOps"
                        "decodeDoubleMantissa" "(J)J" ]
              exponentOps
                | isFloatName name =
                    narrow ++ [ CInvokeStatic "ghcjvm/rts/RealFastOps"
                                  "decodeFloatExponent" "(I)I"
                              , CI2L ]
                | otherwise =
                    [ CLoadLong bitsSlot
                    , CInvokeStatic "ghcjvm/rts/RealFastOps"
                        "decodeDoubleExponent" "(J)J" ]
          GenM (\st -> Right
            ( bitsOps ++ [CStoreLong bitsSlot]
              ++ storeW 0 mantissaOps
              ++ storeW 1 exponentOps
            , st))
        _ -> refuseGen (name ++ " arity: want 1, saw "
          ++ show (length args) ++ " (" ++ closureCoverage ++ ")")

-- | Note [Two-result word carry primops]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Family (exact GHC spellings, bare 'MPrimOp' only): @plusWord2#@,
-- @addWordC#@, @subWordC#@ and @timesWord2#@. These are the
-- two-result rows of the Java @Primops@ specs (@addWordC#@\/
-- @subWordC#@: @[WORD,WORD] -> [WORD,INT]@; @plusWord2#@\/
-- @timesWord2#@: @[WORD,WORD] -> [WORD,WORD]@), confirmed on the
-- pinned JSTG corpus (@result_reps [word,int]@ \/ @[word,word]@
-- over two word arguments in @GHC.Internal.Bignum.*@). Result
-- order is the pinned primop order, not storage order:
-- @addWordC#@ \/ @subWordC#@ are @(# low, carry\/borrow #)@ while
-- @plusWord2#@ \/ @timesWord2#@ are @(# high, low #)@
-- (@WordArithmeticFamily@ in @jvm\/compiler@).
--
-- Emission mirrors @WordArithmeticFamily.carryOp@ \/ the
-- @timesWord2#@ emitter exactly, in this tier's register
-- discipline: both operands are lowered on the word lane
-- ('lowerWArg') and stored into fresh locals FIRST, both results
-- are computed into fresh locals, and only then stored into the
-- fiber word registers -- so no @Fiber.w@ write can clobber an
-- operand register still to be read. The carry\/borrow flag is
-- the unsigned @Long.compareUnsigned@ of (truncated sum, first
-- addend) for add\/plus, and of (minuend, subtrahend) for sub --
-- exactly 0 or 1, never a signed-overflow test. The Java leg
-- folds the @compareUnsigned@ int with @>>>31@ then @i2l@; here
-- the widened long is folded with @>>>63@ instead (identical on
-- the only values @compareUnsigned@ returns: -1, 0, 1), the
-- branchless idiom 'comparisonBit' already uses. @timesWord2#@
-- is @Math.unsignedMultiplyHigh@ for the high word and the
-- truncated @lmul@ for the low word.
--
-- Both 64-bit results are stored into @Fiber.w[0]@ \/ @Fiber.w[1]@
-- (the first declared result in lane 0, the second in lane 1,
-- carry\/borrow flags widened to long) and the operand stack is
-- left empty; exact result-lane admission and the
-- continuation\/reload are the caller's (the integrator wiring
-- at @MOp@, tail and multi). Declared result reps must be
-- exactly the physical spec above (void-filtered, mirroring
-- 'statePrimop'); any other list, or an arity other than two,
-- refuses fail-closed. A reference-lane or unbound operand
-- refuses in 'lowerWArg'.
lowerCarryOps :: MCtx -> LEnv -> MstgOp -> [MstgArg] -> [MstgRep]
              -> Maybe (GenM [COp])
lowerCarryOps ctx env op args reps = case op of
  MPrimOp name
    | name `elem` famNames -> Just (lowerFam name)
  _ -> Nothing
  where
    famNames = ["plusWord2#", "addWordC#", "subWordC#", "timesWord2#"]
    physical = filter (not . isVoidRep) (map repSpelling reps)
    expectedReps name
      | name == "addWordC#" || name == "subWordC#" = ["word", "int"]
      | otherwise = ["word", "word"]
    storeW :: Int -> [COp] -> [COp]
    storeW ix vals =
      [ CLoadRef 1, CGetField "ghcjvm/rts/Fiber" "w" "[J", CPushInt ix ]
        ++ vals ++ [CAStoreW]
    lowerFam name = do
      _ <- liftEither (if physical == expectedReps name then Right ()
        else Left ("production-rts: " ++ name ++ " declares result reps "
          ++ show reps ++ ", want " ++ show (expectedReps name)
          ++ " (" ++ closureCoverage ++ ")"))
      case args of
        [a1, a2] -> do
          xSlot <- freshSlot SLong
          ySlot <- freshSlot SLong
          xOps <- lowerWArg ctx env a1
          yOps <- lowerWArg ctx env a2
          let operands = xOps ++ [CStoreLong xSlot]
                ++ yOps ++ [CStoreLong ySlot]
          case name of
            "timesWord2#" -> do
              hiSlot <- freshSlot SLong
              loSlot <- freshSlot SLong
              GenM (\st -> Right
                ( operands
                  ++ [ CLoadLong xSlot, CLoadLong ySlot
                     , CInvokeStatic "java/lang/Math" "unsignedMultiplyHigh"
                         "(JJ)J"
                     , CStoreLong hiSlot
                     , CLoadLong xSlot, CLoadLong ySlot, CLMul
                     , CStoreLong loSlot ]
                  ++ storeW 0 [CLoadLong hiSlot]
                  ++ storeW 1 [CLoadLong loSlot]
                , st))
            _ -> do
              -- Only plusWord2# \/ addWordC# \/ subWordC# remain
              -- (famNames guard).
              rSlot <- freshSlot SLong
              fSlot <- freshSlot SLong
              let isSub = name == "subWordC#"
                  arith = if isSub then CLSub else CLAdd
                  cmpOps
                    | isSub = [CLoadLong xSlot, CLoadLong ySlot]
                    | otherwise = [CLoadLong rSlot, CLoadLong xSlot]
                  flagOps = cmpOps
                    ++ [ CInvokeStatic "java/lang/Long" "compareUnsigned"
                           "(JJ)I"
                       , CI2L, CPushInt 63, CLShrL ]
                  (firstOps, secondOps)
                    | name == "plusWord2#" =
                        ([CLoadLong fSlot], [CLoadLong rSlot])
                    | otherwise =
                        ([CLoadLong rSlot], [CLoadLong fSlot])
              GenM (\st -> Right
                ( operands
                  ++ [CLoadLong xSlot, CLoadLong ySlot, arith
                    , CStoreLong rSlot]
                  ++ flagOps ++ [CStoreLong fSlot]
                  ++ storeW 0 firstOps
                  ++ storeW 1 secondOps
                , st))
        _ -> refuseGen (name ++ " arity: want 2, saw "
          ++ show (length args) ++ " (" ++ closureCoverage ++ ")")

-- | Note [Wide and narrow quotRem primops]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Family (exact GHC spellings, bare 'MPrimOp' only):
-- @quotRemWord2#@ and the narrow pairs @quotRemInt8#@ \/
-- @quotRemInt16#@ \/ @quotRemInt32#@ \/ @quotRemWord8#@ \/
-- @quotRemWord16#@ \/ @quotRemWord32#@. These are the remaining
-- two-result quotRem rows of the Java @Primops@ specs
-- (@quotRemWord2#@: @[WORD,WORD,WORD] -> [WORD,WORD]@, args are
-- high word, low word, divisor, result @(# quot, rem #)@;
-- narrow pairs: @[T,T] -> [T,T]@ for @T@ the narrow rep), confirmed
-- on the pinned JSTG corpus (@result_reps [word,word]@ over three
-- word arguments in @GHC.Internal.Bignum.*@; @[int8,int8]@ \/
-- @[word8,word8]@ etc. over two arguments in
-- @GHC.Internal.Int@ \/ @GHC.Internal.Word@ \/ @GHC.Internal.Classes@).
--
-- Emission mirrors the eager Java families exactly, in this tier's
-- register discipline: every operand is lowered on the word lane
-- ('lowerWArg') and stored into a fresh local FIRST, both results
-- are computed into fresh locals, and only then stored into the
-- fiber word registers @Fiber.w[0]@ \/ @Fiber.w[1]@ (quotient first,
-- remainder second), leaving the operand stack empty. No trailing
-- status\/return instruction is emitted on the normal path; exact
-- result-lane admission and the continuation\/reload are the
-- caller's (the integrator wiring at @MOp@, tail and multi).
--
-- * Narrow pairs mirror @SizedFamily@ bit-for-bit: one signed
--   @ldiv@ on the canonical lanes (signed lanes sign-extended,
--   word lanes zero-extended non-negative, so the signed divide is
--   exact for both), the quotient narrowed to width (signed:
--   @signExtendOps@; unsigned: @maskOps@, the @EmitterSupport.narrow@
--   forms), then @r = x - q*y@ narrowed likewise. Narrow signed
--   @MIN\/-1@ wraps through the same narrowing instead of raising,
--   exactly as the eager leg -- no overflow bail. A zero divisor
--   raises inside the @ldiv@ itself, before either result store,
--   exactly like the eager leg.
-- * @quotRemWord2#@ mirrors @WordQuotRem2Family@: the domain is
--   divisor nonzero and high word unsigned-below the divisor. The
--   zero-divisor guard and the sign-flip unsigned high-word guard
--   fault through 'CFault' (this tier has no @athrow@ COp) with the
--   Java leg's exact messages (@"/ by zero"@,
--   @"quotRemWord2#: high word >= divisor"@) at an empty stack --
--   fail-closed, never a defined pair outside the domain. The
--   single-limb fast path (@high == 0@: one
--   @Long.divideUnsigned@, then @r = low - q*d@) and the fully
--   unrolled 64-step restoring division over the low word are the
--   eager emitter's two paths, kept in the same order; every branch
--   is forward (the tier admits no backward branch), and the stack
--   is empty at every label. Results are the exact 128-by-64
--   unsigned quotient and remainder.
--
-- Declared result reps must be exactly the physical spec above
-- (void-filtered, mirroring 'statePrimop'); any other list, or an
-- arity other than the spec (three for @quotRemWord2#@, two for the
-- narrow pairs), refuses fail-closed. A reference-lane or unbound
-- operand refuses in 'lowerWArg'.
lowerWideQuot :: MCtx -> LEnv -> MstgOp -> [MstgArg] -> [MstgRep]
              -> Maybe (GenM [COp])
lowerWideQuot ctx env op args reps = case op of
  MPrimOp name
    | name `elem` famNames -> Just (lowerFam name)
  _ -> Nothing
  where
    famNames = [ "quotRemWord2#"
               , "quotRemInt8#", "quotRemInt16#", "quotRemInt32#"
               , "quotRemWord8#", "quotRemWord16#", "quotRemWord32#" ]
    physical = filter (not . isVoidRep) (map repSpelling reps)
    -- (bits, signed) for the narrow pairs; Nothing for the wide row.
    narrowSpec name = lookup name
      [ ("quotRemInt8#", (8, True)), ("quotRemInt16#", (16, True))
      , ("quotRemInt32#", (32, True)), ("quotRemWord8#", (8, False))
      , ("quotRemWord16#", (16, False)), ("quotRemWord32#", (32, False)) ]
    expectedReps name
      | name == "quotRemWord2#" = ["word", "word"]
      | otherwise = let r = case name of
                           "quotRemInt8#" -> "int8"
                           "quotRemInt16#" -> "int16"
                           "quotRemInt32#" -> "int32"
                           "quotRemWord8#" -> "word8"
                           "quotRemWord16#" -> "word16"
                           _ -> "word32"
                    in [r, r]
    storeW :: Int -> [COp] -> [COp]
    storeW ix vals =
      [ CLoadRef 1, CGetField "ghcjvm/rts/Fiber" "w" "[J", CPushInt ix ]
        ++ vals ++ [CAStoreW]
    minLong = -9223372036854775808
    lowerFam name = do
      _ <- liftEither (if physical == expectedReps name then Right ()
        else Left ("production-rts: " ++ name ++ " declares result reps "
          ++ show reps ++ ", want " ++ show (expectedReps name)
          ++ " (" ++ closureCoverage ++ ")"))
      case narrowSpec name of
        Just (bits, signed) -> lowerNarrow name bits signed
        Nothing -> lowerWide name
    canon bits signed
      | signed = signExtendOps bits
      | otherwise = maskOps bits
    lowerNarrow name bits signed = case args of
      [a1, a2] -> do
        xSlot <- freshSlot SLong
        ySlot <- freshSlot SLong
        qSlot <- freshSlot SLong
        xOps <- lowerWArg ctx env a1
        yOps <- lowerWArg ctx env a2
        let operands = xOps ++ [CStoreLong xSlot]
              ++ yOps ++ [CStoreLong ySlot]
            cn = canon bits signed
        GenM (\st -> Right
          ( operands
            ++ [ CLoadLong xSlot, CLoadLong ySlot, CLDiv ]
            ++ cn ++ [CStoreLong qSlot]
            ++ storeW 0 [CLoadLong qSlot]
            ++ storeW 1 ([ CLoadLong xSlot, CLoadLong qSlot
                         , CLoadLong ySlot, CLMul, CLSub ] ++ cn)
          , st))
      _ -> refuseGen (name ++ " arity: want 2, saw "
        ++ show (length args) ++ " (" ++ closureCoverage ++ ")")
    lowerWide name = case args of
      [aHi, aLo, aD] -> do
        hiSlot <- freshSlot SLong
        loSlot <- freshSlot SLong
        dSlot <- freshSlot SLong
        qSlot <- freshSlot SLong
        rSlot <- freshSlot SLong
        lNz <- freshLabel "qrw2nz"
        lHi <- freshLabel "qrw2hi"
        lFull <- freshLabel "qrw2full"
        lDone <- freshLabel "qrw2done"
        carry <- freshSlot SInt
        nextLabels <- mapM (\_ -> (,) <$> freshLabel "qrw2sub" <*> freshLabel "qrw2nx")
                      ([63, 62 .. 0] :: [Int])
        hiOps <- lowerWArg ctx env aHi
        loOps <- lowerWArg ctx env aLo
        dOps <- lowerWArg ctx env aD
        let operands = hiOps ++ [CStoreLong hiSlot]
              ++ loOps ++ [CStoreLong loSlot]
              ++ dOps ++ [CStoreLong dSlot]
            bitVal i = let v = (2 :: Integer) ^ i
                       in if v >= 2 ^ (63 :: Int) then v - 2 ^ (64 :: Int) else v
            -- The shifted remainder has 65 significant bits. A carry
            -- forces subtraction even if the low word compares smaller.
            step i (lSub, lNext) =
                 [ CLoadLong rSlot, CPushInt 63, CLShrL, CL2I, CStoreInt carry
                 , CLoadLong rSlot, CPushInt 1, CLShl
                 , CLoadLong loSlot, CPushInt i, CLShrL
                 , CPushLong 1, CLAnd, CLOr, CStoreLong rSlot
                 , CLoadInt carry, CIfNe lSub
                 , CLoadLong rSlot, CPushLong minLong, CLXor
                 , CLoadLong dSlot, CPushLong minLong, CLXor, CLCmp
                 , CPushInt 0, CIfCmpLt lNext
                 , CLabel lSub
                 , CLoadLong rSlot, CLoadLong dSlot, CLSub
                 , CStoreLong rSlot
                 , CLoadLong qSlot, CPushLong (bitVal i), CLOr
                 , CStoreLong qSlot, CLabel lNext ]
            steps = concat (zipWith step ([63, 62 .. 0] :: [Int]) nextLabels)
        GenM (\st -> Right
          ( operands
            ++ [ CLoadLong dSlot, CPushLong 0, CLCmp, CIfNe lNz
               , CFault 1 "/ by zero", CLabel lNz ]
            ++ [ CLoadLong hiSlot, CPushLong minLong, CLXor
               , CLoadLong dSlot, CPushLong minLong, CLXor, CLCmp
               , CPushInt 0, CIfCmpLt lHi
               , CFault 1 "quotRemWord2#: high word >= divisor"
               , CLabel lHi ]
            ++ [ CLoadLong hiSlot, CPushLong 0, CLCmp, CIfNe lFull
               , CLoadLong loSlot, CLoadLong dSlot
               , CInvokeStatic "java/lang/Long" "divideUnsigned" "(JJ)J"
               , CStoreLong qSlot
               , CLoadLong loSlot, CLoadLong qSlot, CLoadLong dSlot
               , CLMul, CLSub, CStoreLong rSlot
               , CGoTo lDone, CLabel lFull
               , CLoadLong hiSlot, CStoreLong rSlot
               , CPushLong 0, CStoreLong qSlot ]
            ++ steps
            ++ [ CLabel lDone ]
            ++ storeW 0 [CLoadLong qSlot]
            ++ storeW 1 [CLoadLong rSlot]
          , st))
      _ -> refuseGen (name ++ " arity: want 3, saw "
        ++ show (length args) ++ " (" ++ closureCoverage ++ ")")

-- | Note [Signed wide multiply primop]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Family (exact GHC spelling, bare 'MPrimOp' only): @timesInt2#@,
-- the remaining three-result row of the Java @Primops@ spec
-- (@timesInt2#@: @[INT,INT] -> [INT,INT,INT]@, confirmed on the
-- pinned JSTG corpus (@result_reps [int,int,int]@ over two int
-- arguments in @GHC.Internal.Bignum.Integer@).
--
-- Emission mirrors the eager Java @IntFamily@ emitter exactly, in
-- this tier's register discipline: both operands are lowered on
-- the word lane ('lowerWArg') and stored into fresh locals FIRST
-- (never stored back over an input slot), the signed high half is
-- @Math.multiplyHigh@ (signed) and the low half is the truncated
-- @lmul@, both into fresh locals, and the overflow flag is the
-- exact sign-extension test of the Java leg: @1@ iff
-- @high /= low >> 63@ (arithmetic shift), computed branch-free
-- as in @CompareFamily.selectNonzero@ (@nonzero(lcmp)@ via
-- @(c | -c) >>> 63@ on the widened comparison, the production
-- tier's @comparisonBit RelNe@ form). The three results are then
-- stored into the fiber word registers @Fiber.w[0]@ (flag) \/
-- @Fiber.w[1]@ (high) \/ @Fiber.w[2]@ (low) -- GHC's
-- @(# isHighNeeded, high, low #)@ order -- leaving the operand
-- stack empty. No trailing status\/return instruction is emitted
-- on the normal path; exact result-lane admission and the
-- continuation\/reload are the caller's (the integrator wiring
-- at @MOp@, tail and multi).
--
-- Declared result reps must be exactly @[int,int,int]@
-- (void-filtered, mirroring 'statePrimop'); any other list, or an
-- arity other than two, refuses fail-closed. A reference-lane or
-- unbound operand refuses in 'lowerWArg'.
lowerTimesInt2 :: MCtx -> LEnv -> MstgOp -> [MstgArg] -> [MstgRep]
               -> Maybe (GenM [COp])
lowerTimesInt2 ctx env op args reps = case op of
  MPrimOp "timesInt2#" -> Just lowerFam
  _ -> Nothing
  where
    physical = filter (not . isVoidRep) (map repSpelling reps)
    expectedReps = ["int", "int", "int"]
    storeW :: Int -> [COp] -> [COp]
    storeW ix vals =
      [ CLoadRef 1, CGetField "ghcjvm/rts/Fiber" "w" "[J", CPushInt ix ]
        ++ vals ++ [CAStoreW]
    lowerFam = do
      _ <- liftEither (if physical == expectedReps then Right ()
        else Left ("production-rts: timesInt2# declares result reps "
          ++ show reps ++ ", want " ++ show expectedReps
          ++ " (" ++ closureCoverage ++ ")"))
      case args of
        [a1, a2] -> do
          xSlot <- freshSlot SLong
          ySlot <- freshSlot SLong
          hiSlot <- freshSlot SLong
          loSlot <- freshSlot SLong
          xOps <- lowerWArg ctx env a1
          yOps <- lowerWArg ctx env a2
          let operands = xOps ++ [CStoreLong xSlot]
                ++ yOps ++ [CStoreLong ySlot]
              flagOps =
                [ CLoadLong hiSlot, CLoadLong loSlot, CPushInt 63, CLShr
                , CLCmp, CI2L, CDup2, CLNeg, CLOr, CPushInt 63, CLShrL ]
          GenM (\st -> Right
            ( operands
              ++ [ CLoadLong xSlot, CLoadLong ySlot
                 , CInvokeStatic "java/lang/Math" "multiplyHigh" "(JJ)J"
                 , CStoreLong hiSlot
                 , CLoadLong xSlot, CLoadLong ySlot, CLMul
                 , CStoreLong loSlot ]
              ++ storeW 0 flagOps
              ++ storeW 1 [CLoadLong hiSlot]
              ++ storeW 2 [CLoadLong loSlot]
            , st))
        _ -> refuseGen ("timesInt2# arity: want 2, saw "
          ++ show (length args) ++ " (" ++ closureCoverage ++ ")")

-- | Note [Two-result arithmetic primops]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Family (exact GHC spellings, bare 'MPrimOp' only): @quotRemInt#@,
-- @quotRemWord#@, @addIntC#@ and @subIntC#@. These are the
-- two-result rows of the Java @Primops@ specs (@quotRemInt#@\/
-- @addIntC#@\/@subIntC#@: @[INT,INT] -> [INT,INT]@; @quotRemWord#@:
-- @[WORD,WORD] -> [WORD,WORD]@), confirmed on the pinned JSTG
-- corpus (@result_reps [int,int]@ \/ @[word,word]@ over two word
-- arguments in @GHC.Internal.Int@, @GHC.Internal.Word@,
-- @GHC.Internal.Bignum.Integer@ and kin). Narrow quotRem siblings
-- (@quotRemInt8#@ etc.), @plusWord2#@\/@timesWord2#@ and every other
-- spelling stay outside ('Nothing' below) for their own slices.
--
-- Emission mirrors the eager Java families exactly, in the
-- production tier's register discipline: both operands are lowered
-- on the word lane ('lowerWArg') and stored into fresh locals
-- FIRST (the @PureWorkerLowering.multiCase@ materialisation), then
--
-- * @quotRemInt#@: the cold @MIN_VALUE quot -1@ guard of
--   @IntFamily.truncQuotRem@ (the pair is natively undefined there;
--   a bare @ldiv@ would wrap silently), then one signed @ldiv@
--   and @r = x - q*y@ by @lmul@\/@lsub@ (exact for every definable
--   pair, as in the Java leg). A zero divisor raises inside the
--   @ldiv@ itself, before either result store, exactly like the
--   eager leg. The cold guard has no @athrow@ COp to raise the
--   Java @ArithmeticException@ through in this tier, so it faults
--   the fiber through 'CFault' with the Java leg's exact message
--   (@"quotRemInt#: signed quotient overflow"@) at an empty stack
--   -- fail-closed, never the wrapped @(MIN_VALUE, 0)@ pair.
-- * @quotRemWord#@: one @Long.divideUnsigned@ (zero divisor raises
--   there, before any store), then @r = x - q*y@ as above
--   (@WordFamily.quotRemWord#@).
-- * @addIntC#@ \/ @subIntC#@: the truncated @ladd@\/@lsub@ result,
--   then the signed-overflow flag of @IntFamily.signedOverflow@:
--   for add, @(~(x^y) & (x^r)) >>> 63@; for sub,
--   @((x^y) & (x^r)) >>> 63@ -- exactly 0 or 1, the truncated
--   result first and the flag second.
--
-- Both 64-bit results are stored into the fiber word registers
-- @Fiber.w[0]@ \/ @Fiber.w[1]@ (the first result in lane 0, the
-- second in lane 1) and the operand stack is left empty; exact
-- result-lane admission and the continuation\/reload are the
-- caller's (the integrator wiring at @MOp@, tail and multi).
-- Declared result reps must be exactly the physical spec above
-- (void-filtered, mirroring 'statePrimop'); any other list, or an
-- arity other than two, refuses fail-closed. A reference-lane or
-- unbound operand refuses in 'lowerWArg'.
lowerMultiArithmetic :: MCtx -> LEnv -> MstgOp -> [MstgArg] -> [MstgRep]
                     -> Maybe (GenM [COp])
lowerMultiArithmetic ctx env op args reps = case op of
  MPrimOp name
    | name `elem` famNames -> Just (lowerFam name)
  _ -> Nothing
  where
    famNames = ["quotRemInt#", "quotRemWord#", "addIntC#", "subIntC#"]
    physical = filter (not . isVoidRep) (map repSpelling reps)
    expectedReps name
      | name == "quotRemWord#" = ["word", "word"]
      | otherwise = ["int", "int"]
    storeW :: Int -> [COp] -> [COp]
    storeW ix vals =
      [ CLoadRef 1, CGetField "ghcjvm/rts/Fiber" "w" "[J", CPushInt ix ]
        ++ vals ++ [CAStoreW]
    lowerFam name = do
      _ <- liftEither (if physical == expectedReps name then Right ()
        else Left ("production-rts: " ++ name ++ " declares result reps "
          ++ show reps ++ ", want " ++ show (expectedReps name)
          ++ " (" ++ closureCoverage ++ ")"))
      case args of
        [a1, a2] -> do
          xSlot <- freshSlot SLong
          ySlot <- freshSlot SLong
          xOps <- lowerWArg ctx env a1
          yOps <- lowerWArg ctx env a2
          let operands = xOps ++ [CStoreLong xSlot]
                ++ yOps ++ [CStoreLong ySlot]
          case name of
            "quotRemInt#" -> do
              qSlot <- freshSlot SLong
              lOk <- freshLabel "qrmin"
              let guard =
                    [ CLoadLong ySlot, CPushLong (-1), CLCmp, CIfNe lOk
                    , CLoadLong xSlot, CPushLong (-9223372036854775808)
                    , CLCmp, CIfNe lOk
                    , CFault 1 "quotRemInt#: signed quotient overflow"
                    , CLabel lOk ]
              GenM (\st -> Right
                ( operands ++ guard
                  ++ [ CLoadLong xSlot, CLoadLong ySlot, CLDiv
                     , CStoreLong qSlot ]
                  ++ storeW 0 [CLoadLong qSlot]
                  ++ storeW 1 [ CLoadLong xSlot, CLoadLong qSlot
                              , CLoadLong ySlot, CLMul, CLSub ]
                , st))
            "quotRemWord#" -> do
              qSlot <- freshSlot SLong
              GenM (\st -> Right
                ( operands
                  ++ [ CLoadLong xSlot, CLoadLong ySlot
                     , CInvokeStatic "java/lang/Long" "divideUnsigned"
                         "(JJ)J"
                     , CStoreLong qSlot ]
                  ++ storeW 0 [CLoadLong qSlot]
                  ++ storeW 1 [ CLoadLong xSlot, CLoadLong qSlot
                              , CLoadLong ySlot, CLMul, CLSub ]
                , st))
            _ -> do
              -- Only addIntC# \/ subIntC# remain (famNames guard).
              rSlot <- freshSlot SLong
              let isSub = name == "subIntC#"
                  arith = if isSub then CLSub else CLAdd
                  flagFirst =
                    [ CLoadLong xSlot, CLoadLong ySlot, CLXor ]
                  flagRest =
                    [ CLoadLong xSlot, CLoadLong rSlot, CLXor, CLAnd
                    , CPushInt 63, CLShrL ]
                  flag
                    | isSub = flagFirst ++ flagRest
                    | otherwise = flagFirst
                        ++ [CPushLong (-1), CLXor] ++ flagRest
              GenM (\st -> Right
                ( operands
                  ++ [CLoadLong xSlot, CLoadLong ySlot, arith
                    , CStoreLong rSlot]
                  ++ storeW 0 [CLoadLong rSlot]
                  ++ storeW 1 flag
                , st))
        _ -> refuseGen (name ++ " arity: want 2, saw "
          ++ show (length args) ++ " (" ++ closureCoverage ++ ")")

-- | Multi-result unboxed-tuple case: one data alternative whose
-- logical binder reps (see 'planBinderReps') erase void fields
-- (@State#@\/@(# #)@, zero-width) to an ordered physical lane list.
-- 'fieldIndices' numbers word and reference lanes independently,
-- matching @Fiber.w@\/@Fiber.r@; 'Fiber.takeR' clears the reference
-- slot it reads, so each reference lane is grabbed exactly once.
-- Zero lanes (@(##)@), one lane (@MkSolo#@) and many lanes
-- (@(#,#)@, …) lower through the same paths; the incoming shape
-- is 'resultShape' of the physical reps (one word 'ResW', one
-- reference 'ResR', zero\\/many 'ResTuple' lanes), exactly the
-- callee shape 'lowerCallTail' demands -- never a primop guess.
--
-- Admission is exact and fail-closed: precisely one data
-- alternative (a second data arm is an unboxed sum; literal or
-- default arms are alternate ambiguities), logical arity equal
-- to the binder count, and a scrutinee whose evidence names the
-- same physical reps:
--
-- * @MCon@\/@MUnboxedReturn@ exact-constructor scrutinees: the
--   constructor must equal the alternative's, carry no heap row
--   ('findCtor' -- tuples have none), and agree with the module
--   tuple table ('mcTuples', the producer @rep_arity@: logical
--   binder count or physical lane count, never anything else).
--   Actual arguments come in either producer spelling -- logical
--   (void positions supplied, each an erased state token, see
--   'argIsStateToken') or physical (void fields erased from the
--   actuals) -- and bind the physical binders in lane order.
-- * @MApp@: continuation passing. The callee's declared result
--   reps (top-level, cross-module or import row) must spell the
--   physical reps exactly. 'nonTailPrelude' installs the
--   continuation at the tuple shape over the explicit-stack
--   saves; on resume the lanes are grabbed from the fiber
--   registers into fresh locals in the restored environment
--   before the arm runs.
-- * @MVar@: at most one physical lane (a variable carries one
--   register), lowered through its lane's argument path.
-- * @MOp@: a supported operation with exactly the declared physical
--   result reps. State tokens have no physical lane.
-- * Nested @MCase@\/@MLet@\/@MLetNoEscape@\/@MTick@ scrutinees:
--   re-entered through the same typed continuation as @MApp@
--   ('nonTailPrelude' at this case's physical 'shape', lanes grabbed
--   from the fiber registers on resume) and lowered at exactly that
--   shape with 'lowerTail'. No operand-stack shortcut carries the
--   result across the suspension. A nested result whose lanes do
--   not spell this shape refuses inside that lowering (variable or
--   literal lane mismatch, tuple arity, call result shape), never
--   coercing through the wrong register lane.
--
-- The case binder names the whole tuple and binds to 'LVoid', so
-- any use of it refuses like the erased state token; void binders
-- likewise bind to 'LVoid'. Anything else refuses fail-closed.
lowerMultiSingleTail :: MCtx -> LEnv -> MstgExpr -> MstgBinder -> Integer
                     -> [MstgAlt] -> ResShape -> GenM [COp]
lowerMultiSingleTail ctx env scrut caseBinder arity alts res = do
  (con, binders, body) <- liftEither (onlyDataAlt alts)
  _ <- liftEither (if arity == toInteger (length binders)
    then Right ()
    else Left ("production-rts: multi arity " ++ show arity
      ++ " disagrees with " ++ show (length binders) ++ " binders"))
  logical <- liftEither (planBinderReps binders)
  physPairs <- liftEither (mapM physOne
    [(b, r) | (b, r) <- zip binders logical, not (isVoidRep r)])
  shape <- liftEither (resultShape [r | (_, r, _) <- physPairs])
  let physReps = [r | (_, r, _) <- physPairs]
      lanes = resultLanes shape
      voidBounds = [(binderIdent b, LVoid, r)
                   | (b, r) <- zip binders logical, isVoidRep r]
      armEnvFrom physBounds envA = extendEnvBinders [(caseBinder, LVoid)]
        (extendEnvReps (voidBounds ++ physBounds) envA)
      bindOne ((b, r, WL), a) = do
        slot <- freshSlot SLong
        vals <- lowerWArg ctx env a
        pure ((binderIdent b, LWParam slot, r), vals ++ [CStoreLong slot])
      bindOne ((b, r, RL), a) = do
        slot <- freshSlot SRef
        vals <- lowerRArg ctx env a
        pure ((binderIdent b, LRJava slot, r), vals ++ [CStoreRef slot])
      bindInline physArgs = do
        pairs <- mapM bindOne (zip physPairs physArgs)
        bodyOps <- lowerTail ctx (armEnvFrom [p | (p, _) <- pairs] env) body res
        pure (concatMap snd pairs ++ bodyOps)
      checkTupleTable scont = case Map.lookup scont (mcTuples ctx) of
        Nothing -> Right ()
        Just repArity
          | repArity == toInteger (length binders)
            || repArity == toInteger (length physPairs) -> Right ()
          | otherwise -> Left ("production-rts: tuple rep arity "
              ++ show repArity ++ " for " ++ miName scont
              ++ " disagrees with logical arity " ++ show (length binders)
              ++ " / physical lanes " ++ show (length physPairs))
      physicalArgs args
        | length args == length binders =
            if all (argIsStateToken env)
                [a | (a, r) <- zip args logical, isVoidRep r]
              then Right [a | (a, r) <- zip args logical, not (isVoidRep r)]
              else Left "production-rts: non-state-token argument in void multi field"
        | length args == length physPairs = Right args
        | otherwise = Left ("production-rts: multi scrutinee arity mismatch (logical "
            ++ show (length binders) ++ " fields, physical "
            ++ show (length physPairs) ++ " lanes, actual "
            ++ show (length args) ++ ")")
      checkConField scont args
        | scont /= con = Left ("production-rts: multi scrutinee constructor "
            ++ miName scont ++ " disagrees with alternative " ++ miName con)
        | otherwise = case findCtor ctx scont of
            Right _ -> Left ("production-rts: boxed constructor "
              ++ miName scont ++ " in multi case")
            Left _ -> checkTupleTable scont >> physicalArgs args
      inlineTuple scont args = do
        physArgs <- liftEither (checkConField scont args)
        bindInline physArgs
      inlineVar v = case physPairs of
        [] -> do
          _ <- liftEither (if argIsStateToken env (MVarArg v) then Right ()
            else Left "production-rts: non-state-token variable in void multi scrutinee")
          lowerTail ctx (armEnvFrom [] env) body res
        [(_, _, _)] -> bindInline [MVarArg v]
        _ -> refuseGen "multi var scrutinee with multiple physical lanes staged (production-rts: unsupported multi scrutinee)"
      checkDeclResReps declStrings what = do
        valid <- mapM repValid (filter (not . isVoidRep) declStrings)
        if valid == physReps then Right ()
          else Left ("production-rts: " ++ what ++ " result reps "
            ++ show declStrings ++ " do not disambiguate multi physical reps "
            ++ show physReps)
      calleeResReps callee =
        let key = locKey callee in
        case (Map.lookup key (mcTops ctx), Map.lookup key (mcOthers ctx)) of
          (Just cb, _) -> cbResReps cb
          (_, Just (_, cb)) -> cbResReps cb
          _ -> case matchImportIdx ctx callee of
            Just (_, row) -> irResReps row
            Nothing -> Nothing
      -- A lexical callback has no global signature. The validated
      -- continuation supplies its required register layout. A known
      -- function still needs an exact declared result on saturation.
      checkCalleeResReps callee args =
        let key = locKey callee
            localShape declared
              | declared == shape = Right ()
              | otherwise = Left "production-rts: local multi callee result shape mismatch"
            oversat = case Map.lookup key (mcTops ctx) of
              Just cb -> length args > cbArity cb
              Nothing -> case matchImportIdx ctx callee of
                Just (_, row) -> length args > irArity row
                Nothing -> False
        in case lookup key (leLocs env) of
          Just (LRParam _) | Just r <- lookup key (leFormalReps env), r /= "lifted" ->
            Left "production-rts: non-lifted multi callee"
          Just (LRParam _) -> Right ()
          Just (LRJava _) -> Right ()
          Just (LFun (CalLabel _ _ _ _ declared)) -> localShape declared
          Just (LFun (CalImport _ _ _ _ _ declared)) -> localShape declared
          Just _ -> Left "production-rts: non-reference multi callee"
          -- See Note [CAF application in a multi-value case].
          Nothing | not (null args), Just slot <- lookupStaticSlot ctx callee
                  , ssKind slot == SlotCaf -> Right ()
          Nothing -> knownResult callee oversat
      -- Note [CAF application in a multi-value case]
      -- An imported CAF has a statics slot and no function import row.
      -- Its own result is a lifted closure. When given arguments (even
      -- a single void token, as for exitFailure), Apply enters the cell
      -- and calls that closure. The continuation describes the result
      -- of the call just as for a lexical callback. A bare entry still
      -- needs the cell's own result layout. lowerAppTail checks the
      -- arguments and refuses known constructor targets.
      knownResult callee oversat = case calleeResReps callee of
        Just ["lifted"] | oversat -> Right ()
        Just decl -> checkDeclResReps decl "callee"
        Nothing -> Left ("production-rts: unknown multi callee result reps for "
          ++ miName callee ++ " (missing disambiguation)")
      takeRAt ix slot =
        [ CLoadRef 1, CPushInt ix
        , CInvokeVirtual "ghcjvm/rts/Fiber" "takeR" "(I)Ljava/lang/Object;"
        , CStoreRef slot ]
      grabOne ((b, r, _), (WL, ix)) = do
        slot <- freshSlot SLong
        pure ((binderIdent b, LWParam slot, r),
          [ CLoadRef 1, CGetField "ghcjvm/rts/Fiber" "w" "[J"
          , CPushInt ix, CALoadW, CStoreLong slot ])
      grabOne ((b, r, _), (RL, ix)) = do
        slot <- freshSlot SRef
        pure ((binderIdent b, LRJava slot, r), takeRAt ix slot)
      appTuple callee args = do
        _ <- liftEither (checkCalleeResReps callee args)
        (prelude, _label) <- nonTailPrelude ctx shape "mcase" env $ \envA -> do
          pairs <- mapM grabOne (zip physPairs (fieldIndices lanes))
          bodyOps <- lowerTail ctx (armEnvFrom [p | (p, _) <- pairs] envA) body res
          pure (concatMap snd pairs ++ bodyOps)
        transfer <- lowerAppTail ctx env callee args shape
        pure (prelude ++ transfer)
      nestedTuple scrutE = do
        (prelude, _label) <- nonTailPrelude ctx shape "mcaseN" env $ \envA -> do
          pairs <- mapM grabOne (zip physPairs (fieldIndices lanes))
          bodyOps <- lowerTail ctx (armEnvFrom [p | (p, _) <- pairs] envA) body res
          pure (concatMap snd pairs ++ bodyOps)
        transfer <- lowerTail ctx env scrutE shape
        pure (prelude ++ transfer)
      -- A state-only result has no carrier. A single reference is
      -- kept in a typed JVM local, exactly like the word path below.
      opState decl action = do
        _ <- liftEither (checkDeclResReps (map repSpelling decl) "primop")
        vals <- action
        (binds, stores) <- case physPairs of
          [] -> pure ([], [])
          [(b, r, RL)] -> do
            slot <- freshSlot SRef
            pure ([(binderIdent b, LRJava slot, r)], [CStoreRef slot])
          [(b, r, WL)] -> do
            slot <- freshSlot SLong
            pure ([(binderIdent b, LWParam slot, r)], [CStoreLong slot])
          _ -> refuseGen "state primop result width"
        bodyOps <- lowerTail ctx (armEnvFrom binds env) body res
        pure (vals ++ stores ++ bodyOps)
      opSingle op args decl = do
        _ <- liftEither (checkDeclResReps (map repSpelling decl) "primop")
        slot <- freshSlot SLong
        vals <- lowerClosurePrimop ctx env op args
        let physBounds = [(binderIdent b, LWParam slot, r) | (b, r, _) <- physPairs]
        bodyOps <- lowerTail ctx (armEnvFrom physBounds env) body res
        pure (vals ++ [CStoreLong slot] ++ bodyOps)
  case scrut of
    MCon scont args -> inlineTuple scont args
    MUnboxedReturn scont args -> inlineTuple scont args
    MVar v -> inlineVar v
    MApp callee args -> appTuple callee args
    MCase {} -> nestedTuple scrut
    MLet {} -> nestedTuple scrut
    MLetNoEscape {} -> nestedTuple scrut
    MTick {} -> nestedTuple scrut
    MOp op args decl _
      | Just _ <- primTransfer ctx env op args decl -> do
          _ <- liftEither (checkDeclResReps (map repSpelling decl) "primop")
          nestedTuple scrut
      | Just terminal <- lowerPanicCall ctx env op args decl ->
          if null physPairs then terminal else refuseGen "panic call result lanes"
      | Just action <- statePrimop ctx env op args decl -> opState decl action
      | lanes == [WL] -> opSingle op args decl
      | otherwise -> refuseGen ("multi primop scrutinee staged " ++ show op ++ " " ++ show (map repSpelling decl)
          ++ " (production-rts: unsupported multi scrutinee)")
    _ -> refuseGen "multi scrutinee shape staged (production-rts: unsupported multi scrutinee)"
  where
    physOne (b, r) = case repLane r of
      Right l -> Right (b, r, l)
      Left why -> Left why
    onlyDataAlt as = case as of
      [MstgAlt (MDataAlt c) bs bd] -> Right (c, bs, bd)
      _ | any isLitAlt as ->
            Left "production-rts: literal alternative in multi case"
        | any isDefAlt as ->
            Left "production-rts: default alternative in multi case"
        | length [() | MstgAlt (MDataAlt _) _ _ <- as] > 1 ->
            Left "production-rts: unboxed-sum multi case"
        | otherwise ->
            Left "production-rts: multi case without a single data alternative"
    isLitAlt (MstgAlt (MLitAlt _) _ _) = True
    isLitAlt _ = False
    isDefAlt (MstgAlt MDefaultAlt _ _) = True
    isDefAlt _ = False

-- | Word case: the scrutinee evaluates exactly once into a fresh
-- word local; every literal arm compares that local against its
-- literal. The case binder, and any literal-arm binders (equal to
-- the scrutinee on a matched arm), alias the same local in every
-- arm, in the default arm, and in the register-return continuation
-- (@f.w[0]@ spilled once at continuation entry). Arms never jump to
-- a shared join: each tail arm ends in its own transfer, so no
-- dead goto targets a label at @code_length@ and every branch
-- target is reached with an empty operand stack. Literal arms and
-- literal scrutinees take the exact Java bounds and canonical
-- spelling of Note [Word Literal Bit Patterns (heaplit)] via
-- 'wordLitValue' (the Java compiler's @litWord@ parse with
-- @Admission.decimalLiteral@ bounds): out-of-range spellings --
-- including narrow spellings outside their narrow range -- refuse
-- instead of truncating or sign-extending into a different value.
lowerWordCase :: MCtx -> LEnv -> MstgExpr -> MstgBinder
             -> [(MstgLit, [MstgBinder], MstgExpr)] -> Maybe MstgExpr
             -> ResShape -> GenM [COp]
lowerWordCase ctx env scrut binder litAlts defBody res = do
  vals <- litVals
  case scrut of
    MApp {} -> viaReturn vals
    MCase {} -> viaReturn vals
    MLet {} -> viaReturn vals
    MLetNoEscape {} -> viaReturn vals
    MTick {} -> viaReturn vals
    MOp op _ _ _ | Just _ <- tagPrimopName op -> viaReturn vals
    MOp op args reps _ | Just _ <- primTransfer ctx env op args reps -> viaReturn vals
    MVar v -> dispatchInline vals (lowerWArg ctx env (MVarArg v))
    MLit lit@(NumberLit _ _) -> dispatchInline vals (scrutLitOps lit)
    MLit lit@(CharLit _) -> dispatchInline vals (scrutLitOps lit)
    MOp op args reps _ -> dispatchInline vals (wordPrimop ctx env op args reps)
    _ -> refuseGen "word scrutinee shape"
  where
    -- A join point inside the scrutinee must resume this case, not
    -- the enclosing function's return continuation. As for nested
    -- cases and dataToTag#, the computation may evaluate a thunk, resume,
    -- or raise. Its result travels through the same return point
    -- as an application, never on the JVM operand stack.
    viaReturn vals = do
      (prelude, _rLabel) <- nonTailPrelude ctx ResW "wcase" env $ \envA -> do
        slot <- freshSlot SLong
        let envB = extendEnvBinders [(binder, LWParam slot)] envA
            loadW = [ CLoadRef 1, CGetField "ghcjvm/rts/Fiber" "w" "[J"
                    , CPushInt 0, CALoadW, CStoreLong slot ]
        ops <- dispatchWord slot envB vals
        GenM (\st -> Right (loadW ++ ops, st))
      transfer <- lowerTail ctx env scrut ResW
      GenM (\st -> Right (prelude ++ transfer, st))
    scrutLitOps lit = do
      n <- liftEither (litWord64 lit)
      GenM (\st -> Right ([CPushLong n], st))
    dispatchInline vals scrutGen = do
      wops <- scrutGen
      slot <- freshSlot SLong
      let envB = extendEnvBinders [(binder, LWParam slot)] env
      ops <- dispatchWord slot envB vals
      GenM (\st -> Right (wops ++ [CStoreLong slot] ++ ops, st))
    dispatchWord slot envB valsA = do
      arms <- mapM (wordArm slot envB) (zip valsA litAlts)
      defOps <- case defBody of
        Just body -> lowerTail ctx envB body res
        Nothing -> GenM (\st -> Right
          ([CFault 1 "no case alternative matched"], st))
      GenM (\st -> Right (concat arms ++ defOps, st))
    wordArm slot envB (n, (_lit, binders, body)) = do
      lNext <- freshLabel "wcn"
      let envArm = extendEnvBinders [(b, LWParam slot) | b <- binders] envB
      armOps <- lowerTail ctx envArm body res
      GenM (\st -> Right ([CLoadLong slot, CPushLong n, CLCmp, CIfNe lNext]
        ++ armOps ++ [CLabel lNext], st))
    litVals = mapM (liftEither . litWord64) [lit | (lit, _, _) <- litAlts]
    -- Exact Java bounds and canonical spelling (see Note [Word
    -- Literal Bit Patterns (heaplit)]): narrow spellings refuse
    -- out-of-narrow-range magnitudes instead of masking/sign-extending
    -- them into a different value, and non-canonical spellings refuse.
    litWord64 (NumberLit typ raw) = case wordLitValue typ raw of
      Right n -> Right n
      Left _ -> Left ("production-rts: bad case literal " ++ raw)
    litWord64 (CharLit raw) = charLitWord raw
    litWord64 lit = Left ("production-rts: non-numeric case literal "
      ++ take 60 (show lit))

-- | Lexical key: the exact identity (unit, module, namespace, name,
-- parent, ordinal), matching 'locKey' component for component.
type LocKey = (Maybe String, Maybe String, String, String
  , Maybe String, Maybe Integer)

-- | Live values saved across a transfer: references and word params
-- ride the explicit stacks (registers are clobbered by lane install);
-- recomputable words and function descriptors are rebuilt, not saved.
data Saves = Saves
  { saveRefs :: [(LocKey, Int)]
  , saveWords :: [(LocKey, Int)]
  } deriving (Eq, Show)

-- | Plan saves: every visible live reference and word param. Only the
-- first (shadowing) binding per key is visible to later lookups, so
-- shadowed entries left below a restore must not be saved again: on a
-- nested continuation they would push stale slots from the wrong
-- block and pop into the entries lookup actually finds. Word fields
-- and recomputable word expressions are not saved directly; their
-- bases/references are re-pointed at the restored bindings by
-- 'emitPopRestores'.
planSaves :: LEnv -> Saves
planSaves env = Saves
  { saveRefs =
      [(k, s) | (k, LRParam s) <- visible]
      ++ [(k, s) | (k, LRJava s) <- visible]
  , saveWords = [(k, s) | (k, LWParam s) <- visible]
  }
  where
    visible = nubOnKey fst (leLocs env)

-- | Push saves: references then words. Fails closed if a planned save
-- is missing (impossible by construction).
emitPushSaves :: MCtx -> LEnv -> Saves -> GenM [COp]
emitPushSaves _ctx env saves = do
  refOps <- mapM pushRef (saveRefs saves)
  wordOps <- mapM pushWord (saveWords saves)
  GenM (\st -> Right (concat refOps ++ concat wordOps, st))
  where
    pushRef (k, s0) = case lookup k (leLocs env) of
      Just (LRParam s) | s == s0 -> GenM (\st -> Right ([CLoadRef 1, CLoadRef s, CInvokeVirtual "ghcjvm/rts/Fiber" "pushR" "(Ljava/lang/Object;)V"], st))
      Just (LRJava s) | s == s0 -> GenM (\st -> Right ([CLoadRef 1, CLoadRef s, CInvokeVirtual "ghcjvm/rts/Fiber" "pushR" "(Ljava/lang/Object;)V"], st))
      _ -> refuseGen "save of missing reference"
    pushWord (k, s0) = case lookup k (leLocs env) of
      Just (LWParam s) | s == s0 -> GenM (\st -> Right ([CLoadRef 1, CLoadLong s, CInvokeVirtual "ghcjvm/rts/Fiber" "pushW" "(J)V"], st))
      _ -> refuseGen "save of missing word"

-- | Pop saves in a return block into fresh locals, extending the
-- environment. Pops reverse pushes per stack (words first: they were
-- pushed last). The return block restores reference and word depth to
-- the forcer's pre-push level by construction.
emitPopRestores :: Saves -> LEnv -> GenM ([COp], LEnv)
emitPopRestores saves env = do
  wordPairs <- mapM freshWord (reverse (saveWords saves))
  refPairs <- mapM freshRef (reverse (saveRefs saves))
  -- Dispatcher leaves the RETURN_POINT marker on the stack. Consume
  -- it before restoring payload slots, including on empty frames.
  let marker = [CLoadRef 1, CInvokeVirtual "ghcjvm/rts/Fiber" "popR" "()Ljava/lang/Object;", CPop]
      pops = marker ++ concatMap (\(_, _, ops) -> ops) wordPairs
        ++ concatMap (\(_, _, ops) -> ops) refPairs
      restored = [(k, loc) | (k, loc, _) <- wordPairs ++ refPairs]
      -- Old reference slot -> restored slot, paired by key through the
      -- reversed allocation order that produced 'refPairs'.
      slotMap = [(old, new)
                | ((_, old), (_, LRJava new, _)) <-
                    zip (reverse (saveRefs saves)) refPairs]
  retainedAll <- mapM (rewriteVisible slotMap) (nubOnKey fst (leLocs env))
  let restoredKeys = Set.fromList (map fst restored)
      retained = [(k, loc) | (k, loc) <- retainedAll
                 , not (Set.member k restoredKeys)]
  GenM (\st -> Right ((pops, env { leLocs = restored ++ retained }), st))
  where
    -- A retained word field reads its constructor through a slot of
    -- the suspending block; re-point it at the restored constructor
    -- slot, and fail closed when that base was not saved (e.g. its
    -- binder key is shadowed by a non-reference binding). Recomputable
    -- word expressions need no rewrite: their identifiers resolve
    -- through this restored environment. Shadowed entries are pruned
    -- so a nested continuation cannot save them again.
    rewriteVisible slotMap (k, LWField con idx) = case lookup con slotMap of
      Just con' -> GenM (\st -> Right ((k, LWField con' idx), st))
      Nothing -> refuseGen "word field base not saved across continuation"
    rewriteVisible _ pair = GenM (\st -> Right (pair, st))
    freshWord (k, _) = do
      s <- freshSlot SLong
      GenM (\st -> Right ((k, LWParam s, [CLoadRef 1, CInvokeVirtual "ghcjvm/rts/Fiber" "popW" "()J", CStoreLong s]), st))
    freshRef (k, _) = do
      s <- freshSlot SRef
      GenM (\st -> Right ((k, LRJava s, [CLoadRef 1, CInvokeVirtual "ghcjvm/rts/Fiber" "popR" "()Ljava/lang/Object;", CStoreRef s]), st))

-- | Reserve stack space (@reserve@), failing loudly on exhaustion.
emitReserve :: Int -> Int -> GenM [COp]
emitReserve nw nr = do
  lOk <- freshLabel "rsv"
  GenM (\st -> Right
    ( [ CLoadRef 1, CPushInt nw, CPushInt nr
      , CInvokeVirtual "ghcjvm/rts/Fiber" "reserve" "(II)Z"
      , CIfNe lOk, CLoadRef 1
      , CInvokeVirtual "ghcjvm/rts/Fiber" "reserveFailed" "()I"
      , CIReturn, CLabel lOk ]
    , st))

-- | Push a return continuation info: the @pushContinuation@ call
-- itself (reserve and save pushes are emitted around it by the
-- caller: reserve, saves, continuation).
emitPushCont :: MCtx -> Int -> GenM [COp]
emitPushCont ctx label = GenM (\st -> Right
  ( [ CLoadRef 1, CLoadRef 0
    , CGetField (mcOwner ctx) "infos" "[Lghcjvm/rts/Info;"
    , CPushInt label, CALoadR
    , CInvokeVirtual "ghcjvm/rts/Fiber" "pushContinuation"
        "(Lghcjvm/rts/Info;)V" ]
  , st))

-- | Fill a return-continuation label with a body. The generator
-- receives the forcer environment (stale save slots shadowed by
-- 'emitPopRestores').
fillRet :: MCtx -> Int -> String -> LEnv -> (LEnv -> GenM [COp]) -> GenM ()
fillRet ctx label name env gen = do
  let fullName = mcMod ctx ++ "." ++ name
  (ops, kinds) <- withBodyGen 2 (gen env)
  recordBlock (GenBlock label 0 0 fullName ResR 2 ops kinds Nothing Nothing)

-- | Standard non-tail prelude: allocate the continuation, reserve,
-- push saves and the continuation. Returns the prelude ops; the
-- caller fills the label afterwards.
nonTailPrelude :: MCtx -> ResShape -> String -> LEnv -> (LEnv -> GenM [COp]) -> GenM ([COp], Int)
nonTailPrelude ctx incoming = continuationPrelude ctx (Receive incoming)

-- Note [Demand a value before popping the case frame]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A thunk body can return another thunk, for example when selecting a
-- lazy field from the locale encoding. The update frame publishes that
-- indirection. A strict case (also dataToTag#) still needs WHNF. Keep
-- the frame and its saved environment intact while the dispatcher enters
-- each new thunk. Only consume them once, when the value arrives. A plain
-- return, in particular an IO tuple with a lifted field, stays lazy.
data ReturnDemand = Receive ResShape | DemandWHNF

continuationPrelude :: MCtx -> ReturnDemand -> String -> LEnv -> (LEnv -> GenM [COp])
                    -> GenM ([COp], Int)
continuationPrelude ctx demand name env gen = do
  let incoming = case demand of
        Receive shape -> shape
        DemandWHNF -> ResR
      saves = planSaves env
      nw = length (saveWords saves)
      nr = length (saveRefs saves)
      -- Note [Live return registers]
      -- Dispatcher validates returned registers against the continuation
      -- Info before entering the zero-parameter worker. Its body consumes
      -- those registers explicitly after restoring its saved environment.
      incomingW = length (filter (== WL) (resultLanes incoming))
      incomingR = length (filter (== RL) (resultLanes incoming))
  label <- allocInfo 2 incomingW incomingR 0 (mcMod ctx ++ "." ++ name) nw nr
  resOps <- emitReserve nw (1 + nr)
  pushOps <- emitPushSaves ctx env saves
  contOps <- emitPushCont ctx label
  fillRet ctx label name env $ \envA -> do
    -- See Note [Demand a value before popping the case frame].
    demandOps <- case demand of
      Receive _ -> pure []
      DemandWHNF -> do
        ready <- freshLabel "whnf"
        pure [ CLoadRef 1, CGetField "ghcjvm/rts/Fiber" "r" "[Ljava/lang/Object;"
             , CPushInt 0, CALoadR, CInstanceOf "ghcjvm/rts/Thunk", CIfEq ready
             , CPushInt 1, CIReturn  -- Abi.ENTER, target already in r[0]
             , CLabel ready ]
    (popOps, envA1) <- emitPopRestores saves envA
    restOps <- gen envA1
    GenM (\st -> Right (demandOps ++ popOps ++ restOps, st))
  GenM (\st -> Right ((resOps ++ pushOps ++ contOps, label), st))

-- ---------------------------------------------------------------------------
-- Closure-tier expression lowering
-- ---------------------------------------------------------------------------

-- | Deliver the word on the stack: @f.w[0] = w@, then @RETURN@.
deliverW :: [COp] -> [COp]
deliverW compute =
  [ CLoadRef 1, CGetField "ghcjvm/rts/Fiber" "w" "[J"
  , CPushInt 0 ] ++ compute ++ [CAStoreW, CPushInt 2, CIReturn]

-- | Deliver the reference on the stack: @f.r[0] = v@, then @RETURN@.
deliverR :: [COp] -> [COp]
deliverR compute =
  [ CLoadRef 1, CGetField "ghcjvm/rts/Fiber" "r" "[Ljava/lang/Object;"
  , CPushInt 0 ] ++ compute ++ [CAStoreR, CPushInt 2, CIReturn]

fieldIndices :: [CLane] -> [(CLane, Int)]
fieldIndices = go 0 0
  where
    go _ _ [] = []
    go nw nr (WL : rest) = (WL, nw) : go (nw + 1) nr rest
    go nw nr (RL : rest) = (RL, nr) : go nw (nr + 1) rest

-- Note [Unboxed returns in the Fiber]
-- GHC unarises tuple values into separate arguments. No heap object
-- is allocated. The word and reference registers are numbered
-- independently, retaining source order within each lane. A zero-field
-- tuple performs the RETURN transfer with no register stores.
lowerTupleReturn :: MCtx -> LEnv -> MstgIdent -> [MstgArg] -> ResShape -> GenM [COp]
lowerTupleReturn ctx env con args res = do
  let supplied = filter (not . argIsStateToken env) args
      lanes = resultLanes res
  _ <- liftEither (if Map.lookup con (mcTuples ctx) == Just (toInteger (length args))
                      && length lanes == length supplied
                   then Right ()
                   else Left "production-rts: unboxed tuple result arity mismatch")
  stores <- mapM store (zip (fieldIndices lanes) supplied)
  pure (concat stores ++ [CPushInt 2, CIReturn])
  where
    store ((WL, ix), a) = do
      ops <- lowerWArg ctx env a
      pure ([CLoadRef 1, CGetField "ghcjvm/rts/Fiber" "w" "[J", CPushInt ix]
            ++ ops ++ [CAStoreW])
    store ((RL, ix), a) = do
      ops <- lowerRArg ctx env a
      pure ([CLoadRef 1, CGetField "ghcjvm/rts/Fiber" "r" "[Ljava/lang/Object;", CPushInt ix]
            ++ ops ++ [CAStoreR])

-- | Tail-position lowering: every path ends in a transfer, a value
-- delivery (@RETURN@), or a fault. Non-tail strict evaluation exists
-- only for case scrutinees (force machines below); everything else is
-- straight-line or tail.
lowerTail :: MCtx -> LEnv -> MstgExpr -> ResShape -> GenM [COp]
lowerTail ctx env expr res = case expr of
  MLit lit -> lowerLitTail ctx env lit res
  MVar ident -> lowerVarTail ctx env ident res
  MUnboxedReturn con args -> lowerTupleReturn ctx env con args res
  MCon con args
    | Map.member con (mcTuples ctx) -> lowerTupleReturn ctx env con args res
    | res == ResR -> deliverR <$> lowerConValue ctx env con args
    | otherwise -> refuseGen "constructor in word position"
  MOp op args reps tycon
    | Just action <- primTransfer ctx env op args reps -> do
        ops <- action
        if stmTransferShapeOk op (filter (not . isVoidRep) (map repSpelling reps)) res
          then pure ops else refuseGen "transfer result reps do not match the return shape"
    | Just name <- tagPrimopName op -> lowerTagPrimop ctx env name args reps tycon res
    | Just action <- statePrimop ctx env op args reps -> do
        vals <- checkStateResult res reps action
        case res of
          -- The producer may branch. Labels require an empty operand
          -- stack, so load the destination array only after the join.
          ResW -> do
            slot <- freshSlot SLong
            pure (vals ++ [CStoreLong slot] ++ deliverW [CLoadLong slot])
          ResR -> do
            slot <- freshSlot SRef
            pure (vals ++ [CStoreRef slot] ++ deliverR [CLoadRef slot])
          ResTuple [] -> pure (vals ++ [CPushInt 2, CIReturn])
          _ -> refuseGen "unsupported state primop return"
    | res == ResW -> deliverW <$> lowerClosurePrimop ctx env op args
    | otherwise -> refuseGen ("primop in reference position " ++ show op ++ " " ++ show (map repSpelling reps))
  MApp callee args -> lowerAppTail ctx env callee args res
  MCase scrut binder ty alts -> lowerCaseTail ctx env scrut binder ty alts res
  MLet isRec binds body -> lowerLetTail ctx env isRec binds body res
  MLetNoEscape rec binds body -> lowerLetTail ctx env rec binds body res
  MTick _ inner -> lowerTail ctx env inner res
  MChargeBytes _ inner -> lowerTail ctx env inner res
  _ -> refuseGen "expression shape"

-- | Single-lane thread queries, mirroring Java @ThreadFamily@ \/
-- @CcsFamily@ \/ @ThreadObserveFamily@ emitters and RTS
-- @ThreadLabelOps@ \/ @Addr@ \/ @ThreadObserveOps@ exactly. No
-- scheduler mutation, parking, mask change or user-code entry:
--
-- * @myThreadId#@: @CLoadRef 1@ + @ThreadId.forFiber@ (see
--   'lowerMaskQuery' for the holder-memo contract), one reference.
-- * @isCurrentThreadBound#@: @CLoadRef 1@ +
--   @ThreadLabelOps.isCurrentThreadBound(Fiber)long@ (1 iff
--   @Fiber.osBound@), one long.
-- * @listThreads#@: @CLoadRef 1@ +
--   @ThreadObserveOps.listThreads(Fiber)HsArray@, one reference.
-- * @labelThread#@: thread and @ByteArray@ reference arguments
--   ('lowerRArg'), each @checkcast@, then
--   @ThreadLabelOps.setLabel(ThreadId,ByteArray)void@; empty stack.
-- * @getCurrentCCS#@ \/ @getCCSOf#@: the dummy\/object argument is
--   validated on the reference lane but never loaded or forced
--   (the Java nonforcing note); the result is
--   @Addr.nullAddr()Addr@ (nonprofiling profile), one reference.
--
-- 'Nothing' means the name is outside the family; malformed
-- in-family shapes (result reps, arity, state token, reference
-- lane) refuse fail-closed. On success a reference result leaves
-- one reference, an @int@ result one long, and @labelThread#@ an
-- empty stack.
lowerThreadQueries :: MCtx -> LEnv -> String -> [MstgArg] -> [String]
                   -> Maybe (GenM [COp])
lowerThreadQueries ctx env name args resReps
  | name == "myThreadId#" = Just $ do
      _ <- checkRes ["unlifted"]
      case args of
        [stArg] -> do
          _ <- checkState stArg
          pure [CLoadRef 1
            , CInvokeStatic "ghcjvm/rts/ThreadId" "forFiber"
                "(Lghcjvm/rts/Fiber;)Lghcjvm/rts/ThreadId;"]
        _ -> refuseArity
  | name == "isCurrentThreadBound#" = Just $ do
      _ <- checkRes ["int"]
      case args of
        [stArg] -> do
          _ <- checkState stArg
          pure [CLoadRef 1
            , CInvokeStatic "ghcjvm/rts/ThreadLabelOps"
                "isCurrentThreadBound" "(Lghcjvm/rts/Fiber;)J"]
        _ -> refuseArity
  | name == "listThreads#" = Just $ do
      _ <- checkRes ["unlifted"]
      case args of
        [stArg] -> do
          _ <- checkState stArg
          pure [CLoadRef 1
            , CInvokeStatic "ghcjvm/rts/ThreadObserveOps" "listThreads"
                "(Lghcjvm/rts/Fiber;)Lghcjvm/rts/HsArray;"]
        _ -> refuseArity
  | name == "labelThread#" = Just $ do
      _ <- checkRes []
      case args of
        [tidArg, bytesArg, stArg] -> do
          _ <- checkState stArg
          tidOps <- lowerRArg ctx env tidArg
          bytesOps <- lowerRArg ctx env bytesArg
          pure (tidOps ++ [CCheckCast "ghcjvm/rts/ThreadId"]
            ++ bytesOps ++ [CCheckCast "ghcjvm/rts/ByteArray"
            , CInvokeStatic "ghcjvm/rts/ThreadLabelOps" "setLabel"
                "(Lghcjvm/rts/ThreadId;Lghcjvm/rts/ByteArray;)V"])
        _ -> refuseArity
  | name `elem` ["getCurrentCCS#", "getCCSOf#"] = Just $ do
      _ <- checkRes ["addr"]
      case args of
        [dummyArg@(MVarArg _), stArg] -> do
          _ <- checkState stArg
          _ <- lowerRArg ctx env dummyArg
          pure [CInvokeStatic "ghcjvm/rts/Addr" "nullAddr"
            "()Lghcjvm/rts/Addr;"]
        [_, stArg] -> do
          _ <- checkState stArg
          refuseGen ("thread-query " ++ name
            ++ " dummy argument is not a reference variable ("
            ++ closureCoverage ++ ")")
        _ -> refuseArity
  | otherwise = Nothing
  where
    checkRes want
      | resReps == want = pure ()
      | otherwise = refuseGen ("thread-query " ++ name ++ " result reps "
          ++ show resReps ++ ": want " ++ show want)
    checkState stArg
      | primStateToken env stArg = pure ()
      | otherwise = refuseGen ("thread-query " ++ name
          ++ " state argument is not the erased State# token")
    refuseArity = refuseGen ("thread-query " ++ name ++ " arity: saw "
      ++ show (length args) ++ " (" ++ closureCoverage ++ ")")

-- | Thread-status snapshot, mirroring Java @ThreadFamily.threadStatus#@:
-- one @ThreadOps.status(ThreadId)int[]@ call (status, cap, locked),
-- unpacked in order into @Fiber.w[0]@, @w[1]@, @w[2]@ (each @iaload@ \\
-- @i2l@-widened), followed by the full return @CPushInt 2, CIReturn@
-- (@Abi.RETURN@). Read the snapshot exactly once for all columns.
lowerThreadMulti :: MCtx -> LEnv -> MstgOp -> [MstgArg] -> [MstgRep]
                 -> Maybe (GenM [COp])
lowerThreadMulti ctx env op args reps = case op of
  MPrimOp "threadStatus#" -> Just (lowerFam "threadStatus#")
  _ -> Nothing
  where
    physical = filter (not . isVoidRep) (map repSpelling reps)
    expectedReps = ["int", "int", "int"]
    lowerFam name = do
      _ <- liftEither (if physical == expectedReps then Right ()
        else Left ("production-rts: " ++ name ++ " declares result reps "
          ++ show reps ++ ", want " ++ show expectedReps
          ++ " (" ++ closureCoverage ++ ")"))
      case args of
        [tidArg, stArg]
          | primStateToken env stArg -> do
              arrSlot <- freshSlot SRef
              tidOps <- lowerRArg ctx env tidArg
              let storeW ix idx =
                    [ CLoadRef 1
                    , CGetField "ghcjvm/rts/Fiber" "w" "[J"
                    , CPushInt ix, CLoadRef arrSlot, CCheckCast "[I", CPushInt idx
                    , CALoadI, CI2L, CAStoreW ]
                  snapshot = tidOps ++ [CCheckCast "ghcjvm/rts/ThreadId"
                    , CInvokeStatic "ghcjvm/rts/ThreadOps" "status"
                        "(Lghcjvm/rts/ThreadId;)[I"
                    , CStoreRef arrSlot]
              pure (snapshot ++ concatMap (uncurry storeW) [(0, 0), (1, 1), (2, 2)]
                ++ [CPushInt 2, CIReturn])
        [_, stArg]
          | not (primStateToken env stArg) ->
              refuseGen ("thread-multi " ++ name
                ++ " state argument is not the erased State# token")
          | otherwise -> refuseGen (name ++ " arity: want 2, saw "
              ++ show (length args) ++ " (" ++ closureCoverage ++ ")")
        _ -> refuseGen (name ++ " arity: want 2, saw "
            ++ show (length args) ++ " (" ++ closureCoverage ++ ")")

-- Note [Thread label and census primops are terminal transfers]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The family is exactly @labelThread#@, @threadLabel#@ and
-- @listThreads#@ (bare spellings, full logical arity including the
-- erased @State#@ token), mirroring the Java compiler's
-- @ThreadFamily@ label rows and @ThreadObserveFamily@ instruction
-- for instruction against the production RTS entries
-- @ThreadLabelOps.setLabel@ \\/ @label@ and
-- @ThreadObserveOps.listThreads(Fiber)@ (pinned @Primops@ specs and
-- probe16 corpus shapes: @labelThread#@ @[UNLIFTED,UNLIFTED,VOID] ->
-- [VOID]@, @threadLabel#@ @[UNLIFTED,VOID] -> [VOID,INT,UNLIFTED]@,
-- @listThreads#@ @[VOID] -> [VOID,UNLIFTED]@):
--
-- * @labelThread# tid bytes s@: the thread and bytes carriers on the
--   reference lane, each @checkcast@, then
--   @ThreadLabelOps.setLabel(ThreadId,ByteArray)void@. A plain op: no
--   result-bank clearing (the Java @ThreadFamily@ precedent; clearing
--   belongs only to the killThread# block handshake), no delivery.
-- * @listThreads# s@: the running fiber (@CLoadRef 1@) into
--   @ThreadObserveOps.listThreads(Fiber)HsArray@, the fresh frozen
--   holder array staged into @f.r[0]@ exactly like the @fork#@ holder
--   (array and index below the value, then @CAStoreR@).
-- * @threadLabel# tid s@: one @ThreadLabelOps.label(ThreadId)
--   ByteArray@ call is the atomic snapshot (a single volatile acquire
--   read in the RTS); the @1#@-Just\\/@0#@-Nothing tag derives from
--   that one reference, never a torn two-call read. The snapshot is
--   spilled to a fresh reference slot first (branch targets need an
--   empty operand stack): the Just arm stages the carrier into
--   @f.r[0]@ and @1@ into @f.w[0]@; the Nothing arm stages null
--   (native @R2 = 0@) into @f.r[0]@ and @0@ into @f.w[0]@. Word and
--   reference lanes are numbered independently (@w[0]@\\/@r[0]@), as
--   in 'lowerThreadMulti'.
--
-- Resume semantics: none of the three RTS entries returns an @Abi@
-- status, parks, or bounces -- @setLabel@ returns void (refusing a
-- null carrier or a DONE fiber inside the RTS), @label@ returns the
-- carrier or null, and @listThreads@ returns the census array
-- (refusing a scheduler-less fiber inside the RTS). There is no
-- suspension point to re-enter and nothing to reissue on resume, so
-- no @Fiber.next@ frame is installed here: every path ends in the
-- full return @CPushInt 2, CIReturn@ (@Abi.RETURN@), which resumes
-- the caller's already-pushed continuation exactly once -- the
-- @fork#@ precedent. Thread-id and bytes arguments must be variables
-- on the reference lane (the Java @aload@ slot requirement; a literal
-- or word\\/void variable refuses via 'lowerRArg'), the state argument
-- must be the erased token ('primStateToken'), arity must be exact,
-- and the physical result reps (void filtered) must be exactly @[]@,
-- @["int","unlifted"]@ or @["unlifted"]@ respectively.

-- | Lower one thread-label\\/census primop as a terminal transfer
-- (see Note [Thread label and census primops are terminal
-- transfers]). The op is the full 'MstgOp' and the last argument the
-- declared result reps with void included; the physical reps are
-- derived by filtering void here. 'Nothing' means the op is outside
-- the family; a malformed in-family call is @Just (refuseGen ...@).
lowerThreadMeta :: MCtx -> LEnv -> MstgOp -> [MstgArg] -> [MstgRep] -> Maybe (GenM [COp])
lowerThreadMeta ctx env (MPrimOp name) args reps
  | name == "labelThread#" = Just $ do
      _ <- checkRes []
      case args of
        [tidArg, bytesArg, stArg] -> do
          _ <- checkState stArg
          tidOps <- refVarOps "ThreadId#" tidArg
          bytesOps <- refVarOps "ByteArray#" bytesArg
          pure (tidOps ++ [CCheckCast "ghcjvm/rts/ThreadId"]
            ++ bytesOps ++ [CCheckCast "ghcjvm/rts/ByteArray"
            , CInvokeStatic "ghcjvm/rts/ThreadLabelOps" "setLabel"
                "(Lghcjvm/rts/ThreadId;Lghcjvm/rts/ByteArray;)V"
            , CPushInt 2, CIReturn])
        _ -> refuseArity "want 3 ([ThreadId#, ByteArray#, State#])"
  | name == "threadLabel#" = Just $ do
      _ <- checkRes ["int", "unlifted"]
      case args of
        [tidArg, stArg] -> do
          _ <- checkState stArg
          tidOps <- refVarOps "ThreadId#" tidArg
          refSlot <- freshSlot SRef
          lNothing <- freshLabel "thlabnothing"
          lDone <- freshLabel "thlabdone"
          pure (tidOps ++ [CCheckCast "ghcjvm/rts/ThreadId"
            , CInvokeStatic "ghcjvm/rts/ThreadLabelOps" "label"
                "(Lghcjvm/rts/ThreadId;)Lghcjvm/rts/ByteArray;"
            , CStoreRef refSlot, CLoadRef refSlot, CIfNull lNothing]
            ++ storeRef0 [CLoadRef refSlot] ++ storeWord0 1
            ++ [CGoTo lDone, CLabel lNothing]
            ++ storeRef0 [CNull] ++ storeWord0 0
            ++ [CLabel lDone, CPushInt 2, CIReturn])
        _ -> refuseArity "want 2 ([ThreadId#, State#])"
  | name == "listThreads#" = Just $ do
      _ <- checkRes ["unlifted"]
      case args of
        [stArg] -> do
          _ <- checkState stArg
          pure [ CLoadRef 1
               , CGetField "ghcjvm/rts/Fiber" "r" "[Ljava/lang/Object;"
               , CPushInt 0, CLoadRef 1
               , CInvokeStatic "ghcjvm/rts/ThreadObserveOps" "listThreads"
                   "(Lghcjvm/rts/Fiber;)Lghcjvm/rts/HsArray;"
               , CAStoreR, CPushInt 2, CIReturn ]
        _ -> refuseArity "want 1 ([State#])"
  | otherwise = Nothing
  where
    physical = filter (not . isVoidRep) (map repSpelling reps)
    checkRes want
      | physical == want = pure ()
      | otherwise = refuseGen ("thread-meta " ++ name ++ " result reps "
          ++ show physical ++ ": want " ++ show want)
    checkState stArg
      | primStateToken env stArg = pure ()
      | otherwise = refuseGen ("thread-meta " ++ name
          ++ " state argument is not the erased State# token")
    refVarOps _ arg@(MVarArg _) = lowerRArg ctx env arg
    refVarOps what _ = refuseGen ("thread-meta " ++ name ++ " " ++ what
      ++ " argument must be a variable")
    refuseArity want = refuseGen ("thread-meta " ++ name ++ " arity: "
      ++ want ++ ", saw " ++ show (length args) ++ " args")
    storeRef0 vals =
      [ CLoadRef 1, CGetField "ghcjvm/rts/Fiber" "r" "[Ljava/lang/Object;"
      , CPushInt 0 ] ++ vals ++ [CAStoreR]
    storeWord0 tag =
      [ CLoadRef 1, CGetField "ghcjvm/rts/Fiber" "w" "[J"
      , CPushInt 0, CPushLong tag, CAStoreW ]
lowerThreadMeta _ _ _ _ _ = Nothing

-- Note [Stack-clone primcalls and clearCCS# are terminal transfers]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Family (exact spellings; 'Nothing' outside it):
--
-- * @MPrimCall "stg_cloneMyStackzh" "ghc-internal" [State#] ->
--   [unlifted]@ (pinned @CloneStack.cloneMyStack1@ and
--   @Backtrace.$llLift7@: one zero-width @void#@ actual, one
--   @unlifted@ result). Success path mirrors Java
--   @Codegen.emitCloneStack@'s capture block instruction for
--   instruction: the running fiber (@CLoadRef 1@) into
--   @ghcjvm.rts.StackClone.snapshot(Fiber)Snapshot@, the snapshot
--   staged into @f.r[0]@ (array and index below the value, then
--   @CAStoreR@), then the full return @CPushInt 2, CIReturn@
--   (@Abi.RETURN@). Stack fidelity: @snapshot@ copies only the
--   explicit fiber stack (INV-STACK-003; Java locals are never
--   fabricated in, exactly as in the Java capture block, whose
--   @pushReturnFrameIfNeeded@ the integrator's multi-scrutinee
--   wiring performs before the scrutinee runs). Failure conversion
--   lives in the RTS terminal helper
--   @StackClone.cloneMyStackOrFault(Fiber)int@ (Fiber first): it
--   stages @snapshot@ into @f.r[0]@ and returns @Abi.RETURN@, and
--   catches @StackClone.CloneFailedException@ converting via
--   @Fiber.fault(getMessage)@ to @Abi.FAULT@ — the Java capture
--   block's handler, moved into the RTS so the emitted class
--   carries no Java exception table. The leg is therefore
--   @CLoadRef 1@ into that helper, then @CIReturn@ of its status.
-- * @MPrimCall "stg_sendCloneStackMessagezh" "ghc-internal"
--   [ThreadId# unlifted, StablePtr# addr, State#] -> []@ (pinned
--   @CloneStack.cloneThreadStack1@): terminal transfer. The running
--   fiber (@CLoadRef 1@) plus both carriers on the reference lane
--   ('lowerRArg', as @deRefStablePtr#@) and the constructor info
--   enter @StackClone.sendCloneStackMessageOrFault(Fiber,Object,
--   Object,Info)int@ (Fiber first), whose status is returned via
--   @CIReturn@ (@Abi.RETURN@ to continue the sender protocol,
--   @Abi.FAULT@ after @Fiber.fault@ on any refusal — the helper
--   catches the sender-leg @IllegalStateException@ refusals and the
--   scheduler posting refusals, so no handler is emitted here and
--   no refusal escapes), leaving the empty [] stack. The RTS
--   sender leg only validates
--   the carriers and posts a clone request to the target owner
--   inbox; the snapshot is taken later by the owning carrier at a
--   semantic safe point (@StackClone.deliverClone@, read-only on
--   the target) and published into the MVar the stable pointer
--   names. No thread reads another thread's live stack, and no
--   own-fiber snapshot is substituted for the target's. Malformed
--   sites (unit, reps, arity, state token, non-variable or
--   word-lane carriers) refuse fail-closed before any call.
-- * @MPrimOp "clearCCS#" [action lifted, State#] -> [a]@ (pinned
--   @CCS.clearCCS1@: @result_reps ["lifted"]@; Java @Primops@ spec
--   @(2,2,[LIFTED,VOID],[VOID,LIFTED])@ and @CcsFamily.emitClearCCS@
--   accept any single non-void result). Nonprofiling semantics:
--   no CCS state exists to clear, so the primop is a transparent
--   apply -- @CLoadRef 1@ plus the action reference lane into
--   @ghcjvm.rts.Apply.applyVoid(Fiber,Object)int@ (the Java
--   @enterNullary@ body verbatim: push the return frame if needed
--   is the integrator wiring's duty, as for 'lowerMaskTransfer'),
--   then @CIReturn@ of the untouched @Abi@ status (block\\/yield\\/
--   raise propagation is the action's own). The action must be a
--   reference variable ('lowerRArg' refuses literal\\/word\\/void
--   lanes); the dummy state argument must be the erased token
--   ('primStateToken'). Every path ends in @CIReturn@, so this is
--   a terminal transfer, never a value producer: callers wire it
--   only where a transfer is in progress, with the strict result
--   check at @MOp@ (tail, multi and single-word alike).
lowerStackClone :: MCtx -> LEnv -> MstgOp -> [MstgArg] -> [MstgRep]
                -> Maybe (GenM [COp])
lowerStackClone ctx env op args reps = case op of
  MPrimCall "stg_cloneMyStackzh" unit -> Just (cloneLeg unit)
  MPrimCall "stg_sendCloneStackMessagezh" unit -> Just (sendLeg unit)
  MPrimOp "clearCCS#" -> Just clearLeg
  _ -> Nothing
  where
    physical = filter (not . isVoidRep) (map repSpelling reps)
    cloneLeg unit = do
      _ <- if unit == "ghc-internal" then pure ()
        else refuseGen ("stack-clone stg_cloneMyStackzh unit " ++ unit
          ++ " is not ghc-internal")
      _ <- if physical == ["unlifted"] then pure ()
        else refuseGen ("stack-clone stg_cloneMyStackzh result reps "
          ++ show physical ++ ": want [\"unlifted\"]")
      case args of
        [stArg]
          | primStateToken env stArg ->
              pure [ CLoadRef 1
                   , CInvokeStatic "ghcjvm/rts/StackClone" "cloneMyStackOrFault"
                       "(Lghcjvm/rts/Fiber;)I"
                   , CIReturn ]
          | otherwise ->
              refuseGen "stack-clone stg_cloneMyStackzh state argument is not the erased State# token"
        _ -> refuseGen ("stack-clone stg_cloneMyStackzh arity: want 1 ([State#]), saw "
          ++ show (length args))
    sendLeg unit = do
      _ <- if unit == "ghc-internal" then pure ()
        else refuseGen ("stack-clone stg_sendCloneStackMessagezh unit " ++ unit
          ++ " is not ghc-internal")
      _ <- if physical == [] then pure ()
        else refuseGen ("stack-clone stg_sendCloneStackMessagezh result reps "
          ++ show physical ++ ": want []")
      case args of
        [tidArg, ptrArg, stArg] -> do
          _ <- if primStateToken env stArg then pure ()
            else refuseGen "stack-clone stg_sendCloneStackMessagezh state argument is not the erased State# token"
          tidOps <- refVarSend "thread id" "unlifted" tidArg
          ptrOps <- refVarSend "stable pointer" "addr" ptrArg
          -- cloneThreadStack takes a lifted StackSnapshot from the
          -- reply MVar. Its sole field is the unlifted snapshot.
          let snapshot = MstgIdent (Just "ghc-internal")
                (Just "GHC.Internal.Stack.CloneStack") "d" "StackSnapshot" Nothing Nothing
          idx <- ctorIndex ctx snapshot
          pure ([CLoadRef 1] ++ tidOps ++ ptrOps ++ loadCons ctx idx
            ++ [ CInvokeStatic "ghcjvm/rts/StackClone" "sendCloneStackMessageOrFault"
                   "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;Lghcjvm/rts/Info;)I"
               , CIReturn ])
        _ -> refuseGen ("stack-clone stg_sendCloneStackMessagezh arity: want 3 ([ThreadId#, StablePtr#, State#]), saw "
          ++ show (length args))
    refVarSend what want arg@(MVarArg v) =
      case lookup (locKey v) (leFormalReps env) of
        Just actual | actual /= want -> refuseGen ("stack-clone " ++ what ++ " lane " ++ actual)
        _ -> lowerRArg ctx env arg
    refVarSend what _ _ = refuseGen ("stack-clone stg_sendCloneStackMessagezh " ++ what
      ++ " argument must be a variable")
    clearLeg = do
      _ <- case physical of
             [rep] | isRightLane rep -> pure ()
             _ -> refuseGen ("stack-clone clearCCS# result reps "
               ++ show physical ++ ": want exactly one non-void result")
      case args of
        [actArg, stArg] -> do
          _ <- if primStateToken env stArg then pure ()
            else refuseGen "stack-clone clearCCS# state argument is not the erased State# token"
          actOps <- case actArg of
            arg@(MVarArg _) -> lowerRArg ctx env arg
            _ -> refuseGen "stack-clone clearCCS# action argument must be a variable"
          pure ([CLoadRef 1] ++ actOps
            ++ [ CInvokeStatic "ghcjvm/rts/Apply" "applyVoid"
                   "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I"
               , CIReturn ])
        _ -> refuseGen ("stack-clone clearCCS# arity: want 2 ([action, State#]), saw "
          ++ show (length args))
    isRightLane rep = case repLane rep of
      Right _ -> True
      Left _ -> False

-- | Masking-state query and current-thread identity primops, mirroring
-- the Java @ExceptionFamily@ \/ @ThreadFamily@ emitters exactly:
--
-- * @getMaskingState# :: State# s -> (# State# s, Int# #)@
--   (@Primops@ Spec (1,2,[VOID],[VOID,INT])): load the running fiber
--   from local slot 1 (@CLoadRef 1@, the Java @aload(1)@ precedent),
--   read its @public volatile int mask@ field (@Fiber.mask@, @Abi@
--   0=unmasked, 1=masked-uninterruptible, 2=masked-interruptible,
--   matching GHC @Exception.cmm@), and widen @i2l@ to the word lane,
--   yielding a single @long@. The @volatile@ load is the JMM-correct
--   read: it happens-after the owning carrier's volatile mask stores
--   (see Note [Mask Publication \/ JMM Ordering] in @Fiber@), so the
--   observed level is never older than the latest completed mask
--   transition. This is a pure query: it stores nothing, installs no
--   mask\/catch frame, polls or delivers no asynchronous exception,
--   touches no Java interrupt status, and consults no signal handler
--   (Haskell interruptibility lives solely in @Fiber.mask@ here).
--
-- * @myThreadId# :: State# RealWorld -> (# State# RealWorld, ThreadId# #)@
--   (@Primops@ Spec (1,2,[VOID],[VOID,UNLIFTED])): load slot 1 and
--   invoke @ThreadId.forFiber@, the H4 sole creation site
--   (@(Lghcjvm\/rts\/Fiber;)Lghcjvm\/rts\/ThreadId;@), yielding a single
--   reference. The memo fast path is a @volatile@ acquire load of
--   @Fiber.threadId@ publishing the canonical holder; a cold miss
--   allocates exactly one holder under @RtsLock.LOCK@ and fails closed
--   on a null, scheduler-less, or unassigned fiber (the Java emitter
--   is unconditional on the running fiber, which production dispatch
--   always supplies allocator-owned). The Java carrier thread is never
--   substituted for the Haskell fiber (INV-RTS-001): no
--   @Thread.currentThread@ identity, no scheduler mutation beyond the
--   holder memo, and no effect on masking or interruptibility.
--
-- Both take exactly one zero-width state token (the pinned @void#@
-- global or an erased local, via 'argIsStateToken') emitting no lane,
-- and require the exact physical result reps (@[int]@ \/ @[unlifted]@,
-- void already filtered by the caller). Name outside the family is
-- 'Nothing'; every malformed in-family shape (wrong arity, non-token
-- state argument, mismatched result reps) refuses fail-closed.
lowerMaskQuery :: MCtx -> LEnv -> String -> [MstgArg] -> [String] -> Maybe (GenM [COp])
lowerMaskQuery _ctx env name args resReps
  | name == "getMaskingState#" = Just $ do
      _ <- checkRes ["int"]
      case args of
        [stArg] -> do
          _ <- checkState stArg
          pure [CLoadRef 1
            , CGetField "ghcjvm/rts/Fiber" "mask" "I", CI2L]
        _ -> refuseGen ("mask-query getMaskingState# arity: want 1"
          ++ " (State#), saw " ++ show (length args)
          ++ " (" ++ closureCoverage ++ ")")
  | name == "myThreadId#" = Just $ do
      _ <- checkRes ["unlifted"]
      case args of
        [stArg] -> do
          _ <- checkState stArg
          pure [CLoadRef 1
            , CInvokeStatic "ghcjvm/rts/ThreadId" "forFiber"
                "(Lghcjvm/rts/Fiber;)Lghcjvm/rts/ThreadId;"]
        _ -> refuseGen ("mask-query myThreadId# arity: want 1"
          ++ " (State#), saw " ++ show (length args)
          ++ " (" ++ closureCoverage ++ ")")
  | otherwise = Nothing
  where
    checkRes want
      | resReps == want = pure ()
      | otherwise = refuseGen ("mask-query " ++ name ++ " result reps "
          ++ show resReps ++ ": want " ++ show want)
    checkState stArg
      | primStateToken env stArg = pure ()
      | otherwise = refuseGen ("mask-query " ++ name
          ++ " state argument is not the erased State# token")

-- Note [Weak and stable primops in the production kernel]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The single-lane family is exactly @mkWeak#@, @mkWeakNoFinalizer#@,
-- @addCFinalizerToWeak#@, @makeStablePtr#@, @deRefStablePtr#@,
-- @eqStablePtr#@, @makeStableName@# and @stableNameToInt@#, mirroring
-- Java @WeakFamily@ \\/ @StablePtrFamily@ \\/ @StableNameFamily@
-- instruction for instruction, over the exact existing RTS wrappers
-- (no new RTS entry): @Weak.mk@ \\/ @mkNoFinalizer@ \\/ @addC@,
-- @StablePtrOps.make@ \\/ @deRef@ \\/ @equal@, and
-- @StableTable.makeStableName@ \\/ @stableNameToInt@. Declared specs
-- (@Primops@, void-filtered physical reps; pinned corpus in
-- @demo-bootlib\\/docs@, probe16 occurrences): @mkWeak#@ \\/ @mkWeakNoFinalizer#@
-- @k -> v -> [finalizer ->] State# -> [unlifted]@;
-- @addCFinalizerToWeak#@ @Addr# -> Addr# -> Int# -> Addr# -> Weak#
-- -> State# -> [int]@; @makeStablePtr#@ @a -> State# -> [addr]@;
-- @deRefStablePtr#@ @StablePtr# -> State# -> [lifted]@;
-- @eqStablePtr#@ @StablePtr# -> StablePtr# -> [int]@ (no state);
-- @makeStableName#@ @a -> State# -> [unlifted]@;
-- @stableNameToInt#@ @StableName# -> [int]@ (no state). Every state
-- argument must be the erased token ('primStateToken'); every object
-- argument must be a variable loaded on the reference lane
-- ('lowerRArg', which refuses word\\/void variables there), except
-- the @addCFinalizerToWeak#@ flag, which rides the word lane
-- ('lowerWArg') to the @long@ parameter.
--
-- The three @Weak@ creations are status wrappers that can bounce
-- with @Abi.YIELD@ (4) past the registry trigger, so the Java
-- handler protocol is kept whole: the @WeakResume.createFrame@ \\/
-- @attachFrame@ resume is installed into @Fiber.next@ before the
-- call. The non-tail caller pushes its continuation before the
-- operation. Return the RTS status directly: both an immediate
-- RETURN and a resumed YIELD must reach that same continuation.
-- @StablePtrOps@ \\/ @StableTable@ wrappers are straight-line
-- @Object@\\/ @long@ returns refusing loudly inside the RTS on a
-- null\\/foreign carrier, so they need no dispatch and leave their
-- return directly. Tuple results such as @finalizeWeak#@ use
-- a separate terminal transfer. This family also excludes
-- the @*StablePtrOffAddr#@ cell
-- primops, which operate on @Addr@ cells (the cell family), not on
-- the objects above. Name outside the family is 'Nothing'; every
-- malformed in-family shape (result reps, arity, non-variable or
-- word-lane object, non-token state) refuses fail-closed.

weakTransfer :: String -> Bool
weakTransfer name = name `elem` ["mkWeak#", "mkWeakNoFinalizer#", "addCFinalizerToWeak#"]

-- The three transfers leave via CIReturn. Only the straight-line
-- stable pointer and name operations leave values on the stack.
lowerWeakOps :: MCtx -> LEnv -> String -> [MstgArg] -> [String]
             -> Maybe (GenM [COp])
lowerWeakOps ctx env name args reps
  | name == "mkWeak#" = Just $ do
      _ <- checkRes ["unlifted"]
      case args of
        [kArg, vArg, finArg, stArg] -> do
          _ <- checkState stArg
          kOps <- refVar "key" kArg
          vOps <- refVar "value" vArg
          finOps <- refVar "finalizer" finArg
          pure (installResume "createFrame" ++ [CLoadRef 1]
            ++ kOps ++ vOps ++ finOps
            ++ [ CInvokeStatic "ghcjvm/rts/Weak" "mk"
                   "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;Ljava/lang/Object;)I" ]
            ++ [CIReturn])
        _ -> refuseArity "want [key, value, finalizer, State#]"
  | name == "mkWeakNoFinalizer#" = Just $ do
      _ <- checkRes ["unlifted"]
      case args of
        [kArg, vArg, stArg] -> do
          _ <- checkState stArg
          kOps <- refVar "key" kArg
          vOps <- refVar "value" vArg
          pure (installResume "createFrame" ++ [CLoadRef 1]
            ++ kOps ++ vOps
            ++ [ CInvokeStatic "ghcjvm/rts/Weak" "mkNoFinalizer"
                   "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)I" ]
            ++ [CIReturn])
        _ -> refuseArity "want [key, value, State#]"
  | name == "addCFinalizerToWeak#" = Just $ do
      _ <- checkRes ["int"]
      case args of
        [fpArg, ptrArg, flagArg, envArg, weakArg, stArg] -> do
          _ <- checkState stArg
          fpOps <- refVar "function" fpArg
          ptrOps <- refVar "data pointer" ptrArg
          flagOps <- lowerWArg ctx env flagArg
          envOps <- refVar "env pointer" envArg
          weakOps <- refVar "weak" weakArg
          pure (installResume "attachFrame" ++ [CLoadRef 1]
            ++ fpOps ++ ptrOps ++ flagOps ++ envOps ++ weakOps
            ++ [ CInvokeStatic "ghcjvm/rts/Weak" "addC"
                   "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;JLjava/lang/Object;Ljava/lang/Object;)I" ]
            ++ [CIReturn])
        _ -> refuseArity "want [function, data, flag, env, weak, State#]"
  | name == "makeStablePtr#" = Just $ do
      _ <- checkRes ["addr"]
      case args of
        [payloadArg, stArg] -> do
          _ <- checkState stArg
          payloadOps <- refVar "payload" payloadArg
          pure (payloadOps ++ [CInvokeStatic "ghcjvm/rts/StablePtrOps" "make"
            "(Ljava/lang/Object;)Ljava/lang/Object;"])
        _ -> refuseArity "want [payload, State#]"
  | name == "deRefStablePtr#" = Just $ do
      _ <- checkRes ["lifted"]
      case args of
        [carrierArg, stArg] -> do
          _ <- checkState stArg
          carrierOps <- refVar "carrier" carrierArg
          pure (carrierOps ++ [CInvokeStatic "ghcjvm/rts/StablePtrOps" "deRef"
            "(Ljava/lang/Object;)Ljava/lang/Object;"])
        _ -> refuseArity "want [carrier, State#]"
  | name == "eqStablePtr#" = Just $ do
      _ <- checkRes ["int"]
      case args of
        [leftArg, rightArg] -> do
          leftOps <- refVar "left carrier" leftArg
          rightOps <- refVar "right carrier" rightArg
          pure (leftOps ++ rightOps
            ++ [CInvokeStatic "ghcjvm/rts/StablePtrOps" "equal"
                  "(Ljava/lang/Object;Ljava/lang/Object;)J"])
        _ -> refuseArity "want [left carrier, right carrier]"
  | name == "makeStableName#" = Just $ do
      _ <- checkRes ["unlifted"]
      case args of
        [objArg, stArg] -> do
          _ <- checkState stArg
          objOps <- refVar "referent" objArg
          pure (objOps ++ [CInvokeStatic "ghcjvm/rts/StableTable" "makeStableName"
            "(Ljava/lang/Object;)Ljava/lang/Object;"])
        _ -> refuseArity "want [referent, State#]"
  | name == "stableNameToInt#" = Just $ do
      _ <- checkRes ["int"]
      case args of
        [nameArg] -> do
          nameOps <- refVar "name" nameArg
          pure (nameOps ++ [CInvokeStatic "ghcjvm/rts/StableTable" "stableNameToInt"
            "(Ljava/lang/Object;)J"])
        _ -> refuseArity "want [name]"
  | otherwise = Nothing
  where
    checkRes want
      | reps == want = pure ()
      | otherwise = refuseGen ("weak " ++ name ++ " result reps "
          ++ show reps ++ ": want " ++ show want)
    checkState stArg
      | primStateToken env stArg = pure ()
      | otherwise = refuseGen ("weak " ++ name
          ++ " state argument is not the erased State# token")
    refVar _what arg@(MVarArg _) = lowerRArg ctx env arg
    refVar what _ = refuseGen ("weak " ++ name ++ " " ++ what
      ++ " argument must be a variable")
    refuseArity want = refuseGen ("weak " ++ name ++ " arity: " ++ want
      ++ ", saw " ++ show (length args))
    installResume frame =
      [ CLoadRef 1
      , CInvokeStatic "ghcjvm/rts/WeakResume" frame "()Lghcjvm/rts/Info;"
      , CPutField "ghcjvm/rts/Fiber" "next" "Lghcjvm/rts/Info;" ]

-- Note [Weak operations are terminal tuple transfers]
-- Each Weak method installs the result in w[0] and r[0] on RETURN.
-- Propagate its status verbatim, including any exception transfer.
lowerWeakTransfer :: MCtx -> LEnv -> MstgOp -> [MstgArg] -> [MstgRep] -> Maybe (GenM [COp])
lowerWeakTransfer ctx env (MPrimOp name) args reps
  | Just method <- lookup name [("finalizeWeak#", "finalizeExplicit"), ("deRefWeak#", "deRef")] = Just $ do
      _ <- checkRes
      case args of
        [weakArg, stArg] -> do
          _ <- checkState stArg
          weakOps <- refVarOps weakArg
          pure ([CLoadRef 1] ++ weakOps
            ++ [ CInvokeStatic "ghcjvm/rts/Weak" method
                   "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I"
               , CIReturn ])
        _ -> refuseGen ("weak " ++ name ++ " arity: want [Weak#, State#]"
          ++ ", saw " ++ show (length args))
  | otherwise = Nothing
  where
    physical = filter (not . isVoidRep) (map repSpelling reps)
    checkRes
      | physical == ["int", "lifted"] = pure ()
      | otherwise = refuseGen ("weak " ++ name ++ " result reps "
          ++ show physical ++ ": want " ++ show ["int", "lifted"])
    checkState stArg
      | primStateToken env stArg = pure ()
      | otherwise = refuseGen ("weak " ++ name
          ++ " state argument is not the erased State# token")
    refVarOps arg@(MVarArg _) = lowerRArg ctx env arg
    refVarOps _ = refuseGen ("weak " ++ name
      ++ " weak argument must be a variable")
lowerWeakTransfer _ _ _ _ _ = Nothing

-- Note [Stack-decode metadata primcalls are terminal transfers]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The family is exactly the fourteen pinned @MPrimCall@s below (unit
-- @ghc-internal@), mirroring Java @Admission.stackDecodePrimcall@ \
-- @Admission.heapClosuresPrimcall@ (the @aToWordzh@ row) and
-- @Codegen.emitStackDecode@ \/ @emitHeapClosuresPrimcall@ against
-- the production RTS facades:
--
-- * @getStackFieldszh@ @([unlifted] -> [word32])@: carrier on the
--   reference lane into @StackDecodeFacade.getStackFields(Object)long@,
--   the word spilled then staged into @f.w[0]@.
-- * @getStackClosurezh@ @([unlifted,word] -> [lifted])@:
--   @StackDecodeFacade.getStackClosure(Object,long)Object@, staged
--   into @f.r[0]@.
-- * @advanceStackFrameLocationzh@ @([unlifted,word] ->
--   [unlifted,word,int])@, @getInfoTableAddrszh@
--   @([unlifted,word] -> [addr,addr])@ and @getLargeBitmapzh@
--   @([unlifted,word] -> [addr,word])@: the void facade tuples
--   @advanceStackFrameLocation@ \/ @getInfoTableAddrs@ \
--   @getLargeBitmap(Fiber,Object,long)void@ fill exactly the
--   @r@\/@w@ banks those result reps name (@r[0]\/w[0]\/w[1]@,
--   @r[0]\/r[1]@, @r[0]\/w[0]@), so terminal delivery is the bare
--   @CPushInt 2, CIReturn@. No layout is fabricated here: bank
--   publication, frame resolution and every refusal stay inside
--   the RTS entries.
-- * @getStackInfoTableAddrzh@ @([unlifted] -> [addr])@:
--   @StackDecodeFacade.getStackInfoTableAddr(Object)Addr@, staged
--   into @f.r[0]@.
-- * @getWordzh@ @([unlifted,word] -> [word])@:
--   @StackDecodeFacade.getWord(Object,long)long@, staged into
--   @f.w[0]@.
-- * @getUnderflowFrameNextChunkzh@ @([unlifted,word] ->
--   [unlifted])@: @StackDecodeFacade.getUnderflowFrameNextChunk@
--   @(Object,long)Object@, staged into @f.r[0]@.
-- * @getSmallBitmapzh@ @([unlifted,word] -> [word,word])@: the void
--   tuple @getSmallBitmap(Fiber,Object,long)void@ fills exactly
--   @w[0]\/w[1]@, so terminal delivery is the bare full return.
-- * @getBCOLargeBitmapzh@ \/ @getRetFunLargeBitmapzh@
--   @([unlifted,word] -> [addr,word])@,
--   @getRetFunSmallBitmapzh@ @([unlifted,word] -> [word,word])@ and
--   @isArgGenBigRetFunTypezh@ @([unlifted,word] -> [int])@:
--   admitted-but-never-emit
--   in Java (@emitDecodeNever@): the exact shape is backstopped,
--   then a checked @Fiber.fault@ with the pinned
--   @stack-decode never-emit: <label> (BCO\/RET_FUN out of
--   scope)@ message returns immediately. There is no RET_BCO \
--   RET_FUN image in the RTS pool to alias the real
--   @getLargeBitmapzh@ leg onto.
-- * @aToWordzh@ @([lifted|unlifted] -> [word])@: the synchronous
--   status leg @ClosurePtrOps.aToWordzh(Fiber,Object)int@ (never
--   forced; a non-closure carrier faults inside the RTS). The
--   RTS returns the actual status, with the word in @f.w[0]@
--   on RETURN. Propagate it without touching the banks.
--
-- Every live path ends in the full return @CPushInt 2, CIReturn@
-- (never-emit and @aToWordzh@-fault return their status directly):
-- the results already sit in the bank lanes the declared reps
-- name, which is exactly the strict result check the @MOp@
-- callsites apply. The checked @CloneFailedException@ of the
-- facade getters has no catch here: the @COp@ tier carries no
-- exception table (the Java inline catch faults the fiber), so a
-- refused decode propagates like the synchronous RTS throws of
-- 'lowerStateTVars' instead. Clone-stack primcalls
-- (@stg_cloneMyStackzh@ and kin) are outside this family:
-- 'Nothing' here, no snapshot is taken by this helper.
lowerStackMeta :: MCtx -> LEnv -> MstgOp -> [MstgArg] -> [MstgRep]
               -> Maybe (GenM [COp])
lowerStackMeta ctx env op args reps = case op of
  MPrimCall label unit
    | label `elem` [ "getStackFieldszh", "advanceStackFrameLocationzh"
                   , "getInfoTableAddrszh", "getLargeBitmapzh"
                   , "getRetFunLargeBitmapzh", "getBCOLargeBitmapzh"
                   , "getStackClosurezh", "getStackInfoTableAddrzh"
                   , "getWordzh", "getUnderflowFrameNextChunkzh"
                   , "getSmallBitmapzh", "getRetFunSmallBitmapzh"
                   , "isArgGenBigRetFunTypezh", "aToWordzh" ] ->
        Just (go label unit)
  _ -> Nothing
  where
    go label unit = do
      _ <- liftEither (if unit == "ghc-internal" then Right ()
        else Left ("production-rts: " ++ label ++ " unit " ++ unit
          ++ " is not ghc-internal (" ++ closureCoverage ++ ")"))
      _ <- liftEither (if map repSpelling reps == wantOf label then Right ()
        else Left ("production-rts: " ++ label ++ " declares result reps "
          ++ show reps ++ ", want " ++ show (wantOf label)
          ++ " (" ++ closureCoverage ++ ")"))
      dispatch label
    wantOf "getStackFieldszh" = ["word32"]
    wantOf "getStackClosurezh" = ["lifted"]
    wantOf "advanceStackFrameLocationzh" = ["unlifted", "word", "int"]
    wantOf "getInfoTableAddrszh" = ["addr", "addr"]
    wantOf "getStackInfoTableAddrzh" = ["addr"]
    wantOf "getWordzh" = ["word"]
    wantOf "getUnderflowFrameNextChunkzh" = ["unlifted"]
    wantOf "getSmallBitmapzh" = ["word", "word"]
    wantOf "getRetFunSmallBitmapzh" = ["word", "word"]
    wantOf "isArgGenBigRetFunTypezh" = ["int"]
    wantOf "aToWordzh" = ["word"]
    wantOf _ = ["addr", "word"]
    dispatch label = case label of
      "getStackFieldszh" -> case args of
        [snapArg] -> do
          snapOps <- carrierOps label snapArg
          outSlot <- freshSlot SLong
          pure (snapOps
            ++ [ CInvokeStatic "ghcjvm/rts/StackDecodeFacade"
                   "getStackFields" "(Ljava/lang/Object;)J"
               , CStoreLong outSlot ]
            ++ storeW0 [CLoadLong outSlot]
            ++ [CPushInt 2, CIReturn])
        _ -> refuseArity label "want 1 ([unlifted stack snapshot])"
      "getStackClosurezh" -> case args of
        [snapArg, offArg] -> do
          snapOps <- carrierOps label snapArg
          offOps <- lowerWArg ctx env offArg
          outSlot <- freshSlot SRef
          pure (snapOps ++ offOps
            ++ [ CInvokeStatic "ghcjvm/rts/StackDecodeFacade"
                   "getStackClosure" "(Ljava/lang/Object;J)Ljava/lang/Object;"
               , CStoreRef outSlot ]
            ++ storeR0 [CLoadRef outSlot]
            ++ [CPushInt 2, CIReturn])
        _ -> refuseArity label "want 2 ([unlifted stack snapshot, word offset])"
      "getStackInfoTableAddrzh" -> case args of
        [snapArg] -> do
          snapOps <- carrierOps label snapArg
          outSlot <- freshSlot SRef
          pure (snapOps
            ++ [ CInvokeStatic "ghcjvm/rts/StackDecodeFacade"
                   "getStackInfoTableAddr"
                   "(Ljava/lang/Object;)Lghcjvm/rts/Addr;"
               , CStoreRef outSlot ]
            ++ storeR0 [CLoadRef outSlot]
            ++ [CPushInt 2, CIReturn])
        _ -> refuseArity label "want 1 ([unlifted stack snapshot])"
      "getWordzh" -> case args of
        [snapArg, offArg] -> do
          snapOps <- carrierOps label snapArg
          offOps <- lowerWArg ctx env offArg
          outSlot <- freshSlot SLong
          pure (snapOps ++ offOps
            ++ [ CInvokeStatic "ghcjvm/rts/StackDecodeFacade"
                   "getWord" "(Ljava/lang/Object;J)J"
               , CStoreLong outSlot ]
            ++ storeW0 [CLoadLong outSlot]
            ++ [CPushInt 2, CIReturn])
        _ -> refuseArity label "want 2 ([unlifted stack snapshot, word offset])"
      "getUnderflowFrameNextChunkzh" -> case args of
        [snapArg, offArg] -> do
          snapOps <- carrierOps label snapArg
          offOps <- lowerWArg ctx env offArg
          outSlot <- freshSlot SRef
          pure (snapOps ++ offOps
            ++ [ CInvokeStatic "ghcjvm/rts/StackDecodeFacade"
                   "getUnderflowFrameNextChunk"
                   "(Ljava/lang/Object;J)Ljava/lang/Object;"
               , CStoreRef outSlot ]
            ++ storeR0 [CLoadRef outSlot]
            ++ [CPushInt 2, CIReturn])
        _ -> refuseArity label "want 2 ([unlifted stack snapshot, word offset])"
      "advanceStackFrameLocationzh" -> tupleCall label
        "advanceStackFrameLocation"
        "want 2 ([unlifted stack snapshot, word offset])"
      "getInfoTableAddrszh" -> tupleCall label
        "getInfoTableAddrs"
        "want 2 ([unlifted stack snapshot, word offset])"
      "getLargeBitmapzh" -> tupleCall label
        "getLargeBitmap"
        "want 2 ([unlifted stack snapshot, word offset])"
      "getSmallBitmapzh" -> tupleCall label
        "getSmallBitmap"
        "want 2 ([unlifted stack snapshot, word offset])"
      "aToWordzh" -> case args of
        [aArg] -> do
          aOps <- boxedOps label aArg
          pure ([CLoadRef 1] ++ aOps
            ++ [ CInvokeStatic "ghcjvm/rts/ClosurePtrOps" "aToWordzh"
                   "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I"
               , CIReturn ])
        _ -> refuseArity label "want 1 ([boxed closure])"
      _ -> case args of
        [snapArg, offArg] -> do
          _ <- carrierOps label snapArg
          _ <- lowerWArg ctx env offArg
          pure [ CLoadRef 1
               , CPushString ("stack-decode never-emit: " ++ label
                   ++ " (BCO/RET_FUN out of scope)")
               , CInvokeVirtual "ghcjvm/rts/Fiber" "fault"
                   "(Ljava/lang/String;)I"
               , CIReturn ]
        _ -> refuseArity label "want 2 ([unlifted stack snapshot, word offset])"
    tupleCall label method arityWant = case args of
      [snapArg, offArg] -> do
        snapOps <- carrierOps label snapArg
        offOps <- lowerWArg ctx env offArg
        pure ([CLoadRef 1] ++ snapOps ++ offOps
          ++ [ CInvokeStatic "ghcjvm/rts/StackDecodeFacade" method
                 "(Lghcjvm/rts/Fiber;Ljava/lang/Object;J)V"
             , CPushInt 2, CIReturn ])
      _ -> refuseArity label arityWant
    carrierOps label arg = case arg of
      MVarArg ident
        | Just actual <- lookup (locKey ident) (leFormalReps env)
          , actual /= "unlifted" -> refuseGen
            (label ++ " snapshot " ++ miName ident
              ++ " is a " ++ actual ++ " lane, want unlifted ("
              ++ closureCoverage ++ ")")
        | Just (LFun _) <- lookup (locKey ident) (leLocs env) -> refuseGen
            (label ++ " snapshot " ++ miName ident
              ++ " is a closed function value (" ++ closureCoverage ++ ")")
        | Just _ <- lookup (locKey ident) (leLocs env) ->
            lowerRArg ctx env arg
        | Just slot <- lookupStaticSlot ctx ident
          , ssKind slot == SlotAddr -> refuseGen
            (label ++ " snapshot " ++ miName ident
              ++ " is an addr static, want unlifted (" ++ closureCoverage ++ ")")
        | Just _ <- lookupStaticSlot ctx ident -> lowerRArg ctx env arg
        | otherwise -> refuseGen
            (label ++ " snapshot " ++ miName ident
              ++ " is unbound (" ++ closureCoverage ++ ")")
      _ -> refuseGen
        (label ++ " snapshot is not an unlifted reference variable ("
          ++ closureCoverage ++ ")")
    boxedOps label arg = case arg of
      MVarArg ident
        | Just actual <- lookup (locKey ident) (leFormalReps env)
          , actual `notElem` ["lifted", "unlifted"] -> refuseGen
            (label ++ " operand " ++ miName ident
              ++ " is a " ++ actual ++ " lane, want lifted/unlifted ("
              ++ closureCoverage ++ ")")
        | Just (LFun _) <- lookup (locKey ident) (leLocs env) -> refuseGen
            (label ++ " operand " ++ miName ident
              ++ " is a closed function value (" ++ closureCoverage ++ ")")
        | Just _ <- lookup (locKey ident) (leLocs env) ->
            lowerRArg ctx env arg
        | Just slot <- lookupStaticSlot ctx ident
          , ssKind slot == SlotAddr -> refuseGen
            (label ++ " operand " ++ miName ident
              ++ " is an addr static, want lifted/unlifted ("
              ++ closureCoverage ++ ")")
        | Just _ <- lookupStaticSlot ctx ident -> lowerRArg ctx env arg
        | otherwise -> refuseGen
            (label ++ " operand " ++ miName ident
              ++ " is unbound (" ++ closureCoverage ++ ")")
      _ -> refuseGen
        (label ++ " operand is not a boxed reference variable ("
          ++ closureCoverage ++ ")")
    refuseArity label want = refuseGen (label ++ " arity: " ++ want
      ++ ", saw " ++ show (length args) ++ " (" ++ closureCoverage ++ ")")
    storeW0 vals =
      [ CLoadRef 1, CGetField "ghcjvm/rts/Fiber" "w" "[J"
      , CPushInt 0 ] ++ vals ++ [CAStoreW]
    storeR0 vals =
      [ CLoadRef 1, CGetField "ghcjvm/rts/Fiber" "r" "[Ljava/lang/Object;"
      , CPushInt 0 ] ++ vals ++ [CAStoreR]


-- Note [Touch primops in the production kernel]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The family covers @touch#@ and @noDuplicate#@. @touch#@ (@a_levpoly -> State# ->
-- State#@, physical result reps @[]@ with the void token filtered)
-- mirrors Java @TouchFamily@ instruction for instruction: the object
-- reference is loaded onto the operand stack by 'lowerRArg' (word and
-- void variables refuse there, as Java @Codegen@ fails closed on a
-- word lane in this reference position), then
-- @invokestatic ghcjvm\/rts\/Thunk.touch(Ljava\/lang\/Object;)V@ runs
-- 'ghcjvm.rts.Thunk.touch', whose body is exactly
-- @Reference.reachabilityFence(ref)@: the reference stays a stack
-- root until the call executes in program order, which is the reachability
-- fence at the safepoint, and the helper never runs user code and
-- never throws. The call returns void, so the producer leaves an
-- empty stack for the @[]@ physical result. The @State#@ argument
-- emits no lane and must be the erased token ('primStateToken').
--
-- Note [Eager blackholing and noDuplicate#]
-- Native stg_noDuplicatezh calls threadPaused to discover duplicate
-- work on *lazy* update frames. It suspends the losing computation
-- when another thread has already claimed a shared updatee. There is
-- no unconditional handshake with a second thread.
--
-- The production RTS already excludes the loser at entry. Thunk.enter
-- claims an unevaluated cell before the body runs (CAS with multiple
-- carriers, plain store only under the single-carrier switch point).
-- A contender parks on the owner. Suspended ApStack entry also claims
-- before restoring frames. Owner death can allow a subsequent retry
-- after unwind, as in native GHC. Single-entry closures rely on GHC's
-- single-use guarantee and have no update frame on either backend.
-- Thus no extra instructions are needed at this sequencing point.
-- Revisit this lowering before introducing any lazy blackholing path.

-- | Lower @touch#@ and @noDuplicate#@ at the erased state boundary.
-- 'Nothing' means the name is outside the family; 'Just' of a
-- refusal covers every malformed in-family shape (result reps,
-- arity, object shape, state token). On success the instructions
-- leave an empty stack (the @[]@ physical result).
lowerTouchOps :: MCtx -> LEnv -> String -> [MstgArg] -> [String]
              -> Maybe (GenM [COp])
lowerTouchOps ctx env name args reps
  | name == "touch#" = Just $ do
      _ <- liftEither (if reps == [] then Right ()
        else Left ("production-rts: touch# declares result reps "
          ++ show reps ++ ", want [] (" ++ closureCoverage ++ ")"))
      case args of
        [objArg@(MVarArg _), tokArg] | primStateToken env tokArg -> do
          objOps <- lowerRArg ctx env objArg
          pure (objOps ++ [CInvokeStatic "ghcjvm/rts/Thunk" "touch"
            "(Ljava/lang/Object;)V"])
        _ -> refuseGen ("touch# arity/state: want [object, State#] with "
          ++ "the erased state token, saw " ++ show (length args)
          ++ " args (" ++ closureCoverage ++ ")")
  | name == "noDuplicate#" = Just $ case args of
      [tok] | null reps, primStateToken env tok -> pure []
      _ -> refuseGen "noDuplicate# requires one State# token and no physical result"
  | otherwise = Nothing

-- Note [Etc trace primops in the production kernel]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The family is @traceEvent#@ \/ @traceMarker#@ (@Addr# -> State# ->
-- State#@) and @traceBinaryEvent#@ (@Addr# -> Int# -> State# ->
-- State#@), physical result reps @[]@ with the void state lane
-- filtered. Each row mirrors Java @EtcTraceFamily@ instruction for
-- instruction: load the fiber at local 1, load the address reference
-- ('lowerRArg': a word, void, or unbound lane refuses there), narrow
-- it with @checkcast ghcjvm\/rts\/Addr@, (binary only) push the length
-- on the word lane ('lowerWArg'), and one
-- @invokestatic ghcjvm\/rts\/TraceSink.traceEvent@ (resp.
-- @traceMarker@, @traceBinaryEvent@) @void@ call, leaving the empty
-- stack for the @[]@ result. No resume install, no return: nothing
-- parks and nothing is control-effect.
--
-- The enabled gate and the address-profile gate stay inside the RTS
-- entry, exactly as in the Java emitter, which also emits the call
-- unconditionally: @TraceSink@ first checks its volatile @enabled@
-- flag (set host-side from the @-l@ eventlog flag plumbing; no
-- @RtsFlags@ label is read or changed here) and returns without any
-- @Addr@ contact while disabled -- the native
-- @eventlog_enabled && TRACE_user@ guard -- and while enabled its
-- profile switch scans STATIC and NATIVE addresses and refuses PURE
-- and MANAGED ones. There is therefore no emitter-side trace or
-- profile test to replicate, and none is added: bypassing the call
-- when a compile-time flag looked off would desynchronize the sink
-- from a runtime toggle.
--
-- Pinned corpus (@demo-bootlib\/docs@ probe22): @traceEvent#@ and
-- @traceMarker#@ each occur once in @GHC.Internal.Debug.Trace@ (the
-- @lvl@ \/ @lvl1@ closures), as a multi-alt scrutinee over an
-- @addr@-reps alt binder @p@ plus the @void#@ token, @result_reps
-- []@; @traceBinaryEvent#@ has no pinned-corpus occurrence and
-- follows the same Java emitter shape. The trailing @State#@ emits
-- no lane and must be the erased token ('primStateToken').

-- | Lower @traceEvent#@, @traceMarker#@, and @traceBinaryEvent#@.
-- 'Nothing' means the name is outside the family; 'Just' of a
-- refusal covers every malformed in-family shape (result reps,
-- arity, state token, address lane). On success the instructions
-- leave an empty stack (the @[]@ physical result).
lowerTraceOps :: MCtx -> LEnv -> String -> [MstgArg] -> [String]
              -> Maybe (GenM [COp])
lowerTraceOps ctx env name args reps
  | name `elem` ["traceEvent#", "traceMarker#"] = Just $ do
      _ <- wantRes
      case args of
        [msgArg, stArg] | primStateToken env stArg -> do
          msgOps <- addrVar msgArg
          pure ([CLoadRef 1] ++ msgOps
            ++ [ CCheckCast "ghcjvm/rts/Addr"
               , CInvokeStatic "ghcjvm/rts/TraceSink" meth
                   "(Lghcjvm/rts/Fiber;Lghcjvm/rts/Addr;)V" ])
        _ -> refuseArity (2 :: Int) "[Addr#, State#]"
  | name == "traceBinaryEvent#" = Just $ do
      _ <- wantRes
      case args of
        [msgArg, lenArg, stArg] | primStateToken env stArg -> do
          msgOps <- addrVar msgArg
          lenOps <- lowerWArg ctx env lenArg
          pure ([CLoadRef 1] ++ msgOps
            ++ [ CCheckCast "ghcjvm/rts/Addr" ]
            ++ lenOps
            ++ [ CInvokeStatic "ghcjvm/rts/TraceSink" "traceBinaryEvent"
                   "(Lghcjvm/rts/Fiber;Lghcjvm/rts/Addr;J)V" ])
        _ -> refuseArity (3 :: Int) "[Addr#, Int#, State#]"
  | otherwise = Nothing
  where
    meth
      | name == "traceMarker#" = "traceMarker"
      | otherwise = "traceEvent"
    wantRes
      | reps == [] = pure ()
      | otherwise = liftEither (Left ("trace " ++ name ++ " result reps "
          ++ show reps ++ ", want [] (state-only, void filtered)"))
    addrVar arg@(MVarArg _) = lowerRArg ctx env arg
    addrVar _ = refuseGen ("trace " ++ name
      ++ " address argument must be a variable")
    refuseArity want shape = refuseGen ("trace " ++ name
      ++ " arity/state: want " ++ show want ++ " " ++ shape
      ++ " with the erased state token last, saw " ++ show (length args))

-- | Boot-closure panic primcalls: the exact @MPrimCall stg_paniczh@\/
-- @stg_absentErrorzh@ operations of @GHC.Internal.Prim.Panic@,
-- mirroring Java @Admission.panicPrimcall@ and
-- @Codegen.emitPanicPrimcall@ exactly: unit @ghc-internal@, two
-- arguments (an @addr@-lane message plus the zero-width void state
-- token), and an empty result-rep list. The message value is loaded
-- on the fiber, cast to @ghcjvm.rts.Addr@, and passed with the fiber
-- itself to the synchronous @CStringOps.panic@\/
-- @absentError@ leg @([Lghcjvm/rts/Fiber;Lghcjvm/rts/Addr;)I@, which
-- decodes the NUL-terminated message from the address, faults the
-- fiber with it, and returns @Abi.FAULT@ (9). This helper is
-- terminal, never a value: the FAULT status returns immediately
-- (@dup@, compare against 9, @ireturn@, the Java
-- @emitPanicPrimcall@ dispatch), so in an @MMultiAlt@ scrutinee the
-- single data alternative's body is dead and no result lane is ever
-- delivered. Propagate the RTS status directly to the dispatcher. Name outside the
-- family is 'Nothing'; every malformed in-family shape (wrong unit,
-- arity, result reps, message lane, or state token) refuses
-- fail-closed. The message lane is admitted only on exact @addr@
-- evidence -- a formal recorded @addr@ in 'leFormalReps' or a planned
-- @SlotAddr@ static (the pinned @errmsg@ formal and @lvl@ static
-- shapes) -- and the token lane only on zero-width evidence (an
-- erased local 'LVoid', the pinned @void#@\/@(# #)@\/@MkSolo#@
-- globals, the pinned @realWorld#@ external, or an external row
-- with empty\/void reps, mirroring Java @zeroWidthArg@): anything
-- else refuses rather than guessing a lane.
lowerPanicCall :: MCtx -> LEnv -> MstgOp -> [MstgArg] -> [MstgRep]
               -> Maybe (GenM [COp])
lowerPanicCall ctx env op args reps = case op of
  MPrimCall label unit
    | label `elem` ["stg_paniczh", "stg_absentErrorzh"] ->
        Just (lowerPanic label unit)
  _ -> Nothing
  where
    lowerPanic label unit = do
      _ <- liftEither (if unit == "ghc-internal" then Right ()
        else Left ("production-rts: " ++ label ++ " unit " ++ unit
          ++ " is not ghc-internal (" ++ closureCoverage ++ ")"))
      _ <- liftEither (if reps == [] then Right ()
        else Left ("production-rts: " ++ label ++ " declares result reps "
          ++ show reps ++ ", want [] (" ++ closureCoverage ++ ")"))
      case args of
        [msgArg, tokArg] -> do
          _ <- liftEither (if addrEvidenced msgArg then Right ()
            else Left ("production-rts: " ++ label
              ++ " message argument is not an addr lane ("
              ++ closureCoverage ++ ")"))
          _ <- liftEither (if tokenEvidenced tokArg then Right ()
            else Left ("production-rts: " ++ label
              ++ " second argument is not the zero-width state token ("
              ++ closureCoverage ++ ")"))
          msgOps <- lowerRArg ctx env msgArg
          let meth = if label == "stg_paniczh" then "panic" else "absentError"
          GenM (\st -> Right
            ( [CLoadRef 1] ++ msgOps
              ++ [ CCheckCast "ghcjvm/rts/Addr"
                 , CInvokeStatic "ghcjvm/rts/CStringOps" meth
                     "(Lghcjvm/rts/Fiber;Lghcjvm/rts/Addr;)I"
                 , CIReturn ]
            , st))
        _ -> refuseGen (label ++ " arity: want 2, saw "
          ++ show (length args) ++ " (" ++ closureCoverage ++ ")")
    addrEvidenced (MVarArg ident)
      | lookup (locKey ident) (leFormalReps env) == Just "addr" = True
      | Just slot <- lookupStaticSlot ctx ident = ssKind slot == SlotAddr
      | otherwise = False
    addrEvidenced _ = False
    tokenEvidenced arg
      | primStateToken env arg = True
      | otherwise = case arg of
          MVarArg ident -> any (extTokenMatches ident) (mcExts ctx)
          _ -> False
    extTokenMatches ident (MstgExternal eid _ _ _ ereps _) =
      eid == ident
        && (ereps == Just [] || ereps == Just [MstgRep "void"])

-- GHC.Internal.Bignum.BigNat and other pinned modules pass realWorld#
-- directly to stateful primops. Keep this recognition separate from
-- erasure of ordinary application arguments.
primStateToken :: LEnv -> MstgArg -> Bool
primStateToken env arg = argIsStateToken env arg || arg == MVarArg realWorldToken

-- See Note [Erased globals in local methods].
realWorldToken :: MstgIdent
realWorldToken = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Prim")
  "v" "realWorld#" Nothing Nothing

coercionToken :: MstgIdent
coercionToken = realWorldToken { miName = "coercionToken#" }

proxyHash :: MstgIdent
proxyHash = realWorldToken { miName = "proxy#" }

-- Note [Evidence for erased call arguments]
-- Pinned GHC can pass realWorld# or coercionToken# directly to an
-- ordinary function. Require the release adapter's zero-width external
-- declaration as well as the exact wired identity. This is not a license
-- to use a coercion as a State# token at an effectful primop.
voidFormalArg :: MCtx -> LEnv -> MstgArg -> Bool
voidFormalArg ctx env arg = argIsStateToken env arg || case arg of
  MVarArg v -> externalVoidGlobal ctx v
  _ -> False

-- | Zero-width external evidence for the exact @realWorld@#\\/
-- @coercionToken@# identities: precisely one declared external row,
-- arity 0, with reps @[]@ or @[void]@. Factored out of
-- 'voidFormalArg' (whose verdict is unchanged) so the value-position
-- path below can demand the same evidence without widening it.
externalVoidGlobal :: MCtx -> MstgIdent -> Bool
externalVoidGlobal ctx v
  | v == realWorldToken || v == coercionToken =
      case [(arity, rs) | MstgExternal e arity _ _ rs _ <- mcExts ctx, e == v] of
        [(0, Just [])] -> True
        [(0, Just [MstgRep "void"])] -> True
        _ -> False
  | otherwise = False

-- Note [Erased coercionToken# in value position]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The pinned 207-module corpus contains exactly three zero-argument
-- applications of a zero-width external in value position, all of
-- them @coercionToken@# (external reps @[]@, arity 0): the
-- @coercible_sel@\\/@eq_sel@\\/@heq_sel@ selectors in
-- @GHC.Internal.Types@, whose single-alternative case arms return
-- the token as the whole (empty-reps) result. The JSTG adapter
-- collapses a zero-argument application to a bare @MVar@, so the
-- shape reaching lowering is @MVar coercionToken@# (or, from the
-- pipeline's nullary-top rewrite, @MApp coercionToken@# @[]@) in a
-- @ResTuple []@ result position -- never a void-formal actual, so
-- 'voidFormalArg' is not consulted and the variable previously
-- refused as unbound. No other zero-width global occurs in value
-- position in the corpus (@realWorld@# and @void@# included), so
-- the family admitted here is exactly @coercionToken@# with the
-- same exact-identity-plus-zero-width-external evidence
-- 'voidFormalArg' demands; every other global keeps its fail-closed
-- refusal. Delivery is the empty-result return the tuple and
-- state-primop paths already emit (@CPushInt 2@, @CIReturn@ --
-- @Abi.RETURN@ over an empty operand stack): the token carries no
-- register in any lane. A non-empty application, or any non-empty
-- result shape (@ResW@\\/@ResR@\\/@ResForward@ included), is a
-- malformed in-family shape and refuses fail-closed.
erasedCoercionValue :: MCtx -> MstgIdent -> Bool
erasedCoercionValue ctx ident =
  ident == coercionToken && externalVoidGlobal ctx ident

-- | Tail delivery of the erased @coercionToken@# value (see Note
-- [Erased coercionToken# in value position]).
erasedCoercionTail :: MCtx -> MstgIdent -> [MstgArg] -> ResShape -> GenM [COp]
erasedCoercionTail _ _ args res
  | not (null args) = refuseGen ("erased coercionToken# applied to "
      ++ show (length args) ++ " argument(s): want a zero-argument "
      ++ "application")
  | res == ResTuple [] = GenM (\st -> Right ([CPushInt 2, CIReturn], st))
  | otherwise = refuseGen ("erased coercionToken# in non-void result "
      ++ "position " ++ show res)

-- Note [Erased proxy# in value position]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- GHC's wired-in @proxyHashId@ (@GHC.Types.Id.Make@) has type
-- @forall {k} (a:k). Proxy# k a@: both arguments are types, so the
-- genuine value arity is zero and the result @Proxy# k a@ is
-- zero-width (no constructors, no lanes). It is not a primop in the
-- pinned corpus: a survey of the pinned 207 JSTG documents finds
-- exactly one occurrence, in @containers-0.8:Data.Map.Internal@
-- @$wbogus@, whose body is the zero-argument application
-- @proxy#@ (closure @type_reps []@, one void formal) with external
-- row arity 0, reps @[]@, @lf "absent"@; the adapter reaches
-- lowering as a bare @MVar proxyHash@ or a nullary @MApp proxyHash
-- []@ in a @ResTuple []@ result position, never as an @MOp@, so no
-- primop-family helper can deliver it. The family admitted here is
-- therefore exactly @proxyHash@ with the same
-- exact-identity-plus-zero-width-external evidence
-- 'externalVoidGlobal' demands (precisely one external row, arity
-- 0, reps @[]@ or @[void]@), checked only when no lexical binder
-- shadows the global; delivery is the identical empty-result
-- return (@CPushInt 2@, @CIReturn@), materializing no dummy value
-- and preserving the genuine zero arity. A non-empty application
-- or any non-empty result shape is a malformed in-family shape and
-- refuses fail-closed; @proxyHash@ is deliberately not admitted by
-- 'voidFormalArg' (a @Proxy#@ is not a @State#@ token).
externalProxyGlobal :: MCtx -> MstgIdent -> Bool
externalProxyGlobal ctx v
  | v == proxyHash =
      case [(arity, rs) | MstgExternal e arity _ _ rs _ <- mcExts ctx, e == v] of
        [(0, Just [])] -> True
        [(0, Just [MstgRep "void"])] -> True
        _ -> False
  | otherwise = False

erasedProxyValue :: MCtx -> MstgIdent -> Bool
erasedProxyValue ctx ident =
  ident == proxyHash && externalProxyGlobal ctx ident

-- | Tail delivery of the erased @proxy@# value (see Note
-- [Erased proxy# in value position]).
erasedProxyTail :: MCtx -> MstgIdent -> [MstgArg] -> ResShape -> GenM [COp]
erasedProxyTail _ _ args res
  | not (null args) = refuseGen ("erased proxy# applied to "
      ++ show (length args) ++ " argument(s): want a zero-argument "
      ++ "application")
  | res == ResTuple [] = GenM (\st -> Right ([CPushInt 2, CIReturn], st))
  | otherwise = refuseGen ("erased proxy# in non-void result "
      ++ "position " ++ show res)

voidTokens :: [MstgIdent]
voidTokens =
  [ MstgIdent (Just "ghc-internal") (Just m) ns name Nothing Nothing
  | (m, ns, name) <- [ ("GHC.Internal.Prim", "v", "void#")
                     , ("GHC.Internal.Types", "v", "(##)")
                     , ("GHC.Internal.Types", "d", "MkSolo#") ] ]

-- | Heap-box pointer-equality primcall: the exact
-- @MPrimCall reallyUnsafePtrEqualityUpToTag@ (no @#@) of
-- @GHC.Internal.Heap.Closures.areBoxesEqual@ (pinned JSTG:
-- @Box a -> Box b -> Bool@ case-runs the primcall over the two
-- @lifted@ box contents with @result_reps [int]@, then compares the
-- @Int#@ against @0@ for @False@), mirroring Java
-- @Admission.heapClosuresPrimcall@ + @Codegen.emitHeapClosuresPrimcall@
-- exactly: unit @ghc-internal@, two boxed (@lifted@\/@unlifted@)
-- operands, result exactly @[int]@. The operands ride the fiber
-- (@CLoadRef 1@) plus the two reference lanes into the approved
-- status wrapper @ghcjvm.rts.HeapClosureOps.areBoxesEqual@
-- @(Fiber,Object,Object)I@ -- never the @ClosurePtrOps@ @#@ twin --
-- which stores the @1@\/@0@ reference-identity verdict in @f.w[0]@
-- (nothing is entered, forced, or unwrapped; Java @null@ compares
-- identical only to itself) and returns a status. Real status fault
-- handling is the Java dispatch verbatim: @dup@, compare against
-- @Abi.FAULT@ (9), @ireturn@ the status on fault, else @pop@ the
-- status and load @f.w[0]@, leaving one long on the stack. Name
-- outside the family is 'Nothing' (in particular the @MPrimOp@
-- @reallyUnsafePtrEqualityUpToTag#@ spelling stays with
-- 'lowerPointerEq', and no @MPrimOp@ is invented for this primcall);
-- every malformed in-family shape (wrong unit, arity, result reps,
-- or operand lane) refuses fail-closed. Operands must be
-- boxed-reference variables: literals refuse (each boxing would mint
-- a fresh identity), word\/void\/@addr@-formal variables refuse, and
-- closed-function operands refuse (a fresh @Pap@ per mention would
-- forge unequal identities for one function value), mirroring
-- 'lowerPointerEq'.
lowerHeapBoxCall :: MCtx -> LEnv -> MstgOp -> [MstgArg] -> [MstgRep]
               -> Maybe (GenM [COp])
lowerHeapBoxCall ctx env op args reps = case op of
  MPrimCall label unit
    | label == "reallyUnsafePtrEqualityUpToTag" ->
        Just (lowerHeapBox label unit)
  _ -> Nothing
  where
    lowerHeapBox label unit = do
      _ <- liftEither (if unit == "ghc-internal" then Right ()
        else Left ("production-rts: " ++ label ++ " unit " ++ unit
          ++ " is not ghc-internal (" ++ closureCoverage ++ ")"))
      _ <- liftEither (if reps == [MstgRep "int"] then Right ()
        else Left ("production-rts: " ++ label ++ " declares result reps "
          ++ show reps ++ ", want [int] (" ++ closureCoverage ++ ")"))
      case args of
        [aArg, bArg] -> do
          aOps <- heapBoxOperand aArg
          bOps <- heapBoxOperand bArg
          status <- freshSlot SInt
          lOk <- freshLabel "hbok"
          GenM (\st -> Right
            ( [CLoadRef 1] ++ aOps ++ bOps
              ++ [ CInvokeStatic "ghcjvm/rts/HeapClosureOps" "areBoxesEqual"
                     "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)I"
                 , CStoreInt status, CLoadInt status, CPushInt 9, CIfCmpNe lOk
                 , CLoadInt status, CIReturn, CLabel lOk
                 , CLoadRef 1, CGetField "ghcjvm/rts/Fiber" "w" "[J"
                 , CPushInt 0, CALoadW ]
            , st))
        _ -> refuseGen (label ++ " arity: want 2, saw "
          ++ show (length args) ++ " (" ++ closureCoverage ++ ")")
    heapBoxOperand arg = case arg of
      MVarArg ident
        | Just actual <- lookup (locKey ident) (leFormalReps env)
          , actual `notElem` ["lifted", "unlifted"] -> refuseGen
            ("reallyUnsafePtrEqualityUpToTag operand " ++ miName ident
              ++ " is a " ++ actual ++ " lane, want lifted/unlifted ("
              ++ closureCoverage ++ ")")
        | Just (LFun _) <- lookup (locKey ident) (leLocs env) -> refuseGen
            ("reallyUnsafePtrEqualityUpToTag operand " ++ miName ident
              ++ " is a closed function value (" ++ closureCoverage ++ ")")
        | Just _ <- lookup (locKey ident) (leLocs env) ->
            lowerRArg ctx env arg
        | Just slot <- lookupStaticSlot ctx ident
          , ssKind slot == SlotAddr -> refuseGen
            ("reallyUnsafePtrEqualityUpToTag operand " ++ miName ident
              ++ " is an addr static, want lifted/unlifted ("
              ++ closureCoverage ++ ")")
        | Just _ <- lookupStaticSlot ctx ident -> lowerRArg ctx env arg
        | otherwise -> refuseGen
            ("reallyUnsafePtrEqualityUpToTag operand " ++ miName ident
              ++ " is unbound (" ++ closureCoverage ++ ")")
      _ -> refuseGen
        ("reallyUnsafePtrEqualityUpToTag operand is not a boxed "
          ++ "reference variable (" ++ closureCoverage ++ ")")

-- Note [Other-thread allocation counter read is a primcall word leg]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Family: exactly @stg_getOtherThreadAllocationCounterzh@
-- (@MPrimCall@ under unit @ghc-internal@; pinned
-- @GHC.Internal.AllocationLimitHandler@ foreign-prim declaration
-- @ThreadId# -> State# RealWorld -> (# State# RealWorld, Int64# #)@,
-- i.e. JSTG args @[unlifted, void#]@ with void-filtered result reps
-- @[int64]@). The production RTS leg is
-- @ghcjvm\/rts\/AllocationCounterOps.readOther(Fiber;Object)J@: the
-- running fiber rides slot 1, the @ThreadId#@ carrier rides the
-- reference lane opaquely from a variable -- no @checkcast@, exactly
-- as the setter leg in 'lowerOtherThread' -- and the raw signed
-- Int64 byte value (flushing the nursery buffer first iff the
-- target is the running fiber, inside the RTS) is left as the single
-- long on the stack for the @MOp@ wiring, which owns the strict
-- result check and the tail\\/multi\\/single-word delivery. An
-- unresolvable carrier makes @readOther@ throw
-- @IllegalStateException REFUSED@; the @COp@ tier carries no
-- exception table, so that refusal propagates like the synchronous
-- RTS throws of the stack-decode primcalls (see Note [Stack-decode
-- metadata primcalls are terminal transfers]) rather than being
-- caught and re-encoded here. The trailing @State#@ must be the
-- erased token ('primStateToken'); unit, arity, result-rep and
-- carrier-shape mismatches refuse fail-closed. The @MPrimOp@
-- spelling of the same name stays outside the family ('Nothing'),
-- mirroring 'lowerHeapBoxCall'.
--
-- | Lower the other-thread allocation-counter getter primcall.
-- 'Nothing' means the op is outside the family above; a malformed
-- in-family call is @Just (refuseGen ...)@. On success the
-- instructions leave a single long for the @[int64]@ result.
lowerCounterPrimCall :: MCtx -> LEnv -> MstgOp -> [MstgArg] -> [MstgRep]
                     -> Maybe (GenM [COp])
lowerCounterPrimCall ctx env op args reps = case op of
  MPrimCall label unit
    | label == "stg_getOtherThreadAllocationCounterzh" ->
        Just (lowerGetOther label unit)
  _ -> Nothing
  where
    physical = filter (not . isVoidRep) (map repSpelling reps)
    lowerGetOther label unit = do
      _ <- liftEither (if unit == "ghc-internal" then Right ()
        else Left ("production-rts: " ++ label ++ " unit " ++ unit
          ++ " is not ghc-internal (" ++ closureCoverage ++ ")"))
      _ <- liftEither (if physical == ["int64"] then Right ()
        else Left ("production-rts: " ++ label ++ " declares result reps "
          ++ show reps ++ ", want [int64] (" ++ closureCoverage ++ ")"))
      case args of
        [tidArg@(MVarArg _), stArg] -> do
          _ <- if primStateToken env stArg then pure ()
            else refuseGen (label
              ++ " state argument is not the erased State# token ("
              ++ closureCoverage ++ ")")
          tidOps <- lowerRArg ctx env tidArg
          pure ([CLoadRef 1] ++ tidOps
            ++ [ CInvokeStatic "ghcjvm/rts/AllocationCounterOps" "readOther"
                   "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)J" ])
        [_, _] -> refuseGen (label
          ++ " ThreadId# argument must be a variable ("
          ++ closureCoverage ++ ")")
        _ -> refuseGen (label ++ " arity: want 2 ([ThreadId#, State#]), saw "
          ++ show (length args) ++ " (" ++ closureCoverage ++ ")")

-- Note [Thread allocation counters and limits are terminal transfers]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Family (exact names, terminal incl CIReturn): @setThreadAllocationCounter#@
-- (@MPrimOp@, @[Int64#, State#] -> State#@, pinned result reps @[]@),
-- @stg_getThreadAllocationCounterzh@ (@MPrimCall@ under unit
-- @ghc-internal@, @[State#] -> [Int64#]@), and the @ccall unsafe static@
-- foreigns @rts_disableThreadAllocationLimit@ \/
-- @rts_enableThreadAllocationLimit@ (@[ThreadId#, State#] -> []@); all
-- observed in the pinned 207 corpus (@GHC.Internal.Conc.Sync@ stages the
-- setter over @[int64, void#]@ with @result_reps []@, the getter as a
-- primcall over @[void#]@ with @[int64]@, and each limit foreign over
-- @[unlifted, void#]@ with @[]@).
--
-- The signed Int64 byte value rides the long lane in both directions
-- (widened literals\/variables via 'lowerWArg'; the counter counts
-- downward bytes with two's-complement wrap inside the RTS). The
-- running fiber is local slot 1 (@CLoadRef 1@; never the Java carrier
-- thread, INV-RTS-001). @setCurrent(Fiber;J)I@ zeroes the nursery
-- buffer and stores the raw value, returning an @Abi@ status: FAULT (9)
-- returns that status immediately, RETURN (2) is delivered as the
-- terminal @CPushInt 2, CIReturn@ (the Java @AllocationCounterFamily@
-- dispatch verbatim). @readCurrent(Fiber)J@ mirrors the native getter
-- (@allocCounter - unchargedAllocBytes@ nursery offset, inside the
-- RTS); the single long is spilled and staged into @Fiber.w[0]@, then
-- the terminal return -- the 'lowerThreadMulti' register discipline.
-- The limit toggles have no dedicated direct RTS leg: the exact Java
-- route is the @MallocOps.invokeForeign@ pre-plan intercept (enable
-- invalidates single-fiber-unbounded speculation first, then arms the
-- carrier-resolved fiber -- @ThreadId#@ holder or @Fiber@ itself --
-- refusing an unresolvable carrier loudly; disable disarms likewise),
-- so the carrier rides a one-element @Object[]@ with the exact boxed
-- signature @unlifted->void@ and the boxed @Object@ answer is popped
-- before the terminal return. Result is empty stack for the setter and
-- both toggles, @w[0]@ staged for the getter. Void is filtered from
-- the declared reps before comparison, mirroring 'statePrimop'; arity,
-- state-token, lane, unit\/conv\/safety\/function-flag mismatches all
-- refuse fail-closed.
--
-- | Lower one thread allocation-counter\/limit op as a terminal
-- transfer (see Note [Thread allocation counters and limits are
-- terminal transfers]). 'Nothing' means the op is outside the family;
-- a malformed in-family call is @Just (refuseGen ...@).
lowerThreadCounters :: MCtx -> LEnv -> MstgOp -> [MstgArg] -> [MstgRep]
                    -> Maybe (GenM [COp])
lowerThreadCounters ctx env op args reps = case op of
  MPrimOp "setThreadAllocationCounter#" -> Just lowerSet
  MPrimCall "stg_getThreadAllocationCounterzh" unit -> Just (lowerGet unit)
  MForeignStatic conv safety label isFn
    | label `elem` limitLabels -> Just (lowerLimit conv safety label isFn)
  _ -> Nothing
  where
    name = case op of
      MPrimOp n -> n
      MPrimCall n _ -> n
      MForeignStatic _ _ n _ -> n
      MForeignDynamic _ _ -> ""
    limitLabels = [ "rts_disableThreadAllocationLimit"
                  , "rts_enableThreadAllocationLimit" ]
    physical = filter (not . isVoidRep) (map repSpelling reps)
    checkRes want
      | physical == want = pure ()
      | otherwise = refuseGen ("thread-counters " ++ name ++ " result reps "
          ++ show physical ++ ": want " ++ show want)
    checkState stArg
      | primStateToken env stArg = pure ()
      | otherwise = refuseGen ("thread-counters " ++ name
          ++ " state argument is not the erased State# token")
    refuseArity want = refuseGen ("thread-counters " ++ name ++ " arity: "
      ++ want ++ ", saw " ++ show (length args) ++ " args")
    lowerSet = do
      _ <- checkRes []
      case args of
        [vArg, stArg] -> do
          _ <- checkState stArg
          vOps <- lowerWArg ctx env vArg
          status <- freshSlot SInt
          lOk <- freshLabel "allocsetok"
          pure ([CLoadRef 1] ++ vOps
            ++ [ CInvokeStatic "ghcjvm/rts/AllocationCounterOps" "setCurrent"
                   "(Lghcjvm/rts/Fiber;J)I"
               , CStoreInt status, CLoadInt status, CPushInt 9
               , CIfCmpNe lOk, CLoadInt status, CIReturn, CLabel lOk
               , CPushInt 2, CIReturn ])
        _ -> refuseArity "want 2 ([Int64#, State#])"
    lowerGet unit = do
      _ <- liftEither (if unit == "ghc-internal" then Right ()
        else Left ("production-rts: " ++ name ++ " unit " ++ unit
          ++ " is not ghc-internal (" ++ closureCoverage ++ ")"))
      _ <- checkRes ["int64"]
      case args of
        [stArg] -> do
          _ <- checkState stArg
          slot <- freshSlot SLong
          pure [ CLoadRef 1
               , CInvokeStatic "ghcjvm/rts/AllocationCounterOps" "readCurrent"
                   "(Lghcjvm/rts/Fiber;)J"
               , CStoreLong slot
               , CLoadRef 1, CGetField "ghcjvm/rts/Fiber" "w" "[J"
               , CPushInt 0, CLoadLong slot, CAStoreW
               , CPushInt 2, CIReturn ]
        _ -> refuseArity "want 1 ([State#])"
    lowerLimit conv safety label isFn = do
      _ <- liftEither (if conv == "ccall" && safety == "unsafe" && isFn
          then Right ()
          else Left ("production-rts: " ++ label
            ++ " is not a ccall unsafe static function ("
            ++ closureCoverage ++ ")"))
      _ <- checkRes []
      case args of
        [tidArg@(MVarArg _), stArg] -> do
          _ <- checkState stArg
          tidOps <- lowerRArg ctx env tidArg
          pure ([ CPushString label, CPushString "unlifted->void"
                , CPushInt 1, CNewRefArray "java/lang/Object"
                , CDup, CPushInt 0 ] ++ tidOps
            ++ [ CAStoreR
               , CInvokeStatic "ghcjvm/rts/MallocOps" "invokeForeign"
                   "(Ljava/lang/String;Ljava/lang/String;[Ljava/lang/Object;)Ljava/lang/Object;"
               , CPop, CPushInt 2, CIReturn ])
        [_, _] -> refuseGen ("thread-counters " ++ label
          ++ " ThreadId# argument must be a variable")
        _ -> refuseArity "want 2 ([ThreadId#, State#])"

-- Note [Hscore open-flag constants are terminal transfers]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Family (exact names, terminal incl CIReturn):
-- @__hscore_o_excl@, @__hscore_o_trunc@ and @__hscore_o_binary@
-- (@MForeignStatic@, @ccall unsafe static@, @[State#] -> [int32]@;
-- pinned 207 corpus @GHC.Internal.System.Posix.Internals@
-- @o_EXCL@\/@o_TRUNC@\/@o_BINARY@ and @GHC.Internal.System.IO@
-- @openBinaryTempFile5@, probe22 FAILs 61\/97\/100\/101). These are
-- the three @__hscore_o_*@ nullary consts with no @PosixFdOps@
-- method leg ('foreignStat' covers the other seven corpus flags
-- synchronously); Java @Admission.openDirConst@ \/ @Codegen@
-- @emitOpenDirConst@ admit exactly these labels on exactly the
-- @ccall unsafe static (void#) -> int32@ shape, reading the
-- host-resolved @PosixOpenFlags@ field with @i2l@. The public
-- @PosixOpenFlags.oExcl()\/oTrunc()\/oBinary()@ legs now supply the
-- same host ABI value (fail-closed class init on an unsupported
-- OS, never an invented constant); the C @int@ answer is widened
-- @i2l@, spilled, and staged into @Fiber.w[0]@ before the terminal
-- @CPushInt 2, CIReturn@ -- the 'lowerThreadCounters' register
-- discipline. Every other @__hscore_o_*@ label (including
-- @__hscore_o_sync@\/@__hscore_o_dsync@, which no pinned import
-- declares) is outside the family: 'Nothing' here.
--
-- | Lower one @__hscore_o_*@ open-flag constant as a terminal
-- transfer (see Note [Hscore open-flag constants are terminal
-- transfers]). 'Nothing' means the op is outside the family; a
-- malformed in-family call is @Just (refuseGen ...@).
lowerHscoreFlags :: MCtx -> LEnv -> MstgOp -> [MstgArg] -> [MstgRep]
                 -> Maybe (GenM [COp])
lowerHscoreFlags _ctx env op args reps = case op of
  MForeignStatic conv safety label isFn
    | Just meth <- lookup label flagMethods -> Just (lowerFlag conv safety label isFn meth)
  _ -> Nothing
  where
    flagMethods =
      [ ("__hscore_o_excl", "oExcl")
      , ("__hscore_o_trunc", "oTrunc")
      , ("__hscore_o_binary", "oBinary")
      ]
    physical = filter (not . isVoidRep) (map repSpelling reps)
    lowerFlag conv safety label isFn meth = do
      _ <- liftEither (if conv == "ccall" && safety == "unsafe" && isFn
          then Right ()
          else Left ("production-rts: hscore-flags " ++ label
            ++ " is not a ccall unsafe static function ("
            ++ closureCoverage ++ ")"))
      _ <- if physical == ["int32"] then pure ()
        else refuseGen ("hscore-flags " ++ label ++ " result reps "
          ++ show physical ++ ": want [\"int32\"]")
      case args of
        [stArg]
          | primStateToken env stArg -> do
              slot <- freshSlot SLong
              pure [ CInvokeStatic "ghcjvm/rts/PosixOpenFlags" meth "()I"
                   , CI2L, CStoreLong slot
                   , CLoadRef 1, CGetField "ghcjvm/rts/Fiber" "w" "[J"
                   , CPushInt 0, CLoadLong slot, CAStoreW
                   , CPushInt 2, CIReturn ]
          | otherwise ->
              refuseGen ("hscore-flags " ++ label
                ++ " state argument is not the erased State# token")
        _ -> refuseGen ("hscore-flags " ++ label ++ " arity: "
          ++ "want 1 ([State#]), saw " ++ show (length args))

-- Note [Event-manager control fds are terminal transfers]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Family (exact names, terminal incl CIReturn, MForeignStatic,
-- ccall unsafe static, physical result reps []):
--
-- * setIOManagerControlFd: [word32 cap, int32 fd, State#] -> [] --
--   the real pinned shape (CUInt -> CInt -> IO () in
--   GHC.Internal.Event.Thread c_setIOManagerControlFd; corpus
--   $wstartIOManagerThread stages the variable cap and the -1 reset
--   literal, probe28 FAILs 11/70 for the old 2-arg refusal). Native
--   setIOManagerControlFd(uint32_t, int) in rts/IOManager.c stores
--   the fd in getCapability(cap_no)->iomgr->control_fd when
--   cap_no < getNumCapabilities() (unsigned) and warns otherwise.
--   The running fiber plus both operands (each long-lane via
--   lowerWArg, narrowed l2i as plain 32-bit cells) call
--   EventManagerStore.setIOManagerControlFd(Fiber, int, int), which
--   resolves the capability inside that fiber's own scheduler -- no
--   shared cell, no static registry -- and warns + stores nothing
--   for an illegal capability. fd = -1 resets the per-capability
--   cell to the absent sentinel. The old hosted 2-arg shape has
--   zero instances in the pinned 207 corpus, so it refuses on arity
--   here instead of silently dropping the capability; the legacy
--   Java (int)V overload remains only for the retiring Java leg.
-- * setIOManagerWakeupFd and setTimerManagerControlFd:
--   [int32 fd, State#] -> [] (corpus Event.Control / Event.Manager /
--   TimerManager, incl. the -1 cleanup literals). The fd rides
--   lowerWArg, narrows l2i, and calls the record-only
--   EventManagerStore cell (ioManagerWakeupFd /
--   timerManagerControlFd, each refusing an fd below the -1 absent
--   sentinel): the JVM scheduler never parks on a descriptor, so no
--   descriptor is re-pointed and no thread is woken, matching the
--   native store-only setters.
--
-- Every operand lane is checked exactly (cap word32, fd int32;
-- variable binder rep or number-literal type) before lowerWArg.
-- The terminal CPushInt 2, CIReturn leaves the empty stack the []
-- result demands -- the strict result check at the MOp callsites
-- (tail, multi and single-word alike) is the caller's. Wrong
-- conv/safety/function-flag, non-empty result reps, wrong arity,
-- wrong lane or a non-token state argument refuse fail-closed;
-- labels outside the family are 'Nothing' here.
--
-- | Lower one event-manager control-fd setter as a terminal
-- transfer (see Note [Event-manager control fds are terminal
-- transfers]). 'Nothing' means the op is outside the family; a
-- malformed in-family call is @Just (refuseGen ...@).
lowerManagerControl :: MCtx -> LEnv -> MstgOp -> [MstgArg] -> [MstgRep]
                    -> Maybe (GenM [COp])
lowerManagerControl ctx env op args reps = case op of
  MForeignStatic conv safety label isFn
    | label `elem` controlLabels -> Just (lowerControl conv safety label isFn)
  _ -> Nothing
  where
    controlLabels =
      [ "setIOManagerControlFd"
      , "setIOManagerWakeupFd"
      , "setTimerManagerControlFd"
      ]
    physical = filter (not . isVoidRep) (map repSpelling reps)
    lowerControl conv safety label isFn = do
      _ <- liftEither (if conv == "ccall" && safety == "unsafe" && isFn
          then Right ()
          else Left ("production-rts: manager-control " ++ label
            ++ " is not a ccall unsafe static function ("
            ++ closureCoverage ++ ")"))
      _ <- if physical == [] then pure ()
        else refuseGen ("manager-control " ++ label ++ " result reps "
          ++ show physical ++ ": want []")
      if label == "setIOManagerControlFd"
        then lowerIoControl
        else lowerPlainControl label
    lowerIoControl = case args of
      [capArg, fdArg, stArg]
        | primStateToken env stArg -> do
            _ <- checkWordLane "cap" ["word32"] capArg
            _ <- checkWordLane "fd" ["int32"] fdArg
            capOps <- lowerWArg ctx env capArg
            fdOps <- lowerWArg ctx env fdArg
            pure ([CLoadRef 1] ++ capOps ++ [CL2I] ++ fdOps ++ [CL2I
                 , CInvokeStatic "ghcjvm/rts/EventManagerStore"
                     "setIOManagerControlFd" "(Lghcjvm/rts/Fiber;II)V"
                 , CPushInt 2, CIReturn])
        | otherwise ->
            refuseGen ("manager-control setIOManagerControlFd"
              ++ " state argument is not the erased State# token")
      _ -> refuseGen ("manager-control setIOManagerControlFd arity: "
        ++ "want 3 ([word32, int32, State#]), saw " ++ show (length args))
    lowerPlainControl label = case args of
      [fdArg, stArg]
        | primStateToken env stArg -> do
            _ <- checkWordLane "fd" ["int32"] fdArg
            fdOps <- lowerWArg ctx env fdArg
            pure (fdOps ++ [ CL2I
                 , CInvokeStatic "ghcjvm/rts/EventManagerStore" label "(I)V"
                 , CPushInt 2, CIReturn ])
        | otherwise ->
            refuseGen ("manager-control " ++ label
              ++ " state argument is not the erased State# token")
      _ -> refuseGen ("manager-control " ++ label ++ " arity: "
        ++ "want 2 ([int32, State#]), saw " ++ show (length args))
    checkWordLane what want arg = case arg of
      MVarArg v -> case lookup (locKey v) (leFormalReps env) of
        Just actual | actual `notElem` want -> refuseGen
          ("manager-control " ++ what ++ " lane " ++ actual
            ++ ": want " ++ show want)
        _ -> pure ()
      MLitArg (NumberLit typ _)
        | typ `elem` want -> pure ()
        | otherwise -> refuseGen ("manager-control " ++ what
            ++ " literal lane " ++ typ ++ ": want " ++ show want)
      _ -> refuseGen ("manager-control " ++ what ++ " argument lane")

-- | Pinned tag-conversion primop names (exact GHC spellings). Both
-- @dataToTagSmall#@ spellings share one lowering: the JVM target has
-- no pointer tagging, so small and large differ only where pointer
-- tagging exists (Java @TagFamily.emitDataToTag@, DTW5).
tagPrimopName :: MstgOp -> Maybe String
tagPrimopName (MPrimOp name)
  | name `elem` ["dataToTagSmall#", "dataToTagLarge#", "tagToEnum#"] = Just name
tagPrimopName _ = Nothing

-- | Tail-position tag conversions, mirroring Java @TagFamily@ /
-- @TagToEnumFamily@ + @Codegen.emitTagToEnum@ exactly: stored
-- constructor tags (@Info.tag@, @Con.tag@) are one-based
-- (@dataConTag@); the @Int#@ seen by Haskell is zero-based, so
-- @dataToTag*@ yields @tag - 1@ and @tagToEnum# t@ selects the
-- constructor with stored tag @t + 1@, bounds-checked on the signed
-- 64-bit lane (a literal out-of-range tag still raises at runtime,
-- never a compile refusal). Every other shape refuses fail-closed.
lowerTagPrimop :: MCtx -> LEnv -> String -> [MstgArg] -> [MstgRep]
               -> Maybe MstgIdent -> ResShape -> GenM [COp]
lowerTagPrimop ctx env name args reps tycon res
  | name == "tagToEnum#" = lowerTagToEnum ctx env args reps tycon res
  | otherwise = lowerDataToTag ctx env name args reps tycon res

-- | @dataToTagSmall#@ \/ @dataToTagLarge#@: @a_levpoly -> Int#@
-- (Java @Primops@ Spec (1,1), arg @[LIFTED]@ representative but
-- rep-polymorphic, result @[INT]@). Force the sole reference
-- argument to WHNF through the established return-continuation +
-- @forceEnter@ route (the @lowerRefCase@ scrutinee pattern), then
-- read @(Con.info.tag) - 1@ in the continuation and deliver it as
-- the word result. A word-lane argument refuses in 'lowerRArg'; a
-- non-@Con@ WHNF faults like a case scrutinee. @result_tycon@ is
-- present exactly on @tagToEnum#@ (Java @Reader@ V6.6), so its
-- presence here refuses. The declared result reps must be exactly
-- @[int]@: Java @Reader@ requires the @result_reps@ field and
-- @Admission@\/@Primops@ Spec @[INT]@ refuse any other list,
-- including the absent\/empty one, so @[]@ never defaults here.
lowerDataToTag :: MCtx -> LEnv -> String -> [MstgArg] -> [MstgRep]
               -> Maybe MstgIdent -> ResShape -> GenM [COp]
lowerDataToTag ctx env name args reps tycon res = do
  _ <- liftEither (if res == ResW then Right ()
    else Left ("production-rts: " ++ name ++ " in reference position ("
      ++ closureCoverage ++ ")"))
  _ <- liftEither (case args of
    [_] -> Right ()
    _ -> Left ("production-rts: " ++ name ++ " arity: want 1, saw "
      ++ show (length args) ++ " (" ++ closureCoverage ++ ")"))
  _ <- liftEither (case tycon of
    Nothing -> Right ()
    Just _ -> Left ("production-rts: " ++ name
      ++ " carries a result tycon (" ++ closureCoverage ++ ")"))
  _ <- liftEither (if reps == [MstgRep "int"] then Right ()
    else Left ("production-rts: " ++ name ++ " declares a non-int result ("
      ++ closureCoverage ++ ")"))
  argOps <- case args of
    (a : _) -> lowerRArg ctx env a
    [] -> refuseGen ("production-rts: " ++ name ++ " arity ("
      ++ closureCoverage ++ ")")
  sSlot <- freshSlot SRef
  (prelude, _label) <- continuationPrelude ctx DemandWHNF "dtag" env $ \_envA -> do
    vSlot <- freshSlot SRef
    lOk <- freshLabel "dtc"
    let check =
          [ CLoadRef vSlot, CInstanceOf "ghcjvm/rts/Con", CIfNe lOk
          , CFault 1 (name ++ " on non-constructor"), CLabel lOk ]
        readTag =
          [ CLoadRef vSlot, CCheckCast "ghcjvm/rts/Con"
          , CGetField "ghcjvm/rts/Con" "info" "Lghcjvm/rts/Info;"
          , CGetField "ghcjvm/rts/Info" "tag" "I"
          , CI2L, CPushLong 1, CLSub ]
    GenM (\st -> Right (takeR0Store vSlot ++ check ++ deliverW readTag, st))
  forceOps <- forceEnter sSlot
  GenM (\st -> Right (argOps ++ [CStoreRef sSlot] ++ prelude ++ forceOps, st))

-- | @tagToEnum#@: @Int# -> a@ (Java @Primops@ Spec (1,1), arg
-- @[INT]@, result representative @[LIFTED]@ and never rep-poly).
-- Resolve the @MOp@ result tycon through the genuine tycon table
-- ('enumCtorsOf'), bounds-check the signed 64-bit tag, jump-table
-- to the nullary constructor with stored tag @t + 1@ allocated
-- exactly like a @con@ literal, and raise out-of-range tags through
-- the @raise#@ protocol with the pinned
-- @RtsExceptions.tagToEnumOutOfRange@ placeholder (ADR 0017 D6).
-- A reference-lane tag argument refuses in 'lowerWArg'. The
-- declared result reps must be exactly @[lifted]@: Java
-- @TagToEnumFamily@ and @Codegen.emitTagToEnum@ both refuse any
-- other list, including the absent\/empty one (@[]@ is not
-- @[LIFTED]@), so @[]@ never defaults here.
lowerTagToEnum :: MCtx -> LEnv -> [MstgArg] -> [MstgRep]
               -> Maybe MstgIdent -> ResShape -> GenM [COp]
lowerTagToEnum ctx env args reps tycon res = do
  _ <- liftEither (if res == ResR then Right ()
    else Left ("production-rts: tagToEnum# in word position ("
      ++ closureCoverage ++ ")"))
  _ <- liftEither (case args of
    [_] -> Right ()
    _ -> Left ("production-rts: tagToEnum# arity: want 1, saw "
      ++ show (length args) ++ " (" ++ closureCoverage ++ ")"))
  _ <- liftEither (if reps == [MstgRep "lifted"] then Right ()
    else Left ("production-rts: tagToEnum# refuses non-lifted result (want [lifted]) ("
      ++ closureCoverage ++ ")"))
  tc <- liftEither (case tycon of
    Just t -> Right t
    Nothing -> Left ("production-rts: tagToEnum# without result_tycon ("
      ++ closureCoverage ++ ")"))
  ctors <- liftEither (enumCtorsOf ctx tc)
  let n = length ctors
  wordOps <- case args of
    (a : _) -> lowerWArg ctx env a
    [] -> refuseGen ("production-rts: tagToEnum# arity ("
      ++ closureCoverage ++ ")")
  tagSlot <- freshSlot SLong
  resultSlot <- freshSlot SRef
  lOor <- freshLabel "teoor"
  lDone <- freshLabel "tedone"
  armLabels <- mapM (\_ -> freshLabel "te") ctors
  armOpsList <- mapM (\con -> lowerConValue ctx env con []) ctors
  let bounds =
        [ CLoadLong tagSlot, CPushLong 0, CLCmp, CPushInt 0, CIfCmpLt lOor
        , CLoadLong tagSlot, CPushLong (toInteger n), CLCmp, CPushInt 0
        , CIfCmpGe lOor
        , CLoadLong tagSlot, CL2I, CTableSwitch lOor armLabels ]
      arms = concat (zipWith arm armLabels armOpsList)
        where arm lab conOps =
                [CLabel lab] ++ conOps ++ [CStoreRef resultSlot, CGoTo lDone]
      oor =
        [ CLabel lOor
        , CLoadRef 1, CNew "ghcjvm/rts/HsException", CDup
        , CPushString "user"
        , CInvokeStatic "ghcjvm/rts/RtsExceptions" "tagToEnumOutOfRange"
            "()Lghcjvm/rts/Con;"
        , CInvokeSpecial "ghcjvm/rts/HsException" "<init>"
            "(Ljava/lang/String;Ljava/lang/Object;)V"
        , CInvokeVirtual "ghcjvm/rts/Fiber" "raise"
            "(Lghcjvm/rts/HsException;)I"
        , CIReturn ]
  GenM (\st -> Right
    ( wordOps ++ [CStoreLong tagSlot] ++ bounds ++ arms ++ oor
      ++ [CLabel lDone] ++ deliverR [CLoadRef resultSlot]
    , st))

-- | The result tycon's constructors indexed by zero-based tag: entry
-- @t@ is the constructor whose stored tag is @t + 1@. Mirrors Java
-- @Codegen.tagToEnumConstructors@: the exact tycon identity must
-- name a unique non-empty tycon row, every listed constructor must
-- resolve by exact identity to a constructor-table descriptor whose
-- stored tag agrees with the tycon row and which is nullary in both
-- Java senses (@descriptor.repArity() == 0@ and empty physical
-- @fieldReps@): a void\/erased-field constructor (rep arity 1,
-- physical reps @[]@) is not nullary and refuses, exactly like a
-- physical-field one. The stored tags must be dense
-- (@1..n@, no repeats, no gaps). Conflicting duplicate tycon rows,
-- unknown or empty tycons, missing descriptors, tag disagreements,
-- non-nullary entries and non-dense tags all fail closed.
enumCtorsOf :: MCtx -> MstgIdent -> Either String [MstgIdent]
enumCtorsOf ctx tc = case [pairs | MstgTyCon tid pairs <- mcTyCons ctx, tid == tc] of
  [] -> Left ("production-rts: tagToEnum# names unknown tycon "
    ++ miName tc ++ " (" ++ closureCoverage ++ ")")
  (pairs : rest)
    | any (/= pairs) rest -> Left ("production-rts: tagToEnum# tycon "
        ++ miName tc ++ " has conflicting rows (" ++ closureCoverage ++ ")")
    | null pairs -> Left ("production-rts: tagToEnum# names empty tycon "
        ++ miName tc ++ " (" ++ closureCoverage ++ ")")
    | otherwise -> validate pairs
  where
    validate pairs = do
      checked <- mapM checkOne pairs
      if map fst (sortOn fst checked) == [1 .. toInteger (length pairs)]
        then Right (map snd (sortOn fst checked))
        else Left ("production-rts: tagToEnum# tycon " ++ miName tc
          ++ " tags are not dense 1.." ++ show (length pairs)
          ++ " (" ++ closureCoverage ++ ")")
    checkOne (con, tag) = do
      row <- findCtor ctx con
      _ <- if crTag row == tag then Right ()
        else Left ("production-rts: tagToEnum# constructor " ++ miName con
          ++ " tag disagrees (" ++ closureCoverage ++ ")")
      _ <- if crRepArity row == 0 && null (crReps row) then Right ()
        else Left ("production-rts: tagToEnum# constructor " ++ miName con
          ++ " is not nullary (" ++ closureCoverage ++ ")")
      Right (tag, con)

-- | Module-external keys: top binds, intra-program binds and pinned
-- import rows. Local bodies may reference these from any block.
globalKeys :: MCtx -> [LocKey]
globalKeys ctx =
  -- Note [Erased globals in local methods]
  -- A local closure such as forM__sat can supply void# to a callee
  -- without capturing a JVM slot. Recognize only exact wired identities
  -- here. The use site still checks whether erasure is legal, including
  -- the stricter rule for realWorld# at ordinary call positions.
  map locKey (coercionToken : realWorldToken : voidTokens)
  ++ Map.keys (mcTops ctx)
  ++ Map.keys (mcOthers ctx)
  ++ map (locKey . irIdent) (mcImports ctx)
  ++ map (identityLocKey . ssId) (Map.elems (mcStatics ctx))

-- | 'LocKey' of a manifest identity (empty unit\/module spellings
-- are the missing-@Just@ encoding of 'manifestIdent'). Namespace
-- and parent ride along exactly: 'identityLocKey' of
-- @manifestIdent i@ is 'locKey' of @i@, so a slotted top's key
-- matches the key of every exact reference to it (and collides
-- with no same-named method of another parent).
identityLocKey :: LM.Identity -> LocKey
identityLocKey ident =
  (opt (LM.identUnit ident), opt (LM.identModule ident), LM.identNs ident,
   LM.identName ident, LM.identParent ident,
   fmap toInteger (LM.identOrd ident))
  where
    opt "" = Nothing
    opt s = Just s

-- | Module-external keys as a set: identical membership to
-- 'globalKeys', logarithmic lookup. The old check scanned the
-- concatenated list with @`notElem`@ per free variable (quadratic in
-- the body size); the reported @bad@ sequence is unchanged.
globalKeySet :: MCtx -> Set.Set LocKey
globalKeySet ctx = Set.fromList (globalKeys ctx)

-- Note [Open local functions]
-- The worker receives saved words and references before its ordinary
-- arguments in each lane. These extra parameters are part of its JVM
-- descriptor, never its Haskell arity. Apply supplies them from the PAP.
-- As in Codegen's local-function path, allocate every member of a
-- recursive group before filling any sibling references. The PAP and
-- the initializer must share the very same arrays. Pap.seal publishes
-- the completed group only after the last store.
localCaptures :: MCtx -> LEnv -> CodeBind -> GenM [ThunkCap]
localCaptures ctx env cb = case cbRhs cb of
  MClosure _ _ _ args body _ _ -> do
    let params = Set.fromList (map (locKey . binderIdent) args)
        globals = globalKeySet ctx
        wanted k = not (Set.member k params) &&
          (lookup k (leLocs env) /= Nothing || not (Set.member k globals))
        capture k = case lookup k (leLocs env) of
          Just loc -> pure (k, loc)
          Nothing -> refuseGen ("open local function " ++ miName (cbIdent cb)
            ++ " captures unknown " ++ show k)
    mapM capture (Set.toAscList (Set.filter wanted (Set.fromList (freeVars body))))
  _ -> refuseGen "local function expected a closure"

-- Note [Shared join workers]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A nullary @jumped-to@ join ('LJoin') is generated once, at its
-- bind, as its own FUNCTION worker ('genTopBody' over the captures
-- 'workerWithCaptures' prepends, exactly the 'localPap' shape):
-- no @Pap@\/@Thunk@ cell is allocated and the body is never forced
-- at the bind. A tail use ('lowerVarTail') is a transfer to that
-- worker's label through 'lowerCallTail' -- the captured keys are
-- reloaded from their current locations into the worker's word\/
-- ref lanes, @f.next@ is installed and the fuel-checked @CIReturn@
-- bounces to the dispatcher, so no Java frame recurses and a
-- suspension inside the worker resumes in the worker, not by
-- re-entering the join. Repeated and nested uses therefore emit
-- the body once per bind site, where inline expansion multiplied
-- it per use (the pinned @GHC.Internal.IO.Encoding.UTF8@ worker
-- reached @code_length@ 178180 from nested @$wutf8_decode@ joins).
--
-- Capture expansion, for a worker compiled in its own frame (a
-- local function via 'localPap', a local thunk via 'lowerThunk', a
-- recursive value thunk via 'recValueThunk') whose body mentions a
-- join (e.g. @$j@\/@$j1@ in
-- @GHC.Internal.Bignum.BigNat.bigNatIsPowerOf2#@ captured by the
-- recursive @checkAllZeroes@): the join still contributes no lane
-- of its own. Its stored capture list is resolved, transitively
-- through nested joins, against the enclosing environment; those
-- underlying variables become ordinary captures of the capturing
-- worker, and the 'LJoin' location itself is injected as a
-- non-lane entry of the worker environment ('cbJoinLocs' \/ the
-- thunk @capEnv@), so a tail use inside the worker transfers to
-- the same shared worker, loading the lanes from the capturing
-- worker's own parameters. Nonescaping is preserved: 'lowerRArg'
-- and 'hoLaneOfArg' still refuse a join used as a value. Fail
-- closed: a join capturing itself, an expansion cycle, or a
-- needed variable bound neither in the enclosing environment nor
-- as a module global. Void-token captures stay @LVoid@ (void
-- formals on the join worker, injected locs on thunks).
isJoinCap :: ThunkCap -> Bool
isJoinCap (_, LJoin {}) = True
isJoinCap _ = False

expandJoinCaps :: MCtx -> LEnv -> [ThunkCap]
               -> GenM ([ThunkCap], [(LocKey, Loc)])
expandJoinCaps ctx env caps0 = do
  (caps, joins) <- go Set.empty caps0
  pure (nubOnKey fst caps, nubOnKey fst joins)
  where
    globals = globalKeySet ctx
    go _ [] = pure ([], [])
    go seen ((k, loc@(LJoin _ _ stored)) : rest)
      | Set.member k seen =
          refuseGen ("join capture expansion cycle at " ++ show k
            ++ " (" ++ closureCoverage ++ ")")
      | otherwise = do
          needed <- mapM neededCap stored
          (capsA, joinsA) <- go (Set.insert k seen) [c | Just c <- needed]
          (capsB, joinsB) <- go seen rest
          pure (capsA ++ capsB, (k, loc) : joinsA ++ joinsB)
    go seen (cap : rest) = do
      (capsB, joinsB) <- go seen rest
      pure (cap : capsB, joinsB)
    neededCap (k2, _rep)
      | Just loc2 <- lookup k2 (leLocs env) = pure (Just (k2, loc2))
      | Set.member k2 globals = pure Nothing
      | otherwise = refuseGen ("join body captures unknown " ++ show k2
          ++ " (" ++ closureCoverage ++ ")")

-- The leading binders name the same lexical identities in the worker.
-- An erased token is still usable there, without a PAP array entry.
workerWithCaptures :: LEnv -> CodeBind -> [ThunkCap] -> GenM CodeBind
workerWithCaptures env cb caps = case cbRhs cb of
  rhs@MClosure { rhsArgs = args } -> do
    _ <- if any isJoinCap caps
      then refuseGen ("join capture reached worker lanes without expansion ("
        ++ closureCoverage ++ ")")
      else pure ()
    let (ws, rs, _) = partitionCaps env caps
        nw = cbWords cb + length ws
        nr = cbRefs cb + length (filter ((/= LVoid) . snd) rs)
        rep (_, LVoid) = "void"
        rep (k, loc) = case lookup k (leFormalReps env) of
          Just known -> known
          Nothing -> case loc of
            LWParam _ -> "int"
            LWField _ _ -> "int"
            LWExpr _ -> "int"
            _ -> "lifted"
        asBinder cap@((u, m, ns, n, parent, ordinal), _) =
          MstgBinder (MstgIdent u m ns n parent ordinal) [MstgRep (rep cap)] Nothing
    if nw > 64 || nr > 64
      then refuseGen "local function capture and argument lane capacity exceeded"
      else pure cb
        { cbWords = nw, cbRefs = nr
        , cbArgReps = map rep caps ++ cbArgReps cb
        , cbRhs = rhs { rhsArgs = map asBinder caps ++ args } }
  _ -> refuseGen "capture worker expected a closure"

-- See Note [Open local functions].
localPap :: MCtx -> LEnv -> Bool -> Int -> CodeBind -> [ThunkCap]
         -> GenM ([COp], [COp])
localPap ctx env recursive dest cb caps0 = do
  (caps, joinLocs) <- expandJoinCaps ctx env caps0
  worker0 <- workerWithCaptures env cb caps
  let worker = worker0 { cbJoinLocs = joinLocs ++ cbJoinLocs worker0 }
  let nw = cbWords worker
      nr = cbRefs worker
      physical = filter ((/= LVoid) . snd) caps
      (ws, rs, _) = partitionCaps env physical
      wordKeys = Set.fromList (map fst ws)
  lab <- allocLabel 1 nw nr (cbArity cb) (localName ctx (cbIdent cb))
  genTopBody ctx (worker { cbLabel = lab })
  wLoads <- mapM (thunkWordLoad ctx env . snd) ws
  rLoads <- mapM (thunkRefLoad ctx . snd) rs
  let pap = "ghcjvm/rts/Pap"
      info = "Lghcjvm/rts/Info;"
      descriptor = "(" ++ info ++ info ++ "[J[Ljava/lang/Object;[BI)Lghcjvm/rts/Pap;"
      -- Values occupy separate banks. Pap.argReps describes the
      -- interleaved worker prefix, omitting only erased captures.
      -- REP_REF is zero, so only REP_INT entries need stores.
      repBytes = [CPushInt (length physical), CNewByteArray]
        ++ concat [[CDup, CPushInt i, CPushInt 1, CAStoreByte]
                  | (i, (k, _)) <- zip [0..] physical, Set.member k wordKeys]
      construct method refs =
        [ CPushString (localName ctx (cbIdent cb) ++ "/pap")
        , CInvokeStatic pap "descriptor" "(Ljava/lang/String;)Lghcjvm/rts/Info;"
        , CLoadRef 0, CGetField (mcOwner ctx) "infos" "[Lghcjvm/rts/Info;"
        , CPushInt lab, CALoadR ]
        ++ thunkLaneArray True (length ws) wLoads ++ refs ++ repBytes
        ++ [CPushInt (cbArity cb), CInvokeStatic pap method descriptor, CStoreRef dest]
  if recursive then do
    refSlot <- freshSlot SRef
    let initRefs = [CPushInt (length rs), CNewRefArray "java/lang/Object", CDup, CStoreRef refSlot]
        fill (i, ops) = [CLoadRef refSlot, CCheckCast "[Ljava/lang/Object;", CPushInt i]
          ++ ops ++ [CAStoreR]
    pure (construct "unsafeSharingEnv" initRefs, concatMap fill (zip [0..] rLoads))
  else pure (construct "ofN" (thunkLaneArray False (length rs) rLoads), [])

-- | Display name for a local block.
localName :: MCtx -> MstgIdent -> String
localName ctx ident = mcMod ctx ++ "." ++ Closure.escapeBase (miName ident)

-- | Tail-position @let@: non-recursive binds elaborate to prefix
-- operations (eager constructors, memoized thunk cells, recomputed
-- words, callable local blocks) before the body. Recursive functions
-- allocate all the PAPs first, then connect sibling references before
-- publishing the group to the body.
data RecursiveRhs
  = RecursiveWorker CodeBind
  | RecursiveConstructor MstgIdent [MstgArg]
  | RecursiveThunk MstgRhs MstgExpr

-- See Note [Strict saturated return forwarding]. A nested worker can
-- also forward a lifted formal of its enclosing function. Only use
-- concrete lexical evidence. An unknown local is not a continuation.
-- Note [Lifted forwarders in nested joins]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Lambda lifting can move a captured continuation to a module worker
-- and leave its caller nested (e.g. fail1 and $j in Typeable.$mFun).
-- Top-level analysis already proved that the worker forwards its result.
-- When planning the nested caller, preserve that proof with the worker's
-- post-lifting formal arity, including erased arguments. A partial call
-- cannot use that evidence. Local bindings still take precedence.
capturedForwarders :: MCtx -> LEnv -> Forwarders
capturedForwarders ctx env =
  Map.union formalMap (Map.union recordedMap (mcForwarders ctx))
  where
    formalMap = Map.fromList
      [ (MstgIdent Nothing Nothing ns name parent ordinal, Nothing)
      | (key@(Nothing, Nothing, ns, name, parent, ordinal), "lifted") <- leFormalReps env
      , lookup key (leFormalReps env) == Just "lifted"
      , Just (LRParam _) <- [lookup key (leLocs env)] ]
    keyIdent (u, m, ns, name, parent, ordinal) =
      MstgIdent u m ns name parent ordinal
    -- Locals already planned @ResForward@ in this scope: recorded
    -- PAP binds ('leForwarders', updated at their bind sites and
    -- shadow-filtered by every @extend*@) and closed workers
    -- reachable as @LFun@ descriptors carrying their shape. This is
    -- the transitive step the plain formal scan lacks: a later
    -- local whose tail saturates through such a sibling (the
    -- pinned @$j@ -> @fail1@ shape, @fail1@ itself forwarding to a
    -- captured formal) forwards only through a proven sibling.
    recordedMap = Map.fromList
      ( [(keyIdent k, v) | (k, v) <- leForwarders env]
        ++ [(keyIdent k, Just (length argReps))
            | (k, LFun (CalLabel _ _ _ argReps ResForward)) <- nubOnKey fst (leLocs env)]
        ++ [(keyIdent k, Just arity)
            | (k, LFun (CalImport _ _ _ arity _ ResForward)) <- nubOnKey fst (leLocs env)] )

lowerLetTail :: MCtx -> LEnv -> Bool -> [MstgBind] -> MstgExpr -> ResShape -> GenM [COp]
lowerLetTail ctx env False binds body res = do
  (env', prefix) <- lowerNonRecBinds ctx env binds
  bodyOps <- lowerTail ctx env' body res
  GenM (\st -> Right (prefix ++ bodyOps, st))
lowerLetTail ctx env True binds body res = do
  plans <- liftEither (mapM classify binds)
  slots <- mapM (const (freshSlot SRef)) plans
  let envR0 = extendEnv [(binderIdent binder, LRJava slot)
                          | ((binder, _), slot) <- zip plans slots] env
      envR = foldr (\((binder, member), _) e -> case member of
                    RecursiveWorker cb | cbRes cb == ResForward ->
                      extendForwarder (binderIdent binder) (cbArity cb) e
                    _ -> e)
                   envR0 (zip plans slots)
      compileOne ((binder, member), slot) = case member of
        RecursiveWorker cb -> do
          captures <- localCaptures ctx envR cb
          localPap ctx envR True slot cb captures
        RecursiveConstructor con args -> recConKnot ctx envR slot con args
        RecursiveThunk rhs found -> recValueThunk ctx envR slot binder rhs found
  pieces <- mapM compileOne (zip plans slots)
  bodyOps <- lowerTail ctx envR body res
  pure (concatMap fst pieces ++ concatMap snd pieces
        ++ [CInvokeStatic "ghcjvm/rts/Pap" "seal" "()V"] ++ bodyOps)
  where
    -- Plan every member before allocating or publishing the group.
    classify (MstgBind binder rhs@(MClosure _ _ _ args found _ _))
      | not (null args) = fmap (\cb -> (binder, RecursiveWorker cb))
          (planBind (capturedForwarders ctx env) (mcUnit ctx) (mcMod ctx) (-1)
            (binderIdent binder) rhs)
      | otherwise = classifyValue binder rhs found
    classify (MstgBind binder rhs@(MThunk found)) =
      classifyValue binder rhs found
    classify (MstgBind binder rhs@(MConRhs _ con args _)) =
      classifyCon binder rhs con args
    classify (MstgBind binder (MSingleEntry _)) =
      Left ("production-rts: recursive single-entry value bind staged ("
        ++ closureCoverage ++ "): " ++ miName (binderIdent binder))
    classify (MstgBind binder _) =
      Left ("production-rts: recursive value bind staged ("
        ++ closureCoverage ++ "): " ++ miName (binderIdent binder))
    classifyCon binder rhs con args
      | map repSpelling (binderReps binder) /= ["lifted"] =
          Left ("production-rts: recursive constructor bind " ++ miName (binderIdent binder)
            ++ " binder reps " ++ show (map repSpelling (binderReps binder))
            ++ ", want [lifted] (" ++ closureCoverage ++ ")")
      | otherwise = case planBind (capturedForwarders ctx env) (mcUnit ctx) (mcMod ctx) (-1)
              (binderIdent binder) rhs of
        Left why -> Left why
        Right cb
          | cbRes cb == ResR -> Right (binder, RecursiveConstructor con args)
          | otherwise ->
              Left ("production-rts: recursive constructor bind " ++ miName (binderIdent binder)
                ++ " result " ++ show (cbRes cb) ++ ", want ResR (" ++ closureCoverage ++ ")")
    classifyValue binder rhs found = case rhs of
      MClosure "single-entry" _ _ _ _ _ _ ->
        Left ("production-rts: recursive single-entry value bind staged ("
          ++ closureCoverage ++ "): " ++ miName (binderIdent binder))
      _ -> case planBind (capturedForwarders ctx env) (mcUnit ctx) (mcMod ctx) (-1)
              (binderIdent binder) rhs of
        Left why -> Left why
        Right cb -> case cbRes cb of
          ResR -> Right (binder, RecursiveThunk rhs found)
          ResW -> Left ("production-rts: recursive word value bind staged ("
            ++ closureCoverage ++ "): " ++ miName (binderIdent binder))
          ResTuple _ ->
            Left ("production-rts: recursive multi-result value bind staged ("
              ++ closureCoverage ++ "): " ++ miName (binderIdent binder))
          ResForward ->
            Left ("production-rts: recursive unknown-result value bind staged ("
              ++ closureCoverage ++ "): " ++ miName (binderIdent binder))

-- | One recursive-group value bind: allocate the empty base @Thunk@
-- cell first (the legacy recursive-group allocation,
-- @new Thunk(info)@), then fill its saved lanes with
-- @Thunk.setEnv(words, refs)@ -- the base-class setter, which
-- canonicalizes every shape and refuses only entered cells
-- (@requireUnclaimed@) -- in the group's shared fill phase, before
-- @Pap.seal@ and before the body, so no sibling capture load can
-- observe an unfilled cell and no cell can be entered unfilled.
-- The worker mirrors 'lowerThunk': THUNK kind 6, captures as the
-- worker's word\/ref parameters, lanes capped at 64 per lane.
recValueThunk :: MCtx -> LEnv -> Int -> MstgBinder -> MstgRhs -> MstgExpr
              -> GenM ([COp], [COp])
recValueThunk ctx envR dest binder rhs found = do
  caps0 <- recThunkCaptures ctx envR binder rhs found
  (caps, joinLocs) <- expandJoinCaps ctx envR caps0
  let laneCaps = [c | c@(_, loc) <- caps, loc /= LVoid]
      (wordCaps, refCaps, capsFullWidth) = partitionCaps envR laneCaps
      nw = length wordCaps
      nr = length refCaps
  _ <- liftEither (if nw > 64 || nr > 64
    then Left ("recursive local thunk " ++ miName (binderIdent binder)
      ++ " captures " ++ show nw ++ "w/" ++ show nr
      ++ "r lanes, more than 64 registers per lane")
    else Right ())
  lab <- allocLabel 6 nw nr 0 (localName ctx (binderIdent binder))
  _ <- if capsFullWidth
    then GenM (\st -> Right ((), st))
    else GenM (\st -> Right ((), st
      { gsSpecs = map (\(l, s) -> if l == lab then (l, s { isFlags = 0 }) else (l, s)) (gsSpecs st) }))
  let capEnv = capEnvOf envR caps joinLocs
  (bodyOps, bodyLocals) <- withBodyGen (instanceBase nw nr)
    (lowerTail ctx capEnv found ResR)
  recordBlock GenBlock
    { gbLabel = lab, gbWords = nw, gbRefs = nr
    , gbName = localName ctx (binderIdent binder), gbRes = ResR
    , gbKind = 6, gbOps = bodyOps, gbLocals = bodyLocals
    , gbUnboxed = Nothing, gbLeaf = Nothing }
  wordLoads <- mapM (thunkWordLoad ctx envR) (map snd wordCaps)
  refLoads <- mapM (thunkRefLoad ctx) (map snd refCaps)
  let infoLoad = [ CLoadRef 0
                 , CGetField (mcOwner ctx) "infos" "[Lghcjvm/rts/Info;"
                 , CPushInt lab, CALoadR ]
      allocOps = [CNew "ghcjvm/rts/Thunk", CDup] ++ infoLoad
        ++ [ CInvokeSpecial "ghcjvm/rts/Thunk" "<init>"
               "(Lghcjvm/rts/Info;)V", CStoreRef dest ]
      fillOps
        | nw == 0 && nr == 0 = []
        | otherwise = [CLoadRef dest, CCheckCast "ghcjvm/rts/Thunk"]
          ++ thunkLaneArray True nw wordLoads
          ++ thunkLaneArray False nr refLoads
          ++ [CInvokeVirtual "ghcjvm/rts/Thunk" "setEnv"
                "([J[Ljava/lang/Object;)V"]
  pure (allocOps, fillOps)

-- | One recursive-group constructor bind: a pure knot such as
-- @xs = (:) x xs@ (the pinned-corpus @GHC.Internal.List.repeat@
-- shape; Java @Admission@ Note [Pure constructor knots] and
-- @Codegen.emitLetInline@ phased @letrec@ allocation). Allocate one
-- unpublished @Thunk.linkHolder()@ per member in the shared alloc
-- phase, before any sibling fill can load it; in the fill phase,
-- load the constructor arguments (a sibling back-edge loads the
-- holder object itself, never an absent local), build the @Con@,
-- and @publish@ it into the holder -- the holder's release store
-- makes the knot visible JMM-safely (INV-RTS-004) -- then overwrite
-- the member slot with the @Con@ directly, exactly as Java
-- (@dup_x1@ + @publish@ + @astore@ of the same slot; the temporary
-- slot here stands in for @dup_x1@, which the COp vocabulary lacks).
-- No argument is entered in the fill phase, so no black hole is
-- created and no holder is ever entered before publish; a sibling
-- captured before its publish names the holder, whose
-- @INDIRECTION@ the forcing machine (and @derefLinkHolder@) resolves
-- to this same @Con@ object, preserving pointer identity of the
-- knot. CAF state is untouched: holders are dynamic and never
-- registered. The @Pap.seal@ after all fills is unchanged.
recConKnot :: MCtx -> LEnv -> Int -> MstgIdent -> [MstgArg]
           -> GenM ([COp], [COp])
recConKnot ctx envR dest con args = do
  tmp <- freshSlot SRef
  conOps <- lowerConValue ctx envR con args
  let allocOps = [ CInvokeStatic "ghcjvm/rts/Thunk" "linkHolder"
                     "()Lghcjvm/rts/Thunk;"
                 , CStoreRef dest ]
      fillOps = conOps
        ++ [ CStoreRef tmp
           , CLoadRef dest, CLoadRef tmp
           , CInvokeVirtual "ghcjvm/rts/Thunk" "publish"
               "(Ljava/lang/Object;)V"
           , CLoadRef tmp, CStoreRef dest ]
  pure (allocOps, fillOps)

-- | Classify a recursive-group value thunk's captures against the
-- group environment (every sibling preallocated in a slot): like
-- 'thunkCaptures', but sibling and self references are admitted --
-- their cells exist before any fill load runs. Void-token captures
-- and unknown non-global captures refuse, exactly as there.
recThunkCaptures :: MCtx -> LEnv -> MstgBinder -> MstgRhs -> MstgExpr
                 -> GenM [ThunkCap]
recThunkCaptures ctx envR binder rhs found = do
  let declared = case rhs of
        MClosure _ _ free _ _ _ _ -> map locKey free
        _ -> freeVars found
      globals = globalKeySet ctx
      wanted = dedupKeys declared
        ++ [k | k <- dedupKeys (freeVars found)
              , k `notElem` declared
              , lookup k (leLocs envR) /= Nothing]
      classify k = case lookup k (leLocs envR) of
        Just LVoid -> Left ("recursive local thunk "
          ++ miName (binderIdent binder)
          ++ " captures the erased state token " ++ showKey k
          ++ " (" ++ closureCoverage ++ ")")
        Just loc -> Right (Just (k, loc))
        Nothing
          | Set.member k globals -> Right Nothing
          | otherwise -> Left ("recursive local thunk "
              ++ miName (binderIdent binder) ++ " captures unknown "
              ++ showKey k ++ " (" ++ closureCoverage ++ ")")
      showKey k = show k
  case mapM classify wanted of
    Left why -> refuseGen why
    Right caps -> GenM (\st -> Right ([c | Just c <- caps], st))
  where
    dedupKeys = go Set.empty
      where
        go _ [] = []
        go seen (k : rest)
          | Set.member k seen = go seen rest
          | otherwise = k : go (Set.insert k seen) rest

-- | Non-recursive binds: elaborate each bind to prefix operations and
-- an extended environment. Workers capture earlier bindings explicitly.
lowerNonRecBinds :: MCtx -> LEnv -> [MstgBind]
                 -> GenM (LEnv, [COp])
lowerNonRecBinds _ env [] = GenM (\st -> Right ((env, []), st))
lowerNonRecBinds ctx env (MstgBind binder rhs : rest) = do
  (env1, ops1) <- lowerNonRecBind ctx env binder rhs
  (env2, ops2) <- lowerNonRecBinds ctx env1 rest
  GenM (\st -> Right ((env2, ops1 ++ ops2), st))

-- | Elaborate one non-recursive bind.
lowerNonRecBind :: MCtx -> LEnv -> MstgBinder -> MstgRhs
                -> GenM (LEnv, [COp])
lowerNonRecBind ctx env binder rhs = case rhs of
  MConRhs _ con args _ -> do
    conOps <- lowerConValue ctx env con args
    s <- freshSlot SRef
    let env1 = extendEnv [(binderIdent binder, LRJava s)] env
    GenM (\st -> Right ((env1, conOps ++ [CStoreRef s]), st))
  MThunk found -> lowerThunk ctx env binder rhs found
  MSingleEntry found -> lowerThunk ctx env binder rhs found
  MClosure _ _ _ args _ _ _ | null args ->
    lowerThunk ctx env binder rhs (rhsBodyOf rhs)
  MClosure {} -> do
    cb <- liftEither (planBind (capturedForwarders ctx env) (mcUnit ctx) (mcMod ctx) (-1)
      (binderIdent binder) rhs)
    captures <- localCaptures ctx env cb
    if null captures then do
      lab <- allocLabel 1 (cbWords cb) (cbRefs cb) (cbArity cb)
        (localName ctx (binderIdent binder))
      let worker = cb { cbLabel = lab }
          key = locKey (binderIdent binder)
          location = LFun (CalLabel lab (cbWords cb) (cbRefs cb) (cbArgReps cb) (cbRes cb))
      genTopBody ctx worker
      pure (extendEnvKeys [(key, location)] env, [])
    else do
      slot <- freshSlot SRef
      (make, _) <- localPap ctx env False slot cb captures
      let env1 = extendEnv [(binderIdent binder, LRJava slot)] env
          env2 = if cbRes cb == ResForward
                 then extendForwarder (binderIdent binder) (cbArity cb) env1
                 else env1
      pure (env2, make)
  MSelector {} ->
    refuseGen ("selector bind staged (" ++ closureCoverage ++ ")")
  where
    rhsBodyOf (MClosure _ _ _ _ found _ _) = found
    rhsBodyOf _ = MLit (NumberLit "int" "0")

-- | Elaborate a non-recursive thunk bind: word thunks recompute per
-- use (lazy and pure, in the enclosing frame); reference thunks
-- become memoized @Thunk@ cells, capturing any enclosing free
-- variables into the cell's saved lanes (open) or closed.
lowerThunk :: MCtx -> LEnv -> MstgBinder -> MstgRhs -> MstgExpr
           -> GenM (LEnv, [COp])
lowerThunk ctx env binder rhs found = do
  cb0 <- liftEither (planBind (capturedForwarders ctx env) (mcUnit ctx) (mcMod ctx) (-1)
    (binderIdent binder) rhs)
  case cbRes cb0 of
    -- Note [Nullary join points]
    -- A non-recursive jumped-to binding returns directly to the
    -- enclosing continuation. It cannot be memoized in a single
    -- Thunk payload or recomputed as a word operand (case labels
    -- require an empty stack). See Note [Shared join workers]:
    -- generate the body once here as a capture worker and record
    -- its label with the capture keys\/reps; every tail use is a
    -- transfer that reloads those keys from their then-current
    -- locations (a case continuation may have restored the same
    -- captures into different JVM locals). Generation is not
    -- evaluation: nothing is forced at the bind. Fail closed on a
    -- self-capture or a free variable bound neither here nor as a
    -- module global, exactly the refusals the old per-use
    -- expansion raised at the use site.
    shape | MClosure "jumped-to" _ _ [] _ (Just _) _ <- rhs -> do
      let selfKey = locKey (binderIdent binder)
          globals = globalKeySet ctx
          classify k
            | k == selfKey =
                refuseGen ("recursive join captures itself: " ++ show k
                  ++ " (" ++ closureCoverage ++ ")")
            | otherwise = case lookup k (leLocs env) of
                Just loc -> pure (Just (k, loc))
                Nothing
                  | Set.member k globals -> pure Nothing
                  | otherwise -> refuseGen ("join body captures unknown "
                      ++ show k ++ " (" ++ closureCoverage ++ ")")
      caps0 <- mapM classify (nubOnKey id (freeVars found))
      (caps, joinLocs) <- expandJoinCaps ctx env [c | Just c <- caps0]
      worker0 <- workerWithCaptures env cb0 caps
      lab <- allocLabel 1 (cbWords worker0) (cbRefs worker0) (cbArity cb0)
        (localName ctx (binderIdent binder))
      genTopBody ctx (worker0 { cbLabel = lab
                              , cbJoinLocs = joinLocs ++ cbJoinLocs worker0 })
      let stored = zip (map fst caps) (cbArgReps worker0)
      pure (extendEnv [(binderIdent binder, LJoin shape lab stored)] env, [])
    ResW -> GenM (\st -> Right
      ((extendEnvBinders [(binder, LWExpr found)] env, []), st))
    ResR -> do
      caps0 <- thunkCaptures ctx env binder rhs found
      (caps, joinLocs) <- expandJoinCaps ctx env caps0
      let laneCaps = [c | c@(_, loc) <- caps, loc /= LVoid]
          (wordCaps, refCaps, capsFullWidth) = partitionCaps env laneCaps
          nw = length wordCaps
          nr = length refCaps
          singleEntry = case rhs of
            MSingleEntry _ -> True
            MClosure upd _ _ _ _ _ _ -> upd == "single-entry"
            _ -> False
      -- Frozen admitted-lane bound (@Abi.ADMITTED_LANE_CAPACITY@,
      -- 64 per lane; the @capacity@ gate shape in Java @Codegen@):
      -- a thunk capturing more lanes than that in either lane is
      -- refused here, never emitted.
      _ <- liftEither (if nw > 64 || nr > 64
        then Left ("open local thunk " ++ miName (binderIdent binder)
          ++ " captures " ++ show nw ++ "w/" ++ show nr
          ++ "r lanes, more than 64 registers per lane")
        else Right ())
      -- THUNK (6), never FUNCTION: the cell factories require a
      -- THUNK info with a Code (RTS @Thunk@ constructor gate).
      -- 'allocLabel' packs lanes @nw@\/@nr@ (the saved capture
      -- counts) and flag 1; the flag is the RTS
      -- @Info.captureWordsFullWidth@ proof bit, so an unproven
      -- capture set patches its spec row back to flag 0 below
      -- (conservative: the width gate then refuses observation
      -- primops, while ordinary forcing is unaffected).
      lab <- allocLabel 6 nw nr 0 (localName ctx (binderIdent binder))
      _ <- if capsFullWidth
        then GenM (\st -> Right ((), st))
        else GenM (\st -> Right ((), st
          { gsSpecs = map (\(l, s) -> if l == lab then (l, s { isFlags = 0 }) else (l, s)) (gsSpecs st) }))
      -- The block worker is generated directly (not via
      -- 'genTopBody', whose 'paramEnv' binds only formal arguments
      -- and whose 'checkBlockSpec' pins THUNK lanes to the bind):
      -- captures become the worker's word\/ref parameters, exactly
      -- where the RTS installs a thunk's saved lanes on entry.
      let capEnv = capEnvOf env caps joinLocs
      (bodyOps, bodyLocals) <- withBodyGen (instanceBase nw nr)
        (lowerTail ctx capEnv found ResR)
      recordBlock GenBlock
        { gbLabel = lab, gbWords = nw, gbRefs = nr
        , gbName = localName ctx (binderIdent binder), gbRes = ResR
        , gbKind = 6, gbOps = bodyOps, gbLocals = bodyLocals
        , gbUnboxed = Nothing, gbLeaf = Nothing }
      wordLoads <- mapM (thunkWordLoad ctx env) (map snd wordCaps)
      refLoads <- mapM (thunkRefLoad ctx) (map snd refCaps)
      s <- freshSlot SRef
      let infoLoad = [ CLoadRef 0
                     , CGetField (mcOwner ctx) "infos" "[Lghcjvm/rts/Info;"
                     , CPushInt lab, CALoadR ]
          wordArr = thunkLaneArray True nw wordLoads
          refArr = thunkLaneArray False nr refLoads
          cellOps
            | nw == 0 && nr == 0 && not singleEntry =
                infoLoad ++
                  [ CInvokeStatic "ghcjvm/rts/Thunk" "of0"
                      "(Lghcjvm/rts/Info;)Lghcjvm/rts/Thunk;" ]
            | nw == 0 && nr == 0 =
                infoLoad ++
                  [ CInvokeStatic "ghcjvm/rts/Thunk" "singleEntryOf0"
                      "(Lghcjvm/rts/Info;)Lghcjvm/rts/Thunk;" ]
            | singleEntry =
                infoLoad ++ wordArr ++ refArr ++
                  [ CInvokeStatic "ghcjvm/rts/Thunk" "singleEntry"
                      "(Lghcjvm/rts/Info;[J[Ljava/lang/Object;)Lghcjvm/rts/Thunk;" ]
            | otherwise =
                infoLoad ++ wordArr ++ refArr ++
                  [ CInvokeStatic "ghcjvm/rts/Thunk" "of"
                      "(Lghcjvm/rts/Info;[J[Ljava/lang/Object;)Lghcjvm/rts/Thunk;" ]
          env1 = extendEnv [(binderIdent binder, LRJava s)] env
      GenM (\st -> Right ((env1, cellOps ++ [CStoreRef s]), st))
    ResForward -> refuseGen "unknown local thunk result"
    ResTuple _ -> refuseGen ("multi-result local thunk staged ("
      ++ closureCoverage ++ ")")

-- | One captured free variable: its key and enclosing location.
type ThunkCap = (LocKey, Loc)

-- | Thunk-worker environment over captured lanes: word captures
-- become word params, the rest ref params (lane assignment is
-- exactly the 'partitionCaps' split the callers already used).
-- Representation
-- provenance rides along: each capture whose enclosing binding
-- recorded an exact formal rep ('leFormalReps') keeps that rep as
-- the worker formal's rep, so a nested local function capturing a
-- @float@\/@double@ word re-synthesizes @float@\/@double@ in
-- 'workerWithCaptures' instead of the @int@\/@lifted@ loc fallback
-- (the probe22 @leFloat# incompatible operand int@ shape: the
-- captured word was a case\/word-thunk binder whose rep the worker
-- environment had dropped). A capture with no recorded rep stays
-- unrecorded, never guessed.
capEnvOf :: LEnv -> [ThunkCap] -> [(LocKey, Loc)] -> LEnv
capEnvOf env caps joinLocs = emptyEnv
  { leLocs = joinLocs ++ [(k, LVoid) | (k, LVoid) <- caps] ++
      [(k, LWParam (wParamSlot i)) | (i, (k, _)) <- zip [0..] wordCaps]
      ++ [(k, LRParam (rParamSlot nw j)) | (j, (k, _)) <- zip [0..] refCaps]
  , leFormalReps =
      [(k, rep) | (k, _) <- caps, Just rep <- [lookup k (leFormalReps env)]]
  , leForwarders =
      [(k, v) | (k, v) <- leForwarders env, k `elem` map fst caps]
  }
  where
    (wordCaps, refCaps, _) = partitionCaps env [c | c@(_, loc) <- caps, loc /= LVoid]
    nw = length wordCaps

-- | Split captures into word\/ref lanes, preserving free order
-- within each lane (the Java @Codegen@ @words@\/@refs@ split), and
-- decide the per-site @Info.captureWordsFullWidth@ proof over the
-- word lane (mirroring Java @Codegen.captureWordsFullWidth@:
-- reference lanes need no proof, and the proof holds iff every
-- captured word lane has a full machine-word representation --
-- @INT@\/@INT64@\/@WORD@\/@WORD64@\/@DOUBLE@, spellings
-- @int@\/@int64@\/@word@\/@word64@\/@double@ here; narrow lanes
-- and @float@ are not full width). The only rep evidence available
-- at this site is the enclosing block's formal reps
-- ('leFormalReps'), so a word capture is proven only when it is a
-- formal parameter whose recorded rep is full width. Every other
-- word capture (@LWField@, @LWExpr@, a case\/let binder, or a
-- formal with a narrow\/float rep) is unproven and yields flag 0:
-- conservative exactly when the proof is absent, never flag 1.
-- With no word captures the proof holds vacuously, as in Java.
partitionCaps :: LEnv -> [ThunkCap] -> ([ThunkCap], [ThunkCap], Bool)
partitionCaps env caps =
  (wordCaps, refCaps, all proven wordCaps)
  where
    wordCaps = [c | c@(_, loc) <- caps, isWordLoc loc]
    refCaps = [c | c@(_, loc) <- caps, not (isWordLoc loc)]
    isWordLoc (LWParam _) = True
    isWordLoc (LWField _ _) = True
    isWordLoc (LWExpr _) = True
    isWordLoc _ = False
    proven (k, LWParam _) = case lookup k (leFormalReps env) of
      Just rep -> rep `elem` fullWordReps
      Nothing -> False
    proven _ = False
    fullWordReps = ["int", "int64", "word", "word64", "double"]

-- | Classify an open non-recursive thunk's free variables.
-- Declared captures (MSTG @rhsFree@ for @MClosure@, else syntactic
-- free variables) plus any further environment-bound free variables
-- of the body become saved lanes; module-global variables stay
-- global references resolved inside the block and are not captured.
-- Fail closed on: self-capture (a self reference is not a
-- non-recursive thunk), a void capture, and any free variable that
-- is neither environment-bound nor module-global -- the old closed
-- check refused the whole open thunk, and those variables keep
-- that refusal.
thunkCaptures :: MCtx -> LEnv -> MstgBinder -> MstgRhs -> MstgExpr
              -> GenM [ThunkCap]
thunkCaptures ctx env binder rhs found = do
  let declared = case rhs of
        MClosure _ _ free _ _ _ _ -> map locKey free
        _ -> freeVars found
      globals = globalKeySet ctx
      selfKey = locKey (binderIdent binder)
      wanted = dedupKeys declared
        ++ [k | k <- dedupKeys (freeVars found)
              , k `notElem` declared
              , lookup k (leLocs env) /= Nothing]
      classify k = case lookup k (leLocs env) of
        Just LVoid -> Left ("open local thunk " ++ miName (binderIdent binder)
          ++ " captures the erased state token " ++ showKey k
          ++ " (" ++ closureCoverage ++ ")")
        Just loc -> Right (Just (k, loc))
        Nothing
          | Set.member k globals -> Right Nothing
          | otherwise -> Left ("open local thunk "
              ++ miName (binderIdent binder) ++ " captures unknown "
              ++ showKey k ++ " (" ++ closureCoverage ++ ")")
      showKey k = show k
  if selfKey `elem` wanted
    then refuseGen ("open local thunk " ++ miName (binderIdent binder)
      ++ " captures itself (" ++ closureCoverage ++ ")")
    else case mapM classify wanted of
      Left why -> refuseGen why
      Right caps -> GenM (\st -> Right ([c | Just c <- caps], st))
  where
    dedupKeys = go Set.empty
      where
        go _ [] = []
        go seen (k : rest)
          | Set.member k seen = go seen rest
          | otherwise = k : go (Set.insert k seen) rest

-- | Load one captured word lane in the enclosing frame. A word
-- capture is a value: the saved lane holds the word itself (the
-- Java @Codegen@ @lload@ of the free local), never a recomputation
-- deferred into the thunk. An @LWExpr@ capture is a pure word
-- expression evaluated once here, in the enclosing frame.
thunkWordLoad :: MCtx -> LEnv -> Loc -> GenM [COp]
thunkWordLoad _ _ (LWParam slot) = GenM (\st -> Right ([CLoadLong slot], st))
thunkWordLoad _ _ (LWField con idx) =
  GenM (\st -> Right (lowerWFieldOps con idx, st))
thunkWordLoad ctx env (LWExpr sub) = lowerWStraight ctx env sub
thunkWordLoad _ _ (LJoin {}) =
  refuseGen "join capture has no word lane (expansion required)"
thunkWordLoad _ _ _ = refuseGen "thunk word capture is a reference"

-- | Load one captured reference lane in the enclosing frame: the
-- object itself (lazy: a captured thunk cell passes unevaluated,
-- its own entry protocol applies when the block demands it), a
-- parameter reference, or a closed local function as a @Pap@ value
-- (the @lowerRArg@ shape).
thunkRefLoad :: MCtx -> Loc -> GenM [COp]
thunkRefLoad _ (LRParam slot) = GenM (\st -> Right ([CLoadRef slot], st))
thunkRefLoad _ (LRJava slot) = GenM (\st -> Right ([CLoadRef slot], st))
thunkRefLoad ctx (LFun (CalLabel label _ _ _ _)) = GenM (\st -> Right
  ( [ CLoadRef 0, CGetField (mcOwner ctx) "infos" "[Lghcjvm/rts/Info;"
    , CPushInt label, CALoadR
    , CInvokeStatic "ghcjvm/rts/Pap" "ofFunction"
        "(Lghcjvm/rts/Info;)Lghcjvm/rts/Pap;" ]
  , st))
thunkRefLoad ctx (LFun (CalImport idx _ _ _ _ _)) = GenM (\st -> Right
  ( [ CLoadRef 0, CGetField (mcOwner ctx) "imports" "[Lghcjvm/rts/Info;"
    , CPushInt idx, CALoadR
    , CInvokeStatic "ghcjvm/rts/Pap" "ofFunction"
        "(Lghcjvm/rts/Info;)Lghcjvm/rts/Pap;" ]
  , st))
thunkRefLoad _ (LJoin {}) =
  refuseGen "join capture has no reference lane (expansion required)"
thunkRefLoad _ _ = refuseGen "thunk reference capture is a word"

-- | Saved-lane array over the stack, mirroring the Java @Codegen@
-- general allocation arm: allocate, then per element @dup@, push
-- index, load the captured value, store.
thunkLaneArray :: Bool -> Int -> [[COp]] -> [COp]
thunkLaneArray isWord n loads =
  [CPushInt n, if isWord then CNewLongArray else CNewRefArray "java/lang/Object"]
  ++ concatMap elemOps (zip [0..] loads)
  where
    elemOps (i, load) = [CDup, CPushInt i] ++ load
      ++ [if isWord then CAStoreW else CAStoreR]

-- | Canonical @CharLit@ word value (slot char37). A @Char#@ rides
-- the word lane (Admission: @char@ literal is ONE_WORD; the pinned
-- @C#@ row in 'bootPinnedCtors' declares @[\"word\"]@), so its
-- spelling is the code point itself. Exact form, mirroring the
-- static-data contract in @JvmProductionStatics@ and Admission's
-- @decimalLiteral@ for @char@: canonical decimal (@show n == raw@:
-- no sign, no leading zeros except @\"0\"@ itself, no @-0@), at most
-- 7 digits (the width of @1114111@, bounding the parse before any
-- numeric reader runs), and @0 <= n <= 1114111@ (surrogate code
-- points included). Any other spelling fails closed here: this
-- lane never widens a non-canonical, signed, single-character, or
-- out-of-range form into a word.
charLitWord :: String -> Either String Integer
charLitWord raw
  | length raw > 7 = Left ("char literal out of range " ++ take 60 raw)
  | otherwise = case reads raw :: [(Integer, String)] of
      [(n, "")] | show n == raw && n >= 0 && n <= 1114111 -> Right n
      [(n, "")] | show n == raw ->
        Left ("char literal out of range " ++ raw)
      _ -> Left ("bad char literal " ++ take 60 raw)

-- | The pinned @I#@ identity used to box numeric literals in lazy
-- position (verified against @boot-archive@ by the canonical-RTS
-- check).
intBoxIdent :: MstgIdent
intBoxIdent =
  MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "I#"
    Nothing Nothing

-- | The pinned @C#@ identity used to box char literals in lazy
-- position (same pinned row as 'intBoxIdent'; see
-- 'bootPinnedCtors').
charBoxIdent :: MstgIdent
charBoxIdent =
  MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "C#"
    Nothing Nothing

-- | Exact word-lane value of an FP-bit literal (slot litword):
-- canonical lowercase zero-padded hex through 'hexBitsValueFp',
-- binary32 zero-extended, binary64 through 'signed64Fp' -- the
-- identical rows 'lowerWArg' and 'fpOperandBits' already apply to
-- FP operands, so tail and word-straight FP literals preserve
-- their exact IEEE bits and width. Any other spelling refuses.
fpLitWordValue :: Bool -> String -> Either String Integer
fpLitWordValue isFloat bits = case (isFloat, hexBitsValueFp width bits) of
  (True, Just n) -> Right n
  (False, Just n) -> Right (signed64Fp n)
  _ -> Left ("production-rts: bad " ++ kindName ++ " literal " ++ bits
    ++ " (" ++ closureCoverage ++ ")")
  where
    width = if isFloat then 8 else 16
    kindName = if isFloat then "FloatBits" else "DoubleBits"

-- | The Java @Admission@\/@Codegen@ rubbish row verbatim (the
-- same row 'lowerWArg' applies): exactly one rep, of int\/word
-- width only.
wordRubbishLit :: [MstgRep] -> Bool
wordRubbishLit reps = case map repSpelling reps of
  [rep] -> rep `elem`
    [ "int", "int8", "int16", "int32", "int64"
    , "word", "word8", "word16", "word32", "word64" ]
  _ -> False

-- | The synthetic expression-literal identity a @StringLit@
-- loads through, mirroring the Java @Admission.exprLiteralKey@
-- (@$lit@ plus the payload hex, in this module's own key):
-- a planned @addr@ statics slot, loaded with the
-- 'slotCastOps' @Addr@ cast. No planned slot, no load: the
-- tail refuses rather than constructing a native address.
stringLitIdent :: MCtx -> String -> MstgIdent
stringLitIdent ctx = exprStringLitIdent (mcUnit ctx) (mcMod ctx)

-- | The synthetic @$lit@ identity for one module (unit, module,
-- payload hex): the exact identity 'JvmProductionStatics.plan'
-- synthesizes its @addr@ binding under, so slot planning here and
-- the manifest row there name the same slot. A payload the
-- Linker refuses (not even-length lowercase hex) plans no binding
-- there, hence no slot here, and the use sites refuse as before.
exprStringLitIdent :: String -> String -> String -> MstgIdent
exprStringLitIdent unit modName bytes =
  MstgIdent (Just unit) (Just modName) "v"
    ("$lit" ++ bytes) Nothing Nothing

-- | The shared @$lit@ identity of the exact pinned read-only data
-- label ('JvmProductionStatics.pinnedReadOnlyData', Note [Static
-- bytestring hex table] there): its 512-byte payload rides the same
-- string-pool slot a @StringLit@ of those bytes would, in argument,
-- static-ref, direct-carrier and tail positions alike. Every other
-- label is @Nothing@ here and keeps its existing refusal.
pinnedDataLitIdent :: String -> String -> MstgLit -> Maybe MstgIdent
pinnedDataLitIdent unit modName lit =
  (\bytes -> exprStringLitIdent unit modName bytes) <$> pinnedReadOnlyData lit

-- | Load that shared slot, or refuse fail-closed when no @addr@
-- slot is planned for the payload: no native address is ever
-- constructed for a data label.
pinnedDataSlotLoad :: MCtx -> MstgLit -> GenM [COp]
pinnedDataSlotLoad ctx lit = case pinnedDataLitIdent (mcUnit ctx) (mcMod ctx) lit of
  Just ident | Just slot <- lookupStaticSlot ctx ident
             , ssKind slot == SlotAddr -> staticSlotLoad ctx ident
  _ -> refuseGen ("string literal has no planned $lit addr slot "
    ++ maybe "" (take 32) (pinnedReadOnlyData lit) ++ " (" ++ closureCoverage ++ ")")

-- | Literal in tail position. A char literal delivers its code
-- point on the word lane, or boxed through the pinned @C#@ row in
-- reference position -- never through @I#@ (the wrong box), and
-- never in a multi-word result.
--
-- Note [FP-bit and address literal tails (litword)]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Probe22's six @literal shape@ failures: @FloatBits@\/
-- @DoubleBits@ literals in tail position on the word lane
-- (@$w$catan1@ @40490fdb@, @$w$catan2@, @$llLift7@\/13 in
-- @GHC.Internal.Float@) deliver their exact bits through
-- 'fpLitWordValue' -- never on the reference lane, where they
-- refuse below. @NullAddrLit@ in reference position delivers
-- the pinned @Addr.nullAddr@ call through 'lowerRArg' (the
-- exact ops that lane already emits). A @StringLit@ in
-- reference position loads its planned @$lit@ @addr@ slot
-- ('stringLitIdent', the Java @loadExprLiteral@ row) when one
-- is planned, and refuses fail-closed when none is: no native
-- address is ever constructed here. The exact pinned read-only
-- data label (@hs_bytestring_lower_hex_table@) delivers its shared
-- @$lit@ slot on this lane too ('pinnedDataSlotLoad'); every other
-- @LabelLit@ refuses. Single word-rep @RubbishLit@ delivers the lane
-- zero on the word lane (the 'lowerWArg' row), and single
-- reference-rep @RubbishLit@ (@lifted@\/@unlifted@\/@addr@\/
-- @boxed@, the 'refRubbishLit' row) delivers the reference
-- lane zero @CNull@ through 'deliverR' -- the exact dual the
-- 'lowerRArg' row already emits for the same literal in
-- argument position, never a widened word zero or an invented
-- carrier. Corpus shape (probe28): the single
-- expression-position rubbish in the pinned 207, the
-- @RubbishLit [\"lifted\"]@ scrutinee of the poly case heading
-- @GHC.Internal.Event.Manager.$wstep@, which reaches this
-- lane at 'ResR' through the reference-case force. Every
-- other rubbish\/lane pairing (zero or multi-rep, word rep on
-- the reference lane, reference rep on the word lane, any
-- tuple lane) refuses.
lowerLitTail :: MCtx -> LEnv -> MstgLit -> ResShape -> GenM [COp]
lowerLitTail ctx env lit res = case (lit, res) of
  (NumberLit typ raw, ResW) -> do
    n <- liftEither (wordLitValue typ raw)
    GenM (\st -> Right (deliverW [CPushLong n], st))
  (NumberLit _ _, ResR) ->
    deliverR <$> lowerConValue ctx env intBoxIdent [MLitArg lit]
  (CharLit raw, ResW) -> do
    n <- liftEither (charLitWord raw)
    GenM (\st -> Right (deliverW [CPushLong n], st))
  (CharLit raw, ResR) -> do
    _ <- liftEither (charLitWord raw)
    deliverR <$> lowerConValue ctx env charBoxIdent [MLitArg lit]
  (FloatBits bits, ResW) -> do
    n <- liftEither (fpLitWordValue True bits)
    GenM (\st -> Right (deliverW [CPushLong n], st))
  (DoubleBits bits, ResW) -> do
    n <- liftEither (fpLitWordValue False bits)
    GenM (\st -> Right (deliverW [CPushLong n], st))
  (RubbishLit reps, ResW) | wordRubbishLit reps ->
    GenM (\st -> Right (deliverW [CPushLong 0], st))
  (RubbishLit reps, ResR) | refRubbishLit reps ->
    GenM (\st -> Right (deliverR [CNull], st))
  (NullAddrLit, ResR) ->
    deliverR <$> lowerRArg ctx env (MLitArg NullAddrLit)
  (StringLit bytes, ResR) ->
    case lookupStaticSlot ctx (stringLitIdent ctx bytes) of
      Just slot | ssKind slot == SlotAddr ->
        deliverR <$> staticSlotLoad ctx (stringLitIdent ctx bytes)
      _ -> refuseGen ("string literal has no planned $lit addr slot "
        ++ take 32 bytes ++ " (" ++ closureCoverage ++ ")")
  (lit, ResR) | Just _ <- pinnedDataLitIdent (mcUnit ctx) (mcMod ctx) lit ->
    deliverR <$> pinnedDataSlotLoad ctx lit
  _ -> refuseGen "literal shape"

-- | The planned statics slot for an identity, if any (own or
-- cross-module; slots are keyed by exact manifest identity).
lookupStaticSlot :: MCtx -> MstgIdent -> Maybe StaticSlot
lookupStaticSlot ctx ident =
  Map.lookup (LM.identityKey (manifestIdent ident)) (mcStatics ctx)

-- | Load a Linker-filled statics slot onto the stack:
-- @aload_0; getfield statics; pushInt index; aaload@, then a
-- @checkcast@ pinning the fill lane (@Addr@ for @addr@ slots,
-- @Con@ for @static@ slots). A @caf@ slot carries the Linker's
-- @Thunk.cafThunk@ cell (THUNK info, resident in @CafRegistry@):
-- the load is the plain array load with no cast (the Java
-- codegen's @arrayStaticLoad@ shape), and the cell is a thunk,
-- not a value -- lazy uses pass\/return it unevaluated, WHNF
-- demand forces it ('lowerAppTail', case scrutinees).
staticSlotLoad :: MCtx -> MstgIdent -> GenM [COp]
staticSlotLoad ctx ident = case lookupStaticSlot ctx ident of
  Just slot -> GenM (\st -> Right (slotLoadOps slot, st))
  Nothing -> refuseGen ("unbound variable " ++ miName ident)
  where
    slotLoadOps slot =
      [ CLoadRef 0
      , CGetField (mcOwner ctx) "statics" "[Ljava/lang/Object;"
      , CPushInt (ssIndex slot), CALoadR
      ] ++ slotCastOps (ssKind slot)
    slotCastOps SlotAddr = [CCheckCast "ghcjvm/rts/Addr"]
    slotCastOps SlotStatic = [CCheckCast "ghcjvm/rts/Con"]
    slotCastOps SlotCaf = []

-- Note [Statically proven bottom CAFs]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A lifted CAF is a proven bottom when its linked declaration
-- (own-module @mcTops@ or cross-module @mcOthers@, never a bare
-- import row or a same-named symbol) is 'isLiftedCafBind' and its
-- body diverges unconditionally by a terminal raise-family
-- transfer, proven structurally:
--
-- * direct @MOp (MPrimOp name) [arg] [@\"lifted\"@]@ with @name@ one
--   of @raise#@, @raiseDivZero#@, @raiseOverflow#@,
--   @raiseUnderflow#@ (the exact pinned-corpus CAF shape: one
--   argument, single @lifted@ result, mirroring
--   @GHC.Internal.Prim.Exception@ and @GHC.Internal.Real@);
-- * @MTick@ wrappers and non-recursive-shape @MLet@ tails, whose
--   proof is the tail's proof (lazy binds are not demanded by a
--   raise transfer, which loads its payload reference unevaluated;
--   this covers @errorWithoutStackTrace@'s @let sat = ...; raise#
--   sat@ body);
-- * @MCase@ whose every alternative is proven bottom (the
--   @overflowError@ \/ @moduleError@ shape: a case on an evaluated
--   scrutinee whose sole\/all arms tail-call a dead-end throw):
--   scrutinee evaluation either diverges or selects an arm, and
--   each arm diverges, so the case diverges unconditionally. An
--   empty alternative list is unproven;
-- * @MApp fun args@ to a linked declaration proven by the same
--   rules: a lifted CAF with no arguments, or a function whose
--   logical arity ('cbArity', void formals included) equals the
--   application arity. A visited set of declaration keys makes
--   cyclic or self-referential chains unproven (fail closed).
--
-- For a separately compiled function the body is unavailable. Accept
-- a saturated call only with matching import and GHC dead-end evidence.
-- The latter is a hint: install a return guard before entering the CAF
-- so even a forged claim cannot deliver a reference as an unboxed value.
-- An archive import row may omit its result reps (the pinned
-- @throw@\/@errorWithoutStackTrace@ rows do): omission is accepted
-- only under the exact unique dead-end external below, mirroring
-- 'exactCall'; a known result-reps disagreement refuses (ambiguous
-- hint), as do wrong arities and cycles. A linked sibling body that
-- is not itself proven refuses outright -- no fallback to the hint.
-- The proof keys on the linked
-- declaration's full identity and body, never on @miName@ alone
-- (per-module @lvl*@ names collide across modules).
--
-- Cross-boot archive CAFs: a nullary thunk external can carry no
-- JSTG @dead_end@ hint (validation admits that key only on
-- functions), so the definition-side stamp rides the manifest
-- instead -- 'LM.KindBottomCaf' (wire @caf@ plus @dead_end:true@),
-- indexed into 'mcBottomCafs' beside its 'SlotCaf' slot. Consume
-- that stamp only with the full conjunction in 'archiveBottomCaf';
-- the caller still installs the dynamic return guard, so even a
-- forged stamp cannot deliver a reference as an unboxed value.
isBottomCaf :: MCtx -> MstgIdent -> Bool
isBottomCaf ctx ident = case linkedBind ident of
  Just (owner, cb) | isLiftedCafBind cb ->
    case rhsBodyOf (cbRhs cb) of
      Just body -> exprBottom owner (Set.singleton (locKey ident)) body
      Nothing -> False
  -- A linked declaration (function or non-bottom CAF) shadows any
  -- archive mark for the same identity: never fall through.
  Just _ -> False
  Nothing -> archiveBottomCaf ctx ident
  where
    linkedBind i =
      ((,) (mcOwner ctx) <$> Map.lookup (locKey i) (mcTops ctx))
        <|> Map.lookup (locKey i) (mcOthers ctx)
    rhsBodyOf (MClosure _ _ _ _ body _ _) = Just body
    rhsBodyOf (MThunk body) = Just body
    rhsBodyOf (MSingleEntry body) = Just body
    rhsBodyOf _ = Nothing
    exprBottom _ _ (MOp (MPrimOp name) args reps _)
      | name `elem` bottomPrimops && length args == 1
      , reps == [MstgRep "lifted"] = True
    exprBottom owner visited (MTick _ body) = exprBottom owner visited body
    exprBottom owner visited (MLet _ _ body) = exprBottom owner visited body
    exprBottom owner visited (MLetNoEscape _ _ body) = exprBottom owner visited body
    exprBottom owner visited (MCase _ _ _ alts)
      | not (null alts) = all (exprBottom owner visited . altBodyOf) alts
    exprBottom owner visited (MApp fun args)
      | Set.member (locKey fun) visited = False
      | otherwise = case linkedBind fun of
          Just (origin, cb) | isLiftedCafBind cb && null args ->
            declBottom origin (Set.insert (locKey fun) visited) cb
          Just (origin, cb) | cbArity cb > 0 && cbArity cb == length args ->
            declBottom origin (Set.insert (locKey fun) visited) cb
          Nothing -> importedBottom owner fun (length args)
          _ -> False
    exprBottom _ _ _ = False
    altBodyOf (MstgAlt _ _ body) = body
    resRepsOk Nothing = True
    resRepsOk (Just reps) = reps == ["lifted"]
    -- A linked sibling may itself end in an archive call. Its definition
    -- owns the import and dead-end evidence. The caller may have no such
    -- import (or an unrelated advisory row for the same symbol).
    importedBottom owner fun n = case Map.lookup owner (mcProofRows ctx) of
      Just (imports, exts)
        | [row] <- [r | r <- imports, irIdent r == fun]
        , n > 0, irArity row == n, length (irArgReps row) == n
        , resRepsOk (irResReps row) ->
            let evidence = [ext | ext@(MstgExternal key _ _ _ _ _) <- exts, key == fun]
                expected lf dead = [MstgExternal fun (toInteger n) lf "other"
                                      (Just [MstgRep "lifted"]) dead]
            in evidence == expected "function" (Just True)
               || (evidence == expected "absent" Nothing && wiredRuntimeError row)
      _ -> False
    -- Note [Wired runtime errors with no LF info]
    -- GHC.Core.Make.mkRuntimeErrorId gives these wired-in Ids a
    -- diverging signature at one Addr# argument. A wired-in reference
    -- can have no LF info in the importing module, so deadEndFieldExt
    -- emits no advisory flag. Require its exact pinned identity, an
    -- unambiguous matching import and the canonical archive signature.
    -- A linked definition always takes precedence above. The return
    -- guard below also applies if an archive violates the contract.
    wiredRuntimeError row =
      irArity row == 1 && irArgReps row == ["addr"]
      && irResReps row == Just ["lifted"]
      && irIdent row `elem`
           [ MstgIdent (Just "ghc-internal")
               (Just "GHC.Internal.Control.Exception.Base") "v" name Nothing Nothing
           | name <- ["recSelError", "recConError", "patError", "typeError",
                      "noMethodBindingError", "nonExhaustiveGuardsError"] ]
    declBottom owner visited cb = case rhsBodyOf (cbRhs cb) of
      Just body -> exprBottom owner visited body
      Nothing -> False
    -- Archive branch, reached only with no linked declaration:
    -- exact canonical key in the marked set, a linked 'SlotCaf'
    -- slot for that key, no function import row for the identity,
    -- and exactly one external -- the pinned nullary lifted thunk
    -- shape (arity 0, @lf "thunk"@, reps @["lifted"]@, no dead-end
    -- key, which thunk externals cannot carry). Any mismatch
    -- refuses; the stamp alone never suffices.
    archiveBottomCaf ctx' i =
      Set.member (LM.identityKey (manifestIdent i)) (mcBottomCafs ctx')
        && slotVal == Just SlotCaf
        && matchImportIdx ctx' i == Nothing
        && [ext | ext@(MstgExternal key _ _ _ _ _) <- mcExts ctx', key == i]
             == [MstgExternal i 0 "thunk" "other"
                   (Just [MstgRep "lifted"]) Nothing]
      where
        slotVal = ssKind <$> lookupStaticSlot ctx' i
    bottomPrimops =
      ["raise#", "raiseDivZero#", "raiseOverflow#", "raiseUnderflow#"]

-- | Variable in tail position. Lexical locations win; a variable
-- with no lexical location falls back to its statics slot (top-level
-- @addr@\/@static@ values and lifted CAF cells have no lexical
-- location). A tail @MVar@ is lazy: the slot object is returned
-- unevaluated (a CAF cell stays a thunk; WHNF is the caller's
-- demand, entered at case\/apply sites). Slots carry reference
-- objects, so a word-position use is refused fail-closed rather
-- than widened from an @Addr@\/@Con@\/thunk cell.
--
-- Sole exception (Note [Statically proven bottom CAFs]): a @caf@
-- slot whose declaration 'isBottomCaf' is entered through the
-- CAF\/thunk protocol ('staticSlotLoad' plus 'forceEnter', exactly
-- the @lowerAppTail@ zero-argument demand) in any result shape.
-- Entry executes the CAF body, whose terminal raise transfer
-- propagates the original exception and never falls through, so
-- no reference-object value is ever delivered into a word or
-- tuple register; a non-bottom CAF keeps the strict refusal.
--
-- A known local function ('LFun') in tail position is a function
-- VALUE, never an implicit zero-argument call: it is returned as
-- the @Pap.ofFunction@ value (the @lowerRArg@\/@thunkRefLoad@
-- shape, a WHNF @Pap@; RTS @Pap.ofFunction@ admits only formal
-- arity >= 1, and 'LFun' binders are built only for closures with
-- arguments). Any word\/multi-result position refuses fail-closed.
lowerVarTail :: MCtx -> LEnv -> MstgIdent -> ResShape -> GenM [COp]
lowerVarTail ctx env ident res
  -- See Note [Erased coercionToken# in value position]: a lexically
  -- shadowed binder keeps its lexical meaning; only the unbound
  -- exact global with zero-width external evidence erases here.
  | erasedCoercionValue ctx ident
    , lookup (locKey ident) (leLocs env) == Nothing =
      erasedCoercionTail ctx ident [] res
  -- See Note [Erased proxy# in value position]: same unshadowed
  -- exact-global discipline as the coercionToken# guard above.
  | erasedProxyValue ctx ident
    , lookup (locKey ident) (leLocs env) == Nothing =
      erasedProxyTail ctx ident [] res
  | otherwise = case lookup (locKey ident) (leLocs env) of
    Nothing -> case (lookupStaticSlot ctx ident, res) of
      (Just _slot, ResR) -> deliverR <$> staticSlotLoad ctx ident
      (Just slot, _)
        | ssKind slot == SlotCaf && isBottomCaf ctx ident -> do
            -- See Note [Guarding dead-end tail calls]. An imported
            -- dead-end marker must not be trusted across an IR boundary.
            (guardOps, _) <- nonTailPrelude ctx ResR "bottomCafReturn" emptyEnv
              (const (pure [CFault 1 "dead-end CAF returned unexpectedly"]))
            ops <- staticSlotLoad ctx ident
            sSlot <- freshSlot SRef
            forceOps <- forceEnter sSlot
            pure (guardOps ++ ops ++ [CStoreRef sSlot] ++ forceOps)
      (Just _, _) -> refuseGen ("static slot in word position "
        ++ miName ident ++ " (" ++ closureCoverage ++ ")")
      (Nothing, ResR) -> deliverR <$> lowerRArg ctx env (MVarArg ident)
      (Nothing, _) -> refuseGen ("unbound variable " ++ miName ident)
    Just loc -> case (loc, res) of
      (LWParam slot, ResW) -> GenM (\st -> Right (deliverW [CLoadLong slot], st))
      (LJoin expected lab caps, actual)
        | expected == actual -> joinTailTransfer ctx env lab caps expected actual
        | otherwise -> refuseGen "join result shape mismatch"
      (LWExpr sub, ResW) -> deliverW <$> lowerWStraight ctx env sub
      (LWField con idx, ResW) ->
        deliverW <$> lowerWField con idx
      (LRParam slot, ResR) -> GenM (\st -> Right (deliverR [CLoadRef slot], st))
      (LRJava slot, ResR) -> GenM (\st -> Right (deliverR [CLoadRef slot], st))
      (LFun _, ResR) -> deliverR <$> lowerRArg ctx env (MVarArg ident)
      _ -> refuseGen ("variable lane mismatch " ++ miName ident)

-- | Tail transfer to a shared join worker (Note [Shared join
-- workers]): reload every stored capture from its current lexical
-- location and tail-call the worker label through 'lowerCallTail',
-- which installs the lanes in the fiber banks, sets @f.next@ and
-- bounces on the fuel-checked @CIReturn@ -- no Java recursion, and
-- a suspension inside the worker resumes there. A capture absent
-- from the current environment refuses fail-closed (the old
-- expansion restored the bind-time scope explicitly; the stored
-- keys are exactly that scope's captures). Word captures ride
-- 'lowerWArg' (a recomputable @LWExpr@ recomputes here, exactly as
-- it recomputed at each inline expansion); reference captures ride
-- 'lowerRArg' unevaluated, as before.
joinTailTransfer :: MCtx -> LEnv -> Int -> [(LocKey, String)]
                 -> ResShape -> ResShape -> GenM [COp]
joinTailTransfer ctx env lab caps expected actual = do
  _ <- mapM checkCap caps
  lowerCallTail ctx env (CalLabel lab nw nr reps expected)
    [MVarArg (keyIdent k) | (k, _) <- caps] actual
  where
    reps = map snd caps
    nw = length [() | rep <- reps, Set.member rep wordLaneReps]
    nr = length [() | rep <- reps, Set.member rep refLaneReps]
    keyIdent (u, m, ns, n, parent, ordinal) =
      MstgIdent u m ns n parent ordinal
    checkCap (k, _rep) = case lookup k (leLocs env) of
      Just _ -> pure ()
      Nothing -> refuseGen ("join capture not in scope " ++ show k
        ++ " (" ++ closureCoverage ++ ")")

-- | Straight-line word expression onto the stack (no calls or cases;
-- those split the block and never appear here).
--
-- Note [Literal and wrapper word expressions (litword)]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Probe22's thirteen @word expression shape@ failures ride this
-- lane through @LWExpr@ word thunks: @FloatBits@\/@DoubleBits@
-- literal bodies (@$wrationalToDouble@, @$w$sfromRat''@ and the
-- float twins, whose cases bottom out in a zero-bit FP literal)
-- push their exact bits through 'fpLitWordValue', and single
-- word-rep @RubbishLit@ bodies push the lane zero (the
-- 'lowerWArg' row) -- the identical rows the tail lane applies
-- in 'lowerLitTail', so width semantics never differ by lane.
-- A nested @LWExpr@ variable recomputes through its own straight
-- expression, a tick is transparent (as in 'lowerTail'), and a
-- non-recursive let elaborates its binds through
-- 'lowerNonRecBinds' (the same prefix the tail let emits: word
-- thunks register @LWExpr@ locations with no ops, reference
-- thunks materialize their cells) before the body recomputes
-- straight-line. Calls and cases still refuse fail-closed:
-- they split the block and cannot leave a value on this stack.
lowerWStraight :: MCtx -> LEnv -> MstgExpr -> GenM [COp]
lowerWStraight ctx env sub = case sub of
  MVar v -> do
    loc2 <- lookupLoc env v
    case loc2 of
      LWParam slot -> GenM (\st -> Right ([CLoadLong slot], st))
      LWField con idx -> GenM (\st -> Right (lowerWFieldOps con idx, st))
      LWExpr sub2 -> lowerWStraight ctx env sub2
      _ -> refuseGen "nested word variable"
  MLit (NumberLit typ raw) -> do
    n <- liftEither (wordLitValue typ raw)
    GenM (\st -> Right ([CPushLong n], st))
  MLit (CharLit raw) -> do
    n <- liftEither (charLitWord raw)
    GenM (\st -> Right ([CPushLong n], st))
  MLit (FloatBits bits) -> do
    n <- liftEither (fpLitWordValue True bits)
    GenM (\st -> Right ([CPushLong n], st))
  MLit (DoubleBits bits) -> do
    n <- liftEither (fpLitWordValue False bits)
    GenM (\st -> Right ([CPushLong n], st))
  MLit (RubbishLit reps) | wordRubbishLit reps ->
    GenM (\st -> Right ([CPushLong 0], st))
  MTick _ inner -> lowerWStraight ctx env inner
  MLet False binds body -> straightLet binds body
  MLetNoEscape False binds body -> straightLet binds body
  MOp (MPrimOp name) args reps _
    | Just gen <- lowerFpBinary ctx env name args (map repSpelling reps) -> gen
  MOp (MPrimOp name) args reps _
    | Just gen <- lowerInt64Ops ctx env name args (map repSpelling reps) -> gen
  MOp op args _ _ -> lowerClosurePrimop ctx env op args
  _ -> refuseGen "word expression shape"
  where
    straightLet binds body = do
      (env', prefix) <- lowerNonRecBinds ctx env binds
      rest <- lowerWStraight ctx env' body
      GenM (\st -> Right (prefix ++ rest, st))

-- | Re-read an immutable word field.
lowerWField :: Int -> Int -> GenM [COp]
lowerWField con idx = GenM (\st -> Right (lowerWFieldOps con idx, st))

-- | Word field read instructions.
lowerWFieldOps :: Int -> Int -> [COp]
lowerWFieldOps con idx =
  [ CLoadRef con, CCheckCast "ghcjvm/rts/Con", CPushInt idx
  , CInvokeVirtual "ghcjvm/rts/Con" "word" "(I)J" ]

-- | Word argument (trivial by ANF): variable or numeric literal.
--
-- Note [Word-lane literal arguments beyond numbers]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Three further literal shapes legitimately ride the word lane,
-- each through an already-approved path in this module or the Java
-- legs (validated against the pinned corpus in
-- @demo-bootlib\/docs@; probe16's eight @non-numeric word
-- argument@ failures):
--
-- * @FloatBits@ \/ @DoubleBits@: @Float#@\/@Double#@ values ride
--   the word lane as raw IEEE bits, pushed exactly as
--   'fpOperandBits' pushes them for FP primop operands (canonical
--   lowercase zero-padded hex via 'hexBitsValueFp'; binary32
--   zero-extended, binary64 through 'signed64Fp'). Corpus shape:
--   a @FloatBits \\\"3f800000\\\"@ argument to the @float@ formal of
--   @$wgo@ in @GHC.Internal.Float.$w$cenumFrom1@ (and kin), a
--   @DoubleBits \\\"0000000000000000\\\"@ argument in
--   @GHC.Internal.Bignum.Backend.Native.bignat_encode_double@.
--   Callers that know the expected FP width ('fpOperandBits',
--   'lowerConValue') still refuse the wrong width before this
--   lane is reached; a non-canonical spelling refuses here.
-- * @RubbishLit [rep]@: exactly one rep of int\/word width lowers
--   to the lane zero, mirroring the Java @Admission@ narrow row
--   and @Codegen.literal@ (@Val(null, 0L)@): GHC plants rubbish
--   only where the value is never inspected (corpus:
--   @RubbishLit [\\\"int\\\"]@ \/ @[\\\"int32\\\"]@ fields of
--   @EventManager@ in @GHC.Internal.Event.Manager.$wstep@).
--   Zero, multi-rep, float\/double, and reference-lane rubbish
--   refuse here (the reference shapes refuse in 'lowerRArg').
--
-- Every other literal (string, label, null-addr, void rubbish)
-- keeps the @non-numeric word argument@ refusal: no native
-- address is constructed on this lane.
lowerWArg :: MCtx -> LEnv -> MstgArg -> GenM [COp]
lowerWArg ctx env arg = case arg of
  MVarArg ident -> do
    loc <- lookupLoc env ident
    case loc of
      LWParam slot -> GenM (\st -> Right ([CLoadLong slot], st))
      LWExpr sub -> lowerWStraightArg sub
      LWField con idx -> lowerWField con idx
      _ -> refuseGen ("word argument is a reference " ++ miName ident)
  MLitArg (NumberLit typ raw) -> do
    n <- liftEither (wordLitValue typ raw)
    GenM (\st -> Right ([CPushLong n], st))
  MLitArg (CharLit raw) -> do
    n <- liftEither (charLitWord raw)
    GenM (\st -> Right ([CPushLong n], st))
  MLitArg (FloatBits bits) -> case hexBitsValueFp 8 bits of
    Just n -> GenM (\st -> Right ([CPushLong n], st))
    Nothing -> refuseGen ("bad FloatBits word argument " ++ bits
      ++ " (" ++ closureCoverage ++ ")")
  MLitArg (DoubleBits bits) -> case hexBitsValueFp 16 bits of
    Just n -> GenM (\st -> Right ([CPushLong (signed64Fp n)], st))
    Nothing -> refuseGen ("bad DoubleBits word argument " ++ bits
      ++ " (" ++ closureCoverage ++ ")")
  MLitArg (RubbishLit reps)
    | isWordRubbish (map repSpelling reps) ->
        GenM (\st -> Right ([CPushLong 0], st))
  MLitArg _ -> refuseGen "non-numeric word argument"
  where
    lowerWStraightArg sub = case sub of
      MVar v -> lowerWArg ctx env (MVarArg v)
      MLit lit -> lowerWArg ctx env (MLitArg lit)
      MOp (MPrimOp name) args reps _
        | Just gen <- lowerInt64Ops ctx env name args (map repSpelling reps) -> gen
      MOp op args _ _ -> lowerClosurePrimop ctx env op args
      _ -> refuseGen "word argument shape"
    -- The Java @Admission@\/@Codegen@ rubbish row verbatim:
    -- exactly one rep, of int\/word width only.
    isWordRubbish reps = case reps of
      [rep] -> rep `elem`
        [ "int", "int8", "int16", "int32", "int64"
        , "word", "word8", "word16", "word32", "word64" ]
      _ -> False

-- Note [Compact-region plain primops: New, Resize, Size]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Family: exactly @compactNew#@ (@Word# -> State# -> (# State#,
-- Compact# #)@, @"unlifted"@), @compactResize#@ (@Compact# ->
-- Word# -> State# -> State#@, @[]@) and @compactSize#@
-- (@Compact# -> State# -> (# State#, Word# #)@, @["word"]@),
-- mirroring the Java @CompactRegionFamily@ plain emitters onto
-- @ghcjvm\\/rts\\/CompactRegionOps@ one static call each:
-- @newRegion(J)Object@ leaves the single @unlifted@ carrier,
-- @resize(Object;J)V@ leaves the empty stack, and
-- @size(Object)J@ leaves the single @word@ long. No @checkcast@:
-- the RTS entries own carrier refusal synchronously
-- (@requireRegion@), exactly as the Java emitters load the carrier
-- unchecked. The size operand rides the word lane
-- ('lowerWArg'); the region carrier must be a variable (the ANF
-- shape every pinned occurrence takes) and rides 'lowerRArg'. The
-- trailing @State#@ must be the erased token
-- ('primStateToken'). The remaining assigned rows
-- (@compactContains#@, @compactContainsAny#@,
-- @compactAllocateBlock#@) return an @Abi@ status and stage their
-- answer in the fiber bank, so they are terminal transfers in
-- 'lowerCompactTransfer' below, never plain calls here. Every
-- other @compact*@ spelling is outside this family ('Nothing').

-- | Lower one compact-region plain primop. The name is the bare
-- primop spelling and the last argument is the exact physical
-- result reps (void filtered). 'Nothing' means the name is
-- outside the family above; a malformed in-family call is
-- @Just (refuseGen ...)@. On success the instructions leave a
-- single reference for @compactNew#@, a single @long@ for
-- @compactSize#@, or the empty stack for @compactResize#@.
lowerCompactBasic :: MCtx -> LEnv -> String -> [MstgArg] -> [String]
                  -> Maybe (GenM [COp])
lowerCompactBasic ctx env name args resReps
  | name == "compactNew#" = Just $ do
      _ <- checkRes ["unlifted"]
      case args of
        [sizeArg, stArg] -> do
          _ <- checkState stArg
          sizeOps <- lowerWArg ctx env sizeArg
          pure (sizeOps
            ++ [CInvokeStatic "ghcjvm/rts/CompactRegionOps" "newRegion"
                  "(J)Ljava/lang/Object;"])
        _ -> refuseArity "want 2 ([Word#, State#])"
  | name == "compactResize#" = Just $ do
      _ <- checkRes []
      case args of
        [regArg, sizeArg, stArg] -> do
          _ <- checkState stArg
          regOps <- refVarOps "region" regArg
          sizeOps <- lowerWArg ctx env sizeArg
          pure (regOps ++ sizeOps
            ++ [CInvokeStatic "ghcjvm/rts/CompactRegionOps" "resize"
                  "(Ljava/lang/Object;J)V"])
        _ -> refuseArity "want 3 ([Compact#, Word#, State#])"
  | name == "compactSize#" = Just $ do
      _ <- checkRes ["word"]
      case args of
        [regArg, stArg] -> do
          _ <- checkState stArg
          regOps <- refVarOps "region" regArg
          pure (regOps
            ++ [CInvokeStatic "ghcjvm/rts/CompactRegionOps" "size"
                  "(Ljava/lang/Object;)J"])
        _ -> refuseArity "want 2 ([Compact#, State#])"
  | otherwise = Nothing
  where
    checkRes want
      | resReps == want = pure ()
      | otherwise = refuseGen ("compact " ++ name ++ " result reps "
          ++ show resReps ++ ": want " ++ show want)
    checkState stArg
      | primStateToken env stArg = pure ()
      | otherwise = refuseGen ("compact " ++ name
          ++ " state argument is not the erased State# token")
    refVarOps _ arg@(MVarArg _) = lowerRArg ctx env arg
    refVarOps what _ = refuseGen ("compact " ++ name ++ " " ++ what
      ++ " argument must be a variable")
    refuseArity want = refuseGen ("compact " ++ name ++ " arity: "
      ++ want ++ ", saw " ++ show (length args))

-- Note [Compact-block primops are terminal transfers]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Family: exactly @compactContains#@ (@Compact# -> a -> State#
-- -> (# State#, Int# #)@, @["int"]@), @compactContainsAny#@
-- (@a -> State# -> (# State#, Int# #)@, @["int"]@) and
-- @compactAllocateBlock#@ (@Word# -> Addr# -> State# ->
-- (# State#, Addr# #)@, @["addr"]@), mirroring the Java
-- @CompactRegionFamily@ codegen-owned handlers onto
-- @ghcjvm\\/rts\\/CompactBlockOps@. Each RTS entry takes the
-- running fiber (@CLoadRef 1@) first, stages its answer in the
-- bank (@w[0]@ for the two membership bits, @r[0]@ for the
-- allocated block handle) and returns an @Abi@ status -- @RETURN@
-- on success, @FAULT@ (9) through @Fiber.fault@ on a bad carrier
-- or bad previous block. No @checkcast@ is emitted: the RTS kind
-- gates refuse precisely while a cast would throw uncaught on
-- the fiber thread. The emitted sequence is the Java
-- @dispatchSimple@ shape in terminal form: store the status,
-- return it unchanged on @FAULT@, and deliver the staged bank
-- with the full @CPushInt 2, CIReturn@ otherwise -- straight-line,
-- like @deRefWeak#@: no bounce, no resume frame, no parking.
-- Region and value operands must be variables on the reference
-- lane; the size rides the word lane ('lowerWArg', variable or
-- literal, never a reference); the previous-block operand is an
-- @addr@ variable or the @nullAddr#@ literal, both of which the
-- RTS entry accepts. The trailing @State#@ must be the erased
-- token ('primStateToken'); physical result reps (void filtered)
-- are checked strictly. All other @compact*@ rows
-- (@compactGetFirstBlock#@ etc.) are outside this family.

-- | Lower one compact-block primop as a terminal transfer (see
-- Note [Compact-block primops are terminal transfers]). The op
-- is the full 'MstgOp' and the last argument the declared result
-- reps with void included; physical reps are derived by filtering
-- void here. 'Nothing' means the op is outside the family; a
-- malformed in-family call is @Just (refuseGen ...)@. The emitted
-- sequence ends in @CIReturn@ on every path and leaves the answer
-- in the fiber bank; the wiring caller owns the strict
-- result-rep check at the @MOp@ site.
lowerCompactTransfer :: MCtx -> LEnv -> MstgOp -> [MstgArg] -> [MstgRep]
                     -> Maybe (GenM [COp])
lowerCompactTransfer ctx env (MPrimOp name) args reps
  | name == "compactContains#" = Just $ do
      _ <- checkRes ["int"]
      case args of
        [regArg, valArg, stArg] -> do
          _ <- checkState stArg
          regOps <- refVarOps "region" regArg
          valOps <- refVarOps "value" valArg
          statusTail ([CLoadRef 1] ++ regOps ++ valOps
            ++ [ CInvokeStatic "ghcjvm/rts/CompactBlockOps" "contains"
                   "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)I" ])
        _ -> refuseArity "want 3 ([Compact#, a, State#])"
  | name == "compactContainsAny#" = Just $ do
      _ <- checkRes ["int"]
      case args of
        [valArg, stArg] -> do
          _ <- checkState stArg
          valOps <- refVarOps "value" valArg
          statusTail ([CLoadRef 1] ++ valOps
            ++ [ CInvokeStatic "ghcjvm/rts/CompactBlockOps" "containsAny"
                   "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I" ])
        _ -> refuseArity "want 2 ([a, State#])"
  | name == "compactAllocateBlock#" = Just $ do
      _ <- checkRes ["addr"]
      case args of
        [sizeArg, prevArg, stArg] -> do
          _ <- checkState stArg
          sizeOps <- lowerWArg ctx env sizeArg
          prevOps <- addrOps prevArg
          statusTail ([CLoadRef 1] ++ sizeOps ++ prevOps
            ++ [ CInvokeStatic "ghcjvm/rts/CompactBlockOps" "allocateBlock"
                   "(Lghcjvm/rts/Fiber;JLjava/lang/Object;)I" ])
        _ -> refuseArity "want 3 ([Word#, Addr#, State#])"
  | otherwise = Nothing
  where
    physical = filter (not . isVoidRep) (map repSpelling reps)
    checkRes want
      | physical == want = pure ()
      | otherwise = refuseGen ("compact " ++ name ++ " result reps "
          ++ show physical ++ ": want " ++ show want)
    checkState stArg
      | primStateToken env stArg = pure ()
      | otherwise = refuseGen ("compact " ++ name
          ++ " state argument is not the erased State# token")
    refVarOps _ arg@(MVarArg _) = lowerRArg ctx env arg
    refVarOps what _ = refuseGen ("compact " ++ name ++ " " ++ what
      ++ " argument must be a variable")
    addrOps arg@(MVarArg _) = lowerRArg ctx env arg
    addrOps arg@(MLitArg NullAddrLit) = lowerRArg ctx env arg
    addrOps _ = refuseGen ("compact " ++ name
      ++ " previous argument must be an addr variable or nullAddr#")
    refuseArity want = refuseGen ("compact " ++ name ++ " arity: "
      ++ want ++ ", saw " ++ show (length args))
    statusTail callOps = do
      slot <- freshSlot SInt
      lOk <- freshLabel "compactok"
      pure (callOps
        ++ [ CStoreInt slot, CLoadInt slot, CPushInt 9, CIfCmpNe lOk
           , CLoadInt slot, CIReturn, CLabel lOk, CPushInt 2, CIReturn ])
lowerCompactTransfer _ _ _ _ _ = Nothing

-- Note [Other-thread allocation counter set is a state-only transfer]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Family: exactly @setOtherThreadAllocationCounter#@
-- (@MPrimOp@, @Int64# -> ThreadId# -> State# RealWorld -> State#
-- RealWorld@, pinned @primops.txt.pp@ shape; the
-- @GHC.Internal.PrimopWrappers@ corpus occurrence stages
-- @[int64, unlifted, void#]@ with @result_reps []@ -- final47
-- @unsupported primop@ / closure41 row). The production RTS leg is
-- @ghcjvm\/rts\/AllocationCounterOps.setOther(Fiber;JObject)I@: the
-- running fiber rides slot 1, the signed Int64 byte value rides the
-- long lane ('lowerWArg', so reference values refuse there), and the
-- @ThreadId#@ carrier rides the reference lane opaquely from a
-- variable ('lowerRArg') -- no @checkcast@, exactly as the Java
-- @AllocationCounterFamily.emitSetOther@ handler: the RTS kind gate
-- refuses an unresolvable carrier (null, non-@ThreadId@, or a holder
-- naming no fiber) by recording @REFUSED@ via @Fiber.fault@ and
-- returning @Abi.FAULT@ (9) without touching any counter, while a
-- resolvable target takes the raw store (flushing the nursery buffer
-- first iff the target is the running fiber). The emitted sequence
-- is the Java @dispatchSimple@ fault branch in this tier's stack
-- discipline: store the status, return it unchanged on @FAULT@, and
-- on success fall through with the empty stack a @[]@ state-only
-- result leaves (the @MOp@ wiring owns the strict result check and
-- the terminal @RETURN@ delivery for tail\/multi scrutinees). The
-- trailing @State#@ must be the erased token ('primStateToken');
-- result reps arrive void-filtered and must be exactly @[]@.
--
-- Deliberately absent, with reasons verified against the pinned
-- sources rather than approximated:
--
-- * @stg_getOtherThreadAllocationCounterzh@ is a @foreign import
--   prim@ (@MPrimCall@, @AllocationLimitHandler@), not a
--   @GHC.Internal.PrimopWrappers@ primop, and it does not occur in
--   the pinned 207\/423 corpus: @AllocationCounterOps.readOther@
--   signals an unresolvable carrier by throwing
--   @IllegalStateException REFUSED@, which the Java
--   @Codegen.emitAllocCounter@ catches and converts to
--   @Fiber.fault@. 'COp' has no try\/catch form, so that refusal
--   channel cannot be expressed in this tier; the getter stays
--   outside this family ('Nothing' for that spelling) until a
--   primcall tier with exception handling owns it.
-- * @setThreadAllocationCounter#@ (current thread) is already owned
--   by the terminal 'lowerThreadCounters' family over
--   @AllocationCounterOps.setCurrent@; no second entry is emitted.
-- * The remaining @PrimopWrappers@ thread rows (@myThreadId#@,
--   @isCurrentThreadBound#@, @listThreads#@, @labelThread#@,
--   @threadStatus#@, @killThread#@) are already owned by
--   'lowerThreadQueries', 'lowerThreadMulti' and
--   'lowerForkTransfer' respectively.
--
-- | Lower the other-thread allocation-counter setter. The name is
-- the bare primop spelling and the last argument is the exact
-- physical result reps (void filtered). 'Nothing' means the name
-- is outside the family above; a malformed in-family call is
-- @Just (refuseGen ...)@. On success the instructions leave the
-- empty stack for the @[]@ state-only result (the @FAULT@ branch
-- returns its status immediately, as in the Java handler).
lowerOtherThread :: MCtx -> LEnv -> String -> [MstgArg] -> [String]
                 -> Maybe (GenM [COp])
lowerOtherThread ctx env name args resReps
  | name /= "setOtherThreadAllocationCounter#" = Nothing
  | otherwise = Just $ do
      _ <- checkRes []
      case args of
        [vArg, tidArg@(MVarArg _), stArg] -> do
          _ <- checkState stArg
          vOps <- lowerWArg ctx env vArg
          tidOps <- lowerRArg ctx env tidArg
          status <- freshSlot SInt
          lOk <- freshLabel "allocotherok"
          pure ([CLoadRef 1] ++ vOps ++ tidOps
            ++ [ CInvokeStatic "ghcjvm/rts/AllocationCounterOps" "setOther"
                   "(Lghcjvm/rts/Fiber;JLjava/lang/Object;)I"
               , CStoreInt status, CLoadInt status, CPushInt 9
               , CIfCmpNe lOk, CLoadInt status, CIReturn, CLabel lOk ])
        [_, _, _] -> refuseGen ("other-thread " ++ name
          ++ " ThreadId# argument must be a variable")
        _ -> refuseArity "want 3 ([Int64#, ThreadId#, State#])"
  where
    checkRes want
      | resReps == want = pure ()
      | otherwise = refuseGen ("other-thread " ++ name ++ " result reps "
          ++ show resReps ++ ": want " ++ show want)
    checkState stArg
      | primStateToken env stArg = pure ()
      | otherwise = refuseGen ("other-thread " ++ name
          ++ " state argument is not the erased State# token")
    refuseArity want = refuseGen ("other-thread " ++ name ++ " arity: "
      ++ want ++ ", saw " ++ show (length args) ++ " args")

-- Note [Byte-offset scalar word-lane primops: Word8ArrayAs*]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Family: exactly the remaining scalar @Word8ArrayAs*@ rows of the
-- Java compiler's @ByteArrayFamily@ @INDEX_PAIRS@ \/@WRITE_ROWS@
-- tables and @Primops@ specs (@closure41.tsv@: every row in
-- @GHC.Internal.PrimopWrappers@), namely, for each of @Char@,
-- @WideChar@, @Int@, @Int16@, @Int64@, @Word64@, @Float@, @Double@:
-- @index*@ (pure), @read*@ (stateful) and @write*@ (stateful).
-- Each mirrors the Java @baIndex@ \/@baWrite@ shape onto the typed
-- @ghcjvm.rts.ByteArrayOps@ overload (carrier, @checkcast
-- ghcjvm\/rts\/ByteArray@, byte offset, value, @invokestatic@; no
-- scaling, masking, casting or bounds logic here -- the RTS entry
-- owns all of it, @checkSize(off)@ included; the second operand is a
-- byte offset, never an element index):
--
-- * @Char@ -> @asChar@ \/ @writeAsChar@ (@["word"]@; 1-byte
--   zero-extended lane), @WideChar@ -> @asWideChar@ \/
--   @writeAsWideChar@ (@["word"]@; the 4-byte lane),
--   @Int@ -> @asInt@ \/ @writeAsInt@ (@["int"]@; 8-byte lane),
--   @Int16@ -> @asInt16@ \/ @writeAsInt16@ (@["int16"]@),
--   @Int64@ -> @asInt64@ \/ @writeAsInt64@ (@["int64"]@),
--   @Word64@ -> @asWord64@ \/ @writeAsWord64@ (@["word64"]@): all
--   raw @long@ in \/ out exactly as the typed RTS overloads read or
--   narrow the bytes.
-- * @Float@ -> @asFloatBits@ \/ @writeAsFloatBits@ (@["float"]@)
--   and @Double@ -> @asDoubleBits@ \/ @writeAsDoubleBits@
--   (@["double"]@): the raw-bits @long@ lane, masked to 32 bits for
--   @Float@ inside the RTS entry, bit-preserving inside the entry
--   for @Double@.
--
-- Deliberately absent ('Nothing' below): the @Addr@ rows
-- (@ByteArrayPointerOps@, excluded from this assignment), the pure
-- @indexWord8ArrayAsWord#@ owned by 'byteArrayWordLoadCall', and the
-- @Word16@ \/ @Int32@ \/ @Word32@ \/ @Word@ @As*@ rows already owned
-- by 'lowerByteExtra' -- no second entry is emitted for any of them
-- here. Result reps arrive void-filtered and are checked strictly
-- against the table below; the trailing @State#@ of a stateful form
-- emits no lane and must be the erased token ('primStateToken');
-- carriers must be variables (the ANF shape every pinned occurrence
-- takes) and offset\/value operands ride the word lane
-- ('lowerWArg'), so @Float@\/@Double@ values ride their raw bits.

-- | Lower one byte-offset scalar word-lane primop. The name is the
-- bare primop spelling and the last argument is the exact physical
-- result reps (void filtered). 'Nothing' means the name is outside
-- the family above; a malformed in-family call is
-- @Just (refuseGen ...)@. On success the instructions leave a single
-- @long@ for a pure\/stateful read or the empty stack for a
-- state-only write.
lowerByteAsExtra :: MCtx -> LEnv -> String -> [MstgArg] -> [String]
               -> Maybe (GenM [COp])
lowerByteAsExtra ctx env name args resReps =
  case lookup name byteAsExtraSpecs of
    Nothing -> Nothing
    Just (meth, wantArity, wantReps) -> Just $ do
      _ <- liftEither (if resReps == wantReps then Right ()
        else Left ("byte-as-extra primop result reps " ++ name ++ ": want "
          ++ show wantReps ++ ", saw " ++ show resReps))
      _ <- liftEither (if length args == wantArity then Right ()
        else Left ("byte-as-extra primop arity " ++ name ++ ": want "
          ++ show wantArity ++ ", saw " ++ show (length args)))
      let desc = if wantArity == 4
            then "(Lghcjvm/rts/ByteArray;JJ)V"
            else "(Lghcjvm/rts/ByteArray;J)J"
          callOps = [CInvokeStatic "ghcjvm/rts/ByteArrayOps" meth desc]
      case (wantArity, args) of
        (2, [ba, off]) -> do
          baOps <- carrierOps ba
          offOps <- lowerWArg ctx env off
          pure (baOps ++ castOps ++ offOps ++ callOps)
        (3, [ba, off, st]) | primStateToken env st -> do
          baOps <- carrierOps ba
          offOps <- lowerWArg ctx env off
          pure (baOps ++ castOps ++ offOps ++ callOps)
        (4, [ba, off, val, st]) | primStateToken env st -> do
          baOps <- carrierOps ba
          offOps <- lowerWArg ctx env off
          valOps <- lowerWArg ctx env val
          pure (baOps ++ castOps ++ offOps ++ valOps ++ callOps)
        _ -> refuseGen ("byte-as-extra primop " ++ name
          ++ " arity/state: want " ++ show wantArity
          ++ " args with the erased state token where shown, saw "
          ++ show (length args) ++ " args")
  where
    -- (ByteArrayOps entry, physical arity, exact void-filtered reps).
    byteAsExtraSpecs =
      [ ("readWord8ArrayAsChar#", ("asChar", 3, ["word"]))
      , ("readWord8ArrayAsWideChar#", ("asWideChar", 3, ["word"]))
      , ("readWord8ArrayAsInt#", ("asInt", 3, ["int"]))
      , ("readWord8ArrayAsInt16#", ("asInt16", 3, ["int16"]))
      , ("readWord8ArrayAsInt64#", ("asInt64", 3, ["int64"]))
      , ("readWord8ArrayAsWord64#", ("asWord64", 3, ["word64"]))
      , ("readWord8ArrayAsFloat#", ("asFloatBits", 3, ["float"]))
      , ("readWord8ArrayAsDouble#", ("asDoubleBits", 3, ["double"]))
      , ("writeWord8ArrayAsChar#", ("writeAsChar", 4, []))
      , ("writeWord8ArrayAsWideChar#", ("writeAsWideChar", 4, []))
      , ("writeWord8ArrayAsInt#", ("writeAsInt", 4, []))
      , ("writeWord8ArrayAsInt16#", ("writeAsInt16", 4, []))
      , ("writeWord8ArrayAsInt64#", ("writeAsInt64", 4, []))
      , ("writeWord8ArrayAsWord64#", ("writeAsWord64", 4, []))
      , ("writeWord8ArrayAsFloat#", ("writeAsFloatBits", 4, []))
      , ("writeWord8ArrayAsDouble#", ("writeAsDoubleBits", 4, []))
      , ("indexWord8ArrayAsChar#", ("asChar", 2, ["word"]))
      , ("indexWord8ArrayAsWideChar#", ("asWideChar", 2, ["word"]))
      , ("indexWord8ArrayAsInt#", ("asInt", 2, ["int"]))
      , ("indexWord8ArrayAsInt16#", ("asInt16", 2, ["int16"]))
      , ("indexWord8ArrayAsInt64#", ("asInt64", 2, ["int64"]))
      , ("indexWord8ArrayAsWord64#", ("asWord64", 2, ["word64"]))
      , ("indexWord8ArrayAsFloat#", ("asFloatBits", 2, ["float"]))
      , ("indexWord8ArrayAsDouble#", ("asDoubleBits", 2, ["double"]))
      ]
    castOps = [CCheckCast "ghcjvm/rts/ByteArray"]
    carrierOps arg0 = case arg0 of
      MVarArg _ -> lowerRArg ctx env arg0
      _ -> refuseGen ("byte-as-extra primop carrier for " ++ name
        ++ " must be a variable")

-- Note [Parallel bit deposit\\/extract and mulIntMayOflo#]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Family: exactly @pdep#@\\/@pext#@ (64-bit @Word#@), @pdep64#@\\/
-- @pext64#@ (@Word64#@), @pdep8#@\\/@pdep16#@\\/@pdep32#@ and
-- @pext8#@\\/@pext16#@\\/@pext32#@ (@Word#@), and @mulIntMayOflo#@
-- (@Int# -> Int# -> Int#@). Validated against the pinned GHC
-- contract (@primops.txt.pp@: deposit takes the source bits
-- LSB-first into the mask positions, extract gathers the masked
-- source bits LSB-first into the low result bits, the narrow
-- spellings operating on the low 8\\/16\\/32 bits only; and
-- @mulIntMayOflo#@ returns zero only when no overflow is certain)
-- and the Java legs (@WordFamily.narrowPdep@\\/@narrowPext@, the
-- width-64 instances being @pdep#@\\/@pext#@\\/@pdep64#@\\/@pext64#@
-- via @Word64Ops@, and @IntFamily@'s @mulIntMayOflo#@ row). The
-- pinned corpus (@ghc-internal:GHC.Internal.PrimopWrappers@)
-- declares every row over two word-lane arguments with
-- @result_reps [word]@ (narrow and bare), @[word64]@
-- (@pdep64#@\\/@pext64#@) or @[int]@ (@mulIntMayOflo#@) -- the
-- final47 @unsupported primop@ failures this family removes.
--
-- Deposit\\/extract emit the JDK 25 @java.lang.Long.expand@\\/
-- @Long.compress@ intrinsics directly ((@JJ@)J): the Loader
-- (@Loader.JAVA_ALLOWLIST@) admits @java\\/lang\\/Long@ and
-- @java\\/lang\\/Math@ at class level with no method-level list,
-- exactly as the @Long.divideUnsigned@ and @Math.multiplyHigh@
-- calls already emitted by this module, and @WordFamily@
-- records both JDK 25 methods as present (@IntrinsicCandidate@).
-- @expand@ is the 64-bit @pdep#@ software emulation in the GHC
-- contract (LSB-first deposit at mask positions) and @compress@
-- its @pext#@ dual, so for width 64 the call is the whole
-- emission. For the narrow spellings both operands are first
-- masked to the low width bits (@land@ with @2^width-1@): bits at
-- or above the width are never visited and the result stays in
-- the low width bits, exactly the Java narrow loops, whose upper
-- result bits likewise stay zero.
--
-- @mulIntMayOflo#@ mirrors @IntFamily@ verbatim in this tier's
-- register discipline (the @lowerTimesInt2@ flag computation):
-- operands stored to fresh locals first, the truncated low
-- product by @lmul@, the signed high half by
-- @Math.multiplyHigh@, and the exact sign-extension test
-- @high /= low >> 63@ (arithmetic shift) selected branch-free as
-- @nonzero(lcmp)@ on the widened comparison. The result is the
-- exact overflow indicator (1 iff the 128-bit product does not
-- fit in 64 bits), which refines -- and so satisfies -- GHC's
-- conservative contract (zero only on certain no-overflow).
--
-- The declared result must be exactly the row's single rep above;
-- operands ride the word lane through 'lowerWArg', which refuses
-- reference\\/void variables. On success the instructions leave
-- a single @long@ on the stack.
lowerBitDeposit :: MCtx -> LEnv -> String -> [MstgArg] -> [String]
                -> Maybe (GenM [COp])
lowerBitDeposit ctx env name args reps
  | name `notElem` bitDepositNames && name /= "mulIntMayOflo#" = Nothing
  | name == "mulIntMayOflo#" = Just $ case (args, reps) of
      ([aArg, bArg], ["int"]) -> do
        xSlot <- freshSlot SLong
        ySlot <- freshSlot SLong
        hiSlot <- freshSlot SLong
        loSlot <- freshSlot SLong
        aOps <- lowerWArg ctx env aArg
        bOps <- lowerWArg ctx env bArg
        pure (aOps ++ [CStoreLong xSlot]
              ++ bOps ++ [CStoreLong ySlot]
              ++ [ CLoadLong xSlot, CLoadLong ySlot
                 , CInvokeStatic "java/lang/Math" "multiplyHigh" "(JJ)J"
                 , CStoreLong hiSlot
                 , CLoadLong xSlot, CLoadLong ySlot, CLMul
                 , CStoreLong loSlot
                 , CLoadLong hiSlot, CLoadLong loSlot, CPushInt 63
                 , CLShr, CLCmp, CI2L, CDup2, CLNeg, CLOr
                 , CPushInt 63, CLShrL ])
      _ | reps /= ["int"] -> refuseGen
            ("bit-deposit primop " ++ name ++ " declares a non-int result ("
              ++ closureCoverage ++ ")")
        | otherwise -> refuseGen
            ("bit-deposit primop arity " ++ name ++ ": want 2, saw "
              ++ show (length args) ++ " (" ++ closureCoverage ++ ")")
  | otherwise = Just $ case (args, reps) of
      ([aArg, bArg], [wantRep]) | wantRep == resultRep -> do
        aOps <- lowerWArg ctx env aArg
        bOps <- lowerWArg ctx env bArg
        pure (aOps ++ widthMaskOps ++ bOps ++ widthMaskOps
              ++ [CInvokeStatic "java/lang/Long" depositMethod "(JJ)J"])
      _ | reps /= [resultRep] -> refuseGen
            ("bit-deposit primop " ++ name ++ " declares result reps "
              ++ show reps ++ ", want [" ++ resultRep ++ "] ("
              ++ closureCoverage ++ ")")
        | otherwise -> refuseGen
            ("bit-deposit primop arity " ++ name ++ ": want 2, saw "
              ++ show (length args) ++ " (" ++ closureCoverage ++ ")")
  where
    bitDepositRows =
      [ ("pdep#", 64, "word", "expand"), ("pext#", 64, "word", "compress")
      , ("pdep64#", 64, "word64", "expand"), ("pext64#", 64, "word64", "compress")
      , ("pdep8#", 8, "word", "expand"), ("pext8#", 8, "word", "compress")
      , ("pdep16#", 16, "word", "expand"), ("pext16#", 16, "word", "compress")
      , ("pdep32#", 32, "word", "expand"), ("pext32#", 32, "word", "compress") ]
    bitDepositNames = map (\(n, _, _, _) -> n) bitDepositRows
    rowOf n = case lookup n [ (nm, (w, r, m)) | (nm, w, r, m) <- bitDepositRows ] of
      Just row -> row
      Nothing -> (64, "word", "expand")
    width :: Int
    width = let (w, _, _) = rowOf name in w
    resultRep = let (_, r, _) = rowOf name in r
    depositMethod = let (_, _, m) = rowOf name in m
    widthMaskOps :: [COp]
    widthMaskOps
      | width >= 64 = []
      | otherwise = [CPushLong (2 ^ width - 1), CLAnd]

-- Note [Extra word-lane primops: negateInt64#]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Family: exactly @negateInt64#@ (@Int64# -> Int64#@), the one
-- 64-bit signed arithmetic spelling absent from 'lowerInt64Ops'
-- below. Validated against the Java legs: @PureWorkerLowering@
-- registers it @NEGNOT INT64 INT64 INT64@ and emits a raw @lneg@
-- (then @narrowResult@, passed through for @INT64@), and
-- @SizedFamily@ registers @negateInt64#@ as
-- @narrowed(lneg, 64, signed)@, where 'EmitterSupport.narrow' at
-- width 64 returns immediately -- so the emitted form is the raw
-- long negation with no mask or sign-extension sequence, exactly
-- @negateInt8#@'s width-64 boundary. GHC wraps on overflow:
-- @negateInt64# minBound == minBound@ by two's complement, which
-- @lneg@ reproduces bit-for-bit. Pinned-corpus occurrences
-- (@demo-bootlib\/docs@): @GHC.Internal.Int@ (@$fNumInt64_$cnegate@,
-- @$fNumInt64_$cabs@), @GHC.Internal.Word@
-- (@$fNumWord64_$cnegate@) and @GHC.Internal.Bignum.Integer@
-- (@integerToInt64#@, @integerToWord64#@), every one declared
-- @result_reps [int64]@ over one word-lane argument -- the probe16
-- @unsupported primop negateInt64#@ failures this family removes.
-- Narrow negations (@negateInt8#@ etc.) are already supported by
-- the straight narrow path and stay outside ('Nothing' below);
-- word negation has no GHC spelling and likewise refuses here.
-- The declared result must be exactly @[int64]@; the operand rides
-- the word lane through 'lowerWArg', which refuses reference\/void
-- variables, and the sequence leaves one long.
lowerExtraWords :: MCtx -> LEnv -> String -> [MstgArg] -> [String]
                -> Maybe (GenM [COp])
lowerExtraWords ctx env name args reps
  | name /= "negateInt64#" = Nothing
  | otherwise = Just $ case (args, reps) of
      ([aArg], ["int64"]) -> do
        aOps <- lowerWArg ctx env aArg
        pure (aOps ++ [CLNeg])
      _
        | reps /= ["int64"] -> refuseGen
            ("extra word primop " ++ name ++ " declares a non-int64 result ("
              ++ closureCoverage ++ ")")
        | otherwise -> refuseGen
            ("extra word primop arity " ++ name ++ ": want 1, saw "
              ++ show (length args) ++ " (" ++ closureCoverage ++ ")")

-- Note [Int64 primops on the long lane]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Family, validated against the Java @Primops.sizedSpecs@ table (the
-- authoritative @Spec@ shapes), @SizedFamily@ emitters and the
-- @PureWorkerLowering@ \/ @JvmDirectWorkerLowering@ legs: exactly
-- @plusInt64#@, @subInt64#@, @timesInt64#@, @quotInt64#@, @remInt64#@
-- (@binarySpec@ over @Rep.INT64@) and @uncheckedIShiftL64#@,
-- @uncheckedIShiftRA64#@, @uncheckedIShiftRL64#@ (@shiftSpec@:
-- @Int64# -> Int# -> Int64#@). Pinned-corpus occurrences
-- (@demo-bootlib\/docs@): @plusInt64#@ 10, @subInt64#@ 15,
-- @timesInt64#@ 1, @quotInt64#@ 7, @remInt64#@ 2,
-- @uncheckedIShiftL64#@ 8, @uncheckedIShiftRA64#@ 3, every one with
-- @result_reps [int64]@; @uncheckedIShiftRL64#@ has no corpus
-- occurrence but the identical Java spec\/emitter shape.
-- @quotInt64#@\/@remInt64#@ are corroborated (not invented):
-- @sizedSpecs@ registers both for signed 64-bit lanes and
-- @SizedFamily@ emits signed @ldiv@\/@lrem@ for every signed width,
-- mirrored by the @PureWorkerLowering@ DIV arm. Arithmetic mirrors
-- @EmitterSupport.narrowed@ at width 64, which is the identity
-- (@narrow@ returns immediately at 64 bits), so the emitted forms
-- are the raw long ops @ladd@\/@lsub@\/@lmul@\/@ldiv@\/@lrem@ with
-- no mask or sign-extension sequence. Shifts mirror
-- @EmitterSupport.shift@ verbatim: value, count, @l2i@, then
-- @lshl@\/@lshr@\/@lushr@ (the JVM masks the count to 6 bits).
-- A zero divisor faults through the JVM @ldiv@\/@lrem@ exactly as
-- the eager Java leg and the existing @quotInt#@\/@remInt#@ kernel
-- path; @MIN_VALUE \/ -1@ wraps, again per the JVM. Deliberately
-- outside this family ('Nothing' below, fail-closed at the caller):
-- @quotRemInt64#@ (@sizedSpecs@\/@SizedFamily@ emit the simultaneous
-- pair only below 64 bits) and @negateInt64#@ (not an assigned
-- member here). The declared result must be exactly @[int64]@;
-- operands ride the word lane through 'lowerWArg', which refuses
-- reference\/void variables, and the sequence leaves one long.
-- The straight-word lane ('lowerWStraight' and the @LWExpr@ row
-- of 'lowerWArg') routes here too, ahead of
-- 'lowerClosurePrimop' (whose arity table has no @Int64#@
-- arithmetic spellings): probe28's @plusInt64#@ in @$w$cmod@ and
-- @subInt64#@ in @$w$cdiv@ (both @result_reps [int64]@ over two
-- @int64@ operands in @GHC.Internal.Int@) recompute through that
-- lane, while the tail\/multi\/single-word lanes reach this
-- helper through 'statePrimop'.
lowerInt64Ops :: MCtx -> LEnv -> String -> [MstgArg] -> [String]
              -> Maybe (GenM [COp])
lowerInt64Ops ctx env name args reps
  | name `notElem` [ "plusInt64#", "subInt64#", "timesInt64#"
                   , "quotInt64#", "remInt64#"
                   , "uncheckedIShiftL64#", "uncheckedIShiftRA64#"
                   , "uncheckedIShiftRL64#" ] = Nothing
  | otherwise = Just $ case (args, reps) of
      ([aArg, bArg], ["int64"]) -> do
        aOps <- lowerWArg ctx env aArg
        bOps <- lowerWArg ctx env bArg
        opOps <- int64OpOps name
        pure (aOps ++ bOps ++ opOps)
      _
        | reps /= ["int64"] -> refuseGen
            ("int64 primop " ++ name ++ " declares a non-int64 result ("
              ++ closureCoverage ++ ")")
        | otherwise -> refuseGen
            ("int64 primop arity " ++ name ++ ": want 2, saw "
              ++ show (length args) ++ " (" ++ closureCoverage ++ ")")
  where
    int64OpOps :: String -> GenM [COp]
    int64OpOps prim = case prim of
      "plusInt64#" -> pure [CLAdd]
      "subInt64#" -> pure [CLSub]
      "timesInt64#" -> pure [CLMul]
      "quotInt64#" -> pure [CLDiv]
      "remInt64#" -> pure [CLRem]
      "uncheckedIShiftL64#" -> pure [CL2I, CLShl]
      "uncheckedIShiftRA64#" -> pure [CL2I, CLShr]
      "uncheckedIShiftRL64#" -> pure [CL2I, CLShrL]
      _ -> refuseGen ("int64 primop outside family " ++ prim
        ++ " (" ++ closureCoverage ++ ")")

-- Note [Floating-point math primops on the raw-bits word lane]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Family, validated against the Java legs (@NativeMathFamily@ for
-- the 34 libm-seam primops, @FloatFamily@\\/@DoubleFamily@ for
-- @sqrt*@, @IntFamily@ via @EmitterSupport.unsignedToFloating@ for
-- the unsigned conversions) and the pinned corpus (probe16:
-- @logFloat#@\\/@logDouble#@, @exp*@, @sin*@, @cos*@, @tan*@,
-- @asin*@, @acos*@, @atan*@, @sinh*@, @cosh*@, @tanh*@,
-- @asinh*@, @acosh*@, @atanh*@, @expm1*@, @log1p*@, @sqrt*@,
-- @powerFloat#@, @**##@, @word2Float#@\\/@word2Double#@, every one
-- one or two word-lane operands with @result_reps [float]@\\/
-- @[double]@): exactly thirty-eight spellings -- sixteen unary
-- stems on each carrier, the two powers, the two sqrts, and the
-- two unsigned word conversions. No other spelling (e.g. an
-- invented @atan2*@ primop, which is a Haskell-level case in GHC)
-- is in the family ('Nothing' below).
--
-- Where an @ghcjvm.rts.NativeMath@ wrapper exists it is preferred
-- (the integrator's rule and the seam the Java @NativeMathFamily@
-- owns): the 32 unary lanes and both powers call its
-- Loader-allowlisted @long@-lane method (@(J)J@\\/@(JJ)J@) directly
-- on the raw bits, with no decode\\/+re-encode at all -- exactly
-- the Java @lane@\\/@lane2@ emitters. The eight lanes Java routes
-- straight to @java.lang.Math@ (@exp@\\/@log@\\/@sin@\\/@cos@) are
-- NOT special-cased here: the @NativeMath@ facade is the canonical
-- wrapper and is preferred to the direct @Math@ method. PURE-profile
-- refusal inside the facade is the RTS's fail-closed behaviour,
-- never a silent fallback invented here. @sqrtFloat#@\\/
-- @sqrtDouble#@ have no @NativeMath@ wrapper, so they keep the
-- Java @directMath*(\"sqrt\")@ shape verbatim (@Math.sqrt@ is
-- correctly rounded; the float lane widens @f2d@, narrows @d2f@,
-- re-encodes, @i2l@, masks @0xFFFFFFFF@).
--
-- @word2Float#@\\/@word2Double#@ are admitted ONLY in the exact
-- canonical @EmitterSupport.unsignedToFloating@ form -- the sole
-- Java leg (@IntFamily@): a negative-signed word is halved with
-- its low bit OR-ed back as a sticky bit, converted signed, and
-- doubled (2.0d via its exact @0x4000000000000000@ bit pattern
-- through @longBitsToDouble@, 2.0f via @0x40000000@ through
-- @intBitsToFloat@ -- pure bit-pattern constants, no new COp
-- shape); a non-negative word converts with plain @l2f@\\/@l2d@.
-- The operand rides the word lane ('lowerWArg'), is stored to a
-- fresh long local first (both branches reload it), each branch
-- re-encodes to the raw-bits @long@ and stores it to a fresh
-- result local, so both joins sit at operand depth 0 as the
-- stack-map walk requires; success leaves a single @long@.
--
-- Note [Scalar fused multiply-add and min/max on the raw-bits lane]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Family, validated against the pinned primop specs
-- (@primops.txt.pp@: single-rounding @x*y+z@ and sign variants;
-- min/max with NaN-operand and signed-zero selection unspecified)
-- and both Java compiler legs (@FloatFamily@\\/@DoubleFamily@
-- @fusedMultiplyAdd@, @FloatLaneLowering.emitFpFma@,
-- @MinMaxFamily@): exactly @fmaddFloat#@, @fmsubFloat#@,
-- @fnmaddFloat#@, @fnmsubFloat#@ (@Float#@) and @fmaddDouble#@,
-- @fmsubDouble#@, @fnmaddDouble#@, @fnmsubDouble#@ (@Double#@)
-- -- three operands, one result -- plus @minFloat#@,
-- @maxFloat#@, @minDouble#@, @maxDouble#@ -- two operands, one
-- result. Corpus: @ghc-internal:GHC.Internal.PrimopWrappers@
-- carries every FMA spelling and @minFloat#@\\/@maxFloat#@
-- (final47), each with the exact arity and result reps below;
-- any other reps refuse.
--
-- Emission mirrors the Java legs on the shared raw-bits word
-- lane of 'lowerFpMath'\\/'lowerFpBinary': every operand decodes
-- through 'fpOperandBits' plus the Loader-allowlisted bit-cast
-- (@Float.intBitsToFloat \"(I)F\"@ after @l2i@, resp.
-- @Double.longBitsToDouble \"(J)D\"@; @java\/lang\/Math@ is in the
-- Loader allowlist), then the single-rounding
-- @Math.fma \"(FFF)F\"@\\/@Math.fma \"(DDD)D\"@ (resp.
-- @Math.min@\\/@Math.max@) combines them, and the result
-- re-encodes raw (@floatToRawIntBits@, @i2l@, masked
-- @0xFFFFFFFF@ low32; @doubleToRawLongBits@ full 64 bits), so
-- signed zeros, infinities and NaN payloads ride exactly as in
-- 'lowerFpBinary'. Sign variants negate BEFORE the fused call,
-- never after (a trailing negation flips an exact-zero sign):
-- @fmsub@ negates @z@, @fnmadd@\\/@fnmsub@ negate the SECOND
-- factor @y@ -- the operand bits the Java legs feed @Math.fma@,
-- so NaN payload propagation agrees lane-to-lane; negating @x@
-- instead would flip which payload survives when @x@ or @y@ is
-- NaN. Negation happens on the raw-bits lane (sign-bit xor)
-- before decode, bit-identical to the Java legs' @fneg@\\/@dneg@
-- on the decoded value for every pattern (finite, zero,
-- infinity, NaN payloads all flip only the sign bit). Min/max
-- follow @Math.min@\\/@Math.max@ exactly: a NaN operand
-- propagates, mixed zeros yield @-0@ for min and @+0@ for max
-- -- within the primop spec's unspecified NaN\\/signed-zero
-- selection and equal to Haskell @min@\\/@max@ on non-NaN rows.
--
-- | Lower one scalar fused multiply-add or min/max primop. The
-- name is the bare primop spelling and the last argument is the
-- exact physical result reps with void filtered out. 'Nothing'
-- means the name is outside the family; a malformed in-family
-- call (arity other than three for the FMA spellings, two for
-- min/max, declared reps other than @[float]@\\/@[double]@, or a
-- literal of the wrong FP width \\/ non-canonical hex spelling)
-- is @Just (refuseGen ...)@. On success the instructions leave
-- a single @long@ (the raw-bits word lane) on the stack.
lowerFmaOps :: MCtx -> LEnv -> String -> [MstgArg] -> [String]
            -> Maybe (GenM [COp])
lowerFmaOps ctx env name args reps
  | name `notElem` fmaNames && name `notElem` minMaxNames = Nothing
  | otherwise = Just $ case (args, reps) of
      ([xArg, yArg, zArg], [wantRep])
        | isFma && wantRep == resultRep -> do
          xOps <- fpOperandBits ctx env "fp-fma" name isFloat xArg
          yOps <- fpOperandBits ctx env "fp-fma" name isFloat yArg
          zOps <- fpOperandBits ctx env "fp-fma" name isFloat zArg
          pure (xOps ++ fpDecodeOps
                ++ yOps ++ fpNegSecondOps ++ fpDecodeOps
                ++ zOps ++ fpNegThirdOps ++ fpDecodeOps
                ++ [fmaCall] ++ fpEncodeOps)
      ([aArg, bArg], [wantRep])
        | not isFma && wantRep == resultRep -> do
          aOps <- fpOperandBits ctx env "fp-fma" name isFloat aArg
          bOps <- fpOperandBits ctx env "fp-fma" name isFloat bArg
          pure (aOps ++ fpDecodeOps ++ bOps ++ fpDecodeOps
                ++ [minMaxCall] ++ fpEncodeOps)
      _
        | reps /= [resultRep] -> refuseGen
            ("fp-fma " ++ name ++ " declares result reps " ++ show reps
              ++ ", want [" ++ resultRep ++ "] (" ++ closureCoverage ++ ")")
        | otherwise -> refuseGen
            ("fp-fma arity " ++ name ++ ": want " ++ show wantArity
              ++ ", saw " ++ show (length args)
              ++ " (" ++ closureCoverage ++ ")")
  where
    fmaStems = ["fmadd", "fmsub", "fnmadd", "fnmsub"]
    fmaNames =
      [stem ++ "Float#" | stem <- fmaStems]
        ++ [stem ++ "Double#" | stem <- fmaStems]
    minMaxNames = ["minFloat#", "maxFloat#", "minDouble#", "maxDouble#"]
    isFma = name `elem` fmaNames
    isFloat =
      name `elem` [stem ++ "Float#" | stem <- fmaStems]
        || name `elem` ["minFloat#", "maxFloat#"]
    resultRep = if isFloat then "float" else "double"
    wantArity :: Int
    wantArity = if isFma then 3 else 2
    fpDecodeOps
      | isFloat =
          [ CL2I, CInvokeStatic "java/lang/Float" "intBitsToFloat" "(I)F" ]
      | otherwise =
          [ CInvokeStatic "java/lang/Double" "longBitsToDouble" "(J)D" ]
    fpEncodeOps
      | isFloat =
          [ CInvokeStatic "java/lang/Float" "floatToRawIntBits" "(F)I"
          , CI2L, CPushLong 4294967295, CLAnd ]
      | otherwise =
          [ CInvokeStatic "java/lang/Double" "doubleToRawLongBits" "(D)J" ]
    -- Sign-bit xor on the raw-bits lane (see the family note):
    -- @fmsub@ negates @z@; the negated forms negate @y@.
    fpSignBit :: Integer
    fpSignBit = if isFloat then 2147483648 else -9223372036854775808
    fpNegSecondOps :: [COp]
    fpNegSecondOps
      | name `elem` ["fnmaddFloat#", "fnmaddDouble#", "fnmsubFloat#"
                    , "fnmsubDouble#"]
        = [CPushLong fpSignBit, CLXor]
      | otherwise = []
    fpNegThirdOps :: [COp]
    fpNegThirdOps
      | name `elem` ["fmsubFloat#", "fmsubDouble#", "fnmsubFloat#"
                    , "fnmsubDouble#"]
        = [CPushLong fpSignBit, CLXor]
      | otherwise = []
    fmaCall :: COp
    fmaCall
      | isFloat = CInvokeStatic "java/lang/Math" "fma" "(FFF)F"
      | otherwise = CInvokeStatic "java/lang/Math" "fma" "(DDD)D"
    minMaxCall :: COp
    minMaxCall
      | isFloat =
          CInvokeStatic "java/lang/Math" (minMaxMethod) "(FF)F"
      | otherwise =
          CInvokeStatic "java/lang/Math" (minMaxMethod) "(DD)D"
    minMaxMethod :: String
    minMaxMethod
      | take 3 name == "min" = "min"
      | otherwise = "max"

-- | Lower one floating-point math primop. The name is the bare
-- primop spelling and the last argument is the exact physical
-- result reps with void filtered out. 'Nothing' means the name
-- is outside the family; a malformed in-family call (arity other
-- than one operand, two for the powers, declared reps other than
-- @[float]@\\/@[double]@, or a literal of the wrong FP width \\/
-- non-canonical hex spelling) is @Just (refuseGen ...)@. On
-- success the instructions leave a single @long@ (the raw-bits
-- word lane) on the stack.
lowerFpMath :: MCtx -> LEnv -> String -> [MstgArg] -> [String]
            -> Maybe (GenM [COp])
lowerFpMath ctx env name args reps
  | name `notElem` fpMathAllNames = Nothing
  | otherwise = Just $ case (args, reps) of
      ([arg], [wantRep]) | not isPower && wantRep == resultRep ->
        fpMathOne arg
      ([aArg, bArg], [wantRep]) | isPower && wantRep == resultRep -> do
        aOps <- fpMathOperand aArg
        bOps <- fpMathOperand bArg
        pure (aOps ++ bOps
              ++ [CInvokeStatic "ghcjvm/rts/NativeMath"
                    fpMathMethod "(JJ)J"])
      _
        | reps /= [resultRep] -> refuseGen
            ("fp-math " ++ name ++ " declares result reps " ++ show reps
              ++ ", want [" ++ resultRep ++ "] (" ++ closureCoverage ++ ")")
        | otherwise -> refuseGen
            ("fp-math arity " ++ name ++ ": want " ++ show wantArity
              ++ ", saw " ++ show (length args)
              ++ " (" ++ closureCoverage ++ ")")
  where
    fpMathStems =
      [ "exp", "expm1", "log", "log1p", "sin", "cos", "tan", "asin"
      , "acos", "atan", "sinh", "cosh", "tanh", "asinh", "acosh"
      , "atanh" ]
    fpMathUnaryMethods =
      [ (stem ++ "Float#", stem ++ "Float") | stem <- fpMathStems ]
      ++ [ (stem ++ "Double#", stem ++ "Double") | stem <- fpMathStems ]
    fpMathPowerNames = ["**##", "powerFloat#"]
    fpMathSqrtNames = ["sqrtFloat#", "sqrtDouble#"]
    fpMathWord2Names = ["word2Float#", "word2Double#"]
    fpMathAllNames =
      map fst fpMathUnaryMethods ++ fpMathPowerNames
        ++ fpMathSqrtNames ++ fpMathWord2Names
    isPower = name `elem` fpMathPowerNames
    isSqrt = name `elem` fpMathSqrtNames
    isWord2 = name `elem` fpMathWord2Names
    isFloat =
      name `elem` [stem ++ "Float#" | stem <- fpMathStems]
        || name `elem` ["powerFloat#", "sqrtFloat#", "word2Float#"]
    resultRep = if isFloat then "float" else "double"
    wantArity :: Int
    wantArity = if isPower then 2 else 1
    fpMathOperand :: MstgArg -> GenM [COp]
    fpMathOperand arg =
      fpOperandBits ctx env "fp-math" name isFloat arg
    fpMathMethod :: String
    fpMathMethod = case lookup name fpMathUnaryMethods of
      Just meth -> meth
      Nothing | name == "**##" -> "powerDouble"
              | otherwise -> "powerFloat"
    fpMathOne :: MstgArg -> GenM [COp]
    fpMathOne arg
      | isWord2 = fpMathWord2 arg
      | isSqrt = do
          bitsOps <- fpMathOperand arg
          pure (bitsOps ++ fpMathSqrtOps)
      | otherwise = do
          bitsOps <- fpMathOperand arg
          pure (bitsOps
                ++ [CInvokeStatic "ghcjvm/rts/NativeMath"
                      fpMathMethod "(J)J"])
    -- Direct @Math.sqrt@ (no @NativeMath@ wrapper exists), the
    -- Java @directMathDouble@\\/@directMathFloat@ shape verbatim.
    fpMathSqrtOps :: [COp]
    fpMathSqrtOps
      | isFloat =
          [ CL2I
          , CInvokeStatic "java/lang/Float" "intBitsToFloat" "(I)F"
          , CF2D
          , CInvokeStatic "java/lang/Math" "sqrt" "(D)D"
          , CD2F
          , CInvokeStatic "java/lang/Float" "floatToRawIntBits" "(F)I"
          , CI2L, CPushLong 4294967295, CLAnd ]
      | otherwise =
          [ CInvokeStatic "java/lang/Double" "longBitsToDouble" "(J)D"
          , CInvokeStatic "java/lang/Math" "sqrt" "(D)D"
          , CInvokeStatic "java/lang/Double" "doubleToRawLongBits" "(D)J" ]
    -- Exact canonical @unsignedToFloating@ (see the family note):
    -- halved-with-sticky on the high branch, doubled after the
    -- signed conversion; both branches store the encoded @long@
    -- to @resultSlot@ so every label sits at operand depth 0.
    fpMathWord2 :: MstgArg -> GenM [COp]
    fpMathWord2 arg = do
      wordSlot <- freshSlot SLong
      resultSlot <- freshSlot SLong
      lHigh <- freshLabel "fpmathhi"
      lDone <- freshLabel "fpmathdone"
      operandOps <- lowerWArg ctx env arg
      pure (operandOps
            ++ [ CStoreLong wordSlot
               , CLoadLong wordSlot, CPushLong 0, CLCmp
               , CPushInt 0, CIfCmpLt lHigh ]
            ++ fpMathWord2Low wordSlot
            ++ [CStoreLong resultSlot, CGoTo lDone, CLabel lHigh]
            ++ fpMathWord2High wordSlot
            ++ [CStoreLong resultSlot, CLabel lDone
               , CLoadLong resultSlot])
    fpMathWord2Encode :: [COp]
    fpMathWord2Encode
      | isFloat =
          [ CInvokeStatic "java/lang/Float" "floatToRawIntBits" "(F)I"
          , CI2L, CPushLong 4294967295, CLAnd ]
      | otherwise =
          [ CInvokeStatic "java/lang/Double" "doubleToRawLongBits" "(D)J" ]
    fpMathWord2Low :: Int -> [COp]
    fpMathWord2Low slot
      | isFloat = [CLoadLong slot, CL2F] ++ fpMathWord2Encode
      | otherwise = [CLoadLong slot, CL2D] ++ fpMathWord2Encode
    fpMathWord2High :: Int -> [COp]
    fpMathWord2High slot
      | isFloat =
          [ CLoadLong slot, CPushInt 1, CLShrL
          , CLoadLong slot, CPushLong 1, CLAnd, CLOr, CL2F
          , CPushLong 1073741824, CL2I
          , CInvokeStatic "java/lang/Float" "intBitsToFloat" "(I)F"
          , CFMul ] ++ fpMathWord2Encode
      | otherwise =
          [ CLoadLong slot, CPushInt 1, CLShrL
          , CLoadLong slot, CPushLong 1, CLAnd, CLOr, CL2D
          , CPushLong 4611686018427387904
          , CInvokeStatic "java/lang/Double" "longBitsToDouble" "(J)D"
          , CDMul ] ++ fpMathWord2Encode

-- Note [Floating-point binary arithmetic on the raw-bits word lane]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~--
-- Family, validated against the pinned JSTG corpus
-- (@demo-bootlib\/docs@) and both Java compiler legs
-- (@EmitterSupport.floatBinary@\/@doubleBinary@ via @FloatFamily@\/
-- @DoubleFamily@): exactly @plusFloat#@, @minusFloat#@,
-- @timesFloat#@, @divideFloat#@ (@Float#@) and @+##@, @-##@, @*##@,
-- @\/##@ (@Double#@) -- eight spellings. Corpus occurrences
-- (@plusFloat#@ 21, @minusFloat#@ 8, @timesFloat#@ 6,
-- @divideFloat#@ 15, @+##@ 22, @-##@ 8, @*##@ 3, @\/##@ 13) every
-- one carry two word-lane arguments (variables or
-- @FloatBits@\/@DoubleBits@ literals) and @result_reps [float]@\/
-- @[double]@ respectively, matching the Java @checked(..., 2, 1)@
-- guards; any other reps refuse below. Floating comparisons
-- (@==##@, @eqFloat#@, ...) are outside this family ('Nothing'
-- below): they stay fail-closed at the caller this wave.
--
-- @Float#@\/@Double#@ values ride the word lane as raw IEEE bits
-- (binary64 in all 64 bits; binary32 zero-extended in the low 32),
-- exactly the carrier the Java legs use. Emission mirrors
-- @EmitterSupport.floatBinary@\/@doubleBinary@ verbatim, so the
-- arithmetic is true IEEE binary32\/binary64 executed by the real
-- JVM @fadd@\/@fsub@\/@fmul@\/@fdiv@ and @dadd@\/@dsub@\/@dmul@\/
-- @ddiv@ instructions (including signed zeros, infinities and NaN
-- propagation, with @doubleToRawLongBits@\/@floatToRawIntBits@
-- preserving NaN payloads on the way back): each operand decodes
-- through the Loader-allowlisted bit-cast helper
-- (@java\/lang\/Float.intBitsToFloat@ @\"(I)F\"@ after @l2i@, resp.
-- @java\/lang\/Double.longBitsToDouble@ @\"(J)D\"@), the JVM FP
-- instruction combines them, and the result re-encodes through
-- @floatToRawIntBits@ @\"(F)I\"@\/@doubleToRawLongBits@
-- @\"(D)J\"@. The @float@ result is widened @i2l@ and masked with
-- @0xFFFFFFFF@ (@land@) back to the zero-extended 32-bit lane,
-- exactly @EmitterSupport.storeFloat@; the @double@ result is the
-- raw 64-bit pattern unchanged. No @Math@ helper is used: the
-- plain JVM instructions are the correctly rounded operations
-- GHC's @plusFloat#@\/@+##@ family denotes.

-- | Lower one floating-point binary primop (@plusFloat#@ etc. and
-- @+##@ etc.). The name is the bare primop spelling and the last
-- argument is the exact physical result reps with void filtered
-- out. 'Nothing' means the name is outside the family; a malformed
-- in-family call (arity other than two operands, declared reps
-- other than @[float]@\/@[double]@, or a literal of the wrong FP
-- width \/ non-canonical hex spelling) is @Just (refuseGen ...@.
-- On success the instructions leave a single @long@ (the raw-bits
-- word lane) on the stack.
lowerFpBinary :: MCtx -> LEnv -> String -> [MstgArg] -> [String]
              -> Maybe (GenM [COp])
lowerFpBinary ctx env name args reps
  | name `notElem` floatNames && name `notElem` doubleNames = Nothing
  | otherwise = Just $ case (args, reps) of
      ([aArg, bArg], [wantRep]) | wantRep == resultRep -> do
        aOps <- fpOperand aArg
        bOps <- fpOperand bArg
        arithOp <- fpArithOp
        pure (aOps ++ fpDecodeOps ++ bOps ++ fpDecodeOps
              ++ [arithOp] ++ fpEncodeOps)
      _
        | reps /= [resultRep] -> refuseGen
            ("fp-binary " ++ name ++ " declares result reps " ++ show reps
              ++ ", want [" ++ resultRep ++ "] (" ++ closureCoverage ++ ")")
        | otherwise -> refuseGen
            ("fp-binary arity " ++ name ++ ": want 2, saw "
              ++ show (length args) ++ " (" ++ closureCoverage ++ ")")
  where
    floatNames = ["plusFloat#", "minusFloat#", "timesFloat#", "divideFloat#"]
    doubleNames = ["+##", "-##", "*##", "/##"]
    isFloat = name `elem` floatNames
    resultRep = if isFloat then "float" else "double"
    fpOperand :: MstgArg -> GenM [COp]
    fpOperand = fpOperandBits ctx env "fp-binary" name isFloat
    -- Decode, combine, re-encode: the 'EmitterSupport' shape above.
    fpDecodeOps
      | isFloat =
          [ CL2I, CInvokeStatic "java/lang/Float" "intBitsToFloat" "(I)F" ]
      | otherwise =
          [ CInvokeStatic "java/lang/Double" "longBitsToDouble" "(J)D" ]
    fpEncodeOps
      | isFloat =
          [ CInvokeStatic "java/lang/Float" "floatToRawIntBits" "(F)I"
          , CI2L, CPushLong 4294967295, CLAnd ]
      | otherwise =
          [ CInvokeStatic "java/lang/Double" "doubleToRawLongBits" "(D)J" ]
    fpArithOp :: GenM COp
    fpArithOp = case name of
      "plusFloat#" -> pure CFAdd
      "minusFloat#" -> pure CFSub
      "timesFloat#" -> pure CFMul
      "divideFloat#" -> pure CFDiv
      "+##" -> pure CDAdd
      "-##" -> pure CDSub
      "*##" -> pure CDMul
      "/##" -> pure CDDiv
      _ -> refuseGen ("fp-binary outside family " ++ name
        ++ " (" ++ closureCoverage ++ ")")

-- | One FP operand on the raw-bits word lane, shared by
-- 'lowerFpBinary' and 'lowerFpCompare': a variable (or other
-- word-lane argument) through 'lowerWArg', or a canonical
-- @FloatBits@\/@DoubleBits@ literal pushed as its exact long
-- pattern (binary32 zero-extended; binary64 as the signed @long@
-- carrying the same bits). A literal of the wrong FP width, or a
-- non-canonical spelling (uppercase, shortened, overlong,
-- non-hex), refuses fail-closed under the caller's family label.
fpOperandBits :: MCtx -> LEnv -> String -> String -> Bool -> MstgArg
              -> GenM [COp]
fpOperandBits ctx env family name isFloat arg = case arg of
  MVarArg v | Just actual <- lookup (locKey v) (leFormalReps env)
            , actual /= (if isFloat then "float" else "double") ->
    refuseGen (family ++ " " ++ name ++ " incompatible operand " ++ actual)
  MLitArg lit -> case lit of
    FloatBits bits
      | isFloat -> case hexBitsValueFp 8 bits of
          Just n -> GenM (\st -> Right ([CPushLong n], st))
          Nothing -> refuseGen
            (family ++ " " ++ name ++ " bad FloatBits literal " ++ bits
              ++ " (" ++ closureCoverage ++ ")")
      | otherwise -> refuseGen
          (family ++ " " ++ name ++ " FloatBits operand in double family ("
            ++ closureCoverage ++ ")")
    DoubleBits bits
      | not isFloat -> case hexBitsValueFp 16 bits of
          Just n -> GenM (\st -> Right ([CPushLong (signed64Fp n)], st))
          Nothing -> refuseGen
            (family ++ " " ++ name ++ " bad DoubleBits literal " ++ bits
              ++ " (" ++ closureCoverage ++ ")")
      | otherwise -> refuseGen
          (family ++ " " ++ name ++ " DoubleBits operand in float family ("
            ++ closureCoverage ++ ")")
    _ -> lowerWArg ctx env arg
  _ -> lowerWArg ctx env arg

-- Canonical lowercase zero-padded hex bit pattern ('hexBitsValue'
-- in @JvmProductionStatics@: exactly @width@ digits @0-9a-f@),
-- read as unsigned.
hexBitsValueFp :: Int -> String -> Maybe Integer
hexBitsValueFp width bits
  | length bits == width && all isLowerHexFp bits =
      Just (foldl step 0 bits)
  | otherwise = Nothing
  where
    step acc c = acc * 16 + hexDigitValueFp c

isLowerHexFp :: Char -> Bool
isLowerHexFp c = ('0' <= c && c <= '9') || ('a' <= c && c <= 'f')

hexDigitValueFp :: Char -> Integer
hexDigitValueFp c
  | '0' <= c && c <= '9' = toInteger (fromEnum c - fromEnum '0')
  | otherwise = toInteger (fromEnum c - fromEnum 'a' + 10)

signed64Fp :: Integer -> Integer
signed64Fp n
  | n >= 9223372036854775808 = n - 18446744073709551616
  | otherwise = n

-- Note [Floating-point comparisons on the raw-bits word lane]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Family, validated against the pinned JSTG corpus
-- (@demo-bootlib\/docs@) and both Java compiler legs
-- (@EmitterSupport.floatCompare@\/@doubleCompare@ via
-- @FloatFamily@\/@DoubleFamily@): exactly @eqFloat#@, @neFloat#@,
-- @ltFloat#@, @leFloat#@, @gtFloat#@, @geFloat#@ (@Float#@) and
-- @==##@, @\/=##@, @<##@, @<=##@, @>##@, @>=##@ (@Double#@) --
-- twelve spellings. Corpus occurrences (@ltFloat#@ 27, @<##@ 24,
-- @eqFloat#@ 14, @==##@ 14, @leFloat#@ 9, @<=##@ 9, @gtFloat#@ 8,
-- @>##@ 8, @geFloat#@ 4, @>=##@ 4; @neFloat#@\/@\/=##@ do not occur
-- in the boot corpus but are in the Java @compareSpec@ table) every
-- one carry two word-lane arguments (variables or
-- @FloatBits@\/@DoubleBits@ literals) and @result_reps [int]@,
-- matching the Java @compareSpec(..., 2, 1)@ guards yielding
-- @Int#@; any other reps refuse below.
--
-- Emission mirrors @EmitterSupport.compare@ verbatim (through a
-- fresh long local, so both branch labels sit at operand depth 0,
-- as the stack-map walk requires): each operand decodes through
-- the Loader-allowlisted bit-cast helper exactly as in
-- 'lowerFpBinary', then @fcmpg@\/@fcmpl@ (resp. @dcmpg@\/
-- @dcmpl@) compares against an explicit @0@ through
-- @if_icmp*@ (the production cmp-result shape), the branch
-- selects exactly @1@,
-- and the fall-through yields exactly @0@; the join loads the
-- stored long, leaving a single @long@ on the stack. The
-- @*g@ (NaN-greater) variant serves @<@\/@<=@ and the @*l@
-- (NaN-less) variant serves @>@\/@>=@, @==@ and @\/=@, exactly the
-- Java @nanIsGreater@ choice, so an unordered (NaN) operand makes
-- every ordering and equality test false and only @\/=@ true,
-- while signed zeros compare equal (@+0.0 == -0.0@, cmp result
-- @0@), matching IEEE\/GHC semantics.
--
-- | Lower one floating-point comparison primop. The name is the
-- bare primop spelling and the last argument is the exact physical
-- result reps with void filtered out. 'Nothing' means the name is
-- outside the family; a malformed in-family call (arity other
-- than two operands, declared reps other than @[int]@, or a
-- literal of the wrong FP width \/ non-canonical hex spelling) is
-- @Just (refuseGen ...@. On success the instructions leave a
-- single @long@ (exactly @0@ or @1@ on the word lane).
lowerFpCompare :: MCtx -> LEnv -> String -> [MstgArg] -> [String]
               -> Maybe (GenM [COp])
lowerFpCompare ctx env name args reps
  | name `notElem` floatNames && name `notElem` doubleNames = Nothing
  | otherwise = Just $ case (args, reps) of
      ([aArg, bArg], ["int"]) -> do
        aOps <- fpOperandBits ctx env "fp-compare" name isFloat aArg
        bOps <- fpOperandBits ctx env "fp-compare" name isFloat bArg
        resultSlot <- freshSlot SLong
        lTrue <- freshLabel "fpcmp"
        lDone <- freshLabel "fpcmpdone"
        pure (aOps ++ fpCmpDecodeOps ++ bOps ++ fpCmpDecodeOps
              ++ [ fpCmpOp, CPushInt 0, fpCmpBranch lTrue
                 , CPushLong 0, CStoreLong resultSlot, CGoTo lDone
                 , CLabel lTrue
                 , CPushLong 1, CStoreLong resultSlot
                 , CLabel lDone, CLoadLong resultSlot ])
      _
        | reps /= ["int"] -> refuseGen
            ("fp-compare " ++ name ++ " declares result reps " ++ show reps
              ++ ", want [int] (" ++ closureCoverage ++ ")")
        | otherwise -> refuseGen
            ("fp-compare arity " ++ name ++ ": want 2, saw "
              ++ show (length args) ++ " (" ++ closureCoverage ++ ")")
  where
    floatNames = ["eqFloat#", "neFloat#", "ltFloat#", "leFloat#"
                 , "gtFloat#", "geFloat#"]
    doubleNames = ["==##", "/=##", "<##", "<=##", ">##", ">=##"]
    isFloat = name `elem` floatNames
    fpCmpDecodeOps
      | isFloat =
          [ CL2I, CInvokeStatic "java/lang/Float" "intBitsToFloat" "(I)F" ]
      | otherwise =
          [ CInvokeStatic "java/lang/Double" "longBitsToDouble" "(J)D" ]
    -- NaN shape mirrors @EmitterSupport.floatCompare@\/
    -- @doubleCompare@: the greater variant (@*g@, NaN yields @+1@)
    -- for @<@\/@<=@ so unordered fails both; the less variant
    -- (@*l@, NaN yields @-1@) for @>@\/@>=@\/@==@\/@\/=@ so
    -- unordered fails the first three and passes only @\/=@.
    fpCmpOp :: COp
    fpCmpOp = case name of
      "ltFloat#" -> CFCmpG
      "leFloat#" -> CFCmpG
      "gtFloat#" -> CFCmpL
      "geFloat#" -> CFCmpL
      "eqFloat#" -> CFCmpL
      "neFloat#" -> CFCmpL
      "<##" -> CDCmpG
      "<=##" -> CDCmpG
      ">##" -> CDCmpL
      ">=##" -> CDCmpL
      "==##" -> CDCmpL
      "/=##" -> CDCmpL
      _ -> CFCmpL
    fpCmpBranch :: String -> COp
    fpCmpBranch target = case name of
      "eqFloat#" -> CIfCmpEq target
      "neFloat#" -> CIfCmpNe target
      "ltFloat#" -> CIfCmpLt target
      "leFloat#" -> CIfCmpLe target
      "gtFloat#" -> CIfCmpGt target
      "geFloat#" -> CIfCmpGe target
      "==##" -> CIfCmpEq target
      "/=##" -> CIfCmpNe target
      "<##" -> CIfCmpLt target
      "<=##" -> CIfCmpLe target
      ">##" -> CIfCmpGt target
      ">=##" -> CIfCmpGe target
      _ -> CIfCmpEq target

-- Note [Floating-point / integer conversions]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Family, validated against the pinned JSTG corpus
-- (@demo-bootlib\/docs@) and the Java compiler legs
-- (@IntFamily@\/@FloatFamily@\/@DoubleFamily@, mirrored by
-- @FloatLaneLowering.emitFpConv@): exactly @int2Float#@,
-- @int2Double#@, @double2Float#@, @float2Double#@,
-- @float2Int#@ and @double2Int#@ -- six spellings. Corpus
-- occurrences (@int2Float#@ 11, @int2Double#@ 6,
-- @double2Float#@ 6, @float2Double#@ 1, @float2Int#@ 8,
-- @double2Int#@ 5) every one carry a single operand and
-- @result_reps@ @[float]@\/@[double]@\/@[int]@ respectively,
-- matching the Java @checked(..., 1, 1)@ guards; any other
-- reps refuse below. The unsigned spellings
-- (@word2Float#@\/@word2Double#@) and the 64-bit spellings
-- (@int64ToDouble#@\/@doubleToInt64#@) are outside this
-- family ('Nothing' below): no unsigned conversion is
-- invented here, since the Java legs route those through
-- @EmitterSupport.unsignedToFloating@, not a plain @l2f@\/@l2d@.
--
-- Values ride the word lane as raw IEEE bits (@Float#@
-- zero-extended in the low 32 bits, @Double#@\/@Int#@ in all
-- 64 bits), exactly as the Java legs carry them in @long@
-- slots. Emission mirrors those legs verbatim:
-- @int2Float#@\/@int2Double#@ take the signed 64-bit
-- @Int#@ operand off the word lane through 'lowerWArg'
-- (@IntFamily@: @lload@ then @l2f@\/@l2d@ -- signed, so a
-- negative @Int#@ converts as a negative number, never as
-- its unsigned pattern); @float2Int#@\/@double2Int#@ decode
-- the raw bits and convert through the JVM @f2l@\/@d2l@
-- (@FloatFamily@\/@DoubleFamily@: NaN to zero, out-of-range
-- saturates to @Long.MIN_VALUE@\/@Long.MAX_VALUE@, finite
-- values truncate toward zero -- the defined finite domain
-- of GHC's @float2Int#@\/@double2Int#@ on a 64-bit @Int#@,
-- so @f2l@\/@d2l@, never @f2i@\/@d2i@); @float2Double#@
-- widens through @f2d@ (exact: every binary32 value is
-- representable in binary64); @double2Float#@ narrows
-- through @d2f@ (round-to-nearest, ties to even). Float
-- operands decode through the shared 'fpOperandBits'
-- (binary32 = 'True') followed by the same
-- @l2i@\/@intBitsToFloat@ decode as
-- @EmitterSupport.loadFloat@; double operands decode
-- through @longBitsToDouble@. Results re-encode to the
-- raw-bits lane exactly as the Java legs store them:
-- @float@ through @floatToRawIntBits@, @i2l@ and a
-- @0xFFFFFFFF@ mask (@EmitterSupport.storeFloat@),
-- @double@ through @doubleToRawLongBits@, and @int@ is
-- the @long@ @f2l@\/@d2l@ already leaves. Every success
-- path leaves a single @long@ on the stack. Lane checks
-- are fail-closed inside the operand loaders: 'lowerWArg'
-- refuses reference\/void variables and floating literals
-- for the @Int#@ operands, and 'fpOperandBits' refuses a
-- literal of the wrong FP width for the floating operands.

-- | Lower one floating-point\/integer conversion primop.
-- The name is the bare primop spelling and the last
-- argument is the exact physical result reps with void
-- filtered out. 'Nothing' means the name is outside the
-- family; a malformed in-family call (arity other than
-- one operand, declared reps other than
-- @[float]@\/@[double]@\/@[int]@, or an operand on the
-- wrong lane) is @Just (refuseGen@. On success the
-- instructions leave a single @long@ (the raw-bits word
-- lane) on the stack.
lowerFpConvert :: MCtx -> LEnv -> String -> [MstgArg] -> [String]
               -> Maybe (GenM [COp])
lowerFpConvert ctx env name args reps
  | name `notElem` [ "int2Float#", "int2Double#"
                   , "double2Float#", "float2Double#"
                   , "float2Int#", "double2Int#" ] = Nothing
  | otherwise = Just $ case (args, reps) of
      ([arg], [wantRep]) | wantRep == resultRep -> do
        operandOps <- fpConvertOperand arg
        convOps <- fpConvertOps
        pure (operandOps ++ convOps)
      _
        | reps /= [resultRep] -> refuseGen
            ("fp-convert " ++ name ++ " declares result reps " ++ show reps
              ++ ", want [" ++ resultRep ++ "] (" ++ closureCoverage ++ ")")
        | otherwise -> refuseGen
            ("fp-convert arity " ++ name ++ ": want 1, saw "
              ++ show (length args) ++ " (" ++ closureCoverage ++ ")")
  where
    floatResult = name `elem` ["int2Float#", "double2Float#"]
    intResult = name `elem` ["float2Int#", "double2Int#"]
    resultRep
      | floatResult = "float"
      | intResult = "int"
      | otherwise = "double"
    -- One operand, decoded to the native JVM value where the
    -- conversion consumes one: the signed @Int#@ long off
    -- the word lane, or the raw-bits word lane decoded
    -- through the Loader-allowlisted bit-cast helpers.
    -- FloatBits and DoubleBits use the long bank too, but are not Int#
    -- literals. Check their source representation before lane erasure.
    intOperand arg@(MVarArg v)
      | maybe True (== "int") (lookup (locKey v) (leFormalReps env)) =
          lowerWArg ctx env arg
    intOperand arg@(MLitArg (NumberLit "int" _)) = lowerWArg ctx env arg
    intOperand _ = refuseGen ("fp-convert " ++ name ++ " expects Int#")
    fpConvertOperand :: MstgArg -> GenM [COp]
    fpConvertOperand arg = case name of
      "int2Float#" -> intOperand arg
      "int2Double#" -> intOperand arg
      "float2Double#" -> floatOperand arg
      "float2Int#" -> floatOperand arg
      "double2Float#" -> doubleOperand arg
      "double2Int#" -> doubleOperand arg
      _ -> refuseGen ("fp-convert outside family " ++ name
        ++ " (" ++ closureCoverage ++ ")")
    floatOperand :: MstgArg -> GenM [COp]
    floatOperand arg = do
      bitsOps <- fpOperandBits ctx env "fp-convert" name True arg
      pure (bitsOps
        ++ [ CL2I
           , CInvokeStatic "java/lang/Float" "intBitsToFloat" "(I)F" ])
    doubleOperand :: MstgArg -> GenM [COp]
    doubleOperand arg = do
      bitsOps <- fpOperandBits ctx env "fp-convert" name False arg
      pure (bitsOps
        ++ [ CInvokeStatic "java/lang/Double" "longBitsToDouble" "(J)D" ])
    -- Convert, then re-encode to the raw-bits lane (the
    -- @int@ results need no re-encode: @f2l@\/@d2l@ already
    -- leave the signed 64-bit @long@).
    fpConvertOps :: GenM [COp]
    fpConvertOps = case name of
      "int2Float#" -> pure ([CL2F] ++ fpEncodeOps)
      "int2Double#" -> pure ([CL2D] ++ doubleEncodeOps)
      "float2Double#" -> pure ([CF2D] ++ doubleEncodeOps)
      "double2Float#" -> pure ([CD2F] ++ fpEncodeOps)
      "float2Int#" -> pure [CF2L]
      "double2Int#" -> pure [CD2L]
      _ -> refuseGen ("fp-convert outside family " ++ name
        ++ " (" ++ closureCoverage ++ ")")
    fpEncodeOps =
      [ CInvokeStatic "java/lang/Float" "floatToRawIntBits" "(F)I"
      , CI2L, CPushLong 4294967295, CLAnd ]
    doubleEncodeOps =
      [ CInvokeStatic "java/lang/Double" "doubleToRawLongBits" "(D)J" ]

-- Note [Pointer-identity primops]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Family, validated against the pinned JSTG corpus and both Java
-- compiler legs: exactly @reallyUnsafePtrEquality#@ (34 corpus
-- occurrences, every one @result_reps [int]@ over two reference
-- operands) and its primcall twin
-- @reallyUnsafePtrEqualityUpToTag#@. The @sameMutableArray#@ \/
-- @sameMutableByteArray#@ \/ @sameMutablePrimArray#@ \/ @sameMutVar#@
-- Haskell wrappers in the corpus (@GHC.Internal.Prim.PtrEq@,
-- @GHC.Internal.ArrayArray@, @GHC.Internal.Arr@) all desugar to
-- @reallyUnsafePtrEquality#@ in JSTG, and the Java @Primops@ table
-- carries no @sameMutable*@ primop spec, so those spellings are
-- outside this family ('Nothing' below) and keep the caller's
-- fail-closed refusal -- no unvalidated leg is invented for them.
--
-- @reallyUnsafePtrEquality#@ mirrors the eager Java @MutVarFamily@
-- leg (XS-OD-3\/4): each operand first resolves a published link
-- holder through @ghcjvm.rts.Thunk.derefLinkHolder@ (allowlisted;
-- ordinary thunks pass through untouched and are never entered, so
-- nothing is forced), then raw reference identity decides via
-- @if_acmpeq@ -- never @equals@\/@hashCode@. The join stores through
-- a fresh long local (the @tagToEnum#@ pattern), so both branch
-- labels sit at operand depth 0, as the stack-map walk requires.
-- @reallyUnsafePtrEqualityUpToTag#@ mirrors the worker legs: both
-- validated legs route the raw operands (no holder resolve) through
-- @ghcjvm.rts.ClosurePtrOps.reallyUnsafePtrEqualityUpToTag@
-- (allowlisted), whose masking is the identity on the JVM
-- (@HeapClosureOps.pointerEqualityUpToTag@: plain @a == b@), widened
-- @i2l@ to the word lane. The declared result must be exactly
-- @[int]@ (@Primops@ Spec @[INT]@); any other physical reps refuse.
-- Operands must be reference-lane variables (@LIFTED@\/@UNLIFTED@,
-- the Java @ptrEqOp@ gate): literals refuse (each boxing would mint
-- a fresh identity), word\/void variables refuse in 'lowerRArg', and
-- closed-function operands refuse (a fresh @Pap@ per mention would
-- forge unequal identities for one function value).
lowerPointerEq :: MCtx -> LEnv -> String -> [MstgArg] -> [String]
               -> Maybe (GenM [COp])
lowerPointerEq ctx env name args reps
  | name `notElem` [ "reallyUnsafePtrEquality#"
                   , "reallyUnsafePtrEqualityUpToTag#" ] = Nothing
  | otherwise = Just $ case (args, reps) of
      ([aArg, bArg], ["int"]) -> do
        aOps <- pointerEqOperand ctx env name aArg
        bOps <- pointerEqOperand ctx env name bArg
        if name == "reallyUnsafePtrEqualityUpToTag#"
          then GenM (\st -> Right
            ( aOps ++ bOps
              ++ [ CInvokeStatic "ghcjvm/rts/ClosurePtrOps"
                     "reallyUnsafePtrEqualityUpToTag"
                     "(Ljava/lang/Object;Ljava/lang/Object;)I"
                 , CI2L ]
            , st))
          else do
            resultSlot <- freshSlot SLong
            lTrue <- freshLabel "ptreq"
            lDone <- freshLabel "ptreqdone"
            let deref =
                  [ CInvokeStatic "ghcjvm/rts/Thunk" "derefLinkHolder"
                      "(Ljava/lang/Object;)Ljava/lang/Object;" ]
            GenM (\st -> Right
              ( aOps ++ deref ++ bOps ++ deref
                ++ [ CIfAcmpEq lTrue
                   , CPushLong 0, CStoreLong resultSlot, CGoTo lDone
                   , CLabel lTrue
                   , CPushLong 1, CStoreLong resultSlot
                   , CLabel lDone, CLoadLong resultSlot ]
              , st))
      _
        | reps /= ["int"] -> refuseGen
            ("pointer-equality " ++ name ++ " declares a non-int result ("
              ++ closureCoverage ++ ")")
        | otherwise -> refuseGen
            ("pointer-equality arity " ++ name ++ ": want 2, saw "
              ++ show (length args) ++ " (" ++ closureCoverage ++ ")")
  where
    -- One reference operand: a variable on a reference lane, or a
    -- statics-slot variable. 'lowerRArg' itself refuses word and
    -- void variables; literals and closed functions refuse here
    -- before any fresh identity can be minted for them.
    pointerEqOperand :: MCtx -> LEnv -> String -> MstgArg -> GenM [COp]
    pointerEqOperand c e prim arg = case arg of
      MVarArg ident -> case lookup (locKey ident) (leLocs e) of
        Just (LFun _) -> refuseGen
          ("pointer-equality operand for " ++ prim
            ++ " is a closed function value (" ++ closureCoverage ++ ")")
        Just _ -> lowerRArg c e arg
        Nothing -> case lookupStaticSlot c ident of
          Just _ -> lowerRArg c e arg
          Nothing -> refuseGen
            ("pointer-equality operand for " ++ prim ++ " is unbound "
              ++ miName ident ++ " (" ++ closureCoverage ++ ")")
      MLitArg _ -> refuseGen
        ("pointer-equality operand for " ++ prim
          ++ " is a literal (" ++ closureCoverage ++ ")")

-- | The RTS address call for a pinned function label, exactly the
-- Java @Codegen.loadLabelLiteral@ legs: the (class, method) pair
-- whose @()Lghcjvm\/rts\/Addr;@ result is the label's token address.
-- Any other (name, what) pair is outside the pinned row.
pinnedLabelAddrCall :: String -> String -> Maybe (String, String)
pinnedLabelAddrCall name what = case (name, what) of
  ("free", "function") ->
    Just ("ghcjvm/rts/MallocOps", "finalizerFreeAddress")
  ("libdwPoolRelease", "function") ->
    Just ("ghcjvm/rts/LibdwDisabled", "poolReleaseAddress")
  ("backtraceFree", "function") ->
    Just ("ghcjvm/rts/LibdwDisabled", "backtraceFreeAddress")
  _ -> Nothing

-- | Reference-lane rubbish row (see Note [Pinned function-label and
-- reference-rubbish literal arguments] at 'lowerRArg'): exactly one
-- rep, of a reference-lane spelling only.
refRubbishLit :: [MstgRep] -> Bool
refRubbishLit reps = case map repSpelling reps of
  [rep] -> Set.member rep refLaneReps
  _ -> False

-- | Reference argument (trivial by ANF): variable as-is, numeric
-- literal boxed through the pinned @I#@ row.
--
-- Note [Null-address literal reference arguments]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- @NullAddrLit@ (@nullAddr#@) lowers through the pinned RTS zero
-- address, @ghcjvm\/rts\/Addr.nullAddr()Lghcjvm\/rts\/Addr;@ --
-- the exact invokestatic the Java @Codegen.loadNullAddr@ leg and
-- 'lowerThreadQueries' (@getCurrentCCS#@) already emit, and the
-- value the RTS @Linker@ materializes for a static null-addr
-- argument. It is the pure zero token (@Addr.NULL_ADDR@), never a
-- Java @null@ reference and never an invented native address.
-- Corpus shape (probe16's eight @non-numeric reference
-- argument@ failures): the @addr@ field of @ForeignPtr@ in
-- @GHC.Internal.Event.Array.empty1@, @KEvent@ arguments in
-- @GHC.Internal.Event.KQueue.new5@, and kin -- every pinned
-- occurrence sits in an @addr@ position.
--
-- Note [Pinned function-label and reference-rubbish literal arguments]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Result25's three @non-numeric reference argument@ failures ride
-- this lane with two further literal shapes, each lowered only
-- through its exact existing RTS leg (no address is constructed
-- here and no placeholder value is minted):
--
-- * @LabelLit name \\\"function\\\"@ for exactly the three pinned
--   finalizer labels the Java @Admission@ label row and the RTS
--   @Linker.labelValue@ (@ArgLabel@) row admit: @free@ lowers to
--   @ghcjvm\/rts\/MallocOps.finalizerFreeAddress()Lghcjvm\/rts\/Addr;@,
--   @libdwPoolRelease@ to
--   @ghcjvm\/rts\/LibdwDisabled.poolReleaseAddress()Lghcjvm\/rts\/Addr;@,
--   and @backtraceFree@ to
--   @ghcjvm\/rts\/LibdwDisabled.backtraceFreeAddress()Lghcjvm\/rts\/Addr;@
--   -- the direct calls of the Java @Codegen.loadLabelLiteral@ leg.
--   Corpus: the @addr@ argument of @$winsertCFinalizer@ in
--   @GHC.Internal.Conc.Signal.$wrunHandlersPtr@ (@{\&}free@) and in
--   @GHC.Internal.ExecutionStack.Internal.collectStackTrace1@
--   (@{\&}libdwPoolRelease@, @{\&}backtraceFree@). Any other label
--   (data labels, unpinned names) keeps the refusal below: no
--   native address is constructed and no user-FFI resolution is
--   invented on this lane.
-- * @RubbishLit [rep]@ with exactly one reference-lane rep
--   (@lifted@\/@unlifted@\/@addr@\/@boxed@, the 'refLaneReps' set)
--   lowers to @CNull@, the reference-lane zero -- the exact dual
--   of the word lane's zero (the @lowerWArg@ rubbish row). GHC
--   plants rubbish only where the value is never inspected, so
--   the dead slot carries the lane zero and nothing pretends to
--   be a real pointer: provenance is preserved by refusing every
--   other shape (zero\/multi-rep rubbish, a word-lane rep here)
--   instead of widening a word zero into a reference. Corpus:
--   the @unlifted@ fields of @EventManager@ rebuilt in
--   @GHC.Internal.Event.Manager.$wstep@
--   (@RubbishLit [\\\"unlifted\\\"]@).
--
-- The exact pinned read-only data label
-- (@hs_bytestring_lower_hex_table@, 'pinnedReadOnlyData') also loads
-- its shared planned @$lit@ @addr@ slot here ('pinnedDataSlotLoad'),
-- the Java @Codegen.loadLabelLiteral@ hex-table row: the static
-- constructor payload generalized to expression argument position.
-- No other data label is admitted on this lane.
--
-- Every other literal keeps the @non-numeric reference argument@
-- refusal here: a @StringLit@ rodata address has no lane-lowerer
-- on this path (planned @$lit@ slots are the tail lane's row).
lowerRArg :: MCtx -> LEnv -> MstgArg -> GenM [COp]
lowerRArg ctx env arg = case arg of
  MVarArg ident -> case lookup (locKey ident) (leLocs env) of
    -- No lexical location: a top-level @addr@\/@static@ value, or a
    -- lifted CAF cell, is passed by loading its Linker-filled slot
    -- (own or foreign). Argument passing is lazy, so a CAF cell is
    -- handed over unevaluated; the callee's demand enters it.
    Nothing -> case lookupStaticSlot ctx ident of
      Just _ -> staticSlotLoad ctx ident
      Nothing -> do
        target <- resolveCallee ctx env [] ident
        case target of
          Left callee -> papOf callee
          Right _ -> refuseGen ("unbound variable " ++ miName ident)
    Just loc -> case loc of
      LRParam slot -> GenM (\st -> Right ([CLoadRef slot], st))
      LRJava slot -> GenM (\st -> Right ([CLoadRef slot], st))
      LFun callee -> papOf callee
      LRtsFlags {} -> refuseGen "RTS flag address cannot escape as a value"
      LJoin {} -> refuseGen ("join escapes as a reference " ++ miName ident)
      LWParam _ -> refuseGen ("reference argument is a word " ++ miName ident)
      LWExpr _ -> refuseGen ("reference argument is a word " ++ miName ident)
      LWField _ _ -> refuseGen ("reference argument is a word field " ++ miName ident)
      LVoid -> refuseGen ("reference argument is the erased state token " ++ miName ident)
  MLitArg (NumberLit _ _) ->
    lowerConValue ctx env intBoxIdent [arg]
  MLitArg NullAddrLit -> GenM (\st -> Right
    ([CInvokeStatic "ghcjvm/rts/Addr" "nullAddr"
        "()Lghcjvm/rts/Addr;"], st))
  MLitArg lit | Just _ <- pinnedDataLitIdent (mcUnit ctx) (mcMod ctx) lit ->
    pinnedDataSlotLoad ctx lit
  MLitArg (LabelLit name what) -> case pinnedLabelAddrCall name what of
    Just (cls, meth) -> GenM (\st -> Right
      ([CInvokeStatic cls meth "()Lghcjvm/rts/Addr;"], st))
    Nothing -> refuseGen "non-numeric reference argument"
  MLitArg (RubbishLit reps)
    | refRubbishLit reps -> GenM (\st -> Right ([CNull], st))
  MLitArg _ -> refuseGen "non-numeric reference argument"
  where
    -- A closed function as a first-class value: a @Pap@ over its
    -- (same-module or imported) info.
    papOf (CalLabel label _ _ _ _) = GenM (\st -> Right
      ( [ CLoadRef 0, CGetField (mcOwner ctx) "infos" "[Lghcjvm/rts/Info;"
        , CPushInt label, CALoadR
        , CInvokeStatic "ghcjvm/rts/Pap" "ofFunction"
            "(Lghcjvm/rts/Info;)Lghcjvm/rts/Pap;" ]
      , st))
    -- Cross-module function values would need another class's
    -- private @infos@ table: staged (cross-module calls stay direct).
    papOf (CalImport idx _ _ _ _ _) = GenM (\st -> Right
      ( [ CLoadRef 0, CGetField (mcOwner ctx) "imports" "[Lghcjvm/rts/Info;"
        , CPushInt idx, CALoadR
        , CInvokeStatic "ghcjvm/rts/Pap" "ofFunction"
            "(Lghcjvm/rts/Info;)Lghcjvm/rts/Pap;" ]
      , st))

-- | Constructor table index of an identity.
ctorIndex :: MCtx -> MstgIdent -> GenM Int
ctorIndex ctx con =
  case [i | (i, row) <- zip [0..] (mcCtors ctx)
          , crIdent row == con] of
    (i : _) -> GenM (\st -> Right (i, st))
    [] -> refuseGen ("unknown constructor " ++ miName con)

-- | Load @cons[i]@ (the constructor's canonical info).
loadCons :: MCtx -> Int -> [COp]
loadCons ctx i =
  [ CLoadRef 0, CGetField (mcOwner ctx) "cons" "[Lghcjvm/rts/Info;"
  , CPushInt i, CALoadR ]

-- Note [Stateful Addr stores]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The mutable @*OffAddr#@ stores over an @Addr#@ carrier, mirroring
-- the Java compiler's @OffAddrFamily@ \/ @OffAddr16Family@ \/
-- @OffAddr32ByteFamily@ \/ @OffAddr64Family@ emitters (and the
-- @WriteWord8Family@ \/ @WriteWideCharFamily@ rows) onto the instance
-- entries of @ghcjvm.rts.Addr@ -- never the 2-lane static
-- @(Object,long,...)@ overloads, which take a raw owner\/base pair
-- the production reference lane does not carry:
--
-- * element-indexed (the @Addr@ entry scales the index by the
--   element width): @writeInt8OffAddr#@, @writeWord8OffAddr#@,
--   @writeCharOffAddr#@ and @writeWord8OffAddrAsChar#@ (byte offset,
--   width 1) -> @Addr.writeInt8Off(long,byte)void@;
--   @writeInt16OffAddr#@, @writeWord16OffAddr#@ (x2) ->
--   @Addr.writeInt16Off(long,long)void@; @writeInt32OffAddr#@,
--   @writeWord32OffAddr#@, @writeFloatOffAddr#@,
--   @writeWideCharOffAddr#@ (x4) -> @Addr.writeWideCharOff@;
--   @writeIntOffAddr#@, @writeWordOffAddr#@, @writeInt64OffAddr#@,
--   @writeWord64OffAddr#@, @writeDoubleOffAddr#@ (x8) ->
--   @Addr.writeInt64Off@.
-- * byte-offset @Word8OffAddrAs*@ twins (no scaling):
--   @writeWord8OffAddrAsInt16#@, @writeWord8OffAddrAsWord16#@ ->
--   @Addr.writeInt16OffAt@; @writeWord8OffAddrAsInt32#@,
--   @writeWord8OffAddrAsWord32#@, @writeWord8OffAddrAsFloat#@,
--   @writeWord8OffAddrAsWideChar#@ -> @Addr.writeInt32OffAt@;
--   @writeWord8OffAddrAsInt#@, @writeWord8OffAddrAsWord#@,
--   @writeWord8OffAddrAsInt64#@, @writeWord8OffAddrAsWord64#@,
--   @writeWord8OffAddrAsDouble#@ -> @Addr.writeInt64OffAt@.
--
-- Narrowing is the @Addr@ entry's own: the 8-bit entry takes a
-- @byte@ parameter (the value rides the word lane as a @long@ here,
-- narrowed with @l2i@ at the call, exactly the Java emitters'
-- @l2i\/i2b@ truncation), and the 16\/32\/64-bit entries take the
-- @long@ as-is and store its low 16\/32\/all 64 bits themselves
-- (the @(short)@ cast in @writeInt16Off@, the @(int)@ cast in
-- @writeWideCharOff@ \/ @writeInt32OffAt@). Float\/Double rows pass
-- their raw bits on the word lane unchanged. Every entry refuses
-- pure, static, closed and lifted-cell targets and out-of-span
-- offsets inside @Addr@; no addressing is guessed or widened here,
-- and no FFM handle is taken. Pointer-valued stores
-- (@writeAddrOffAddr#@, @writeWord8OffAddrAsAddr#@) and lifted-cell
-- stores (@writeStablePtrOffAddr#@,
-- @writeWord8OffAddrAsStablePtr#@) are deliberately absent: they
-- return 'Nothing' here for their own families. The trailing
-- @State#@ argument emits no lane and must be the erased token
-- ('primStateToken'); the carrier must be a variable (the ANF
-- shape) on the reference lane, @checkcast@ to @ghcjvm\/rts\/Addr@
-- first exactly as the Java emitters do. Integrator-owned call
-- sites check the result reps they pass here strictly (exactly
-- @[]@, void filtered).

-- lookupIPE returns a C boolean through the Word8# lane. IpeOps
-- owns the buffer's native lifetime and leaves misses untouched.
foreignIpe :: [RtsCall]
foreignIpe =
  [ RtsCall "ccall" "safe" "lookupIPE" [RtsAddr, RtsAddr]
      (Just (RtsInt "word8")) "IpeOps" "lookupWord8"
  ]

-- The JVM's fixed-capability profile advertises no bound threads.
-- Validate the requested count against the live scheduler and issue
-- GHC's non-threaded diagnostic on an unsupported resize request.
foreignCaps :: [RtsCall]
foreignCaps =
  [ RtsCall "ccall" "safe" "setNumCapabilities"
      [RtsFiber, RtsLong "word32"]
      Nothing "ThreadObserveOps" "setNumCapabilities"
  ]

-- | The exact @foreign capi unsafe static@ address-carrying
-- @fcntl@ wrapper @...ZC15...ZCfcntl@ (@GHC.Internal.System.Posix.Internals@
-- @c_fcntl_lock@: @(int32, int32, addr, void#) -> int32@ in the pinned
-- corpus, the fd and command on long lanes and the pointer storage on
-- the @Addr@ lane, the C @int@ result via @i2l@ hence @RtsInt@). The
-- operation is the direct kernel downcall @PosixFdOps.fcntlAddr@
-- @(long, long, Addr)int@: the classic flock-pointer form over the
-- HOST @struct flock@ the pinned frontend pokes (its offsets and
-- total size are the host's, 32 bytes on Linux and 24 on Darwin;
-- the leg validates that span, a writable NATIVE owner, and no
-- lifted-cell intersection before any syscall, then captures errno
-- on @-1@ exactly like @fcntlWrite@). It is deliberately NOT the
-- emulated OFD envelope @fcntlOfdLock@ (a different label, command
-- set, and Linux-only layout whose blocking form parks on a Java
-- monitor): this row introduces no monitor park and no scheduler
-- suspension -- the call runs synchronously in the native call,
-- exactly as the C @unsafe@ import does, with errno set on @-1@ and
-- preserved on success. No pinned corpus caller reaches this wrapper
-- (only its definition in @Posix.Internals@); the command value and
-- flock layout are the caller's and the host kernel's, passed
-- through unchanged. Operands exclude the trailing zero-width state
-- token. The @safe@ and @interruptible@ spellings and every other
-- label stay refused here.
foreignFcntlAddr :: [RtsCall]
foreignFcntlAddr =
  [ RtsCall "capi" "unsafe"
      "ghczuwrapperZC15ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZCfcntl"
      [RtsLong "int32", RtsLong "int32", RtsAddr]
      (Just (RtsInt "int32")) "PosixFdOps" "fcntlAddr"
  ]

-- | The pinned @ccall unsafe waitpid@ boot shape
-- (@GHC.Internal.System.Posix.Internals.c_waitpid@:
-- @(int32, addr, int32, void#) -> int32@) over the guarded
-- @PosixPidOps.waitpid@ leg @(long, Addr, long) -> int@: the pid
-- and options ride the long lane, the caller's 4-byte status cell
-- rides as the native @Addr@ the kernel fills, and the kernel pid
-- returns on the int lane (@i2l@ at the call site). The leg
-- range-checks both int lanes, refuses option bits outside
-- WNOHANG|WUNTRACED|WCONTINUED with EINVAL and -1 without a
-- downcall, publishes the captured errno to the @DeviceErrno@
-- cell on -1, and never forks. Operands exclude the trailing
-- zero-width state token. Deliberately absent: any @safe@ or
-- @capi@ twin (no such pinned shape; a suspending wait needs its
-- own continuation, not this synchronous row).
foreignWaitPid :: [RtsCall]
foreignWaitPid =
  [ RtsCall "ccall" "unsafe" "waitpid"
      [RtsLong "int32", RtsAddr, RtsLong "int32"]
      (Just (RtsInt "int32")) "PosixPidOps" "waitpid"
  ]

-- | The @flushEventLog@ eventlog flush (slot eventflush): the
-- pinned corpus shape is @ccall safe static "flushEventLog"@ with
-- operands @[nullAddr#, void#]@ and result reps @[]@ (the dummy
-- @Addr#@ the Haskell binding passes, plus the trailing zero-width
-- state token), one occurrence in
-- @GHC.Internal.Debug.Trace.flushEventLog1@. The row rides the
-- synchronous @TraceSink.flushEventLog@ @(Addr) -> void@ leg: the
-- dummy address rides the reference lane (the @nullAddr#@ literal
-- materializes the pure zero @Addr@ through @lowerRArg@) and the
-- RTS entry never dereferences it, exactly as the native entry
-- ignores its dummy operand. The enabled\/disabled gate lives
-- inside the RTS entry (See Note [Eventlog Flush in an
-- In-Memory Sink] in @TraceSink.java@): while disabled it returns
-- at the volatile check; while enabled it publishes every event
-- admitted so far under the sink lock, draining and dropping
-- nothing. No unsafe twin and no operand-less shape occur in the
-- pinned corpus, so neither is admitted here.
foreignLogFlush :: [RtsCall]
foreignLogFlush =
  [ RtsCall "ccall" "safe" "flushEventLog" [RtsAddr] Nothing
      "TraceSink" "flushEventLog"
  ]

-- | Statically vetted non-blocking @foreign ccall unsafe static@
-- debug-diagnostic and program-argv calls (slot ffidebug).
-- @errorBelch2@ and @debugBelch2@ ride the synchronous
-- @ErrorBelchOps@ legs @(Fiber, Object, Object) -> void@
-- exactly as the Java @Codegen@ rows emit them: the leading
-- @Fiber@ lane consumes no guest argument (the running fiber is
-- loaded from slot 1, supplying the program-name metadata) and
-- both C-string carriers ride reference lanes as
-- @java\/lang\/Object@, the leg's domain gate. @setProgArgv@
-- rides @ProgramArgv.setProgArgv@ @(long, Object) -> void@ on
-- the long and reference lanes (the leg refuses out-of-range
-- @argc@ fail-closed). Operands exclude the trailing zero-width
-- state token.
foreignDebug :: [RtsCall]
foreignDebug =
  [ RtsCall "ccall" "unsafe" "errorBelch2"
      [ RtsFiber
      , RtsRef "addr" "java/lang/Object"
      , RtsRef "addr" "java/lang/Object" ]
      Nothing "ErrorBelchOps" "errorBelch2"
  , RtsCall "ccall" "unsafe" "debugBelch2"
      [ RtsFiber
      , RtsRef "addr" "java/lang/Object"
      , RtsRef "addr" "java/lang/Object" ]
      Nothing "ErrorBelchOps" "debugBelch2"
  , RtsCall "ccall" "unsafe" "setProgArgv"
      [RtsLong "int32", RtsRef "addr" "java/lang/Object"]
      Nothing "ProgramArgv" "setProgArgv"
  ]

-- | Nullary host-constant foreign calls whose pinned corpus shapes
-- have an exact public RTS method leg (operands exclude the trailing
-- zero-width state token): @__hscore_bufsiz@ (@void -> int@,
-- @PosixTermOps.bufsiz ()J@), @__hscore_f_setfd@ (@void -> int32@,
-- @PosixFdOps.fcntlSetfd ()I@), @__hscore_fd_cloexec@
-- (@void -> int64@, @PosixFdOps.fdCloexec ()J@),
-- @__hscore_sizeof_siginfo_t@ (@void -> word64@, guest @safe@,
-- @SignalInstallOps.sizeofSiginfoT ()J@), and the CAPI
-- @SEEK_SET@\/@SEEK_CUR@\/@SEEK_END@ wrappers (@void -> int32@,
-- @PosixFdOps.seekSet\/seekCur\/seekEnd ()I@). Deliberately absent:
-- @__hscore_o_binary@, @__hscore_o_excl@ and @__hscore_o_trunc@
-- are terminal transfers in 'lowerHscoreFlags' (their public
-- @PosixOpenFlags@ method legs stage into @Fiber.w[0]@ and return
-- via @CIReturn@), not synchronous @RtsCall@ rows.
foreignConstants :: [RtsCall]
foreignConstants =
  [ RtsCall "ccall" "unsafe" "__hscore_bufsiz" []
      (Just (RtsLong "int")) "PosixTermOps" "bufsiz"
  , RtsCall "ccall" "unsafe" "__hscore_f_setfd" []
      (Just (RtsInt "int32")) "PosixFdOps" "fcntlSetfd"
  , RtsCall "ccall" "unsafe" "__hscore_fd_cloexec" []
      (Just (RtsLong "int64")) "PosixFdOps" "fdCloexec"
  , RtsCall "ccall" "safe" "__hscore_sizeof_siginfo_t" []
      (Just (RtsLong "word64")) "SignalInstallOps" "sizeofSiginfoT"
  , RtsCall "capi" "unsafe"
      "ghczuwrapperZC1ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZCSEEKzuSET"
      [] (Just (RtsInt "int32")) "PosixFdOps" "seekSet"
  , RtsCall "capi" "unsafe"
      "ghczuwrapperZC2ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZCSEEKzuCUR"
      [] (Just (RtsInt "int32")) "PosixFdOps" "seekCur"
  , RtsCall "capi" "unsafe"
      "ghczuwrapperZC0ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZCSEEKzuEND"
      [] (Just (RtsInt "int32")) "PosixFdOps" "seekEnd"
  ]

-- | Pinned unix-2.8.8.0 capi unsafe legs over existing
-- @PosixFdOps@ (slot files57): @c_openat@ @(CInt,CString,CInt,CMode)@
-- is @[int32,addr,int32,word16] -> [int32]@ (@openat (long,Addr,long,long)int@,
-- mode on the @word16@ lane as in @__hscore_open@), @c_lutimes@
-- @(CString,Ptr CTimeVal)@ and the three @c_lstat@
-- @(CString,Ptr CStat)@ spellings are @[addr,addr] -> [int32]@
-- (@lutimes@\/@lstat (Addr,Addr)int@; the second @c_lutimes@ operand
-- may be the pinned null address, which the Java leg accepts).
foreignUnixFiles :: [RtsCall]
foreignUnixFiles =
  [ RtsCall "capi" "unsafe"
      "ghczuwrapperZC0ZCunixzm2zi8zi8zi0ZCSystemziPosixziIOziCommonZCopenat"
      [RtsLong "int32", RtsAddr, RtsLong "int32", RtsLong "word16"]
      (Just (RtsInt "int32")) "PosixFdOps" "openat"
  , RtsCall "capi" "unsafe"
      "ghczuwrapperZC1ZCunixzm2zi8zi8zi0ZCSystemziPosixziFilesziCommonZClutimes"
      [RtsAddr, RtsAddr]
      (Just (RtsInt "int32")) "PosixFdOps" "lutimes"
  , RtsCall "capi" "unsafe"
      "ghczuwrapperZC2ZCunixzm2zi8zi8zi0ZCSystemziPosixziFilesZClstat"
      [RtsAddr, RtsAddr]
      (Just (RtsInt "int32")) "PosixFdOps" "lstat"
  , RtsCall "capi" "unsafe"
      "ghczuwrapperZC2ZCunixzm2zi8zi8zi0ZCSystemziPosixziFilesziPosixStringZClstat"
      [RtsAddr, RtsAddr]
      (Just (RtsInt "int32")) "PosixFdOps" "lstat"
  , RtsCall "capi" "unsafe"
      "ghczuwrapperZC2ZCunixzm2zi8zi8zi0ZCSystemziPosixziFilesziByteStringZClstat"
      [RtsAddr, RtsAddr]
      (Just (RtsInt "int32")) "PosixFdOps" "lstat"
  ]

-- | Statically vetted non-blocking @foreign ccall unsafe static@
-- file-descriptor calls, mirroring the exact Java @Admission@
-- and @Codegen@ rows (synchronous @PosixFdOps@ \/ @PosixFdTable@
-- \/ @DeviceTty@ legs; the fd rides the long lane, the C @int@
-- result returns via @i2l@, hence @RtsLong@ operands with
-- @RtsInt@ results, except @DeviceTty.isatty@ whose leg is
-- @(J)J@). Operands exclude the trailing zero-width state
-- token. The legacy CAPI wrappers are the unsafe @read@
-- (ZC23) and @write@ (ZC21) spellings over @PosixFdOps.read@ \/
-- @write@; no CAPI @open@ \/ @close@ wrapper exists in the
-- pinned inventory. Skipped as unsupported: @access@,
-- @chmod@, @creat@, @umask@ and @link@ (RTS wrappers exist for
-- the first four in @PosixFdOps@, but no @Admission@ \/ @Codegen@
-- row admits their shapes, and @link@ has neither);
-- @unlink@ and @realpath@ (@DirectoryAndProcessOps@ legs take
-- decoded @String@s, and @realpath@ also writes the caller
-- buffer back, so neither is a direct @Addr@ pass);
-- the @safe@ \/ @interruptible@ @__hscore_open@ twins and the
-- @safe@ read (ZC22) \/ write (ZC20) wrappers (suspending
-- @SafeIoOps@ legs, not direct non-blocking calls).
foreignFiles :: [RtsCall]
foreignFiles =
  [ RtsCall "ccall" "unsafe" "close" [RtsLong "int32"]
      (Just (RtsInt "int32")) "PosixFdOps" "close"
  , RtsCall "ccall" "unsafe" "dup" [RtsLong "int32"]
      (Just (RtsInt "int32")) "PosixFdOps" "dup"
  , RtsCall "ccall" "unsafe" "dup2"
      [RtsLong "int32", RtsLong "int32"]
      (Just (RtsInt "int32")) "PosixFdOps" "dup2"
  , RtsCall "ccall" "unsafe" "__hscore_open"
      [RtsAddr, RtsLong "int32", RtsLong "word16"]
      (Just (RtsInt "int32")) "PosixFdOps" "open"
  , RtsCall "ccall" "unsafe" "isatty" [RtsLong "int32"]
      (Just (RtsLong "int32")) "DeviceTty" "isatty"
  , RtsCall "ccall" "unsafe" "pipe" [RtsAddr]
      (Just (RtsInt "int32")) "PosixFdOps" "pipe"
  , RtsCall "ccall" "unsafe" "lockFile"
      [RtsInt "word64", RtsLong "word64", RtsLong "word64",
       RtsInt "int32"]
      (Just (RtsInt "int32")) "PosixFdTable" "lockFile"
  , RtsCall "ccall" "unsafe" "unlockFile" [RtsLong "word64"]
      (Just (RtsInt "int32")) "PosixFdTable" "unlockFile"
  , RtsCall "capi" "unsafe"
      "ghczuwrapperZC23ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZCread"
      [RtsLong "int32", RtsAddr, RtsLong "word64"]
      (Just (RtsLong "int64")) "PosixFdOps" "read"
  , RtsCall "capi" "unsafe"
      "ghczuwrapperZC21ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZCwrite"
      [RtsLong "int32", RtsAddr, RtsLong "word64"]
      (Just (RtsLong "int64")) "PosixFdOps" "write"
  ]

-- | Lower one stateful @Addr#@ store primop. The name is the bare
-- primop spelling and the last argument is the exact physical
-- result reps with void filtered out. 'Nothing' means the name is
-- outside the family above; a malformed in-family call is
-- @Just (refuseGen ...@). On success the instructions leave an
-- empty stack (state-only result).
lowerAddrStores :: MCtx -> LEnv -> String -> [MstgArg] -> [String] -> Maybe (GenM [COp])
lowerAddrStores ctx env name args resReps
  | Just (meth, desc, narrow8) <- lookup name addrStoreSpecs = Just $ do
      _ <- checkRes []
      case args of
        [addrArg, idxArg, valArg, stArg] -> do
          _ <- checkState stArg
          addrOps <- carrierOps addrArg
          idxOps <- lowerWArg ctx env idxArg
          valOps <- lowerWArg ctx env valArg
          pure (addrOps ++ [CCheckCast "ghcjvm/rts/Addr"] ++ idxOps
            ++ valOps ++ (if narrow8 then [CL2I] else [])
            ++ [CInvokeVirtual "ghcjvm/rts/Addr" meth desc])
        _ -> refuseGen ("addr-store " ++ name ++ " arity: want 4, saw "
          ++ show (length args))
  | otherwise = Nothing
  where
    addrStoreSpecs =
      [ ("writeInt8OffAddr#", ("writeInt8Off", "(JB)V", True))
      , ("writeWord8OffAddr#", ("writeInt8Off", "(JB)V", True))
      , ("writeCharOffAddr#", ("writeInt8Off", "(JB)V", True))
      , ("writeWord8OffAddrAsChar#", ("writeInt8Off", "(JB)V", True))
      , ("writeInt16OffAddr#", ("writeInt16Off", "(JJ)V", False))
      , ("writeWord16OffAddr#", ("writeInt16Off", "(JJ)V", False))
      , ("writeInt32OffAddr#", ("writeWideCharOff", "(JJ)V", False))
      , ("writeWord32OffAddr#", ("writeWideCharOff", "(JJ)V", False))
      , ("writeFloatOffAddr#", ("writeWideCharOff", "(JJ)V", False))
      , ("writeWideCharOffAddr#", ("writeWideCharOff", "(JJ)V", False))
      , ("writeIntOffAddr#", ("writeInt64Off", "(JJ)V", False))
      , ("writeWordOffAddr#", ("writeInt64Off", "(JJ)V", False))
      , ("writeInt64OffAddr#", ("writeInt64Off", "(JJ)V", False))
      , ("writeWord64OffAddr#", ("writeInt64Off", "(JJ)V", False))
      , ("writeDoubleOffAddr#", ("writeInt64Off", "(JJ)V", False))
      , ("writeWord8OffAddrAsInt16#", ("writeInt16OffAt", "(JJ)V", False))
      , ("writeWord8OffAddrAsWord16#", ("writeInt16OffAt", "(JJ)V", False))
      , ("writeWord8OffAddrAsInt32#", ("writeInt32OffAt", "(JJ)V", False))
      , ("writeWord8OffAddrAsWord32#", ("writeInt32OffAt", "(JJ)V", False))
      , ("writeWord8OffAddrAsFloat#", ("writeInt32OffAt", "(JJ)V", False))
      , ("writeWord8OffAddrAsWideChar#", ("writeInt32OffAt", "(JJ)V", False))
      , ("writeWord8OffAddrAsInt#", ("writeInt64OffAt", "(JJ)V", False))
      , ("writeWord8OffAddrAsWord#", ("writeInt64OffAt", "(JJ)V", False))
      , ("writeWord8OffAddrAsInt64#", ("writeInt64OffAt", "(JJ)V", False))
      , ("writeWord8OffAddrAsWord64#", ("writeInt64OffAt", "(JJ)V", False))
      , ("writeWord8OffAddrAsDouble#", ("writeInt64OffAt", "(JJ)V", False))
      ]
    checkRes want
      | resReps == want = pure ()
      | otherwise = refuseGen ("addr-store " ++ name ++ " result reps "
          ++ show resReps ++ ": want " ++ show want)
    checkState stArg
      | primStateToken env stArg = pure ()
      | otherwise = refuseGen ("addr-store " ++ name
          ++ " state argument is not the erased State# token")
    carrierOps arg0@(MVarArg _) = lowerRArg ctx env arg0
    carrierOps _ = refuseGen ("addr-store " ++ name
      ++ " carrier must be a variable")

-- Note [Stateful HsArray primops]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The @GHC.Internal.ArrayArray@ wrappers (@newArrayArray#@ and kin)
-- are ordinary bindings whose bodies are the bare primops below
-- (@newArrayArray#@ itself case-runs @newArray# sz ipv1 s@), so the
-- family is keyed on the bare primop spellings only; wrapper names
-- stay outside and refuse at the dispatcher. Corpus sites (pinned
-- JSTG: @GHC.Internal.ArrayArray@, @GHC.Internal.Arr@,
-- @GHC.Internal.Event.Arr@, @GHC.Internal.Exts@) use @newArray#@,
-- @readArray#@, @writeArray#@, @unsafeFreezeArray#@, @indexArray#@,
-- @sizeofArray#@, @sizeofMutableArray#@, @newSmallArray#@ and
-- @getSizeofSmallMutableArray#@; the remaining @Small@ twins are
-- the Java compiler's registered @ArrayFamily@ rows over the same
-- single @ghcjvm.rts.HsArray@ carrier (@ArrayFamily@ emitters +
-- @Primops@ specs), admitted on exactly those registered shapes.
--
-- One emitter shape per stem, mirroring @ArrayFamily@ exactly and
-- delegating every semantic step to the RTS so no barrier or fence
-- is reimplemented here: @newFilled(int,Object)@ bulk-fills (plain
-- stores published by the freeze release fence), @write@ stores
-- through the array-element @VarHandle@, @read@ loads through the
-- @VarHandle@ (plain load only once the volatile @frozen@ flag is
-- observed), @unsafeFreeze@ returns the same closure after a
-- release fence (later writes through the mutable name stay legal,
-- as in native GHC), and @length@ reads the logical length. The
-- @Int#@ lanes narrow with @java\/lang\/Math.toIntExact(J)I@ (the
-- @EmitterSupport.emitExactInt@ lane), so out-of-int sizes and
-- indices raise @ArithmeticException@ and negative\/overrun indices
-- raise the RTS @IndexOutOfBoundsException@ -- never a truncating
-- @l2i@. The @checkcast@ to @HsArray@ is the carrier authority:
-- a @ByteArray@ or foreign object in an array lane refuses there.
-- Stateful rows require the erased state token at the @State#@
-- position ('argIsStateToken'); results are the exact physical
-- reps (void filtered): one reference for @new@\/@read@\/@index@\/
-- @unsafeFreeze@, one long (@\(i2l\)@ of @length()@) for the
-- @sizeof@ rows, and the empty stack for @write@. Element lanes
-- are reference lanes (the Java specs pin the @read@\/@index@\/
-- @new@ element positions to the lifted\/unlifted carrier), so a
-- word result rep on those rows is malformed here, not a box.

-- Note [Boxed-array clone\\/freeze\\/thaw in the production tier]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The family is exactly the nine bare primops below (pinned JSTG:
-- @GHC.Internal.PrimopWrappers@ case-runs each bare spelling), mirroring
-- the Java compiler's @ArrayFamily@ emitters over the single
-- @ghcjvm.rts.HsArray@ carrier. Names already owned elsewhere are
-- deliberately absent: @unsafeThawArray#@ belongs to
-- 'lowerBoxedTransfers', @unsafeFreeze*@ \/ @new*@ \/ @read*@ \/
-- @write*@ \/ @index*@ \/ @sizeof*@ belong to 'lowerStateArrays', and
-- the @copy*@ rows belong to 'lowerBoxedTransfers' \/
-- 'lowerMoreCopies'; admitting any of them again would double-claim
-- the name. The @checkcast ghcjvm\\/rts\\/HsArray@ is the carrier
-- authority, so a @ByteArray@ in an array lane refuses there.
--
-- * @freezeArray#@ \/ @freezeSmallArray#@ (@[MutableArray#, Int#, Int#,
--   State#] -> (State#, Array#)@) and the pure @cloneArray#@ \/
--   @cloneSmallArray#@ (@[Array#, Int#, Int#] -> Array#@, no @State#@)
--   -> @HsArray.freezeSlice(int,int)HsArray@: a fresh frozen copy of
--   @[offset, offset+n)@ (the RTS copy is published by its release
--   fence before the frozen flag is set).
-- * @cloneMutableArray#@ \/ @cloneSmallMutableArray#@, @thawArray#@ and
--   @thawSmallArray#@ (@[Array#\\/MutableArray#, Int#, Int#, State#] ->
--   (State#, MutableArray#)@) -> @HsArray.cloneSlice(int,int)HsArray@:
--   a fresh mutable copy of the slice (the Java @thawSlice@ emitter is
--   the @cloneSlice@ body verbatim). @cloneSlice@ validates the range
--   itself (negative or overrun offsets\/lengths raise
--   @IndexOutOfBoundsException@).
-- * @unsafeThawSmallArray#@ (@[SmallArray#, State#] ->
--   (State#, SmallMutableArray#)@) -> @HsArray.unsafeThaw()HsArray@:
--   the same closure is returned (identity, no copy) with only the
--   informational frozen flag cleared.
--
-- In every row the two @Int#@ lanes narrow with
-- @java\\/lang\\/Math.toIntExact@ (the @EmitterSupport.emitExactInt@
-- lane), so out-of-int offsets and lengths raise
-- @ArithmeticException@ -- never a truncating @l2i@. Result reps arrive
-- already void-filtered, so every row's result is exactly one
-- reference rep. Carriers must be variables (the ANF shape); the
-- @State#@ position emits no lane and must be the erased token
-- ('primStateToken').
--
-- | Lower one boxed-array clone\\/freeze\\/thaw primop: 'Nothing'
-- outside the family above, a fail-closed refusal for a malformed
-- in-family shape, else the instruction sequence leaving a single
-- reference.
lowerBoxedMore :: MCtx -> LEnv -> String -> [MstgArg] -> [String]
               -> Maybe (GenM [COp])
lowerBoxedMore ctx env name args resReps
  | name `elem` freezeNames = Just $ sliceLeg "freezeSlice" args 4
  | name `elem` cloneMutableNames = Just $ sliceLeg "cloneSlice" args 4
  | name `elem` thawNames = Just $ sliceLeg "cloneSlice" args 4
  | name `elem` pureCloneNames = Just $ sliceLeg "freezeSlice" args 3
  | name == "unsafeThawSmallArray#" = Just $ case args of
      [arrArg, stArg] -> do
        _ <- checkRefReps
        _ <- checkState stArg
        arrOps <- carrierOps arrArg
        pure (arrOps ++ castOps ++
          [ CInvokeVirtual "ghcjvm/rts/HsArray" "unsafeThaw"
              "()Lghcjvm/rts/HsArray;" ])
      _ -> refuseArity 2
  | otherwise = Nothing
  where
    freezeNames = ["freezeArray#", "freezeSmallArray#"]
    cloneMutableNames = ["cloneMutableArray#", "cloneSmallMutableArray#"]
    thawNames = ["thawArray#", "thawSmallArray#"]
    pureCloneNames = ["cloneArray#", "cloneSmallArray#"]
    castOps = [CCheckCast "ghcjvm/rts/HsArray"]
    exactIntOps =
      [CInvokeStatic "java/lang/Math" "toIntExact" "(J)I"]
    refuseArity :: Int -> GenM [COp]
    refuseArity want = refuseGen ("boxed-more HsArray primop " ++ name
      ++ " arity: want " ++ show want ++ ", saw " ++ show (length args))
    checkReps want = liftEither
      (if resReps == want then Right ()
       else Left ("production-rts: boxed-more HsArray primop " ++ name
         ++ " result reps: want " ++ show want ++ ", saw " ++ show resReps))
    checkRefReps = case resReps of
      [rep] | rep `elem` ["lifted", "unlifted", "addr"] ->
        liftEither (Right ())
      _ -> checkReps ["<reference>"]
    checkState stArg = liftEither
      (if primStateToken env stArg then Right ()
       else Left ("production-rts: boxed-more HsArray primop " ++ name
         ++ " requires the erased state token at its State# position"))
    carrierOps arg@(MVarArg _) = lowerRArg ctx env arg
    carrierOps _ = refuseGen ("boxed-more HsArray primop " ++ name
      ++ " carrier must be a variable")
    -- One slice leg: @[carrier, offset, n]@ (pure clone) or
    -- @[carrier, offset, n, State#]@ (stateful rows), emitting the
    -- @freezeSlice@ or @cloneSlice@ RTS entry named by the row.
    sliceLeg meth sliceArgs want = case sliceArgs of
      [arrArg, offArg, nArg] | want == 3 -> do
        _ <- checkRefReps
        arrOps <- carrierOps arrArg
        offOps <- lowerWArg ctx env offArg
        nOps <- lowerWArg ctx env nArg
        pure (arrOps ++ castOps ++ offOps ++ exactIntOps
          ++ nOps ++ exactIntOps
          ++ [ CInvokeVirtual "ghcjvm/rts/HsArray" meth
                 "(II)Lghcjvm/rts/HsArray;" ])
      [arrArg, offArg, nArg, stArg] | want == 4 -> do
        _ <- checkRefReps
        _ <- checkState stArg
        arrOps <- carrierOps arrArg
        offOps <- lowerWArg ctx env offArg
        nOps <- lowerWArg ctx env nArg
        pure (arrOps ++ castOps ++ offOps ++ exactIntOps
          ++ nOps ++ exactIntOps
          ++ [ CInvokeVirtual "ghcjvm/rts/HsArray" meth
                 "(II)Lghcjvm/rts/HsArray;" ])
      _ -> refuseArity want

-- Note [Prefetch primops in the production kernel]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Family (exact names only, locality levels 0-3 identical): the
-- twelve two-operand hints @prefetchByteArray{N}#@ \/
-- @prefetchMutableByteArray{N}#@ (@ByteArray#@ \/ @MutableByteArray#@
-- @-> Int# -> State# -> State#@, carrier rep @unlifted@),
-- @prefetchAddr{N}#@ (@Addr# -> Int# -> State# -> State#@, carrier
-- rep @addr@), and the four one-operand hints @prefetchValue{N}#@
-- (@a -> State# -> State#@, carrier rep @lifted@), for @N@ in 0..3.
-- Each is a pure cache hint: pinned GHC semantics (primops.txt.pp)
-- specify no effect beyond cache residency and timing, and the
-- Java emitter (@PrefetchFamily@) lowers every row to pure
-- erasure -- no argument is read, entered, dereferenced or bounds
-- checked, and the @void@ state result is delivered exactly as
-- @noDuplicate#@ delivers it. This leg mirrors that erasure
-- instruction for instruction: on success it yields no
-- instructions, leaving the empty stack for the @[]@ physical
-- result (the @void@ lane already filtered by the caller).
--
-- Pinned corpus (@GHC.Internal.PrimopWrappers@, the only 207-corpus
-- occurrence of each row): the carrier is an @unlifted@ \/ @addr@ \/
-- @lifted@ formal variable, the offset an @int@ formal variable,
-- the trailing state the pinned @void#@ global, and
-- @result_reps []@. Operands are nevertheless validated, never
-- read: the carrier must be a variable carrying the family's lane
-- (a formal-rep mismatch, a word \/ void \/ join location, a
-- closed function in a non-@lifted@ lane, an addr-static mismatch,
-- or an unbound variable refuses; the @Addr@ carrier also admits
-- the genuine @nullAddr#@ literal and a pinned label address),
-- the offset must lower on the word lane ('lowerWArg' decides,
-- its instructions discarded), and the trailing @State#@ must be
-- the erased token ('primStateToken'). The @ReadWriteEffect@
-- ordering barrier is the ordered application itself, as in the
-- Java family; with no instructions emitted there is nothing
-- further to order. Name outside the family is 'Nothing'; every
-- malformed in-family shape (wrong arity, non-@[]@ result reps,
-- non-token state, malformed carrier or offset) refuses
-- fail-closed.

-- | Lower one prefetch cache-hint primop: 'Nothing' outside the
-- sixteen exact names above, a fail-closed refusal for a
-- malformed in-family shape, else no instructions (the hint is
-- erased; the @[]@ result leaves an empty stack).
lowerPrefetch :: MCtx -> LEnv -> String -> [MstgArg] -> [String]
              -> Maybe (GenM [COp])
lowerPrefetch ctx env name args resReps
  | name `elem` byteArrayNames = Just (hintLeg "unlifted")
  | name `elem` addrNames = Just (hintLeg "addr")
  | name `elem` valueNames = Just (hintLeg "lifted")
  | otherwise = Nothing
  where
    byteArrayNames = ["prefetchByteArray" ++ [d] ++ "#" | d <- "0123"]
      ++ ["prefetchMutableByteArray" ++ [d] ++ "#" | d <- "0123"]
    addrNames = ["prefetchAddr" ++ [d] ++ "#" | d <- "0123"]
    valueNames = ["prefetchValue" ++ [d] ++ "#" | d <- "0123"]
    hintLeg wantRep = do
      _ <- checkRes
      case args of
        [vArg, stArg] | wantRep == "lifted" -> do
          _ <- checkState stArg
          _ <- checkCarrier wantRep vArg
          pure []
        [cArg, offArg, stArg] | wantRep /= "lifted" -> do
          _ <- checkState stArg
          _ <- if wantRep == "addr" then checkAddr cArg
               else checkCarrier wantRep cArg
          _ <- checkOffset offArg
          pure []
        _ -> refuseArity wantRep
    refuseArity wantRep = refuseGen ("prefetch " ++ name
      ++ " arity: want " ++ (if wantRep == "lifted" then "2" else "3")
      ++ " (carrier, [Int#,] State#), saw " ++ show (length args)
      ++ " (" ++ closureCoverage ++ ")")
    checkRes = liftEither
      (if resReps == [] then Right ()
       else Left ("production-rts: prefetch " ++ name
         ++ " result reps: want [] (state-only, void filtered), saw "
         ++ show resReps))
    checkState stArg = liftEither
      (if primStateToken env stArg then Right ()
       else Left ("production-rts: prefetch " ++ name
         ++ " requires the erased state token at its State# position"))
    checkCarrier :: String -> MstgArg -> GenM ()
    checkCarrier want (MVarArg ident)
      | Just actual <- lookup (locKey ident) (leFormalReps env)
        , actual /= want = refuseGen ("prefetch " ++ name ++ " operand "
            ++ miName ident ++ " is a " ++ actual ++ " lane, want "
            ++ want ++ " (" ++ closureCoverage ++ ")")
      | Just loc <- lookup (locKey ident) (leLocs env) = case loc of
          LVoid -> refuseGen ("prefetch " ++ name ++ " operand "
            ++ miName ident ++ " is the erased state token, want "
            ++ want ++ " (" ++ closureCoverage ++ ")")
          LWParam _ -> refuseGen ("prefetch " ++ name ++ " operand "
            ++ miName ident ++ " is a word lane, want " ++ want
            ++ " (" ++ closureCoverage ++ ")")
          LWExpr _ -> refuseGen ("prefetch " ++ name ++ " operand "
            ++ miName ident ++ " is a word lane, want " ++ want
            ++ " (" ++ closureCoverage ++ ")")
          LWField _ _ -> refuseGen ("prefetch " ++ name ++ " operand "
            ++ miName ident ++ " is a word field, want " ++ want
            ++ " (" ++ closureCoverage ++ ")")
          LJoin {} -> refuseGen ("prefetch " ++ name ++ " operand "
            ++ miName ident ++ " is a join, want " ++ want
            ++ " (" ++ closureCoverage ++ ")")
          LFun _
            | want /= "lifted" -> refuseGen ("prefetch " ++ name
                ++ " operand " ++ miName ident
                ++ " is a closed function value, want " ++ want
                ++ " (" ++ closureCoverage ++ ")")
          _ -> pure ()
      | Just slot <- lookupStaticSlot ctx ident =
          if (ssKind slot == SlotAddr) /= (want == "addr")
            then refuseGen ("prefetch " ++ name ++ " operand "
              ++ miName ident ++ " static kind mismatch, want " ++ want
              ++ " (" ++ closureCoverage ++ ")")
            else pure ()
      | otherwise = refuseGen ("prefetch " ++ name ++ " operand "
          ++ miName ident ++ " is unbound (" ++ closureCoverage ++ ")")
    checkCarrier want _ = refuseGen ("prefetch " ++ name
      ++ " operand must be a variable carrying a " ++ want
      ++ " lane (" ++ closureCoverage ++ ")")
    checkAddr :: MstgArg -> GenM ()
    checkAddr (MLitArg NullAddrLit) = pure ()
    checkAddr (MLitArg (LabelLit labelName what)) =
      case pinnedLabelAddrCall labelName what of
        Just _ -> pure ()
        Nothing -> refuseGen ("prefetch " ++ name
          ++ " unpinned label address operand " ++ labelName
          ++ " (" ++ closureCoverage ++ ")")
    checkAddr arg = checkCarrier "addr" arg
    checkOffset :: MstgArg -> GenM ()
    checkOffset arg@(MVarArg ident)
      | Just actual <- lookup (locKey ident) (leFormalReps env)
        , actual /= "int" = refuseGen ("prefetch " ++ name ++ " offset "
            ++ miName ident ++ " is a " ++ actual ++ " lane, want int ("
            ++ closureCoverage ++ ")")
      | otherwise = do
          _ <- lowerWArg ctx env arg
          pure ()
    checkOffset arg = do
      _ <- lowerWArg ctx env arg
      pure ()

-- | Lower one stateful (or pure index\/sizeof) @HsArray@ primop:
-- 'Nothing' outside the family, a fail-closed refusal for a
-- malformed in-family shape, else the instruction sequence leaving
-- exactly the physical result described above.
lowerStateArrays :: MCtx -> LEnv -> String -> [MstgArg] -> [String]
                 -> Maybe (GenM [COp])
lowerStateArrays ctx env name args resReps
  | name `elem` newNames = Just $ case args of
      [szArg, initArg, stArg] -> do
        _ <- checkRefReps
        _ <- checkState stArg
        szOps <- lowerWArg ctx env szArg
        initOps <- lowerRArg ctx env initArg
        pure (szOps ++ exactIntOps ++ initOps ++
          [ CInvokeStatic "ghcjvm/rts/HsArray" "newFilled"
              "(ILjava/lang/Object;)Lghcjvm/rts/HsArray;" ])
      _ -> refuseArity 3
  | name `elem` readNames = Just $ case args of
      [arrArg, idxArg, stArg] -> do
        _ <- checkRefReps
        _ <- checkState stArg
        emitRead arrArg idxArg
      _ -> refuseArity 3
  | name `elem` indexNames = Just $ case args of
      [arrArg, idxArg] -> do
        _ <- checkRefReps
        emitRead arrArg idxArg
      _ -> refuseArity 2
  | name `elem` writeNames = Just $ case args of
      [arrArg, idxArg, valArg, stArg] -> do
        _ <- checkReps []
        _ <- checkState stArg
        arrOps <- carrierOps arrArg
        idxOps <- lowerWArg ctx env idxArg
        valOps <- lowerRArg ctx env valArg
        pure (arrOps ++ castOps ++ idxOps ++ exactIntOps ++ valOps ++
          [ CInvokeVirtual "ghcjvm/rts/HsArray" "write"
              "(ILjava/lang/Object;)V" ])
      _ -> refuseArity 4
  | name `elem` freezeNames = Just $ case args of
      [arrArg, stArg] -> do
        _ <- checkRefReps
        _ <- checkState stArg
        arrOps <- carrierOps arrArg
        pure (arrOps ++ castOps ++
          [ CInvokeVirtual "ghcjvm/rts/HsArray" "unsafeFreeze"
              "()Lghcjvm/rts/HsArray;" ])
      _ -> refuseArity 2
  | name `elem` sizeofNames = Just $ case args of
      [arrArg] -> do
        _ <- checkReps ["int"]
        emitLength arrArg
      _ -> refuseArity 1
  | name `elem` getSizeofNames = Just $ case args of
      [arrArg, stArg] -> do
        _ <- checkReps ["int"]
        _ <- checkState stArg
        emitLength arrArg
      _ -> refuseArity 2
  | otherwise = Nothing
  where
    newNames = ["newArray#", "newSmallArray#"]
    readNames = ["readArray#", "readSmallArray#"]
    writeNames = ["writeArray#", "writeSmallArray#"]
    freezeNames = ["unsafeFreezeArray#", "unsafeFreezeSmallArray#"]
    indexNames = ["indexArray#", "indexSmallArray#"]
    sizeofNames = ["sizeofArray#", "sizeofMutableArray#"
                  , "sizeofSmallArray#", "sizeofSmallMutableArray#"]
    getSizeofNames = ["getSizeofSmallMutableArray#"]
    castOps = [CCheckCast "ghcjvm/rts/HsArray"]
    exactIntOps =
      [CInvokeStatic "java/lang/Math" "toIntExact" "(J)I"]
    refuseArity :: Int -> GenM [COp]
    refuseArity want = refuseGen ("state-array HsArray primop " ++ name
      ++ " arity: want " ++ show want ++ ", saw " ++ show (length args))
    checkReps want = liftEither
      (if resReps == want then Right ()
       else Left ("production-rts: state-array HsArray primop " ++ name
         ++ " result reps: want " ++ show want ++ ", saw " ++ show resReps))
    checkRefReps = case resReps of
      [rep] | rep `elem` ["lifted", "unlifted", "addr"] ->
        liftEither (Right ())
      _ -> checkReps ["<reference>"]
    checkState stArg = liftEither
      (if primStateToken env stArg then Right ()
       else Left ("production-rts: state-array HsArray primop " ++ name
         ++ " requires the erased state token at its State# position"))
    carrierOps arg@(MVarArg _) = lowerRArg ctx env arg
    carrierOps _ = refuseGen ("state-array HsArray primop " ++ name
      ++ " carrier must be a variable")
    emitRead arrArg idxArg = do
      arrOps <- carrierOps arrArg
      idxOps <- lowerWArg ctx env idxArg
      pure (arrOps ++ castOps ++ idxOps ++ exactIntOps ++
        [ CInvokeVirtual "ghcjvm/rts/HsArray" "read"
            "(I)Ljava/lang/Object;" ])
    emitLength arrArg = do
      arrOps <- carrierOps arrArg
      pure (arrOps ++ castOps ++
        [ CInvokeVirtual "ghcjvm/rts/HsArray" "length" "()I", CI2L ])

-- Note [Boxed-array transfers in the production tier]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The family is exactly the four bare primops below (pinned JSTG:
-- @GHC.Internal.ArrayArray.copyArrayArray#@ \/ @copyMutableArrayArray#@,
-- @GHC.Internal.Arr.unsafeThawSTArray@, @GHC.Internal.Exts.resizeSmallMutableArray#@),
-- mirroring the Java compiler's @ArrayFamily@ emitters over the single
-- @ghcjvm.rts.HsArray@ carrier. The @Small@ copy\\/thaw twins are
-- deliberately absent (a separate family owns them), and no byte-array
-- name is admitted here: the @checkcast ghcjvm\\/rts\\/HsArray@ is the
-- carrier authority, so a @ByteArray@ in an array lane refuses there.
--
-- * @copyMutableArray#@ \/ @copyArray#@
--   (@[Array#\\/MutableArray#, Int#, MutableArray#, Int#, Int#, State#]
--   -> (State#)@) -> @HsArray.copyTo(HsArray,int,int,int)void@ on the
--   source receiver: both carriers first (each behind its @checkcast@),
--   then the three @Int#@ lanes narrowed with
--   @java\\/lang\\/Math.toIntExact@ (the @EmitterSupport.emitExactInt@
--   lane). @copyTo@ validates every range itself (negative or overrun
--   offsets and lengths raise @IndexOutOfBoundsException@) and copies
--   through @System.arraycopy@, so same-array overlapping regions copy
--   with memmove semantics in either direction and the destination is
--   mutated in place; the Java emitter's @n == 0@ shortcut is not
--   reproduced, because @copyTo@'s production-lane contract validates
--   even an empty range (an out-of-range empty copy refuses here,
--   never silently accepted). The frozen flag is informational and
--   does not guard the copy, matching native GHC.
-- * @unsafeThawArray#@ (@[Array#, State#] -> (State#, MutableArray#)@)
--   -> @HsArray.unsafeThaw()HsArray@: the same closure is returned
--   (identity, no copy) with only the informational frozen flag
--   cleared.
-- * @shrinkSmallMutableArray#@
--   (@[SmallMutableArray#, Int#, State#] -> (State#)@)
--   -> @HsArray.shrink(int)void@: the same closure's logical length
--   drops in place and the dropped tail is nulled through capacity;
--   a negative size or one above the current logical length raises
--   @IndexOutOfBoundsException@ inside the RTS entry (no resurrect).
--
-- Result reps arrive already void-filtered, so the copies and the
-- shrink are exactly @[]@ (empty stack, state-only) and the thaw is
-- exactly one reference rep. Carriers must be variables (the ANF
-- shape); the @State#@ position emits no lane and must be the erased
-- token ('primStateToken').

-- | Lower one boxed-array transfer primop: 'Nothing' outside the
-- family above, a fail-closed refusal for a malformed in-family
-- shape, else the instruction sequence leaving an empty stack
-- (copies\\/shrink, state-only) or a single reference (thaw).
lowerBoxedTransfers :: MCtx -> LEnv -> String -> [MstgArg] -> [String]
                    -> Maybe (GenM [COp])
lowerBoxedTransfers ctx env name args resReps
  | name `elem` copyNames = Just $ case args of
      [srcArg, srcOffArg, destArg, destOffArg, nArg, stArg] -> do
        _ <- checkReps []
        _ <- checkState stArg
        srcOps <- carrierOps srcArg
        destOps <- carrierOps destArg
        srcOffOps <- lowerWArg ctx env srcOffArg
        destOffOps <- lowerWArg ctx env destOffArg
        nOps <- lowerWArg ctx env nArg
        pure (srcOps ++ castOps ++ destOps ++ castOps
          ++ srcOffOps ++ exactIntOps ++ destOffOps ++ exactIntOps
          ++ nOps ++ exactIntOps
          ++ [ CInvokeVirtual "ghcjvm/rts/HsArray" "copyTo"
                 "(Lghcjvm/rts/HsArray;III)V" ])
      _ -> refuseArity 6
  | name == "unsafeThawArray#" = Just $ case args of
      [arrArg, stArg] -> do
        _ <- checkRefReps
        _ <- checkState stArg
        arrOps <- carrierOps arrArg
        pure (arrOps ++ castOps ++
          [ CInvokeVirtual "ghcjvm/rts/HsArray" "unsafeThaw"
              "()Lghcjvm/rts/HsArray;" ])
      _ -> refuseArity 2
  | name == "shrinkSmallMutableArray#" = Just $ case args of
      [arrArg, sizeArg, stArg] -> do
        _ <- checkReps []
        _ <- checkState stArg
        arrOps <- carrierOps arrArg
        sizeOps <- lowerWArg ctx env sizeArg
        pure (arrOps ++ castOps ++ sizeOps ++ exactIntOps ++
          [ CInvokeVirtual "ghcjvm/rts/HsArray" "shrink" "(I)V" ])
      _ -> refuseArity 3
  | otherwise = Nothing
  where
    copyNames = ["copyMutableArray#", "copyArray#"]
    castOps = [CCheckCast "ghcjvm/rts/HsArray"]
    exactIntOps =
      [CInvokeStatic "java/lang/Math" "toIntExact" "(J)I"]
    refuseArity :: Int -> GenM [COp]
    refuseArity want = refuseGen ("boxed-transfer HsArray primop " ++ name
      ++ " arity: want " ++ show want ++ ", saw " ++ show (length args))
    checkReps want = liftEither
      (if resReps == want then Right ()
       else Left ("production-rts: boxed-transfer HsArray primop " ++ name
         ++ " result reps: want " ++ show want ++ ", saw " ++ show resReps))
    checkRefReps = case resReps of
      [rep] | rep `elem` ["lifted", "unlifted", "addr"] ->
        liftEither (Right ())
      _ -> checkReps ["<reference>"]
    checkState stArg = liftEither
      (if primStateToken env stArg then Right ()
       else Left ("production-rts: boxed-transfer HsArray primop " ++ name
         ++ " requires the erased state token at its State# position"))
    carrierOps arg@(MVarArg _) = lowerRArg ctx env arg
    carrierOps _ = refuseGen ("boxed-transfer HsArray primop " ++ name
      ++ " carrier must be a variable")

-- Note [Small-array copies and Addr exchange in the production tier]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The family is exactly the three bare primops below: the @Small@
-- copies (pinned JSTG: @GHC.Internal.Exts.resizeSmallMutableArray#@
-- case-runs @copySmallMutableArray#@) and @atomicExchangeAddrAddr#@
-- (pinned JSTG: @GHC.Internal.Event.Internal.exchangePtr@), mirroring
-- the Java compiler's @ArrayFamily@ copy rows and
-- @AddrPointerAtomicFamily@ exchange row over the real RTS entries.
--
-- * @copySmallMutableArray#@
--   (@[SmallMutableArray#, Int#, SmallMutableArray#, Int#, Int#, State#]
--   -> (State#)@) and @copySmallArray#@
--   (@[SmallArray#, Int#, SmallMutableArray#, Int#, Int#, State#]
--   -> (State#)@) -> @HsArray.copyTo(HsArray,int,int,int)void@ on the
--   source receiver: both carriers first (each behind its @checkcast@),
--   then the three @Int#@ lanes narrowed with
--   @java\/lang\/Math.toIntExact@ -- the identical straight-line shape
--   'lowerBoxedTransfers' emits for the @Array@ twins, which are
--   deliberately absent here (that helper owns @copyArray#@ \/
--   @copyMutableArray#@; admitting them again would double-claim the
--   name). @Small@ and @Array@ carriers are the one
--   @ghcjvm.rts.HsArray@ carrier (@HsArray@ covers @Array#@,
--   @MutableArray#@, @SmallArray#@ and @SmallMutableArray#@), so the
--   only distinction is the source lane's frozenness: for
--   @copySmallArray#@ the source is a frozen @SmallArray#@ whose
--   informational frozen flag does not guard the copy (matching native
--   GHC and the @copyArray#@ row), while @copySmallMutableArray#@
--   copies between two mutable small arrays, same-array overlap
--   included. Every range is validated by @copyTo@ itself -- negative
--   or overrun offsets and lengths raise @IndexOutOfBoundsException@,
--   end-exact empty ranges pass, and there is no zero-length shortcut:
--   an out-of-range empty copy refuses here, never silently accepted,
--   exactly as the production @copyArray#@ lane and @HsArray.copyTo@
--   contract pin it. Copies run through @System.arraycopy@ (memmove,
--   both directions) and mutate the destination in place.
-- * @atomicExchangeAddrAddr#@ (@[Addr#, Addr#, State#] -> (Addr#)@,
--   void-filtered reps exactly @[\"addr\"]@) ->
--   @AddrPointerAtomicOps.exchangeAddr(Addr,Addr)Addr@: each operand
--   behind its @checkcast ghcjvm\/rts\/Addr@, then one static call.
--   There is no expected operand and no CAS branch: the RTS entry is
--   the unconditional @VarHandle.getAndSet@ RMW under the source
--   monitor and storage gate, publishing the update atomically with
--   the swap and decoding the prior pointer as the witness; every
--   lane guard (NATIVE-only, 8-byte-aligned absolute address, in-span
--   lane, writable storage, no lifted-cell intersection) and every
--   witness-decode refusal is owned inside that entry, fail-closed.
--
-- Result reps arrive already void-filtered, so the copies are exactly
-- @[]@ (empty stack, state-only) and the exchange is exactly
-- @[\"addr\"]@ (one reference). Carriers and @Addr@ operands must be
-- variables (the ANF shape; the @nullAddr#@ literal is the one stable
-- literal, via 'lowerRArg'); the @State#@ position emits no lane and
-- must be the erased token ('primStateToken').

-- | Lower one small-array copy or @Addr@ exchange primop: 'Nothing'
-- outside the family above, a fail-closed refusal for a malformed
-- in-family shape, else the instruction sequence leaving an empty
-- stack (copies, state-only) or a single @Addr@ reference (exchange).
lowerMoreCopies :: MCtx -> LEnv -> String -> [MstgArg] -> [String]
                -> Maybe (GenM [COp])
lowerMoreCopies ctx env name args resReps
  | name `elem` copyNames = Just $ case args of
      [srcArg, srcOffArg, destArg, destOffArg, nArg, stArg] -> do
        _ <- moreCheckReps []
        _ <- moreCheckState stArg
        srcOps <- moreCarrierOps srcArg
        destOps <- moreCarrierOps destArg
        srcOffOps <- lowerWArg ctx env srcOffArg
        destOffOps <- lowerWArg ctx env destOffArg
        nOps <- lowerWArg ctx env nArg
        pure (srcOps ++ moreCastOps ++ destOps ++ moreCastOps
          ++ srcOffOps ++ moreExactIntOps ++ destOffOps ++ moreExactIntOps
          ++ nOps ++ moreExactIntOps
          ++ [ CInvokeVirtual "ghcjvm/rts/HsArray" "copyTo"
                 "(Lghcjvm/rts/HsArray;III)V" ])
      _ -> moreRefuseArity 6
  | name == "atomicExchangeAddrAddr#" = Just $ case args of
      [addrArg, newArg, stArg] -> do
        _ <- moreCheckReps ["addr"]
        _ <- moreCheckState stArg
        addrOps <- moreAddrOperand addrArg
        newOps <- moreAddrOperand newArg
        pure (addrOps ++ moreAddrCastOps ++ newOps ++ moreAddrCastOps
          ++ [ CInvokeStatic "ghcjvm/rts/AddrPointerAtomicOps"
                 "exchangeAddr"
                 "(Lghcjvm/rts/Addr;Lghcjvm/rts/Addr;)Lghcjvm/rts/Addr;" ])
      _ -> moreRefuseArity 3
  | otherwise = Nothing
  where
    copyNames = ["copySmallMutableArray#", "copySmallArray#"]
    moreCastOps = [CCheckCast "ghcjvm/rts/HsArray"]
    moreAddrCastOps = [CCheckCast "ghcjvm/rts/Addr"]
    moreExactIntOps =
      [CInvokeStatic "java/lang/Math" "toIntExact" "(J)I"]
    moreRefuseArity :: Int -> GenM [COp]
    moreRefuseArity want = refuseGen ("more-copies HsArray/Addr primop "
      ++ name ++ " arity: want " ++ show want
      ++ ", saw " ++ show (length args))
    moreCheckReps want = liftEither
      (if resReps == want then Right ()
       else Left ("production-rts: more-copies HsArray/Addr primop " ++ name
         ++ " result reps: want " ++ show want ++ ", saw " ++ show resReps))
    moreCheckState stArg = liftEither
      (if primStateToken env stArg then Right ()
       else Left ("production-rts: more-copies HsArray/Addr primop " ++ name
         ++ " requires the erased state token at its State# position"))
    moreCarrierOps arg@(MVarArg _) = lowerRArg ctx env arg
    moreCarrierOps _ = refuseGen ("more-copies HsArray/Addr primop " ++ name
      ++ " carrier must be a variable")
    -- One @Addr#@ operand: the @nullAddr#@ literal, or a variable on
    -- the @addr@ lane. Word\/void variables refuse in 'lowerRArg', a
    -- closed function would mint a fresh @Pap@ identity per mention
    -- and refuse here, and any other literal refuses (each would mint
    -- a fresh carrier identity).
    moreAddrOperand (MLitArg NullAddrLit) =
      lowerRArg ctx env (MLitArg NullAddrLit)
    moreAddrOperand arg@(MVarArg ident) =
      case lookup (locKey ident) (leLocs env) of
        Just (LFun _) -> refuseGen
          ("more-copies Addr operand for " ++ name
            ++ " is a closed function value (" ++ closureCoverage ++ ")")
        Just _ -> do
          _ <- moreCheckAddrLane ident
          lowerRArg ctx env arg
        Nothing -> case lookupStaticSlot ctx ident of
          Just _ -> lowerRArg ctx env arg
          Nothing -> refuseGen
            ("more-copies Addr operand for " ++ name ++ " is unbound "
              ++ miName ident ++ " (" ++ closureCoverage ++ ")")
    moreAddrOperand _ = refuseGen
      ("more-copies Addr operand for " ++ name
        ++ " must be a variable (" ++ closureCoverage ++ ")")
    moreCheckAddrLane ident = case lookup (locKey ident) (leFormalReps env) of
      Just actual | actual /= "addr" -> refuseGen
        ("more-copies Addr operand for " ++ name ++ " lane " ++ actual
          ++ ": want addr")
      _ -> pure ()

-- | Construct a value on the stack: shape-selected canonical
-- factories (@new Con$C0\/W1\/R1\/W2\/R2@, @boxIntW1@\/@boxCharW1@ for
-- the canonical @I#@\/@C#@ boxes, general @make@).
lowerConValue :: MCtx -> LEnv -> MstgIdent -> [MstgArg] -> GenM [COp]
lowerConValue ctx env con args = do
  row <- liftEither (findCtor ctx con)
  let reps = crReps row
  _ <- liftEither (if length reps == length args then Right ()
    else Left ("production-rts: arity mismatch for " ++ miName con))
  -- Raw IEEE bits share the physical long lane with integers, but
  -- passing an Int# where a Double# is required is not a bitcast.
  let matches (MVarArg ident, want) = case lookup (locKey ident) (leFormalReps env) of
        Just actual | any (`elem` ["float", "double"]) [actual, want] -> actual == want
        _ -> True
      matches (MLitArg (FloatBits _), want) = want == "float"
      matches (MLitArg (DoubleBits _), want) = want == "double"
      matches (MLitArg _, want) = want /= "float" && want /= "double"
  _ <- liftEither (if all matches (zip args reps) then Right ()
                    else Left "production-rts: floating constructor argument rep mismatch")
  lanes <- liftEither (mapM repLane reps)
  idx <- ctorIndex ctx con
  wordOps <- mapM (lowerWArg ctx env) [arg | (arg, WL) <- zip args lanes]
  refOps <- mapM (lowerRArg ctx env) [arg | (arg, RL) <- zip args lanes]
  let nw = length wordOps
      nr = length refOps
  case (nw, nr) of
    -- Nullary: a fresh @C0@ carrying the canonical @cons[]@ info,
    -- exactly the named-descriptor arm of @Con.make@ (and the Java
    -- compiler's legacy @C0@ path). Never @Con.of0(tag)@: that factory
    -- installs an ANONYMOUS descriptor (null name, no heap info) and
    -- silently drops this constructor's canonical identity.
    (0, 0) -> GenM (\st -> Right
      ([CNew "ghcjvm/rts/Con$C0", CDup] ++ loadCons ctx idx
        ++ [CInvokeSpecial "ghcjvm/rts/Con$C0" "<init>"
              "(Lghcjvm/rts/Info;)V"], st))
    -- Canonical @I#@\/@C#@ single-word boxes share the per-descriptor
    -- static cache through @boxIntW1@\/@boxCharW1@ (the Java compiler's
    -- @canonicalBoxSeam@ legs; out-of-range payloads allocate a fresh
    -- @W1@ inside the seam). Every other single-word shape keeps the
    -- direct @W1@ allocation below.
    (1, 0) | Just seam <- boxSeam reps -> GenM (\st -> Right
      (loadCons ctx idx ++ concat wordOps
        ++ [CInvokeStatic "ghcjvm/rts/Con" seam
              "(Lghcjvm/rts/Info;J)Lghcjvm/rts/Con$W1;"], st))
    (1, 0) -> GenM (\st -> Right
      ([CNew "ghcjvm/rts/Con$W1", CDup] ++ loadCons ctx idx
        ++ concat wordOps
        ++ [CInvokeSpecial "ghcjvm/rts/Con$W1" "<init>"
              "(Lghcjvm/rts/Info;J)V"], st))
    (0, 1) -> GenM (\st -> Right
      ([CNew "ghcjvm/rts/Con$R1", CDup] ++ loadCons ctx idx
        ++ concat refOps
        ++ [CInvokeSpecial "ghcjvm/rts/Con$R1" "<init>"
              "(Lghcjvm/rts/Info;Ljava/lang/Object;)V"], st))
    -- Direct @W2@ for ordinary two-word shapes. The canonical
    -- @StaticPtr@ constructor is excluded: its two-word fingerprint
    -- must register through @Con.make@'s post-construction tail
    -- (the Java compiler's @registerStaticPtr@ site), so it falls
    -- through to the general @make@ arm below.
    (2, 0) | not isStaticPtrSite -> GenM (\st -> Right
      ([CNew "ghcjvm/rts/Con$W2", CDup] ++ loadCons ctx idx
        ++ concat wordOps
        ++ [CInvokeSpecial "ghcjvm/rts/Con$W2" "<init>"
              "(Lghcjvm/rts/Info;JJ)V"], st))
    (0, 2) -> GenM (\st -> Right
      ([CNew "ghcjvm/rts/Con$R2", CDup] ++ loadCons ctx idx
        ++ concat refOps
        ++ [CInvokeSpecial "ghcjvm/rts/Con$R2" "<init>"
              "(Lghcjvm/rts/Info;Ljava/lang/Object;Ljava/lang/Object;)V"], st))
    _ -> do
      wordsArr <- buildArray wordOps True
      refsArr <- buildArray refOps False
      GenM (\st -> Right (loadCons ctx idx ++ wordsArr ++ refsArr
        ++ [CInvokeStatic "ghcjvm/rts/Con" "make"
              "(Lghcjvm/rts/Info;[J[Ljava/lang/Object;)Lghcjvm/rts/Con;"], st))
  where
    -- Build a @long[]@ (or @Object[]@) holding evaluated elements:
    -- the array and each index sit below the element value.
    buildArray :: [[COp]] -> Bool -> GenM [COp]
    buildArray elemOps isLong = do
      arrSlot <- freshSlot SRef
      let newArr =
            [CPushInt (length elemOps)
            , if isLong then CNewLongArray
              else CNewRefArray "java/lang/Object"
            , CStoreRef arrSlot]
          storeOne (i, ops) =
            [CLoadRef arrSlot, CPushInt i] ++ ops
              ++ [if isLong then CAStoreW else CAStoreR]
      GenM (\st -> Right
        (newArr ++ concatMap storeOne (zip [0..] elemOps)
          ++ [CLoadRef arrSlot], st))
    -- Canonical @I#@\/@C#@ box seam (mirrors the Java compiler's
    -- @canonicalBoxSeam@: exact @ghc-internal:GHC.Internal.Types@
    -- identity, namespace @d@, and exactly the pinned single field
    -- representation). Any other identity or layout keeps the direct
    -- @W1@ path, never a guessed seam.
    boxSeam reps = case (miUnit con, miModule con
                  , miNamespace con, miName con) of
      (Just "ghc-internal", Just "GHC.Internal.Types", "d", "I#")
        | reps == ["int"] -> Just "boxIntW1"
      (Just "ghc-internal", Just "GHC.Internal.Types", "d", "C#")
        | reps == ["word"] -> Just "boxCharW1"
      _ -> Nothing
    -- Canonical @StaticPtr@ site (mirrors the Java compiler's
    -- @isStaticPtrConSite@): module plus constructor name only.
    isStaticPtrSite = miModule con == Just "GHC.Internal.StaticPtr"
      && miName con == "StaticPtr"

-- | Find a constructor row by identity. Duplicate rows under one
-- identity must agree on tag and field reps: a conflicting duplicate
-- is a layout mismatch and fails closed instead of silently picking
-- the first row (tag dispatch and field extraction would otherwise
-- read whichever layout happened to win).
findCtor :: MCtx -> MstgIdent -> Either String CtorRow
findCtor ctx con =
  case [row | row <- mcCtors ctx, crIdent row == con] of
    (row : rest)
      | all (== row) rest -> Right row
      | otherwise -> Left ("production-rts: conflicting constructor rows for "
          ++ miName con ++ " (" ++ closureCoverage ++ ")")
    [] -> Left ("production-rts: unknown constructor " ++ miName con
      ++ " (" ++ closureCoverage ++ ")")

-- Note [State-token and primitive result lanes]
-- State# sequences effects but occupies no register. Check each family's
-- exact physical result signature before it supplies an instruction
-- sequence. A malformed known primitive is a refusal, never a request
-- to retry it as ordinary word arithmetic.
-- These operations may suspend or raise, or deliver multiple results
-- through the register bank. Install a return point before invoking
-- one in a case scrutinee. Never resume from Java locals.
primTransfer :: MCtx -> LEnv -> MstgOp -> [MstgArg] -> [MstgRep] -> Maybe (GenM [COp])
primTransfer ctx env op args reps =
  (case op of
     MPrimOp name | weakTransfer name ->
       lowerWeakOps ctx env name args (filter (not . isVoidRep) (map repSpelling reps))
     MPrimOp name ->
       let phys = filter (not . isVoidRep) (map repSpelling reps)
       in lowerRaiseTransfer ctx env name args phys
          <|> lowerArithmeticRaise ctx env name args phys
     _ -> Nothing)
    <|> lowerCatchTransfer ctx env op args reps
    <|> lowerMaskTransfer ctx env op args reps
    <|> lowerStmTransfer ctx env op args reps
    <|> lowerThreadMeta ctx env op args reps
    <|> lowerForeignFork ctx env op args reps
    <|> lowerForkTransfer ctx env op args reps
    <|> lowerWaitTransfer ctx env op args reps
    <|> lowerWeakTransfer ctx env op args reps
    <|> lowerStackMeta ctx env op args reps
    <|> lowerStackClone ctx env op args reps
    <|> lowerThreadCounters ctx env op args reps
    <|> lowerCapabilityTransfer ctx env op args reps
    <|> lowerHscoreFlags ctx env op args reps
    <|> lowerHeapObservation ctx env op args reps
    <|> lowerManagerControl ctx env op args reps
    <|> lowerOfdTransfer ctx env op args reps
    <|> lowerOpenTransfer ctx env op args reps
    <|> lowerGetProgArgv ctx env op args reps
    <|> lowerDebugMessage ctx env op args reps
    <|> lowerKeventTransfer ctx env op args reps
    <|> lowerRealpath ctx env op args reps
    <|> lowerForeignShutdown ctx env op args reps
    <|> lowerForeignStrerror ctx env op args reps
    <|> lowerForeignGcCalls ctx env op args reps
    <|> lowerForeignWait ctx env op args reps
    <|> lowerCasTransfer ctx env op args reps
    <|> lowerCompactTransfer ctx env op args reps
    <|> lowerBcoTransfer ctx env op args reps
    <|> lowerAnnotateTransfer ctx env op args reps
    <|> lowerHeapTransfer ctx env op args reps
    <|> lowerNandTransfer ctx env op args reps
    <|> lowerAtomicMutVar ctx env op args reps
    <|> lowerMVarTransfer ctx env op args reps
    <|> lowerPromptTransfer ctx env op args reps
    <|> lowerCompactGraphTransfer ctx env op args reps
    <|> lowerTryCellMulti ctx env op args reps
    <|> lowerThreadMulti ctx env op args reps
    <|> fmap (fmap (++ [CPushInt 2, CIReturn]))
          (lowerMultiArithmetic ctx env op args reps <|> lowerCarryOps ctx env op args reps
            <|> lowerDecodeDouble2 ctx env op args reps
            <|> lowerFpDecode ctx env op args reps
            <|> lowerTimesInt2 ctx env op args reps
            <|> lowerWideQuot ctx env op args reps)

-- Note [Array memcpy over byte arrays]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Family: exactly @ccall unsafe "memcpy"@ over the pinned
-- @Data.Array.Base@ byte-array shape
-- (@memcpy_freeze@: @MutableByteArray# s -> MutableByteArray# s ->
-- CSize -> IO (Ptr a)@; @memcpy_thaw@: @MutableByteArray# s ->
-- ByteArray# -> CSize -> IO (Ptr a)@; the inlined @freeze1@\/@thaw2@
-- and @unsafeReplace@\/@unsafeAccum@ rows are the same triple). The
-- JSTG node is @MOp (MForeignStatic "ccall" "unsafe" "memcpy" True)
-- [dst, src, len, void#] [addr]@: destination first (C order), the
-- length on the @word64@ lane, the trailing @State#@ the erased
-- token, and the physical result (void filtered) exactly @[addr]@.
-- Carrier pairs, exactly one claimed shape per pair of formal
-- lanes: @unlifted@\/@unlifted@ (both ride the reference lane as
-- @ghcjvm.rts.ByteArray@) stays on @ByteArrayOps.copy@; the two
-- mixed pairs go to the checked mixed RTS entries
-- @ByteArrayAddrCopyOps.toAddr(Object,long,Object,long)@ (@addr@
-- dst, @unlifted@ src: the pinned @$whPutArray@ shape, @dst@ the
-- @Addr#@ from @byteArrayContents#@ over the frozen array, @src@
-- the @unlifted@ @MutableByteArray#@ handle buffer) and
-- @ByteArrayAddrCopyOps.fromAddr(Object,Object,long,long)@
-- (@unlifted@ dst, @addr@ src: @$whGetArray@, the same pair
-- reversed), reference lanes as @Object@ with no @checkcast@ (the
-- @copy*ByteArray*Addr#@ emitters' shape), validating both spans
-- before any write. The @addr@\/@addr@ pair stays outside the
-- family ('Nothing' here, the generic 'lowerRtsCall' rows over
-- @MemMoveOps.move@), as does any @addr@ operand whose partner is
-- not a known @unlifted@ carrier, so there is no ambiguity with
-- the @copyAddrToAddr#@ rows. Offsets are always zero: the C entry
-- takes base pointers only; no offset or length conversion is
-- emitted here.
--
-- ByteArrayOps.copy validates both spans and rejects writes to frozen
-- destinations. The C result is the destination address, never the
-- destination carrier: an @addr@ destination is returned as-is; a
-- byte-array destination is pinned on demand using the same
-- operation as mutableByteArrayContents# so callers receive a
-- genuine Addr.
--
-- Strictness: a non-@ccall@\/non-@unsafe@ spelling or a foreign
-- (non-static) target is outside the family; a claimed call with
-- wrong result reps, wrong arity, a non-token state argument, a
-- non-variable operand, or a known lane other than the claimed
-- pair's lane is @Just (refuseGen ...)@.

-- | Lower one array @memcpy@ (see Note [Array memcpy over byte
-- arrays]). Signature follows 'lowerRtsCall': the full 'MstgOp',
-- the actual arguments and the declared result reps (void filtered
-- here). 'Nothing' means the op is outside the family; a malformed
-- in-family call is @Just (refuseGen ...@). On success the
-- instructions leave a single reference (a pointer to the
-- destination) for the @[addr]@ result.
lowerArrayMemcpy :: MCtx -> LEnv -> MstgOp -> [MstgArg] -> [MstgRep]
                 -> Maybe (GenM [COp])
lowerArrayMemcpy ctx env op args reps
  | not isMemcpy = Nothing
  | outsideFamily = Nothing
  | otherwise = Just $ do
      _ <- checkRes
      case args of
        [dst, src, lenArg, st] | primStateToken env st -> do
          _ <- checkLane "dst" dstWant dst
          _ <- checkLane "src" srcWant src
          dstOps <- refOps "dst" dst
          srcOps <- refOps "src" src
          lenOps <- lowerWArg ctx env lenArg
          if isToAddr
            then pure (srcOps ++ [CPushLong 0] ++ dstOps ++ lenOps
                  ++ [ CInvokeStatic "ghcjvm/rts/ByteArrayAddrCopyOps" "toAddr"
                         "(Ljava/lang/Object;JLjava/lang/Object;J)V" ]
                  ++ dstOps)
            else if isFromAddr
              then pure (srcOps ++ dstOps ++ [CPushLong 0] ++ lenOps
                    ++ [ CInvokeStatic "ghcjvm/rts/ByteArrayAddrCopyOps" "fromAddr"
                           "(Ljava/lang/Object;Ljava/lang/Object;JJ)V" ]
                    ++ dstOps ++ castOps
                    ++ [ CInvokeStatic "ghcjvm/rts/ByteArrayOps" "mutableByteArrayContents"
                           "(Lghcjvm/rts/ByteArray;)Lghcjvm/rts/Addr;" ])
              else pure (srcOps ++ castOps ++ [CPushLong 0]
                    ++ dstOps ++ castOps ++ [CPushLong 0] ++ lenOps
                    ++ [ CInvokeStatic "ghcjvm/rts/ByteArrayOps" "copy"
                           "(Lghcjvm/rts/ByteArray;JLghcjvm/rts/ByteArray;JJ)V" ]
                    ++ dstOps ++ castOps
                    ++ [ CInvokeStatic "ghcjvm/rts/ByteArrayOps" "mutableByteArrayContents"
                           "(Lghcjvm/rts/ByteArray;)Lghcjvm/rts/Addr;" ])
        _ -> refuseGen ("array-memcpy memcpy arity/state: want "
          ++ "[dst, src, len, State#] with the erased state token last, saw "
          ++ show (length args) ++ " args")
  where
    isMemcpy = case op of
      MForeignStatic "ccall" "unsafe" "memcpy" True -> True
      _ -> False
    formalRep arg = case arg of
      MVarArg v -> lookup (locKey v) (leFormalReps env)
      _ -> Nothing
    dstLane = case args of
      dst : _ -> formalRep dst
      _ -> Nothing
    srcLane = case args of
      _ : src : _ -> formalRep src
      _ -> Nothing
    isToAddr = dstLane == Just "addr" && srcLane == Just "unlifted"
    isFromAddr = dstLane == Just "unlifted" && srcLane == Just "addr"
    outsideFamily = case (dstLane, srcLane) of
      (Just "addr", Just "addr") -> True
      (Just "addr", Just "unlifted") -> False
      (Just "unlifted", Just "addr") -> False
      (dl, sl) -> any (== Just "addr") [dl, sl]
               || not (any (== Just "unlifted") [dl, sl])
    dstWant = if isToAddr then "addr" else "unlifted"
    srcWant = if isFromAddr then "addr" else "unlifted"
    physical = filter (not . isVoidRep) (map repSpelling reps)
    checkRes
      | physical == ["addr"] = pure ()
      | otherwise = refuseGen ("array-memcpy memcpy result reps "
          ++ show physical ++ ": want [\"addr\"]")
    checkLane what want arg = case formalRep arg of
      Just actual | actual /= want -> refuseGen ("array-memcpy memcpy "
        ++ what ++ " lane " ++ actual ++ ": want " ++ laneLabel want)
      _ -> pure ()
    laneLabel "addr" = "addr (Addr#)"
    laneLabel _ = "unlifted (ByteArray#)"
    refOps _what arg@(MVarArg _) = lowerRArg ctx env arg
    refOps what _ = refuseGen ("array-memcpy memcpy " ++ what
      ++ " operand must be a variable")
    castOps = [CCheckCast "ghcjvm/rts/ByteArray"]

-- Note [Suspending foreign waits are terminal transfers]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Family: exactly the three pinned suspending rows whose RTS legs
-- return an @Abi@ status instead of a value (Java
-- @Admission.fdReady@ \/ @fdReadSafe@ \/ @fdWriteSafe@ and
-- @Codegen.emitFdReadySafe@ \/ @emitFdReadSafe@ \/ @emitFdWriteSafe@;
-- RTS @FdWaitOps.fdReadySafe@ \/ @SafeIoOps.readSafe@ \/
-- @writeSafe@):
--
-- * @ccall safe fdReady(int32, word8, int64, word8, void#) -> int32@
--   into @FdWaitOps.fdReadySafe(Fiber,J,J,J)I@. The @isSock@ lane is
--   validated and never loaded: Java loads its @Val@ but emits no
--   load, and POSIX ignores it in the RTS leg.
-- * @capi safe@ wrapper22 @read(int32, addr, word64, void#) ->
--   int64@ into @SafeIoOps.readSafe(Fiber,J,Addr,J)I@.
-- * @capi safe@ wrapper20 @write(int32, addr, word64, void#) ->
--   int64@ into @SafeIoOps.writeSafe(Fiber,J,Addr,J)I@.
-- * @ccall safe@ static @read@\\/ @write@
--   (@int32, addr, word64, void#) -> int64@ (unix
--   @System.Posix.IO.Common.c_safe_read@ \\/ @c_safe_write@:
--   @CInt -> Ptr CChar -> CSize -> IO CSsize@, beneath
--   @$wfdReadBuf@ \\/ @$wfdWriteBuf@ \\/ @$wfdRead@ \\/ @$wfdWrite@)
--   into the same @SafeIoOps@ legs. The bare labels admit only the
--   @ccall@ spelling; the wrapper labels admit only the @capi@
--   spelling, so no label crosses conventions.
--
-- Each sequence mirrors the Java emitter's suspension protocol
-- exactly: @Fiber.clearResultBank()@, install
-- @ContinueResume.frame()@ into @Fiber.next@ BEFORE the RTS call,
-- then the call. On @CONTINUE@ (0) the RTS has staged the answer
-- in @f.w[0]@ (errno in the fiber device cell on @-1@): the bank
-- is cleared again (@clearResultBank@ preserves words) and
-- @RETURN@ (2) is returned. Every other status -- @BLOCK@ (3)
-- parking (the installed resume frame re-enters the pushed
-- continuation on wake), @FAULT@ (9), or any yield -- is returned
-- unchanged with @CIReturn@. Blocking is never collapsed into a
-- fabricated success, safety is never substituted, and no signal
-- or masking semantics are shortcut: an interruptible spelling
-- would need its own leg and refuses here by staying outside the
-- family.
--
-- Unsafe @fdReady@ calls pollReady directly, returning its signed
-- result without a resume frame. Only the safe spelling can suspend.
-- Outside this family (synchronous siblings, 'Nothing' here):
-- @poll@ (@FdWaitOps.nativePoll@ returns its @int@ directly),
-- and unsafe wrappers
-- 23\\/21 @read@\\/ @write@ (the synchronous @PosixFdOps@ rows in
-- 'foreignFiles'). The pinned 207 corpus carries no interruptible
-- @read@\\/ @write@ wrapper (ffi16: only the safe and unsafe pairs
-- above). The state argument must be the erased token
-- ('primStateToken'), word operands must sit on their pinned lanes
-- ('int32'\\/ @word8@\\/ @int64@\\/ @word64@ as declared), the buffer
-- must be an @addr@ variable, and the physical result reps
-- (void filtered from the declared reps) must be exactly
-- @[int32]@ for @fdReady@ or @[int64]@ for @read@\\/ @write@.

-- | Lower one suspending foreign wait as a terminal transfer (see
-- Note [Suspending foreign waits are terminal transfers]). The op
-- is the full 'MstgOp' and the last argument the declared result
-- reps with void included; physical reps are derived by filtering
-- void here. 'Nothing' means the op is outside the family; a
-- malformed in-family call is @Just (refuseGen ...@). The emitted
-- sequence ends in @CIReturn@ on every path and leaves the answer
-- in @f.w[0]@; the wiring caller owns the strict result-rep check.
lowerForeignWait :: MCtx -> LEnv -> MstgOp -> [MstgArg] -> [MstgRep]
                 -> Maybe (GenM [COp])
lowerForeignWait ctx env op args reps = case op of
  MForeignStatic "ccall" mode "fdReady" True | mode `elem` ["safe","unsafe"] -> Just $ do
    _ <- checkRes ["int32"]
    case args of
      [fdArg, writeArg, msecsArg, sockArg, stArg] -> do
        _ <- checkState stArg
        fdOps <- wordOps "fd" "int32" fdArg
        writeOps <- wordOps "write" "word8" writeArg
        msecsOps <- wordOps "msecs" "int64" msecsArg
        _ <- wordOps "isSock" "word8" sockArg
        if mode == "unsafe"
          then pure ([CLoadRef 1, CGetField "ghcjvm/rts/Fiber" "w" "[J", CPushInt 0]
            ++ fdOps ++ writeOps ++ msecsOps
            ++ [ CInvokeStatic "ghcjvm/rts/FdWaitOps" "pollReady" "(JJJ)I"
               , CI2L, CAStoreW, CPushInt 2, CIReturn ])
          else statusTail
            (clearBank ++ installFrame ++ [CLoadRef 1] ++ fdOps ++ writeOps
              ++ msecsOps
              ++ [ CInvokeStatic "ghcjvm/rts/FdWaitOps" "fdReadySafe"
                     "(Lghcjvm/rts/Fiber;JJJ)I" ])
      _ -> refuseGen ("foreign-wait fdReady arity: want 5, saw "
        ++ show (length args))
  MForeignStatic conv "safe" label True
    | Just (meth, name) <- lookup (conv, label) safeIoTable -> Just $ do
        _ <- checkRes ["int64"]
        case args of
          [fdArg, bufArg, countArg, stArg] -> do
            _ <- checkState stArg
            fdOps <- wordOps "fd" "int32" fdArg
            bufOps <- addrVarOps bufArg
            countOps <- wordOps "count" "word64" countArg
            statusTail
              (clearBank ++ installFrame ++ [CLoadRef 1] ++ fdOps ++ bufOps
                ++ [ CCheckCast "ghcjvm/rts/Addr" ] ++ countOps
                ++ [ CInvokeStatic "ghcjvm/rts/SafeIoOps" meth
                       "(Lghcjvm/rts/Fiber;JLghcjvm/rts/Addr;J)I" ])
          _ -> refuseGen ("foreign-wait " ++ name ++ " arity: want 4, saw "
            ++ show (length args))
  _ -> Nothing
  where
    safeIoTable =
      [ ( ("capi", "ghczuwrapperZC22ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZCread")
        , ("readSafe", "read"))
      , ( ("capi", "ghczuwrapperZC20ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZCwrite")
        , ("writeSafe", "write"))
      , ( ("ccall", "read"), ("readSafe", "read"))
      , ( ("ccall", "write"), ("writeSafe", "write")) ]
    physical = filter (not . isVoidRep) (map repSpelling reps)
    checkRes want
      | physical == want = pure ()
      | otherwise = refuseGen ("foreign-wait result reps " ++ show physical
          ++ ": want " ++ show want)
    checkState stArg
      | primStateToken env stArg = pure ()
      | otherwise = refuseGen
          "foreign-wait state argument is not the erased State# token"
    wordOps what want arg = do
      _ <- checkWordLane what want arg
      lowerWArg ctx env arg
    checkWordLane what want arg = case arg of
      MVarArg v -> case lookup (locKey v) (leFormalReps env) of
        Just actual | actual /= want -> refuseGen
          ("foreign-wait " ++ what ++ " lane " ++ actual
            ++ ": want " ++ want)
        _ -> pure ()
      MLitArg (NumberLit typ _)
        | typ == want -> pure ()
        | otherwise -> refuseGen
            ("foreign-wait " ++ what ++ " literal lane " ++ typ
              ++ ": want " ++ want)
      _ -> refuseGen ("foreign-wait " ++ what ++ " argument lane")
    addrVarOps arg@(MVarArg v) = do
      _ <- case lookup (locKey v) (leFormalReps env) of
        Just "addr" -> pure ()
        Just actual -> refuseGen
          ("foreign-wait buffer lane " ++ actual ++ ": want addr")
        Nothing -> pure ()
      lowerRArg ctx env arg
    addrVarOps _ = refuseGen "foreign-wait buffer argument must be a variable"
    clearBank =
      [ CLoadRef 1
      , CInvokeVirtual "ghcjvm/rts/Fiber" "clearResultBank" "()V" ]
    installFrame =
      [ CLoadRef 1
      , CInvokeStatic "ghcjvm/rts/ContinueResume" "frame"
          "()Lghcjvm/rts/Info;"
      , CPutField "ghcjvm/rts/Fiber" "next" "Lghcjvm/rts/Info;" ]
    statusTail callOps = do
      slot <- freshSlot SInt
      lCont <- freshLabel "fwait"
      GenM (\st -> Right (callOps
        ++ [ CStoreInt slot, CLoadInt slot, CIfEq lCont
           , CLoadInt slot, CIReturn
           , CLabel lCont ] ++ clearBank ++ [CPushInt 2, CIReturn], st))

-- Note [SAFE base_strerror_r is a blocking terminal transfer]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Family: exactly the pinned row
-- @ccall safe static base_strerror_r(int32, addr, word64-lit 512,
-- void#) -> int32@ (Java @Admission.fdStrerror@ \/
-- @Codegen.emitFdStrerror@; RTS @StrerrorOps.request(Fiber,int,
-- Addr,long)int@; ffi16 @GHC.Internal.Foreign.C.Error.errnoToIOError@).
--
-- Mirrors the Java emitter exactly: @ContinueResume.frame()@ is
-- installed into @Fiber.next@ BEFORE the call (no
-- @clearResultBank@ here -- the Java strerror emitter never clears
-- the bank, unlike the fdReady\\/read\\/write waits above), the
-- INT32 errno rides the long lane and narrows with @CL2I@, the
-- buffer is a checked @Addr@, and the buflen must be the pinned
-- word64 literal @512@. @StrerrorOps.request@ always returns
-- @Abi.BLOCK@ (3): it has already parked the fiber on the private
-- strerror lane, so the BLOCK status is returned unchanged under
-- @CIReturn@ (the Java @dup@ \\/ @if_icmpne@ shape). The trailing
-- Java @CONTINUE@ arm is unreachable for this row; in terminal
-- transfer form it pops the status and returns @RETURN@ (2) with
-- the answer already staged in @f.w[0]@ by lane completion. There
-- is no synchronous fast path and no direct @strerror@ call.
--
-- Outside this family ('Nothing' here): every unsafe\\/interruptible
-- spelling, the synchronous @strerror@ worker, and all other labels.
-- The state argument must be the erased token ('primStateToken'),
-- the errno a variable\\/literal on the @int32@ lane, the buffer an
-- @addr@ variable, the buflen exactly the word64 literal @512@, and
-- the physical result reps (void filtered) exactly @[int32]@.

-- Note [Capability and spark transfers]
-- getSpark# returns an Int# success flag and the spark closure, with
-- False as the lifted placeholder for an empty pool. Query processors
-- via the JVM's active CPU count. The scheduler has fixed capabilities,
-- so an actual resize is deliberately not advertised by this lowering.
lowerCapabilityTransfer :: MCtx -> LEnv -> MstgOp -> [MstgArg] -> [MstgRep]
                        -> Maybe (GenM [COp])
lowerCapabilityTransfer ctx env op args reps = case op of
  -- Both operations enqueue the lifted value without entering it.
  -- par# returns the RTS flag. spark# returns the original reference.
  MPrimOp "par#" -> Just $ do
    checkRes "par#" ["int"]
    case args of
      [arg] -> do
        payload <- sparkValue arg
        pure (deliverW (poolCap ++ payload ++
          [CInvokeStatic "ghcjvm/rts/SparkPrimopOps" "par"
            "(Lghcjvm/rts/SparkPool;ILjava/lang/Object;)J"]))
      _ -> refuseArity "par#" "want 1 ([lifted])"
  MPrimOp "spark#" -> Just $ do
    checkRes "spark#" ["lifted"]
    case args of
      [arg, stArg] -> do
        checkState "spark#" stArg
        payload <- sparkValue arg
        pure (deliverR (poolCap ++ payload ++
          [CInvokeStatic "ghcjvm/rts/SparkPrimopOps" "spark"
            "(Lghcjvm/rts/SparkPool;ILjava/lang/Object;)Ljava/lang/Object;"]))
      _ -> refuseArity "spark#" "want 2 ([lifted, State#])"
  MPrimOp "getSpark#" -> Just $ do
    _ <- checkRes "getSpark#" ["int", "lifted"]
    case args of
      [stArg] -> do
        _ <- checkState "getSpark#" stArg
        sparkSlot <- freshSlot SRef
        lEmpty <- freshLabel "getsparkempty"
        lDone <- freshLabel "getsparkdone"
        pure (poolCap
          ++ [ CInvokeStatic "ghcjvm/rts/SparkPrimopOps" "getSpark"
                 "(Lghcjvm/rts/SparkPool;I)Lghcjvm/rts/SparkPool$Spark;"
             , CStoreRef sparkSlot, CLoadRef sparkSlot, CIfNull lEmpty ]
          ++ storeRef0 [CLoadRef sparkSlot
            , CGetField "ghcjvm/rts/SparkPool$Spark" "thunk" "Ljava/lang/Object;"]
          ++ storeWord0 1
          ++ [CGoTo lDone, CLabel lEmpty]
          ++ storeWord0 0 ++ storeRef0 falseOps
          ++ [CLabel lDone, CPushInt 2, CIReturn])
      _ -> refuseGen ("capability-transfer getSpark# arity: want 1"
        ++ " ([State#]), saw " ++ show (length args))
  MForeignStatic conv safety label isFn
    | label `elem` ["getNumberOfProcessors"
                   , "rts_setMainThread"] -> Just $ do
        _ <- checkShape label conv safety isFn
        case label of
          "getNumberOfProcessors" -> do
            _ <- checkRes label ["word32"]
            case args of
              [stArg] -> do
                _ <- checkState label stArg
                slot <- freshSlot SLong
                pure ([CInvokeStatic "ghcjvm/rts/ThreadObserveOps" "availableProcessors" "()J"
                      , CStoreLong slot] ++ storeLong0 slot ++ [CPushInt 2, CIReturn])
              _ -> refuseArity label "want 1 ([State#])"
          _ -> do
            _ <- checkResEmpty label
            case args of
              [weakArg, stArg] -> do
                _ <- checkState label stArg
                weakOps <- refVarOps label weakArg
                pure (weakOps
                  ++ [ CInvokeStatic "ghcjvm/rts/TopHandlerOps" "installMainThread"
                         "(Ljava/lang/Object;)Ljava/lang/Object;"
                     , CPop, CPushInt 2, CIReturn ])
              _ -> refuseArity label "want 2 ([unlifted, void#])"
  _ -> Nothing
  where
    physical = filter (not . isVoidRep) (map repSpelling reps)
    declared = map repSpelling reps
    poolCap =
      [ CLoadRef 1, CGetField "ghcjvm/rts/Fiber" "scheduler" "Lghcjvm/rts/Scheduler;"
      , CGetField "ghcjvm/rts/Scheduler" "sparks" "Lghcjvm/rts/SparkPool;"
      , CLoadRef 1, CGetField "ghcjvm/rts/Fiber" "capId" "I" ]
    sparkValue arg@(MVarArg v) = case lookup (locKey v) (leFormalReps env) of
      Just rep | rep /= "lifted" -> refuseGen ("non-lifted spark value " ++ rep)
      _ -> lowerRArg ctx env arg
    sparkValue _ = refuseGen "spark value must be a lifted variable"
    falseOps =
      [ CNew "ghcjvm/rts/Con$C0", CDup, CPushString "GHC.Types.False"
      , CPushInt 1, CPushInt 0, CNewByteArray
      , CInvokeStatic "ghcjvm/rts/Info" "constructor"
          "(Ljava/lang/String;I[B)Lghcjvm/rts/Info;"
      , CInvokeSpecial "ghcjvm/rts/Con$C0" "<init>" "(Lghcjvm/rts/Info;)V" ]
    storeRef0 vals =
      [ CLoadRef 1, CGetField "ghcjvm/rts/Fiber" "r" "[Ljava/lang/Object;"
      , CPushInt 0 ] ++ vals ++ [CAStoreR]
    storeWord0 tag =
      [ CLoadRef 1, CGetField "ghcjvm/rts/Fiber" "w" "[J"
      , CPushInt 0, CPushLong tag, CAStoreW ]
    storeLong0 slot =
      [ CLoadRef 1, CGetField "ghcjvm/rts/Fiber" "w" "[J"
      , CPushInt 0, CLoadLong slot, CAStoreW ]
    checkRes label want
      | physical == want = pure ()
      | otherwise = refuseGen ("capability-transfer " ++ label
          ++ " result reps " ++ show physical ++ ": want " ++ show want)
    checkResEmpty label
      | null declared = pure ()
      | otherwise = refuseGen ("capability-transfer " ++ label
          ++ " result reps " ++ show declared ++ ": want []")
    checkShape label conv safety isFn
      | conv == "ccall" && isFn && safety == wantSafety = pure ()
      | otherwise = refuseGen ("capability-transfer " ++ label ++ " shape "
          ++ conv ++ " " ++ safety ++ " function=" ++ show isFn
          ++ ": want ccall " ++ wantSafety ++ " static function")
      where
        wantSafety = "unsafe"
    checkState label stArg
      | primStateToken env stArg = pure ()
      | otherwise = refuseGen ("capability-transfer " ++ label
          ++ " state argument is not the erased State# token")
    refuseArity label want = refuseGen ("capability-transfer " ++ label
      ++ " arity: " ++ want ++ ", saw " ++ show (length args) ++ " args")
    refVarOps _ arg@(MVarArg v) = do
      _ <- case lookup (locKey v) (leFormalReps env) of
        Just "unlifted" -> pure ()
        Just actual -> refuseGen ("capability-transfer rts_setMainThread lane "
          ++ actual ++ ": want unlifted")
        Nothing -> pure ()
      lowerRArg ctx env arg
    refVarOps _ _ = refuseGen
      "capability-transfer rts_setMainThread argument must be a variable"

-- Note [Heap observation primops are terminal transfers]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Family: exactly the three bare @MPrimOp@s below. 'Nothing' outside
-- it; a malformed in-family call is @Just (refuseGen ...)@. Every
-- path ends in @CIReturn@, so callers wire it only where a transfer
-- is in progress, with the strict result check at @MOp@ (tail, multi
-- and single-word alike). The physical result reps (void filtered)
-- must be exactly @[int]@ for all three.
--
-- * @closureSize#@ @[lifted] -> [int]@ (pinned
--   @GHC.Internal.Heap.Closures.closureSize@: one @lifted@ variable,
--   @result_reps [int]@; probe22\/result25 FAIL "unsupported primop
--   closureSize#"). Java @HeapClosureFamily.emitClosureSize@:
--   reference operand, no cast (the RTS kind gates refuse precisely),
--   @ghcjvm.rts.HeapClosureOps.closureSize(Fiber,Object)int@. The RTS
--   entry measures the real carrier (boxed DataCons, dynamic THUNK,
--   PAP, arrays, mutable cells) in machine words into @f.w[0]@, or
--   returns @Abi.FAULT@ with a named @REFUSED@ on any other carrier.
--   No size is fabricated here: no layout table is consulted and no
--   carrier is entered or forced.
-- * @whereFrom#@ @[lifted, addr, void] -> [int]@ (pinned
--   @GHC.Internal.InfoProv.Types.getIPE1_sat@: @obj@ lifted, @p@
--   addr, @void#@ state token, @result_reps [int]@). Java
--   @WhereFromFamily.emitWhereFrom@: both reference lanes resolved,
--   the out buffer @checkcast@ to @ghcjvm.rts.Addr@ (null flows into
--   the RTS refusal), the trailing @State#@ token validated, then
--   @ghcjvm.rts.WhereFromOps.whereFrom(Fiber,Object,Addr)int@. The
--   RTS fills the out buffer from the closure's CURRENT info-table
--   @InfoProvEnt@ and publishes the hit\/miss flag in @f.w[0]@; a miss
--   leaves the buffer untouched, an unsupported carrier faults. The
--   closure is inspected only: never entered, forced, or chased.
-- * @numSparks#@ @[void] -> [int]@ (pinned
--   @GHC.Internal.Conc.Sync.numSparks1@: the @void#@ state token as
--   sole argument, @result_reps [int]@). Java @SparkFamily@
--   @emitNumSparks@: the calling fiber's shared pool and capability
--   into @ghcjvm.rts.SparkPrimopOps.numSparks(SparkPool,int)long@,
--   which returns the local pool's real pending-element count
--   (@pool.pending(cap)@). No counter is fabricated: the count is
--   read from the live pool on every call. The @long@ result is
--   staged into @f.w[0]@ (the word array and index are pushed before
--   the pool\/capability operands) and @RETURN@ (2) is returned.
--
-- @closureSize#@ and @whereFrom#@ are status ops: the RTS returns its
-- actual @Abi@ status (@RETURN@ with the answer already in @f.w[0]@,
-- @FAULT@ on refusal), propagated untouched under @CIReturn@ -- the
-- @lowerWeakTransfer@ precedent, and the terminal form of the Java
-- @dispatchSimple@ (dup, compare @FAULT@, return) fused with the
-- tail delivery, since the integrator's @MOp@ wiring owns the
-- continuation. The state argument must be the erased token
-- ('primStateToken'); reference operands must be variables
-- ('lowerRArg' refuses literal\/word\/void lanes); the @whereFrom#@
-- out buffer must be an @addr@ variable when its formal rep is
-- recorded.
lowerHeapObservation :: MCtx -> LEnv -> MstgOp -> [MstgArg] -> [MstgRep]
                     -> Maybe (GenM [COp])
lowerHeapObservation ctx env (MPrimOp name) args reps
  | name `elem` ["closureSize#", "whereFrom#", "numSparks#"] = Just $ do
      _ <- checkRes
      case name of
        "closureSize#" -> case args of
          [closureArg] -> do
            closureOps <- refVarOps "closure" closureArg
            pure ([CLoadRef 1] ++ closureOps
              ++ [ CInvokeStatic "ghcjvm/rts/HeapClosureOps" "closureSize"
                     "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I"
                 , CIReturn ])
          _ -> refuseArity "want 1 ([lifted])"
        "whereFrom#" -> case args of
          [closureArg, outArg, stArg] -> do
            _ <- checkState stArg
            closureOps <- refVarOps "closure" closureArg
            outOps <- addrVarOps outArg
            pure ([CLoadRef 1] ++ closureOps ++ outOps
              ++ [ CCheckCast "ghcjvm/rts/Addr"
                 , CInvokeStatic "ghcjvm/rts/WhereFromOps" "whereFrom"
                     "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Lghcjvm/rts/Addr;)I"
                 , CIReturn ])
          _ -> refuseArity "want 3 ([lifted, addr, State#])"
        _ -> case args of
          [stArg] -> do
            _ <- checkState stArg
            pure ([ CLoadRef 1, CGetField "ghcjvm/rts/Fiber" "w" "[J"
                  , CPushInt 0 ]
              ++ poolCap
              ++ [ CInvokeStatic "ghcjvm/rts/SparkPrimopOps" "numSparks"
                     "(Lghcjvm/rts/SparkPool;I)J"
                 , CAStoreW, CPushInt 2, CIReturn ])
          _ -> refuseArity "want 1 ([State#])"
  | otherwise = Nothing
  where
    physical = filter (not . isVoidRep) (map repSpelling reps)
    poolCap =
      [ CLoadRef 1, CGetField "ghcjvm/rts/Fiber" "scheduler" "Lghcjvm/rts/Scheduler;"
      , CGetField "ghcjvm/rts/Scheduler" "sparks" "Lghcjvm/rts/SparkPool;"
      , CLoadRef 1, CGetField "ghcjvm/rts/Fiber" "capId" "I" ]
    checkRes
      | physical == ["int"] = pure ()
      | otherwise = refuseGen ("heap-observe " ++ name ++ " result reps "
          ++ show physical ++ ": want " ++ show ["int"])
    checkState stArg
      | primStateToken env stArg = pure ()
      | otherwise = refuseGen ("heap-observe " ++ name
          ++ " state argument is not the erased State# token")
    refVarOps _ arg@(MVarArg _) = lowerRArg ctx env arg
    refVarOps what _ = refuseGen ("heap-observe " ++ name ++ " " ++ what
      ++ " argument must be a variable")
    addrVarOps arg@(MVarArg v) = do
      _ <- case lookup (locKey v) (leFormalReps env) of
        Just "addr" -> pure ()
        Just actual -> refuseGen ("heap-observe " ++ name
          ++ " out-buffer lane " ++ actual ++ ": want addr")
        Nothing -> pure ()
      lowerRArg ctx env arg
    addrVarOps _ = refuseGen ("heap-observe " ++ name
      ++ " out-buffer argument must be a variable")
    refuseArity want = refuseGen ("heap-observe " ++ name ++ " arity: "
      ++ want ++ ", saw " ++ show (length args) ++ " args")
lowerHeapObservation _ _ _ _ _ = Nothing


-- | Lower the SAFE @base_strerror_r@ row as a terminal transfer
-- (see Note [SAFE base_strerror_r is a blocking terminal transfer]).
-- The op is the full 'MstgOp' and the last argument the declared
-- result reps with void included; physical reps are derived by
-- filtering void here. 'Nothing' means the op is outside the
-- family; a malformed in-family call is @Just (refuseGen ...@).
-- The emitted sequence ends in @CIReturn@ on every path and, on
-- the @RETURN@ path, leaves the answer in @f.w[0]@; the wiring
-- caller owns the strict result-rep check.
-- Note [kevent is a blocking terminal transfer]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Family: exactly the bare static foreign label @kevent@: @ccall@
-- @unsafe@ static function. Safe calls require a scheduler handoff.
-- with args @[int32 kqfd, addr changelist, int32|word32 nchanges,
-- addr eventlist, int32 nevents, addr timespec, State#]@ and
-- physical result reps exactly @[int32]@. These are the actual
-- pinned-corpus shapes (@GHC.Internal.Event.KQueue.new9_sat@:
-- change-only, @eventlist@ null and @nevents@ the literal 0;
-- @new13_sat@: wait, @changelist@ null and @nchanges@ the literal
-- 0), confirmed against the 207-module JSTG corpus. The older
-- Java admission shape omitted @nevents@ and read the fifth
-- argument as the timespec pointer; that shape is refused here,
-- never reinterpreted, because it would pass a pointer truncation
-- as the event count and drop the timeout.
--
-- The sequence pushes the @Fiber.w@ array and index 0 first, then
-- the six operands in C order (@kqfd@ and the counts on the long
-- lane, the three pointers checked to @ghcjvm\\/rts\\/Addr@;
-- @nullAddr#@ literals ride 'lowerRArg' to the pure-zero @Addr@,
-- which the RTS leg maps to C @NULL@), then calls
-- @FdWaitOps.nativeKevent(J,Object,J,Object,J,Object)I@, widens
-- the @int@ rc with @CI2L@, stores it into @Fiber.w[0]@, and ends
-- @CPushInt 2, CIReturn@ (@RETURN@) -- a terminal transfer, like
-- 'lowerThreadMeta'. The rc is the real @kevent(2)@ return
-- verbatim (number of events, or -1); on -1 the RTS leg has
-- already published the captured errno through @DeviceErrno@ for
-- the pinned @__hscore_get_errno@ readback, so no success is
-- fabricated and no mask or timeout is invented. No resume frame
-- is installed: the leg is a synchronous blocking syscall that
-- returns the rc directly (it never parks the fiber or returns an
-- @Abi@ status), and the pinned @unsafe@ spelling carries the
-- same no-delivery-during-call meaning as native. The safe @capi@
-- wait-only wrapper installs ContinueResume and parks on the safe
-- I/O worker lane until the owner accepts the exact completion.
--
-- | Lower the bare @kevent@ foreign call as a terminal transfer
-- (see Note [kevent is a blocking terminal transfer]). The op is
-- the full 'MstgOp' and the last argument the declared result
-- reps with void included; the physical reps are derived by
-- filtering void here. 'Nothing' means the op is outside the
-- family; a malformed in-family call is @Just (refuseGen ...@).
-- The emitted sequence ends in @CIReturn@ on every path and
-- leaves the @int32@ rc in @f.w[0]@; the wiring caller owns the
-- strict result-rep check at the @MOp@.
lowerKeventTransfer :: MCtx -> LEnv -> MstgOp -> [MstgArg] -> [MstgRep]
                    -> Maybe (GenM [COp])
lowerKeventTransfer ctx env (MForeignStatic conv safety label isFn) args reps
  | label == "kevent" || label == capiKeventLabel = Just $ do
      _ <- checkShape
      _ <- checkRes
      case args of
        [kqfdArg, changeArg, nchArg, eventsArg, nevArg, tsArg, stArg] -> do
          _ <- checkState stArg
          kqfdOps <- wordOps "kqfd" ["int32"] kqfdArg
          -- The blocking wrapper is the wait-only form. Do not
          -- silently discard changes supplied to the registration API.
          case (changeArg, nchArg) of
            _ | label /= capiKeventLabel -> pure ()
            (MLitArg NullAddrLit, MLitArg (NumberLit "int32" "0")) -> pure ()
            _ -> refuseGen "safe kevent requires an empty change list"
          changeOps <- addrOps "changelist" changeArg
          nchOps <- wordOps "nchanges" nchWant nchArg
          eventsOps <- addrOps "eventlist" eventsArg
          nevOps <- wordOps "nevents" ["int32"] nevArg
          tsOps <- addrOps "timespec" tsArg
          if label == capiKeventLabel
            then suspendingForeignCall ([CLoadRef 1]
              ++ kqfdOps ++ changeOps ++ nchOps ++ eventsOps ++ nevOps
              ++ tsOps
              ++ [ CInvokeStatic "ghcjvm/rts/FdWaitOps" "nativeKeventSafe"
                     "(Lghcjvm/rts/Fiber;JLjava/lang/Object;JLjava/lang/Object;JLjava/lang/Object;)I" ])
            else pure ([ CLoadRef 1, CGetField "ghcjvm/rts/Fiber" "w" "[J"
                , CPushInt 0 ]
              ++ kqfdOps ++ changeOps ++ nchOps ++ eventsOps ++ nevOps
              ++ tsOps
              ++ [ CInvokeStatic "ghcjvm/rts/FdWaitOps" "nativeKevent"
                   "(JLjava/lang/Object;JLjava/lang/Object;JLjava/lang/Object;)I"
               , CI2L, CAStoreW, CPushInt 2, CIReturn ])
        _ -> refuseArity
  | otherwise = Nothing
  where
    capiKeventLabel =
      "ghczuwrapperZC0ZCghczminternalZCGHCziInternalziEventziKQueueZCkevent"
    nchWant
      | label == capiKeventLabel = ["int32"]
      | otherwise = ["int32", "word32"]
    physical = filter (not . isVoidRep) (map repSpelling reps)
    checkShape
      | label == "kevent" && conv == "ccall" && safety == "unsafe"
          && isFn = pure ()
      | label == capiKeventLabel && conv == "capi" && safety == "safe"
          && isFn = pure ()
      | otherwise = refuseGen ("kevent shape: want ccall unsafe static "
          ++ "bare kevent or capi safe static wrapper, saw "
          ++ show (conv, safety, label, isFn))
    checkRes
      | physical == ["int32"] = pure ()
      | otherwise = refuseGen ("kevent result reps " ++ show physical
          ++ ": want [\"int32\"]")
    checkState stArg
      | primStateToken env stArg = pure ()
      | otherwise = refuseGen
          "kevent state argument is not the erased State# token"
    refuseArity = refuseGen ("kevent arity: want 7 ([kqfd, changelist, "
      ++ "nchanges, eventlist, nevents, timespec, State#]), saw "
      ++ show (length args) ++ " args")
    wordOps what want arg = do
      _ <- checkWordLane what want arg
      lowerWArg ctx env arg
    checkWordLane what want arg = case arg of
      MVarArg v -> case lookup (locKey v) (leFormalReps env) of
        Just actual | actual `notElem` want -> refuseGen
          ("kevent " ++ what ++ " lane " ++ actual ++ ": want " ++ show want)
        _ -> pure ()
      MLitArg (NumberLit typ _)
        | typ `elem` want -> pure ()
        | otherwise -> refuseGen ("kevent " ++ what ++ " literal lane "
            ++ typ ++ ": want " ++ show want)
      _ -> refuseGen ("kevent " ++ what ++ " argument lane")
    addrOps what arg@(MVarArg v) = do
      _ <- case lookup (locKey v) (leFormalReps env) of
        Just "addr" -> pure ()
        Just actual -> refuseGen
          ("kevent " ++ what ++ " lane " ++ actual ++ ": want addr")
        Nothing -> pure ()
      (++ [CCheckCast "ghcjvm/rts/Addr"]) <$> lowerRArg ctx env arg
    addrOps _ arg@(MLitArg NullAddrLit) =
      (++ [CCheckCast "ghcjvm/rts/Addr"]) <$> lowerRArg ctx env arg
    addrOps what _ = refuseGen ("kevent " ++ what
      ++ " argument must be an addr variable or nullAddr#")
lowerKeventTransfer _ _ _ _ _ = Nothing

-- Note [Terminal foreign shutdown is a transfer, not a call]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Family: exactly @shutdownHaskellAndExit@ and
-- @shutdownHaskellAndSignal@ (Java @Admission.shutdownExit@ \/
-- @shutdownSignal@, @Codegen.emitShutdown@; RTS
-- @RuntimeExitOps.shutdownAndExit@ \/ @shutdownAndSignal@):
-- @ccall safe@ static function, args
-- @[int32 code|sig, int32 fast, void#]@, declared result reps
-- exactly @[]@ (the pinned ffi16 rows in
-- @GHC.Internal.TopHandler.$wexitHelper@, including the literal
-- @255@ code lane). Both int32 operands ride the long lane
-- ('lowerWArg'; the RTS leg range-checks the signed C int before
-- narrowing and treats any nonzero @fast@ as fast exit). The
-- running fiber (@CLoadRef 1@) plus both operands call
-- @RuntimeExitOps.shutdownAndExit@ \/ @shutdownAndSignal@
-- @(Lghcjvm/rts/Fiber;JJ)I@, which publishes the volatile
-- scheduler exit request and returns @Abi.EXIT_REQUEST@; that
-- scheduler status is returned directly with @CIReturn@ -- no
-- @CI2L@, no continuation, no result bank. No process termination
-- or signal is issued here: @Main@ owns flush and signal delivery.
-- This is the terminal-transfer exception to the empty-stack
-- @[]@ result check at the @MOp@ callsites (tail, multi, and
-- single-word), which the integrator owns.
--
-- | Lower one terminal foreign shutdown (see
-- Note [Terminal foreign shutdown is a transfer, not a call]).
-- The op is the full 'MstgOp' and the last argument the declared
-- result reps; they must be exactly @[]@. 'Nothing' means the
-- label is outside the family; a malformed in-family call is
-- @Just (refuseGen ...)@. The emitted sequence ends in
-- @CIReturn@ carrying the scheduler exit status.
lowerForeignShutdown :: MCtx -> LEnv -> MstgOp -> [MstgArg] -> [MstgRep]
                     -> Maybe (GenM [COp])
lowerForeignShutdown ctx env op args reps = case op of
  MForeignStatic conv safety label isFn
    | label `elem` ["shutdownHaskellAndExit", "shutdownHaskellAndSignal"] ->
        Just $ do
          _ <- checkShape label conv safety isFn
          _ <- checkRes label
          case args of
            [codeArg, fastArg, stArg] -> do
              _ <- checkState label stArg
              codeOps <- wordOps label "code" codeArg
              fastOps <- wordOps label "fast" fastArg
              pure ([CLoadRef 1] ++ codeOps ++ fastOps
                ++ [ CInvokeStatic "ghcjvm/rts/RuntimeExitOps"
                       (if label == "shutdownHaskellAndExit"
                          then "shutdownAndExit" else "shutdownAndSignal")
                       "(Lghcjvm/rts/Fiber;JJ)I"
                   , CIReturn ])
            _ -> refuseGen ("foreign-shutdown " ++ label ++ " arity: want 3, saw "
              ++ show (length args))
  _ -> Nothing
  where
    checkShape label conv safety isFn
      | conv == "ccall" && safety == "safe" && isFn = pure ()
      | otherwise = refuseGen ("foreign-shutdown " ++ label
          ++ " shape " ++ conv ++ " " ++ safety ++ " function=" ++ show isFn
          ++ ": want ccall safe static function")
    checkRes label
      | null reps = pure ()
      | otherwise = refuseGen ("foreign-shutdown " ++ label ++ " result reps "
          ++ show (map repSpelling reps) ++ ": want []")
    checkState label stArg
      | primStateToken env stArg = pure ()
      | otherwise = refuseGen
          ("foreign-shutdown " ++ label
            ++ " state argument is not the erased State# token")
    wordOps label what arg = do
      _ <- checkWordLane label what arg
      lowerWArg ctx env arg
    checkWordLane label what arg = case arg of
      MVarArg v -> case lookup (locKey v) (leFormalReps env) of
        Just actual | actual /= "int32" -> refuseGen
          ("foreign-shutdown " ++ label ++ " " ++ what ++ " lane " ++ actual
            ++ ": want int32")
        _ -> pure ()
      MLitArg (NumberLit typ _)
        | typ == "int32" -> pure ()
        | otherwise -> refuseGen
            ("foreign-shutdown " ++ label ++ " " ++ what ++ " literal lane "
              ++ typ ++ ": want int32")
      _ -> refuseGen ("foreign-shutdown " ++ label ++ " " ++ what
        ++ " argument lane")

-- Note [Foreign fork is an unavailable syscall, not a call]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Family: exactly @GHC.Internal.System.Posix.Internals.c_fork@,
-- @ccall unsafe static fork@ (a function) with args @[State#]@
-- and physical result reps exactly @[int32]@ (pinned probe28
-- FAIL 115; JSTG @result_reps ["int32"]@, sole argument the
-- erased @void#@ token). A JVM cannot safely fork a copy of its
-- own image, so actual process replication is unsupported on
-- this target: this helper never issues a fork and never
-- fabricates a pid (child-side @0@ or parent-side positive).
-- Instead it calls @PosixPidOps.fork()I@, which publishes the
-- real host-ABI @ENOSYS@ (Darwin 78, Linux 38) to the
-- @DeviceErrno@ cell and returns @-1@ exactly like a failing C
-- @fork@, so @throwErrnoIfMinus1@ raises the documented
-- unavailable-syscall error. The @int@ rc is widened (@CI2L@)
-- into @Fiber.w[0]@, then @CPushInt 2, CIReturn@ (@RETURN@) --
-- a terminal transfer, like 'lowerKeventTransfer'. This is
-- the C @fork@ foreign op only; the Haskell thread primitive
-- @fork#@\/@forkOn#@ ('lowerForkTransfer', @ForkOps@) is a
-- different operation and is untouched. Every other
-- convention or signature for label @fork@ (safe, capi,
-- interruptible, non-function, wrong reps, wrong arity,
-- non-token state) refuses fail-closed here, never falling
-- through to a synchronous-call row.
--
-- | Lower the @fork@ foreign call as a terminal transfer
-- (see Note [Foreign fork is an unavailable syscall, not a
-- call]). The op is the full 'MstgOp' and the last argument
-- the declared result reps with void included; physical reps
-- are derived by filtering void here. 'Nothing' means the
-- label is outside the family; a malformed in-family call is
-- @Just (refuseGen ...)@. The emitted sequence ends in
-- @CIReturn@ on every path and leaves @-1@ in @f.w[0]@; the
-- wiring caller owns the strict result-rep check at the
-- @MOp@.
lowerForeignFork :: MCtx -> LEnv -> MstgOp -> [MstgArg] -> [MstgRep]
                -> Maybe (GenM [COp])
lowerForeignFork _ctx env op args reps = case op of
  MForeignStatic conv safety label isFn
    | label == "fork" -> Just $ do
        _ <- checkShape conv safety isFn
        _ <- checkRes
        case args of
          [stArg] -> do
            _ <- checkState stArg
            pure [ CLoadRef 1, CGetField "ghcjvm/rts/Fiber" "w" "[J"
                 , CPushInt 0
                 , CInvokeStatic "ghcjvm/rts/PosixPidOps" "fork" "()I"
                 , CI2L, CAStoreW, CPushInt 2, CIReturn ]
          _ -> refuseGen ("foreign-fork fork arity: want 1"
            ++ " ([State#]), saw " ++ show (length args))
  _ -> Nothing
  where
    physical = filter (not . isVoidRep) (map repSpelling reps)
    checkShape conv safety isFn
      | conv == "ccall" && safety == "unsafe" && isFn = pure ()
      | otherwise = refuseGen ("foreign-fork fork shape "
          ++ show (conv, safety, isFn)
          ++ ": want ccall unsafe static function")
    checkRes
      | physical == ["int32"] = pure ()
      | otherwise = refuseGen ("foreign-fork fork result reps "
          ++ show physical ++ ": want [\"int32\"]")
    checkState stArg
      | primStateToken env stArg = pure ()
      | otherwise = refuseGen
          "foreign-fork fork state argument is not the erased State# token"

-- Note [Suspending foreign calls]
-- Publish a resume point before a request can park. A synchronous
-- result is already in the word bank. For a parked call the owner
-- writes it at handoff, then ContinueResume delivers it. Propagate
-- BLOCK and FAULT unchanged and leave the stack empty at labels.
suspendingForeignCall :: [COp] -> GenM [COp]
suspendingForeignCall call = do
  slot <- freshSlot SInt
  done <- freshLabel "ffi"
  let clear = [ CLoadRef 1
              , CInvokeVirtual "ghcjvm/rts/Fiber" "clearResultBank" "()V" ]
      resume = [ CLoadRef 1
               , CInvokeStatic "ghcjvm/rts/ContinueResume" "frame" "()Lghcjvm/rts/Info;"
               , CPutField "ghcjvm/rts/Fiber" "next" "Lghcjvm/rts/Info;" ]
  pure (clear ++ resume ++ call
     ++ [ CStoreInt slot, CLoadInt slot, CIfEq done
        , CLoadInt slot, CIReturn, CLabel done ] ++ clear ++ [CPushInt 2, CIReturn])

-- Note [Suspending __hscore_open is a terminal transfer]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Family: exactly the two pinned suspending twins
-- @ccall safe __hscore_open(addr,int32,word16,void#) -> int32@
-- and @ccall interruptible __hscore_open(...)@ (pinned
-- @GHC.Internal.System.Posix.Internals.c_safe_open_@ \/
-- @c_safe_open1_@ \/ @c_interruptible_open_@ \/ @c_interruptible_open1@),
-- into RTS @OpenRequestOps.openSafe@ \/ @openInterruptible@
-- @(Fiber,Addr,J,J)I@: the path leases off-capability, the fiber parks
-- with capability release, and the worker posts the fd (or -1 with the
-- exact errno) through the safe-io completion the scheduler already
-- applies. Each sequence mirrors 'lowerForeignWait' exactly:
-- @Fiber.clearResultBank()@, install @ContinueResume.frame()@ into
-- @Fiber.next@ BEFORE the RTS call, then the call; on @CONTINUE@ (0)
-- the answer is staged in @f.w[0]@, the bank is cleared again and
-- @RETURN@ (2) is returned; every other status is returned unchanged
-- with @CIReturn@. Blocking is never collapsed into a fabricated
-- success and neither spelling is promoted to the synchronous unsafe
-- @PosixFdOps.open@ row (which stays in 'foreignFiles' for the unsafe
-- twin only). The mode operand rides its pinned @word16@ lane. The
-- state argument must be the erased token ('primStateToken'), the
-- path must be an @addr@ variable, flags @int32@, mode @word16@, and
-- the physical result reps must be exactly @[int32]@. Name outside
-- the family is 'Nothing'; every malformed in-family shape is
-- @Just (refuseGen ...)@.

-- | Lower one suspending @__hscore_open@ as a terminal transfer (see
-- Note [Suspending __hscore_open is a terminal transfer]). The op is
-- the full 'MstgOp' and the last argument the declared result reps
-- with void included; physical reps are derived by filtering void
-- here. 'Nothing' means the op is outside the family; a malformed
-- in-family call is @Just (refuseGen ...)@. The emitted sequence
-- ends in @CIReturn@ on every path and leaves the answer in
-- @f.w[0]@; the wiring caller owns the strict result-rep check.
lowerOpenTransfer :: MCtx -> LEnv -> MstgOp -> [MstgArg] -> [MstgRep]
                  -> Maybe (GenM [COp])
lowerOpenTransfer ctx env op args reps = case op of
  MForeignStatic "ccall" safety "__hscore_open" True
    | safety `elem` ["safe", "interruptible"] -> Just $ do
        _ <- checkRes ["int32"]
        case args of
          [pathArg, flagsArg, modeArg, stArg] -> do
            _ <- checkState stArg
            pathOps <- addrVarOps pathArg
            flagsOps <- wordOps "flags" "int32" flagsArg
            modeOps <- wordOps "mode" "word16" modeArg
            suspendingForeignCall
              ([CLoadRef 1] ++ pathOps
                ++ [ CCheckCast "ghcjvm/rts/Addr" ] ++ flagsOps ++ modeOps
                ++ [ CInvokeStatic "ghcjvm/rts/OpenRequestOps"
                       (if safety == "safe" then "openSafe" else "openInterruptible")
                       "(Lghcjvm/rts/Fiber;Lghcjvm/rts/Addr;JJ)I" ])
          _ -> refuseGen ("open-transfer __hscore_open arity: want 4, saw "
            ++ show (length args))
  _ -> Nothing
  where
    physical = filter (not . isVoidRep) (map repSpelling reps)
    checkRes want
      | physical == want = pure ()
      | otherwise = refuseGen ("open-transfer result reps " ++ show physical
          ++ ": want " ++ show want)
    checkState stArg
      | primStateToken env stArg = pure ()
      | otherwise = refuseGen
          "open-transfer state argument is not the erased State# token"
    wordOps what want arg = do
      _ <- checkWordLane what want arg
      lowerWArg ctx env arg
    checkWordLane what want arg = case arg of
      MVarArg v -> case lookup (locKey v) (leFormalReps env) of
        Just actual | actual /= want -> refuseGen
          ("open-transfer " ++ what ++ " lane " ++ actual
            ++ ": want " ++ want)
        _ -> pure ()
      MLitArg (NumberLit typ _)
        | typ == want -> pure ()
        | otherwise -> refuseGen
            ("open-transfer " ++ what ++ " literal lane " ++ typ
              ++ ": want " ++ want)
      _ -> refuseGen ("open-transfer " ++ what ++ " argument lane")
    addrVarOps arg@(MVarArg v) = do
      _ <- case lookup (locKey v) (leFormalReps env) of
        Just "addr" -> pure ()
        Just actual -> refuseGen
          ("open-transfer path lane " ++ actual ++ ": want addr")
        Nothing -> pure ()
      lowerRArg ctx env arg
    addrVarOps _ = refuseGen "open-transfer path argument must be a variable"

-- Note [Interruptible OFD lock is a terminal transfer]
-- Family: exactly the pinned row @foreign capi interruptible static@
-- @ghczuwrapperZC0ZCghczminternalZCGHCziInternalziIOziHandleziLockziLinuxOFDZCfcntl@
-- with shape @(int32, int32, addr, void#) -> int32@ (fd, OFD command,
-- Linux-layout @struct flock@ storage; Java
-- @Admission.fcntlOfdLock@ \\/ @Codegen.emitFcntlOfdLock@). Mirrors the
-- suspending-foreign-wait protocol of 'lowerForeignWait' exactly:
-- @Fiber.clearResultBank()@, @ContinueResume.frame()@ installed into
-- @Fiber.next@ BEFORE the call, then @OfdWaitOps.request@. The RTS leg
-- decides inline ({@code Abi.CONTINUE}, answer in @f.w[0]@, errno in
-- the fiber device cell on @-1@) for every nonblocking command and
-- for uncontended @F_OFD_SETLKW@; only a contended @SETLKW@ parks the
-- fiber on the OFD lane (interruptible, capability released) and the
-- worker's completion re-enters the installed frame. Every other
-- status ({@code BLOCK} parking, {@code FAULT}) returns unchanged
-- under @CIReturn@; the @CONTINUE@ arm clears the bank again and
-- returns @RETURN@ (2). The kernel blocking wait is never issued and
-- no carrier monitor wait exists. Name outside the family is
-- 'Nothing'; every malformed in-family shape (wrong conv\\/safety,
-- non-function, arity, lanes, state token, result reps) is
-- @Just (refuseGen ...)@. The state argument must be the erased token
-- ('primStateToken'), fd\\/cmd must sit on the @int32@ lane, the flock
-- must be an @addr@ variable, and physical result reps (void
-- filtered) must be exactly @[int32]@.
lowerOfdTransfer :: MCtx -> LEnv -> MstgOp -> [MstgArg] -> [MstgRep]
                 -> Maybe (GenM [COp])
lowerOfdTransfer ctx env op args reps = case op of
  MForeignStatic conv safety label isFn
    | label == ofdLabel -> Just $ do
        _ <- checkShape conv safety isFn
        _ <- checkRes
        case args of
          [fdArg, cmdArg, flockArg, stArg] -> do
            _ <- checkState stArg
            fdOps <- wordOps "fd" "int32" fdArg
            cmdOps <- wordOps "cmd" "int32" cmdArg
            flockOps <- addrVarOps flockArg
            suspendingForeignCall
              ([CLoadRef 1] ++ fdOps ++ cmdOps
                ++ flockOps ++ [ CCheckCast "ghcjvm/rts/Addr"
                               , CInvokeStatic "ghcjvm/rts/OfdWaitOps" "request"
                                   "(Lghcjvm/rts/Fiber;JJLghcjvm/rts/Addr;)I" ])
          _ -> refuseGen ("ofd-transfer arity: want 4, saw "
            ++ show (length args))
  _ -> Nothing
  where
    ofdLabel = "ghczuwrapperZC0ZCghczminternalZCGHCziInternalziIOziHandleziLockziLinuxOFDZCfcntl"
    physical = filter (not . isVoidRep) (map repSpelling reps)
    checkShape conv safety isFn
      | conv == "capi" && safety == "interruptible" && isFn = pure ()
      | otherwise = refuseGen ("ofd-transfer " ++ ofdLabel ++ " shape "
          ++ show (conv, safety, isFn)
          ++ ": want capi interruptible static function")
    checkRes
      | physical == ["int32"] = pure ()
      | otherwise = refuseGen ("ofd-transfer result reps " ++ show physical
          ++ ": want [\"int32\"]")
    checkState stArg
      | primStateToken env stArg = pure ()
      | otherwise = refuseGen
          "ofd-transfer state argument is not the erased State# token"
    wordOps what want arg = do
      _ <- checkWordLane what want arg
      lowerWArg ctx env arg
    checkWordLane what want arg = case arg of
      MVarArg v -> case lookup (locKey v) (leFormalReps env) of
        Just actual | actual /= want -> refuseGen
          ("ofd-transfer " ++ what ++ " lane " ++ actual
            ++ ": want " ++ want)
        _ -> pure ()
      MLitArg (NumberLit typ _)
        | typ == want -> pure ()
        | otherwise -> refuseGen
            ("ofd-transfer " ++ what ++ " literal lane " ++ typ
              ++ ": want " ++ want)
      _ -> refuseGen ("ofd-transfer " ++ what ++ " argument lane")
    addrVarOps arg@(MVarArg v) = do
      _ <- case lookup (locKey v) (leFormalReps env) of
        Just "addr" -> pure ()
        Just actual -> refuseGen
          ("ofd-transfer flock lane " ++ actual ++ ": want addr")
        Nothing -> pure ()
      lowerRArg ctx env arg
    addrVarOps _ = refuseGen "ofd-transfer flock argument must be a variable"

-- Note [Debug messages and overflow reports are terminal transfers]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Family (exact labels, terminal incl CIReturn):
-- @debugLn@ \/ @debugErrLn@ (@MForeignStatic@, @ccall unsafe static@
-- function, @[unlifted MutableByteArray#, State#] -> []@; pinned
-- @GHC.Internal.Debug.$wdebugLn@ \/ @$wdebugErrLn@: the @ipv1@
-- argument is the @newByteArray#@ @unlifted@ result, result reps
-- @[]@), @reportStackOverflow@ (@[unlifted ThreadId#, State#] ->
-- []@; pinned @GHC.Internal.TopHandler@ \/ @Conc.Sync@) and
-- @reportHeapOverflow@ (@[State#] -> []@; pinned
-- @GHC.Internal.TopHandler@ \/ @Conc.Sync@). Java
-- @Admission.debugLn@\/@debugErrLn@\/@reportStackOverflow@
-- \/ @reportHeapOverflow@ and @Codegen.emitDebugLn@
-- \/ @emitDebugErrLn@\/@emitReportStackOverflow@
-- \/ @emitReportHeapOverflow@ admit exactly these shapes and
-- refuse every other conv\/safety\/function flag, arity, lane or
-- result rep; this helper mirrors those guards fail-closed.
--
-- Byte fidelity: the message carrier is gated to
-- @ghcjvm.rts.ByteArray@ (@CCheckCast@) and its @payload()@
-- @byte[]@ extracted (@CInvokeVirtual ... "()[B"@, the Java leg
-- verbatim), then handed raw to @RtsErrorAndMonadOps.debugLn@
-- (stdout) \/ @debugErrLn@ (stderr): both legs trim at the first
-- NUL and append one LF on the raw bytes -- no @String@
-- decode\/re-encode anywhere on this path, so invalid UTF-8 and
-- embedded NUL bytes survive exactly as native @fprintf@ @%s@
-- would emit them. (The pre-existing
-- @ErrorBelchOps.debugErrLn(byte[])@ leg decodes UTF-8 to
-- @String@ first and is deliberately not used here.) No @Addr@
-- overload is needed: the pinned lane is @unlifted@, not @addr@,
-- and @payload()@ already supplies the exact bytes.
--
-- Overflow legs: Java verbatim -- @CLoadRef 1@ (running fiber)
-- plus the @unlifted@ ThreadId# reference lane into
-- @StackOverflowReportOps.reportOverflow(Fiber,Object)void@ (the
-- leg gates the carrier to @ThreadId@ itself), and the fiber
-- alone into @HeapOverflowReportOps.reportOverflow(Fiber)void@.
-- Every leg is synchronous and report-only (the Haskell caller
-- owns any exit), ends @CPushInt 2, CIReturn@ (@Abi.RETURN@), and
-- leaves the empty physical @[]@ result the strict @MOp@ check
-- demands: a terminal transfer, never a value producer (the
-- integrator wiring at @MOp@ -- tail, multi and single-word --
-- owns that check, as for 'lowerForeignShutdown'). The state
-- argument must be the erased token ('primStateToken');
-- message\/thread arguments must be variables whose known formal
-- lane is exactly @unlifted@ (an unknown lane reaches the
-- carrier @checkcast@ \/ RTS carrier gate, as the Java reference-
-- lane check requires a reference lane there). Name outside the
-- family is 'Nothing'; every malformed in-family shape is
-- @Just (refuseGen ...)@.
lowerDebugMessage :: MCtx -> LEnv -> MstgOp -> [MstgArg] -> [MstgRep]
                  -> Maybe (GenM [COp])
lowerDebugMessage ctx env op args reps = case op of
  MForeignStatic conv safety label isFn
    | label `elem` debugLabels -> Just (lowerLeg conv safety label isFn)
  _ -> Nothing
  where
    debugLabels =
      [ "debugLn", "debugErrLn"
      , "reportStackOverflow", "reportHeapOverflow" ]
    physical = filter (not . isVoidRep) (map repSpelling reps)
    lowerLeg conv safety label isFn = do
      _ <- checkShape conv safety label isFn
      _ <- checkRes label
      case label of
        "reportHeapOverflow" -> heapLeg label
        "reportStackOverflow" -> stackLeg label
        _ -> debugLeg label
    checkShape conv safety label isFn
      | conv == "ccall" && safety == "unsafe" && isFn = pure ()
      | otherwise = refuseGen ("debug-message " ++ label ++ " shape "
          ++ show (conv, safety, isFn)
          ++ ": want ccall unsafe static function")
    checkRes label
      | null physical = pure ()
      | otherwise = refuseGen ("debug-message " ++ label ++ " result reps "
          ++ show physical ++ ": want []")
    heapLeg label = case args of
      [stArg] -> do
        _ <- checkState label stArg
        pure [ CLoadRef 1
             , CInvokeStatic "ghcjvm/rts/HeapOverflowReportOps"
                 "reportOverflow" "(Lghcjvm/rts/Fiber;)V"
             , CPushInt 2, CIReturn ]
      _ -> refuseArity label "want 1 ([State#])"
    stackLeg label = case args of
      [tidArg, stArg] -> do
        _ <- checkState label stArg
        tidOps <- unliftedVarOps label "ThreadId#" tidArg
        pure ([CLoadRef 1] ++ tidOps
          ++ [ CInvokeStatic "ghcjvm/rts/StackOverflowReportOps"
                 "reportOverflow" "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)V"
             , CPushInt 2, CIReturn ])
      _ -> refuseArity label "want 2 ([ThreadId#, State#])"
    debugLeg label = case args of
      [msgArg, stArg] -> do
        _ <- checkState label stArg
        msgOps <- unliftedVarOps label "MutableByteArray#" msgArg
        pure (msgOps ++ [ CCheckCast "ghcjvm/rts/ByteArray"
             , CInvokeVirtual "ghcjvm/rts/ByteArray" "payload" "()[B"
             , CInvokeStatic "ghcjvm/rts/RtsErrorAndMonadOps" label "([B)V"
             , CPushInt 2, CIReturn ])
      _ -> refuseArity label "want 2 ([MutableByteArray#, State#])"
    checkState label stArg
      | primStateToken env stArg = pure ()
      | otherwise = refuseGen ("debug-message " ++ label
          ++ " state argument is not the erased State# token")
    unliftedVarOps label what arg@(MVarArg v) = do
      _ <- case lookup (locKey v) (leFormalReps env) of
        Just "unlifted" -> pure ()
        Just actual -> refuseGen ("debug-message " ++ label ++ " " ++ what
          ++ " lane " ++ actual ++ ": want unlifted")
        Nothing -> pure ()
      lowerRArg ctx env arg
    unliftedVarOps label what _ = refuseGen ("debug-message " ++ label
      ++ " " ++ what ++ " argument must be a variable")
    refuseArity label want = refuseGen ("debug-message " ++ label
      ++ " arity: " ++ want ++ ", saw " ++ show (length args) ++ " args")

-- Note [getProgArgv fills the caller cells and returns FAULT]
-- ProgramArgv.fillArgvForFiber already returns the dispatch status
-- (RETURN or FAULT). Pass it through unchanged. A branch on that
-- status would need to spill it before reaching a stack-map label.
lowerGetProgArgv :: MCtx -> LEnv -> MstgOp -> [MstgArg] -> [MstgRep]
                 -> Maybe (GenM [COp])
lowerGetProgArgv ctx env op args reps = case op of
  MForeignStatic conv safety label isFn
    | label == "getProgArgv" -> Just (lowerLeg conv safety isFn)
  _ -> Nothing
  where
    physical = filter (not . isVoidRep) (map repSpelling reps)
    lowerLeg conv safety isFn = do
      _ <- checkShape conv safety isFn
      _ <- checkRes
      case args of
        [argcArg, argvArg, stArg] -> do
          _ <- checkState stArg
          argcOps <- addrVarOps "argcOut" argcArg
          argvOps <- addrVarOps "argvOut" argvArg
          pure ([CLoadRef 1] ++ argcOps ++ argvOps
            ++ [ CInvokeStatic "ghcjvm/rts/ProgramArgv" "fillArgvForFiber"
                   "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)I"
               , CIReturn ])
        _ -> refuseGen ("get-prog-argv getProgArgv arity: want 3 "
          ++ "([Addr#, Addr#, State#]), saw " ++ show (length args) ++ " args")
    checkShape conv safety isFn
      | conv == "ccall" && safety == "unsafe" && isFn = pure ()
      | otherwise = refuseGen ("get-prog-argv getProgArgv shape "
          ++ show (conv, safety, isFn)
          ++ ": want ccall unsafe static function")
    checkRes
      | null physical = pure ()
      | otherwise = refuseGen ("get-prog-argv getProgArgv result reps "
          ++ show physical ++ ": want []")
    checkState stArg
      | primStateToken env stArg = pure ()
      | otherwise = refuseGen
          "get-prog-argv getProgArgv state argument is not the erased State# token"
    addrVarOps what arg@(MVarArg v) = do
      _ <- case lookup (locKey v) (leFormalReps env) of
        Just "addr" -> pure ()
        Just actual -> refuseGen ("get-prog-argv getProgArgv " ++ what
          ++ " lane " ++ actual ++ ": want addr")
        Nothing -> pure ()
      lowerRArg ctx env arg
    addrVarOps what _ = refuseGen ("get-prog-argv getProgArgv " ++ what
      ++ " argument must be a variable")

lowerForeignStrerror :: MCtx -> LEnv -> MstgOp -> [MstgArg] -> [MstgRep]
                     -> Maybe (GenM [COp])
lowerForeignStrerror ctx env op args reps = case op of
  MForeignStatic "ccall" "safe" "base_strerror_r" True -> Just $ do
    _ <- checkRes ["int32"]
    case args of
      [errArg, bufArg, buflenArg, stArg] -> do
        _ <- checkState stArg
        errOps <- wordOps "errnum" "int32" errArg
        bufOps <- addrVarOps bufArg
        buflenOps <- buflenLit buflenArg
        pure (installFrame ++ [CLoadRef 1] ++ errOps ++ [CL2I] ++ bufOps
          ++ [CCheckCast "ghcjvm/rts/Addr"] ++ buflenOps
          ++ [ CInvokeStatic "ghcjvm/rts/StrerrorOps" "request"
                 "(Lghcjvm/rts/Fiber;ILghcjvm/rts/Addr;J)I"
             , CIReturn ])
      _ -> refuseGen ("foreign-strerror base_strerror_r arity: want 4, saw "
        ++ show (length args))
  _ -> Nothing
  where
    physical = filter (not . isVoidRep) (map repSpelling reps)
    checkRes want
      | physical == want = pure ()
      | otherwise = refuseGen ("foreign-strerror result reps "
          ++ show physical ++ ": want " ++ show want)
    checkState stArg
      | primStateToken env stArg = pure ()
      | otherwise = refuseGen
          "foreign-strerror state argument is not the erased State# token"
    wordOps what want arg = do
      _ <- checkWordLane what want arg
      lowerWArg ctx env arg
    checkWordLane what want arg = case arg of
      MVarArg v -> case lookup (locKey v) (leFormalReps env) of
        Just actual | actual /= want -> refuseGen
          ("foreign-strerror " ++ what ++ " lane " ++ actual
            ++ ": want " ++ want)
        _ -> pure ()
      MLitArg (NumberLit typ _)
        | typ == want -> pure ()
        | otherwise -> refuseGen
            ("foreign-strerror " ++ what ++ " literal lane " ++ typ
              ++ ": want " ++ want)
      _ -> refuseGen ("foreign-strerror " ++ what ++ " argument lane")
    addrVarOps arg@(MVarArg v) = do
      _ <- case lookup (locKey v) (leFormalReps env) of
        Just "addr" -> pure ()
        Just actual -> refuseGen
          ("foreign-strerror buffer lane " ++ actual ++ ": want addr")
        Nothing -> pure ()
      lowerRArg ctx env arg
    addrVarOps _ = refuseGen
      "foreign-strerror buffer argument must be a variable"
    buflenLit arg@(MLitArg (NumberLit "word64" "512")) =
      lowerWArg ctx env arg
    buflenLit _ = refuseGen
      "foreign-strerror buflen is not the word64 literal 512"
    installFrame =
      [ CLoadRef 1
      , CInvokeStatic "ghcjvm/rts/ContinueResume" "frame"
          "()Lghcjvm/rts/Info;"
      , CPutField "ghcjvm/rts/Fiber" "next" "Lghcjvm/rts/Info;" ]

-- Note [Realpath writes the caller buffer and returns it]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Family: exactly the pinned rows
-- @ccall unsafe static realpath(addr, addr, void#) -> addr@ and
-- @ccall safe static realpath(addr, addr, void#) -> addr@
-- (Java @Admission.dirRealpath@ \/ @Codegen.emitDirRealpath@;
-- pinned corpus @GHC.Internal.System.Environment.ExecutablePath@
-- @executablePath14@ for the unsafe row: the path is the
-- @byteArrayContents#@ of the frozen executable-name bytes, the
-- buffer is the caller-owned @allocaBytes 1024@ pinned byte array
-- contents, and the caller null-checks the result with @eqAddr#@
-- before @throwErrnoIfNull@; @directory-1.3.10.0@ @System.Directory.
-- Internal.Posix@ @$wlvl@\/@$wwithRealpath@ for the safe row: both
-- address operands are variables -- the pinned 207 corpus carries
-- no null-address literal operand for either row -- and the caller
-- likewise null-checks the result).
--
-- The @safe@ row is a suspending terminal transfer mirroring
-- 'lowerForeignWait''s clearing\/install-frame protocol exactly:
-- @Fiber.clearResultBank()@, install @ContinueResume.frame()@
-- into @Fiber.next@ BEFORE the call, then
-- @SafeIoOps.realpathSafe(Fiber,Addr,Addr)int@ (path then buffer,
-- each a checked @Addr@ variable). The @Abi@ status is spilled to
-- a fresh int slot: @CONTINUE@ (0) converts to @RETURN@ (2)
-- returning the destination @Addr@ the RTS completion staged in
-- @f.r[0]@; every other status (@BLOCK@ (3) parking through the
-- installed resume frame, @FAULT@ (9), any yield) is returned
-- unchanged. Unlike the word-lane waits there is no second
-- @clearResultBank@ on the @CONTINUE@ arm: that call scrubs the
-- reference bank and would erase the @r[0]@ @Addr@ (the same
-- no-clear tail as the reference-payload arm of
-- 'lowerMVarTransfer').
--
-- The @unsafe@ row mirrors the Java emitter instruction for
-- instruction: the path
-- @Addr@ is checked-cast and decoded by
-- @CStringOps.decodeCString(Addr)String@, resolved by the real
-- @DirectoryAndProcessOps.realpath(String)String@ leg (which
-- publishes @DeviceErrno@ -- @EINVAL@ for an empty or traversing
-- path, the mapped POSIX code for a filesystem failure -- and
-- answers @null@ on failure; success never touches the cell), and
-- written back by @DirectoryAndProcessOps.writeRealpathBuffer
-- (Addr,String)Addr@ into the caller buffer: UTF-8 bytes plus NUL
-- and the same buffer back, or @Addr.nullAddr()@ when the
-- resolution is @null@ or does not fit. A non-NATIVE buffer refuses
-- loudly inside that leg, never a silent fault. No allocation or
-- free happens here: the buffer stays caller-owned exactly as in C
-- (@realpath(path, buf)@ returns @buf@ or @NULL@), and the errno
-- published by the RTS leg is preserved for the caller's
-- @throwErrnoIfNull@ read of the device cell.
--
-- Terminal form: the single @addr@ result is staged into
-- @Fiber.r[0]@ (the reference bank lane the declared rep names,
-- as in 'lowerStackMeta') and the sequence ends in
-- @CPushInt 2, CIReturn@ -- for the @unsafe@ row this helper
-- stages it; for the @safe@ row the RTS completion stages it and
-- only the status tail runs here; the wiring caller owns the strict
-- result-rep check at its @MOp@ callsites. Both address operands
-- must be @addr@ variables and the state argument the erased
-- token; the physical result reps (void filtered) must be exactly
-- @[addr]@. Any other label is outside the family ('Nothing');
-- a @realpath@ label with any other conv\\/safety\\/function flag,
-- arity, lane, or reps refuses fail-closed.

-- | Lower the @realpath@ foreign call as a terminal transfer
-- (see Note [Realpath writes the caller buffer and returns it]).
-- The op is the full 'MstgOp' and the last argument the declared
-- result reps; physical reps are derived by filtering void here.
-- 'Nothing' means the label is outside the family; a malformed
-- in-family call is @Just (refuseGen ...@). The emitted sequence
-- ends in @CIReturn@ on every path and leaves the answer Addr in
-- @f.r[0]@; the wiring caller owns the strict result-rep check.
lowerRealpath :: MCtx -> LEnv -> MstgOp -> [MstgArg] -> [MstgRep]
              -> Maybe (GenM [COp])
lowerRealpath ctx env op args reps = case op of
  MForeignStatic conv safety "realpath" isFn -> Just $ do
    _ <- checkShape conv safety isFn
    _ <- checkRes
    case args of
      [pathArg, bufArg, stArg] | safety == "safe" -> do
        _ <- checkState stArg
        pathOps <- addrVarOps "path" pathArg
        bufOps <- addrVarOps "buffer" bufArg
        statusTail (clearBank ++ installFrame ++ [CLoadRef 1]
          ++ pathOps ++ [CCheckCast "ghcjvm/rts/Addr"]
          ++ bufOps ++ [CCheckCast "ghcjvm/rts/Addr"]
          ++ [ CInvokeStatic "ghcjvm/rts/SafeIoOps" "realpathSafe"
                 "(Lghcjvm/rts/Fiber;Lghcjvm/rts/Addr;Lghcjvm/rts/Addr;)I" ])
      [pathArg, bufArg, stArg] -> do
        _ <- checkState stArg
        pathOps <- addrVarOps "path" pathArg
        bufOps <- addrVarOps "buffer" bufArg
        pathSlot <- freshSlot SRef
        bufSlot <- freshSlot SRef
        resSlot <- freshSlot SRef
        outSlot <- freshSlot SRef
        pure (pathOps ++ [CCheckCast "ghcjvm/rts/Addr", CStoreRef pathSlot
              , CLoadRef pathSlot
              , CInvokeStatic "ghcjvm/rts/CStringOps" "decodeCString"
                  "(Lghcjvm/rts/Addr;)Ljava/lang/String;"
              , CInvokeStatic "ghcjvm/rts/DirectoryAndProcessOps" "realpath"
                  "(Ljava/lang/String;)Ljava/lang/String;"
              , CStoreRef resSlot]
            ++ bufOps ++ [CCheckCast "ghcjvm/rts/Addr", CStoreRef bufSlot
              , CLoadRef bufSlot, CLoadRef resSlot
              , CInvokeStatic "ghcjvm/rts/DirectoryAndProcessOps"
                  "writeRealpathBuffer"
                  "(Lghcjvm/rts/Addr;Ljava/lang/String;)Lghcjvm/rts/Addr;"
              , CStoreRef outSlot]
            ++ [ CLoadRef 1, CGetField "ghcjvm/rts/Fiber" "r"
                   "[Ljava/lang/Object;"
               , CPushInt 0, CLoadRef outSlot, CAStoreR
               , CPushInt 2, CIReturn ])
      _ -> refuseGen ("foreign-realpath realpath arity: want 3, saw "
        ++ show (length args))
  _ -> Nothing
  where
    physical = filter (not . isVoidRep) (map repSpelling reps)
    checkShape conv safety isFn
      | conv == "ccall" && safety `elem` ["unsafe", "safe"] && isFn = pure ()
      | otherwise = refuseGen ("foreign-realpath realpath shape "
          ++ conv ++ " " ++ safety ++ " function=" ++ show isFn
          ++ ": want ccall unsafe|safe static function")
    clearBank =
      [ CLoadRef 1
      , CInvokeVirtual "ghcjvm/rts/Fiber" "clearResultBank" "()V" ]
    installFrame =
      [ CLoadRef 1
      , CInvokeStatic "ghcjvm/rts/ContinueResume" "frame"
          "()Lghcjvm/rts/Info;"
      , CPutField "ghcjvm/rts/Fiber" "next" "Lghcjvm/rts/Info;" ]
    -- Terminal status dispatch (see Note [Realpath writes the
    -- caller buffer and returns it]): spill the @Abi@ status,
    -- return every non-CONTINUE status unchanged, convert
    -- CONTINUE to RETURN leaving the completion's @Addr@ in
    -- @f.r[0]@ -- deliberately no second 'clearBank' here, which
    -- would scrub the reference bank and erase that @Addr@.
    statusTail callOps = do
      slot <- freshSlot SInt
      lCont <- freshLabel "realpath"
      GenM (\st -> Right (callOps
        ++ [ CStoreInt slot, CLoadInt slot, CIfEq lCont
           , CLoadInt slot, CIReturn
           , CLabel lCont, CPushInt 2, CIReturn ], st))
    checkRes
      | physical == ["addr"] = pure ()
      | otherwise = refuseGen ("foreign-realpath result reps "
          ++ show physical ++ ": want [addr]")
    checkState stArg
      | primStateToken env stArg = pure ()
      | otherwise = refuseGen
          "foreign-realpath state argument is not the erased State# token"
    addrVarOps what arg@(MVarArg v) = do
      _ <- case lookup (locKey v) (leFormalReps env) of
        Just "addr" -> pure ()
        Just actual -> refuseGen
          ("foreign-realpath " ++ what ++ " lane " ++ actual
            ++ ": want addr")
        Nothing -> pure ()
      lowerRArg ctx env arg
    addrVarOps what _ = refuseGen
      ("foreign-realpath " ++ what ++ " argument must be a variable")

-- Caller-owned path buffers. Reject literal addresses on these rows,
-- including NULL (the libc allocating getcwd extension is a different
-- ownership contract). The RTS checks the live span before the downcall.
foreignUnixPaths :: [RtsCall]
foreignUnixPaths =
  [ RtsCall "ccall" "unsafe" "uname" [RtsAddrVar]
      status "PosixUnameOps" "uname"
  , RtsCall "ccall" "unsafe" "getcwd" [RtsAddrVar, RtsLong "word64"]
      (Just RtsAddr) "PosixCwdOps" "getcwd"
  , RtsCall "ccall" "unsafe" "mkdir" [RtsAddrVar, RtsLong "word16"]
      status "PosixPathOps" "mkdir"
  , RtsCall "ccall" "unsafe" "rmdir" [RtsAddrVar]
      status "PosixPathOps" "rmdir"
  , RtsCall "ccall" "unsafe" "rename" [RtsAddrVar, RtsAddrVar]
      status "PosixPathOps" "rename"
  , RtsCall "ccall" "unsafe" "symlink" [RtsAddrVar, RtsAddrVar]
      status "PosixPathOps" "symlink" ]
  where
    status = Just (RtsInt "int32")

-- Note [Static foreign calls to RTS methods]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Match the full source convention and signature before emitting a call.
-- Only the compiler's table supplies a class, method, or descriptor. A
-- guest label is never a JVM name or a request to resolve a native symbol.
-- Rows here implement direct, synchronous returns. Calls that suspend or
-- transfer control require their own continuation and cannot use this path.
data RtsCall = RtsCall String String String [RtsLane] (Maybe RtsLane) String String
data RtsLane = RtsLong String | RtsInt String | RtsAddr | RtsAddrVar | RtsRef String String
             | RtsFiber | RtsFloat | RtsDouble | RtsPath | RtsBytes

rtsLaneType :: RtsLane -> (String, String)
rtsLaneType lane = case lane of
  RtsLong rep -> (rep, "J")
  RtsInt rep -> (rep, "I")
  -- Both Addr# and ByteArray# occur under the same bytestring symbol.
  -- The target checks the carrier and the complete span before access.
  RtsBytes -> ("byte-buffer", "Ljava/lang/Object;")
  RtsAddrVar -> rtsLaneType RtsAddr
  RtsAddr -> ("addr", "Lghcjvm/rts/Addr;")
  RtsRef rep cls -> (rep, "L" ++ cls ++ ";")
  RtsFiber -> ("", "Lghcjvm/rts/Fiber;")
  RtsPath -> ("addr", "Ljava/lang/String;")
  RtsFloat -> ("float", "F")
  RtsDouble -> ("double", "D")

-- See Note [Static foreign calls to RTS methods].
lowerRtsCall :: MCtx -> LEnv -> MstgOp -> [MstgArg] -> [MstgRep]
             -> Maybe (GenM [COp])
lowerRtsCall ctx env (MForeignStatic conv safety label True) args reps =
  Just $ case reverse args of
    token : rest | primStateToken env token -> select (reverse rest)
    _ -> refuseGen ("foreign call " ++ label ++ " missing state token")
  where
    table = foreignUnixPaths ++ foreignUnixEnv ++ foreignUnixFiles ++ foreignUnixLink
         ++ foreignUnixChild ++ foreignUnixConfig ++ foreignUnixPriority ++ foreignUnixPty
         ++ foreignIpe ++ foreignCaps ++ foreignWaitPid ++ foreignLogFlush ++ foreignFcntlAddr
         ++ foreignFloating ++ foreignDebug ++ foreignFiles ++ foreignStat ++ foreignSystem
         ++ foreignPackageBytes ++ foreignByteMemory ++ foreignPlatformCalls
         ++ foreignClocks ++ foreignIdentity ++ foreignWaitStatus
         ++ foreignTimes ++ foreignSigset ++ foreignTermiosSpeed
         ++ foreignMemory ++ foreignText ++ foreignTerminal ++ foreignPaths
         ++ foreignConstants ++ foreignMisc ++ foreignStatExtras ++ foreignSeek ++ foreignPoll
    select actual =
      case [row | row@(RtsCall cc mode sym inputs result _ _) <- table
                , cc == conv, mode == safety, sym == label
                , maybe [] (pure . MstgRep . fst . rtsLaneType) result == reps
                , let expected = filter (not . null) (map (fst . rtsLaneType) inputs)
                , length expected == length actual
                , and (zipWith compatible actual expected)] of
        [RtsCall _ _ _ inputs result owner method] -> do
          ops <- operands inputs actual
          let desc = "(" ++ concatMap (snd . rtsLaneType) inputs ++ ")"
                   ++ maybe "V" (snd . rtsLaneType) result
          pure (ops ++ [CInvokeStatic ("ghcjvm/rts/" ++ owner) method desc]
                ++ maybe [] fromJvm result)
        [] -> refuseGen ("unsupported foreign call or signature " ++ show (conv,safety,label,reps))
        _ -> refuseGen ("ambiguous foreign call " ++ label)
    compatible arg "byte-buffer" =
      compatible arg "addr" || compatible arg "unlifted"
    compatible (MVarArg v) rep = case lookup (locKey v) (leFormalReps env) of
      Just actual -> actual == rep
      Nothing -> case lookupStaticSlot ctx v of
        Just slot | ssKind slot == SlotAddr -> rep == "addr"
        -- A 'SlotStatic' (Con-cast) or 'SlotCaf' (thunk-cell) slot is a
        -- lifted carrier. Reject address and unlifted lanes before
        -- the cast. An unknown imported reference still needs the
        -- ordinary lane check.
        Just _ -> rep `elem` ["lifted", "boxed"]
        Nothing -> True -- checked by the lane load and reference cast below
    compatible (MLitArg (NumberLit typ _)) rep = typ == rep
    compatible (MLitArg (FloatBits _)) rep = rep == "float"
    compatible (MLitArg (DoubleBits _)) rep = rep == "double"
    -- Only literals denoting an address on this lane match: the null
    -- address, a pinned function-label or pinned data label (the exact
    -- legs 'lowerRArg' admits), or single-rep reference rubbish naming
    -- this lane. Char\/string literals and wrong-lane rubbish refuse
    -- here instead of reaching the lane cast as a wrong carrier.
    compatible (MLitArg NullAddrLit) rep = rep == "addr"
    compatible (MLitArg lit@(LabelLit name what)) rep =
      rep == "addr" && case pinnedLabelAddrCall name what of
        Just _ -> True
        Nothing -> case pinnedDataLitIdent (mcUnit ctx) (mcMod ctx) lit of
          Just _ -> True
          Nothing -> False
    compatible (MLitArg (RubbishLit reps)) rep =
      Set.member rep refLaneReps && map repSpelling reps == [rep]
    compatible (MLitArg _) _ = False
    operands [] [] = pure []
    operands (RtsFiber : more) actual =
      (CLoadRef 1 :) <$> operands more actual
    operands (lane : more) (x : xs) = do
      pre <- toJvm lane x
      post <- operands more xs
      pure (pre ++ post)
    operands _ _ = refuseGen ("foreign call " ++ label ++ " arity mismatch")
    toJvm lane x = case lane of
      RtsLong "float" -> fpOperandBits ctx env "foreign" label True x
      RtsLong "double" -> fpOperandBits ctx env "foreign" label False x
      RtsLong _ -> lowerWArg ctx env x
      RtsInt _ -> (++ [CL2I]) <$> lowerWArg ctx env x
      RtsPath -> (++ [CCheckCast "ghcjvm/rts/Addr"
                      , CInvokeStatic "ghcjvm/rts/CStringOps" "decodeCString"
                          "(Lghcjvm/rts/Addr;)Ljava/lang/String;"]) <$> lowerRArg ctx env x
      RtsAddrVar -> case x of
        MVarArg _ -> toJvm RtsAddr x
        _ -> refuseGen ("foreign call " ++ label ++ " requires an address variable")
      RtsAddr -> (++ [CCheckCast "ghcjvm/rts/Addr"]) <$> lowerRArg ctx env x
      RtsBytes -> lowerRArg ctx env x
      RtsRef _ cls -> (++ [CCheckCast cls | cls /= "java/lang/Object"]) <$> lowerRArg ctx env x
      RtsFiber -> refuseGen "unexpected explicit Fiber argument"
      RtsFloat -> (++ [CL2I, CInvokeStatic "java/lang/Float" "intBitsToFloat" "(I)F"])
                  <$> fpOperandBits ctx env "foreign" label True x
      RtsDouble -> (++ [CInvokeStatic "java/lang/Double" "longBitsToDouble" "(J)D"])
                   <$> fpOperandBits ctx env "foreign" label False x
    fromJvm lane = case lane of
      RtsInt "word16" -> [CI2L, CPushLong 65535, CLAnd]
      RtsInt "word32" -> [CI2L, CPushLong 4294967295, CLAnd]
      RtsInt _ -> [CI2L]
      RtsFloat -> [ CInvokeStatic "java/lang/Float" "floatToRawIntBits" "(F)I"
                  , CI2L, CPushLong 4294967295, CLAnd ]
      RtsDouble -> [CInvokeStatic "java/lang/Double" "doubleToRawLongBits" "(D)J"]
      RtsLong _ -> []
      RtsPath -> []
      RtsAddrVar -> []
      RtsAddr -> []
      RtsBytes -> []
      RtsRef _ _ -> []
      RtsFiber -> []
lowerRtsCall _ _ _ _ _ = Nothing

-- process-1.6.29.0 passes its CInt handle in a long lane.
-- The exit-code leg writes the signed status through the out pointer
-- on success. See Note [Process exit status and poll result] in the RTS.
foreignUnixChild :: [RtsCall]
foreignUnixChild =
  [ RtsCall "ccall" "unsafe" "getProcessExitCode"
      [RtsLong "int32", RtsAddr] (Just (RtsInt "int32"))
      "DirectoryAndProcessOps" "getProcessExitCode"
  , RtsCall "ccall" "unsafe" "terminateProcess"
      [RtsLong "int32"] (Just (RtsInt "int32"))
      "DirectoryAndProcessOps" "terminateProcess"
  ]

-- Pinned unix-2.8.8.0 capi legs over 'PosixTimesOps' (slot statclock54):
-- @System.Posix.Time.time@ @(Addr)J@ (CTime=int64, pinned caller passes
-- @nullPtr@), @System.Posix.Process.Common.times@ @(Addr)J@ (CClock=word64,
-- @struct tms@ buffer) and the @__hsunix_clocks_per_second@ wrapper
-- @()J@ (CLOCKS_PER_SEC, word64), which pinned JSTG carries as a
-- function-shaped call behind the state token.
foreignTimes :: [RtsCall]
foreignTimes =
  [ RtsCall "capi" "unsafe"
      "ghczuwrapperZC0ZCunixzm2zi8zi8zi0ZCSystemziPosixziTimeZCtime"
      [RtsAddr] (Just (RtsLong "int64")) "PosixTimesOps" "time"
  , RtsCall "capi" "unsafe"
      "ghczuwrapperZC1ZCunixzm2zi8zi8zi0ZCSystemziPosixziProcessziCommonZCtimes"
      [RtsAddr] (Just (RtsLong "word64")) "PosixTimesOps" "times"
  , RtsCall "capi" "unsafe"
      "ghczuwrapperZC0ZCunixzm2zi8zi8zi0ZCSystemziPosixziProcessziCommonZCzuzuhsunixzuclockszuperzusecond"
      [] (Just (RtsLong "word64")) "PosixTimesOps" "clocksPerSecond"
  ]

-- Pinned unix-2.8.8.0 ccall unsafe legs over 'PosixPathConfigOps'
-- (slot conf57): @pathconf@ @(Addr,I)J@ (CString, CInt _PC_* name)
-- and @fpathconf@ @(I,I)J@ (Fd, CInt _PC_* name), both returning
-- CLong (int64); the RTS leg publishes the captured errno on -1
-- exactly as the pinned @throwErrno*IfMinus1@ callers consume it.
foreignUnixConfig :: [RtsCall]
foreignUnixConfig =
  [ RtsCall "ccall" "unsafe" "pathconf"
      [RtsAddr, RtsInt "int32"] (Just (RtsLong "int64"))
      "PosixPathConfigOps" "pathconf"
  , RtsCall "ccall" "unsafe" "fpathconf"
      [RtsInt "int32", RtsInt "int32"] (Just (RtsLong "int64"))
      "PosixPathConfigOps" "fpathconf"
  ]

-- Pinned time-1.15 capi legs over 'TimeClockOps' (slot timerhs53):
-- @CTimeval.gettimeofday@ @(Addr,Addr)I@, @CTimespec.clock_gettime@ \/
-- @clock_getres@ @(I,Addr)I@ (clock id is CClockId, word32) and the
-- @HS_CLOCK_REALTIME@ value, which pinned JSTG carries as a
-- function-shaped @()I@ word32 call behind the state token.
foreignClocks :: [RtsCall]
foreignClocks =
  [ RtsCall "capi" "unsafe"
      "ghczuwrapperZC0ZCtimezm1zi15ZCDataziTimeziClockziInternalziCTimevalZCgettimeofday"
      [RtsAddr, RtsAddr] (Just (RtsInt "int32")) "TimeClockOps" "gettimeofday"
  , RtsCall "capi" "unsafe"
      "ghczuwrapperZC2ZCtimezm1zi15ZCDataziTimeziClockziInternalziCTimespecZCclockzugettime"
      [RtsInt "word32", RtsAddr] (Just (RtsInt "int32"))
      "TimeClockOps" "clockGettime"
  , RtsCall "capi" "unsafe"
      "ghczuwrapperZC1ZCtimezm1zi15ZCDataziTimeziClockziInternalziCTimespecZCclockzugetres"
      [RtsInt "word32", RtsAddr] (Just (RtsInt "int32"))
      "TimeClockOps" "clockGetres"
  , RtsCall "capi" "unsafe"
      "ghczuwrapperZC0ZCtimezm1zi15ZCDataziTimeziClockziInternalziCTimespecZCHSzuCLOCKzuREALTIME"
      [] (Just (RtsInt "word32")) "TimeClockOps" "hsClockRealtime"
  ]

foreignPlatformCalls :: [RtsCall]
foreignPlatformCalls =
  [ RtsCall "ccall" "unsafe" "clk_tck" []
      (Just (RtsLong "int64")) "CpuTimeOps" "clockTicks"
  , RtsCall "capi" "unsafe"
      "ghczuwrapperZC0ZCbasezm4zi22zi0zi0ZCSystemziCPUTimeziPosixziRUsageZCgetrusage"
      [RtsInt "int32", RtsAddr] (Just (RtsInt "int32")) "CpuTimeOps" "getRUsage"
  , RtsCall "ccall" "unsafe" "hs_spt_key_count" []
      (Just (RtsInt "int32")) "StaticPtrOps" "hsSptKeyCount"
  , RtsCall "ccall" "unsafe" "hs_spt_keys" [RtsAddr, RtsInt "int32"]
      (Just (RtsInt "int32")) "StaticPtrOps" "hsSptKeys"
  , RtsCall "ccall" "unsafe" "hs_spt_lookup" [RtsAddr]
      (Just RtsAddr) "StaticPtrOps" "hsSptLookup"
  ]

foreignPackageBytes :: [RtsCall]
foreignPackageBytes =
  [ RtsCall "ccall" "unsafe" "fps_reverse"
      [RtsAddr, RtsAddr, RtsLong "word64"] Nothing
      "ByteStringPrimitives" "reverse"
  , RtsCall "ccall" "unsafe" "fps_intersperse"
      [RtsAddr, RtsAddr, RtsLong "word64", RtsLong "word8"] Nothing
      "ByteStringPrimitives" "intersperse"
  , RtsCall "ccall" "unsafe" "fps_maximum"
      [RtsAddr, RtsLong "word64"] (Just (RtsLong "word8"))
      "ByteStringPrimitives" "maximum"
  , RtsCall "ccall" "unsafe" "fps_minimum"
      [RtsAddr, RtsLong "word64"] (Just (RtsLong "word8"))
      "ByteStringPrimitives" "minimum"
  , RtsCall "ccall" "unsafe" "fps_count"
      [RtsBytes, RtsLong "word64", RtsLong "word8"] (Just (RtsLong "word64"))
      "ByteStringPrimitives" "count"
  , RtsCall "ccall" "unsafe" "fps_sort"
      [RtsAddr, RtsLong "word64"] Nothing
      "ByteStringPrimitives" "sort"
  , RtsCall "ccall" "unsafe" "sbs_elem_index"
      [RtsRef "unlifted" "ghcjvm/rts/ByteArray", RtsLong "word8", RtsLong "word64"]
      (Just (RtsLong "int64")) "ByteStringPrimitives" "elemIndex"
  , RtsCall "ccall" "unsafe" "_hs_text_measure_off"
      [ RtsRef "unlifted" "ghcjvm/rts/ByteArray"
      , RtsLong "word64", RtsLong "word64", RtsLong "word64" ]
      (Just (RtsLong "int64")) "TextPrimitives" "measureOff"
  , RtsCall "ccall" "unsafe" "_hs_text_memchr"
      [ RtsRef "unlifted" "ghcjvm/rts/ByteArray"
      , RtsLong "word64", RtsLong "word64", RtsLong "word8" ]
      (Just (RtsLong "int64")) "TextPrimitives" "memchr"
  , RtsCall "ccall" "unsafe" "_hs_text_is_ascii_offset"
      [ RtsRef "unlifted" "ghcjvm/rts/ByteArray"
      , RtsLong "word64", RtsLong "word64" ]
      (Just (RtsLong "word64")) "TextPrimitives" "isAsciiOffset"
  , RtsCall "ccall" "unsafe" "_hs_text_is_ascii"
      [RtsAddr, RtsAddr] (Just (RtsLong "word64"))
      "TextPrimitives" "isAscii"
  , RtsCall "ccall" "unsafe" "_hs_text_reverse"
      [ RtsRef "unlifted" "ghcjvm/rts/ByteArray"
      , RtsRef "unlifted" "ghcjvm/rts/ByteArray"
      , RtsLong "word64", RtsLong "word64" ]
      Nothing "TextPrimitives" "reverse"
  , RtsCall "ccall" "unsafe" "bytestring_is_valid_utf8"
      [RtsBytes, RtsLong "word64"] (Just (RtsInt "int32"))
      "Utf8Primitives" "isValidUtf8"
  , RtsCall "ccall" "safe" "bytestring_is_valid_utf8"
      [RtsBytes, RtsLong "word64"] (Just (RtsInt "int32"))
      "Utf8Primitives" "isValidUtf8"
  ]

foreignFloating :: [RtsCall]
foreignFloating =
  [ RtsCall "ccall" "unsafe" "isFloatDenormalized" [RtsLong "float"] (Just (RtsLong "int")) "FloatClassifyOps" "isFloatDenormalized"
  , RtsCall "ccall" "unsafe" "isFloatFinite" [RtsLong "float"] (Just (RtsLong "int")) "FloatClassifyOps" "isFloatFinite"
  , RtsCall "ccall" "unsafe" "isFloatInfinite" [RtsLong "float"] (Just (RtsLong "int")) "FloatClassifyOps" "isFloatInfinite"
  , RtsCall "ccall" "unsafe" "isFloatNaN" [RtsLong "float"] (Just (RtsLong "int")) "FloatClassifyOps" "isFloatNaN"
  , RtsCall "ccall" "unsafe" "isFloatNegativeZero" [RtsLong "float"] (Just (RtsLong "int")) "FloatClassifyOps" "isFloatNegativeZero"
  , RtsCall "ccall" "unsafe" "isDoubleDenormalized" [RtsLong "double"] (Just (RtsLong "int")) "DoubleClassifyOps" "isDoubleDenormalized"
  , RtsCall "ccall" "unsafe" "isDoubleFinite" [RtsLong "double"] (Just (RtsLong "int")) "DoubleClassifyOps" "isDoubleFinite"
  , RtsCall "ccall" "unsafe" "isDoubleInfinite" [RtsLong "double"] (Just (RtsLong "int")) "DoubleClassifyOps" "isDoubleInfinite"
  , RtsCall "ccall" "unsafe" "isDoubleNaN" [RtsLong "double"] (Just (RtsLong "int")) "DoubleClassifyOps" "isDoubleNaN"
  , RtsCall "ccall" "unsafe" "isDoubleNegativeZero" [RtsLong "double"] (Just (RtsLong "int")) "DoubleClassifyOps" "isDoubleNegativeZero"
  , RtsCall "ccall" "unsafe" "__int_encodeDouble" [RtsLong "int", RtsLong "int"] (Just RtsDouble) "PrimFloatEncodeOps" "intEncodeDouble"
  , RtsCall "ccall" "unsafe" "__word_encodeDouble" [RtsLong "word", RtsLong "int"] (Just RtsDouble) "PrimFloatEncodeOps" "wordEncodeDouble"
  , RtsCall "ccall" "unsafe" "rintDouble" [RtsDouble] (Just RtsDouble) "PrimFloatEncodeOps" "rintDouble"
  , RtsCall "ccall" "unsafe" "rintFloat" [RtsFloat] (Just RtsFloat) "PrimFloatEncodeOps" "rintFloat"
  ]

foreignMemory :: [RtsCall]
foreignMemory =
  [ RtsCall "ccall" "unsafe" "malloc" [RtsLong "word64"] (Just RtsAddr) "MallocOps" "malloc"
  , RtsCall "ccall" "unsafe" "free" [RtsAddr] Nothing "MallocOps" "free"
  , RtsCall "ccall" "unsafe" "calloc" [RtsLong "word64", RtsLong "word64"] (Just RtsAddr) "MallocOps" "calloc"
  , RtsCall "ccall" "unsafe" "calloc" [RtsLong "word64", RtsLong "int64"] (Just RtsAddr) "MallocOps" "calloc"
  , RtsCall "ccall" "unsafe" "calloc" [RtsLong "int64", RtsLong "word64"] (Just RtsAddr) "MallocOps" "calloc"
  , RtsCall "ccall" "unsafe" "calloc" [RtsLong "int64", RtsLong "int64"] (Just RtsAddr) "MallocOps" "calloc"
  , RtsCall "ccall" "unsafe" "realloc" [RtsAddr, RtsLong "word64"] (Just RtsAddr) "MallocOps" "realloc"
  , RtsCall "ccall" "unsafe" "realloc" [RtsAddr, RtsLong "int64"] (Just RtsAddr) "MallocOps" "realloc"
  , RtsCall "ccall" "unsafe" "freeHaskellFunctionPtr" [RtsAddr] Nothing "MallocOps" "freeHaskellFunPtr"
  , RtsCall "ccall" "unsafe" "memcpy" [RtsAddr, RtsAddr, RtsLong "word64"] (Just RtsAddr) "MemMoveOps" "move"
  , RtsCall "ccall" "unsafe" "memcpy" [RtsAddr, RtsAddr, RtsLong "int64"] (Just RtsAddr) "MemMoveOps" "move"
  , RtsCall "ccall" "unsafe" "memmove" [RtsAddr, RtsAddr, RtsLong "word64"] (Just RtsAddr) "MemMoveOps" "move"
  , RtsCall "ccall" "unsafe" "memchr" [RtsAddr, RtsLong "int32", RtsLong "word64"] (Just RtsAddr) "Addr" "memchr"
  , RtsCall "ccall" "unsafe" "_hs_bytestring_int_dec" [RtsLong "int32", RtsAddr] (Just RtsAddr) "Addr" "intDec"
  , RtsCall "ccall" "unsafe" "_hs_bytestring_long_long_int_dec" [RtsLong "int64", RtsAddr] (Just RtsAddr) "Addr" "longLongIntDec"
  , RtsCall "ccall" "unsafe" "_hs_bytestring_uint_dec" [RtsLong "word32", RtsAddr] (Just RtsAddr) "Addr" "uintDec"
  , RtsCall "ccall" "unsafe" "_hs_bytestring_uint_hex" [RtsLong "word32", RtsAddr] (Just RtsAddr) "Addr" "uintHex"
  , RtsCall "ccall" "unsafe" "_hs_bytestring_long_long_uint_dec" [RtsLong "word64", RtsAddr] (Just RtsAddr) "Addr" "longLongUintDec"
  , RtsCall "ccall" "unsafe" "_hs_bytestring_long_long_uint_hex" [RtsLong "word64", RtsAddr] (Just RtsAddr) "Addr" "longLongUintHex"
  , RtsCall "ccall" "unsafe" "_hs_bytestring_int_dec_padded9" [RtsLong "int32", RtsAddr] Nothing "Addr" "intDecPadded9"
  , RtsCall "ccall" "unsafe" "_hs_bytestring_long_long_int_dec_padded18" [RtsLong "int64", RtsAddr] Nothing "Addr" "longLongIntDecPadded18"
  , RtsCall "ccall" "unsafe" "strlen" [RtsAddr] (Just (RtsLong "int")) "CStringOps" "strlen"
  , RtsCall "ccall" "unsafe" "strlen" [RtsAddr] (Just (RtsLong "int64")) "CStringOps" "strlen"
  , RtsCall "ccall" "unsafe" "strlen" [RtsAddr] (Just (RtsLong "word64")) "CStringOps" "strlen"
  , RtsCall "ccall" "unsafe" "__hsbase_MD5Init" [RtsAddr] Nothing "FingerprintMd5" "init"
  , RtsCall "ccall" "unsafe" "__hsbase_MD5Update" [RtsAddr, RtsAddr, RtsInt "int32"] Nothing "FingerprintMd5" "update"
  , RtsCall "ccall" "unsafe" "__hsbase_MD5Final" [RtsAddr, RtsAddr] Nothing "FingerprintMd5" "finish"
  ]

-- Pinned unix-2.8.8.0 ccall unsafe readlink leg over
-- 'PosixReadlinkOps.readlink' (slot link57):
-- @foreign import ccall unsafe "readlink"@
-- @c_readlink :: CString -> CString -> CSize -> IO CInt@, called only
-- by @readSymbolicLink@ into an @allocaArray0 PATH_MAX@ buffer with
-- length @PATH_MAX@ behind @throwErrnoPathIfMinus1@ (pinned JSTG:
-- args addr/addr/word64 behind the state token, result rep int32).
-- The Java leg binds the real libc symbol through
-- @PosixLibcLookup.candidates@ with errno capture and bounded native
-- spans; the host libc owns the resolution and the buffer writes.
foreignUnixLink :: [RtsCall]
foreignUnixLink =
  [ RtsCall "ccall" "unsafe" "readlink"
      [RtsAddr, RtsAddr, RtsLong "word64"] (Just (RtsInt "int32"))
      "PosixReadlinkOps" "readlink"
  ]

foreignPaths :: [RtsCall]
foreignPaths =
  [ RtsCall "capi" "unsafe"
      "ghczuwrapperZC17ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZCfcntl"
      [RtsLong "int32", RtsLong "int32"] (Just (RtsInt "int32"))
      "PosixFdOps" "fcntlRead"
  , RtsCall "capi" "unsafe"
      "ghczuwrapperZC16ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZCfcntl"
      [RtsLong "int32", RtsLong "int32", RtsLong "int64"]
      (Just (RtsInt "int32")) "PosixFdOps" "fcntlWrite"
  ]

foreignSigset :: [RtsCall]
foreignSigset =
  [ RtsCall "capi" "unsafe"
      "ghczuwrapperZC2ZCunixzm2zi8zi8zi0ZCSystemziPosixziSignalsZCsigdelset"
      [RtsAddr, RtsLong "int32"] (Just (RtsInt "int32"))
      "PosixSigsetOps" "sigdelset"
  , RtsCall "capi" "unsafe"
      "ghczuwrapperZC1ZCunixzm2zi8zi8zi0ZCSystemziPosixziSignalsZCsigfillset"
      [RtsAddr] (Just (RtsInt "int32"))
      "PosixSigsetOps" "sigfillset"
  , RtsCall "capi" "unsafe"
      "ghczuwrapperZC0ZCunixzm2zi8zi8zi0ZCSystemziPosixziSignalsZCsigismember"
      [RtsAddr, RtsLong "int32"] (Just (RtsInt "int32"))
      "PosixSigsetOps" "sigismember"
  ]

foreignStat :: [RtsCall]
foreignStat =
  [ RtsCall "ccall" "unsafe" "__hscore_fstat"
      [RtsLong "int32", RtsAddr] (Just (RtsInt "int32"))
      "PosixTermOps" "fstat"
  , RtsCall "ccall" "unsafe" "__hscore_ftruncate"
      [RtsLong "int32", RtsLong "int64"] (Just (RtsInt "int32"))
      "PosixFdOps" "ftruncate"
  , RtsCall "ccall" "unsafe" "__hscore_st_dev"
      [RtsAddr] (Just (RtsLong "int32"))
      "PosixStatFieldsOps" "statDevice"
  , RtsCall "ccall" "unsafe" "__hscore_st_ino"
      [RtsAddr] (Just (RtsLong "word64"))
      "PosixStatFieldsOps" "statInode"
  , RtsCall "ccall" "unsafe" "__hscore_st_mode"
      [RtsAddr] (Just (RtsInt "word16"))
      "PosixTermOps" "statMode"
  , RtsCall "ccall" "unsafe" "__hscore_st_size"
      [RtsAddr] (Just (RtsLong "int64"))
      "PosixTermOps" "statSize"
  , RtsCall "ccall" "unsafe" "__hscore_sizeof_stat"
      [] (Just (RtsLong "int"))
      "PosixTermOps" "sizeofStat"
  , RtsCall "ccall" "unsafe" "__hscore_f_getfl"
      [] (Just (RtsInt "int32")) "PosixFdOps" "fcntlGetfl"
  , RtsCall "ccall" "unsafe" "__hscore_f_getfd"
      [] (Just (RtsInt "int32")) "PosixFdOps" "fcntlGetfd"
  , RtsCall "ccall" "unsafe" "__hscore_f_dupfd"
      [] (Just (RtsInt "int32")) "PosixFdOps" "fcntlDupfd"
  , RtsCall "ccall" "unsafe" "__hscore_f_setfl"
      [] (Just (RtsInt "int32")) "PosixFdOps" "fcntlSetfl"
  , RtsCall "ccall" "unsafe" "__hscore_o_nonblock"
      [] (Just (RtsInt "int32")) "PosixFdOps" "oNonblock"
  , RtsCall "ccall" "unsafe" "__hscore_o_rdonly"
      [] (Just (RtsInt "int32")) "PosixFdOps" "oRdonly"
  , RtsCall "ccall" "unsafe" "__hscore_o_wronly"
      [] (Just (RtsInt "int32")) "PosixFdOps" "oWronly"
  , RtsCall "ccall" "unsafe" "__hscore_o_rdwr"
      [] (Just (RtsInt "int32")) "PosixFdOps" "oRdwr"
  , RtsCall "ccall" "unsafe" "__hscore_o_append"
      [] (Just (RtsInt "int32")) "PosixFdOps" "oAppend"
  , RtsCall "ccall" "unsafe" "__hscore_o_creat"
      [] (Just (RtsInt "int32")) "PosixFdOps" "oCreat"
  , RtsCall "ccall" "unsafe" "__hscore_o_noctty"
      [] (Just (RtsInt "int32")) "PosixFdOps" "oNoctty"
  , RtsCall "ccall" "unsafe" "__hscore_o_cloexec"
      [] (Just (RtsInt "int32")) "PosixFdOps" "oCloexec"
  , RtsCall "ccall" "unsafe" "__hscore_o_nofollow"
      [] (Just (RtsInt "int32")) "PosixFdOps" "oNofollow"
  , RtsCall "ccall" "unsafe" "__hscore_o_directory"
      [] (Just (RtsInt "int32")) "PosixFdOps" "oDirectory"
  , RtsCall "capi" "unsafe"
      "ghczuwrapperZC5ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZCSzuISDIR"
      [RtsLong "word16"] (Just (RtsInt "int32"))
      "PosixStatFieldsOps" "sIsDir"
  , RtsCall "capi" "unsafe"
      "ghczuwrapperZC8ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZCSzuISREG"
      [RtsLong "word16"] (Just (RtsInt "int32"))
      "PosixStatFieldsOps" "sIsReg"
  , RtsCall "capi" "unsafe"
      "ghczuwrapperZC7ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZCSzuISCHR"
      [RtsLong "word16"] (Just (RtsInt "int32"))
      "PosixStatFieldsOps" "sIsChr"
  , RtsCall "capi" "unsafe"
      "ghczuwrapperZC6ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZCSzuISBLK"
      [RtsLong "word16"] (Just (RtsInt "int32"))
      "PosixStatFieldsOps" "sIsBlk"
  , RtsCall "capi" "unsafe"
      "ghczuwrapperZC4ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZCSzuISFIFO"
      [RtsLong "word16"] (Just (RtsInt "int32"))
      "PosixStatFieldsOps" "sIsFifo"
  , RtsCall "capi" "unsafe"
      "ghczuwrapperZC3ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZCSzuISSOCK"
      [RtsLong "word16"] (Just (RtsInt "int32"))
      "PosixStatFieldsOps" "sIsSock"
  ]

-- Pinned unix-2.8.8.0 capi unsafe termios speed legs over
-- 'TermiosSpeedOps' (slot speed54): @cfgetispeed@ \/ @cfgetospeed@
-- @(Addr)J@ (CSpeed is word64 on the pinned LP64 profile) and
-- @cfsetispeed@ \/ @cfsetospeed@ @(Addr,J)I@.
foreignTermiosSpeed :: [RtsCall]
foreignTermiosSpeed =
  [ RtsCall "capi" "unsafe"
      "ghczuwrapperZC9ZCunixzm2zi8zi8zi0ZCSystemziPosixziTerminalziCommonZCcfgetispeed"
      [RtsAddr] (Just (RtsLong "word64")) "TermiosSpeedOps" "cfgetispeed"
  , RtsCall "capi" "unsafe"
      "ghczuwrapperZC7ZCunixzm2zi8zi8zi0ZCSystemziPosixziTerminalziCommonZCcfgetospeed"
      [RtsAddr] (Just (RtsLong "word64")) "TermiosSpeedOps" "cfgetospeed"
  , RtsCall "capi" "unsafe"
      "ghczuwrapperZC8ZCunixzm2zi8zi8zi0ZCSystemziPosixziTerminalziCommonZCcfsetispeed"
      [RtsAddr, RtsLong "word64"] (Just (RtsInt "int32"))
      "TermiosSpeedOps" "cfsetispeed"
  , RtsCall "capi" "unsafe"
      "ghczuwrapperZC6ZCunixzm2zi8zi8zi0ZCSystemziPosixziTerminalziCommonZCcfsetospeed"
      [RtsAddr, RtsLong "word64"] (Just (RtsInt "int32"))
      "TermiosSpeedOps" "cfsetospeed"
  ]

-- Pinned unix-2.8.8.0 priority legs over 'PosixPriorityOps' (slot prio57):
-- @c_getpriority@ @(I,I)I@, @c_setpriority@ @(I,I,I)I@ and @c_nice@ @(I)I@,
-- all @ccall unsafe static@ returning @CInt@. The kernel judges every
-- int32 @which@/@who@/@prio@/@incr@; -1 rides back with the captured
-- errno published exactly as the pinned @throwErrnoIfMinus1@ wrappers
-- expect (a legitimate priority of -1 preserves the cell; see
-- Note [Posix Priority Ops Narrow Family] in the RTS leg).
foreignUnixPriority :: [RtsCall]
foreignUnixPriority =
  [ RtsCall "ccall" "unsafe" "getpriority" [RtsInt "int32", RtsInt "int32"]
      (Just (RtsInt "int32")) "PosixPriorityOps" "getpriority"
  , RtsCall "ccall" "unsafe" "setpriority"
      [RtsInt "int32", RtsInt "int32", RtsInt "int32"]
      (Just (RtsInt "int32")) "PosixPriorityOps" "setpriority"
  , RtsCall "ccall" "unsafe" "nice" [RtsInt "int32"]
      (Just (RtsInt "int32")) "PosixPriorityOps" "nice"
  ]

foreignIdentity :: [RtsCall]
foreignIdentity =
  [ RtsCall "ccall" "unsafe" "getuid" []
      (Just (RtsLong "word32")) "PosixIdentityOps" "getuid"
  , RtsCall "ccall" "unsafe" "geteuid" []
      (Just (RtsLong "word32")) "PosixIdentityOps" "geteuid"
  , RtsCall "ccall" "unsafe" "getgid" []
      (Just (RtsLong "word32")) "PosixIdentityOps" "getgid"
  , RtsCall "ccall" "unsafe" "getegid" []
      (Just (RtsLong "word32")) "PosixIdentityOps" "getegid"
  , RtsCall "ccall" "unsafe" "getpgrp" []
      (Just (RtsInt "int32")) "PosixIdentityOps" "getpgrp"
  , RtsCall "ccall" "unsafe" "getpgid" [RtsInt "int32"]
      (Just (RtsInt "int32")) "PosixIdentityOps" "getpgid"
  , RtsCall "ccall" "unsafe" "getppid" []
      (Just (RtsInt "int32")) "PosixIdentityOps" "getppid"
  , RtsCall "ccall" "unsafe" "sysconf" [RtsInt "int32"]
      (Just (RtsLong "int64")) "PosixIdentityOps" "sysconf"
  ]

-- Pinned unix-2.8.8.0 Env family (slot env57): Darwin
-- @_NSGetEnviron :: IO (Ptr (Ptr CString))@ is @char**@* (@char***@):
-- the guest peeks one level to the @char**@ table that
-- 'EnvOps.environ' builds, so the row lands on the indirection slot
-- 'EnvOps.nsGetEnviron', never on the table itself.
-- @setenv :: CString -> CString -> CInt -> IO CInt@ rides the long
-- overwrite lane of 'EnvOps.setenv' (narrowed to int32 there); the
-- three mangled @capi@ @unsetenv@ wrappers (@CString -> IO CInt@,
-- @(Env|Env.ByteString|Env.PosixString)@) ride 'EnvOps.unsetenv'.
-- The plain pre-POSIX void @unsetenv@ spelling stays refused.
foreignUnixEnv :: [RtsCall]
foreignUnixEnv =
  [ RtsCall "ccall" "unsafe" "_NSGetEnviron" []
      (Just RtsAddr) "EnvOps" "nsGetEnviron"
  , RtsCall "ccall" "unsafe" "setenv" [RtsAddr, RtsAddr, RtsLong "int32"]
      (Just (RtsInt "int32")) "EnvOps" "setenv"
  , RtsCall "capi" "unsafe"
      "ghczuwrapperZC0ZCunixzm2zi8zi8zi0ZCSystemziPosixziEnvZCunsetenv"
      [RtsAddr] (Just (RtsInt "int32")) "EnvOps" "unsetenv"
  , RtsCall "capi" "unsafe"
      "ghczuwrapperZC0ZCunixzm2zi8zi8zi0ZCSystemziPosixziEnvziByteStringZCunsetenv"
      [RtsAddr] (Just (RtsInt "int32")) "EnvOps" "unsetenv"
  , RtsCall "capi" "unsafe"
      "ghczuwrapperZC0ZCunixzm2zi8zi8zi0ZCSystemziPosixziEnvziPosixStringZCunsetenv"
      [RtsAddr] (Just (RtsInt "int32")) "EnvOps" "unsetenv"
  ]

foreignSystem :: [RtsCall]
foreignSystem =
  [ RtsCall "ccall" "unsafe" "__hscore_get_errno" []
      (Just (RtsInt "int32")) "DeviceErrno" "get"
  , RtsCall "ccall" "unsafe" "__hscore_set_errno" [RtsLong "int32"]
      Nothing "PosixFdOps" "setErrno"
  , RtsCall "ccall" "unsafe" "getMonotonicNSec" []
      (Just (RtsLong "word64")) "MonotonicClock" "nowNanos"
  , RtsCall "ccall" "unsafe" "rtsSupportsBoundThreads" []
      (Just (RtsLong "int")) "ThreadLabelOps" "rtsSupportsBoundThreads"
  , RtsCall "ccall" "unsafe" "rts_isThreaded" []
      (Just (RtsLong "int")) "ThreadLabelOps" "rtsIsThreaded"
  , RtsCall "ccall" "unsafe" "getpid" []
      (Just (RtsInt "int32")) "PosixPidOps" "getpid"
  , RtsCall "ccall" "unsafe" "rts_getThreadId"
      [RtsRef "unlifted" "java/lang/Object"]
      (Just (RtsLong "word64")) "MallocOps" "rtsGetThreadIdFast"
  , RtsCall "ccall" "unsafe" "eq_thread"
      [ RtsRef "unlifted" "java/lang/Object"
      , RtsRef "unlifted" "java/lang/Object" ]
      (Just (RtsLong "word8")) "MallocOps" "eqThreadFast"
  , RtsCall "ccall" "unsafe" "cmp_thread"
      [ RtsRef "unlifted" "java/lang/Object"
      , RtsRef "unlifted" "java/lang/Object" ]
      (Just (RtsLong "int32")) "MallocOps" "cmpThreadFast"
  ]

-- Direct stat/env extras (ffi16 ccall unsafe static, pinned 207):
-- __hscore_stat/__hscore_lstat via PosixFdOps.stat/lstat,
-- __hscore_st_mtime via PosixTermOps.statMtime, __hscore_environ and
-- putenv via EnvOps, _NSGetExecutablePath via
-- PosixFdOps.executablePath. base_strerror_r is deliberately absent:
-- it is a safe call whose RTS leg parks on StrerrorOps.request, so
-- the synchronous direct table cannot represent it (see
-- Note [Static foreign calls to RTS methods]); it stays refused.
foreignStatExtras :: [RtsCall]
foreignStatExtras =
  [ RtsCall "ccall" "unsafe" "__hscore_stat" [RtsAddr, RtsAddr]
      (Just (RtsInt "int32")) "PosixFdOps" "stat"
  , RtsCall "ccall" "unsafe" "__hscore_lstat" [RtsAddr, RtsAddr]
      (Just (RtsInt "int32")) "PosixFdOps" "lstat"
  , RtsCall "ccall" "unsafe" "__hscore_st_mtime" [RtsAddr]
      (Just (RtsLong "int64")) "PosixTermOps" "statMtime"
  , RtsCall "ccall" "unsafe" "__hscore_environ" []
      (Just RtsAddr) "EnvOps" "environ"
  , RtsCall "ccall" "unsafe" "putenv" [RtsAddr]
      (Just (RtsInt "int32")) "EnvOps" "putenv"
  , RtsCall "ccall" "unsafe" "_NSGetExecutablePath" [RtsAddr, RtsAddr]
      (Just (RtsInt "int32")) "PosixFdOps" "executablePath"
  ]

foreignText :: [RtsCall]
foreignText =
  [ RtsCall "ccall" "unsafe" "localeEncoding" [] (Just RtsAddr)
      "LocaleIconvOwner" "localeEncodingAddr"
  , RtsCall "ccall" "unsafe" "hs_iconv_open" [RtsAddr, RtsAddr]
      (Just (RtsLong "int64")) "IconvOps" "open"
  , RtsCall "ccall" "unsafe" "hs_iconv_close" [RtsLong "int64"]
      (Just (RtsInt "int32")) "IconvOps" "close"
  , RtsCall "ccall" "unsafe" "hs_iconv"
      [RtsLong "int64", RtsAddr, RtsAddr, RtsAddr, RtsAddr]
      (Just (RtsLong "word64")) "IconvOps" "convert"
  , RtsCall "ccall" "unsafe" "getenv" [RtsAddr] (Just RtsAddr)
      "EnvOps" "getenv"
  , RtsCall "ccall" "unsafe" "__hsbase_unsetenv" [RtsAddr]
      (Just (RtsInt "int32")) "EnvOps" "unsetenv"
  , RtsCall "ccall" "unsafe" "libdwPoolTake" [] (Just RtsAddr)
      "LibdwDisabled" "poolTake"
  , RtsCall "ccall" "unsafe" "libdwPoolClear" [] Nothing
      "LibdwDisabled" "poolClear"
  , RtsCall "ccall" "unsafe" "libdwGetBacktrace"
      [RtsRef "addr" "java/lang/Object"] (Just RtsAddr)
      "LibdwDisabled" "getBacktrace"
  , RtsCall "ccall" "unsafe" "libdwLookupLocation"
      [ RtsRef "addr" "java/lang/Object"
      , RtsRef "addr" "java/lang/Object"
      , RtsRef "addr" "java/lang/Object" ]
      (Just (RtsInt "int32")) "LibdwDisabled" "lookupLocation"
  ]

-- | Free a stable pointer using the carrier-checked RTS entry.
-- Debug and overflow calls need additional checks before dispatch.
-- See Note [Debug messages and overflow reports are terminal transfers].
foreignMisc :: [RtsCall]
foreignMisc =
  [ RtsCall "ccall" "unsafe" "hs_free_stable_ptr"
      [RtsRef "addr" "java/lang/Object"]
      Nothing "StablePtrOps" "free"
  ]

-- Note [Perform GC foreign calls are yield-boundary transfers]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Family: exactly the three pinned @GHC.Internal.System.Mem@ rows
-- @ccall safe static performGC|performMajorGC|performBlockingMajorGC
-- (void#) -> []@ (Java @Admission.performGcForeign@ \/
-- @Codegen.emitPerformGcForeign@; RTS @Weak.performGc(Fiber)int@).
--
-- A generic 'RtsCall' row cannot express this leg: the RTS entry
-- returns an @Abi@ status (@YIELD@), not a guest value, so the
-- sequence must end in @CIReturn@ of that status after installing
-- @ContinueResume.frame()@ into @Fiber.next@ BEFORE the call
-- (RC-2). The scheduler then services the owed semantic pass at
-- the YIELD boundary (@Scheduler.serviceYieldBoundaryPass@:
-- finalizers claimed by the pass are spawned ahead of this fiber
-- and drained before it resumes, single-capability; on a
-- multi-capability scheduler the owed pass is preserved, never
-- run mid-mutation). All three labels take this same leg in the
-- Java reference emitter; the blocking distinction is the
-- scheduler's service-before-resume, not a distinct Java leg.
-- The advisory @RtsErrorAndMonadOps.performGC@ legs are
-- deliberately not used: they issue a host @System.gc()@ hint
-- only and never run the semantic weak pass (INV-HEAP-002\/003).
--
-- Roots: in a scrutinee the non-tail prelude has already spilled
-- live locals onto the Haskell stack (INV-STACK-003); the bank
-- scrub below drops stale result-bank roots before the safe
-- point, and @Weak.performGc@ clears the reference register
-- bank itself. The state token carries no value and is never
-- loaded. Outside this family ('Nothing' here): every other
-- label (including the @performGC_@ boxed alias), @capi@,
-- unsafe\\\\/interruptible spellings and non-function targets
-- refuse in the guards below (in-family labels refuse via
-- 'refuseGen', never fall through to a synchronous row).

-- | Lower one @System.Mem@ GC foreign call as a terminal
-- transfer. The op is the full 'MstgOp' and the last argument
-- the declared result reps; physical reps are derived by
-- filtering void. 'Nothing' means the label is outside the
-- family; a malformed in-family call is @Just (refuseGen ...)@.
-- The emitted sequence ends in @CIReturn@ of @Weak.performGc@'s
-- status, leaving the empty stack for the @[]@ result; the
-- wiring caller owns the strict result-rep check.
lowerForeignGcCalls :: MCtx -> LEnv -> MstgOp -> [MstgArg] -> [MstgRep]
                    -> Maybe (GenM [COp])
lowerForeignGcCalls _ctx env op args reps
  | label `elem` gcLabels = Just $ do
      checkShape
      case args of
        [stArg] | primStateToken env stArg -> pure gcTransfer
        [stArg] -> refuseGen
          ("foreign-gc " ++ label
            ++ " state argument is not the erased State# token: "
            ++ show stArg)
        _ -> refuseGen ("foreign-gc " ++ label
          ++ " arity: want 1 ([void#]), saw " ++ show (length args))
  | otherwise = Nothing
  where
    gcLabels = ["performGC", "performMajorGC", "performBlockingMajorGC"]
    label = case op of
      MForeignStatic _ _ l _ -> l
      _ -> ""
    physical = filter (not . isVoidRep) (map repSpelling reps)
    checkShape = case op of
      MForeignStatic "ccall" "safe" _ True | physical == [] -> pure ()
      MForeignStatic conv safety _ isFn -> refuseGen
        ("foreign-gc " ++ label ++ " shape "
          ++ show (conv, safety, isFn, physical)
          ++ ": want (ccall, safe, function, [])")
      _ -> refuseGen ("foreign-gc " ++ label ++ " is not a foreign call")
    gcTransfer =
      [ CLoadRef 1
      , CInvokeVirtual "ghcjvm/rts/Fiber" "clearResultBank" "()V"
      , CLoadRef 1
      , CInvokeStatic "ghcjvm/rts/ContinueResume" "frame"
          "()Lghcjvm/rts/Info;"
      , CPutField "ghcjvm/rts/Fiber" "next" "Lghcjvm/rts/Info;"
      , CLoadRef 1
      , CInvokeStatic "ghcjvm/rts/Weak" "performGc"
          "(Lghcjvm/rts/Fiber;)I"
      , CIReturn
      ]

foreignSeek :: [RtsCall]
foreignSeek =
  [ RtsCall "capi" "unsafe"
      "ghczuwrapperZC19ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZClseek"
      [RtsLong "int32", RtsLong "int64", RtsLong "int32"]
      (Just (RtsLong "int64")) "PosixFdOps" "lseek"
  , RtsCall "ccall" "unsafe" "access"
      [RtsAddr, RtsLong "int32"]
      (Just (RtsInt "int32")) "PosixFdOps" "access"
  , RtsCall "ccall" "unsafe" "chmod"
      [RtsAddr, RtsLong "word16"]
      (Just (RtsInt "int32")) "PosixFdOps" "chmod"
  , RtsCall "ccall" "unsafe" "creat"
      [RtsAddr, RtsLong "word16"]
      (Just (RtsInt "int32")) "PosixFdOps" "creat"
  , RtsCall "ccall" "unsafe" "umask"
      [RtsLong "word16"]
      (Just (RtsInt "word16")) "PosixFdOps" "umask"
  , RtsCall "capi" "unsafe"
      "ghczuwrapperZC14ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZCmkfifo"
      [RtsAddr, RtsLong "word16"]
      (Just (RtsInt "int32")) "PosixFdOps" "mkfifo"
  , RtsCall "capi" "unsafe"
      "ghczuwrapperZC18ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZCutime"
      [RtsAddr, RtsAddr]
      (Just (RtsInt "int32")) "PosixFdOps" "utime"
  , RtsCall "ccall" "unsafe" "link" [RtsPath, RtsPath]
      (Just (RtsInt "int32")) "DirectoryAndProcessOps" "linkPath"
  , RtsCall "ccall" "unsafe" "unlink" [RtsPath]
      (Just (RtsInt "int32")) "DirectoryAndProcessOps" "unlinkPath"
  ]

foreignPoll :: [RtsCall]
foreignPoll =
  [ RtsCall "ccall" "safe" "poll" [RtsRef "addr" "java/lang/Object", RtsLong "word32", RtsLong "int32"] (Just (RtsInt "int32")) "FdWaitOps" "nativePoll"
  , RtsCall "ccall" "safe" "poll" [RtsRef "addr" "java/lang/Object", RtsLong "int32", RtsLong "int32"] (Just (RtsInt "int32")) "FdWaitOps" "nativePoll"
  , RtsCall "ccall" "unsafe" "poll" [RtsRef "addr" "java/lang/Object", RtsLong "word32", RtsLong "int32"] (Just (RtsInt "int32")) "FdWaitOps" "nativePoll"
  , RtsCall "ccall" "unsafe" "poll" [RtsRef "addr" "java/lang/Object", RtsLong "int32", RtsLong "int32"] (Just (RtsInt "int32")) "FdWaitOps" "nativePoll"
  , RtsCall "ccall" "safe" "kqueue" [] (Just (RtsInt "int32")) "FdWaitOps" "nativeKqueue"
  , RtsCall "ccall" "unsafe" "kqueue" [] (Just (RtsInt "int32")) "FdWaitOps" "nativeKqueue"
  ]

-- | The seven @unix@ wait-status capi wrappers (slot waitstat53):
-- @WCOREDUMP@ \/ @WSTOPSIG@ \/ @WIFSTOPPED@ \/ @WTERMSIG@ \/
-- @WIFSIGNALED@ \/ @WEXITSTATUS@ \/ @WIFEXITED@, each pinned as
-- @capi unsafe static@ with operands @[int32 status, realWorld]#@
-- and result reps @[int32]@ in @System.Posix.Process.Internals@
-- (@decipherWaitStatus@). Operands exclude the trailing zero-width
-- state token; the C @int@ operand and result ride the int lane
-- (@WaitStatusOps@ @(I)I@ legs, which select the Darwin \/ Linux
-- macro semantics from @os.name@). No @ccall@ twin and no @safe@
-- shape occur in the pinned corpus, so neither is admitted here.
foreignWaitStatus :: [RtsCall]
foreignWaitStatus =
  [ RtsCall "capi" "unsafe"
      "ghczuwrapperZC0ZCunixzm2zi8zi8zi0ZCSystemziPosixziProcessziInternalsZCWCOREDUMP"
      [RtsInt "int32"] (Just (RtsInt "int32")) "WaitStatusOps" "wCoreDump"
  , RtsCall "capi" "unsafe"
      "ghczuwrapperZC1ZCunixzm2zi8zi8zi0ZCSystemziPosixziProcessziInternalsZCWSTOPSIG"
      [RtsInt "int32"] (Just (RtsInt "int32")) "WaitStatusOps" "wStopSig"
  , RtsCall "capi" "unsafe"
      "ghczuwrapperZC2ZCunixzm2zi8zi8zi0ZCSystemziPosixziProcessziInternalsZCWIFSTOPPED"
      [RtsInt "int32"] (Just (RtsInt "int32")) "WaitStatusOps" "wifStopped"
  , RtsCall "capi" "unsafe"
      "ghczuwrapperZC3ZCunixzm2zi8zi8zi0ZCSystemziPosixziProcessziInternalsZCWTERMSIG"
      [RtsInt "int32"] (Just (RtsInt "int32")) "WaitStatusOps" "wTermSig"
  , RtsCall "capi" "unsafe"
      "ghczuwrapperZC4ZCunixzm2zi8zi8zi0ZCSystemziPosixziProcessziInternalsZCWIFSIGNALED"
      [RtsInt "int32"] (Just (RtsInt "int32")) "WaitStatusOps" "wifSignaled"
  , RtsCall "capi" "unsafe"
      "ghczuwrapperZC5ZCunixzm2zi8zi8zi0ZCSystemziPosixziProcessziInternalsZCWEXITSTATUS"
      [RtsInt "int32"] (Just (RtsInt "int32")) "WaitStatusOps" "wExitStatus"
  , RtsCall "capi" "unsafe"
      "ghczuwrapperZC6ZCunixzm2zi8zi8zi0ZCSystemziPosixziProcessziInternalsZCWIFEXITED"
      [RtsInt "int32"] (Just (RtsInt "int32")) "WaitStatusOps" "wifExited"
  ]

-- | C @memcmp@\/@memset@ (@string.h@, bytestring @c_memcmp@\/@c_memset@):
-- size is a @CSize@ (@word64@) on the pinned 64-bit profile, with the
-- @int64@ size variant admitted on the same lanes as the @memcpy@ rows in
-- 'foreignMemory'; the @memset@ fill byte is a @CInt@. Unsigned sizes are
-- enforced in @MemMoveOps@, which refuses bad bounds before any read or
-- write.
foreignByteMemory :: [RtsCall]
foreignByteMemory =
  [ RtsCall "ccall" "unsafe" "memcmp"
      [RtsAddr, RtsAddr, RtsLong "word64"] (Just (RtsInt "int32"))
      "MemMoveOps" "compare"
  , RtsCall "ccall" "unsafe" "memcmp"
      [RtsAddr, RtsAddr, RtsLong "int64"] (Just (RtsInt "int32"))
      "MemMoveOps" "compare"
  , RtsCall "ccall" "unsafe" "memset"
      [RtsAddr, RtsInt "int32", RtsLong "word64"] (Just RtsAddr)
      "MemMoveOps" "fill"
  , RtsCall "ccall" "unsafe" "memset"
      [RtsAddr, RtsInt "int32", RtsLong "int64"] (Just RtsAddr)
      "MemMoveOps" "fill"
  ]

-- | The unix-2.8.8.0 pseudoterminal legs (slot pty57):
-- @System.Posix.Terminal.openPseudoTerminal@'s @ccall unsafe
-- "openpty" :: Ptr CInt -> Ptr CInt -> CString -> Ptr CTermios ->
-- Ptr a -> IO CInt@ (pinned caller passes @nullPtr nullPtr
-- nullPtr@ for name/termios/winsize) and the @System.Posix.Terminal
-- .Common@ @capi unsafe "termios.h tcgetattr" :: CInt -> Ptr
-- CTermios -> IO CInt@ / @tcsetattr :: CInt -> CInt -> Ptr
-- CTermios -> IO CInt@ wrappers (ZC5\/ZC4), each
-- @PosixTermOps@( @(JLghcjvm\/rts\/Addr;)I@, @(JJLghcjvm\/rts\/
-- Addr;)I@, @(Lghcjvm\/rts\/Addr;)x5I@). The three nullable
-- 'openpty' address lanes ride 'RtsAddr' unshortened: a null
-- address is 'Addr.nullAddr' (C NULL) at the RTS leg, the two fd
-- out-params are required spans there. No @ccall@ tcgetattr\/
-- tcsetattr twin and no @safe@ shape occur for these labels.
foreignUnixPty :: [RtsCall]
foreignUnixPty =
  [ RtsCall "ccall" "unsafe" "openpty"
      [RtsAddr, RtsAddr, RtsAddr, RtsAddr, RtsAddr]
      (Just (RtsInt "int32")) "PosixTermOps" "openpty"
  , RtsCall "capi" "unsafe"
      "ghczuwrapperZC5ZCunixzm2zi8zi8zi0ZCSystemziPosixziTerminalziCommonZCtcgetattr"
      [RtsLong "int32", RtsAddr]
      (Just (RtsInt "int32")) "PosixTermOps" "tcgetattr"
  , RtsCall "capi" "unsafe"
      "ghczuwrapperZC4ZCunixzm2zi8zi8zi0ZCSystemziPosixziTerminalziCommonZCtcsetattr"
      [RtsLong "int32", RtsLong "int32", RtsAddr]
      (Just (RtsInt "int32")) "PosixTermOps" "tcsetattr"
  ]

foreignTerminal :: [RtsCall]
foreignTerminal =
  [ RtsCall "ccall" "unsafe" "__hscore_icanon" [] (Just (RtsInt "int32")) "PosixTermOps" "icanon"
  , RtsCall "ccall" "unsafe" "__hscore_echo" [] (Just (RtsInt "int32")) "PosixTermOps" "echo"
  , RtsCall "ccall" "unsafe" "__hscore_vmin" [] (Just (RtsInt "int32")) "PosixTermOps" "vmin"
  , RtsCall "ccall" "unsafe" "__hscore_vtime" [] (Just (RtsInt "int32")) "PosixTermOps" "vtime"
  , RtsCall "ccall" "unsafe" "__hscore_tcsanow" [] (Just (RtsInt "int32")) "PosixTermOps" "tcsanow"
  , RtsCall "ccall" "unsafe" "__hscore_sigttou" [] (Just (RtsInt "int32")) "PosixTermOps" "sigttou"
  , RtsCall "ccall" "unsafe" "__hscore_sig_block" [] (Just (RtsInt "int32")) "PosixTermOps" "sigBlock"
  , RtsCall "ccall" "unsafe" "__hscore_sig_setmask" [] (Just (RtsInt "int32")) "PosixTermOps" "sigSetmask"
  , RtsCall "ccall" "unsafe" "__hscore_sizeof_termios" [] (Just (RtsLong "int")) "PosixTermOps" "sizeofTermios"
  , RtsCall "ccall" "unsafe" "__hscore_sizeof_sigset_t" [] (Just (RtsLong "int")) "PosixTermOps" "sizeofSigset"
  , RtsCall "ccall" "unsafe" "__hscore_lflag" [RtsAddr] (Just (RtsLong "word64")) "PosixTermOps" "lflag"
  , RtsCall "ccall" "unsafe" "__hscore_poke_lflag" [RtsAddr, RtsLong "word64"] Nothing "PosixTermOps" "pokeLflag"
  , RtsCall "ccall" "unsafe" "__hscore_ptr_c_cc" [RtsAddr] (Just RtsAddr) "PosixTermOps" "ccAddr"
  , RtsCall "capi" "unsafe" "ghczuwrapperZC10ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZCtcgetattr" [RtsLong "int32", RtsAddr] (Just (RtsInt "int32")) "PosixTermOps" "tcgetattr"
  , RtsCall "capi" "unsafe" "ghczuwrapperZC9ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZCtcsetattr" [RtsLong "int32", RtsLong "int32", RtsAddr] (Just (RtsInt "int32")) "PosixTermOps" "tcsetattr"
  , RtsCall "capi" "unsafe" "ghczuwrapperZC13ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZCsigemptyset" [RtsAddr] (Just (RtsInt "int32")) "PosixTermOps" "sigemptyset"
  , RtsCall "capi" "unsafe" "ghczuwrapperZC12ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZCsigaddset" [RtsAddr, RtsLong "int32"] (Just (RtsInt "int32")) "PosixTermOps" "sigaddset"
  , RtsCall "capi" "unsafe" "ghczuwrapperZC11ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZCsigprocmask" [RtsLong "int32", RtsAddr, RtsAddr] (Just (RtsInt "int32")) "PosixTermOps" "sigprocmask"
  , RtsCall "ccall" "unsafe" "__hscore_get_saved_termios" [RtsLong "int32"] (Just RtsAddr) "SavedTermiosStore" "getSavedTermios"
  , RtsCall "ccall" "unsafe" "__hscore_set_saved_termios" [RtsLong "int32", RtsAddr] Nothing "SavedTermiosStore" "setSavedTermios"
  , RtsCall "ccall" "unsafe" "getOrSetSystemEventThreadEventManagerStore" [RtsRef "addr" "java/lang/Object"] (Just (RtsRef "addr" "java/lang/Object")) "EventManagerStore" "getOrSetSystemEventThread"
  , RtsCall "ccall" "unsafe" "getOrSetSystemTimerThreadEventManagerStore" [RtsRef "addr" "java/lang/Object"] (Just (RtsRef "addr" "java/lang/Object")) "EventManagerStore" "getOrSetSystemTimerThread"
  , RtsCall "ccall" "unsafe" "getOrSetGHCConcSignalSignalHandlerStore" [RtsRef "addr" "java/lang/Object"] (Just (RtsRef "addr" "java/lang/Object")) "EventManagerStore" "getOrSetGHCConcSignalSignalHandlerStore"
  , RtsCall "ccall" "unsafe" "getOrSetSystemEventThreadIOManagerThreadStore" [RtsRef "addr" "java/lang/Object"] (Just (RtsRef "addr" "java/lang/Object")) "IOManagerThreadStore" "getOrSetSystemEventThreadIOManagerThreadStore"
  , RtsCall "ccall" "unsafe" "getOrSetSystemTimerThreadIOManagerThreadStore" [RtsRef "addr" "java/lang/Object"] (Just (RtsRef "addr" "java/lang/Object")) "IOManagerThreadStore" "getOrSetSystemTimerThreadIOManagerThreadStore"
  , RtsCall "ccall" "unsafe" "setTimerManagerControlFd" [RtsLong "int32"] Nothing "PosixFdOps" "setTimerManagerControlFd"
  , RtsCall "ccall" "unsafe" "setIOManagerWakeupFd" [RtsLong "int32"] Nothing "PosixFdOps" "setIOManagerWakeupFd"
  , RtsCall "ccall" "unsafe" "setIOManagerControlFd" [RtsInt "int32"] Nothing "EventManagerStore" "setIOManagerControlFd"
  , RtsCall "ccall" "unsafe" "stg_sig_install" [RtsLong "int32", RtsLong "int32", RtsRef "addr" "java/lang/Object"] (Just (RtsLong "int32")) "SignalInstallOps" "installNullMask"
  ]

statePrimop :: MCtx -> LEnv -> MstgOp -> [MstgArg] -> [MstgRep] -> Maybe (GenM [COp])
statePrimop _ _ (MPrimOp name) _ _ | weakTransfer name = Nothing
statePrimop ctx env (MPrimOp name) args reps =
  let physical = filter (not . isVoidRep) (map repSpelling reps)
      use family = family ctx env name args physical
  in use lowerPrefetch <|> use lowerCompactBasic
     <|> use lowerStateBytes <|> use lowerStateArrays <|> use lowerStateByteWrites
     <|> use lowerTraceOps <|> use lowerMoreCopies
     <|> use lowerBoxedTransfers <|> use lowerByteTransfers
     <|> use lowerStateTVars <|> use lowerStateMutVars <|> use lowerPointerEq
     <|> use lowerAddrMath <|> use lowerAddrLoads
     <|> use lowerMaskQuery <|> use lowerInt64Ops
     <|> use lowerAddrStores
     <|> use lowerUnsafeThaw <|> use lowerByteResize <|> use lowerTouchOps
     <|> use lowerNewMVar <|> use lowerTryCell <|> use lowerFpBinary
     <|> use lowerFpCompare <|> use lowerFpConvert <|> use lowerByteExtra
     <|> use lowerByteAsExtra <|> use lowerByteAddrExtra
     <|> use lowerByteCompare <|> use lowerBoxedMore
     <|> use lowerOtherThread
     <|> use lowerAddrAtomic <|> use lowerBitDeposit <|> use lowerFmaOps
     <|> use lowerExtraWords <|> use lowerAddressExtra <|> use lowerFpMath
     <|> use lowerByteAtomic <|> use lowerWeakOps <|> use lowerThreadQueries
statePrimop ctx env op args reps =
  lowerHeapBoxCall ctx env op args reps
    <|> lowerCounterPrimCall ctx env op args reps
    <|> lowerArrayMemcpy ctx env op args reps
    <|> lowerRtsCall ctx env op args reps

checkStateResult :: ResShape -> [MstgRep] -> GenM [COp] -> GenM [COp]
checkStateResult want reps action = do
  ops <- action
  actual <- liftEither (resultShape (filter (not . isVoidRep) (map repSpelling reps)))
  if actual == want then pure ops else refuseGen "state primop result shape mismatch"

wordPrimop :: MCtx -> LEnv -> MstgOp -> [MstgArg] -> [MstgRep] -> GenM [COp]
wordPrimop ctx env op args decl = case statePrimop ctx env op args decl of
  Just action -> checkStateResult ResW decl action
  Nothing -> lowerClosurePrimop ctx env op args

-- | Word primop on the stack. Total kernels only: division faults
-- loudly through the JVM (matching native traps), and comparisons use
-- unsigned helpers where the spelling demands it.
lowerClosurePrimop :: MCtx -> LEnv -> MstgOp -> [MstgArg] -> GenM [COp]
lowerClosurePrimop ctx env op args = case op of
  MPrimOp name | Just _ <- byteArrayWordLoadCall name ->
    lowerByteArrayWordLoad ctx env name args
  MPrimOp name -> case primopArity name of
    Nothing -> refuseGen ("unsupported primop " ++ name)
    Just want
      | length args /= want ->
          refuseGen ("primop arity " ++ name ++ ": want "
            ++ show want ++ ", saw " ++ show (length args))
      | otherwise -> do
          argOps <- mapM (lowerWArg ctx env) args
          primopOps name (concat (zipWith (operandPostfix name) [0 ..] argOps))
  _ -> refuseGen ("primop shape " ++ show op)

-- Note [Byte-array word loads in multi scrutinees]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The family is exactly the pure word-lane loads encountered in the
-- pinned @GHC.Internal.*@ JSTG corpus (@GHC.Internal.Bignum.BigNat@,
-- @GHC.Internal.Bignum.Primitives@, @GHC.Internal.Bignum.WordArray@,
-- @GHC.Internal.Bignum.Integer@, @GHC.Internal.Bignum.Natural@,
-- @GHC.Internal.Bignum.Backend.Native@, @GHC.Internal.Float@):
--
-- * @indexWord8Array#@ (@word8@ result, element index = byte index)
--   -> @ghcjvm.rts.ByteArrayOps.indexWord8(ByteArray,long)long@.
-- * @indexWordArray#@ (@word@ result, element index)
--   -> @ghcjvm.rts.ByteArrayOps.indexWord(ByteArray,long)long@,
--   which delegates to the 8-byte element lane in the RTS.
-- * @indexWord8ArrayAsWord#@ (@word@ result, byte offset)
--   -> @ghcjvm.rts.ByteArrayOps.asWord(ByteArray,long)long@,
--   an unaligned 8-byte read at the byte offset.
--
-- Each mirrors the Java compiler's @ByteArrayFamily.baIndex@ shape
-- exactly (carrier, @checkcast ghcjvm/rts/ByteArray@, index,
-- @invokestatic@ on the typed @ByteArray@ overload, @long@ result):
-- no index scaling, masking, or bounds logic is emitted here, so
-- offset arithmetic and every exception (carrier, @checkSize@,
-- element overflow, range) are precisely the RTS methods' own.
-- Both owners are on the Loader guest allowlist. Stateful
-- @read*Array#@ forms, wider element forms, @As*@ forms returning
-- non-word reps, and writes are deliberately absent: they refuse
-- fail-closed below or in 'lowerClosurePrimop', never approximated.

-- | RTS entry for a pure byte-array word load, by exact GHC primop
-- spelling ('Nothing' = not in the family; callers must not route
-- such names here).
byteArrayWordLoadCall :: String -> Maybe String
byteArrayWordLoadCall name = lookup name
  [ ("indexWord8Array#", "indexWord8")
  , ("indexWordArray#", "indexWord")
  , ("indexWord8ArrayAsWord#", "asWord")
  ]

-- Note [Atomic Addr primops in the production tier]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The family is exactly the not-yet-lowered single-result (after
-- void filtering) or state-only rows of the Java compiler's
-- @OffAddrAtomicFamily@, @AddrPointerAtomicFamily@ (CAS row) and
-- @NarrowAddrCasFamily@ \/ @SubwordAddrCasFamily@ registries, onto
-- the exact RTS entries those emitters invoke; no VarHandle op,
-- fence, lane check or witness decode is reimplemented here:
--
-- * The nine word rows -> the @Addr@ instance word atomics
--   (@atomicReadWord ()J@, @atomicWriteWord (J)V@, @casWord (JJ)J@,
--   @exchangeWord (J)J@ and @fetchAddWord@ \/ @fetchSubWord@ \/
--   @fetchAndWord@ \/ @fetchOrWord@ \/ @fetchXorWord@ @(J)J@), each
--   behind the emitter's single @checkcast ghcjvm\/rts\/Addr@. There
--   is no offset operand: the address token itself is the lane, and
--   the NATIVE-only, open-owner, in-span and 8-aligned guards (plus
--   the lifted-cell refusal on every RMW row) stay inside
--   @Addr.atomicLane@, so no alignment or range logic is emitted
--   here. Word lanes ride 'lowerWArg' raw: @Word#@ vs @Int#@ is a
--   Haskell sign view over the same 64 bits, and @fetchSubWord@
--   negates its operand inside the RTS entry.
-- * @atomicCasAddrAddr#@ -> static
--   @AddrPointerAtomicOps.casAddr(Addr,Addr,Addr)Addr@: each of the
--   three address operands behind its own @checkcast@ (the Java
--   emitter shape); lane guards, pointer-cell publication and
--   witness decode stay inside the entry. Result is the single
--   @[addr]@ reference.
-- * @atomicCasWord8Addr#@ \/ @atomicCasWord16Addr#@ \/
--   @atomicCasWord32Addr#@ \/ @atomicCasWord64Addr#@ -> static
--   @NarrowAddrCasOps.casWord8\\/16\\/32\\/64(Addr,J,J)J@ behind one
--   @checkcast@ on the address. The 8\/16 rows mirror the
--   last-registered @SubwordAddrCasFamily@ emitter: both word lanes
--   and the witness are masked to the row width (low bits only,
--   witness zero-extended, never sign-extended); the RTS entry
--   truncates identically, so the emitted mask only canonicalizes
--   the lanes. 32\/64 rows forward raw (the RTS casts to @int@ or
--   delegates to the 64-bit word lane, witness unsigned).
--
-- Deliberately absent here: @fetchNandWordAddr#@ is the resumable
-- NAND sibling owned by 'lowerNandTransfer' (terminal transfer, cf.
-- 'NandFamily' \/ @NandResume.addrFrame@: one strong CX per dispatch
-- over @AtomicNandOps.addr@ with YIELD-on-loss; there is no exact
-- eager target, and the spinning @fetchNandWord@ loop is never
-- mirrored). @atomicExchangeAddrAddr#@ returns 'Nothing' here,
-- refusing fail-closed at the call site, never approximated; it is
-- already owned by 'lowerMoreCopies' over
-- @AddrPointerAtomicOps.exchangeAddr@.
--
-- Pinned-corpus occurrences (@GHC.Internal.PrimopWrappers@ JSTG):
-- every row above with result reps exactly @[word]@ (word rows),
-- @[]@ (@atomicWriteWordAddr#@, state-only), @[addr]@
-- (@atomicCasAddrAddr#@) or @[word8]@\/@[word16]@\/@[word32]@\/
-- @[word64]@ (narrow rows), void-filtered. The address carrier
-- must be a variable (the ANF shape); pointer expected\/update
-- operands may also be the stable @nullAddr#@ literal; the trailing
-- @State#@ emits no lane and must be the erased token
-- ('primStateToken').

-- | Lower one atomic Addr primop. The name is the bare primop
-- spelling and the last argument is the exact physical result reps
-- (void filtered). 'Nothing' means the name is outside the family
-- above; a malformed in-family call is @Just (refuseGen ...)@. On
-- success the instructions leave a single reference for
-- @[addr]@ results, a @long@ for @[word]@\/narrow-word results, or
-- the empty stack for the state-only write.
lowerAddrAtomic :: MCtx -> LEnv -> String -> [MstgArg] -> [String]
                -> Maybe (GenM [COp])
lowerAddrAtomic ctx env name args resReps =
  case lookup name addrAtomicSpecs of
    Nothing -> Nothing
    Just (tag, meth, desc, wantArity, wantReps) -> Just $ do
      _ <- liftEither (if resReps == wantReps then Right ()
        else Left ("addr-atomic primop " ++ name ++ " result reps: want "
          ++ show wantReps ++ ", saw " ++ show resReps))
      _ <- liftEither (if length args == wantArity then Right ()
        else Left ("addr-atomic primop " ++ name ++ " arity: want "
          ++ show wantArity ++ ", saw " ++ show (length args)))
      case (tag, args) of
        ("read", [aArg, stArg]) -> do
          _ <- checkState stArg
          aOps <- addrCarrier aArg
          pure (aOps ++ [CInvokeVirtual "ghcjvm/rts/Addr" meth desc])
        ("write", [aArg, vArg, stArg]) -> do
          _ <- checkState stArg
          aOps <- addrCarrier aArg
          vOps <- lowerWArg ctx env vArg
          pure (aOps ++ vOps
            ++ [CInvokeVirtual "ghcjvm/rts/Addr" meth desc])
        ("rmw", [aArg, vArg, stArg]) -> do
          _ <- checkState stArg
          aOps <- addrCarrier aArg
          vOps <- lowerWArg ctx env vArg
          pure (aOps ++ vOps
            ++ [CInvokeVirtual "ghcjvm/rts/Addr" meth desc])
        ("casw", [aArg, eArg, uArg, stArg]) -> do
          _ <- checkState stArg
          aOps <- addrCarrier aArg
          eOps <- lowerWArg ctx env eArg
          uOps <- lowerWArg ctx env uArg
          pure (aOps ++ eOps ++ uOps
            ++ [CInvokeVirtual "ghcjvm/rts/Addr" meth desc])
        ("casptr", [aArg, eArg, uArg, stArg]) -> do
          _ <- checkState stArg
          aOps <- addrCarrier aArg
          eOps <- refOperand eArg
          uOps <- refOperand uArg
          pure (aOps ++ eOps ++ uOps
            ++ [CInvokeStatic "ghcjvm/rts/AddrPointerAtomicOps" meth desc])
        ("casn", [aArg, eArg, uArg, stArg]) -> do
          _ <- checkState stArg
          aOps <- addrCarrier aArg
          eOps <- lowerWArg ctx env eArg
          uOps <- lowerWArg ctx env uArg
          pure (aOps ++ eOps ++ maskOps ++ uOps ++ maskOps
            ++ [CInvokeStatic "ghcjvm/rts/NarrowAddrCasOps" meth desc]
            ++ maskOps)
        _ -> refuseGen ("addr-atomic primop " ++ name
          ++ " arity/state: want " ++ show wantArity
          ++ " args with the erased state token last, saw "
          ++ show (length args) ++ " args")
  where
    -- (shape tag, RTS entry, descriptor, physical arity incl.
    -- State#, exact void-filtered result reps).
    addrAtomicSpecs =
      [ ("atomicReadWordAddr#",
          ("read", "atomicReadWord", "()J", 2, ["word"]))
      , ("atomicWriteWordAddr#",
          ("write", "atomicWriteWord", "(J)V", 3, []))
      , ("atomicCasWordAddr#",
          ("casw", "casWord", "(JJ)J", 4, ["word"]))
      , ("atomicExchangeWordAddr#",
          ("rmw", "exchangeWord", "(J)J", 3, ["word"]))
      , ("fetchAddWordAddr#",
          ("rmw", "fetchAddWord", "(J)J", 3, ["word"]))
      , ("fetchSubWordAddr#",
          ("rmw", "fetchSubWord", "(J)J", 3, ["word"]))
      , ("fetchAndWordAddr#",
          ("rmw", "fetchAndWord", "(J)J", 3, ["word"]))
      , ("fetchOrWordAddr#",
          ("rmw", "fetchOrWord", "(J)J", 3, ["word"]))
      , ("fetchXorWordAddr#",
          ("rmw", "fetchXorWord", "(J)J", 3, ["word"]))
      , ("atomicCasAddrAddr#",
          ("casptr", "casAddr",
            "(Lghcjvm/rts/Addr;Lghcjvm/rts/Addr;Lghcjvm/rts/Addr;)Lghcjvm/rts/Addr;",
            4, ["addr"]))
      , ("atomicCasWord8Addr#",
          ("casn", "casWord8", "(Lghcjvm/rts/Addr;JJ)J", 4, ["word8"]))
      , ("atomicCasWord16Addr#",
          ("casn", "casWord16", "(Lghcjvm/rts/Addr;JJ)J", 4, ["word16"]))
      , ("atomicCasWord32Addr#",
          ("casn", "casWord32", "(Lghcjvm/rts/Addr;JJ)J", 4, ["word32"]))
      , ("atomicCasWord64Addr#",
          ("casn", "casWord64", "(Lghcjvm/rts/Addr;JJ)J", 4, ["word64"]))
      ]
    maskOps = case lookup name
                [("atomicCasWord8Addr#", 255), ("atomicCasWord16Addr#", 65535)] of
      Just mask -> [CPushLong mask, CLAnd]
      Nothing -> []
    checkState stArg
      | primStateToken env stArg = pure ()
      | otherwise = refuseGen ("addr-atomic primop " ++ name
          ++ " state argument is not the erased State# token")
    addrCarrier arg@(MVarArg _) = do
      ops <- lowerRArg ctx env arg
      pure (ops ++ [CCheckCast "ghcjvm/rts/Addr"])
    addrCarrier _ = refuseGen ("addr-atomic primop " ++ name
      ++ " carrier must be a variable")
    refOperand arg@(MVarArg _) = do
      ops <- lowerRArg ctx env arg
      pure (ops ++ [CCheckCast "ghcjvm/rts/Addr"])
    refOperand arg@(MLitArg NullAddrLit) = do
      ops <- lowerRArg ctx env arg
      pure (ops ++ [CCheckCast "ghcjvm/rts/Addr"])
    refOperand _ = refuseGen ("addr-atomic primop " ++ name
      ++ " operand must be a variable")

-- Note [Address-extra primops: pointer cells, range fill, coercions]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The family mirrors the Java compiler's @OffAddrPointerFamily@,
-- @BulkFamily@ (@setAddrRange#@ row) and the memory rows of
-- @StablePtrCellFamily@ onto the exact RTS entries those emitters
-- invoke; no addressing, scaling, alignment or bounds logic is
-- emitted here, and no address is fabricated from a numeric word:
--
-- * @readAddrOffAddr#@ \\/ @indexAddrOffAddr#@ -> @Addr.readAddrOff(J)Addr@
--   (invokevirtual after @checkcast ghcjvm\\/rts\\/Addr@, the F-A2
--   trusted-cell load: NATIVE source, span, lifted-cell and
--   registered-bits refusals all stay inside the RTS entry).
--   The @Word8OffAddrAsAddr#@ twins -> @OffAddrPointerOps.readAddrOffAt@:
--   aligned byte offsets delegate to the same load, unaligned ones
--   refuse inside the entry -- never a reinterpretation here.
-- * @writeAddrOffAddr#@ \\/ @writeWord8OffAddrAsAddr#@ ->
--   @OffAddrPointerOps.writeAddrOff\\/writeAddrOffAt(Addr,J,Addr)V@:
--   the value rides the reference lane with its own @checkcast@.
-- * @setAddrRange#@ -> @Addr.setRange(JJ)V@ (invokevirtual; the
--   NATIVE-only fill, its span\\/length refusals and the low-byte
--   truncation stay in the RTS entry).
-- * @addr2Int#@ -> @checkcast Addr@ then @getfield Addr.token J@ and
--   @int2Addr#@ -> @Addr.pure(J)Addr@, exactly the Java family's
--   bit-preserving coercions (the identity token, or the
--   relocation-independent offset for native\\/static addresses);
--   neither calls the UNRESOLVED @Addr.toInt@ \\/ @Addr.fromInt@.
-- * StablePtr memory cells (loads return the identical stored
--   carrier as one reference, @[\"addr\"]@; stores leave the empty
--   stack): over an @Addr@ base, @checkcast@ on the base only ->
--   @StablePtrCells.index\\/readStablePtrOffAddr@ and the
--   @Word8OffAddrAsStablePtr#@ byte-offset twins
--   @(Addr,J)Object@, writes @(Addr,J,Object)V@; over a byte-array
--   carrier (no @checkcast@, the RTS validates) ->
--   @StablePtrCells.index\\/readStablePtrArray@ and the
--   @Word8ArrayAsStablePtr#@ twins @(Object,J)Object@, writes
--   @(Object,J,Object)V@. Every span, profile, registration and
--   staleness refusal stays inside @StablePtrCells@. No other
--   StablePtr primop (make\\/deRef\\/eq\\/free and kin) is in this
--   family: those names return 'Nothing'.
--
-- Carriers must be variables on the reference lane (literals
-- refuse: each would mint a fresh identity), as must every
-- reference value except the stored @Addr#@ of a
-- @writeAddrOffAddr#@, which may also be @nullAddr#@ (see
-- 'addrStoreValueOps' below; the pinned unix null-terminator
-- shape), and the stored @StablePtr#@ of an array write,
-- which may also be an exact literal address carrier
-- (@nullAddr#@, a pinned function label, a planned @$lit@ slot, or
-- the pinned read-only data label -- see 'stableValueOps' below;
-- the @Data.Array.Base@ initialisation shape); index,
-- length, byte and coercion operands ride 'lowerWArg'; a trailing
-- @State#@ emits no lane and must be the erased token
-- ('primStateToken'). Result reps arrive void-filtered and are
-- checked strictly: @[\"addr\"]@ for the pointer\\/stable loads and
-- @int2Addr#@, @[\"int\"]@ for @addr2Int#@, @[]@ for the stores and
-- @setAddrRange#@.

-- | Lower one address-extra primop. The name is the bare primop
-- spelling and the last argument is the exact physical result reps
-- (void filtered). 'Nothing' means the name is outside the family
-- above; a malformed in-family call is @Just (refuseGen ...)@. On
-- success the instructions leave a single reference for
-- @[lifted]\\/[unlifted]\\/[addr]@ results, a @long@ for
-- @addr2Int#@, or the empty stack for a state-only store\\/fill.
lowerAddressExtra :: MCtx -> LEnv -> String -> [MstgArg] -> [String]
                  -> Maybe (GenM [COp])
lowerAddressExtra ctx env name args resReps
  | name `elem` addrReadNames = Just $ do
      _ <- checkReps ["addr"]
      case args of
        [carrier, idx, st] | name `elem` statefulAddrReads -> do
          _ <- checkState st
          addrLoad carrier idx
        [carrier, idx] | name `notElem` statefulAddrReads ->
          addrLoad carrier idx
        _ -> refuseArity (if name `elem` statefulAddrReads then 3 else 2)
  | name `elem` addrWriteNames = Just $ do
      _ <- checkReps []
      case args of
        [carrier, idx, val, st] -> do
          _ <- checkState st
          cOps <- addrCarrier carrier
          iOps <- lowerWArg ctx env idx
          vOps <- if name == "writeAddrOffAddr#"
            then addrStoreValueOps val
            else operandOps val
          pure (cOps ++ iOps ++ vOps ++ [CCheckCast "ghcjvm/rts/Addr",
            CInvokeStatic "ghcjvm/rts/OffAddrPointerOps"
              (if name == "writeAddrOffAddr#" then "writeAddrOff"
               else "writeAddrOffAt")
              "(Lghcjvm/rts/Addr;JLghcjvm/rts/Addr;)V"])
        _ -> refuseArity 4
  | name == "setAddrRange#" = Just $ do
      _ <- checkReps []
      case args of
        [carrier, lenArg, byteArg, st] -> do
          _ <- checkState st
          cOps <- addrCarrier carrier
          lenOps <- lowerWArg ctx env lenArg
          byteOps <- lowerWArg ctx env byteArg
          pure (cOps ++ lenOps ++ byteOps ++
            [CInvokeVirtual "ghcjvm/rts/Addr" "setRange" "(JJ)V"])
        _ -> refuseArity 4
  | name == "addr2Int#" = Just $ do
      _ <- checkReps ["int"]
      case args of
        [carrier] -> do
          cOps <- addrCarrier carrier
          pure (cOps ++ [CGetField "ghcjvm/rts/Addr" "token" "J"])
        _ -> refuseArity 1
  | name == "int2Addr#" = Just $ do
      _ <- checkReps ["addr"]
      case args of
        [wordArg] -> do
          wOps <- lowerWArg ctx env wordArg
          pure (wOps ++ [CInvokeStatic "ghcjvm/rts/Addr" "pure"
            "(J)Lghcjvm/rts/Addr;"])
        _ -> refuseArity 1
  | name `elem` stableOffReadNames = Just $ do
      _ <- checkReps ["addr"]
      case args of
        [carrier, idx, st] | name `elem` statefulStableOffReads -> do
          _ <- checkState st
          stableOffLoad carrier idx
        [carrier, idx] | name `notElem` statefulStableOffReads ->
          stableOffLoad carrier idx
        _ -> refuseArity (if name `elem` statefulStableOffReads then 3 else 2)
  | name `elem` stableArrayReadNames = Just $ do
      _ <- checkReps ["addr"]
      case args of
        [carrier, idx, st] | name `elem` statefulStableArrayReads -> do
          _ <- checkState st
          stableArrayLoad carrier idx
        [carrier, idx] | name `notElem` statefulStableArrayReads ->
          stableArrayLoad carrier idx
        _ -> refuseArity (if name `elem` statefulStableArrayReads then 3 else 2)
  | name `elem` stableOffWriteNames = Just $ do
      _ <- checkReps []
      case args of
        [carrier, idx, val, st] -> do
          _ <- checkState st
          cOps <- addrCarrier carrier
          iOps <- lowerWArg ctx env idx
          vOps <- operandOps val
          pure (cOps ++ iOps ++ vOps ++
            [CInvokeStatic "ghcjvm/rts/StablePtrCells" (entryName name)
              "(Lghcjvm/rts/Addr;JLjava/lang/Object;)V"])
        _ -> refuseArity 4
  | name `elem` stableArrayWriteNames = Just $ do
      _ <- checkReps []
      case args of
        [carrier, idx, val, st] -> do
          _ <- checkState st
          cOps <- operandOps carrier
          iOps <- lowerWArg ctx env idx
          vOps <- stableValueOps val
          pure (cOps ++ iOps ++ vOps ++
            [CInvokeStatic "ghcjvm/rts/StablePtrCells" (entryName name)
              "(Ljava/lang/Object;JLjava/lang/Object;)V"])
        _ -> refuseArity 4
  | otherwise = Nothing
  where
    addrReadNames = ["readWord8OffAddrAsAddr#", "indexWord8OffAddrAsAddr#"]
    statefulAddrReads = ["readWord8OffAddrAsAddr#"]
    addrWriteNames = ["writeAddrOffAddr#", "writeWord8OffAddrAsAddr#"]
    stableOffReadNames = ["indexStablePtrOffAddr#", "readStablePtrOffAddr#"
                         , "indexWord8OffAddrAsStablePtr#"
                         , "readWord8OffAddrAsStablePtr#"]
    statefulStableOffReads = ["readStablePtrOffAddr#"
                             , "readWord8OffAddrAsStablePtr#"]
    stableArrayReadNames = ["indexStablePtrArray#", "readStablePtrArray#"
                           , "indexWord8ArrayAsStablePtr#"
                           , "readWord8ArrayAsStablePtr#"]
    statefulStableArrayReads = ["readStablePtrArray#"
                               , "readWord8ArrayAsStablePtr#"]
    stableOffWriteNames = ["writeStablePtrOffAddr#"
                          , "writeWord8OffAddrAsStablePtr#"]
    stableArrayWriteNames = ["writeStablePtrArray#"
                            , "writeWord8ArrayAsStablePtr#"]
    entryName primName = takeWhile (/= '#') primName
    checkReps want = liftEither
      (if resReps == want then Right ()
       else Left ("address-extra primop " ++ name ++ " result reps "
         ++ show resReps ++ ": want " ++ show want))
    checkState stArg
      | primStateToken env stArg = pure ()
      | otherwise = refuseGen ("address-extra primop " ++ name
          ++ " state argument is not the erased State# token")
    refuseArity :: Int -> GenM [COp]
    refuseArity want = refuseGen ("address-extra primop " ++ name
      ++ " arity: want " ++ show want ++ ", saw " ++ show (length args))
    operandOps arg@(MVarArg _) = lowerRArg ctx env arg
    operandOps _ = refuseGen ("address-extra primop " ++ name
      ++ " operand must be a variable")
    -- The stored address of a @writeAddrOffAddr#@ (this primop only;
    -- the @writeWord8OffAddrAsAddr#@ byte-offset twin keeps the
    -- variable-only lane above): a variable, or the @nullAddr#@
    -- literal. The pinned unix shapes are exactly these two -- the
    -- @System.Posix.Process@ / @process@ @executeFile@ argv-array
    -- null terminators store @nullAddr#@ itself
    -- (@writeAddrOffAddr# a1 n# nullAddr# s2@), a pure-zero
    -- @Addr@ value, never a Java null (the RTS
    -- @OffAddrPointerOps.writeAddrOff@ null-value refusal is not
    -- triggered by the @Addr.nullAddr@ singleton 'lowerRArg'
    -- emits). The carrier stays variable-only through
    -- 'addrCarrier': a literal or null carrier is not memory and
    -- refuses there. Every other literal value (number, string,
    -- label) is not an @Addr#@ lane value and refuses fail-closed;
    -- no address is constructed here.
    addrStoreValueOps :: MstgArg -> GenM [COp]
    addrStoreValueOps arg@(MVarArg _) = lowerRArg ctx env arg
    addrStoreValueOps arg@(MLitArg NullAddrLit) = lowerRArg ctx env arg
    addrStoreValueOps _ = refuseGen ("address-extra primop " ++ name
      ++ " stored address must be a variable or nullAddr#")
    -- The stored @StablePtr#@ value of an array write, and only that
    -- position: a variable (above), or an exact literal address
    -- carrier -- @nullAddr#@ (the pure-zero singleton, never a Java
    -- null, so the RTS null-value refusal is not triggered), a
    -- pinned function label, a planned @$lit@ @addr@ slot, or the
    -- pinned read-only data label over its shared slot. Real shape:
    -- @Data.Array.Base@ array initialisation stores @nullAddr#@
    -- through @writeStablePtrArray#@. Every other literal refuses
    -- in 'operandOps' above; no address is constructed here.
    stableValueOps arg@(MLitArg NullAddrLit) =
      lowerRArg ctx env arg
    stableValueOps arg@(MLitArg (LabelLit labelName what))
      | Just _ <- pinnedLabelAddrCall labelName what =
          lowerRArg ctx env arg
    stableValueOps (MLitArg (StringLit bytes))
      | Just slot <- lookupStaticSlot ctx (stringLitIdent ctx bytes)
      , ssKind slot == SlotAddr =
          staticSlotLoad ctx (stringLitIdent ctx bytes)
    stableValueOps (MLitArg lit)
      | Just _ <- pinnedDataLitIdent (mcUnit ctx) (mcMod ctx) lit =
          pinnedDataSlotLoad ctx lit
    stableValueOps arg = operandOps arg
    addrCarrier arg = do
      ops <- operandOps arg
      pure (ops ++ [CCheckCast "ghcjvm/rts/Addr"])
    addrLoad carrier idx = do
      cOps <- addrCarrier carrier
      iOps <- lowerWArg ctx env idx
      pure (cOps ++ iOps ++
        [CInvokeStatic "ghcjvm/rts/OffAddrPointerOps" "readAddrOffAt"
           "(Lghcjvm/rts/Addr;J)Lghcjvm/rts/Addr;"])
    stableOffLoad carrier idx = do
      cOps <- addrCarrier carrier
      iOps <- lowerWArg ctx env idx
      pure (cOps ++ iOps ++
        [CInvokeStatic "ghcjvm/rts/StablePtrCells" (entryName name)
          "(Lghcjvm/rts/Addr;J)Ljava/lang/Object;"])
    stableArrayLoad carrier idx = do
      cOps <- operandOps carrier
      iOps <- lowerWArg ctx env idx
      pure (cOps ++ iOps ++
        [CInvokeStatic "ghcjvm/rts/StablePtrCells" (entryName name)
          "(Ljava/lang/Object;J)Ljava/lang/Object;"])

-- Note [Addr arithmetic and comparison primops]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The family is exactly the nine pure Addr primops of the Java
-- compiler's @AddrAddFamily@ (@plusAddr#@, @minusAddr#@, @remAddr#@)
-- and @EqAddrFamily@ (@eqAddr#@, @neAddr#@, @ltAddr#@, @leAddr#@,
-- @gtAddr#@, @geAddr#@) @Primops@ specs: every row is @2 -> 1@, the
-- address lanes ride the reference lane, the offset\/modulus lane
-- rides the word lane, @plusAddr#@ returns the @[addr]@ rep and the
-- other eight return @[int]@. Each row delegates every profile,
-- bounds and signedness decision to the exact production
-- @ghcjvm.rts.Addr@ entry it names, so no address is ever fabricated
-- here and no object identity is converted to a numeric word:
--
-- * @plusAddr#@ -> @Addr.plus(J)Lghcjvm\/rts\/Addr;@: wraparound
--   signed byte offset on the token in every profile (STATIC moves
--   the offset within the same owner, MANAGED keeps the anchor,
--   NATIVE requires the open owner); the offset is unchecked here
--   and bounds-checked by the consuming read, exactly as in the RTS.
-- * @minusAddr#@ -> @Addr.minus(Lghcjvm\/rts\/Addr;)J@: REFUSED on
--   STATIC, cross-profile and distinct-native-owner pairs inside
--   the RTS; MANAGED subtraction is anchor-scoped to one referent.
-- * @remAddr#@ -> @Addr.rem(J)J@: unsigned remainder
--   (@Long.remainderUnsigned@, GHC @mo_wordURem@) over the machine
--   word (PURE token, or NATIVE absolute address); STATIC and
--   MANAGED refuse inside the RTS, zero modulus refuses there too.
-- * @eqAddr#@ \/ @neAddr#@ -> @Addr.eqCarrier(Object,Object)Z@:
--   carrier-aware (Addr pairs by value incl. STATIC owner identity
--   plus token and MANAGED referent identity plus token, cross-
--   profile pairs false); @neAddr#@ is its exact inversion, the
--   Java family's inverted-@eq@ branch.
-- * @ltAddr#@ \/ @leAddr#@ \/ @gtAddr#@ \/ @geAddr#@ ->
--   @Addr.lt\/le\/gt\/ge(Addr)Z@: unsigned order
--   (@Long.compareUnsigned@ over @wordBitsValidated@); STATIC,
--   cross-profile, distinct-owner and MANAGED pairs refuse inside
--   the RTS -- never a token or identity shortcut here. Boolean
--   results widen with @i2l@ onto the long word lane (@[int]@).
--
-- Address operands must be reference-lane variables (literals and
-- closed-function values refuse: a fresh carrier would forge an
-- identity the source never had); the offset\/modulus operand
-- rides 'lowerWArg'. @int2Addr#@ and @addr2Int#@ stay outside the
-- family ('Nothing' below): they are target-defined\/UNRESOLVED in
-- the RTS and refuse fail-closed at the call site.
-- Note [Byte-array pointer primops in the production tier]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The family is exactly the @ByteArrayPointerFamily@ registry of the
-- Java compiler (@ByteArrayPointerFamily@ in @jvm\/compiler@, specs in
-- @Primops.registerByteArrayPointerFamily@), onto the @Object@ carrier
-- overloads of @ghcjvm.rts.ByteArrayPointerOps@, mirroring its emitters
-- exactly (no @checkcast@ on the carrier: the RTS entry validates the
-- @ByteArray@ and the frozen\\/mutable pinned-contents path itself):
--
-- * @indexAddrArray#@ \\/ @indexWord8ArrayAsAddr#@
--   (@[ByteArray#, Int#] -> Addr#@, pure)
--   -> @ByteArrayPointerOps.indexAddrArray\\/
--   indexWord8ArrayAsAddr(Object;J)Lghcjvm\\/rts\\/Addr;@: element-index
--   and byte-offset forms respectively; frozen pinned carriers only,
--   8-byte alignment refusal and every F-A2 cell decision stay in the
--   RTS entry, whose result reference is left verbatim here.
-- * @readAddrArray#@ \\/ @readWord8ArrayAsAddr#@
--   (@[MutableByteArray#, Int#, State#] -> (State#, Addr#)@)
--   -> @readAddrArray\\/readWord8ArrayAsAddr(Object;J)LAddr;@:
--   mutable pinned carriers only, same discipline.
-- * @writeAddrArray#@ \\/ @writeWord8ArrayAsAddr#@
--   (@[MutableByteArray#, Int#, Addr#, State#] -> State#@)
--   -> @writeAddrArray\\/writeWord8ArrayAsAddr(Object;J,LAddr;)V@:
--   the value rides the reference lane behind the emitter's single
--   @checkcast ghcjvm\\/rts\\/Addr@ (its machine word is stored by the
--   RTS; a null @Addr@ refuses there, never converted here), and the
--   result is the empty (void-only) stack.
--
-- Pinned-corpus occurrences (@closure41.tsv@ inventory:
-- @Data.Array.Base@, @Data.Array.IO.Internals@,
-- @GHC.Internal.PrimopWrappers@; real JSTG in @testsuite-closure@)
-- use exactly these arities and reps: @[\"addr\"]@ for every load,
-- @[]@ for every store (void filtered). Index\\/offset rides
-- 'lowerWArg'; the carrier must be a variable (the ANF shape) and
-- the stored value a variable or an exact literal address carrier
-- (@nullAddr#@, a pinned function label, a planned @$lit@ slot, or
-- the pinned read-only data label -- see 'operandOps' below); the trailing @State#@ emits no lane and must be the erased
-- token ('primStateToken'). No scaling, masking, casting or bounds
-- logic is emitted here: element scaling, byte-offset alignment,
-- carrier pinning and stale-cell refusals are precisely the RTS
-- entries' own.
lowerByteAddrExtra :: MCtx -> LEnv -> String -> [MstgArg] -> [String]
                   -> Maybe (GenM [COp])
lowerByteAddrExtra ctx env name args resReps
  | Just (meth, wantArity, wantReps, stateful, isWrite) <-
      lookup name byteAddrSpecs = Just $ do
      _ <- liftEither (if resReps == wantReps then Right ()
        else Left ("byteaddr-extra primop " ++ name ++ " result reps: want "
          ++ show wantReps ++ ", saw " ++ show resReps))
      _ <- liftEither (if length args == wantArity then Right ()
        else Left ("byteaddr-extra primop " ++ name ++ " arity: want "
          ++ show wantArity ++ ", saw " ++ show (length args)))
      case args of
        [carrier, idx] | not stateful -> loadOps meth carrier idx
        [carrier, idx, st] | stateful, not isWrite -> do
          _ <- checkState st
          loadOps meth carrier idx
        [carrier, idx, val, st] | isWrite -> do
          _ <- checkState st
          cOps <- carrierOps carrier
          iOps <- lowerWArg ctx env idx
          vOps <- operandOps val
          pure (cOps ++ iOps ++ vOps ++ [CCheckCast "ghcjvm/rts/Addr",
            CInvokeStatic "ghcjvm/rts/ByteArrayPointerOps" meth
              "(Ljava/lang/Object;JLghcjvm/rts/Addr;)V"])
        _ -> refuseGen ("byteaddr-extra primop " ++ name
          ++ " arity/state: want " ++ show wantArity
          ++ " args with the erased state token last, saw "
          ++ show (length args) ++ " args")
  | otherwise = Nothing
  where
    -- (ByteArrayPointerOps entry, physical arity incl. State#,
    -- exact void-filtered reps, stateful?, write?).
    byteAddrSpecs =
      [ ("indexAddrArray#", ("indexAddrArray", 2, ["addr"], False, False))
      , ("indexWord8ArrayAsAddr#",
          ("indexWord8ArrayAsAddr", 2, ["addr"], False, False))
      , ("readAddrArray#", ("readAddrArray", 3, ["addr"], True, False))
      , ("readWord8ArrayAsAddr#",
          ("readWord8ArrayAsAddr", 3, ["addr"], True, False))
      , ("writeAddrArray#", ("writeAddrArray", 4, [], True, True))
      , ("writeWord8ArrayAsAddr#",
          ("writeWord8ArrayAsAddr", 4, [], True, True))
      ]
    loadOps meth carrier idx = do
      cOps <- carrierOps carrier
      iOps <- lowerWArg ctx env idx
      pure (cOps ++ iOps ++
        [CInvokeStatic "ghcjvm/rts/ByteArrayPointerOps" meth
          "(Ljava/lang/Object;J)Lghcjvm/rts/Addr;"])
    checkState stArg
      | primStateToken env stArg = pure ()
      | otherwise = refuseGen ("byteaddr-extra primop " ++ name
          ++ " state argument is not the erased State# token")
    carrierOps arg0@(MVarArg _) = lowerRArg ctx env arg0
    carrierOps _ = refuseGen ("byteaddr-extra primop " ++ name
      ++ " carrier must be a variable")
    operandOps arg0@(MVarArg v) = case lookup (locKey v) (leFormalReps env) of
      Just rep | rep /= "addr" -> refuseGen ("byteaddr-extra primop " ++ name
        ++ " operand must be an address, saw " ++ rep)
      _ -> lowerRArg ctx env arg0
    -- The stored @Addr#@ value of a write, and only that position:
    -- an exact literal address carrier -- @nullAddr#@ (the RTS
    -- pure-zero singleton: a non-null @Addr@ whose machine word is
    -- the zero token the store records, never a Java null), a
    -- pinned function label, a planned @$lit@ @addr@ slot, or the
    -- pinned read-only data label over its shared slot. Real
    -- shape: @Data.Array.Base@ array initialisation stores
    -- @nullAddr#@ through @writeAddrArray#@ (also the single
    -- @GHC.Internal.PrimopWrappers@ occurrence's twin rows through
    -- variables). Carriers stay variable-only
    -- ('carrierOps' above); every other literal refuses below and
    -- no numeric word is ever reinterpreted as an address here.
    operandOps arg0@(MLitArg NullAddrLit) = lowerRArg ctx env arg0
    operandOps arg0@(MLitArg (LabelLit labelName what))
      | Just _ <- pinnedLabelAddrCall labelName what =
          lowerRArg ctx env arg0
    operandOps (MLitArg (StringLit bytes))
      | Just slot <- lookupStaticSlot ctx (stringLitIdent ctx bytes)
      , ssKind slot == SlotAddr =
          staticSlotLoad ctx (stringLitIdent ctx bytes)
      | otherwise = refuseGen ("byteaddr-extra primop " ++ name
          ++ " requires a planned lowercase hex string literal")
    operandOps (MLitArg lit)
      | Just _ <- pinnedDataLitIdent (mcUnit ctx) (mcMod ctx) lit =
          pinnedDataSlotLoad ctx lit
    operandOps _ = refuseGen ("byteaddr-extra primop " ++ name
      ++ " operand must be a variable or a valid literal address")

lowerAddrMath :: MCtx -> LEnv -> String -> [MstgArg] -> [String]
              -> Maybe (GenM [COp])
lowerAddrMath ctx env name args resReps
  | name `elem` familyNames = Just $ do
      _ <- checkReps (if name == "plusAddr#" then ["addr"] else ["int"])
      case (name, args) of
        ("plusAddr#", [aArg, nArg]) -> do
          aOps <- addrOperand aArg
          nOps <- lowerWArg ctx env nArg
          pure (aOps ++ [CCheckCast "ghcjvm/rts/Addr"] ++ nOps ++
            [ CInvokeVirtual "ghcjvm/rts/Addr" "plus"
                "(J)Lghcjvm/rts/Addr;" ])
        ("remAddr#", [aArg, mArg]) -> do
          aOps <- addrOperand aArg
          mOps <- lowerWArg ctx env mArg
          pure (aOps ++ [CCheckCast "ghcjvm/rts/Addr"] ++ mOps ++
            [ CInvokeVirtual "ghcjvm/rts/Addr" "rem" "(J)J" ])
        ("minusAddr#", [aArg, bArg]) -> do
          aOps <- addrOperand aArg
          bOps <- addrOperand bArg
          pure (aOps ++ [CCheckCast "ghcjvm/rts/Addr"]
            ++ bOps ++ [CCheckCast "ghcjvm/rts/Addr"]
            ++ [ CInvokeVirtual "ghcjvm/rts/Addr" "minus"
                   "(Lghcjvm/rts/Addr;)J" ])
        ("eqAddr#", [aArg, bArg]) -> do
          aOps <- addrOperand aArg
          bOps <- addrOperand bArg
          pure (aOps ++ bOps ++
            [ CInvokeStatic "ghcjvm/rts/Addr" "eqCarrier"
                "(Ljava/lang/Object;Ljava/lang/Object;)Z"
            , CI2L ])
        ("neAddr#", [aArg, bArg]) -> do
          aOps <- addrOperand aArg
          bOps <- addrOperand bArg
          pure (aOps ++ bOps ++
            [ CInvokeStatic "ghcjvm/rts/Addr" "eqCarrier"
                "(Ljava/lang/Object;Ljava/lang/Object;)Z"
            , CI2L, CPushLong 1, CLXor ])
        (ordName, [aArg, bArg])
          | ordName `elem` ["ltAddr#", "leAddr#", "gtAddr#", "geAddr#"] -> do
            aOps <- addrOperand aArg
            bOps <- addrOperand bArg
            pure (aOps ++ [CCheckCast "ghcjvm/rts/Addr"]
              ++ bOps ++ [CCheckCast "ghcjvm/rts/Addr"]
              ++ [ CInvokeVirtual "ghcjvm/rts/Addr" (ordMethod ordName)
                     "(Lghcjvm/rts/Addr;)Z"
                 , CI2L ])
        _ -> refuseGen ("addr-math primop " ++ name ++ " arity: want 2, saw "
          ++ show (length args) ++ " (" ++ closureCoverage ++ ")")
  | otherwise = Nothing
  where
    familyNames = ["plusAddr#", "minusAddr#", "eqAddr#", "ltAddr#"
                  , "leAddr#", "geAddr#", "gtAddr#", "neAddr#", "remAddr#"]
    checkReps want = liftEither
      (if resReps == want then Right ()
       else Left ("production-rts: addr-math primop " ++ name
         ++ " result reps: want " ++ show want ++ ", saw " ++ show resReps
         ++ " (" ++ closureCoverage ++ ")"))
    ordMethod ordName = case ordName of
      "ltAddr#" -> "lt"; "leAddr#" -> "le"
      "gtAddr#" -> "gt"; _ -> "ge"
    -- One address operand: a variable on a reference lane, or a
    -- statics-slot variable. Only the null literal is stable. Other literals refuse (each would mint a
    -- fresh carrier identity), closed functions refuse (a fresh
    -- Pap per mention), and word\/void variables refuse in
    -- 'lowerRArg'.
    addrOperand :: MstgArg -> GenM [COp]
    addrOperand (MLitArg NullAddrLit) = lowerRArg ctx env (MLitArg NullAddrLit)
    addrOperand arg@(MVarArg ident) =
      case lookup (locKey ident) (leLocs env) of
        Just (LFun _) -> refuseGen
          ("addr-math operand for " ++ name
            ++ " is a closed function value (" ++ closureCoverage ++ ")")
        Just _ -> lowerRArg ctx env arg
        Nothing -> case lookupStaticSlot ctx ident of
          Just _ -> lowerRArg ctx env arg
          Nothing -> refuseGen
            ("addr-math operand for " ++ name ++ " is unbound "
              ++ miName ident ++ " (" ++ closureCoverage ++ ")")
    addrOperand _ = refuseGen
      ("addr-math operand for " ++ name
        ++ " must be a variable (" ++ closureCoverage ++ ")")

-- Note [Byte-array atomic primops in the production tier]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The family is exactly the @ByteArrayAtomicFamily@ registry of the
-- Java compiler (@ByteArrayAtomicFamily@ in @jvm\/compiler@, specs in
-- @Primops.registerByteArrayAtomicFamily@), onto the typed
-- @ghcjvm.rts.ByteArrayOps@ overloads (carrier, @checkcast
-- ghcjvm\/rts\/ByteArray@, index, values, @invokestatic@; no scaling,
-- masking, casting, allocation charge or bounds logic here -- every
-- decision belongs to the RTS entry, whose VarHandle lane owns the
-- sequentially-consistent ordering, @INV-RTS-004@):
--
-- * @atomicReadIntArray#@ (@[MutableByteArray#, Int#, State#] ->
--   (State#, Int#)@) -> @atomicReadWord(ByteArray,long)long@.
-- * @atomicWriteIntArray#@ (@[MutableByteArray#, Int#, Int#, State#]
--   -> (State#)@) -> @atomicWriteWord(ByteArray,long,long)void@:
--   the result is the empty (void-only) stack.
-- * @casIntArray#@ -> @casWord@, @casInt32Array#@ -> @casInt32@ and
--   @casInt64Array#@ (@[MutableByteArray#, Int#, Int#\/Int32#\/Int64#,
--   same, State#] -> (State#, same)@) ->
--   @cas*(ByteArray,long,long,long)long@: the RTS entries apply
--   @elem(i,8)@ (word\/64) or @elem(i,4)@ (32, with the low-32-bit
--   @int@ casts of expected\/desired and the sign-extended witness
--   inside @casInt32Impl@), so no cast is emitted here either.
-- * @fetchAddIntArray#@ \/ @fetchSubIntArray#@ \/ @fetchAndIntArray#@
--   \/ @fetchOrIntArray#@ \/ @fetchXorIntArray#@
--   (@[MutableByteArray#, Int#, Int#, State#] -> (State#, Int#)@)
--   -> @fetchAddWord@ \/ @fetchSubWord@ \/ @fetchAndWord@ \/
--   @fetchOrWord@ \/ @fetchXorWord@ @(ByteArray,long,long)long@,
--   each returning the prior word (wraparound mod 2^64 in the RTS).
-- * @casInt8Array#@ \/ @casInt16Array#@
--   (@[MutableByteArray#, Int#, Int8#\/Int16#, same, State#] ->
--   (State#, same)@) -> @ghcjvm.rts.NarrowByteArrayCasOps.casInt8@ \/
--   @casInt16@(Object,long,long,long)long@: the narrow
--   @NarrowByteArrayCasFamily@ emitter shape exactly (raw 64-bit
--   expected\/desired lanes forwarded, no @checkcast@ -- the
--   @Object@ overload owns the carrier check; the RTS entry
--   truncates inputs to the low 8\/16 bits, applies the byte-offset
--   (8) \/ 16-bit-unit (16) index lane over its aligned cover, and
--   sign-extends the witness).
--
-- Pinned-corpus occurrences (@demo-bootlib\/docs@, probe16): only
-- @fetchAddIntArray#@ (@Event.Manager@, @Event.Thread@,
-- @Event.TimerManager@, @Event.Unique@); the remaining rows are the
-- identical @ByteArrayAtomicFamily@ \/ @NarrowByteArrayCasFamily@
-- emitter shapes. Deliberately absent here: @fetchNandIntArray#@
-- (and its Addr sibling @fetchNandWordAddr#@) -- both are terminal
-- resumable transfers owned by 'lowerNandTransfer', mirroring
-- @NandFamily@ (installs @NandResume.arrayFrame@ \/ @addrFrame@ for
-- one strong CX per dispatch with YIELD-on-loss over
-- @AtomicNandOps.array@ \/ @addr@); there is no exact eager target,
-- and the spinning @ByteArrayOps.fetchNandWord@ loop has no
-- compiler emitter and is never mirrored here. Every other
-- @MutVar@ atomic (owned by the mutvar lanes) and every remaining
-- address atomic returns 'Nothing' here and refuses fail-closed
-- at the call site, never approximated. Result reps arrive already
-- void-filtered and are checked strictly against the table below
-- (@["int"]@ for read\/write-free rows, @["int8"]@ \/ @["int16"]@
-- \/ @["int32"]@ \/ @["int64"]@ for the matching CAS rows, @[]@
-- for the write); the trailing @State#@ emits no lane and
-- must be the erased token ('primStateToken'); carriers must be
-- variables (the ANF shape); index\/value operands ride the word
-- lane ('lowerWArg').

-- | Lower one byte-array atomic primop. The name is the bare primop
-- spelling; 'Nothing' means the name is outside the family above.
-- On success the instructions leave a single @long@, or an empty
-- stack for the state-only write.
lowerByteAtomic :: MCtx -> LEnv -> String -> [MstgArg] -> [String]
                -> Maybe (GenM [COp])
lowerByteAtomic ctx env name args resReps =
  case lookup name byteAtomicSpecs of
    Nothing -> Nothing
    Just (callOwner, meth, wantArity, wantReps, desc, wantCast) -> Just $ do
      _ <- liftEither (if resReps == wantReps then Right ()
        else Left ("byte-atomic primop result reps " ++ name ++ ": want "
          ++ show wantReps ++ ", saw " ++ show resReps))
      _ <- liftEither (if length args == wantArity then Right ()
        else Left ("byte-atomic primop arity " ++ name ++ ": want "
          ++ show wantArity ++ ", saw " ++ show (length args)))
      let callOps = [CInvokeStatic callOwner meth desc]
          rowCastOps = if wantCast then castOps else []
      case (wantArity, args) of
        (3, [ba, idx, st]) | primStateToken env st -> do
          baOps <- carrierOps ba
          idxOps <- lowerWArg ctx env idx
          pure (baOps ++ rowCastOps ++ idxOps ++ callOps)
        (4, [ba, idx, val, st]) | primStateToken env st -> do
          baOps <- carrierOps ba
          idxOps <- lowerWArg ctx env idx
          valOps <- lowerWArg ctx env val
          pure (baOps ++ rowCastOps ++ idxOps ++ valOps ++ callOps)
        (5, [ba, idx, expArg, desArg, st]) | primStateToken env st -> do
          baOps <- carrierOps ba
          idxOps <- lowerWArg ctx env idx
          expOps <- lowerWArg ctx env expArg
          desOps <- lowerWArg ctx env desArg
          pure (baOps ++ rowCastOps ++ idxOps ++ expOps ++ desOps ++ callOps)
        _ -> refuseGen ("byte-atomic primop " ++ name
          ++ " arity/state: want " ++ show wantArity
          ++ " args with the erased state token last, saw "
          ++ show (length args) ++ " args")
  where
    -- (owner class, entry, physical arity incl. State#, exact
    -- void-filtered reps, descriptor, emit carrier checkcast?).
    -- The narrow rows call the @Object@ overloads on
    -- @NarrowByteArrayCasOps@ with no checkcast, exactly as
    -- @NarrowByteArrayCasFamily@ emits them.
    byteAtomicSpecs =
      [ ("atomicReadIntArray#", ("ghcjvm/rts/ByteArrayOps", "atomicReadWord",
          3, ["int"], "(Lghcjvm/rts/ByteArray;J)J", True))
      , ("atomicWriteIntArray#", ("ghcjvm/rts/ByteArrayOps", "atomicWriteWord",
          4, [], "(Lghcjvm/rts/ByteArray;JJ)V", True))
      , ("casIntArray#", ("ghcjvm/rts/ByteArrayOps", "casWord", 5, ["int"],
          "(Lghcjvm/rts/ByteArray;JJJ)J", True))
      , ("casInt32Array#", ("ghcjvm/rts/ByteArrayOps", "casInt32", 5,
          ["int32"], "(Lghcjvm/rts/ByteArray;JJJ)J", True))
      , ("casInt64Array#", ("ghcjvm/rts/ByteArrayOps", "casInt64", 5,
          ["int64"], "(Lghcjvm/rts/ByteArray;JJJ)J", True))
      , ("casInt8Array#", ("ghcjvm/rts/NarrowByteArrayCasOps", "casInt8",
          5, ["int8"], "(Ljava/lang/Object;JJJ)J", False))
      , ("casInt16Array#", ("ghcjvm/rts/NarrowByteArrayCasOps", "casInt16",
          5, ["int16"], "(Ljava/lang/Object;JJJ)J", False))
      , ("fetchAddIntArray#", ("ghcjvm/rts/ByteArrayOps", "fetchAddWord",
          4, ["int"], "(Lghcjvm/rts/ByteArray;JJ)J", True))
      , ("fetchSubIntArray#", ("ghcjvm/rts/ByteArrayOps", "fetchSubWord",
          4, ["int"], "(Lghcjvm/rts/ByteArray;JJ)J", True))
      , ("fetchAndIntArray#", ("ghcjvm/rts/ByteArrayOps", "fetchAndWord",
          4, ["int"], "(Lghcjvm/rts/ByteArray;JJ)J", True))
      , ("fetchOrIntArray#", ("ghcjvm/rts/ByteArrayOps", "fetchOrWord",
          4, ["int"], "(Lghcjvm/rts/ByteArray;JJ)J", True))
      , ("fetchXorIntArray#", ("ghcjvm/rts/ByteArrayOps", "fetchXorWord",
          4, ["int"], "(Lghcjvm/rts/ByteArray;JJ)J", True))
      ]
    castOps = [CCheckCast "ghcjvm/rts/ByteArray"]
    carrierOps arg0 = case arg0 of
      MVarArg _ -> lowerRArg ctx env arg0
      _ -> refuseGen ("byte-atomic primop carrier for " ++ name
        ++ " must be a variable")

-- Note [Unsafe thaw and fetch-NAND on byte arrays]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The eager family here is exactly @unsafeThawByteArray#@ (the
-- distinct @unsafeFreezeByteArray#@ twin lives in 'lowerStateBytes';
-- the @fetchAdd\\/Sub\\/And\\/Or\\/XorIntArray#@ rows live in
-- 'lowerByteAtomic' with no NAND row). The two NAND primops are
-- terminal resumable transfers in 'lowerNandTransfer' below:
--
-- * @unsafeThawByteArray#@
--   (@[ByteArray#, State#] -> (State#, MutableByteArray#)@)
--   -> @ghcjvm.rts.ByteArrayOps.thaw(ByteArray)ByteArray@ behind the
--   @checkcast ghcjvm\\/rts\\/ByteArray@, exactly the Java compiler's
--   @baSelf(\"thaw\")@ emitter shape. The RTS entry is the exact
--   unlifted alias: @ByteArray.thaw@ builds the mutable view over
--   the same words, heap view, capacity and length owner
--   (@frozen=false@), so no copy is made and later mutation is
--   visible through the frozen view, matching GHC semantics.
-- * @fetchNandIntArray#@ \/ @fetchNandWordAddr#@ are NOT eager
--   rows and must never call the spinning
--   @ByteArrayOps.fetchNandWord@ loop (no compiler emitter exists
--   for it; the retired eager leg that called it was removed).
--   Both are terminal resumable transfers in 'lowerNandTransfer',
--   mirroring @NandFamily@ \/ @NandResume@ exactly:
--   @fetchNandIntArray#@
--   (@[MutableByteArray#, Int#, Int#, State#] -> (State#, Int#)@,
--   result reps exactly @[\"int\"]@) installs
--   @NandResume.arrayFrame@, and @fetchNandWordAddr#@
--   (@[Addr#, Word#, State#] -> (State#, Word#)@, result reps
--   exactly @[\"word\"]@) installs @NandResume.addrFrame@. Each
--   dispatch performs exactly one strong CX inside @NandResume@
--   over @AtomicNandOps.array@ \/ @addr@
--   (@new = ~(expected & operand)@, return the OLD witness); a
--   loss records the live witness in @w[2]@ and YIELDs for
--   re-dispatch -- nothing spins here.
--
-- Result reps arrive already void-filtered for thaw, so it is
-- exactly @[\"unlifted\"]@; anything else refuses. State arguments
-- emit no lane and must be the erased token ('primStateToken');
-- carriers must be variables (the ANF shape).

-- | Lower @unsafeThawByteArray#@. The name is the bare primop
-- spelling; 'Nothing' means the name is outside the family above
-- (the NAND primops belong to 'lowerNandTransfer'). On success the
-- instructions leave a single reference.
lowerUnsafeThaw :: MCtx -> LEnv -> String -> [MstgArg] -> [String] -> Maybe (GenM [COp])
lowerUnsafeThaw ctx env name args resReps
  | name == "unsafeThawByteArray#" = Just $ do
      _ <- wantRes ["unlifted"]
      case args of
        [carrier, stateArg] | primStateToken env stateArg -> do
          ops <- carrierOps carrier
          pure (ops ++ castOps ++
            [CInvokeStatic "ghcjvm/rts/ByteArrayOps" "thaw"
                "(Lghcjvm/rts/ByteArray;)Lghcjvm/rts/ByteArray;"])
        _ -> refuseArityState "[ByteArray#, State#]"
  | otherwise = Nothing
  where
    wantRes want = liftEither (if resReps == want then Right ()
      else Left ("unsafe-thaw primop " ++ name ++ " result reps "
        ++ show resReps ++ ", want " ++ show want))
    refuseArityState wantShape =
      refuseGen ("unsafe-thaw primop " ++ name ++ " arity/state: want "
        ++ wantShape ++ " with the erased state token, saw "
        ++ show (length args) ++ " args")
    carrierOps arg@(MVarArg _) = lowerRArg ctx env arg
    carrierOps _ =
      refuseGen ("unsafe-thaw primop " ++ name
        ++ " carrier must be a variable")
    castOps = [CCheckCast "ghcjvm/rts/ByteArray"]

-- | Lower one NAND primop as a terminal resumable transfer (see
-- Note [Unsafe thaw and fetch-NAND on byte arrays]). The op is the
-- full 'MstgOp' and the last argument the declared result reps with
-- void included; the physical reps are derived by filtering void
-- here, exactly as in 'lowerAtomicMutVar'. 'Nothing' means the op
-- is outside the family; a malformed in-family call is
-- @Just (refuseGen ...@). On success the instructions prestage the
-- operands in fresh locals, clear the result bank, seed
-- @r[0]@ (carrier), @w[0]@ (operand), @w[1]@ (index, zero for Addr)
-- and @w[2]@ (zero witness guess), install
-- @NandResume.arrayFrame@ \/ @addrFrame@ into @Fiber.next@ and
-- return @CONTINUE@ (0) under @CIReturn@, leaving the empty stack;
-- the wiring caller owns the strict result check at @MOp@.
lowerNandTransfer :: MCtx -> LEnv -> MstgOp -> [MstgArg] -> [MstgRep] -> Maybe (GenM [COp])
lowerNandTransfer ctx env (MPrimOp name) args reps
  | name == "fetchNandIntArray#" = Just $ do
      _ <- checkRes ["int"]
      case args of
        [carrier, idxArg, valArg, stArg] -> do
          _ <- checkState stArg
          carOps <- carrierVarOps carrier
          idxOps <- lowerWArg ctx env idxArg
          valOps <- lowerWArg ctx env valArg
          carrierSlot <- freshSlot SRef
          idxSlot <- freshSlot SLong
          valSlot <- freshSlot SLong
          pure (carOps ++ [CStoreRef carrierSlot]
            ++ idxOps ++ [CStoreLong idxSlot]
            ++ valOps ++ [CStoreLong valSlot]
            ++ clearBank
            ++ seedRef carrierSlot
            ++ seedWord 0 [CLoadLong valSlot]
            ++ seedWord 1 [CLoadLong idxSlot]
            ++ seedWord 2 [CPushLong 0]
            ++ installFrame "arrayFrame"
            ++ [CPushInt 0, CIReturn])
        _ -> refuseArity 4
  | name == "fetchNandWordAddr#" = Just $ do
      _ <- checkRes ["word"]
      case args of
        [carrier, valArg, stArg] -> do
          _ <- checkState stArg
          carOps <- carrierVarOps carrier
          valOps <- lowerWArg ctx env valArg
          carrierSlot <- freshSlot SRef
          valSlot <- freshSlot SLong
          pure (carOps ++ [CStoreRef carrierSlot]
            ++ valOps ++ [CStoreLong valSlot]
            ++ clearBank
            ++ seedRef carrierSlot
            ++ seedWord 0 [CLoadLong valSlot]
            ++ seedWord 1 [CPushLong 0]
            ++ seedWord 2 [CPushLong 0]
            ++ installFrame "addrFrame"
            ++ [CPushInt 0, CIReturn])
        _ -> refuseArity 3
  | otherwise = Nothing
  where
    physical = filter (not . isVoidRep) (map repSpelling reps)
    checkRes want
      | physical == want = pure ()
      | otherwise = refuseGen ("nand-transfer " ++ name ++ " result reps "
          ++ show physical ++ ": want " ++ show want)
    checkState stArg
      | primStateToken env stArg = pure ()
      | otherwise = refuseGen ("nand-transfer " ++ name
          ++ " arity/state: state argument is not the erased State# token")
    refuseArity :: Int -> GenM [COp]
    refuseArity want = refuseGen ("nand-transfer " ++ name
      ++ " arity/state: want " ++ show want ++ " args, saw "
      ++ show (length args))
    carrierVarOps arg@(MVarArg _) = lowerRArg ctx env arg
    carrierVarOps _ = refuseGen ("nand-transfer " ++ name
      ++ " carrier must be a variable")
    -- The operands are prestaged in fresh locals above, before
    -- 'clearBank' runs: a carrier or word operand may live in the
    -- @r@\/@w@ banks the clear clobbers, so no bank lane is read
    -- after the clear. One strong CX per dispatch happens in
    -- @NandResume@; nothing spins here.
    clearBank =
      [ CLoadRef 1
      , CInvokeVirtual "ghcjvm/rts/Fiber" "clearResultBank" "()V" ]
    seedRef slot =
      [ CLoadRef 1, CGetField "ghcjvm/rts/Fiber" "r" "[Ljava/lang/Object;"
      , CPushInt 0, CLoadRef slot, CAStoreR ]
    seedWord ix valOps =
      [ CLoadRef 1, CGetField "ghcjvm/rts/Fiber" "w" "[J"
      , CPushInt ix ] ++ valOps ++ [CAStoreW]
    installFrame frame =
      [ CLoadRef 1
      , CInvokeStatic "ghcjvm/rts/NandResume" frame "()Lghcjvm/rts/Info;"
      , CPutField "ghcjvm/rts/Fiber" "next" "Lghcjvm/rts/Info;" ]
lowerNandTransfer _ _ _ _ _ = Nothing

-- Note [Byte-array resize, contents and pinned flags]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The family is exactly the not-yet-lowered @ByteArrayFamily@ /
-- contents rows of the Java compiler (@ByteArrayFamily@ shrink\/resize
-- registrations, the @FLAG_GROUPS@ pinned rows, and
-- @ByteArrayContentsFamily@ \/ @MutableByteArrayContentsFamily@):
--
-- * @shrinkMutableByteArray#@
--   (@[MutableByteArray#, Int#, State#] -> (State#)@)
--   -> @ghcjvm.rts.ByteArrayOps.shrink(ByteArray,long)void@: the RTS
--   refuses growth past the logical length and zeroes the dropped
--   tail in place, so the result is the empty (void-only) stack.
-- * @resizeMutableByteArray#@
--   (@[MutableByteArray#, Int#, State#] -> (State#, MutableByteArray#)@)
--   -> @ghcjvm.rts.ByteArrayOps.resize(ByteArray,long)ByteArray@: the
--   returned reference is the RTS result verbatim (@this@ when the new
--   logical length fits the existing capacity, a fresh grown array
--   otherwise); no copy or conversion is emitted here.
-- * @byteArrayContents#@ \/ @mutableByteArrayContents#@ (pure, one
--   carrier operand, @Addr#@ result)
--   -> the @Object@ overloads
--   @ByteArrayOps.byteArrayContents(Object)Addr@ \/
--   @mutableByteArrayContents(Object)Addr@, exactly the Java contents
--   emitters' @(Object)Addr@ descriptor: no @checkcast@ is emitted, and
--   the frozen\/pinned validation and pin-on-demand aliasing stay
--   inside the RTS entries.
-- * @isByteArrayPinned#@ \/ @isMutableByteArrayPinned#@ and their
--   @Weakly@ twins (pure, one carrier operand, @Int#@ result)
--   -> @ByteArrayOps.isPinned@ \/ @isWeaklyPinned(ByteArray)long@ behind
--   the same @checkcast ghcjvm\/rts\/ByteArray@ as the @baFlag@ shape.
--
-- No @AllocationCharge@ wrapper exists for any row here (the Java
-- @bytearray@ registrations charge only the three @new*ByteArray#@
-- wrappers): shrink\/resize\/contents\/flags call @ByteArrayOps@
-- directly and uncharged, exactly as registered. Result reps arrive
-- already void-filtered, so shrink is exactly @[]@, resize exactly
-- @["unlifted"]@, the contents exactly @["addr"]@ and the flags
-- exactly @["int"]@; anything else refuses. State arguments emit no
-- lane and must be the erased token ('primStateToken'); carriers must
-- be variables (the ANF shape), sizes ride the word lane
-- ('lowerWArg').

-- | Lower one byte-array resize\/contents\/pinned-flag primop. The name
-- is the bare primop spelling; 'Nothing' means the name is outside the
-- family above. On success the instructions leave an empty stack
-- (@shrink@), a single reference (@resize@ \/ contents), or a single
-- @long@ (pinned flags).
lowerByteResize :: MCtx -> LEnv -> String -> [MstgArg] -> [String] -> Maybe (GenM [COp])
lowerByteResize ctx env name args resReps
  | name == "shrinkMutableByteArray#" =
      Just (resizeLike [] "shrink" "(Lghcjvm/rts/ByteArray;J)V")
  | name == "resizeMutableByteArray#" =
      Just (resizeLike ["unlifted"] "resize"
        "(Lghcjvm/rts/ByteArray;J)Lghcjvm/rts/ByteArray;")
  | name == "byteArrayContents#" = Just (contentsLike "byteArrayContents" "[ByteArray#]")
  | name == "mutableByteArrayContents#" =
      Just (contentsLike "mutableByteArrayContents" "[MutableByteArray#]")
  | name `elem` pinnedFlagNames =
      Just (flagLike (if name `elem` weaklyPinnedNames
        then "isWeaklyPinned" else "isPinned"))
  | otherwise = Nothing
  where
    pinnedFlagNames =
      [ "isByteArrayPinned#", "isMutableByteArrayPinned#"
      , "isByteArrayWeaklyPinned#", "isMutableByteArrayWeaklyPinned#" ]
    weaklyPinnedNames =
      ["isByteArrayWeaklyPinned#", "isMutableByteArrayWeaklyPinned#"]
    wantRes want = liftEither (if resReps == want then Right ()
      else Left ("byte-resize primop " ++ name ++ " result reps "
        ++ show resReps ++ ", want " ++ show want))
    refuseArityState wantShape =
      refuseGen ("byte-resize primop " ++ name ++ " arity/state: want "
        ++ wantShape ++ " with the erased state token where shown, saw "
        ++ show (length args) ++ " args")
    carrierOps arg@(MVarArg _) = lowerRArg ctx env arg
    carrierOps _ =
      refuseGen ("byte-resize primop " ++ name
        ++ " carrier must be a variable")
    castOps = [CCheckCast "ghcjvm/rts/ByteArray"]
    resizeLike want meth desc = do
      _ <- wantRes want
      case args of
        [carrier, sizeArg, stateArg] | primStateToken env stateArg -> do
          ops <- carrierOps carrier
          sizeOps <- lowerWArg ctx env sizeArg
          pure (ops ++ castOps ++ sizeOps ++
            [CInvokeStatic "ghcjvm/rts/ByteArrayOps" meth desc])
        _ -> refuseArityState "[MutableByteArray#, Int#, State#]"
    contentsLike meth wantShape = do
      _ <- wantRes ["addr"]
      case args of
        [carrier] -> do
          ops <- carrierOps carrier
          pure (ops ++ [CInvokeStatic "ghcjvm/rts/ByteArrayOps" meth
            "(Ljava/lang/Object;)Lghcjvm/rts/Addr;"])
        _ -> refuseArityState wantShape
    flagLike meth = do
      _ <- wantRes ["int"]
      case args of
        [carrier] -> do
          ops <- carrierOps carrier
          pure (ops ++ castOps ++
            [CInvokeStatic "ghcjvm/rts/ByteArrayOps" meth
              "(Lghcjvm/rts/ByteArray;)J"])
        _ -> refuseArityState "[ByteArray#/MutableByteArray#]"

-- Note [Stateful byte-array primops]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The family is exactly the state\/size primops of the Java
-- compiler's @ByteArrayFamily@ registry (@Primops.registerByteArrayFamily@,
-- physical specs with the erased @State#@ shown):
--
-- * @newByteArray#@ (@[Int#, State#] -> (State#, MutableByteArray#)@)
--   -> @AllocationCharge.newByteArrayCharged(Fiber,long)ByteArray@.
-- * @newPinnedByteArray#@ (same shape)
--   -> @AllocationCharge.newPinnedByteArrayCharged(Fiber,long)ByteArray@.
-- * @unsafeFreezeByteArray#@
--   (@[MutableByteArray#, State#] -> (State#, ByteArray#)@)
--   -> @ghcjvm.rts.ByteArrayOps.freeze(ByteArray)ByteArray@, whose
--   @ByteArray.freeze@ result aliases the mutable storage and logical
--   length (a later @shrink@ is visible through the frozen view); no
--   copy is made, so the returned reference is that alias itself.
-- * @sizeofByteArray#@,
--   @sizeofMutableByteArray#@ (pure, one carrier operand)
--   and @getSizeofMutableByteArray#@
--   (@[MutableByteArray#, State#] -> (State#, Int#)@)
--   -> @ghcjvm.rts.ByteArrayOps.sizeof(ByteArray)long@, the logical
--   length (alias-aware).
--
-- Result reps arrive already void-filtered, so the state-threaded
-- results are exactly @["unlifted"]@ and the sizes exactly @["int"]@;
-- anything else refuses. State arguments emit no lane and must be
-- the erased token ('primStateToken'); a non-token there refuses
-- rather than being dropped or read as a value. The size operand
-- rides the word lane ('lowerWArg'), so a negative or oversize byte
-- count faults inside @ByteArrayOps.checkSize@ exactly as in the
-- Java compiler, never by truncation. Carriers ride the reference
-- lane with the same @checkcast ghcjvm/rts/ByteArray@ the typed
-- @ByteArrayOps@ overloads take in 'lowerByteArrayWordLoad', and
-- must be variables (the ANF shape). The RTS charges the actual
-- allocation only on success, before exposing the new reference,
-- and accounts for buffering and the two-word header itself.

-- | Lower one stateful\/size byte-array primop. The name is the bare
-- primop spelling; 'Nothing' means the name is outside the family
-- above. On success the instructions leave a single reference
-- (@new*\/freeze@) or a single @long@ (sizes) on the stack.
lowerStateBytes :: MCtx -> LEnv -> String -> [MstgArg] -> [String] -> Maybe (GenM [COp])
lowerStateBytes ctx env name args resReps
  | name == "newByteArray#" = Just (lowerNew "newByteArrayCharged" 1)
  | name == "newPinnedByteArray#" = Just (lowerNew "newPinnedByteArrayCharged" 1)
  | name == "newAlignedPinnedByteArray#" =
      Just (lowerNew "newAlignedPinnedByteArrayCharged" 2)
  | name == "unsafeFreezeByteArray#" = Just $ do
      _ <- wantRes ["unlifted"]
      case args of
        [carrier, stateArg] | primStateToken env stateArg -> do
          ops <- carrierOps carrier
          pure (ops ++ [CCheckCast "ghcjvm/rts/ByteArray"
            , CInvokeStatic "ghcjvm/rts/ByteArrayOps" "freeze"
                "(Lghcjvm/rts/ByteArray;)Lghcjvm/rts/ByteArray;"])
        _ -> refuseArityState "[MutableByteArray#, State#]"
  | name `elem` ["sizeofByteArray#", "sizeofMutableByteArray#"] = Just $ do
      _ <- wantRes ["int"]
      case args of
        [carrier] -> do
          ops <- carrierOps carrier
          pure (ops ++ [CCheckCast "ghcjvm/rts/ByteArray"
            , CInvokeStatic "ghcjvm/rts/ByteArrayOps" "sizeof"
                "(Lghcjvm/rts/ByteArray;)J"])
        _ -> refuseArityState "[ByteArray#]"
  | name == "getSizeofMutableByteArray#" = Just $ do
      _ <- wantRes ["int"]
      case args of
        [carrier, stateArg] | primStateToken env stateArg -> do
          ops <- carrierOps carrier
          pure (ops ++ [CCheckCast "ghcjvm/rts/ByteArray"
            , CInvokeStatic "ghcjvm/rts/ByteArrayOps" "sizeof"
                "(Lghcjvm/rts/ByteArray;)J"])
        _ -> refuseArityState "[MutableByteArray#, State#]"
  | otherwise = Nothing
  where
    wantRes want = liftEither (if resReps == want then Right ()
      else Left ("byte-array state primop " ++ name ++ " result reps "
        ++ show resReps ++ ", want " ++ show want))
    refuseArityState wantShape =
      refuseGen ("byte-array state primop " ++ name ++ " arity/state: want "
        ++ wantShape ++ " with the erased state token, saw "
        ++ show (length args) ++ " args")
    carrierOps arg@(MVarArg _) = lowerRArg ctx env arg
    carrierOps _ =
      refuseGen ("byte-array state primop " ++ name
        ++ " carrier must be a variable")
    lowerNew meth arity = do
      _ <- wantRes ["unlifted"]
      case splitAt arity args of
        (sizes, [st]) | length sizes == arity && primStateToken env st -> do
          operands <- mapM (lowerWArg ctx env) sizes
          let desc = "(Lghcjvm/rts/Fiber;" ++ replicate arity 'J' ++ ")Lghcjvm/rts/ByteArray;"
          pure ([CLoadRef 1] ++ concat operands ++
                [CInvokeStatic "ghcjvm/rts/AllocationCharge" meth desc])
        _ -> refuseArityState (if arity == 1 then "[Int#, State#]" else "[Int#, Int#, State#]")

-- | Lower one byte-array word load onto the word lane: carrier in
-- the reference lane, index in the word lane, one typed
-- @ByteArrayOps@ call. The carrier must be a variable (the ANF
-- shape every pinned occurrence takes); anything else, a wrong
-- arity, or a name outside 'byteArrayWordLoadCall' refuses.
lowerByteArrayWordLoad :: MCtx -> LEnv -> String -> [MstgArg] -> GenM [COp]
lowerByteArrayWordLoad ctx env name args =
  case byteArrayWordLoadCall name of
    Nothing -> refuseGen ("unsupported byte-array load " ++ name
      ++ " (narrow pure word family only)")
    Just meth -> case args of
      [baArg, idxArg] -> do
        baOps <- byteArrayCarrierOps ctx env baArg
        idxOps <- lowerWArg ctx env idxArg
        GenM (\st -> Right (baOps ++ [CCheckCast "ghcjvm/rts/ByteArray"] ++ idxOps ++
          [ CInvokeStatic "ghcjvm/rts/ByteArrayOps" meth
              "(Lghcjvm/rts/ByteArray;J)J" ], st))
      _ -> refuseGen ("byte-array load arity " ++ name
        ++ ": want 2, saw " ++ show (length args))
  where
    byteArrayCarrierOps c e arg@(MVarArg _) = lowerRArg c e arg
    byteArrayCarrierOps _ _ _ =
      refuseGen ("byte-array load carrier for " ++ name
        ++ " must be a variable")

-- Note [Addr loads in the production tier]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The family is exactly the @Addr@ load primops below, mirroring the
-- Java compiler families (@OffAddrFamily@, @OffAddr16Family@,
-- @OffAddr32ByteFamily@, @OffAddr64Family@, @WideCharFamily@,
-- @ReadWord8Family@, @IndexCharFamily@) onto the public instance
-- methods of @ghcjvm.rts.Addr@ (Loader guest-allowlisted; no direct
-- FFM here, every profile\/bounds\/span refusal stays in the RTS
-- method). The carrier rides the reference lane with the same
-- @checkcast ghcjvm\/rts\/Addr@ the Java emitters emit, the offset
-- \/index rides the word lane, and the trailing @State#@ of a
-- @read*#@ emits no lane and must be the erased token
-- ('argIsStateToken'):
--
-- * 1-byte byte-offset group -> @readInt8Off(J)B@: @readInt8*@ names
--   sign-extend (@i2l@); @Char#@\/@Word8#@ names zero-extend
--   (the Java @sipush 0xFF; iand; i2l@, spelled on the long lane
--   here: @i2l@ then @& 0xFF@, bit-identical for a byte load).
-- * @indexCharOffAddr#@ -> @readCharOff(J)C@ then @i2l@ (the one
--   STATIC\/read-only-NATIVE NUL-terminator load; a distinct entry
--   from the mutable 1-byte group above, never conflated).
-- * 4-byte element group -> @readWideCharOff(J)J@ (index scaled x4
--   and zero-extended inside the RTS entry): @Int32#@ names
--   re-sign-extend (@l2i\/i2l@); @Word32#@\/@Float#@\/WideChar pass
--   the zero-extended bits through bit-exact.
-- * 4-byte byte-offset @Word8As*@ group -> @readInt32OffAt(J)J@
--   (sign-extending RTS load): @AsInt32#@ re-sign-extends;
--   @AsWord32#@\/@AsWideChar#@\/@AsFloat#@ mask @& 0xFFFFFFFF@.
-- * 2-byte element group -> @readInt16Off(J)J@ (sign-extended RTS
--   load): @Int16#@ passes through; @Word16#@ masks @& 0xFFFF@.
--   The byte-offset @AsInt16#\/AsWord16#@ twins use
--   @readInt16OffAt(J)J@ identically.
-- * 8-byte element group -> @readInt64Off(J)J@ (index scaled x8 in
--   the RTS entry; all five lanes @Int#\/Word#\/Int64#\/Word64#\/
--   Double#@ pass the 64 bits through, Double as raw bits). The
--   byte-offset @Word8As*@ twins use @readInt64OffAt(J)J@.
--
-- Writes and @indexStablePtrOffAddr#@
-- (reference-result pointer-cell loads) and the vector
-- @index*OffAddr#@ forms are deliberately absent: those names
-- return 'Nothing' here. Result reps arrive already void-filtered
-- and are checked strictly against each name's single physical
-- result; carriers are variables (the ANF shape) plus the pinned
-- literal addresses of 'addrLoadCarrier'.

-- | Addr load lowering. 'Nothing' for a name outside the family
-- above; 'Just' of a refusal for a malformed in-family call
-- (arity, result reps, carrier shape, state token); otherwise
-- 'Just' an action leaving a single @long@ on the stack.
-- Note [Symbolic RtsFlags field access]
-- The pinned GHC 9.14 LP64 rts/Flags.h puts TraceFlags at byte
-- 392 of RTS_FLAGS and TraceFlags.user 11 bytes into TRACE_FLAGS.
-- Keep constant address arithmetic symbolic: the hosted runtime
-- owns this flag and has no native RTS_FLAGS object. Only the
-- proven byte read can materialize a value. No pointers into a
-- fabricated native structure can reach memory or a foreign call.
rtsFlagsOffset :: LEnv -> MstgArg -> Maybe Integer
rtsFlagsOffset _ (MLitArg (LabelLit "RtsFlags" "data")) = Just 0
rtsFlagsOffset env (MVarArg v)
  | Just (LRtsFlags n) <- lookup (locKey v) (leLocs env) = Just n
rtsFlagsOffset _ _ = Nothing

lowerAddrLoads :: MCtx -> LEnv -> String -> [MstgArg] -> [String]
               -> Maybe (GenM [COp])
lowerAddrLoads _ env "readWord8OffAddr#" [base, idx, tok] reps
  | Just offset <- rtsFlagsOffset env base = Just $ case idx of
      MLitArg (NumberLit "int" raw) | reps == ["word8"], primStateToken env tok -> do
        delta <- liftEither (wordLitValue "int" raw)
        if offset + delta == 392 + 11
          then pure [CInvokeStatic "ghcjvm/rts/TraceSink" "userTraceFlag" "()Z", CI2L]
          else refuseGen "unsupported RTS flag byte offset"
      _ -> refuseGen "RTS flag read requires constant Int# index, State# and Word8# result"
lowerAddrLoads ctx env name args reps =
  case lookup name addrLoadSpecs of
    Nothing -> Nothing
    Just (stateful, meth, desc, post, wantRep) -> Just $ do
      _ <- liftEither (if reps == [wantRep] then Right ()
        else Left ("addr load result reps " ++ name ++ ": want ["
          ++ wantRep ++ "], saw " ++ show reps))
      let load = loadOps meth desc post
      case args of
        [carrier, idx, st] | stateful -> stateToken st >> load carrier idx
        [carrier, idx] | not stateful -> load carrier idx
        _ -> refuseGen ("addr load arity " ++ name ++ ": want "
          ++ (if stateful then "3" else "2") ++ ", saw " ++ show (length args))
  where
    -- Stateful, Addr method, descriptor, extension instructions, result rep.
    addrLoadSpecs =
      [ ("readInt8OffAddr#", (True, "readInt8Off", "(J)B", [CI2L], "int8"))
      , ("indexInt8OffAddr#", (False, "readInt8Off", "(J)B", [CI2L], "int8"))
      , ("readCharOffAddr#", (True, "readInt8Off", "(J)B", [CI2L, CPushLong 255, CLAnd], "word"))
      , ("readWord8OffAddr#", (True, "readInt8Off", "(J)B", [CI2L, CPushLong 255, CLAnd], "word8"))
      , ("readWord8OffAddrAsChar#", (True, "readInt8Off", "(J)B", [CI2L, CPushLong 255, CLAnd], "word"))
      , ("indexWord8OffAddr#", (False, "readInt8Off", "(J)B", [CI2L, CPushLong 255, CLAnd], "word8"))
      , ("indexWord8OffAddrAsChar#", (False, "readInt8Off", "(J)B", [CI2L, CPushLong 255, CLAnd], "word"))
      , ("indexCharOffAddr#", (False, "readCharOff", "(J)C", [CI2L], "word"))
      , ("readWideCharOffAddr#", (True, "readWideCharOff", "(J)J", [], "word"))
      , ("indexWideCharOffAddr#", (False, "readWideCharOff", "(J)J", [], "word"))
      , ("readInt32OffAddr#", (True, "readWideCharOff", "(J)J", [CL2I, CI2L], "int32"))
      , ("indexInt32OffAddr#", (False, "readWideCharOff", "(J)J", [CL2I, CI2L], "int32"))
      , ("readWord32OffAddr#", (True, "readWideCharOff", "(J)J", [], "word32"))
      , ("indexWord32OffAddr#", (False, "readWideCharOff", "(J)J", [], "word32"))
      , ("readFloatOffAddr#", (True, "readWideCharOff", "(J)J", [], "float"))
      , ("indexFloatOffAddr#", (False, "readWideCharOff", "(J)J", [], "float"))
      , ("readWord8OffAddrAsInt32#", (True, "readInt32OffAt", "(J)J", [CL2I, CI2L], "int32"))
      , ("indexWord8OffAddrAsInt32#", (False, "readInt32OffAt", "(J)J", [CL2I, CI2L], "int32"))
      , ("readWord8OffAddrAsWord32#", (True, "readInt32OffAt", "(J)J", [CPushLong 4294967295, CLAnd], "word32"))
      , ("indexWord8OffAddrAsWord32#", (False, "readInt32OffAt", "(J)J", [CPushLong 4294967295, CLAnd], "word32"))
      , ("readWord8OffAddrAsWideChar#", (True, "readInt32OffAt", "(J)J", [CPushLong 4294967295, CLAnd], "word"))
      , ("indexWord8OffAddrAsWideChar#", (False, "readInt32OffAt", "(J)J", [CPushLong 4294967295, CLAnd], "word"))
      , ("readWord8OffAddrAsFloat#", (True, "readInt32OffAt", "(J)J", [CPushLong 4294967295, CLAnd], "float"))
      , ("indexWord8OffAddrAsFloat#", (False, "readInt32OffAt", "(J)J", [CPushLong 4294967295, CLAnd], "float"))
      , ("readInt16OffAddr#", (True, "readInt16Off", "(J)J", [], "int16"))
      , ("indexInt16OffAddr#", (False, "readInt16Off", "(J)J", [], "int16"))
      , ("readWord16OffAddr#", (True, "readInt16Off", "(J)J", [CPushLong 65535, CLAnd], "word16"))
      , ("indexWord16OffAddr#", (False, "readInt16Off", "(J)J", [CPushLong 65535, CLAnd], "word16"))
      , ("readWord8OffAddrAsInt16#", (True, "readInt16OffAt", "(J)J", [], "int16"))
      , ("indexWord8OffAddrAsInt16#", (False, "readInt16OffAt", "(J)J", [], "int16"))
      , ("readWord8OffAddrAsWord16#", (True, "readInt16OffAt", "(J)J", [CPushLong 65535, CLAnd], "word16"))
      , ("indexWord8OffAddrAsWord16#", (False, "readInt16OffAt", "(J)J", [CPushLong 65535, CLAnd], "word16"))
      , ("readIntOffAddr#", (True, "readInt64Off", "(J)J", [], "int"))
      , ("indexIntOffAddr#", (False, "readInt64Off", "(J)J", [], "int"))
      , ("readWordOffAddr#", (True, "readInt64Off", "(J)J", [], "word"))
      , ("indexWordOffAddr#", (False, "readInt64Off", "(J)J", [], "word"))
      , ("readInt64OffAddr#", (True, "readInt64Off", "(J)J", [], "int64"))
      , ("indexInt64OffAddr#", (False, "readInt64Off", "(J)J", [], "int64"))
      , ("readWord64OffAddr#", (True, "readInt64Off", "(J)J", [], "word64"))
      , ("indexWord64OffAddr#", (False, "readInt64Off", "(J)J", [], "word64"))
      , ("readDoubleOffAddr#", (True, "readInt64Off", "(J)J", [], "double"))
      , ("indexDoubleOffAddr#", (False, "readInt64Off", "(J)J", [], "double"))
      , ("readWord8OffAddrAsInt#", (True, "readInt64OffAt", "(J)J", [], "int"))
      , ("indexWord8OffAddrAsInt#", (False, "readInt64OffAt", "(J)J", [], "int"))
      , ("readWord8OffAddrAsWord#", (True, "readInt64OffAt", "(J)J", [], "word"))
      , ("indexWord8OffAddrAsWord#", (False, "readInt64OffAt", "(J)J", [], "word"))
      , ("readWord8OffAddrAsInt64#", (True, "readInt64OffAt", "(J)J", [], "int64"))
      , ("indexWord8OffAddrAsInt64#", (False, "readInt64OffAt", "(J)J", [], "int64"))
      , ("readWord8OffAddrAsWord64#", (True, "readInt64OffAt", "(J)J", [], "word64"))
      , ("indexWord8OffAddrAsWord64#", (False, "readInt64OffAt", "(J)J", [], "word64"))
      , ("readWord8OffAddrAsDouble#", (True, "readInt64OffAt", "(J)J", [], "double"))
      , ("indexWord8OffAddrAsDouble#", (False, "readInt64OffAt", "(J)J", [], "double"))
      , ("readAddrOffAddr#", (True, "readAddrOff", "(J)Lghcjvm/rts/Addr;", [], "addr"))
      , ("indexAddrOffAddr#", (False, "readAddrOff", "(J)Lghcjvm/rts/Addr;", [], "addr"))
      ]
    stateToken arg0
      | primStateToken env arg0 = pure ()
      | otherwise = refuseGen ("addr load state token for " ++ name
          ++ " is not the erased State# token")
    loadOps meth desc post carrier idx = do
      carrierOps <- addrLoadCarrier carrier
      idxOps <- lowerWArg ctx env idx
      pure (carrierOps ++ [CCheckCast "ghcjvm/rts/Addr"] ++ idxOps
          ++ [CInvokeVirtual "ghcjvm/rts/Addr" meth desc] ++ post)
    -- One @Addr#@ carrier: a variable on the reference lane, or a
    -- pinned literal address with exact production semantics --
    -- never a fabricated native address. The
    -- @enabled_capabilities@ data label (the pinned-corpus carrier
    -- of @readWord32OffAddr#@ in @getNumCapabilities1@ and
    -- @ioManagerCapabilitiesChanged2@) is the calling fiber's
    -- scheduler cell: @CLoadRef 1@ (the running fiber, the
    -- @aload(1)@ of the Java @Codegen.loadLabelLiteral@ row) into
    -- @Scheduler.enabledCapabilitiesOf@, whose read-only 4-byte
    -- cell the @Addr@ load entry itself bounds-checks; no offset
    -- is special-cased here. @NullAddrLit@ rides 'lowerRArg'
    -- (@Addr.nullAddr@), as in 'lowerAddrMath''s operand lane, and
    -- a @StringLit@ rides its planned @$lit@ @addr@ slot when one
    -- exists ('lowerLitTail' row), refusing fail-closed when
    -- none does. Every other literal carrier refuses here --
    -- numeric literals never box into an @Addr@, and no other
    -- data label is constructed.
    addrLoadCarrier :: MstgArg -> GenM [COp]
    addrLoadCarrier carrier = case carrier of
      MVarArg _ -> lowerRArg ctx env carrier
      MLitArg NullAddrLit -> lowerRArg ctx env carrier
      MLitArg (LabelLit "enabled_capabilities" "data") ->
        GenM (\st -> Right
          ( [ CLoadRef 1
            , CInvokeStatic "ghcjvm/rts/Scheduler" "enabledCapabilitiesOf"
                "(Lghcjvm/rts/Fiber;)Lghcjvm/rts/Addr;" ]
          , st))
      MLitArg (StringLit bytes) ->
        case lookupStaticSlot ctx (stringLitIdent ctx bytes) of
          Just slot | ssKind slot == SlotAddr ->
            staticSlotLoad ctx (stringLitIdent ctx bytes)
          _ -> refuseGen ("addr load carrier for " ++ name
            ++ " string literal has no planned $lit addr slot ("
            ++ closureCoverage ++ ")")
      -- See Note [Pinned bytestring data loads].
      MLitArg lit | pinnedDataLoad name lit -> pinnedDataSlotLoad ctx lit
      _ -> refuseGen ("addr load carrier for " ++ name
        ++ " must be a variable or a pinned literal address ("
        ++ closureCoverage ++ ")")

-- Note [Extra byte-array element primops in the production tier]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The family is exactly the not-yet-lowered rows of the Java
-- compiler's @ByteArrayFamily@ @INDEX_PAIRS@ \/ @WRITE_ROWS@ tables
-- for the @Int@ \/ @Char@ \/ @Word16@ \/ @Int32@ \/ @Word32@ element
-- widths, their @Word8ArrayAs*@ byte-offset twins at those widths,
-- and the stateful @Word8ArrayAsWord@ pair, mirroring the typed
-- @ghcjvm.rts.ByteArrayOps@ overloads (@ByteArrayFamily.baIndex@ \/
-- @baWrite@: carrier, @checkcast ghcjvm\/rts\/ByteArray@, index,
-- value, @invokestatic@; no scaling, masking, casting or bounds
-- logic here -- the RTS entry owns all of it):
--
-- * Element-indexed (@elem@ scaling inside the RTS entry):
--   @readIntArray#@ \/ @indexIntArray#@ -> @indexInt@ (delegates to
--   the 8-byte @indexInt64@ lane, @["int"]@); @readCharArray#@ \/
--   @indexCharArray#@ -> @indexChar@ (the 1-byte Latin-1 lane via
--   @indexWord8@, zero-extended, @["word"]@); @readWord16Array#@ \/
--   @indexWord16Array#@ -> @indexWord16@ (@readInt16(elem(i,2)) &
--   0xffff@, @["word16"]@); @readInt32Array#@ \/ @indexInt32Array#@
--   -> @indexInt32@ (@readInt32(elem(i,4))@, sign-extended by the
--   read itself, @["int32"]@); @readWord32Array#@ \/
--   @indexWord32Array#@ -> @indexWord32@ (@readInt32(elem(i,4)) &
--   0xffffffff@, @["word32"]@).
-- * Byte-offset @As*@ twins (@checkSize(off)@ inside the entry, the
--   second operand is a byte offset, never an element index):
--   @*Word8ArrayAsWord16#@ -> @asWord16@ \/ @writeAsWord16@
--   (@["word16"]@), @*Word8ArrayAsInt32#@ -> @asInt32@ \/@writeAsInt32@
--   (@["int32"]@), @*Word8ArrayAsWord32#@ -> @asWord32@ \/@writeAsWord32@
--   (@["word32"]@), and the 8-byte @readWord8ArrayAsWord#@ ->
--   @asWord@ (delegates to @asWord64@, @["word"]@) with
--   @writeWord8ArrayAsWord#@ -> @writeAsWord@ (@[]@).
-- * Writes: @writeIntArray#@ -> @writeInt@, @writeCharArray#@ ->
--   @writeChar@, @writeWord16Array#@ -> @writeWord16@,
--   @writeInt32Array#@ -> @writeInt32@, @writeWord32Array#@ ->
--   @writeWord32@ (each narrowing the value inside the RTS entry).
-- * Remaining scalar element widths (slot byteext42; same raw
--   word-lane shape, no @Word8ArrayAs*@ rows): @indexInt8Array#@ ->
--   @indexInt8@ (@readInt8(checkSize(i))@ sign-extended, @["int8"]@;
--   the stateful @readInt8Array#@ \\/ @writeInt8Array#@ twins stay
--   with 'lowerStateByteWrites' and are not duplicated here);
--   @readInt16Array#@ \\/ @indexInt16Array#@ -> @indexInt16@
--   (@readInt16(elem(i,2))@, @["int16"]@) with @writeInt16Array#@ ->
--   @writeInt16@; @readInt64Array#@ \\/ @indexInt64Array#@ ->
--   @indexInt64@ (@readInt64(elem(i,8))@, @["int64"]@) with
--   @writeInt64Array#@ -> @writeInt64@; @readWord64Array#@ \\/
--   @indexWord64Array#@ -> @indexWord64@ (@readInt64(elem(i,8))@,
--   @["word64"]@) with @writeWord64Array#@ -> @writeWord64@;
--   @readWideCharArray#@ \\/ @indexWideCharArray#@ ->
--   @indexWideChar@ (delegates to the 4-byte @indexWord32@ lane,
--   @["word"]@) with @writeWideCharArray#@ -> @writeWideChar@;
--   @readFloatArray#@ \\/ @indexFloatArray#@ -> @indexFloatBits@
--   (@floatToRawIntBits(readFloat(elem(i,4))) & 0xffffffff@, the raw
--   bits on the long lane, @["float"]@) with @writeFloatArray#@ ->
--   @writeFloatBits@; @readDoubleArray#@ \\/ @indexDoubleArray#@ ->
--   @indexDoubleBits@ (@doubleToRawLongBits(readDouble(elem(i,8)))@,
--   @["double"]@) with @writeDoubleArray#@ -> @writeDoubleBits@.
--   Every entry takes @(ByteArray,long)long@ or
--   @(ByteArray,long,long)void@ exactly; element scaling, masking,
--   sign extension and bounds all stay inside the RTS entry.
--
-- Pinned-corpus occurrences (@demo-bootlib\/docs@): @readIntArray#@,
-- @writeIntArray#@, @writeCharArray#@, @writeWord8ArrayAsWord#@ and
-- @indexIntArray#@; the remaining rows are the identical Java
-- @Primops@ spec \/ @ByteArrayFamily@ emitter shapes at the same
-- widths. Deliberately absent: the pure names already owned by
-- 'byteArrayWordLoadCall' (@indexWord8ArrayAsWord#@ above all -- no
-- second entry is emitted for it here), the names already owned by
-- 'lowerStateByteWrites' (@byteWriteSpecs@, including the stateful
-- @Int8@ pair above), and every @Char@-as, @Int@-as or
-- @Float@\/@Double@-as width: those names return 'Nothing' here and
-- refuse fail-closed at the call site, never approximated. Result
-- reps arrive already void-filtered and are checked strictly
-- against the table below; the trailing @State#@ of a stateful form
-- emits no lane and must be the erased token ('primStateToken');
-- carriers must be variables (the ANF shape every pinned occurrence
-- takes) and index\/offset\/value operands ride the word lane
-- ('lowerWArg').

-- | Lower one extra byte-array element primop. The name is the bare
-- primop spelling; 'Nothing' means the name is outside the family
-- above. On success the instructions leave a single @long@ for a
-- pure\/stateful read or an empty stack for a state-only write.
lowerByteExtra :: MCtx -> LEnv -> String -> [MstgArg] -> [String]
               -> Maybe (GenM [COp])
lowerByteExtra ctx env name args resReps =
  case lookup name byteExtraSpecs of
    Nothing -> Nothing
    Just (meth, wantArity, wantReps) -> Just $ do
      _ <- liftEither (if resReps == wantReps then Right ()
        else Left ("byte-extra primop result reps " ++ name ++ ": want "
          ++ show wantReps ++ ", saw " ++ show resReps))
      _ <- liftEither (if length args == wantArity then Right ()
        else Left ("byte-extra primop arity " ++ name ++ ": want "
          ++ show wantArity ++ ", saw " ++ show (length args)))
      let desc = if wantArity == 4
            then "(Lghcjvm/rts/ByteArray;JJ)V"
            else "(Lghcjvm/rts/ByteArray;J)J"
          callOps = [CInvokeStatic "ghcjvm/rts/ByteArrayOps" meth desc]
      case (wantArity, args) of
        (2, [ba, idx]) -> do
          baOps <- carrierOps ba
          idxOps <- lowerWArg ctx env idx
          pure (baOps ++ castOps ++ idxOps ++ callOps)
        (3, [ba, idx, st]) | primStateToken env st -> do
          baOps <- carrierOps ba
          idxOps <- lowerWArg ctx env idx
          pure (baOps ++ castOps ++ idxOps ++ callOps)
        (4, [ba, idx, val, st]) | primStateToken env st -> do
          baOps <- carrierOps ba
          idxOps <- lowerWArg ctx env idx
          valOps <- lowerWArg ctx env val
          pure (baOps ++ castOps ++ idxOps ++ valOps ++ callOps)
        _ -> refuseGen ("byte-extra primop " ++ name
          ++ " arity/state: want " ++ show wantArity
          ++ " args with the erased state token where shown, saw "
          ++ show (length args) ++ " args")
  where
    -- (ByteArrayOps entry, physical arity, exact void-filtered reps).
    byteExtraSpecs =
      [ ("readIntArray#", ("indexInt", 3, ["int"]))
      , ("readCharArray#", ("indexChar", 3, ["word"]))
      , ("readWord16Array#", ("indexWord16", 3, ["word16"]))
      , ("readInt32Array#", ("indexInt32", 3, ["int32"]))
      , ("readWord32Array#", ("indexWord32", 3, ["word32"]))
      , ("readWord8ArrayAsWord#", ("asWord", 3, ["word"]))
      , ("readWord8ArrayAsWord16#", ("asWord16", 3, ["word16"]))
      , ("readWord8ArrayAsInt32#", ("asInt32", 3, ["int32"]))
      , ("readWord8ArrayAsWord32#", ("asWord32", 3, ["word32"]))
      , ("writeIntArray#", ("writeInt", 4, []))
      , ("writeCharArray#", ("writeChar", 4, []))
      , ("writeWord16Array#", ("writeWord16", 4, []))
      , ("writeInt32Array#", ("writeInt32", 4, []))
      , ("writeWord32Array#", ("writeWord32", 4, []))
      , ("writeWord8ArrayAsWord#", ("writeAsWord", 4, []))
      , ("writeWord8ArrayAsWord16#", ("writeAsWord16", 4, []))
      , ("writeWord8ArrayAsInt32#", ("writeAsInt32", 4, []))
      , ("writeWord8ArrayAsWord32#", ("writeAsWord32", 4, []))
      , ("indexIntArray#", ("indexInt", 2, ["int"]))
      , ("indexCharArray#", ("indexChar", 2, ["word"]))
      , ("indexWord16Array#", ("indexWord16", 2, ["word16"]))
      , ("indexInt32Array#", ("indexInt32", 2, ["int32"]))
      , ("indexWord32Array#", ("indexWord32", 2, ["word32"]))
      , ("indexWord8ArrayAsWord16#", ("asWord16", 2, ["word16"]))
      , ("indexWord8ArrayAsInt32#", ("asInt32", 2, ["int32"]))
      , ("indexWord8ArrayAsWord32#", ("asWord32", 2, ["word32"]))
      , ("indexInt8Array#", ("indexInt8", 2, ["int8"]))
      , ("readInt16Array#", ("indexInt16", 3, ["int16"]))
      , ("readInt64Array#", ("indexInt64", 3, ["int64"]))
      , ("readWord64Array#", ("indexWord64", 3, ["word64"]))
      , ("readWideCharArray#", ("indexWideChar", 3, ["word"]))
      , ("readFloatArray#", ("indexFloatBits", 3, ["float"]))
      , ("readDoubleArray#", ("indexDoubleBits", 3, ["double"]))
      , ("writeInt16Array#", ("writeInt16", 4, []))
      , ("writeInt64Array#", ("writeInt64", 4, []))
      , ("writeWord64Array#", ("writeWord64", 4, []))
      , ("writeWideCharArray#", ("writeWideChar", 4, []))
      , ("writeFloatArray#", ("writeFloatBits", 4, []))
      , ("writeDoubleArray#", ("writeDoubleBits", 4, []))
      , ("indexInt16Array#", ("indexInt16", 2, ["int16"]))
      , ("indexInt64Array#", ("indexInt64", 2, ["int64"]))
      , ("indexWord64Array#", ("indexWord64", 2, ["word64"]))
      , ("indexWideCharArray#", ("indexWideChar", 2, ["word"]))
      , ("indexFloatArray#", ("indexFloatBits", 2, ["float"]))
      , ("indexDoubleArray#", ("indexDoubleBits", 2, ["double"]))
      ]
    castOps = [CCheckCast "ghcjvm/rts/ByteArray"]
    carrierOps arg0 = case arg0 of
      MVarArg _ -> lowerRArg ctx env arg0
      _ -> refuseGen ("byte-extra primop carrier for " ++ name
        ++ " must be a variable")

-- Note [Stateful byte-array primops in the production tier]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The family is exactly the stateful 'ByteArrayOps' primops assigned
-- here, mirroring @ByteArrayFamily@ in @jvm\/compiler@ (the @baIndex@
-- and @baWrite@ shared shapes plus the @copy@ / @set@ bulk shapes)
-- onto the typed @ByteArray@ overloads in
-- @ghcjvm.rts.ByteArrayOps@ (every carrier @checkcast
-- ghcjvm\/rts\/ByteArray@ first, exactly as
-- 'lowerByteArrayWordLoad' does for the pure forms):
--
-- * @readWordArray#@ -> @indexWord(ByteArray,long)long@,
--   @readWord8Array#@ -> @indexWord8(ByteArray,long)long@ and
--   @readInt8Array#@ -> @indexInt8(ByteArray,long)long@: the narrow
--   8-bit signedness split lives in the RTS entry, never here
--   (@indexWord8@ masks @& 0xff@ after the unsigned read;
--   @indexInt8@ sign-extends the signed byte), so the three names
--   must never share one entry.
-- * @writeWordArray#@ -> @writeWord(ByteArray,long,long)void@,
--   @writeWord8Array#@ -> @writeWord8(ByteArray,long,long)void@ and
--   @writeInt8Array#@ -> @writeInt8(ByteArray,long,long)void@ (the
--   RTS entries narrow the value to a byte themselves).
-- * @copyByteArray#@ \/ @copyMutableByteArray#@ ->
--   @copy(ByteArray,long,ByteArray,long,long)void@ (one memmove
--   entry; overlap handling is the RTS method's own).
-- * @setByteArray#@ ->
--   @set(ByteArray,long,long,long)void@.
--
-- @copy@ \/ @set@ replicate @ByteArrayFamily@'s W191-03 zero-length
-- skip exactly: the length is tested against zero first and the
-- call is bypassed for an empty range, so an empty range never
-- traps in the RTS validators; a non-empty range reaches the RTS
-- entry unchanged, which owns every bounds refusal.
--
-- Pure @index*#@ forms are deliberately absent (see
-- 'lowerByteArrayWordLoad'), as are @copyMutableByteArrayNonOverlapping#@,
-- the @readIntArray#@ \/ @writeIntArray#@ twins, and every wider or
-- @As*@ form: those names return 'Nothing' here and refuse
-- fail-closed at the call site, never approximated. The trailing
-- @State#@ argument emits no lane and must be the erased state
-- token ('primStateToken'); carriers must be variables (the ANF
-- shape every pinned occurrence takes). Integrator-owned call
-- sites check the result reps they pass here strictly.

-- | Stateful byte-array primop lowering. 'Nothing' for a name
-- outside the family above; 'Just' of a refusal for a malformed
-- in-family call (arity, result reps, carrier shape, state token);
-- otherwise 'Just' an action leaving one @long@ for a read or an
-- empty stack for a state-only write\/copy\/set.
lowerStateByteWrites :: MCtx -> LEnv -> String -> [MstgArg] -> [String]
                     -> Maybe (GenM [COp])
lowerStateByteWrites ctx env name args reps =
  case lookup name byteWriteSpecs of
    Nothing -> Nothing
    Just (_, _, want, wantReps) -> Just $ do
      _ <- liftEither (if repsOk then Right ()
        else Left ("state byte-array result reps " ++ name ++ ": want "
          ++ show wantReps ++ ", saw " ++ show reps))
      _ <- liftEither (if length args == want then Right ()
        else Left ("state byte-array arity " ++ name ++ ": want "
          ++ show want ++ ", saw " ++ show (length args)))
      case name of
        "setByteArray#" -> case args of
          [ba, off, lenArg, val, st] -> do
            _ <- stateToken st
            lenOps <- lowerWArg ctx env lenArg
            lenSlot <- freshSlot SLong
            lDone <- freshLabel "baset"
            baOps <- carrierOps ba
            offOps <- lowerWArg ctx env off
            valOps <- lowerWArg ctx env val
            pure (lenOps ++ [CStoreLong lenSlot, CLoadLong lenSlot,
                    CPushLong 0, CLCmp, CIfEq lDone]
                  ++ baOps ++ castOps ++ offOps ++ [CLoadLong lenSlot]
                  ++ valOps ++ callOps ++ [CLabel lDone])
          _ -> arityRefusal
        "copyByteArray#" -> copyCall args
        "copyMutableByteArray#" -> copyCall args
        "readWordArray#" -> readCall args
        "readWord8Array#" -> readCall args
        "readInt8Array#" -> readCall args
        "writeWordArray#" -> writeCall args
        "writeWord8Array#" -> writeCall args
        "writeInt8Array#" -> writeCall args
        _ -> refuseGen ("state byte-array primop outside family " ++ name)
  where
    byteWriteSpecs =
      [ ("setByteArray#", ("set", "(Lghcjvm/rts/ByteArray;JJJ)V", 5, []))
      , ("readWordArray#", ("indexWord", "(Lghcjvm/rts/ByteArray;J)J", 3, ["word"]))
      , ("readWord8Array#", ("indexWord8", "(Lghcjvm/rts/ByteArray;J)J", 3, ["word8"]))
      , ("readInt8Array#", ("indexInt8", "(Lghcjvm/rts/ByteArray;J)J", 3, ["int8"]))
      , ("writeWordArray#", ("writeWord", "(Lghcjvm/rts/ByteArray;JJ)V", 4, []))
      , ("writeWord8Array#", ("writeWord8", "(Lghcjvm/rts/ByteArray;JJ)V", 4, []))
      , ("writeInt8Array#", ("writeInt8", "(Lghcjvm/rts/ByteArray;JJ)V", 4, []))
      , ("copyByteArray#", ("copy", "(Lghcjvm/rts/ByteArray;JLghcjvm/rts/ByteArray;JJ)V", 6, []))
      , ("copyMutableByteArray#", ("copy", "(Lghcjvm/rts/ByteArray;JLghcjvm/rts/ByteArray;JJ)V", 6, []))
      ]
    repsOk = reps == wantRepsOf name
    wantRepsOf n = case lookup n byteWriteSpecs of
      Just (_, _, _, wr) -> wr
      Nothing -> []
    arityRefusal = refuseGen ("state byte-array arity " ++ name
      ++ ": want " ++ show (wantOf name) ++ ", saw " ++ show (length args))
    wantOf n = case lookup n byteWriteSpecs of
      Just (_, _, w, _) -> w
      Nothing -> length args
    castOps = [CCheckCast "ghcjvm/rts/ByteArray"]
    callOps = [CInvokeStatic "ghcjvm/rts/ByteArrayOps" methOf descOf]
    methOf = case lookup name byteWriteSpecs of
      Just (m, _, _, _) -> m
      Nothing -> ""
    descOf = case lookup name byteWriteSpecs of
      Just (_, d, _, _) -> d
      Nothing -> ""
    carrierOps arg0 = case arg0 of
      MVarArg _ -> lowerRArg ctx env arg0
      _ -> refuseGen ("state byte-array carrier for " ++ name
        ++ " must be a variable")
    stateToken arg0
      | primStateToken env arg0 = pure ()
      | otherwise = refuseGen ("state byte-array state token for "
          ++ name ++ " is not the erased State# token")
    readCall actual = case actual of
      [ba, idx, st] -> do
        _ <- stateToken st
        baOps <- carrierOps ba
        idxOps <- lowerWArg ctx env idx
        pure (baOps ++ castOps ++ idxOps ++ callOps)
      _ -> arityRefusal
    writeCall actual = case actual of
      [ba, idx, val, st] -> do
        _ <- stateToken st
        baOps <- carrierOps ba
        idxOps <- lowerWArg ctx env idx
        valOps <- lowerWArg ctx env val
        pure (baOps ++ castOps ++ idxOps ++ valOps ++ callOps)
      _ -> arityRefusal
    copyCall actual = case actual of
      [src, srcOff, dst, dstOff, lenArg, st] -> do
        _ <- stateToken st
        lenOps <- lowerWArg ctx env lenArg
        lenSlot <- freshSlot SLong
        lDone <- freshLabel "bacopy"
        srcOps <- carrierOps src
        srcOffOps <- lowerWArg ctx env srcOff
        dstOps <- carrierOps dst
        dstOffOps <- lowerWArg ctx env dstOff
        pure (lenOps ++ [CStoreLong lenSlot, CLoadLong lenSlot,
                CPushLong 0, CLCmp, CIfEq lDone]
              ++ srcOps ++ castOps ++ srcOffOps
              ++ dstOps ++ castOps ++ dstOffOps ++ [CLoadLong lenSlot]
              ++ callOps ++ [CLabel lDone])
      _ -> arityRefusal

-- Note [compareByteArrays# in the production tier]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The family is the single pure row @compareByteArrays#@
-- (@[ByteArray#\/MutableByteArray#, Int#, ByteArray#\/
-- MutableByteArray#, Int#, Int#] -> Int#@; @Primops@ spec arity 5,
-- result arity 1, no @State#@ lane) of the Java compiler's
-- @ByteArrayFamily@ @checked@ emitter and the direct worker's
-- @compareByteArrays#@ case, onto the typed frozen RTS entry
-- @ghcjvm.rts.ByteArrayOps.compare(ByteArray,long,ByteArray,long,long)long@
-- (@MT_BAJBAJJ_J@ in both Java emitters): each carrier is a variable
-- (the ANF shape) behind its @checkcast ghcjvm\/rts\/ByteArray@, the
-- two offsets and the size ride the word lane ('lowerWArg'), and the
-- @long@ verdict stays on the stack as the single @int@ lane. The
-- RTS entry owns every refusal, in its frozen order (@asBA@ carrier,
-- @checkSize@ first offset, @asBA@ carrier, @checkSize@ second
-- offset, @checkSize@ size; @ByteArray.compare@ then range-checks
-- both spans before its @n == 0@ verdict), so no bounds logic,
-- scaling or conversion is emitted here. There is deliberately no
-- zero-length bypass (unlike @ByteArrayFamily@'s w272-s4c empty-range
-- shortcut and the @copy@ rows' skip below): an empty range still
-- reaches the entry and validates both carriers, offsets and size
-- exactly as the RTS @D-122@ checked path prescribes.
--
-- Pinned-corpus occurrences (@closure41@, every one declared
-- @result_reps int@): @Data.Array.Byte@ (8), @Data.ByteString.Short.Internal@
-- (28), @Data.Text@ (17) and its @Array@ \/ @Internal@ \/ @Lazy@
-- family, @GHC.Internal.PrimopWrappers@ (1) and
-- @System.Directory.Internal.*@ \/ @OsPath@. Result reps arrive
-- already void-filtered and must be exactly @["int"]@.

-- | Lower @compareByteArrays#@. The name is the bare primop spelling;
-- 'Nothing' means the name is outside the family above. On success
-- the instructions leave a single @long@ for the @int@ result.
lowerByteCompare :: MCtx -> LEnv -> String -> [MstgArg] -> [String]
                 -> Maybe (GenM [COp])
lowerByteCompare ctx env name args resReps
  | name /= "compareByteArrays#" = Nothing
  | otherwise = Just $ do
      _ <- wantRes
      _ <- wantArity
      case args of
        [a, aOff, b, bOff, n] -> do
          aOps <- refOps a
          aOffOps <- lowerWArg ctx env aOff
          bOps <- refOps b
          bOffOps <- lowerWArg ctx env bOff
          nOps <- lowerWArg ctx env n
          pure (aOps ++ castOps ++ aOffOps ++ bOps ++ castOps
                ++ bOffOps ++ nOps
                ++ [CInvokeStatic "ghcjvm/rts/ByteArrayOps" "compare"
                      "(Lghcjvm/rts/ByteArray;JLghcjvm/rts/ByteArray;JJ)J"])
        _ -> refuseGen ("byte-compare primop " ++ name
          ++ " arity: want 5 [ByteArray#, Int#, ByteArray#, Int#, Int#], saw "
          ++ show (length args) ++ " args")
  where
    castOps = [CCheckCast "ghcjvm/rts/ByteArray"]
    wantRes = liftEither (if resReps == ["int"] then Right ()
      else Left ("byte-compare primop " ++ name ++ " result reps "
        ++ show resReps ++ ", want [\"int\"]"))
    wantArity = liftEither (if length args == 5 then Right ()
      else Left ("byte-compare primop " ++ name ++ " arity: want 5 "
        ++ "[ByteArray#, Int#, ByteArray#, Int#, Int#], saw "
        ++ show (length args)))
    refOps arg@(MVarArg _) = lowerRArg ctx env arg
    refOps _ = refuseGen ("byte-compare primop " ++ name
      ++ " reference operand must be a variable")

-- Note [Bulk addr\\/byte-array copies in the production tier]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The family is exactly the not-yet-lowered bulk @copy@ rows of the
-- Java compiler (@AddrCopyFamily@, @ByteArrayAddrCopyFamily@ and the
-- @copy@ triple of @ByteArrayFamily@ in @jvm\\/compiler@), onto their
-- frozen RTS entries (no new RTS entry, no allocation charge):
--
-- * @copyAddrToAddr#@ (@[Addr#, Addr#, Int#, State#] -> (State#)@)
--   -> @ghcjvm.rts.AddrCopyOps.copy(Object,Object,long)void@ and
--   @copyAddrToAddrNonOverlapping#@ (same shape)
--   -> @AddrCopyOps.copyNonOverlapping(Object,Object,long)void@:
--   both rows share @copyImpl@ in the RTS, which validates both
--   spans before any write and transfers with @MemorySegment.copy@
--   memmove semantics, so overlapping same-or-aliased-owner copies
--   land correctly on both rows; the non-overlapping row's
--   disjoint-spans promise stays an unchecked caller-side contract
--   exactly as in @AddrCopyFamily@. STATIC sources (incl. the NUL
--   terminator) are lawful, PURE sources and destinations and
--   closed\\/overrun spans refuse inside the RTS entry.
-- * @copyAddrToByteArray#
--   (@[Addr#, MutableByteArray#, Int#, Int#, State#] -> (State#)@)
--   -> @ghcjvm.rts.ByteArrayAddrCopyOps.fromAddr(Object,Object,long,long)void@.
-- * @copyByteArrayToAddr#@ \\/ @copyMutableByteArrayToAddr#
--   (@[ByteArray#\\/MutableByteArray#, Int#, Addr#, Int#, State#]
--   -> (State#)@)
--   -> @ByteArrayAddrCopyOps.toAddr(Object,long,Object,long)void@:
--   both spans are validated before any mutation in the RTS entry
--   (destination-bounds and frozen-mutability refusals included);
--   no copy or conversion is emitted here.
-- * @copyMutableByteArrayNonOverlapping#
--   (@[ByteArray#\\/MutableByteArray#, Int#, MutableByteArray#,
--   Int#, Int#, State#] -> (State#)@)
--   -> @ghcjvm.rts.ByteArrayOps.copy(ByteArray,long,ByteArray,long,long)void@,
--   the one memmove entry the @ByteArrayFamily@ copy triple shares.
--
-- @copyByteArray#@ \\/ @copyMutableByteArray#@ are deliberately
-- absent: 'lowerStateByteWrites' already owns them with the identical
-- call and zero-length skip, and this helper must not shadow it.
--
-- Zero length: the @ByteArrayFamily@ copy emitter (and
-- 'lowerStateByteWrites' for its two rows) tests the length against
-- zero first and bypasses the call for an empty range, so an empty
-- range never traps in the RTS validators; the non-overlapping row
-- above replicates that skip exactly (length staged in a fresh long
-- slot, @lcmp@\\/branch over the call). The 'AddrCopyFamily' and
-- @ByteArrayAddrCopyFamily@ emitters deliberately do the opposite
-- (D-141): their entries validate carrier profiles and spans even
-- for zero length (end-exact accepted, past-end refused), so those
-- rows emit the direct call with no skip, exactly as registered.
--
-- Reference lanes pass as @Object@ locals with no @checkcast@ on
-- the 'AddrCopyOps' \\/ @ByteArrayAddrCopyOps@ rows (the callee takes
-- @Object@), while the @ByteArrayOps.copy@ row keeps the
-- @checkcast ghcjvm\\/rts\\/ByteArray@ pair of the Java copy emitter.
-- Every row is state-only: result reps arrive already void-filtered
-- and must be exactly @[]@ (the empty stack), the trailing @State#@
-- emits no lane and must be the erased token ('primStateToken'),
-- reference operands must be variables (the ANF shape), and
-- offset\\/length operands ride the word lane ('lowerWArg'). PURE
-- and native-profile decisions stay inside the RTS entries; these
-- primops carry no STM or control effect in any emitter.
--
-- Literal addresses are admitted in @Addr#@ positions only
-- ('addrOps' below), never by widening the ByteArray lanes to
-- 'lowerRArg': the @nullAddr#@ literal rides its pinned
-- @Addr.nullAddr@ call (the zero-length pure-token probe of
-- @ByteArrayAddrCopyOps.fromAddr@), and a @StringLit@ or pinned
-- read-only data literal rides its declared @$lit@ @addr@ slot
-- load ('staticSlotLoad' / 'pinnedDataSlotLoad'), refusing
-- fail-closed when no @SlotAddr@ slot is planned. Every other
-- literal in an address position refuses: numeric literals would
-- box to the wrong carrier, and no other data label is
-- constructed here. The pinned-corpus carrier is the
-- @null-addr@ source of @copyAddrToByteArray#@ in
-- @Data.Binary.Class.$fBinaryShortByteString3@ (the same shape in
-- @Data.Text.Encoding@): a zero-length copy from the null address
-- into a fresh mutable byte array.
--
-- Pinned-corpus occurrences (@demo-bootlib\\/docs@, probe16):
-- @copyAddrToAddrNonOverlapping#@ (@Foreign.Marshal.Array@,
-- @Foreign.Marshal.Utils@), @copyAddrToAddr#@
-- (@Foreign.Marshal.Array@, @Foreign.Marshal.Utils@) and
-- @copyAddrToByteArray#@ (@Show@, @Unicode.Bits@), every one declared
-- @result_reps []@ over the shapes above.

-- | Lower one bulk addr\\/byte-array copy primop. The name is the bare
-- primop spelling; 'Nothing' means the name is outside the family
-- above. On success the instructions leave an empty stack.
lowerByteTransfers :: MCtx -> LEnv -> String -> [MstgArg] -> [String]
                   -> Maybe (GenM [COp])
lowerByteTransfers ctx env name args resReps
  | name `elem` addrAddrNames = Just $ do
      _ <- wantRes
      _ <- wantArity 4 "[Addr#, Addr#, Int#, State#]"
      case args of
        [src, dst, lenArg, st] | primStateToken env st -> do
          srcOps <- addrOps src
          dstOps <- addrOps dst
          lenOps <- lowerWArg ctx env lenArg
          pure (srcOps ++ dstOps ++ lenOps ++
            [CInvokeStatic "ghcjvm/rts/AddrCopyOps" methOf
              "(Ljava/lang/Object;Ljava/lang/Object;J)V"])
        _ -> refuseArityState "[Addr#, Addr#, Int#, State#]"
  | name == "copyAddrToByteArray#" = Just $ do
      _ <- wantRes
      _ <- wantArity 5 "[Addr#, MutableByteArray#, Int#, Int#, State#]"
      case args of
        [src, dst, dstOff, lenArg, st] | primStateToken env st -> do
          srcOps <- addrOps src
          dstOps <- refOps dst
          offOps <- lowerWArg ctx env dstOff
          lenOps <- lowerWArg ctx env lenArg
          pure (srcOps ++ dstOps ++ offOps ++ lenOps ++
            [CInvokeStatic "ghcjvm/rts/ByteArrayAddrCopyOps" "fromAddr"
              "(Ljava/lang/Object;Ljava/lang/Object;JJ)V"])
        _ -> refuseArityState "[Addr#, MutableByteArray#, Int#, Int#, State#]"
  | name `elem` toAddrNames = Just $ do
      _ <- wantRes
      _ <- wantArity 5 "[ByteArray#, Int#, Addr#, Int#, State#]"
      case args of
        [src, srcOff, dst, lenArg, st] | primStateToken env st -> do
          srcOps <- refOps src
          offOps <- lowerWArg ctx env srcOff
          dstOps <- addrOps dst
          lenOps <- lowerWArg ctx env lenArg
          pure (srcOps ++ offOps ++ dstOps ++ lenOps ++
            [CInvokeStatic "ghcjvm/rts/ByteArrayAddrCopyOps" "toAddr"
              "(Ljava/lang/Object;JLjava/lang/Object;J)V"])
        _ -> refuseArityState "[ByteArray#/MutableByteArray#, Int#, Addr#, Int#, State#]"
  | name == "copyMutableByteArrayNonOverlapping#" = Just $ do
      _ <- wantRes
      _ <- wantArity 6
        "[ByteArray#\\/MutableByteArray#, Int#, MutableByteArray#, Int#, Int#, State#]"
      case args of
        [src, srcOff, dst, dstOff, lenArg, st] | primStateToken env st -> do
          lenOps <- lowerWArg ctx env lenArg
          lenSlot <- freshSlot SLong
          lDone <- freshLabel "bacopy"
          srcOps <- refOps src
          srcOffOps <- lowerWArg ctx env srcOff
          dstOps <- refOps dst
          dstOffOps <- lowerWArg ctx env dstOff
          pure (lenOps ++ [CStoreLong lenSlot, CLoadLong lenSlot,
                  CPushLong 0, CLCmp, CIfEq lDone]
                ++ srcOps ++ castOps ++ srcOffOps
                ++ dstOps ++ castOps ++ dstOffOps ++ [CLoadLong lenSlot]
                ++ [CInvokeStatic "ghcjvm/rts/ByteArrayOps" "copy"
                      "(Lghcjvm/rts/ByteArray;JLghcjvm/rts/ByteArray;JJ)V"
                   , CLabel lDone])
        _ -> refuseArityState
          "[ByteArray#/MutableByteArray#, Int#, MutableByteArray#, Int#, Int#, State#]"
  | otherwise = Nothing
  where
    addrAddrNames = ["copyAddrToAddr#", "copyAddrToAddrNonOverlapping#"]
    toAddrNames = ["copyByteArrayToAddr#", "copyMutableByteArrayToAddr#"]
    methOf
      | name == "copyAddrToAddrNonOverlapping#" = "copyNonOverlapping"
      | otherwise = "copy"
    castOps = [CCheckCast "ghcjvm/rts/ByteArray"]
    wantRes = liftEither (if resReps == [] then Right ()
      else Left ("byte-transfer primop " ++ name ++ " result reps "
        ++ show resReps ++ ", want [] (state-only)"))
    wantArity want shape = liftEither (if length args == want then Right ()
      else Left ("byte-transfer primop " ++ name ++ " arity: want "
        ++ show want ++ " " ++ shape ++ ", saw " ++ show (length args)))
    refuseArityState wantShape =
      refuseGen ("byte-transfer primop " ++ name ++ " arity/state: want "
        ++ wantShape ++ " with the erased state token last, saw "
        ++ show (length args) ++ " args")
    refOps arg@(MVarArg _) = lowerRArg ctx env arg
    refOps _ = refuseGen ("byte-transfer primop " ++ name
      ++ " reference operand must be a variable")
    -- One @Addr#@ operand: a variable on the reference lane, the
    -- @nullAddr#@ literal, or a literal address with a declared
    -- @$lit@ @addr@ slot (a @StringLit@ payload, or the pinned
    -- read-only data label over its shared slot). No generic
    -- 'lowerRArg' widening: numeric literals box to the wrong
    -- carrier and every other literal refuses here.
    addrOps :: MstgArg -> GenM [COp]
    addrOps arg@(MVarArg _) = lowerRArg ctx env arg
    addrOps (MLitArg NullAddrLit) = lowerRArg ctx env (MLitArg NullAddrLit)
    addrOps (MLitArg (StringLit bytes)) =
      case lookupStaticSlot ctx (stringLitIdent ctx bytes) of
        Just slot | ssKind slot == SlotAddr ->
          staticSlotLoad ctx (stringLitIdent ctx bytes)
        _ -> refuseGen ("byte-transfer primop " ++ name
          ++ " address operand must be a variable or a well-typed literal address")
    addrOps (MLitArg lit)
      | Just _ <- pinnedDataLitIdent (mcUnit ctx) (mcMod ctx) lit =
          pinnedDataSlotLoad ctx lit
    addrOps _ = refuseGen ("byte-transfer primop " ++ name
      ++ " address operand must be a variable or a well-typed literal address")

-- | One primop's instruction sequence from evaluated lane values.
primopOps :: String -> [COp] -> GenM [COp]
primopOps name vals = case name of
  "+#" -> straight [CLAdd]
  "-#" -> straight [CLSub]
  "*#" -> straight [CLMul]
  "negateInt#" -> straight [CLNeg]
  "quotInt#" -> straight [CLDiv]
  "remInt#" -> straight [CLRem]
  "andI#" -> straight [CLAnd]
  "orI#" -> straight [CLOr]
  "xorI#" -> straight [CLXor]
  "notI#" -> straight [CPushLong (-1), CLXor]
  "and#" -> straight [CLAnd]
  "or#" -> straight [CLOr]
  "xor#" -> straight [CLXor]
  "not#" -> straight [CPushLong (-1), CLXor]
  "plusWord#" -> straight [CLAdd]
  "subWord#" -> straight [CLSub]
  "timesWord#" -> straight [CLMul]
  "andWord#" -> straight [CLAnd]
  "orWord#" -> straight [CLOr]
  "xorWord#" -> straight [CLXor]
  "notWord#" -> straight [CPushLong (-1), CLXor]
  "uncheckedIShiftL#" -> straight [CL2I, CLShl]
  "uncheckedIShiftRA#" -> straight [CL2I, CLShr]
  "uncheckedIShiftRL#" -> straight [CL2I, CLShrL]
  "uncheckedShiftRA#" -> straight [CL2I, CLShr]
  "uncheckedShiftRA64#" -> straight [CL2I, CLShr]
  "uncheckedShiftL64#" -> straight [CL2I, CLShl]
  "uncheckedShiftRL64#" -> straight [CL2I, CLShrL]
  "uncheckedShiftL#" -> straight [CL2I, CLShl]
  "uncheckedShiftRL#" -> straight [CL2I, CLShrL]
  "int2Word#" -> straight []
  "word2Int#" -> straight []
  -- Note [Float primops on the raw-bits word lane]
  -- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  -- Double#/Float# values ride the 64-bit word lane as raw IEEE bits
  -- (binary64 in all 64 bits; binary32 zero-extended), exactly the
  -- carrier the Java compiler families use. The unary cases below are
  -- verbatim mirrors of those families (jvm/compiler DoubleFamily /
  -- FloatFamily): negate flips only the sign bit and fabs clears it,
  -- both bit-exact on NaN payloads and signed zeros with no FP
  -- conversion, and the four casts are the families' identity lanes.
  -- Binary arithmetic (+##, -##, *##, /##, plusFloat#, ...) and the
  -- floating comparisons (==##, <##, eqFloat#, ...) deliberately stay
  -- refused: this tier's COp vocabulary has no D*/F* arithmetic or
  -- compare opcode, and no public RTS/JDK helper computes them on raw
  -- bits with GHC semantics (ghcjvm.rts.DoubleFamily/RealFastOps expose
  -- classify/decode/encode/transcendentals only and are not all
  -- Loader-allowlisted; java.lang.Double.compare distinguishes -0.0
  -- from +0.0 and orders NaN above every value, unlike GHC). Admitting
  -- either would need new COp opcodes outside this function.
  "negateDouble#" -> straight [CPushLong (-9223372036854775808), CLXor]
  "fabsDouble#" -> straight [CPushLong 9223372036854775807, CLAnd]
  "negateFloat#" -> straight [CPushLong 2147483648, CLXor]
  "fabsFloat#" -> straight [CPushLong 2147483647, CLAnd]
  "castDoubleToWord64#" -> straight []
  "castWord64ToDouble#" -> straight []
  "castFloatToWord32#" -> straight []
  "castWord32ToFloat#" -> straight []
  "ord#" -> straight []
  "chr#" -> straight []
  "minusWord#" -> straight [CLSub]
  "mulWord#" -> straight [CLMul]
  "plusWord64#" -> straight [CLAdd]
  "subWord64#" -> straight [CLSub]
  "timesWord64#" -> straight [CLMul]
  "and64#" -> straight [CLAnd]
  "or64#" -> straight [CLOr]
  "xor64#" -> straight [CLXor]
  "not64#" -> straight [CPushLong (-1), CLXor]
  n | Just ops <- narrowConvOps n -> straight ops
  n | Just ops <- narrowArithOps n -> straight ops
  n | Just ops <- narrowUnaryOps n -> straight ops
  n | Just ops <- narrowShiftOpsFor n -> straight ops
  n | Just ops <- narrowBitopOps n -> straight ops
  n | Just (owner, meth, desc) <- Primop.unsignedDivRemCall n ->
      straight [CInvokeStatic owner meth desc]
  _ -> case comparisonRelation name of
    Just relation ->
      let cmp = if isUnsigned name
            then CInvokeStatic "java/lang/Long" "compareUnsigned" "(JJ)I"
            else CLCmp
      in straight ([cmp, CI2L] ++ comparisonBit relation)
    Nothing -> refuseGen ("unsupported primop " ++ name)
  where
    straight ops = GenM (\st -> Right (vals ++ ops, st))

-- | Exact physical arity of every admitted primop (mirrors the
-- Java families' @checked(op, wantArgs, 1)@ guards). 'Nothing' for
-- unsupported names: refuse before assuming word operands.
primopArity :: String -> Maybe Int
primopArity name
  | name `elem` binaryNames = Just 2
  | name `elem` unaryNames = Just 1
  | Just _ <- comparisonRelation name = Just 2
  | narrowArithOps name /= Nothing = Just 2
  | narrowShiftOpsFor name /= Nothing = Just 2
  | Primop.unsignedDivRemCall name /= Nothing = Just 2
  | narrowUnaryOps name /= Nothing = Just 1
  | narrowConvOps name /= Nothing = Just 1
  | narrowBitopOps name /= Nothing = Just 1
  | otherwise = Nothing
  where
    binaryNames =
      [ "+#", "-#", "*#", "quotInt#", "remInt#", "and#", "or#", "xor#"
      , "andI#", "orI#", "xorI#"
      , "plusWord#", "subWord#", "timesWord#", "andWord#", "orWord#"
      , "xorWord#", "minusWord#", "mulWord#", "plusWord64#", "subWord64#"
      , "timesWord64#", "and64#", "or64#", "xor64#"
      , "uncheckedIShiftL#", "uncheckedIShiftRA#", "uncheckedIShiftRL#"
      , "uncheckedShiftRA#", "uncheckedShiftRA64#", "uncheckedShiftL64#"
      , "uncheckedShiftRL64#", "uncheckedShiftL#", "uncheckedShiftRL#" ]
    unaryNames =
      [ "negateInt#", "notI#", "not#", "notWord#", "not64#"
      , "int2Word#", "word2Int#", "ord#", "chr#"
      , "negateDouble#", "fabsDouble#", "negateFloat#", "fabsFloat#"
      , "castDoubleToWord64#", "castWord64ToDouble#"
      , "castFloatToWord32#", "castWord32ToFloat#" ]

-- | Narrow-width primops on the 64-bit lane. Width canonicalisation
-- mirrors @EmitterSupport.narrow@ in @jvm\/compiler@: unsigned lanes
-- are masked (@land@ with @2^w - 1@), signed lanes sign-extended
-- (@lshl@ then arithmetic @lshr@ by @64 - w@). Anything whose stem is
-- not an exact GHC inventory spelling returns 'Nothing' and the
-- caller refuses it, fail-closed.
data NarrowKind = NWord | NInt deriving (Eq, Show)

hasSuffix :: String -> String -> Bool
hasSuffix sfx s = drop (length s - length sfx) s == sfx

dropSuffix :: String -> String -> String
dropSuffix sfx s = take (length s - length sfx) s

-- | @(stem, width, kind)@ for @Word8\/16\/32#@ \/ @Int8\/16\/32#@
-- suffixed names; @(stem)@ keeps the @Word@\/@Int@ kind word: only
-- the digit width and the trailing @#@ are stripped, so
-- @plusWord32#@ parses to @("plusWord", 32, NWord)@ and
-- @uncheckedShiftRAInt8#@ to @("uncheckedShiftRAInt", 8, NInt)@,
-- exactly the stems the callers below match on (mirroring
-- @SizedFamily@ in @jvm\/compiler@, which names every narrow lane
-- @\<op\>Word\<bits\>#@ \/ @\<op\>Int\<bits\>#@). Width-64 spellings
-- (@plusWord64#@, @eqInt64#@, ...) deliberately do not parse here:
-- they are handled by the explicit 64-bit cases in 'primopOps'.
narrowParse :: String -> Maybe (String, Int, NarrowKind)
narrowParse name = go
  [ ("Word32#", "32#", 32, NWord), ("Word16#", "16#", 16, NWord)
  , ("Word8#", "8#", 8, NWord)
  , ("Int32#", "32#", 32, NInt), ("Int16#", "16#", 16, NInt)
  , ("Int8#", "8#", 8, NInt) ]
  where
    go [] = Nothing
    go ((sfx, dsfx, w, kind) : rest)
      | hasSuffix sfx name = Just (dropSuffix dsfx name, w, kind)
      | otherwise = go rest

maskOps :: Int -> [COp]
maskOps w = [CPushLong (2 ^ w - 1), CLAnd]

signExtendOps :: Int -> [COp]
signExtendOps w =
  [CPushInt (64 - w), CLShl, CPushInt (64 - w), CLShr]

canonOps :: NarrowKind -> Int -> [COp]
canonOps NWord w = maskOps w
canonOps NInt w = signExtendOps w

-- | Narrow binary arithmetic\/division: core lane op, then canonical
-- result. Operands are pre-canonicalised by 'operandPostfix' where
-- the core op reads above the width (division, comparisons).
narrowArithOps :: String -> Maybe [COp]
narrowArithOps name = case narrowParse name of
  Just (stem, w, kind) -> case core stem kind of
    Just ops -> Just (ops ++ canonOps kind w)
    Nothing -> Nothing
  Nothing -> Nothing
  where
    core stem kind = case (stem, kind) of
      ("plusWord", NWord) -> Just [CLAdd]
      ("plusInt", NInt) -> Just [CLAdd]
      ("subWord", NWord) -> Just [CLSub]
      ("subInt", NInt) -> Just [CLSub]
      ("timesWord", NWord) -> Just [CLMul]
      ("timesInt", NInt) -> Just [CLMul]
      ("andWord", NWord) -> Just [CLAnd]
      ("andInt", NInt) -> Just [CLAnd]
      ("orWord", NWord) -> Just [CLOr]
      ("orInt", NInt) -> Just [CLOr]
      ("xorWord", NWord) -> Just [CLXor]
      ("xorInt", NInt) -> Just [CLXor]
      ("quotWord", NWord) ->
        Just [CInvokeStatic "java/lang/Long" "divideUnsigned" "(JJ)J"]
      ("remWord", NWord) ->
        Just [CInvokeStatic "java/lang/Long" "remainderUnsigned" "(JJ)J"]
      ("quotInt", NInt) -> Just [CLDiv]
      ("remInt", NInt) -> Just [CLRem]
      _ -> Nothing

-- | Narrow unary bitwise ops. There is no @negateWord8#@ spelling in
-- the GHC inventory, so word negation deliberately refuses.
narrowUnaryOps :: String -> Maybe [COp]
narrowUnaryOps name = case narrowParse name of
  Just (stem, w, kind) -> case (stem, kind) of
    ("notWord", NWord) -> Just ([CPushLong (-1), CLXor] ++ canonOps kind w)
    ("notInt", NInt) -> Just ([CPushLong (-1), CLXor] ++ canonOps kind w)
    ("negateInt", NInt) -> Just ([CLNeg] ++ canonOps kind w)
    _ -> Nothing
  Nothing -> Nothing

-- | Narrow shifts. Arithmetic right shift exists only on the signed
-- lanes; @uncheckedShiftRAWord8#@ and kin refuse here.
narrowShiftOpsFor :: String -> Maybe [COp]
narrowShiftOpsFor name = case narrowParse name of
  Just (stem, w, kind) -> case (stem, kind) of
    ("uncheckedShiftLWord", NWord) ->
      Just ([CL2I, CLShl] ++ canonOps kind w)
    ("uncheckedShiftRLWord", NWord) ->
      Just ([CL2I, CLShrL] ++ canonOps kind w)
    ("uncheckedShiftLInt", NInt) ->
      Just ([CL2I, CLShl] ++ canonOps kind w)
    ("uncheckedShiftRLInt", NInt) ->
      Just ([CL2I, CLShrL] ++ canonOps kind w)
    ("uncheckedShiftRAInt", NInt) ->
      Just ([CL2I, CLShr] ++ canonOps kind w)
    _ -> Nothing
  Nothing -> Nothing

-- | Per-operand canonicalisation for narrow primops whose core op
-- reads bits at or above the width: comparisons and division use
-- both operands; right shifts use only the value operand. Left
-- shifts and plain arithmetic need none (low bits only, result
-- canonicalised in 'primopOps').
operandPostfix :: String -> Int -> [COp] -> [COp]
operandPostfix name idx ops = ops ++ postfix
  where
    postfix = case narrowParse name of
      Just (stem, w, kind)
        | (stem, kind) `elem` cmpStems -> canonOps kind w
        | (stem, kind) `elem`
            [ ("quotWord", NWord), ("remWord", NWord)
            , ("quotInt", NInt), ("remInt", NInt) ] ->
            canonOps kind w
        | idx == 0 && (stem, kind) == ("uncheckedShiftRLWord", NWord) ->
            maskOps w
        -- Signed logical right shift sees the low-width pattern:
        -- zero-extend (mask) first, sign-extend only the result
        -- (@SizedFamily@: @narrow(bits,false)@ before @lushr@).
        | idx == 0 && (stem, kind) == ("uncheckedShiftRLInt", NInt) ->
            maskOps w
        | idx == 0 && (stem, kind) == ("uncheckedShiftRAInt", NInt) ->
            signExtendOps w
      _ -> []
    cmpStems =
      [ ("eqWord", NWord), ("neWord", NWord), ("gtWord", NWord)
      , ("geWord", NWord), ("ltWord", NWord), ("leWord", NWord)
      , ("eqInt", NInt), ("neInt", NInt), ("gtInt", NInt)
      , ("geInt", NInt), ("ltInt", NInt), ("leInt", NInt) ]

-- | Narrow\/word-sized signed\/unsigned conversions on the lane.
-- Zero-extension is a mask, sign-extension is 'signExtendOps', and
-- 64-bit reinterpretations are the identity on the lane (the same
-- erasure as @int2Word#@ above). Only inventory-proven spellings.
narrowConvOps :: String -> Maybe [COp]
narrowConvOps name = lookup name convTable
  where
    convTable =
      [ ("word8ToWord#", maskOps 8), ("wordToWord8#", maskOps 8)
      , ("word8ToWord16#", maskOps 8), ("int8ToWord8#", maskOps 8)
      , ("narrow8Word#", maskOps 8), ("word8ToInt#", maskOps 8)
      , ("word16ToWord#", maskOps 16), ("wordToWord16#", maskOps 16)
      , ("int16ToWord16#", maskOps 16), ("narrow16Word#", maskOps 16)
      , ("word16ToInt#", maskOps 16)
      , ("word32ToWord#", maskOps 32), ("wordToWord32#", maskOps 32)
      , ("int32ToWord32#", maskOps 32), ("narrow32Word#", maskOps 32)
      , ("word32ToInt#", maskOps 32)
      , ("int8ToInt#", signExtendOps 8), ("intToInt8#", signExtendOps 8)
      , ("narrow8Int#", signExtendOps 8), ("word8ToInt8#", signExtendOps 8)
      , ("int16ToInt#", signExtendOps 16)
      , ("intToInt16#", signExtendOps 16)
      , ("narrow16Int#", signExtendOps 16)
      , ("word16ToInt16#", signExtendOps 16)
      , ("int32ToInt#", signExtendOps 32)
      , ("intToInt32#", signExtendOps 32)
      , ("narrow32Int#", signExtendOps 32)
      , ("word32ToInt32#", signExtendOps 32)
      , ("int64ToWord64#", []), ("word64ToInt64#", [])
      , ("word64ToWord#", []), ("wordToWord64#", [])
      , ("intToWord64#", []), ("wordToInt64#", [])
      , ("intToInt64#", []), ("int64ToInt#", []), ("word64ToInt#", [])
      ]

-- | Population-count \/ leading\/trailing-zero \/ byte-swap \/
-- bit-reverse at 8\/16\/32\/64 bits, mirroring @WordFamily@:
-- @popCnt@ masks then @Long.bitCount@; narrow @clz@ subtracts the
-- discarded leading zeros; narrow @ctz@ ORs the @1 << w@ sentinel so
-- a zero input counts exactly @w@; @byteSwap@\/@bitReverse@ shift the
-- undefined high bits away logically. Bare spellings are width 64.
narrowBitopOps :: String -> Maybe [COp]
narrowBitopOps name = case (stemWidth name) of
  Just (stem, _) -> case stem of
    "popCnt" -> Just (pre ++ bitCount)
    "clz" -> Just (pre ++ leadingZeros ++ postClz)
    "ctz" -> Just (pre ++ sentinel ++ trailingZeros)
    -- No @byteSwap8#@ in the GHC\/WordFamily inventory: refuse it.
    "byteSwap" | wOf name /= 8 -> Just (reverseBytes ++ postShift)
    "bitReverse" -> Just (reverseBits ++ postShift)
    _ -> Nothing
  Nothing -> Nothing
  where
    subW = 64 - wOf name
    wOf :: String -> Int
    wOf n
      | hasSuffix "32#" n = 32
      | hasSuffix "16#" n = 16
      | hasSuffix "8#" n = 8
      | otherwise = 64
    pre = if wOf name < 64 then maskOps (wOf name) else []
    sentinel = if wOf name < 64 then [CPushLong (2 ^ wOf name), CLOr] else []
    postClz = if wOf name < 64 then [CI2L, CPushLong (toInteger (64 - wOf name)), CLSub] else [CI2L]
    postShift = if wOf name < 64 then [CPushInt subW, CLShrL] else []
    bitCount = [CInvokeStatic "java/lang/Long" "bitCount" "(J)I", CI2L]
    leadingZeros =
      [CInvokeStatic "java/lang/Long" "numberOfLeadingZeros" "(J)I"]
    trailingZeros =
      [CInvokeStatic "java/lang/Long" "numberOfTrailingZeros" "(J)I", CI2L]
    reverseBytes = [CInvokeStatic "java/lang/Long" "reverseBytes" "(J)J"]
    reverseBits = [CInvokeStatic "java/lang/Long" "reverse" "(J)J"]
    stemWidth n = case [s | s <- stemNames, matchesStem s n] of
      (s : _) -> Just (s, wOf n)
      [] -> Nothing
    matchesStem s n =
      n `elem` [s ++ "#", s ++ "64#", s ++ "32#", s ++ "16#", s ++ "8#"]
    stemNames = ["popCnt", "clz", "ctz", "byteSwap", "bitReverse"]

-- | The ordering test used by a comparison primop.
data Relation = RelEq | RelNe | RelLt | RelLe | RelGt | RelGe

-- Note [Comparisons with live stack operands]
-- A comparison may sit above live operands, including a receiver.
-- Branching here would require describing that prefix in stack maps.
-- Instead inspect the sign of the widened comparison result. Both
-- lcmp and compareUnsigned return an int, so negation in a long is
-- always exact. Only zero has neither sign bit set in x and -x.
comparisonBit :: Relation -> [COp]
comparisonBit relation = case relation of
  RelEq -> nonzero ++ invert
  RelNe -> nonzero
  RelLt -> sign
  RelLe -> CLNeg : sign ++ invert
  RelGt -> CLNeg : sign
  RelGe -> sign ++ invert
  where
    nonzero = [CDup2, CLNeg, CLOr] ++ sign
    sign = [CPushInt 63, CLShrL]
    invert = [CPushLong 1, CLXor]

comparisonRelation :: String -> Maybe Relation
comparisonRelation name = case name of
  "==#" -> Just RelEq
  "/=#" -> Just RelNe
  "<#" -> Just RelLt
  "<=#" -> Just RelLe
  ">#" -> Just RelGt
  ">=#" -> Just RelGe
  "eqInt#" -> Just RelEq
  "neInt#" -> Just RelNe
  "ltInt#" -> Just RelLt
  "leInt#" -> Just RelLe
  "gtInt#" -> Just RelGt
  "geInt#" -> Just RelGe
  "eqWord#" -> Just RelEq
  "neWord#" -> Just RelNe
  "ltWord#" -> Just RelLt
  "leWord#" -> Just RelLe
  "gtWord#" -> Just RelGt
  "geWord#" -> Just RelGe
  "eqWord64#" -> Just RelEq
  "neWord64#" -> Just RelNe
  "ltWord64#" -> Just RelLt
  "leWord64#" -> Just RelLe
  "gtWord64#" -> Just RelGt
  "geWord64#" -> Just RelGe
  "eqChar#" -> Just RelEq
  "neChar#" -> Just RelNe
  "ltChar#" -> Just RelLt
  "leChar#" -> Just RelLe
  "gtChar#" -> Just RelGt
  "geChar#" -> Just RelGe
  "eqInt64#" -> Just RelEq
  "neInt64#" -> Just RelNe
  "ltInt64#" -> Just RelLt
  "leInt64#" -> Just RelLe
  "gtInt64#" -> Just RelGt
  "geInt64#" -> Just RelGe
  n | Just (stem, _, kind) <- narrowParse n -> case (stem, kind) of
    ("eqWord", NWord) -> Just RelEq
    ("eqInt", NInt) -> Just RelEq
    ("neWord", NWord) -> Just RelNe
    ("neInt", NInt) -> Just RelNe
    ("ltWord", NWord) -> Just RelLt
    ("ltInt", NInt) -> Just RelLt
    ("leWord", NWord) -> Just RelLe
    ("leInt", NInt) -> Just RelLe
    ("gtWord", NWord) -> Just RelGt
    ("gtInt", NInt) -> Just RelGt
    ("geWord", NWord) -> Just RelGe
    ("geInt", NInt) -> Just RelGe
    _ -> Nothing
  _ -> Nothing

-- | Whether a comparison primop compares unsigned words.
isUnsigned :: String -> Bool
isUnsigned name = Set.member name unsignedCmpNames || isNarrowWordCmp name
  where
    isNarrowWordCmp n = case narrowParse n of
      Just (stem, _, NWord) -> stem `elem`
        ["eqWord", "neWord", "gtWord", "geWord", "ltWord", "leWord"]
      _ -> False

-- Note [Erased void import formals]
-- Archive import rows erase void formals: arity is logical (void
-- counts one) but arg_reps is physical (see
-- 'checkSiblingAgainstArchive', which compares against
-- @filter (not . isVoidRep)@). Void positions are unrecoverable from
-- the archive row alone, so they are recovered only from
-- supplied-actual evidence ('voidFormalArg') at the two
-- 'resolveCallee' call sites: the tail-call site passes its saturated
-- prefix (oversaturated surplus belongs to the returned value), and
-- the function-as-value site passes @[]@ (PAP over the import Info,
-- whose logical arity the RTS owns). A missing rep becomes @void@
-- only after exact counts validate: every physical rep is a known
-- lane spelling, a saturated prefix consumes every physical rep
-- exactly once with exactly the missing void count, and a partial
-- prefix over-consumes neither kind. An already-logical row
-- (@length reps == arity@, same-run siblings) is preserved verbatim.

-- | Reconstruct logical arg reps for one import row from the
-- supplied actuals (saturated prefix only; see note above).
logicalImportArgReps :: MCtx -> LEnv -> [MstgArg] -> ImportRow
                     -> Either String [String]
logicalImportArgReps ctx env supplied row
  | length reps == arity = Right reps
  | length reps > arity || any isVoidRep reps = Left mismatch
  | otherwise = recover (arity - length reps) reps (take arity supplied)
  where
    arity = irArity row
    reps = irArgReps row
    mismatch = "production-rts: import arity mismatch " ++ miName (irIdent row)
      ++ " (logical arity " ++ show arity ++ ", physical reps " ++ show reps ++ ")"
    -- Each actual consumes one formal. At saturation both counts must
    -- therefore reach zero. Never materialize an unknown suffix from
    -- an archive-controlled arity, even for a function passed as a value.
    recover _ _ [] = Right []
    recover n rs (a:as)
      | voidFormalArg ctx env a =
          if n > 0 then (voidRepSpelling :) <$> recover (n - 1) rs as
          else Left mismatch
      | otherwise = case rs of
          r:rest -> (r :) <$> recover n rest as
          [] -> Left mismatch

-- | Resolve an application head to a callee: local functions first,
-- then same-module tops, intra-program modules, pinned boot imports,
-- and finally first-class function values.
resolveCallee :: MCtx -> LEnv -> [MstgArg] -> MstgIdent -> GenM (Either Callee Loc)
resolveCallee ctx env supplied ident = do
  let key = locKey ident
  case lookup key (leLocs env) of
    Just (LFun callee) -> GenM (\st -> Right (Left callee, st))
    Just loc -> GenM (\st -> Right (Right loc, st))
    Nothing ->
      case (Map.lookup key (mcTops ctx), Map.lookup key (mcOthers ctx)) of
        -- A CAF is a THUNK cell ('Thunk.cafThunk' in 'CafRegistry'),
        -- entered through its cell, never called directly as a
        -- worker: demand semantics for referenced CAFs are staged,
        -- so direct application fails closed here.
        (Just cb, _) | isLiftedCafBind cb ->
          refuseGen ("direct call to CAF worker " ++ miName ident
            ++ " staged (CAF demand semantics not yet merged)")
        (Just cb, _) -> GenM (\st -> Right
          (Left (CalLabel (cbLabel cb) (cbWords cb) (cbRefs cb) (cbArgReps cb) (cbRes cb)), st))
        (_, Just (_, cb)) | isLiftedCafBind cb ->
          refuseGen ("direct call to CAF worker " ++ miName ident
            ++ " staged (CAF demand semantics not yet merged)")
        _ -> case matchImportIdx ctx ident of
          Just (idx, row) -> do
            want <- liftEither (importRes row)
            logicalReps <- liftEither
              (logicalImportArgReps ctx env supplied row)
            let nw = length [() | r <- logicalReps, isW r]
                nr = length [() | r <- logicalReps, not (isW r), not (isVoidRep r)]
            GenM (\st -> Right
              (Left (CalImport idx nw nr (irArity row) logicalReps want), st))
          Nothing -> refuseGen ("unknown callee " ++ miName ident)
  where
    isW r = Set.member r wordLaneReps
    importRes = maybe (Right ResForward) resultShape . irResReps

-- See Note [Exact Identity Keys and Import Lookup].
matchImportIdx :: MCtx -> MstgIdent -> Maybe (Int, ImportRow)
matchImportIdx ctx ident = go 0 (mcImports ctx)
  where
    go _ [] = Nothing
    go i (row : rest)
      | irIdent row == ident = Just (i, row)
      | otherwise = go (i + 1) rest

-- Note [STM primop terminal transfers]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The family is exactly @atomically#@, @retry#@, @catchRetry#@ and
-- @catchSTM#@ (bare primop spellings; logical shapes
-- @[lifted, void] -> (void, lifted)@, @[void] -> (void, lifted)@ and
-- @[lifted, lifted, void] -> (void, lifted)@ twice, so after void
-- filtering the pinned physical result is @["lifted"]@). Each mirrors
-- the Java compiler's @StmFamily@\/@CatchStmFamily@ emitters and the
-- production RTS frame protocol instruction for instruction; this
-- helper owns no transaction state and never emulates retry, commit
-- or conflict locally -- those verdicts live in the RTS frames:
--
-- * @atomically# action s@: @AtomicallyFrame.push(Fiber,Object)Z@
--   (nested-transaction refusal and reservation failure both return
--   @false@, answered with @Fiber.reserveFailed()int@); on success
--   record @Fiber.stackDepthRefs()int@, enter the action with
--   @ghcjvm\/rts\/Apply.applyVoid(Fiber,Object)int@, and on
--   @Abi.RETURN@ (2) complete inline through
--   @AtomicallyFrame.finishInline(Fiber,int)int@. The inline verdict
--   @Integer.MIN_VALUE@ (clean commit, no armed async, fuel left) is
--   converted to @RETURN@ here: the Java tail leg does the same, and
--   under a continuation pushed by the caller the dispatcher resumes
--   that frame with the result in the register bank. Every other
--   @finishInline@ verdict, and every non-@RETURN@ apply status, is
--   returned unchanged with the @AtomicallyFrame@ left on the explicit
--   Haskell stack for its @run@\/park\/re-enter legs (INV-STACK-002).
-- * @catchRetry# left right s@: identical geometry over
--   @ghcjvm\/rts\/CatchRetryFrame.push(Fiber,Object,Object)Z@ and
--   @CatchRetryFrame.finishInline(Fiber,int)int@, entering @left@;
--   the retry switch to @right@, the both-retried park and the child
--   merge are the frame's own legs, never emitted here.
-- * @catchSTM# action handler s@: @CatchStmFrame.push(Fiber,Object,
--   Object)Z@ with the same @reserveFailed@ leg, then
--   @Apply.applyVoid@ on the action and the status returned
--   unchanged (the Java @enterNullary@ tail): @CatchStmFrame@ has no
--   inline finish, so its @run@ validates-and-merges on return and
--   its @unwind@ aborts the child and enters the handler (or bypasses
--   it for @retry#@\/async) in the parent transaction. No mask
--   transition is installed, mirroring the documented Java contract.
-- * @retry# s@: @aload fiber@,
--   @invokestatic ghcjvm\/rts\/Stm.retry(Fiber)int@, @ireturn@ --
--   the RTS marks the transaction and raises the shared
--   @STM_RETRY@ carrier (or faults outside a transaction); the
--   enclosing @AtomicallyFrame@\/@CatchRetryFrame@ owns the outcome.
--
-- Every path ends in @ireturn@ (terminal transfer, like
-- 'lowerMaskTransfer'): no result lane is delivered here, so the
-- caller wires this at tail and under a pushed multi continuation,
-- where the frame below resumes with the result in the bank. The
-- Java direct-worker and Pap-free lazy-action specialisations are
-- not reproduced: action, left, right and handler must be
-- reference-lane variables (the ANF shape; 'lowerRArg' refuses word
-- and literal operands), the state argument must be the erased token
-- ('primStateToken'), and the physical result reps must be a single
-- boxed reference (the levity-polymorphic transaction result).
-- The TVar primops (@newTVar#@ etc.) are outside this family and
-- return 'Nothing' here. Name outside the family is 'Nothing';
-- malformed in-family shapes are @Just (refuseGen ...@).
-- Note [Retry shape in a unit-result STM worker]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- @retry#@ diverges (GHC @primops.txt.pp@: @botDiv@ strictness; the
-- RTS @Stm.retry@ marks the transaction and raises @STM_RETRY@, or
-- faults outside one), so its levity-polymorphic result lane is
-- never delivered to a continuation. The pinned workers
-- @Control.Concurrent.STM.TBQueue.$wwriteTBQueue@,
-- @$wunGetTBQueue@ and @Control.Concurrent.STM.TSem.$wwaitTSem@
-- (all @STM ()@, closure @type_reps []@) therefore plan
-- @ResTuple []@ while every pinned @retry#@ node carries the
-- generic primop reps @["lifted"]@; the generic
-- @resultShape phys == res@ check refused those three modules
-- although no value is ever produced on that path (their
-- @writeTVar#@ arms, reps @[]@, already match @ResTuple []@).
-- 'stmTransferShapeOk' admits exactly that pair for @retry#@
-- (node @["lifted"]@\/@["unlifted"]@ into 'ResR' or 'ResTuple []',
-- the two instantiations pinned in the 207 corpus) and keeps
-- strict shape equality for every other transfer and every other
-- caller shape: a word, multi-lane or forwarded @retry#@
-- position, and any non-@retry#@ transfer in a
-- 'ResTuple []' position (e.g. @atomically#@, which delivers its
-- action result on @RETURN@), still refuse fail-closed.
stmTransferShapeOk :: MstgOp -> [String] -> ResShape -> Bool
stmTransferShapeOk op phys res = case op of
  MPrimOp "retry#" ->
    (phys == ["lifted"] || phys == ["unlifted"])
      && (res == ResR || res == ResTuple [])
  _ -> case resultShape phys of
    Right actual -> actual == res
    Left _ -> False

lowerStmTransfer :: MCtx -> LEnv -> MstgOp -> [MstgArg] -> [MstgRep] -> Maybe (GenM [COp])
lowerStmTransfer ctx env op args reps = case op of
  MPrimOp "atomically#" -> Just atomicallyAction
  MPrimOp "retry#" -> Just retryAction
  MPrimOp "catchRetry#" -> Just catchRetryAction
  MPrimOp "catchSTM#" -> Just catchStmAction
  _ -> Nothing
  where
    phys = filter (not . isVoidRep) (map repSpelling reps)
    checkRes name
      | phys `elem` [["lifted"], ["unlifted"]] = pure ()
      | otherwise = refuseGen ("stm " ++ name ++ " result reps "
          ++ show phys ++ ": want a single boxed result (" ++ closureCoverage ++ ")")
    checkTok name tok
      | primStateToken env tok = pure ()
      | otherwise = refuseGen ("stm " ++ name
          ++ " state argument is not the erased State# token ("
          ++ closureCoverage ++ ")")
    refVarOps _ _ arg@(MVarArg _) = lowerRArg ctx env arg
    refVarOps name what _ = refuseGen ("stm " ++ name ++ " " ++ what
      ++ " argument must be a reference-lane variable ("
      ++ closureCoverage ++ ")")
    -- Push leg shared by atomically#/catchRetry#: frame push under
    -- reserveFailed propagation, post-push depth, applyVoid of the
    -- first action, finishInline on RETURN only, MIN_VALUE verdict
    -- converted to RETURN, every other status returned unchanged.
    frameAction _name owner pushDesc pushOps applyOps = do
      depthSlot <- freshSlot SInt
      stSlot <- freshSlot SInt
      st2Slot <- freshSlot SInt
      lOk <- freshLabel "stmok"
      lNonRet <- freshLabel "stmnr"
      lRetSt2 <- freshLabel "stmrs"
      pure ([CLoadRef 1] ++ pushOps
        ++ [ CInvokeStatic owner "push" pushDesc
           , CIfNe lOk, CLoadRef 1
           , CInvokeVirtual "ghcjvm/rts/Fiber" "reserveFailed" "()I"
           , CIReturn, CLabel lOk
           , CLoadRef 1
           , CInvokeVirtual "ghcjvm/rts/Fiber" "stackDepthRefs" "()I"
           , CStoreInt depthSlot
           , CLoadRef 1 ]
        ++ applyOps
        ++ [ CInvokeStatic "ghcjvm/rts/Apply" "applyVoid"
               "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I"
           , CStoreInt stSlot
           , CLoadInt stSlot, CPushInt 2, CIfCmpNe lNonRet
           , CLoadRef 1, CLoadInt depthSlot
           , CInvokeStatic owner "finishInline" "(Lghcjvm/rts/Fiber;I)I"
           , CStoreInt st2Slot
           , CLoadInt st2Slot, CPushInt (-2147483648), CIfCmpNe lRetSt2
           , CPushInt 2, CIReturn
           , CLabel lRetSt2, CLoadInt st2Slot, CIReturn
           , CLabel lNonRet, CLoadInt stSlot, CIReturn ])
    atomicallyAction = do
      _ <- checkRes "atomically#"
      case args of
        [actionArg, tok] -> do
          _ <- checkTok "atomically#" tok
          actionOps <- refVarOps "atomically#" "action" actionArg
          frameAction "atomically#" "ghcjvm/rts/AtomicallyFrame"
            "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)Z"
            actionOps actionOps
        _ -> refuseGen ("atomically# arity: want 2, saw "
          ++ show (length args) ++ " (" ++ closureCoverage ++ ")")
    retryAction = do
      _ <- checkRes "retry#"
      case args of
        [tok] -> do
          _ <- checkTok "retry#" tok
          pure [CLoadRef 1
            , CInvokeStatic "ghcjvm/rts/Stm" "retry"
                "(Lghcjvm/rts/Fiber;)I"
            , CIReturn]
        _ -> refuseGen ("retry# arity: want 1, saw "
          ++ show (length args) ++ " (" ++ closureCoverage ++ ")")
    catchRetryAction = do
      _ <- checkRes "catchRetry#"
      case args of
        [leftArg, rightArg, tok] -> do
          _ <- checkTok "catchRetry#" tok
          leftOps <- refVarOps "catchRetry#" "left" leftArg
          rightOps <- refVarOps "catchRetry#" "right" rightArg
          frameAction "catchRetry#" "ghcjvm/rts/CatchRetryFrame"
            "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)Z"
            (leftOps ++ rightOps) leftOps
        _ -> refuseGen ("catchRetry# arity: want 3, saw "
          ++ show (length args) ++ " (" ++ closureCoverage ++ ")")
    catchStmAction = do
      _ <- checkRes "catchSTM#"
      case args of
        [actionArg, handlerArg, tok] -> do
          _ <- checkTok "catchSTM#" tok
          actionOps <- refVarOps "catchSTM#" "action" actionArg
          handlerOps <- refVarOps "catchSTM#" "handler" handlerArg
          lOk <- freshLabel "csok"
          pure ([CLoadRef 1] ++ actionOps ++ handlerOps
            ++ [ CInvokeStatic "ghcjvm/rts/CatchStmFrame" "push"
                   "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)Z"
               , CIfNe lOk, CLoadRef 1
               , CInvokeVirtual "ghcjvm/rts/Fiber" "reserveFailed" "()I"
               , CIReturn, CLabel lOk
               , CLoadRef 1 ]
            ++ actionOps
            ++ [ CInvokeStatic "ghcjvm/rts/Apply" "applyVoid"
                   "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I"
               , CIReturn ])
        _ -> refuseGen ("catchSTM# arity: want 3, saw "
          ++ show (length args) ++ " (" ++ closureCoverage ++ ")")

-- Note [Mask primop terminal transfers]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The family is exactly @maskAsyncExceptions#@, @maskUninterruptible#@
-- and @unmaskAsyncExceptions#@ (bare primop spellings; logical shape
-- @[lifted, void] -> (void, lifted)@, so the physical result reps are
-- exactly @["lifted"]@ after void filtering). Each mirrors the Java
-- compiler's @ExceptionFamily.emitMask@ tail leg instruction for
-- instruction, with the new mask taken from @ghcjvm.rts.Abi@
-- (@MASKED_INTERRUPTIBLE@ 2, @MASKED_UNINTERRUPTIBLE@ 1, @UNMASKED@ 0):
--
-- * Identity elision: when @f.mask@ already equals the requested
--   mask, branch straight to the apply with signed depth @0@ (the
--   Java tail-position leg; no probe is emitted). Otherwise push a
--   @ghcjvm.rts.MaskFrame@ carrying the previous mask
--   (@MaskFrame.push(Fiber,int)boolean@; exhaustion returns
--   @Fiber.reserveFailed()int@ immediately), store the new mask into
--   @f.mask@, and record @Fiber.stackDepthRefs()int@ as the positive
--   signed depth.
-- * Enter the action with @ghcjvm.rts.Apply.applyVoid(Fiber,Object)int@,
--   the void-action entry of 'hoHeadApply', and keep its @Abi@ status
--   in a fresh int slot.
-- * On @Abi.RETURN@ (2) only: @MaskFrame.finishInline(Fiber,int,Info)boolean@
--   with the signed depth and a null expected top restores the saved
--   mask when a frame was pushed (declining, frame intact, when the
--   frame is not at the recorded depth) and runs the RTS async\/fuel
--   verdict, so a pending @throwTo@ still bounces the dispatcher at
--   exactly this mask boundary (INV-RTS-002). The boolean is popped
--   and @RETURN@ is returned: at a plain tail the dispatcher resumes
--   the frame below, and under a continuation pushed by the caller
--   (the multi-scrutinee wiring) it resumes that continuation with
--   the action's @lifted@ result in @f.r[0]@.
-- * On any other status the status is returned unchanged and the
--   pushed @MaskFrame@ stays on the explicit stack for the
--   dispatcher's unwind\/return handling to restore the mask
--   (INV-STACK-002): no mask state lives only in a Java local.
--
-- This helper is terminal on success (every path ends in
-- @ireturn@), never a value producer: callers wire it only where a
-- transfer is already in progress. The action must be a reference
-- variable (the ANF shape, lowered by 'lowerRArg', which refuses
-- word and void variables) and the state argument must be the
-- erased token ('primStateToken'); anything else, or any physical
-- result other than a single lifted or word lane, refuses
-- fail-closed. The Java compiler's direct-worker and elided-action
-- specialisations are not reproduced: an action that is not a
-- variable here refuses rather than being approximated.
lowerMaskTransfer :: MCtx -> LEnv -> MstgOp -> [MstgArg] -> [MstgRep] -> Maybe (GenM [COp])
lowerMaskTransfer ctx env op args reps = case op of
  MPrimOp name | Just newMask <- lookup name maskTable ->
    Just (lowerMask name newMask)
  _ -> Nothing
  where
    -- Abi mask values, verified against ghcjvm.rts.Abi.
    maskTable =
      [ ("maskAsyncExceptions#", 2)
      , ("maskUninterruptible#", 1)
      , ("unmaskAsyncExceptions#", 0)
      ]
    lowerMask name newMask = do
      -- The pinned GHC accepts unboxed actions too. MaskFrame restores
      -- the mask without inspecting the result bank.
      _ <- if phys == ["lifted"] || map repLane phys == [Right WL] then pure ()
        else refuseGen ("mask " ++ name ++ " result reps " ++ show phys
          ++ ": want one lifted or word result")
      case args of
        [actionArg, stArg] -> do
          _ <- if primStateToken env stArg then pure ()
            else refuseGen ("mask " ++ name
              ++ " state argument is not the erased State# token")
          actionOps <- case actionArg of
            arg@(MVarArg _) -> lowerRArg ctx env arg
            _ -> refuseGen ("mask " ++ name
              ++ " action argument must be a variable")
          signedDepth <- freshSlot SInt
          stSlot <- freshSlot SInt
          lSkip <- freshLabel "maskskip"
          lOk <- freshLabel "maskpush"
          lAfter <- freshLabel "maskafter"
          lNonRet <- freshLabel "masknonret"
          let fiber = "ghcjvm/rts/Fiber"
              setup =
                [ CLoadRef 1, CGetField fiber "mask" "I"
                , CPushInt newMask, CIfCmpEq lSkip
                , CLoadRef 1, CLoadRef 1, CGetField fiber "mask" "I"
                , CInvokeStatic "ghcjvm/rts/MaskFrame" "push"
                    "(Lghcjvm/rts/Fiber;I)Z"
                , CIfNe lOk
                , CLoadRef 1
                , CInvokeVirtual fiber "reserveFailed" "()I"
                , CIReturn, CLabel lOk
                , CLoadRef 1, CPushInt newMask
                , CPutField fiber "mask" "I"
                , CLoadRef 1
                , CInvokeVirtual fiber "stackDepthRefs" "()I"
                , CStoreInt signedDepth, CGoTo lAfter
                , CLabel lSkip, CPushInt 0, CStoreInt signedDepth
                , CLabel lAfter ]
              applyAndReturn =
                [ CLoadRef 1 ] ++ actionOps ++
                [ CInvokeStatic "ghcjvm/rts/Apply" "applyVoid"
                    "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I"
                , CStoreInt stSlot
                , CLoadInt stSlot, CPushInt 2, CIfCmpNe lNonRet
                , CLoadRef 1, CLoadInt signedDepth, CNull
                , CInvokeStatic "ghcjvm/rts/MaskFrame" "finishInline"
                    "(Lghcjvm/rts/Fiber;ILghcjvm/rts/Info;)Z"
                , CPop, CPushInt 2, CIReturn
                , CLabel lNonRet, CLoadInt stSlot, CIReturn ]
          pure (setup ++ applyAndReturn)
        _ -> refuseGen ("mask " ++ name ++ " arity: want 2, saw "
          ++ show (length args))
    phys = filter (not . isVoidRep) (map repSpelling reps)

-- | Resolve lexical variables before looking for linker-supplied values.
lowerAppTail :: MCtx -> LEnv -> MstgIdent -> [MstgArg] -> ResShape -> GenM [COp]
lowerAppTail ctx env callee args res = case lookup (locKey callee) (leLocs env) of
  Just (LJoin {})
    | null args -> lowerVarTail ctx env callee res
    | otherwise -> refuseGen "nullary join applied to arguments"
  Just _ -> callIt
  -- A statics-slot value (@addr@\/@static@) in callee position is
  -- not a function: refuse fail-closed instead of falling through
  -- to the unknown-callee path (lexical callees still win). A
  -- @caf@ slot is different: zero-argument application is WHNF
  -- demand on the thunk cell, entered through 'forceEnter'
  -- (@Thunk.enterForCaseReturn@ -- ENTER declines blackhole and
  -- update via the dispatcher), exactly the lexical zero-argument
  -- shapes in 'lowerHigherOrderTail'. Applying a CAF cell to
  -- arguments uses the ordinary higher-order apply path. Apply
  -- enters a Thunk itself, saving the arguments on the Haskell
  -- stack before forcing the shared cell.
  --
  -- An @addr@\/@static@ slot is already WHNF (the Linker-filled
  -- @Addr@ object \/ shared @Con@; 'staticSlotLoad' checkcasts to
  -- that object, never a raw address): a zero-argument application
  -- in reference position returns it directly, with no forcing and
  -- no call. Any argument, or a word\/multi-result position,
  -- refuses fail-closed (these slots are values, not functions).
  -- See Note [Erased coercionToken# in value position]: the
  -- @MApp f []@ spelling of the same erased value (the pipeline's
  -- nullary-top rewrite) delivers identically; any arguments or a
  -- non-empty result shape refuse there, never as an unknown callee.
  Nothing | erasedCoercionValue ctx callee ->
    erasedCoercionTail ctx callee args res
  -- See Note [Erased proxy# in value position]: the nullary
  -- @MApp proxyHash []@ spelling delivers identically; any
  -- arguments or a non-empty result shape refuse there.
  Nothing | erasedProxyValue ctx callee ->
    erasedProxyTail ctx callee args res
  Nothing -> case lookupStaticSlot ctx callee of
    Just slot | ssKind slot == SlotCaf -> case (args, res) of
      ([], ResR) -> do
        ops <- staticSlotLoad ctx callee
        sSlot <- freshSlot SRef
        forceOps <- forceEnter sSlot
        GenM (\st -> Right (ops ++ [CStoreRef sSlot] ++ forceOps, st))
      ([], _) -> refuseGen ("zero-argument CAF in word position "
        ++ miName callee)
      _ | Just cb <- Map.lookup (locKey callee) (mcTops ctx)
                   <|> (snd <$> Map.lookup (locKey callee) (mcOthers ctx))
        , MClosure { rhsBody = MCon {} } <- cbRhs cb ->
            refuseGen ("CAF applied to arguments returns a constructor: " ++ miName callee)
        | otherwise -> do
            ops <- staticSlotLoad ctx callee
            slotId <- freshSlot SRef
            transfer <- lowerHigherOrderTail ctx env (LRJava slotId) args res
            pure (ops ++ [CStoreRef slotId] ++ transfer)
    Just slot -> case (args, res) of
      ([], ResR) -> deliverR <$> staticSlotLoad ctx callee
      ([], _) -> refuseGen ("zero-argument static value in word position "
        ++ miName callee ++ " (slot " ++ show (ssIndex slot) ++ ", "
        ++ staticSlotKindText (ssKind slot) ++ ") (" ++ closureCoverage ++ ")")
      _ -> refuseGen ("static value applied as function "
        ++ miName callee ++ " (slot " ++ show (ssIndex slot) ++ ", "
        ++ staticSlotKindText (ssKind slot) ++ ") (" ++ closureCoverage ++ ")")
    Nothing -> callIt
  where
    callIt = do
      resolved <- resolveCallee ctx env args callee
      case resolved of
        Left cal -> case liftedResultArity of
          Just arity | arity > 0 && length args > arity -> do
            -- See Note [Oversaturated known calls].
            let (direct, surplus) = splitAt arity args
            lanes <- mapM (hoLaneOfArg ctx env) surplus
            frames <- mapM (hoFrameOps ctx env) (reverse (zip surplus lanes))
            transfer <- lowerCallTail ctx env cal direct ResR
            pure (concat frames ++ transfer)
          _ -> lowerCallTail ctx env cal args res
        Right loc -> lowerHigherOrderTail ctx env loc args res

    -- Note [Oversaturated known calls]
    -- A dictionary selector often takes just its dictionary and
    -- returns the selected function, e.g. Ix.rangeSize. Keep its own
    -- argument stores and fuel check. The extra arguments apply to the
    -- returned *value*, with the leftmost argument on top of the
    -- explicit stack. A reference register alone is insufficient
    -- evidence: Addr# and unlifted objects also use reference lanes.
    -- Local shadowing must not inherit the global signature.
    liftedResultArity
      | Just _ <- lookup key (leLocs env) = Nothing
      | Just cb <- Map.lookup key (mcTops ctx)
      , cbResReps cb == Just ["lifted"] = Just (cbArity cb)
      | Just (_, row) <- matchImportIdx ctx callee
      , irResReps row == Just ["lifted"] = Just (irArity row)
      | otherwise = Nothing
      where key = locKey callee

-- | Whether an argument is the erased state token: a variable bound
-- to a void formal ('LVoid'), or a global whose FULL identity matches
-- a corpus-verified token (unit, module, namespace, parent and
-- ordinal all exact; the Java @isStateToken@\/@argIsVoid@ name+module
-- shortcut is not reused, since a same-named value in any other
-- unit\/module\/namespace must never be silently dropped at a void
-- formal):
--
-- * @void#@: @ghc-internal\/GHC.Internal.Prim\/v@ (binding namespace;
--   the only form in the pinned JSTG corpus).
-- * @(##)@ as a value: @ghc-internal\/GHC.Internal.Types\/v@ (the
--   binding-namespace form GHC passes for erased void formals, e.g.
--   a join's state edge; its constructor form is namespace @d@ and
--   travels via 'MCon', never a variable argument).
-- * @MkSolo#@: @ghc-internal\/GHC.Internal.Types\/d@ (its only
--   corpus identity, the constructor namespace; no variable-namespace
--   form occurs in the pinned corpus, so none is admitted).
--
-- @realWorld#@ is deliberately absent: the Java codegen admits it
-- only for erased-state foreign-call arguments, never for ordinary
-- call formals. Anything else fails closed at the void formal.
argIsStateToken :: LEnv -> MstgArg -> Bool
argIsStateToken env (MVarArg ident)
  | ident `elem` voidTokens = True
  | otherwise = case lookup (locKey ident) (leLocs env) of
      Just LVoid -> True
      _ -> False
argIsStateToken _ _ = False

-- Note [Annotate-stack frame transfer]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The family is exactly @annotateStack#@ (bare primop spelling, full
-- logical arity including the erased @State#@ token), mirroring the
-- Java compiler's @AnnotateStackFamily.emitAnnotate@ instruction for
-- instruction against the production RTS entries
-- @AnnotateStackFrame.push(Fiber,Object,int,int)boolean@ and
-- @Fiber.reserveFailed()int@:
--
-- * @annotateStack# ann act s@: the running fiber (@CLoadRef 1@, the
--   Java @aload(1)@ precedent), the annotation on the reference lane,
--   the per-site geometry constants (one word register per non-void
--   non-reference result lane, one reference register per non-void
--   reference lane, zero width per void lane -- the Java
--   @geometryBits@ count over the physical result reps), then
--   @invokestatic ghcjvm\/rts\/AnnotateStackFrame.push@. On reserve
--   failure the @Fiber.reserveFailed@ status is returned immediately
--   via @CIReturn@ (the Java @ifne\/ireturn@ leg). The frame descriptor
--   carries exactly this site's counts, never a blanket extent: the
--   @0W\/0@ descriptor is the void-result site only, and counts above
--   the frozen register capacity (256 per bank, @Abi.REGISTER_CAPACITY@
--   \/ @AnnotateStackFrame.checkGeometry@) refuse fail-closed here
--   rather than emitting constants the RTS entry would throw on.
-- * Enter the action on the explicit Haskell stack with
--   @ghcjvm\/rts\/Apply.applyVoid(Fiber,Object)int@ and return its
--   untouched @Abi@ status via @CIReturn@ (the Java @enterNullary@
--   leg). This is a trampoline transfer, never a synchronous Java
--   call: @AnnotateStackOps.withAnnotation@ is a harness bracket and
--   compiled code never calls it. The pushed frame pops itself on
--   the return path (@RETURN@, registers forwarded untouched) and on
--   the unwind path (@RAISE@ propagated unchanged) inside the
--   dispatcher, so no annotation state lives only in Java frames
--   (INV-STACK-001\/002). The Java handler's @pushReturnFrameIfNeeded@
--   is the wiring caller's pushed continuation at multi position
--   (as for 'lowerPromptTransfer'); tail position retains the
--   caller's frame.
--
-- Annotation and action must be variables on the reference lane
-- (the Java reference-local requirement; the ANF shape, lowered by
-- 'lowerRArg'), and the state argument must be the erased token
-- ('primStateToken'). The physical result reps (void filtered here)
-- are the inner action's @a_reppoly@ bundle: any concrete lane list
-- (@[]@ state-only through multi-lane word\/reference mixes)
-- classifies via 'laneCounts' for the geometry constants; unknown
-- spellings refuse, and agreement with the receiving continuation
-- is the wiring caller's strict @MOp@ check, never invented here.
-- Anything else refuses fail-closed.
--
-- | Lower @annotateStack#@ as a terminal transfer (see Note
-- [Annotate-stack frame transfer]). The op is the full 'MstgOp' and
-- the last argument the declared result reps with void included;
-- the physical reps are derived by filtering void here. 'Nothing'
-- means the op is outside the family; a malformed in-family call is
-- @Just (refuseGen ...@).
lowerAnnotateTransfer :: MCtx -> LEnv -> MstgOp -> [MstgArg] -> [MstgRep] -> Maybe (GenM [COp])
lowerAnnotateTransfer ctx env (MPrimOp name) args reps
  | name == "annotateStack#" = Just $ do
      (words, refs) <- liftEither (case laneCounts physical of
        Left why -> Left ("production-rts: annotateStack# result reps "
          ++ show physical ++ ": " ++ why ++ " (" ++ closureCoverage ++ ")")
        Right counts@(w, r)
          | w > 256 || r > 256 -> Left ("production-rts: annotateStack# "
              ++ "result geometry out of range: " ++ show w ++ "W/"
              ++ show r ++ "R (" ++ closureCoverage ++ ")")
          | otherwise -> Right counts)
      case args of
        [annArg, actArg, stArg] -> do
          _ <- checkState stArg
          annOps <- refVarOps "annotation" annArg
          actOps <- refVarOps "action" actArg
          lOk <- freshLabel "annok"
          pure ([CLoadRef 1] ++ annOps
            ++ [ CPushInt words, CPushInt refs
               , CInvokeStatic "ghcjvm/rts/AnnotateStackFrame" "push"
                   "(Lghcjvm/rts/Fiber;Ljava/lang/Object;II)Z"
               , CIfNe lOk, CLoadRef 1
               , CInvokeVirtual "ghcjvm/rts/Fiber" "reserveFailed" "()I"
               , CIReturn, CLabel lOk, CLoadRef 1 ]
            ++ actOps
            ++ [ CInvokeStatic "ghcjvm/rts/Apply" "applyVoid"
                   "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I"
               , CIReturn ])
        _ -> refuseGen ("annotateStack# arity: want 3, saw "
          ++ show (length args))
  | otherwise = Nothing
  where
    physical = filter (not . isVoidRep) (map repSpelling reps)
    checkState stArg
      | primStateToken env stArg = pure ()
      | otherwise = refuseGen ("annotateStack# "
          ++ "state argument is not the erased State# token")
    refVarOps _ arg@(MVarArg _) = lowerRArg ctx env arg
    refVarOps what _ = refuseGen ("annotateStack# " ++ what
      ++ " argument must be a variable")
lowerAnnotateTransfer _ _ _ _ _ = Nothing

-- Note [Prompt-tag allocation and control delimiters]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The family is exactly @newPromptTag#@, @prompt#@ and @control0#@
-- (bare primop spellings, full logical arity including the erased
-- @State#@ token), mirroring the Java compiler's @PromptTagFamily@
-- and @ContinuationFamily@ emitters and @Primops.registerPromptTagFamily@
-- \/ @registerContinuationFamily@ specs (@[VOID] -> [VOID,UNLIFTED]@,
-- @[UNLIFTED,LIFTED,VOID] -> [VOID,LIFTED]@ twice) instruction for
-- instruction against the production RTS entries:
--
-- * @newPromptTag# s@: @invokestatic ghcjvm\/rts\/PromptTag.fresh()
-- PromptTag@, delivered as the single @unlifted@ reference via
-- 'deliverR' (the @lowerAtomicMutVar@ terminal shape): @PromptTag@
-- is a header-only identity brand, every call allocates a distinct
-- tag, and no @Fiber@ is bound or charged.
-- * @prompt# tag act s@ \/ @control0# tag h s@: the running fiber
-- (@CLoadRef 1@, the Java @aload(1)@ precedent), the tag on the
-- reference lane with @checkcast ghcjvm\/rts\/PromptTag@, then the
-- action\/handler on the reference lane into
-- @invokestatic ghcjvm\/rts\/PromptTagOps.prompt\/control0(Fiber,
-- PromptTag,Object)int@, with the untouched @Abi@ status returned
-- via @CIReturn@. @PromptTagOps.prompt@ installs the tag-bearing
-- prompt frame and applies the action void; @PromptTagOps.control0@
-- delegates to @ContinuationOps.control0@ and converts exactly the
-- no-matching-prompt faults into the GHC raise. Neither entry is
-- reimplemented here. The Java handlers' @pushReturnFrameIfNeeded@
-- is the wiring caller's pushed continuation at multi position
-- (as for 'lowerCatchTransfer'); tail position retains the
-- caller's frame. No result lane is delivered here: the result
-- arrives through the register bank when the delimiter returns.
--
-- Tag and action\/handler must be variables; the state argument
-- must be the erased token ('primStateToken'). The physical
-- result reps (void filtered here) must be exactly @["unlifted"]@
-- for @newPromptTag#@ and exactly @["lifted"]@ for @prompt#@ (the
-- Java @LIFTED_RESULTS@ pin). @control0#@ is bundle-aware in the
-- Java compiler: its observed bundles are concrete lane lists
-- (@[]@, @["lifted"]@, @["int","double","lifted"]@, ...), never a
-- fixed shape, so the physical bundle must classify via
-- 'resultShape' -- concrete lanes only (@boxed@\/void placeholders
-- refuse) within the frozen per-bank capacity; agreement with the
-- receiving continuation is the wiring caller's strict @MOp@
-- check, never invented here. Anything else refuses fail-closed.
--
-- | Lower one prompt primop as a terminal transfer (see Note
-- [Prompt-tag allocation and control delimiters]). The op is the
-- full 'MstgOp' and the last argument the declared result reps
-- with void included; the physical reps are derived by filtering
-- void here. 'Nothing' means the op is outside the family; a
-- malformed in-family call is @Just (refuseGen ...@).
lowerPromptTransfer :: MCtx -> LEnv -> MstgOp -> [MstgArg] -> [MstgRep] -> Maybe (GenM [COp])
lowerPromptTransfer ctx env (MPrimOp name) args reps
  | name == "newPromptTag#" = Just $ do
      _ <- checkRes ["unlifted"]
      case args of
        [stArg] | primStateToken env stArg ->
          pure (deliverR [CInvokeStatic "ghcjvm/rts/PromptTag" "fresh"
                  "()Lghcjvm/rts/PromptTag;"])
        _ -> refuseGen ("prompt " ++ name ++ " arity/state: want 1"
          ++ " ([State#] with the erased state token), saw "
          ++ show (length args) ++ " args")
  | name == "prompt#" = Just $ do
      _ <- checkRes ["lifted"]
      case args of
        [tagArg, actArg, stArg] -> do
          _ <- checkState stArg
          tagOps <- refVarOps "tag" tagArg
          actOps <- refVarOps "action" actArg
          pure ([CLoadRef 1] ++ tagOps ++ [CCheckCast "ghcjvm/rts/PromptTag"]
            ++ actOps
            ++ [ CInvokeStatic "ghcjvm/rts/PromptTagOps" "prompt"
                   "(Lghcjvm/rts/Fiber;Lghcjvm/rts/PromptTag;Ljava/lang/Object;)I"
               , CIReturn ])
        _ -> refuseGen ("prompt " ++ name ++ " arity: want 3, saw "
          ++ show (length args))
  | name == "control0#" = Just $ do
      _ <- checkBundle
      case args of
        [tagArg, hArg, stArg] -> do
          _ <- checkState stArg
          tagOps <- refVarOps "tag" tagArg
          hOps <- refVarOps "handler" hArg
          pure ([CLoadRef 1] ++ tagOps ++ [CCheckCast "ghcjvm/rts/PromptTag"]
            ++ hOps
            ++ [ CInvokeStatic "ghcjvm/rts/PromptTagOps" "control0"
                   "(Lghcjvm/rts/Fiber;Lghcjvm/rts/PromptTag;Ljava/lang/Object;)I"
               , CIReturn ])
        _ -> refuseGen ("prompt " ++ name ++ " arity: want 3, saw "
          ++ show (length args))
  | otherwise = Nothing
  where
    physical = filter (not . isVoidRep) (map repSpelling reps)
    checkRes want
      | physical == want = pure ()
      | otherwise = refuseGen ("prompt " ++ name ++ " result reps "
          ++ show physical ++ ": want " ++ show want)
    checkBundle = liftEither (case resultShape physical of
      Left why -> Left ("production-rts: prompt " ++ name ++ " result reps "
        ++ show physical ++ ": " ++ why ++ " (" ++ closureCoverage ++ ")")
      Right _ -> Right ())
    checkState stArg
      | primStateToken env stArg = pure ()
      | otherwise = refuseGen ("prompt " ++ name
          ++ " state argument is not the erased State# token")
    refVarOps _ arg@(MVarArg _) = lowerRArg ctx env arg
    refVarOps what _ = refuseGen ("prompt " ++ name ++ " " ++ what
      ++ " argument must be a variable")
lowerPromptTransfer _ _ _ _ _ = Nothing

-- Note [Non-blocking try MVar primops]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The family is exactly @tryPutMVar#@ (single word lane, lowered by
-- 'lowerTryCell') and @tryTakeMVar#@ \/ @tryReadMVar#@ (multi lane,
-- lowered by 'lowerTryCellMulti'), bare primop spellings at full
-- logical arity including the erased @State#@ token, mirroring the
-- Java compiler's @MVarFamily@ non-blocking emitters and the pinned
-- @Primops.registerMVarFamily@ specs (@[UNLIFTED,LIFTED,VOID] ->
-- [VOID,INT]@, and @[UNLIFTED,VOID] -> [VOID,INT,LIFTED]@ twice)
-- instruction for instruction against the production RTS entries:
--
-- * @tryPutMVar# mv x s@: the cell on the reference lane,
--   @checkcast ghcjvm\/rts\/MVar@, the running fiber (@CLoadRef 1@,
--   the Java @aload(1)@ precedent), the value on the reference
--   lane, then @invokevirtual ...MVar.tryPutDirect(Fiber,Object)J@,
--   leaving the single @long@ flag (1 installed, 0 full) on the
--   operand stack. @tryPutDirect@ takes the value by parameter:
--   nothing is staged through @f.r@, no @clearResultBank@ runs,
--   and no @Abi@ status exists to dispatch (its slow arm delegates
--   inside the RTS call). This is the straight-line single-word
--   lane, wired by the caller before 'lowerNewMVar'.
-- * @tryTakeMVar# mv s@ \/ @tryReadMVar# mv s@: the cell (cast as
--   above) and the fiber, then
--   @invokevirtual ...MVar.tryTake\/tryRead(Fiber)I@. The RTS entry
--   itself stages the outcome in the fiber register bank --
--   @f.w[0]@ the 1\/0 flag, @f.r[0]@ the payload on a hit -- and
--   returns an @Abi@ int status. This helper therefore leaves
--   those registers untouched for the caller's continuation (never
--   pops the status into a Java local as the slot emitter does,
--   never re-stages the bank) and emits the complete terminal
--   itself: spill the status to a fresh int slot (labels require
--   an empty operand stack), return every non-@CONTINUE@ status
--   unchanged, and convert @CONTINUE@ (0) to @RETURN@ (2) with a
--   final @CIReturn@ -- exactly the status tail of
--   'lowerMVarTransfer'. No resume frame is installed: the
--   @try*@ entries never park (every RTS path returns
--   @CONTINUE@), so there is no suspension to re-enter.
--
-- Cell and (for put) value must be variables on the reference
-- lane (the Java @aload@ slot requirement; every pinned occurrence
-- is a variable), the state argument must be the erased token
-- ('primStateToken'), and the physical result reps (void
-- filtered) must be exactly @["int"]@ for put and exactly
-- @["int", r]@ with @r@ a single reference rep
-- (@lifted@\/@unlifted@\/@addr@ -- the one @f.r[0]@ lane) for
-- take\/read, as in the pinned corpus (@["int","lifted"]@).
-- Anything else refuses fail-closed below.
lowerTryCell :: MCtx -> LEnv -> String -> [MstgArg] -> [String] -> Maybe (GenM [COp])
lowerTryCell ctx env name args resReps
  | name == "tryPutMVar#" = Just $ do
      _ <- checkRes ["int"]
      case args of
        [cellArg, valArg, stArg] | primStateToken env stArg -> do
          cellOps <- refVarOps "cell" cellArg
          valOps <- refVarOps "value" valArg
          pure (cellOps ++ [CCheckCast "ghcjvm/rts/MVar", CLoadRef 1]
            ++ valOps
            ++ [CInvokeVirtual "ghcjvm/rts/MVar" "tryPutDirect"
                  "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)J"])
        _ -> refuseGen ("mvar " ++ name ++ " arity/state: want 3"
          ++ " ([MVar#, a, State#] with the erased state token), saw "
          ++ show (length args) ++ " args")
  | otherwise = Nothing
  where
    checkRes want
      | resReps == want = pure ()
      | otherwise = refuseGen ("mvar " ++ name ++ " result reps "
          ++ show resReps ++ ": want " ++ show want)
    refVarOps _ arg@(MVarArg _) = lowerRArg ctx env arg
    refVarOps what _ = refuseGen ("mvar " ++ name ++ " " ++ what
      ++ " argument must be a variable")

-- | Lower one multi-result @tryTakeMVar#@ \/ @tryReadMVar#@ as a
-- terminal transfer (see Note [Non-blocking try MVar primops]).
-- The op is the full 'MstgOp' and the last argument the declared
-- result reps with void included; the physical reps are derived
-- by filtering void here. The Fiber results stay in the register
-- bank and the emitted sequence ends in a complete @CIReturn@
-- dispatching on the returned @Abi@ status. 'Nothing' means the
-- op is outside the family; a malformed in-family call is
-- @Just (refuseGen ...@).
lowerTryCellMulti :: MCtx -> LEnv -> MstgOp -> [MstgArg] -> [MstgRep] -> Maybe (GenM [COp])
lowerTryCellMulti ctx env (MPrimOp name) args reps
  | name == "tryTakeMVar#" || name == "tryReadMVar#" = Just $ do
      _ <- checkRes
      case args of
        [cellArg, stArg] -> do
          _ <- checkState stArg
          cellOps <- refVarOps cellArg
          let meth = if name == "tryReadMVar#" then "tryRead" else "tryTake"
          statusTail
            (cellOps ++ [ CCheckCast "ghcjvm/rts/MVar", CLoadRef 1
                        , CInvokeVirtual "ghcjvm/rts/MVar" meth
                            "(Lghcjvm/rts/Fiber;)I" ])
        _ -> refuseGen ("mvar " ++ name ++ " arity: want 2, saw "
          ++ show (length args))
  | otherwise = Nothing
  where
    physical = filter (not . isVoidRep) (map repSpelling reps)
    checkRes
      | physical == ["int", "lifted"]
          || physical == ["int", "unlifted"]
          || physical == ["int", "addr"] = pure ()
      | otherwise = refuseGen ("mvar " ++ name ++ " result reps "
          ++ show physical
          ++ ": want [\"int\"] followed by a single lifted, unlifted"
          ++ " or addr reference")
    checkState stArg
      | primStateToken env stArg = pure ()
      | otherwise = refuseGen ("mvar " ++ name
          ++ " state argument is not the erased State# token")
    refVarOps arg@(MVarArg _) = lowerRArg ctx env arg
    refVarOps _ = refuseGen ("mvar " ++ name
      ++ " cell argument must be a variable")
    -- Terminal status dispatch, as in 'lowerMVarTransfer': the
    -- RTS has already staged f.w[0]\/f.r[0]; return non-CONTINUE
    -- statuses unchanged, convert CONTINUE to RETURN.
    statusTail callOps = do
      slot <- freshSlot SInt
      lCont <- freshLabel "tryc"
      GenM (\st -> Right (callOps
        ++ [ CStoreInt slot, CLoadInt slot, CIfEq lCont
           , CLoadInt slot, CIReturn
           , CLabel lCont, CPushInt 2, CIReturn ], st))
lowerTryCellMulti _ _ _ _ _ = Nothing

-- Note [Empty-cell MVar allocation and emptiness query]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The family is exactly @newMVar#@ and @isEmptyMVar#@ (bare
-- primop spellings, full logical arity including the erased
-- @State#@ token), mirroring the Java compiler's @MVarFamily@
-- non-blocking emitters and @Primops.registerMVarFamily@ specs
-- (@[VOID] -> [VOID,UNLIFTED]@ and @[UNLIFTED,VOID] ->
-- [VOID,INT]@) instruction for instruction:
--
-- * @newMVar# s@: @new ghcjvm\/rts\/MVar@, @dup@, then
--   @invokespecial ghcjvm\/rts\/MVar.<init>()V@, leaving the
--   single @unlifted@ reference to a fresh EMPTY cell
--   (@MVar.state@ starts @EMPTY@). There is no value argument:
--   @newMVar#@ allocates the empty cell only, exactly as the
--   Java emitter's zero physical argument slots state. No
--   @AllocationCharge@ entry exists for @MVar@ (the charge
--   wrappers cover new byte arrays only) and the @()V@
--   constructor binds no @Fiber@\/@Thread@, so nothing is
--   charged and no fiber is loaded; inventing either would not
--   match the registered production RTS entry.
-- * @isEmptyMVar# mv s@: the cell on the reference lane,
--   @checkcast ghcjvm\/rts\/MVar@, then
--   @invokevirtual ...MVar.isEmpty()Z@ widened by @i2l@,
--   leaving a single @long@ (1 for empty, 0 for full, the
--   RTS's own @!isFull()@ over an acquire read). @isEmpty@
--   takes no @Fiber@ argument (unlike the @try*@ entries,
--   which are outside this family and are never emitted here).
--
-- The state argument emits no lane and must be the erased
-- token ('primStateToken'); the cell must be a variable (the
-- ANF shape). Result reps arrive already void-filtered, so
-- @newMVar#@ is exactly @["unlifted"]@ and @isEmptyMVar#@
-- exactly @["int"]@; anything else, a wrong arity, a
-- non-token state, or a non-variable cell refuses
-- fail-closed below.
lowerNewMVar :: MCtx -> LEnv -> String -> [MstgArg] -> [String] -> Maybe (GenM [COp])
lowerNewMVar ctx env name args resReps
  | name == "newMVar#" = Just $ do
      _ <- checkRes ["unlifted"]
      case args of
        [stArg] | primStateToken env stArg -> pure
          [CNew "ghcjvm/rts/MVar", CDup
          , CInvokeSpecial "ghcjvm/rts/MVar" "<init>" "()V"]
        _ -> refuseGen ("mvar " ++ name ++ " arity/state: want 1"
          ++ " ([State#] with the erased state token), saw "
          ++ show (length args) ++ " args")
  | name == "isEmptyMVar#" = Just $ do
      _ <- checkRes ["int"]
      case args of
        [cellArg, stArg] | primStateToken env stArg -> do
          cellOps <- refVarOps cellArg
          pure (cellOps ++ [CCheckCast "ghcjvm/rts/MVar"
            , CInvokeVirtual "ghcjvm/rts/MVar" "isEmpty" "()Z"
            , CI2L])
        _ -> refuseGen ("mvar " ++ name ++ " arity/state: want 2"
          ++ " ([MVar#, State#] with the erased state token), saw "
          ++ show (length args) ++ " args")
  | otherwise = Nothing
  where
    checkRes want
      | resReps == want = pure ()
      | otherwise = refuseGen ("mvar " ++ name ++ " result reps "
          ++ show resReps ++ ": want " ++ show want)
    refVarOps arg@(MVarArg _) = lowerRArg ctx env arg
    refVarOps _ = refuseGen ("mvar " ++ name
      ++ " cell argument must be a variable")

-- Note [Fork, kill and yield are terminal transfers]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The family is exactly @fork#@, @forkOn#@, @killThread#@ and
-- @yield#@ (bare primop spellings, full logical arity including the
-- erased @State#@ token), mirroring the Java compiler's
-- @ForkFamily@, @ThreadFamily.emitKillThreadBlocking@ and
-- @ConcurrencyFamily.emitYieldBlocking@ against the RTS entries
-- @ForkOps.fork@\/@forkOn@ and @KillThreadOps.killThread@ exactly:
--
-- * @fork# action s@: @Fiber@ (local 1) plus the action on the
--   reference lane into @ForkOps.fork(Fiber,Object)ThreadId@, the
--   holder staged into @f.r[0]@, then @RETURN@ (2). @forkOn# cpu
--   action s@ adds the @Int#@ CPU on the word lane
--   (@lowerWArg@; @ForkOps@ itself reduces it with floor-mod
--   semantics over the capability count). Neither fork parks or enters the action on
--   the parent fiber (the child boot applies it), installs no
--   @f.next@, and clears no bank beyond overwriting @r[0]@.
-- * @killThread# tid exc s@: clear the result bank, install
--   @ContinueResume.frame()@ into @Fiber.next@ BEFORE the handshake
--   (@KillThreadOps@ requires a sender continuation for every
--   cross-fiber park), then @KillThreadOps.killThread(Fiber,Object,
--   Object)int@. The status is spilled to a fresh int slot (labels
--   need an empty operand stack here): @BLOCK@ (3) and @RAISE@ (5,
--   self-kill) return unchanged, and every other status -- in
--   practice only @CONTINUE@ (0), the sole remaining value the RTS
--   entry returns -- clears the bank again and returns @RETURN@
--   (2), exactly the Java fall-through. The kill is never reissued
--   on resume and never busy-polled.
-- * @yield# s@: no RTS call at all. Install
--   @ContinueResume.frame()@ into @Fiber.next@, then return
--   @YIELD@ (4) directly; the scheduler re-readies this fiber and
--   @ContinueResume@ returns @RETURN@ into the caller's pushed
--   continuation. No bank clear (live registers already hold the
--   resumed state) and no @Thread.yield@ or spin loop.
--
-- Every path ends in @CIReturn@ carrying a real @Abi@ status; no
-- value is left for a non-terminal caller. Action, thread-id and
-- exception arguments must be variables on the reference lane (the
-- Java @argVal@ reference-local requirement; a literal, word or
-- void variable would need a forcing machine this terminal helper
-- does not own, so it refuses), the state argument must be the
-- erased token ('primStateToken'), and the CPU argument must ride
-- the word lane. Unsound shapes refused rather than approximated:
-- a non-variable or non-reference action\/tid\/exception, a
-- reference or non-numeric CPU, a non-token state, any arity other
-- than the pinned one, and physical result reps other than exactly
-- @["unlifted"]@ (fork\/forkOn: the @ThreadId#@ holder) or @[]@
-- (kill\/yield: state only). This helper installs no return frame
-- of its own; the wiring caller pushes one for non-tail positions.
-- @threadStatus#@ and the other thread queries are outside this
-- family ('Nothing' here).
--
-- | Lower one fork\/kill\/yield primop as a terminal transfer
-- (see Note [Fork, kill and yield are terminal transfers]).
-- The op is the full 'MstgOp' and the last argument the declared
-- result reps with void included; the physical reps are derived
-- by filtering void here. 'Nothing' means the op is outside the
-- family; a malformed in-family call is @Just (refuseGen ...@).
lowerForkTransfer :: MCtx -> LEnv -> MstgOp -> [MstgArg] -> [MstgRep] -> Maybe (GenM [COp])
lowerForkTransfer ctx env (MPrimOp name) args reps
  | name == "fork#" = Just $ do
      _ <- checkRes ["unlifted"]
      case args of
        [actArg, stArg] -> do
          _ <- checkState stArg
          actOps <- refVarOps "action" actArg
          pure ([ CLoadRef 1, CGetField "ghcjvm/rts/Fiber" "r" "[Ljava/lang/Object;"
                , CPushInt 0, CLoadRef 1 ] ++ actOps
              ++ [ CInvokeStatic "ghcjvm/rts/ForkOps" "fork"
                     "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)Lghcjvm/rts/ThreadId;"
                 , CAStoreR, CPushInt 2, CIReturn ])
        _ -> refuseGen ("fork " ++ name ++ " arity: want 2, saw "
          ++ show (length args))
  | name == "forkOn#" = Just $ do
      _ <- checkRes ["unlifted"]
      case args of
        [cpuArg, actArg, stArg] -> do
          _ <- checkState stArg
          cpuOps <- case cpuArg of
            MLitArg (NumberLit "int" _) -> lowerWArg ctx env cpuArg
            MVarArg v | maybe True (== "int") (lookup (locKey v) (leFormalReps env)) ->
              lowerWArg ctx env cpuArg
            _ -> refuseGen "forkOn# CPU requires Int#"
          actOps <- refVarOps "action" actArg
          pure ([ CLoadRef 1, CGetField "ghcjvm/rts/Fiber" "r" "[Ljava/lang/Object;"
                , CPushInt 0, CLoadRef 1 ] ++ cpuOps ++ actOps
              ++ [ CInvokeStatic "ghcjvm/rts/ForkOps" "forkOn"
                     "(Lghcjvm/rts/Fiber;JLjava/lang/Object;)Lghcjvm/rts/ThreadId;"
                 , CAStoreR, CPushInt 2, CIReturn ])
        _ -> refuseGen ("fork " ++ name ++ " arity: want 3, saw "
          ++ show (length args))
  | name == "killThread#" = Just $ do
      _ <- checkRes []
      case args of
        [tidArg, excArg, stArg] -> do
          _ <- checkState stArg
          tidOps <- refVarOps "ThreadId#" tidArg
          excOps <- refVarOps "exception" excArg
          status <- freshSlot SInt
          lBlock <- freshLabel "killblock"
          lRaise <- freshLabel "killraise"
          pure (clearBank ++ installFrame
            ++ [CLoadRef 1] ++ tidOps ++ excOps
            ++ [ CInvokeStatic "ghcjvm/rts/KillThreadOps" "killThread"
                   "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)I"
               , CStoreInt status
               , CLoadInt status, CPushInt 3, CIfCmpEq lBlock
               , CLoadInt status, CPushInt 5, CIfCmpEq lRaise ]
            ++ clearBank
            ++ [ CPushInt 2, CIReturn
               , CLabel lBlock, CPushInt 3, CIReturn
               , CLabel lRaise, CPushInt 5, CIReturn ])
        _ -> refuseGen ("fork killThread# expects ThreadId#, exception,"
          ++ " and State# arguments (arity: want 3, saw "
          ++ show (length args) ++ ")")
  | name == "yield#" = Just $ do
      _ <- checkRes []
      case args of
        [stArg] | primStateToken env stArg ->
          pure (installFrame ++ [CPushInt 4, CIReturn])
        _ -> refuseGen ("fork yield# expects a State# argument"
          ++ " (arity/state: want 1 erased-token arg, saw "
          ++ show (length args) ++ ")")
  | otherwise = Nothing
  where
    physical = filter (not . isVoidRep) (map repSpelling reps)
    checkRes want
      | physical == want = pure ()
      | otherwise = refuseGen ("fork " ++ name ++ " result reps "
          ++ show physical ++ ": want " ++ show want)
    checkState stArg
      | primStateToken env stArg = pure ()
      | otherwise = refuseGen ("fork " ++ name
          ++ " state argument is not the erased State# token")
    refVarOps _ arg@(MVarArg _) = lowerRArg ctx env arg
    refVarOps what _ = refuseGen ("fork " ++ name ++ " " ++ what
      ++ " argument must be a variable")
    clearBank =
      [ CLoadRef 1
      , CInvokeVirtual "ghcjvm/rts/Fiber" "clearResultBank" "()V" ]
    installFrame =
      [ CLoadRef 1
      , CInvokeStatic "ghcjvm/rts/ContinueResume" "frame" "()Lghcjvm/rts/Info;"
      , CPutField "ghcjvm/rts/Fiber" "next" "Lghcjvm/rts/Info;" ]
lowerForkTransfer _ _ _ _ _ = Nothing

-- Note [Blocking MVar primops are terminal transfers]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The family is exactly @takeMVar#@, @readMVar#@ and @putMVar#@
-- (bare primop spellings, full logical arity including the erased
-- @State#@ token): @MVar# -> State# -> (# State#, a #)@, the same
-- for @readMVar#@, and @MVar# -> a -> State# -> State#@ (pinned
-- Java @Primops.registerMVarFamily@ specs). These primops BLOCK,
-- so unlike the straight-line state families below they never
-- leave a value on the operand stack: every success and failure
-- path ends in @CIReturn@ (a terminal transfer). The caller
-- wires that transfer at tail position and under an already
-- pushed multi continuation; this helper installs no return
-- frame of its own.
--
-- The emitted sequence mirrors the Java compiler's slow-path
-- @MVarFamily.emitMVarBlocking@ suspension protocol exactly
-- (the synchronous @try*SyncFast@ probe is an optimisation that
-- duplicates the continuation and is therefore the wiring
-- caller's business, never this terminal helper's; the slow
-- @take@/@read@/@put@ entries carry their own lock-free claim):
--
-- * take\/read install @ContinueResume.frame()@ into
--   @Fiber.next@ first (the RTS itself restages
--   @MVarPutResume.takeFrame@\/@readFrame@ with @r[1]@ when it
--   parks), then reload the cell, @checkcast ghcjvm\/rts\/MVar@,
--   load the fiber and @invokevirtual MVar.take\/read@.
-- * put first calls @Fiber.clearResultBank()@ (its live state is
--   already explicit on the pushed continuation), installs
--   @MVarPutResume.frame()@ into @Fiber.next@, stages the cell
--   into @f.r[0]@ and the value into @f.r[1]@ (the bank slots
--   @MVar.put@\/@MVarPutResume@ own), then reloads the cell,
--   casts, loads the fiber and @invokevirtual MVar.put@.
-- * The returned @Abi@ status is spilled to a fresh int slot
--   (this kernel's label discipline requires an empty operand
--   stack at every label): @CONTINUE@ (0) converts to
--   @RETURN@ (2) and returns, delivering take\/read's payload
--   already staged in @f.r[0]@ by the RTS (or void for put);
--   every other status -- @BLOCK@ (3) parking, or any yield or
--   fault status -- is reloaded and returned unchanged. Blocking
--   is never collapsed into a fabricated success and no yield is
--   swallowed, matching the Java @BLOCK@-propagation leg; the
--   installed resume frame re-enters through
--   @ContinueResume@\/@MVarPutResume@ on wake, which returns
--   @RETURN@ to the pushed continuation (or re-parks).
--
-- Cell and (for put) value must be variables on the reference
-- lane (the Java @argVal@ reference-local requirement; every
-- pinned occurrence is a variable), the state argument must be
-- the erased token ('primStateToken'), and the physical result
-- reps (void filtered) must be exactly one reference rep
-- (@lifted@\/@unlifted@\/@addr@) for take\/read or empty for
-- put. Word-valued payloads would need a word-lane target the
-- Java @\[VOID, LIFTED\]@\/@\[VOID\]@ specs do not admit and are
-- refused, never approximated. @newMVar#@ and the @try*@ /
-- @isEmptyMVar#@ lanes are outside this family: 'Nothing' here,
-- refused or lowered by the caller's own path.

-- | Lower one blocking @MVar#@ primop as a terminal transfer
-- (see Note [Blocking MVar primops are terminal transfers]).
-- The op is the full 'MstgOp' and the last argument the declared
-- result reps with void included; the physical reps are derived
-- by filtering void here. 'Nothing' means the op is outside the
-- family; a malformed in-family call is @Just (refuseGen ...@).
lowerMVarTransfer :: MCtx -> LEnv -> MstgOp -> [MstgArg] -> [MstgRep] -> Maybe (GenM [COp])
lowerMVarTransfer ctx env (MPrimOp name) args reps
  | name == "takeMVar#" || name == "readMVar#" = Just $ do
      _ <- checkValueRes
      case args of
        [cellArg, stArg] -> do
          _ <- checkState stArg
          cellOps <- refVarOps "cell" cellArg
          let meth = if name == "readMVar#" then "read" else "take"
          statusTail
            (installFrame "ghcjvm/rts/ContinueResume"
              ++ cellOps
              ++ [ CCheckCast "ghcjvm/rts/MVar", CLoadRef 1
                 , CInvokeVirtual "ghcjvm/rts/MVar" meth
                     "(Lghcjvm/rts/Fiber;)I" ])
        _ -> refuseGen ("mvar " ++ name ++ " arity: want 2, saw "
          ++ show (length args))
  | name == "putMVar#" = Just $ do
      _ <- checkRes []
      case args of
        [cellArg, valArg, stArg] -> do
          _ <- checkState stArg
          cellOps <- refVarOps "cell" cellArg
          valOps <- refVarOps "value" valArg
          statusTail
            ([ CLoadRef 1
             , CInvokeVirtual "ghcjvm/rts/Fiber" "clearResultBank" "()V" ]
              ++ installFrame "ghcjvm/rts/MVarPutResume"
              ++ stageBank 0 cellOps ++ stageBank 1 valOps
              ++ cellOps
              ++ [ CCheckCast "ghcjvm/rts/MVar", CLoadRef 1
                 , CInvokeVirtual "ghcjvm/rts/MVar" "put"
                     "(Lghcjvm/rts/Fiber;)I" ])
        _ -> refuseGen ("mvar " ++ name ++ " arity: want 3, saw "
          ++ show (length args))
  | otherwise = Nothing
  where
    physical = filter (not . isVoidRep) (map repSpelling reps)
    checkRes want
      | physical == want = pure ()
      | otherwise = refuseGen ("mvar " ++ name ++ " result reps "
          ++ show physical ++ ": want " ++ show want)
    checkValueRes
      | physical `elem` [["lifted"], ["unlifted"], ["addr"]] = pure ()
      | otherwise = refuseGen ("mvar " ++ name ++ " result reps "
          ++ show physical
          ++ ": want a single lifted, unlifted or addr reference"
          ++ " (word-valued MVar payloads are refused)")
    checkState stArg
      | primStateToken env stArg = pure ()
      | otherwise = refuseGen ("mvar " ++ name
          ++ " state argument is not the erased State# token")
    refVarOps _ arg@(MVarArg _) = lowerRArg ctx env arg
    refVarOps what _ = refuseGen ("mvar " ++ name ++ " " ++ what
      ++ " argument must be a variable")
    installFrame owner =
      [ CLoadRef 1
      , CInvokeStatic owner "frame" "()Lghcjvm/rts/Info;"
      , CPutField "ghcjvm/rts/Fiber" "next" "Lghcjvm/rts/Info;" ]
    stageBank ix ops =
      [ CLoadRef 1, CGetField "ghcjvm/rts/Fiber" "r" "[Ljava/lang/Object;"
      , CPushInt ix ] ++ ops ++ [CAStoreR]
    -- Terminal status dispatch: spill the @Abi@ status, return
    -- every non-CONTINUE status unchanged (BLOCK parks through
    -- the installed resume frame), convert CONTINUE to RETURN.
    statusTail callOps = do
      slot <- freshSlot SInt
      lCont <- freshLabel "mvc"
      GenM (\st -> Right (callOps
        ++ [ CStoreInt slot, CLoadInt slot, CIfEq lCont
           , CLoadInt slot, CIReturn
           , CLabel lCont, CPushInt 2, CIReturn ], st))
lowerMVarTransfer _ _ _ _ _ = Nothing

-- Note [Blocking waits and delay are terminal transfers]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The family is exactly @waitRead#@, @waitWrite#@ and @delay#@
-- (bare primop spellings, full logical arity including the erased
-- @State#@ token): @Int# -> State# -> State#@ (pinned Java
-- @Primops@ specs for the fd-wait and delay rows). These primops
-- BLOCK, so every path ends in @CIReturn@ carrying a real @Abi@
-- status (a terminal transfer, like 'lowerMVarTransfer'); this
-- helper installs no return frame of its own -- the wiring caller
-- pushes one for non-tail positions and owns the strict
-- result-rep check at the @MOp@.
--
-- The emitted sequences mirror the Java emitters exactly:
--
-- * @waitRead#@ \/ @waitWrite#@ (@FdWaitFamily.emitWaitBlocking@):
--   @Fiber.clearResultBank()@, install @ContinueResume.frame()@
--   into @Fiber.next@ BEFORE the call, then the fiber and the
--   @Int#@ fd on the word lane into
--   @FdWaitOps.waitRead@(Fiber;J)@I@ \/ @waitWrite@. The status is
--   spilled to a fresh int slot (labels here need an empty operand
--   stack): @CONTINUE@ (0) clears the bank again and returns
--   @RETURN@ (2) into the pushed continuation, while every other
--   status -- @BLOCK@ (3) parking (the installed resume frame
--   re-enters on wake), @RAISE@ (5, bad fd), @FAULT@ (9), or any
--   other yield -- is reloaded and returned unchanged. Blocking is
--   never collapsed into a fabricated success.
-- * @delay#@ (@DelayFamily.emitDelayBlocking@ against
--   @Delay.delayUs(Fiber,J)I@): install @ContinueResume.frame()@
--   into @Fiber.next@ BEFORE the call, then the fiber and the
--   @Int#@ microseconds on the word lane. There is no bank clear
--   on this leg and no @CONTINUE@ outcome (@Delay.delayUs@ parks
--   and returns @BLOCK@, or fails closed: pre-park async delivery
--   returns @RAISE@, a missing timer service returns @FAULT@):
--   the status is spilled and returned unchanged on every path,
--   exactly the Java @dup@\/compare fall-through, with the
--   @BLOCK@ arm resuming through the installed frame.
--
-- The @Int#@ argument must ride the word lane as an @int@ variable
-- or an @int@ literal (the Java @argVal@ non-reference requirement;
-- a reference, word-lane or non-@int@ argument refuses), the
-- state argument must be the erased token ('primStateToken'), and
-- the physical result reps (void filtered) must be exactly @[]@
-- (state only). Every other name is outside this family:
-- 'Nothing' here.

-- | Lower one blocking wait\/delay primop as a terminal transfer
-- (see Note [Blocking waits and delay are terminal transfers]).
-- The op is the full 'MstgOp' and the last argument the declared
-- result reps with void included; the physical reps are derived
-- by filtering void here. 'Nothing' means the op is outside the
-- family; a malformed in-family call is @Just (refuseGen ...@).
lowerWaitTransfer :: MCtx -> LEnv -> MstgOp -> [MstgArg] -> [MstgRep] -> Maybe (GenM [COp])
lowerWaitTransfer ctx env (MPrimOp name) args reps
  | name == "waitRead#" || name == "waitWrite#" = Just $ do
      _ <- checkRes
      case args of
        [fdArg, stArg] -> do
          _ <- checkState stArg
          fdOps <- intOps "fd" fdArg
          slot <- freshSlot SInt
          lCont <- freshLabel "waitcont"
          let meth = if name == "waitWrite#" then "waitWrite" else "waitRead"
          pure (clearBank ++ installFrame
            ++ [CLoadRef 1] ++ fdOps
            ++ [ CInvokeStatic "ghcjvm/rts/FdWaitOps" meth
                   "(Lghcjvm/rts/Fiber;J)I"
               , CStoreInt slot, CLoadInt slot, CIfEq lCont
               , CLoadInt slot, CIReturn
               , CLabel lCont ]
            ++ clearBank ++ [CPushInt 2, CIReturn])
        _ -> refuseGen ("wait " ++ name ++ " arity: want 2, saw "
          ++ show (length args))
  | name == "delay#" = Just $ do
      _ <- checkRes
      case args of
        [usArg, stArg] -> do
          _ <- checkState stArg
          usOps <- intOps "microseconds" usArg
          slot <- freshSlot SInt
          pure (installFrame
            ++ [CLoadRef 1] ++ usOps
            ++ [ CInvokeStatic "ghcjvm/rts/Delay" "delayUs"
                   "(Lghcjvm/rts/Fiber;J)I"
               , CStoreInt slot, CLoadInt slot, CIReturn ])
        _ -> refuseGen ("wait " ++ name ++ " arity: want 2, saw "
          ++ show (length args))
  | otherwise = Nothing
  where
    physical = filter (not . isVoidRep) (map repSpelling reps)
    checkRes
      | null physical = pure ()
      | otherwise = refuseGen ("wait " ++ name ++ " result reps "
          ++ show physical ++ ": want [] (state only)")
    checkState stArg
      | primStateToken env stArg = pure ()
      | otherwise = refuseGen ("wait " ++ name
          ++ " state argument is not the erased State# token")
    intOps what arg = case arg of
      MLitArg (NumberLit "int" _) -> lowerWArg ctx env arg
      MVarArg v | maybe True (== "int") (lookup (locKey v) (leFormalReps env)) ->
        lowerWArg ctx env arg
      _ -> refuseGen ("wait " ++ name ++ " " ++ what ++ " requires Int#")
    clearBank =
      [ CLoadRef 1
      , CInvokeVirtual "ghcjvm/rts/Fiber" "clearResultBank" "()V" ]
    installFrame =
      [ CLoadRef 1
      , CInvokeStatic "ghcjvm/rts/ContinueResume" "frame" "()Lghcjvm/rts/Info;"
      , CPutField "ghcjvm/rts/Fiber" "next" "Lghcjvm/rts/Info;" ]
lowerWaitTransfer _ _ _ _ _ = Nothing

-- Note [Stateful TVar primops are straight-line Stm calls]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The family is exactly @newTVar#@, @readTVar#@, @readTVarIO#@
-- and @writeTVar#@ (bare primop spellings, full logical arity
-- including the erased @State#@ token): @a -> State# ->
-- (# State#, TVar# #)@, @TVar# -> State# -> (# State#, a #)@ for
-- both reads, and @TVar# -> a -> State# -> State#@
-- (@Primops.registerStmFamily@ specs). Each sequence mirrors
-- the Java compiler's @StmFamily@ TVar emitters instruction for
-- instruction: @newTVar#@ is the value on the reference lane,
-- then @invokestatic ghcjvm\/rts\/Stm.newTVar(Object)TVar@,
-- leaving the single @unlifted@ cell reference; @readTVarIO#@
-- is the cell, @checkcast ghcjvm\/rts\/TVar@, then
-- @invokestatic ...Stm.readTVarIO(TVar)Object@, leaving the
-- single boxed reference value; @readTVar#@ additionally loads
-- the fiber (@aload 1@) first and calls
-- @Stm.readTVar(Fiber,TVar)Object@; @writeTVar#@ is fiber, cell,
-- @checkcast@, value, then
-- @invokestatic ...Stm.writeTVar(Fiber,TVar,Object)V@, leaving
-- an empty stack. None of these is a terminal transfer: the
-- RTS entries return their value (or void) directly and never
-- an @Abi@ status, block, or park -- their only failure modes
-- are the RTS's own synchronous throws (@readTVar#\/
-- @writeTVar#@ outside @atomically#@, null cell\/value), so no
-- @CIReturn@ is emitted here and no @lowerTVarTransfer@
-- sibling is needed. Ordering is the RTS's own and is neither
-- strengthened nor weakened here: @readTVarIO#@ is the
-- acquire raw read, @readTVar#\/writeTVar#@ ride the current
-- transaction installed by the caller's @atomically#@ frame,
-- and @newTVar#@ publishes only through the caller's own store
-- of the cell reference (INV-RTS-004). The payload is boxed
-- levity exactly as in the Java compiler (@Admission.
-- tvarBoxedShape@, @Codegen.tvarBoxedBackstop@): the
-- @newTVar#@ initial and @writeTVar#@ value, and both read
-- results, are a single @lifted@ or @unlifted@ reference --
-- word, @addr@ and void lanes refuse fail-closed below, never
-- approximated (an @addr@ payload would otherwise silently
-- store). Cell and payload must be variables; a payload whose
-- declared formal rep is known and not boxed refuses here,
-- an unknown rep (top-level constructor cell\/value) defers to
-- 'lowerRArg', which refuses word-lane and void variables. The
-- state argument emits no lane and must be the erased token
-- ('primStateToken'); a mismatched physical result rep or any
-- other arity refuses fail-closed. @atomically#@, @retry#@,
-- @catchRetry#@ and @catchSTM#@ are outside this family:
-- 'Nothing' here, excluded by design (the caller's own control
-- transfer paths own them).

-- | Lower one stateful @TVar#@ primop. The name is the bare
-- primop spelling and the last argument is the exact physical
-- result reps with void filtered out. 'Nothing' means the name
-- is outside the family; a malformed in-family call is
-- @Just (refuseGen ...@).
lowerStateTVars :: MCtx -> LEnv -> String -> [MstgArg] -> [String] -> Maybe (GenM [COp])
lowerStateTVars ctx env name args resReps
  | name == "newTVar#" = Just $ do
      _ <- checkRes ["unlifted"]
      case args of
        [valArg, stArg] -> do
          _ <- checkState stArg
          valOps <- boxedVarOps "value" valArg
          pure (valOps ++ [CInvokeStatic "ghcjvm/rts/Stm" "newTVar"
            "(Ljava/lang/Object;)Lghcjvm/rts/TVar;"])
        _ -> refuseGen ("tvar " ++ name ++ " arity: want 2, saw "
          ++ show (length args))
  | name == "readTVarIO#" || name == "readTVar#" = Just $ do
      _ <- checkResBoxed
      case args of
        [cellArg, stArg] -> do
          _ <- checkState stArg
          cellOps <- refVarOps "cell" cellArg
          let (fiberOps, meth, desc)
                | name == "readTVar#" =
                    ([CLoadRef 1], "readTVar"
                    , "(Lghcjvm/rts/Fiber;Lghcjvm/rts/TVar;)Ljava/lang/Object;")
                | otherwise =
                    ([], "readTVarIO"
                    , "(Lghcjvm/rts/TVar;)Ljava/lang/Object;")
          pure (fiberOps ++ cellOps ++ [CCheckCast "ghcjvm/rts/TVar"
            , CInvokeStatic "ghcjvm/rts/Stm" meth desc])
        _ -> refuseGen ("tvar " ++ name ++ " arity: want 2, saw "
          ++ show (length args))
  | name == "writeTVar#" = Just $ do
      _ <- checkRes []
      case args of
        [cellArg, valArg, stArg] -> do
          _ <- checkState stArg
          cellOps <- refVarOps "cell" cellArg
          valOps <- boxedVarOps "value" valArg
          pure ([CLoadRef 1] ++ cellOps ++ [CCheckCast "ghcjvm/rts/TVar"]
            ++ valOps
            ++ [CInvokeStatic "ghcjvm/rts/Stm" "writeTVar"
                  "(Lghcjvm/rts/Fiber;Lghcjvm/rts/TVar;Ljava/lang/Object;)V"])
        _ -> refuseGen ("tvar " ++ name ++ " arity: want 3, saw "
          ++ show (length args))
  | otherwise = Nothing
  where
    checkRes want
      | resReps == want = pure ()
      | otherwise = refuseGen ("tvar " ++ name ++ " result reps "
          ++ show resReps ++ ": want " ++ show want)
    checkResBoxed
      | resReps == ["lifted"] || resReps == ["unlifted"] = pure ()
      | otherwise = refuseGen ("tvar " ++ name ++ " result reps "
          ++ show resReps
          ++ ": want a single lifted or unlifted (boxed) reference"
          ++ " (word and addr payloads are refused)")
    checkState stArg
      | primStateToken env stArg = pure ()
      | otherwise = refuseGen ("tvar " ++ name
          ++ " state argument is not the erased State# token")
    -- Cell is a variable on the reference lane (the ANF shape
    -- of every pinned occurrence); word-lane or void variables
    -- are refused by 'lowerRArg'.
    refVarOps _ arg@(MVarArg _) = lowerRArg ctx env arg
    refVarOps what _ = refuseGen ("tvar " ++ name ++ " " ++ what
      ++ " argument must be a variable")
    -- Payload additionally carries the boxed-levity pin when
    -- its formal rep is declared: a known non-boxed lane
    -- (word, addr, void) refuses here instead of riding the
    -- reference lane into the RTS Object parameter.
    boxedVarOps what arg@(MVarArg ident)
      | Just actual <- lookup (locKey ident) (leFormalReps env)
        , actual `notElem` ["lifted", "unlifted"] =
          refuseGen ("tvar " ++ name ++ " " ++ what
            ++ " argument " ++ miName ident ++ " is a " ++ actual
            ++ " lane, want lifted/unlifted (boxed)")
      | otherwise = refVarOps what arg
    boxedVarOps what _ = refuseGen ("tvar " ++ name ++ " " ++ what
      ++ " argument must be a variable")


-- Note [Reference CAS primops are terminal transfers]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The family is exactly @casArray#@, @casSmallArray#@ and
-- @casMutVar#@ (bare primop spellings, full logical arity including
-- the erased @State#@ token), confirmed on the real
-- @GHC.Internal.PrimopWrappers@ documents and the pinned corpus:
-- @arr -> ix -> old -> new -> State# -> (# State#, Int#, a #)@ and
-- @mv -> old -> new -> State# -> (# State#, Int#, a #)@, physical
-- result @["int", <reference>]@ (the @void@ state result filtered;
-- @0#@ = swapped, @1#@ = no swap, and the reference result is the
-- final cell value: the update on a swap, the previous value on a
-- miss, exactly as the pinned Java @Primops@ specs state).
--
-- Each sequence mirrors the Java @ArrayFamily@ \/ @MutVarFamily@ CAS
-- emitters instruction for instruction, calling only the RTS
-- @compareAndExchange@ entries (no barrier, ordering or strength is
-- added, weakened or emulated here -- the acquire read and volatile
-- VarHandle commit, and the bounds refusal for arrays, live inside
-- those entries): the carrier behind its @checkcast@
-- (@ghcjvm\/rts\/HsArray@ for both array twins, with the index on
-- the exact-int lane, or @ghcjvm\/rts\/MutVar@), then old, then new,
-- then @invokevirtual ...compareAndExchange@. The returned
-- @prev@ is spilled to a fresh reference slot (the production label
-- discipline needs an empty operand stack at every label) and the
-- success verdict is the Java emitters' two-step exact reference
-- equality: first the raw-identity fast path
-- (@prev@ @if_acmpeq@ old), which proves the match with zero calls,
-- then, only on a raw miss, the holder-transparent resolve of both
-- sides through @ghcjvm\/rts\/Thunk.derefLinkHolder@ -- the same
-- match the RTS entries commit against, so both steps always agree
-- and stored\/returned values themselves stay raw. On a miss the
-- flag lane is @1@ and the witness is the raw @prev@; on a swap the
-- flag lane is @0@ and the witness is the update argument.
--
-- Because the result is delivered through the register bank, every
-- path is a TERMINAL transfer ending in @CIReturn@ (@RETURN@): the
-- flag is stored as a @long@ into @Fiber.w[0]@ and the witness into
-- @Fiber.r[0]@ (the lanes are numbered independently, per-lane
-- register order), leaving an empty operand stack. The caller
-- wires that transfer at tail position and under an already pushed
-- multi continuation and strict-checks the result shape there; this
-- helper installs no return frame of its own.
--
-- Carrier, old and new must be variables on the reference lane (the
-- ANF shape of every pinned occurrence, and the Java @aload@ slot
-- requirement), the state argument must be the erased token
-- ('primStateToken'), the index must ride the word lane, and the
-- physical result reps (void filtered here) must be exactly
-- @["int", r]@ with @r@ a single reference rep (@lifted@\/
-- @unlifted@\/@addr@, the levpoly witness). Word-valued payloads
-- would need a word-lane target the pinned specs do not admit and
-- are refused, never approximated.

-- | Lower one reference CAS primop as a terminal transfer (see
-- Note [Reference CAS primops are terminal transfers]). The op is
-- the full 'MstgOp' and the last argument the declared result reps
-- with void included; the physical reps are derived by filtering
-- void here. 'Nothing' means the op is outside the family; a
-- malformed in-family call is @Just (refuseGen ...@).
lowerCasTransfer :: MCtx -> LEnv -> MstgOp -> [MstgArg] -> [MstgRep] -> Maybe (GenM [COp])
lowerCasTransfer ctx env (MPrimOp name) args reps
  | name == "casMutVar#" = Just $ do
      _ <- checkRes
      case args of
        [cellArg, oldArg, newArg, stArg] -> do
          _ <- checkState stArg
          cellOps <- refVarOps "cell" cellArg
          oldOps <- refVarOps "old" oldArg
          newOps <- refVarOps "new" newArg
          -- Preserve identity even when lowering the operand constructs
          -- a fresh PAP. Report the exact objects used by the exchange.
          oldSlot <- freshSlot SRef
          newSlot <- freshSlot SRef
          prevSlot <- freshSlot SRef
          lOk <- freshLabel "casok"
          lDone <- freshLabel "casdone"
          pure (oldOps ++ [CStoreRef oldSlot] ++ newOps ++ [CStoreRef newSlot]
            ++ terminal prevSlot lOk lDone [CLoadRef oldSlot] [CLoadRef newSlot]
            (cellOps ++ [CCheckCast "ghcjvm/rts/MutVar"] ++ [CLoadRef oldSlot, CLoadRef newSlot]
              ++ [ CInvokeVirtual "ghcjvm/rts/MutVar" "compareAndExchange"
                     "(Ljava/lang/Object;Ljava/lang/Object;)Ljava/lang/Object;" ]))
        _ -> refuseGen ("cas " ++ name ++ " arity: want 4, saw "
          ++ show (length args))
  | name == "casArray#" || name == "casSmallArray#" = Just $ do
      _ <- checkRes
      case args of
        [arrArg, idxArg, oldArg, newArg, stArg] -> do
          _ <- checkState stArg
          arrOps <- refVarOps "array" arrArg
          idxOps <- lowerWArg ctx env idxArg
          oldOps <- refVarOps "old" oldArg
          newOps <- refVarOps "new" newArg
          -- Preserve identity even when lowering the operand constructs
          -- a fresh PAP. Report the exact objects used by the exchange.
          oldSlot <- freshSlot SRef
          newSlot <- freshSlot SRef
          prevSlot <- freshSlot SRef
          lOk <- freshLabel "casok"
          lDone <- freshLabel "casdone"
          pure (oldOps ++ [CStoreRef oldSlot] ++ newOps ++ [CStoreRef newSlot]
            ++ terminal prevSlot lOk lDone [CLoadRef oldSlot] [CLoadRef newSlot]
            (arrOps ++ [CCheckCast "ghcjvm/rts/HsArray"] ++ idxOps
              ++ exactIntOps ++ [CLoadRef oldSlot, CLoadRef newSlot]
              ++ [ CInvokeVirtual "ghcjvm/rts/HsArray" "compareAndExchange"
                     "(ILjava/lang/Object;Ljava/lang/Object;)Ljava/lang/Object;" ]))
        _ -> refuseGen ("cas " ++ name ++ " arity: want 5, saw "
          ++ show (length args))
  | otherwise = Nothing
  where
    physical = filter (not . isVoidRep) (map repSpelling reps)
    checkRes
      | physical == ["int", "lifted"] || physical == ["int", "unlifted"]
          || physical == ["int", "addr"] = pure ()
      | otherwise = refuseGen ("cas " ++ name ++ " result reps "
          ++ show physical
          ++ ": want [\"int\"] followed by a single lifted, unlifted"
          ++ " or addr reference (word-valued cells are refused)")
    checkState stArg
      | primStateToken env stArg = pure ()
      | otherwise = refuseGen ("cas " ++ name
          ++ " state argument is not the erased State# token")
    refVarOps _ arg@(MVarArg _) = lowerRArg ctx env arg
    refVarOps what _ = refuseGen ("cas " ++ name ++ " " ++ what
      ++ " argument must be a variable")
    exactIntOps =
      [CInvokeStatic "java/lang/Math" "toIntExact" "(J)I"]
    derefOps =
      [ CInvokeStatic "ghcjvm/rts/Thunk" "derefLinkHolder"
          "(Ljava/lang/Object;)Ljava/lang/Object;" ]
    storeWord0 vals =
      [ CLoadRef 1, CGetField "ghcjvm/rts/Fiber" "w" "[J"
      , CPushInt 0 ] ++ vals ++ [CAStoreW]
    storeRef0 vals =
      [ CLoadRef 1, CGetField "ghcjvm/rts/Fiber" "r" "[Ljava/lang/Object;"
      , CPushInt 0 ] ++ vals ++ [CAStoreR]
    -- The Java CAS verdict and delivery, over the spilled @prev@:
    -- raw exact-identity hit first, holder-transparent resolve only
    -- on a raw miss, then flag+witness into the register bank.
    terminal prevSlot lOk lDone oldOps newOps callOps =
        callOps ++ [CStoreRef prevSlot, CLoadRef prevSlot]
      ++ oldOps ++ [CIfAcmpEq lOk, CLoadRef prevSlot]
      ++ derefOps ++ oldOps ++ derefOps ++ [CIfAcmpEq lOk]
      ++ storeWord0 [CPushLong 1] ++ storeRef0 [CLoadRef prevSlot]
      ++ [CGoTo lDone, CLabel lOk]
      ++ storeWord0 [CPushLong 0] ++ storeRef0 newOps
      ++ [CLabel lDone, CPushInt 2, CIReturn]
lowerCasTransfer _ _ _ _ _ = Nothing

-- Note [Atomic MutVar primops are terminal transfers]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The family is exactly @atomicSwapMutVar#@, @atomicModifyMutVar2#@
-- and @atomicModifyMutVar_#@ (bare primop spellings, full logical
-- arity including the erased @State#@ token), confirmed on the
-- pinned corpus (probe16 and the 207 JSTG modules:
-- @atomicSwapMutVar#@ with physical result @["lifted"]@,
-- @atomicModifyMutVar2#@ \/ @atomicModifyMutVar_#@ with
-- @["lifted","lifted"]@; @casMutVar#@ occurs nowhere in that
-- corpus and stays outside this family): @MutVar# -> a -> State#
-- -> (# State#, a #)@, @MutVar# -> (a -> c) -> State# ->
-- (# State#, a, c #)@ and the same for @atomicModifyMutVar_#@
-- (pinned Java @Primops.registerMutVarFamily@ specs and
-- @MutVarFamily@ emitters).
--
-- Each sequence mirrors the Java @MutVarFamily@ emitter instruction
-- for instruction, calling only the allowlisted
-- @ghcjvm\/rts\/MutVar@ entries: * @atomicSwapMutVar#@: the cell,
-- @checkcast ghcjvm\/rts\/MutVar@, the new value, then
-- @invokevirtual ...MutVar.getAndSet(Object)Object@ (a plain
-- VarHandle volatile exchange returning the previous value).
-- * @atomicModifyMutVar2#@ \/ @atomicModifyMutVar_#@: the cell,
-- @checkcast@, the function, then @invokestatic
-- ...MutVar.modify2@ \/ @...MutVar.modify
-- (MutVar,Object)[Object@, whose @{old, z}@ pair is spilled to a
-- fresh slot and unpacked (@aaload@ 0 and 1) in that order.
--
-- None of these entries takes a @Fiber@, parks, or returns an
-- @Abi@ status: @getAndSet@ is a single volatile exchange and
-- @modify2@\/@modify@ are allocate\/install only (fresh selector\/
-- application captures committed by one raw VarHandle CAS, retrying
-- inside the RTS; the function and the old value are never entered
-- or evaluated here). They therefore neither block nor throw a
-- Haskell exception, and no lock, monitor, or status dispatch is
-- emulated in this kernel -- the only failures are the JVM's own
-- @NullPointerException@ \/ @ClassCastException@ from a null or
-- non-@MutVar@ cell, exactly as in the Java emitters. Because the
-- result is delivered through the register bank, every path is a
-- TERMINAL transfer ending in @CIReturn@ (@RETURN@): the swap
-- stores its single previous value into @Fiber.r[0]@ ('deliverR');
-- the modifies store @r[0]@ = old and @r[1]@ = the shared
-- application thunk, leaving an empty operand stack. The caller
-- wires that transfer at tail position and under an already pushed
-- multi continuation and strict-checks the result shape there;
-- this helper installs no return frame of its own.
--
-- Cell and value\/function must be variables on the reference lane
-- (the Java @argVal@ reference-local requirement; every pinned
-- occurrence is a variable), the state argument must be the erased
-- token ('primStateToken'), and the physical result reps (void
-- filtered here) must be one reference rep (@lifted@\/@unlifted@\/
-- @addr@, the levpoly old value) for the swap or exactly
-- @["lifted","lifted"]@ for the modifies. Word-valued payloads
-- would need a word-lane target the Java specs do not admit and
-- are refused, never approximated.

-- Note [Compact-graph primops are terminal transfers]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Family: exactly @compactAdd#@ (@Compact# -> a -> State#
-- -> (# State#, a #)@, @["lifted"]@), @compactAddWithSharing#@
-- (same shape; the sharing copy) and the block-walk rows
-- @compactGetFirstBlock#@ (@Compact# -> State# -> (# State#,
-- Addr#, Word# #)@, @["addr","word"]@), @compactGetNextBlock#@
-- (@Compact# -> Addr# -> State# -> (# State#, Addr#, Word#
-- #)@, @["addr","word"]@) and @compactFixupPointers#@
-- (@Addr# -> Addr# -> State# -> (# State#, Compact#, Addr#
-- #)@, @["unlifted","addr"]@), mirroring the Java
-- @CompactRegionFamily@ codegen-owned handlers onto
-- @ghcjvm\\/rts\\/CompactBlockOps@ (@add@, @addWithSharing@,
-- @firstBlock@, @nextBlock@, @fixupPointers@). Each RTS entry
-- takes the running fiber (@CLoadRef 1@) first, stages its
-- answers in the bank (@r[0]@ for the added copy, block handle
-- or fixup region; @w[0]@ for utilized bytes; @r[1]@ for the
-- fixup block) and returns an @Abi@ status -- @RETURN@ on
-- success, @FAULT@ (9) through @Fiber.fault@ on a bad carrier,
-- stale handle or (for @fixupPointers@, which always faults)
-- the import refusal. No @checkcast@ is emitted: the RTS kind
-- gates refuse precisely while a cast would throw uncaught on
-- the fiber thread. The emitted sequence is the Java
-- @dispatchSimple@ shape in terminal form, exactly as in
-- 'lowerCompactTransfer': store the status, return it unchanged
-- on @FAULT@, and deliver the staged bank with the full
-- @CPushInt 2, CIReturn@ otherwise -- straight-line, no bounce,
-- no resume frame, no parking. Region, root, block and value
-- operands must be variables on the reference lane (the Java
-- reference-local requirement; every pinned occurrence is a
-- variable); the trailing @State#@ must be the erased token
-- ('primStateToken'); physical result reps (void filtered) are
-- checked strictly against the @Primops@ specs above. All other
-- @compact*@ rows are outside this family.

-- | Lower one compact-graph primop as a terminal transfer (see
-- Note [Compact-graph primops are terminal transfers]). The op
-- is the full 'MstgOp' and the last argument the declared result
-- reps with void included; physical reps are derived by filtering
-- void here. 'Nothing' means the op is outside the family; a
-- malformed in-family call is @Just (refuseGen ...)@. The emitted
-- sequence ends in @CIReturn@ on every path and leaves the answers
-- in the fiber bank; the wiring caller owns the strict
-- result-rep check at the @MOp@ site.
lowerCompactGraphTransfer :: MCtx -> LEnv -> MstgOp -> [MstgArg] -> [MstgRep]
                          -> Maybe (GenM [COp])
lowerCompactGraphTransfer ctx env (MPrimOp name) args reps
  | name == "compactAdd#" = Just $ do
      _ <- checkRes ["lifted"]
      case args of
        [regArg, valArg, stArg] -> do
          _ <- checkState stArg
          regOps <- refVarOps "region" regArg
          valOps <- refVarOps "value" valArg
          statusTail ([CLoadRef 1] ++ regOps ++ valOps
            ++ [ CInvokeStatic "ghcjvm/rts/CompactBlockOps" "add"
                   "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)I" ])
        _ -> refuseArity "want 3 ([Compact#, a, State#])"
  | name == "compactAddWithSharing#" = Just $ do
      _ <- checkRes ["lifted"]
      case args of
        [regArg, valArg, stArg] -> do
          _ <- checkState stArg
          regOps <- refVarOps "region" regArg
          valOps <- refVarOps "value" valArg
          statusTail ([CLoadRef 1] ++ regOps ++ valOps
            ++ [ CInvokeStatic "ghcjvm/rts/CompactBlockOps" "addWithSharing"
                   "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)I" ])
        _ -> refuseArity "want 3 ([Compact#, a, State#])"
  | name == "compactGetFirstBlock#" = Just $ do
      _ <- checkRes ["addr", "word"]
      case args of
        [regArg, stArg] -> do
          _ <- checkState stArg
          regOps <- refVarOps "region" regArg
          statusTail ([CLoadRef 1] ++ regOps
            ++ [ CInvokeStatic "ghcjvm/rts/CompactBlockOps" "firstBlock"
                   "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I" ])
        _ -> refuseArity "want 2 ([Compact#, State#])"
  | name == "compactGetNextBlock#" = Just $ do
      _ <- checkRes ["addr", "word"]
      case args of
        [regArg, blockArg, stArg] -> do
          _ <- checkState stArg
          regOps <- refVarOps "region" regArg
          blockOps <- refVarOps "block" blockArg
          statusTail ([CLoadRef 1] ++ regOps ++ blockOps
            ++ [ CInvokeStatic "ghcjvm/rts/CompactBlockOps" "nextBlock"
                   "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)I" ])
        _ -> refuseArity "want 3 ([Compact#, Addr#, State#])"
  | name == "compactFixupPointers#" = Just $ do
      _ <- checkRes ["unlifted", "addr"]
      case args of
        [firstArg, rootArg, stArg] -> do
          _ <- checkState stArg
          firstOps <- refVarOps "first block" firstArg
          rootOps <- refVarOps "root" rootArg
          statusTail ([CLoadRef 1] ++ firstOps ++ rootOps
            ++ [ CInvokeStatic "ghcjvm/rts/CompactBlockOps" "fixupPointers"
                   "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)I" ])
        _ -> refuseArity "want 3 ([Addr#, Addr#, State#])"
  | otherwise = Nothing
  where
    physical = filter (not . isVoidRep) (map repSpelling reps)
    checkRes want
      | physical == want = pure ()
      | otherwise = refuseGen ("compact " ++ name ++ " result reps "
          ++ show physical ++ ": want " ++ show want)
    checkState stArg
      | primStateToken env stArg = pure ()
      | otherwise = refuseGen ("compact " ++ name
          ++ " state argument is not the erased State# token")
    refVarOps _ arg@(MVarArg _) = lowerRArg ctx env arg
    refVarOps what _ = refuseGen ("compact " ++ name ++ " " ++ what
      ++ " argument must be a variable")
    refuseArity want = refuseGen ("compact " ++ name ++ " arity: "
      ++ want ++ ", saw " ++ show (length args))
    statusTail callOps = do
      slot <- freshSlot SInt
      lOk <- freshLabel "compactok"
      pure (callOps
        ++ [ CStoreInt slot, CLoadInt slot, CPushInt 9, CIfCmpNe lOk
           , CLoadInt slot, CIReturn, CLabel lOk, CPushInt 2, CIReturn ])
lowerCompactGraphTransfer _ _ _ _ _ = Nothing

-- | Lower one atomic @MutVar#@ primop as a terminal transfer
-- (see Note [Atomic MutVar primops are terminal transfers]).
-- The op is the full 'MstgOp' and the last argument the declared
-- result reps with void included; the physical reps are derived
-- by filtering void here. 'Nothing' means the op is outside the
-- family; a malformed in-family call is @Just (refuseGen ...@).
lowerAtomicMutVar :: MCtx -> LEnv -> MstgOp -> [MstgArg] -> [MstgRep] -> Maybe (GenM [COp])
lowerAtomicMutVar ctx env (MPrimOp name) args reps
  | name == "atomicSwapMutVar#" = Just $ do
      _ <- checkResRef
      case args of
        [cellArg, valArg, stArg] -> do
          _ <- checkState stArg
          cellOps <- refVarOps "cell" cellArg
          valOps <- refVarOps "value" valArg
          pure (deliverR (cellOps ++ [CCheckCast "ghcjvm/rts/MutVar"]
            ++ valOps
            ++ [CInvokeVirtual "ghcjvm/rts/MutVar" "getAndSet"
                  "(Ljava/lang/Object;)Ljava/lang/Object;"]))
        _ -> refuseGen ("atomic-mutvar " ++ name ++ " arity: want 3, saw "
          ++ show (length args))
  | name == "atomicModifyMutVar2#" || name == "atomicModifyMutVar_#" = Just $ do
      _ <- checkRes ["lifted", "lifted"]
      case args of
        [cellArg, funArg, stArg] -> do
          _ <- checkState stArg
          cellOps <- refVarOps "cell" cellArg
          funOps <- refVarOps "function" funArg
          arrSlot <- freshSlot SRef
          let meth = if name == "atomicModifyMutVar2#"
                     then "modify2" else "modify"
              storeR ix =
                [ CLoadRef 1
                , CGetField "ghcjvm/rts/Fiber" "r" "[Ljava/lang/Object;"
                , CPushInt ix, CLoadRef arrSlot
                , CCheckCast "[Ljava/lang/Object;", CPushInt ix
                , CALoadR, CAStoreR ]
          pure (cellOps ++ [CCheckCast "ghcjvm/rts/MutVar"]
            ++ funOps
            ++ [ CInvokeStatic "ghcjvm/rts/MutVar" meth
                   "(Lghcjvm/rts/MutVar;Ljava/lang/Object;)[Ljava/lang/Object;"
               , CStoreRef arrSlot ]
            ++ storeR 0 ++ storeR 1 ++ [CPushInt 2, CIReturn])
        _ -> refuseGen ("atomic-mutvar " ++ name ++ " arity: want 3, saw "
          ++ show (length args))
  | otherwise = Nothing
  where
    physical = filter (not . isVoidRep) (map repSpelling reps)
    checkRes want
      | physical == want = pure ()
      | otherwise = refuseGen ("atomic-mutvar " ++ name ++ " result reps "
          ++ show physical ++ ": want " ++ show want)
    checkResRef
      | physical `elem` [["lifted"], ["unlifted"], ["addr"]] = pure ()
      | otherwise = refuseGen ("atomic-mutvar " ++ name ++ " result reps "
          ++ show physical
          ++ ": want a single lifted, unlifted or addr reference"
          ++ " (word-valued cells are refused)")
    checkState stArg
      | primStateToken env stArg = pure ()
      | otherwise = refuseGen ("atomic-mutvar " ++ name
          ++ " state argument is not the erased State# token")
    refVarOps _ arg@(MVarArg _) = lowerRArg ctx env arg
    refVarOps what _ = refuseGen ("atomic-mutvar " ++ name ++ " " ++ what
      ++ " argument must be a variable")
lowerAtomicMutVar _ _ _ _ _ = Nothing

-- Note [BCO primops are RTS status transfers]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Family: exactly @newBCO#@ (@ByteArray# -> ByteArray# -> Array# a ->
-- Int# -> ByteArray# -> State# s -> (# State# s, BCO #)@, physical
-- result @["lifted"]@) and @mkApUpd0#@ (@BCO -> (# a #)@, physical
-- result @["lifted"]@), mirroring the Java @BcoFamily@ emitters onto
-- @BcoOps.newBCO@ (@(Fiber,Object,Object,Object,long,Object)int@) and
-- @BcoOps.mkApUpd0@ (@(Fiber,Object)int@). Every RTS entry is a
-- fiber-status entry: it stages its single reference answer in
-- @r[0]@ and returns @Abi.RETURN@, or @Abi.FAULT@ (9) through
-- @Fiber.fault@ with the banks preserved. The fault arms below return
-- the status unchanged; no @checkcast@ is emitted, so no Java
-- exception escapes on the fiber thread. Exposure stays bounded by
-- the RTS partial dialect, never widened here: @newBCO#@ admits only
-- the two-op program the RTS dialect checks shape for shape, and
-- @mkApUpd0#@ wraps only a live two-op @Bco@. The four array operands
-- of @newBCO#@ and the @BCO@ operand of @mkApUpd0#@ must be variables
-- on the reference lane; the @Int#@ arity rides the word lane
-- ('lowerWArg', which also materializes a literal arity, mirroring
-- the Java @wordArg@ lane); the trailing @State#@ of @newBCO#@ must
-- be the erased token. The caller installs a return frame for
-- scrutinees, so the same transfer covers tail and multi-result
-- cases.

-- | Lower one BCO primop as a terminal transfer (see Note [BCO
-- primops are RTS status transfers]). The op is the full 'MstgOp'
-- and the last argument the declared result reps with void included;
-- physical reps are derived by filtering void here. 'Nothing' means
-- the op is outside the family; a malformed in-family call is
-- @Just (refuseGen ...@).
lowerBcoTransfer :: MCtx -> LEnv -> MstgOp -> [MstgArg] -> [MstgRep]
                 -> Maybe (GenM [COp])
lowerBcoTransfer ctx env (MPrimOp name) args reps
  | name == "newBCO#" = Just $ do
      _ <- checkRes
      case args of
        [instrsArg, litsArg, ptrsArg, arityArg, bitmapArg, stArg] -> do
          _ <- checkState stArg
          instrsOps <- refVarOps "instrs" instrsArg
          litsOps <- refVarOps "literals" litsArg
          ptrsOps <- refVarOps "ptrs" ptrsArg
          arityOps <- lowerWArg ctx env arityArg
          bitmapOps <- refVarOps "bitmap" bitmapArg
          statusTail ([CLoadRef 1] ++ instrsOps ++ litsOps ++ ptrsOps
            ++ arityOps ++ bitmapOps
            ++ [ CInvokeStatic "ghcjvm/rts/BcoOps" "newBCO"
                   "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;Ljava/lang/Object;JLjava/lang/Object;)I" ])
        _ -> refuseArity "want 6 ([ByteArray#, ByteArray#, Array#, Int#, ByteArray#, State#])"
  | name == "mkApUpd0#" = Just $ do
      _ <- checkRes
      case args of
        [bcoArg] -> do
          bcoOps <- refVarOps "bco" bcoArg
          statusTail ([CLoadRef 1] ++ bcoOps
            ++ [ CInvokeStatic "ghcjvm/rts/BcoOps" "mkApUpd0"
                   "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I" ])
        _ -> refuseArity "want 1 ([BCO])"
  | otherwise = Nothing
  where
    physical = filter (not . isVoidRep) (map repSpelling reps)
    checkRes
      | physical == ["lifted"] = pure ()
      | otherwise = refuseGen ("bco-transfer " ++ name ++ " result reps "
          ++ show physical ++ ": want [\"lifted\"]")
    checkState stArg
      | primStateToken env stArg = pure ()
      | otherwise = refuseGen ("bco-transfer " ++ name
          ++ " state argument is not the erased State# token")
    refVarOps _ arg@(MVarArg _) = lowerRArg ctx env arg
    refVarOps what _ = refuseGen ("bco-transfer " ++ name ++ " " ++ what
      ++ " argument must be a variable")
    refuseArity want = refuseGen ("bco-transfer " ++ name ++ " arity: "
      ++ want ++ ", saw " ++ show (length args) ++ " args")
    statusTail callOps = pure (callOps ++ [CIReturn])
lowerBcoTransfer _ _ _ _ _ = Nothing

-- Note [Heap-inspection primops are RTS status transfers]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Family: exactly @unpackClosure#@ (@a -> (# Addr#, ByteArray#,
-- Array# b #)@, @["addr","unlifted","unlifted"]@), @getApStackVal#@
-- (@a -> Int# -> (# Int#, b #)@, @["int","lifted"]@), @anyToAddr#@
-- (@a -> State# -> (# State#, Addr# #)@, @["addr"]@) and
-- @addrToAny#@ (@Addr# -> (# a_levpoly #)@, one boxed result),
-- mirroring the Java @UnpackClosureFamily@, @ApStackValFamily@ and
-- @HeapAddrFamily@ emitters onto @UnpackClosureOps.unpack@,
-- @ApStackValOps.get@ and @HeapAddrOps.anyToAddr@ /
-- @addrToAny@. Every RTS entry is a fiber-status entry: it stages
-- its answer in the bank (@r[0..2]@ for the unpack triple, @w[0]@
-- plus @r[0]@ for the ap-stack flag/value, @r[0]@ for the two
-- heap-address round-trips) and returns @Abi.RETURN@, or
-- @Abi.FAULT@ (9) through @Fiber.fault@ with the banks preserved.
-- The fault arms below return the status unchanged; no @checkcast@
-- is emitted, so no Java exception escapes on the fiber thread.
-- Exposure stays bounded by the RTS admission, never widened here:
-- @anyToAddr#@ wraps only the lifted carriers @HeapAddrOps@
-- admits (never entered, never forced), @addrToAny#@ inverts only
-- the zero-offset managed identity origin, @unpackClosure#@
-- unpacks only the @UnpackClosureOps@-admitted shapes, and
-- @getApStackVal#@ faults header, word-lane and null ref slots in
-- the RTS. Closure and address operands must be variables on the
-- reference lane; the ap-stack offset rides the word lane
-- ('lowerWArg'); the trailing @State#@ of @anyToAddr#@ must be the
-- erased token. The caller installs a return frame for scrutinees,
-- so the same transfer covers tail and multi-result cases.

-- | Lower one heap-inspection primop as a terminal transfer (see
-- Note [Heap-inspection primops are RTS status transfers]). The op
-- is the full 'MstgOp' and the last argument the declared result
-- reps with void included; physical reps are derived by filtering
-- void here. 'Nothing' means the op is outside the family; a
-- malformed in-family call is @Just (refuseGen ...@).
lowerHeapTransfer :: MCtx -> LEnv -> MstgOp -> [MstgArg] -> [MstgRep]
                  -> Maybe (GenM [COp])
lowerHeapTransfer ctx env (MPrimOp name) args reps
  | name == "unpackClosure#" = Just $ do
      _ <- checkRes ["addr", "unlifted", "unlifted"]
      case args of
        [closureArg] -> do
          closureOps <- refVarOps "closure" closureArg
          statusTail ([CLoadRef 1] ++ closureOps
            ++ [ CInvokeStatic "ghcjvm/rts/UnpackClosureOps" "unpack"
                   "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I" ])
        _ -> refuseArity "want 1 ([a])"
  | name == "getApStackVal#" = Just $ do
      _ <- checkRes ["int", "lifted"]
      case args of
        [closureArg, offsetArg] -> do
          closureOps <- refVarOps "closure" closureArg
          offsetOps <- lowerWArg ctx env offsetArg
          statusTail ([CLoadRef 1] ++ closureOps ++ offsetOps
            ++ [ CInvokeStatic "ghcjvm/rts/ApStackValOps" "get"
                   "(Lghcjvm/rts/Fiber;Ljava/lang/Object;J)I" ])
        _ -> refuseArity "want 2 ([a, Int#])"
  | name == "anyToAddr#" = Just $ do
      _ <- checkRes ["addr"]
      case args of
        [valArg, stArg] -> do
          _ <- checkState stArg
          valOps <- refVarOps "value" valArg
          statusTail ([CLoadRef 1] ++ valOps
            ++ [ CInvokeStatic "ghcjvm/rts/HeapAddrOps" "anyToAddr"
                   "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I" ])
        _ -> refuseArity "want 2 ([a, State#])"
  | name == "addrToAny#" = Just $ do
      _ <- checkResRef
      case args of
        [addrArg] -> do
          addrOps <- refVarOps "address" addrArg
          statusTail ([CLoadRef 1] ++ addrOps
            ++ [ CInvokeStatic "ghcjvm/rts/HeapAddrOps" "addrToAny"
                   "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I" ])
        _ -> refuseArity "want 1 ([Addr#])"
  | otherwise = Nothing
  where
    physical = filter (not . isVoidRep) (map repSpelling reps)
    checkRes want
      | physical == want = pure ()
      | otherwise = refuseGen ("heap-transfer " ++ name ++ " result reps "
          ++ show physical ++ ": want " ++ show want)
    checkResRef
      | physical `elem` [["lifted"], ["unlifted"], ["boxed"]] = pure ()
      | otherwise = refuseGen ("heap-transfer " ++ name ++ " result reps "
          ++ show physical
          ++ ": want a single lifted, unlifted or boxed reference")
    checkState stArg
      | primStateToken env stArg = pure ()
      | otherwise = refuseGen ("heap-transfer " ++ name
          ++ " state argument is not the erased State# token")
    refVarOps _ arg@(MVarArg _) = lowerRArg ctx env arg
    refVarOps what _ = refuseGen ("heap-transfer " ++ name ++ " " ++ what
      ++ " argument must be a variable")
    refuseArity want = refuseGen ("heap-transfer " ++ name ++ " arity: "
      ++ want ++ ", saw " ++ show (length args) ++ " args")
    statusTail callOps = pure (callOps ++ [CIReturn])
lowerHeapTransfer _ _ _ _ _ = Nothing

-- Note [Stateful MutVar primops in the production kernel]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The family is exactly @newMutVar#@, @readMutVar#@ and
-- @writeMutVar#@ (bare primop spellings, full logical arity
-- including the erased @State#@ token): @a -> State# ->
-- (# State#, MutVar# #)@, @MutVar# -> State# -> (# State#, a #)@,
-- and @MutVar# -> a -> State# -> State#@. Each sequence mirrors
-- the Java compiler's @MutVarFamily@ emitters (and the direct
-- worker shapes) instruction for instruction: @newMutVar#@ is
-- @new@/@dup@, the value on the reference lane, then
-- @invokespecial ghcjvm\/rts\/MutVar.<init>(Object)V@, leaving the
-- single @unlifted@ cell reference; @readMutVar#@ is the cell,
-- @checkcast ghcjvm\/rts\/MutVar@, then
-- @invokevirtual ...MutVar.read()Object@, leaving the single
-- reference value; @writeMutVar#@ is cell, @checkcast@, value,
-- then @invokevirtual ...MutVar.write(Object)V@, leaving an
-- empty stack. Ordering is the RTS's own and is neither
-- strengthened nor weakened here: @read@ is a VarHandle acquire
-- get, @write@ a release set, and the constructor's plain field
-- store is published only by the caller's own store of the cell
-- reference (INV-RTS-004). The value and cell travel the
-- reference lane as raw @Object@s exactly as in the Java
-- emitters (the pinned corpus carries all 374 occurrences with
-- variable arguments and @readMutVar#@ @lifted@ results), so a
-- word-lane cell or value, a literal, a non-token state
-- argument, a mismatched physical result rep, or any other
-- arity refuses fail-closed below; word-valued cells would
-- need an unboxing target the Java family does not admit and
-- are refused, never approximated. @casMutVar#@,
-- @atomicSwapMutVar#@, @atomicModifyMutVar2#@,
-- @atomicModifyMutVar_#@ and pointer identity are outside this
-- family: 'Nothing' here, refused by the caller's own path.

-- | Lower one stateful @MutVar#@ primop. The name is the bare
-- primop spelling and the last argument is the exact physical
-- result reps with void filtered out. 'Nothing' means the name
-- is outside the family; a malformed in-family call is
-- @Just (refuseGen ...@).
lowerStateMutVars :: MCtx -> LEnv -> String -> [MstgArg] -> [String] -> Maybe (GenM [COp])
lowerStateMutVars ctx env name args resReps
  | name == "newMutVar#" = Just $ do
      _ <- checkRes ["unlifted"]
      case args of
        [valArg, stArg] -> do
          _ <- checkState stArg
          valOps <- refVarOps "value" valArg
          pure ([CNew "ghcjvm/rts/MutVar", CDup] ++ valOps
            ++ [CInvokeSpecial "ghcjvm/rts/MutVar" "<init>"
                  "(Ljava/lang/Object;)V"])
        _ -> refuseGen ("mutvar " ++ name ++ " arity: want 2, saw "
          ++ show (length args))
  | name == "readMutVar#" = Just $ do
      _ <- checkResRef
      case args of
        [cellArg, stArg] -> do
          _ <- checkState stArg
          cellOps <- refVarOps "cell" cellArg
          pure (cellOps ++ [CCheckCast "ghcjvm/rts/MutVar"
            , CInvokeVirtual "ghcjvm/rts/MutVar" "read"
                "()Ljava/lang/Object;"])
        _ -> refuseGen ("mutvar " ++ name ++ " arity: want 2, saw "
          ++ show (length args))
  | name == "writeMutVar#" = Just $ do
      _ <- checkRes []
      case args of
        [cellArg, valArg, stArg] -> do
          _ <- checkState stArg
          cellOps <- refVarOps "cell" cellArg
          valOps <- refVarOps "value" valArg
          pure (cellOps ++ [CCheckCast "ghcjvm/rts/MutVar"] ++ valOps
            ++ [CInvokeVirtual "ghcjvm/rts/MutVar" "write"
                  "(Ljava/lang/Object;)V"])
        _ -> refuseGen ("mutvar " ++ name ++ " arity: want 3, saw "
          ++ show (length args))
  | otherwise = Nothing
  where
    checkRes want
      | resReps == want = pure ()
      | otherwise = refuseGen ("mutvar " ++ name ++ " result reps "
          ++ show resReps ++ ": want " ++ show want)
    checkResRef
      | resReps == ["lifted"] || resReps == ["unlifted"]
          || resReps == ["addr"] = pure ()
      | otherwise = refuseGen ("mutvar " ++ name ++ " result reps "
          ++ show resReps
          ++ ": want a single lifted, unlifted or addr reference"
          ++ " (word-valued cells are refused)")
    checkState stArg
      | primStateToken env stArg = pure ()
      | otherwise = refuseGen ("mutvar " ++ name
          ++ " state argument is not the erased State# token")
    -- Cell and value are variables on the reference lane (the
    -- ANF shape of every pinned occurrence); anything else, and
    -- word-lane or void variables (refused by 'lowerRArg'),
    -- fail closed.
    refVarOps _ arg@(MVarArg _) = lowerRArg ctx env arg
    refVarOps what _ = refuseGen ("mutvar " ++ name ++ " " ++ what
      ++ " argument must be a variable")

-- Note [Arithmetic raise trio transfers]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The family is exactly @raiseDivZero#@, @raiseOverflow#@ and
-- @raiseUnderflow#@ (bare primop spellings; Java @Primops@ Spec rows
-- @[VOID] -> [LIFTED]@, one erased @State#@ token argument), mirroring
-- the Java compiler's @ExceptionFamily.emitRaiseAlias@ instruction
-- for instruction: @aload fiber@, @invokestatic
-- ghcjvm\/rts\/RtsExceptions.<divZero|overflow|underflow>()Con@ (the
-- fixed singleton placeholders in @RtsExceptions@), @invokevirtual
-- ghcjvm\/rts\/Fiber.raiseUser(Object)int@ (wraps the placeholder as
-- a @USER@ @HsException@ and returns @Abi.RAISE@), @ireturn@. The
-- transfer is TERMINAL (@CIReturn@ of the status): no lane is
-- delivered, so it is valid at tail, single-word, and under a pushed
-- multi continuation, exactly like @raise#@ below. Result reps arrive
-- already void-filtered and polymorphic (the Java Spec result is
-- lifted, but direct word-position uses in the pinned corpus declare
-- a word lane): they need only classify via 'resultShape' (the caller
-- strict-checks that shape at the @MOp@); no lane is materialised.
-- The sole argument emits no lane and must be the erased
-- @State#@ token ('primStateToken'). Name outside the family is
-- 'Nothing'; malformed in-family shapes are @Just (refuseGen ...)@.
-- @raise#@ and @keepAlive#@ are not this family (see
-- 'lowerRaiseTransfer').
lowerArithmeticRaise :: MCtx -> LEnv -> String -> [MstgArg] -> [String]
                     -> Maybe (GenM [COp])
lowerArithmeticRaise _ctx env name args reps
  | name `elem` ["raiseDivZero#", "raiseOverflow#", "raiseUnderflow#"]
    = Just action
  | otherwise = Nothing
  where
    method = case name of
      "raiseDivZero#" -> "divZero"
      "raiseOverflow#" -> "overflow"
      _ -> "underflow"
    shapeOf = liftEither (case resultShape reps of
      Left why -> Left ("production-rts: " ++ name ++ " result reps "
        ++ show reps ++ ": " ++ why ++ " (" ++ closureCoverage ++ ")")
      Right shape -> Right shape)
    action = do
      _ <- shapeOf
      case args of
        [tok] | primStateToken env tok ->
          pure [ CLoadRef 1
               , CInvokeStatic "ghcjvm/rts/RtsExceptions" method
                   "()Lghcjvm/rts/Con;"
               , CInvokeVirtual "ghcjvm/rts/Fiber" "raiseUser"
                   "(Ljava/lang/Object;)I"
               , CIReturn ]
        [_tok] -> refuseGen (name
          ++ " state argument is not the erased State# token ("
          ++ closureCoverage ++ ")")
        _ -> refuseGen (name ++ " arity: want 1, saw "
          ++ show (length args) ++ " (" ++ closureCoverage ++ ")")

-- Note [Pure raise# and keepAlive# transfers]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The family is exactly @raise#@ and @keepAlive#@ (bare primop
-- spellings), mirroring the Java compiler's @ExceptionFamily@ and
-- @KeepAliveFamily@ emitters and the production RTS instruction for
-- instruction:
--
-- * @raise# exc@: @aload fiber@, the payload on the reference lane,
--   @invokevirtual ghcjvm\/rts\/Fiber.raiseUser(Object)int@,
--   @ireturn@ (Java @raiseEmit@: the per-fiber reuse cell wraps the
--   payload as a @USER@ @HsException@ and returns @Abi.RAISE@; see
--   @Fiber.raiseUser@ and Note [Raise-carrier reuse identity] in
--   @HsException@). One argument, no state token.
-- * @keepAlive# kept s action@: @aload fiber@, kept and action on
--   the reference lane, @invokestatic
--   ghcjvm\/rts\/KeepAlive.apply(Fiber,Object,Object)int@,
--   @ireturn@ (Java @KeepAliveFamily.emitKeepAlive@). The action runs
--   only inside @KeepAlive.apply@, which installs the proper RTS
--   root before any suspension point: @reserve@, @pushR(kept)@ on
--   the explicit Haskell stack, @pushInfo(FRAME)@, then
--   @Apply.applyVoid@; the fast path pops both cells and fences the
--   retained operand, the slow path returns the bounce status and
--   @FRAME.run@ pops them in the dispatcher. The kept object
--   therefore lives in semantic stack state across every safe point
--   of the action (INV-STACK-002\/003, INV-HEAP-002), never only in
--   a Java local; the Java handler's @pushReturnFrameIfNeeded@ is
--   this kernel's caller-installed non-tail return point (the
--   @nestedTuple@\/@viaReturn@ wiring, exactly as for the mask and
--   catch transfers below).
--
-- Both are TERMINAL transfers ending in @CIReturn@: no result lane
-- is delivered here, so each is valid at tail and under a pushed
-- continuation, where the dispatcher resumes the frame below with
-- the result in the register bank. Result reps arrive already
-- void-filtered: @raise#@'s result is polymorphic and never
-- delivered, so it need only classify via 'resultShape' (the caller
-- strict-checks that shape at the @MOp@); @keepAlive#@'s single
-- result is exactly @[\"lifted\"]@ (Java @Admission.keepAliveShape@
-- and the @Primops@ Spec row). Kept is a lifted or unlifted
-- reference variable and action a lifted reference variable (the
-- ANF shape of every pinned occurrence, and the Java handler's
-- reference-local requirement); anything else, and word-lane or
-- void variables (refused by 'lowerRArg'), fail closed. The state
-- argument emits no lane and must be the erased token
-- ('primStateToken'). Name outside the family is 'Nothing';
-- malformed in-family shapes are @Just (refuseGen ...)@.
-- @raiseIO#@, @catch#@ and @noDuplicate#@ are not this family.
lowerRaiseTransfer :: MCtx -> LEnv -> String -> [MstgArg] -> [String]
                    -> Maybe (GenM [COp])
lowerRaiseTransfer ctx env name args reps
  | name == "raise#" = Just raiseAction
  | name == "keepAlive#" = Just keepAliveAction
  | otherwise = Nothing
  where
    shapeOf = liftEither (case resultShape reps of
      Left why -> Left ("production-rts: raise# result reps "
        ++ show reps ++ ": " ++ why ++ " (" ++ closureCoverage ++ ")")
      Right shape -> Right shape)
    checkTok tok
      | primStateToken env tok = pure ()
      | otherwise = refuseGen ("keepAlive# state argument is not the "
          ++ "erased State# token (" ++ closureCoverage ++ ")")
    refVarOps _ arg@(MVarArg _) = lowerRArg ctx env arg
    refVarOps what _ = refuseGen ("keepAlive# " ++ what
      ++ " argument must be a reference-lane variable ("
      ++ closureCoverage ++ ")")
    raiseAction = do
      _ <- shapeOf
      case args of
        [payloadArg] -> do
          payloadOps <- lowerRArg ctx env payloadArg
          pure ([CLoadRef 1] ++ payloadOps
            ++ [ CInvokeVirtual "ghcjvm/rts/Fiber" "raiseUser"
                   "(Ljava/lang/Object;)I"
               , CIReturn ])
        _ -> refuseGen ("raise# arity: want 1, saw " ++ show (length args)
          ++ " (" ++ closureCoverage ++ ")")
    keepAliveAction = do
      _ <- liftEither (if reps == ["lifted"] then Right ()
        else Left ("production-rts: keepAlive# result reps " ++ show reps
          ++ ": want [\"lifted\"] (" ++ closureCoverage ++ ")"))
      case args of
        [keptArg, tok, actionArg] -> do
          _ <- checkTok tok
          keptOps <- refVarOps "kept" keptArg
          actionOps <- refVarOps "action" actionArg
          pure ([CLoadRef 1] ++ keptOps ++ actionOps
            ++ [ CInvokeStatic "ghcjvm/rts/KeepAlive" "apply"
                   "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)I"
               , CIReturn ])
        _ -> refuseGen ("keepAlive# arity: want 3, saw "
          ++ show (length args) ++ " (" ++ closureCoverage ++ ")")

-- Note [Catch and raiseIO# transfers]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The family is exactly @catch#@ and @raiseIO#@ (bare primop
-- spellings), mirroring the Java compiler's @ExceptionFamily@
-- emitters and the production RTS frame protocol instruction for
-- instruction:
--
-- * @raiseIO# exc s@: @aload fiber@, the payload on the reference
--   lane, @invokevirtual ghcjvm\/rts\/Fiber.raiseUser(Object)int@,
--   @ireturn@ (Java @raiseEmit@: the per-fiber reuse cell wraps
--   the payload as a @USER@ @HsException@ and returns
--   @Abi.RAISE@).
-- * @catch# io handler s@: the standard compiled geometry only --
--   the fused @CatchFrame.pushCompiledWithPop(fiber,
--   standardTrampoline(), handler, fiber.mask, popCatch)@ under
--   @reserveFailed@ propagation, the post-push
--   @Fiber.stackDepthRefs@ depth, and @Apply.applyVoid(fiber,
--   io)@. On @Abi.RETURN@ (2) the inline
--   @CatchFrame.popCompiledInline@ fast pop runs and @RETURN@
--   returns either way (a declined pop bounces into the
--   @\<catch-pop\>@ return point, whose body is
--   @CatchFrame.popFromReturnPoint@ then @RETURN@ @ireturn@);
--   every other status returns as-is, so a @RAISE@ unwinds
--   @popCatch@ then the @COMPILED@ frame in the dispatcher and
--   the canonical trampoline applies @handler@ to the exception
--   in @r[0]@ with the handler in @r[1]@. The @popCatch@ return
--   point declares the actual incoming result lanes
--   (void-filtered @result_reps@), exactly like Java
--   @Codegen.catchPopFrame@.
--
-- Both are TERMINAL transfers ending in @ireturn@: no result lane
-- is delivered here, so the transfer is valid at tail and under a
-- pushed continuation, where the dispatcher resumes the frame
-- below once the catch frames pop. The lazy\/wide elided-handler
-- geometries and folded nested masks of the Java emitter need
-- registered @$direct$@ handler closures this kernel does not
-- materialize: action and handler must be reference-lane
-- variables (the ANF shape of every pinned occurrence), and
-- anything else refuses fail-closed. The state argument emits no
-- lane and must be the erased token ('primStateToken'). Result
-- reps arrive raw; void spellings are filtered and the remainder
-- must classify via 'resultShape' (the caller additionally
-- strict-checks the shape at the @MOp@). Name outside the family
-- is 'Nothing'; malformed in-family shapes are
-- @Just (refuseGen ...@).
lowerCatchTransfer :: MCtx -> LEnv -> MstgOp -> [MstgArg] -> [MstgRep] -> Maybe (GenM [COp])
lowerCatchTransfer ctx env op args reps = case op of
  MPrimOp "catch#" -> Just catchAction
  MPrimOp "raiseIO#" -> Just raiseAction
  _ -> Nothing
  where
    physical = filter (not . isVoidRep) (map repSpelling reps)
    shapeOf name = liftEither (case resultShape physical of
      Left why -> Left ("production-rts: " ++ name ++ " result reps "
        ++ show physical ++ ": " ++ why ++ " (" ++ closureCoverage ++ ")")
      Right shape -> Right shape)
    checkTok name tok
      | primStateToken env tok = pure ()
      | otherwise = refuseGen ("catch/raiseIO# " ++ name
          ++ " state argument is not the erased State# token ("
          ++ closureCoverage ++ ")")
    refVarOps _ _ arg@(MVarArg _) = lowerRArg ctx env arg
    refVarOps _ what _ = refuseGen ("catch# " ++ what
      ++ " argument must be a reference-lane variable ("
      ++ closureCoverage ++ ")")
    catchAction = do
      shape <- shapeOf "catch#"
      case args of
        [actionArg, handlerArg, tok] -> do
          _ <- checkTok "catch#" tok
          actionOps <- refVarOps "catch#" "action" actionArg
          handlerOps <- refVarOps "catch#" "handler" handlerArg
          let lanes = resultLanes shape
              inw = length (filter (== WL) lanes)
              inr = length (filter (== RL) lanes)
          popCatch <- allocInfo 2 inw inr 0 (mcMod ctx ++ ".catchpop") 0 0
          fillRet ctx popCatch "catchpop" env $ \_ ->
            pure [ CLoadRef 1
                 , CInvokeStatic "ghcjvm/rts/CatchFrame" "popFromReturnPoint"
                     "(Lghcjvm/rts/Fiber;)V"
                 , CPushInt 2, CIReturn ]
          popSlot <- freshSlot SRef
          depthSlot <- freshSlot SInt
          stSlot <- freshSlot SInt
          lOk <- freshLabel "cok"
          lNonRet <- freshLabel "cnr"
          pure
            ( [ CLoadRef 0, CGetField (mcOwner ctx) "infos" "[Lghcjvm/rts/Info;"
              , CPushInt popCatch, CALoadR, CStoreRef popSlot
              , CLoadRef 1
              , CInvokeStatic "ghcjvm/rts/CatchFrame" "standardTrampoline"
                  "()Lghcjvm/rts/Info;" ]
              ++ handlerOps
              ++ [ CLoadRef 1, CGetField "ghcjvm/rts/Fiber" "mask" "I"
                 , CLoadRef popSlot
                 , CInvokeStatic "ghcjvm/rts/CatchFrame" "pushCompiledWithPop"
                     "(Lghcjvm/rts/Fiber;Lghcjvm/rts/Info;Ljava/lang/Object;ILghcjvm/rts/Info;)Z"
                 , CIfNe lOk, CLoadRef 1
                 , CInvokeVirtual "ghcjvm/rts/Fiber" "reserveFailed" "()I"
                 , CIReturn, CLabel lOk
                 , CLoadRef 1
                 , CInvokeVirtual "ghcjvm/rts/Fiber" "stackDepthRefs" "()I"
                 , CStoreInt depthSlot
                 , CLoadRef 1 ]
              ++ actionOps
              ++ [ CInvokeStatic "ghcjvm/rts/Apply" "applyVoid"
                     "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I"
                 , CStoreInt stSlot
                 , CLoadInt stSlot, CPushInt 2, CIfCmpNe lNonRet
                 , CLoadRef 1, CLoadRef popSlot, CCheckCast "ghcjvm/rts/Info", CLoadInt depthSlot
                 , CInvokeStatic "ghcjvm/rts/CatchFrame" "popCompiledInline"
                     "(Lghcjvm/rts/Fiber;Lghcjvm/rts/Info;I)Z"
                 , CPop, CPushInt 2, CIReturn
                 , CLabel lNonRet, CLoadInt stSlot, CIReturn ])
        _ -> refuseGen ("catch# arity: want 3, saw " ++ show (length args)
          ++ " (" ++ closureCoverage ++ ")")
    raiseAction = do
      _ <- shapeOf "raiseIO#"
      case args of
        [payloadArg, tok] -> do
          _ <- checkTok "raiseIO#" tok
          payloadOps <- lowerRArg ctx env payloadArg
          pure ([CLoadRef 1] ++ payloadOps
            ++ [ CInvokeVirtual "ghcjvm/rts/Fiber" "raiseUser"
                   "(Ljava/lang/Object;)I"
               , CIReturn ])
        _ -> refuseGen ("raiseIO# arity: want 2, saw " ++ show (length args)
          ++ " (" ++ closureCoverage ++ ")")

-- | Tail call to a resolved callee. Arguments are matched against the
-- callee's logical reps: word and ref arguments lower in lane order
-- (virtual\/physical registers), void arguments must be the erased
-- state token (see 'primStateToken') and emit no lane at all. A
-- non-token argument at a void formal, or a token at a value formal
-- (refused by the lane lowerers), fails closed.
lowerCallTail :: MCtx -> LEnv -> Callee -> [MstgArg] -> ResShape -> GenM [COp]
lowerCallTail ctx env callee args res = do
  let (nw, nr, arity, argReps, want) = case callee of
        CalLabel _ w r reps s -> (w, r, length reps, reps, s)
        CalImport _ w r n reps s -> (w, r, n, reps, s)
  if length args < arity
    then underApplied arity argReps
    else exactCall nw nr argReps want
  where
    exactCall nw nr argReps want = do
      -- See Note [Strict saturated return forwarding] below: the
      -- arity equality discharged first in this branch is the
      -- saturation half of the forwarding acceptance.
      let saturatedForward = want == ResForward && res /= ResForward
            && provenForwardCallee
          paired = zip args argReps
          wordArgs = [a | (a, rep) <- paired, Set.member rep wordLaneReps]
          refArgs = [a | (a, rep) <- paired, Set.member rep refLaneReps]
          voidArgs = [a | (a, rep) <- paired, isVoidRep rep]
      _ <- liftEither (if length args == length argReps
          && length wordArgs == nw && length refArgs == nr
          && length wordArgs + length refArgs + length voidArgs == length argReps
          then Right ()
        else Left ("production-rts: arity mismatch calling "
          ++ show (length args) ++ " against logical arity " ++ show (length argReps)
          ++ " (" ++ show nw ++ " word, " ++ show nr ++ " ref, "
          ++ show (length argReps - nw - nr) ++ " void)"))
      -- See Note [Guarding dead-end tail calls].
      guardOps <- if res == want || saturatedForward then pure []
        else if linkedDeadEnd || importedDeadEnd then fst <$> nonTailPrelude ctx want
          "deadEndReturn" emptyEnv
          (const (pure [CFault 1 "dead-end call returned unexpectedly"]))
        else refuseGen "production-rts: result shape mismatch in tail call"
      -- See Note [Evidence for erased call arguments].
      _ <- liftEither (if all (voidFormalArg ctx env) voidArgs then Right ()
        else Left ("production-rts: non-state-token argument for void formal "
          ++ "(logical reps " ++ show argReps ++ ")"))
      wordOps <- mapM (lowerWArg ctx env) wordArgs
      refOps <- mapM (lowerRArg ctx env) refArgs
      -- Imported and local tail calls both transfer through the Fiber.
      -- Linker fills imports with the actual Info. Recursing across a
      -- module boundary therefore consumes no Java stack.
      let next = case callee of
            CalLabel label _ _ _ _ -> laneNext "infos" label
            CalImport idx _ _ _ _ _ -> laneNext "imports" idx
      cont <- fuelChecked next
      pure (guardOps ++ laneStores wordOps refOps ++ cont)

    -- Note [Guarding dead-end tail calls]
    -- GHC can tail-call a polymorphic error function from a worker
    -- returning a different representation, including State# alone.
    -- Its declared lifted result is never produced. Consult only the
    -- exact linked reentrant binding, at saturation, after validating
    -- the logical arity. For a 'CalImport' with no linked binding
    -- (archive-only callees such as a polymorphic @error@ whose
    -- archive row omits result reps), consult instead the exact
    -- singleton external metadata of 'importedDeadEnd' below: an
    -- import declaration by itself is insufficient either way.
    -- A serialized dead_end fact may be incorrect. Install a continuation
    -- with no live payload so an unexpected RETURN faults before the
    -- caller can consume registers of the wrong shape. Normal exception
    -- unwinding skips this frame as it would any other continuation.
    --
    -- The import branch accepts iff every condition holds: the
    -- resolved import row at the callee index is unshadowed in the
    -- current environment (a captured LFun for this same import
    -- index forwards; any other lexical binding of the same exact
    -- identity refuses, so a local shadow never inherits the global
    -- marker); exactly one 'mcExts' entry carries that full identity
    -- (zero or duplicates refuse, so a fabricated duplicate hint
    -- cannot pass); that entry is @lf = "function"@ with
    -- @dead_end = Just True@; its arity, the row arity, the logical
    -- arity ('calleeArgReps', void formals included, whose lane
    -- counts exactCall already validated) and the supplied argument
    -- count are all equal and nonzero (partial and over-saturated
    -- applications never reach this guard as exact calls); and the
    -- external must supply a concrete result shape. It must agree
    -- with the row when known. A polymorphic archive entry with
    -- omitted results requires the lifted external shape. The 'deadEndReturn' fault continuation
    -- above is installed on this branch exactly as for linked
    -- bindings, so even a forged external that satisfies these
    -- syntactic checks cannot deliver a wrong-shaped value: a normal
    -- return faults. Fail closed on every mismatch.
    importedDeadEnd = case callee of
      CalImport idx _ _ _ _ _ -> case indexList (mcImports ctx) idx of
        Just row ->
          let resultRepsAgree extReps = case (extReps, irResReps row) of
                (Just er, Just ir) -> map repSpelling er == ir
                (Just er, Nothing) -> er == [MstgRep "lifted"]
                (Nothing, _) -> False
              notShadowed = case lookup (locKey (irIdent row)) (leLocs env) of
                Nothing -> True
                Just (LFun (CalImport idx2 _ _ _ _ _)) -> idx2 == idx
                Just _ -> False
          in case [ext | ext@(MstgExternal eid _ _ _ _ _)
                        <- mcExts ctx, eid == irIdent row] of
               [MstgExternal _ extArity "function" "other" extReps (Just True)]
                 | not (null args)
                 , extArity == toInteger (length args)
                 , irArity row == length args
                 , length calleeArgReps == length args
                 , resultRepsAgree extReps
                 , notShadowed -> True
               _ -> False
        _ -> False
      _ -> False
    linkedDeadEnd = case linkedBind callee of
      Just cb | cbArgReps cb == calleeArgReps
              , cbArity cb == length args
              , cbRes cb == calleeRes
              , not (null args) -> case cbRhs cb of
          MClosure "reentrant" _ _ formals _ _ (Just True) ->
            length formals == length args
          _ -> False
      _ -> False
    calleeRes = case callee of
      CalLabel _ _ _ _ shape -> shape
      CalImport _ _ _ _ _ shape -> shape

    -- Note [Underapplied known calls]
    -- A known callee supplied fewer arguments than its logical arity
    -- is a partial application, never an exact call with missing
    -- inputs invented: no lane is fabricated for unsupplied formals.
    -- The result is the combined PAP, a lifted reference, so the
    -- call-site shape must be exactly 'ResR'; a word, tuple or
    -- forward result refuses fail-closed instead of weakening the
    -- arity check into a miscompile. Supplied arguments must match
    -- the strict prefix of the callee's logical reps lane by lane
    -- (word formals via 'lowerWArg', reference formals via
    -- 'lowerRArg', void formals only the erased state token, exactly
    -- as in 'exactCall'). The transfer materializes the function
    -- value with @Pap.ofFunction@ over the callee 'Info' (kind
    -- FUNCTION, formal arity = logical arity with voids counting
    -- one, verified in @ghcjvm.rts.Pap.ofFunction@) and applies the
    -- prefix through the same @Apply@ entries as
    -- 'lowerHigherOrderTail': undersaturation leaves the combined
    -- PAP in @f.r[0]@ and returns @RETURN@, delivered by the
    -- @CIReturn@ here to the tail or pushed continuation below.
    -- Zero supplied arguments refuse: a bare function value is the
    -- value-position path ('papOf' in 'lowerRArg'), not an
    -- application, and fabricating an apply would invent input.
    underApplied arity argReps = do
      _ <- liftEither (if res == ResR then Right ()
        else Left ("production-rts: underapplied call of "
          ++ show (length args) ++ " against logical arity "
          ++ show arity
          ++ " in a non-lifted result position (a partial application"
          ++ " is a lifted PAP) (" ++ closureCoverage ++ ")"))
      _ <- liftEither (if null args then Left
        ("production-rts: zero-argument underapplication against "
          ++ "logical arity " ++ show arity
          ++ " (function-as-value is not an application) ("
          ++ closureCoverage ++ ")")
        else Right ())
      lanes <- mapM prefixLane (zip args argReps)
      papSlot <- freshSlot SRef
      transfer <- applyLanes ctx env papSlot (zip args lanes)
      pure (papInfoOps
        ++ [ CInvokeStatic "ghcjvm/rts/Pap" "ofFunction"
               "(Lghcjvm/rts/Info;)Lghcjvm/rts/Pap;"
           , CStoreRef papSlot ]
        ++ transfer)
    prefixLane (a, rep)
      | isVoidRep rep && voidFormalArg ctx env a = GenM (\st -> Right (HoV, st))
      | isVoidRep rep = refuseGen ("production-rts: underapplied call"
          ++ " non-state-token argument for void formal (rep " ++ rep ++ ")")
      | otherwise = case repLane rep of
          Right WL -> GenM (\st -> Right (HoW, st))
          Right RL -> GenM (\st -> Right (HoR, st))
          Left why -> liftEither (Left why)
    papInfoOps = case callee of
      CalLabel label _ _ _ _ ->
        [ CLoadRef 0, CGetField (mcOwner ctx) "infos" "[Lghcjvm/rts/Info;"
        , CPushInt label, CALoadR ]
      CalImport idx _ _ _ _ _ ->
        [ CLoadRef 0, CGetField (mcOwner ctx) "imports" "[Lghcjvm/rts/Info;"
        , CPushInt idx, CALoadR ]
    -- Install lanes into registers then bounce through @f.next@.
    laneStores wops rops =
      storeLane "w" "[J" CAStoreW (zip [0..] wops)
        ++ storeLane "r" "[Ljava/lang/Object;" CAStoreR (zip [0..] rops)
    storeLane _ _ _ [] = []
    storeLane field desc store ((i, ops) : rest) =
      [CLoadRef 1, CGetField "ghcjvm/rts/Fiber" field desc
      , CPushInt i] ++ ops ++ [store] ++ storeLane field desc store rest
    laneNext table label =
      [ CLoadRef 1, CLoadRef 0
      , CGetField (mcOwner ctx) table "[Lghcjvm/rts/Info;"
      , CPushInt label, CALoadR
      , CPutField "ghcjvm/rts/Fiber" "next" "Lghcjvm/rts/Info;"
      ]
    -- Note [Strict saturated return forwarding]
    -- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    -- A caller with a concrete result shape may tail-call a
    -- @ResForward@ callee only in this saturated branch (the arity
    -- equality above) and only when the callee is a proven
    -- forwarder: an exact linked binding (own-module @mcTops@ by
    -- label, or cross-module @mcOthers@ by the import row's exact
    -- identity) whose absent result reps re-verify structurally
    -- under 'forwardsResult' against the linked @ResForward@
    -- bindings plus the binding's own formals. Such a worker
    -- returns by tail-forwarding every path, so the ultimate
    -- callee fills the caller's registers directly; the lifted
    -- formal it applies may yield a reference, a word, or a tuple
    -- at a given instantiation, so no single lane is assumed from
    -- the formal. An unlinked or unknown external import has no
    -- linked binding and refuses. Guarded dead ends are handled
    -- separately. A transparent caller (@res == ResForward@) keeps
    -- the exact @res == want@ rule unchanged.
    provenForwardCallee = case linkedBind callee of
      Just cb -> forwardBind cb
      _ -> False
    forwardBind cb = case cbRhs cb of
      MClosure _ _ _ cargs body Nothing _
        | cbRes cb == ResForward && cbResReps cb == Nothing
        , cbArgReps cb == calleeArgReps
        , cbArity cb == length calleeArgReps
        , not (null cargs) -> forwardsResult linkedForwarders cargs body
      _ -> False
    calleeArgReps = case callee of
      CalLabel _ _ _ reps _ -> reps
      CalImport _ _ _ _ reps _ -> reps
    linkedBind (CalLabel lab _ _ _ _) =
      case [cb | cb <- Map.elems (mcTops ctx), cbLabel cb == lab] of
        [cb] -> Just cb
        _ -> Nothing
    linkedBind (CalImport idx _ _ _ _ _) =
      case indexList (mcImports ctx) idx of
        Just row ->
          case (Map.lookup (locKey (irIdent row)) (mcTops ctx)
              , Map.lookup (locKey (irIdent row)) (mcOthers ctx)) of
            (Just cb, _) -> Just cb
            (_, Just (_, cb)) -> Just cb
            _ -> Nothing
        _ -> Nothing
    linkedForwarders = Map.fromList
      [ (cbIdent cb, Just (cbArity cb))
      | cb <- Map.elems (mcTops ctx)
            ++ map snd (Map.elems (mcOthers ctx))
      , cbRes cb == ResForward ]
    -- Fuel: @--f.fuel <= 0@ yields with @f.next@ already installed.
    fuelChecked next = do
      lCont <- freshLabel "cth"
      GenM (\st -> Right (next
        ++ [ CLoadRef 1, CDup
           , CGetField "ghcjvm/rts/Fiber" "fuel" "J"
           , CPushLong 1, CLSub
           , CPutField "ghcjvm/rts/Fiber" "fuel" "J"
           , CLoadRef 1, CGetField "ghcjvm/rts/Fiber" "fuel" "J"
           , CPushLong 0, CLCmp
           , CIfGt lCont, CPushInt 4, CIReturn
           , CLabel lCont, CPushInt 0, CIReturn ], st))

-- | Lane of one higher-order argument, resolved from typed sources
-- only: the lexical location in 'LEnv' for variables, the literal
-- representation spelling for literals, and 'voidFormalArg' for
-- zero-width actuals (a local erased token, or the exact
-- @realWorld@#\/@coercionToken@# identity backed by a declared
-- zero-width external; the primop-only 'primStateToken' shortcut is
-- not evidence at an ordinary higher-order call, so an undeclared,
-- wrong-unit or nonempty-rep token refuses below). The result
-- shape of the call never selects a lane: a word argument applied
-- where a reference is expected (or vice versa) must not be coerced
-- through the wrong @Apply@ entry, whose JVM descriptor would not
-- even link. Unknown representatives refuse fail-closed. Address
-- literals classify 'HoR' only where 'lowerRArg' already proves an
-- @Addr@ value (see the literal rows in 'hoLaneOfArg'): the genuine
-- @NullAddrLit@ (@Addr.nullAddr@), the three pinned function labels
-- ('pinnedLabelAddrCall') and the pinned read-only data labels
-- ('pinnedDataLitIdent'); 'hoArgOps' then emits exactly that lane's
-- ops, so classification can never widen past the typed lowerer.
-- String, float\/double, rubbish and unpinned label literals keep
-- the lane-unknown refusal (no broad allow).
data HoLane = HoW | HoR | HoV deriving (Eq, Show)

-- | Resolve one argument's lane (see 'HoLane').
hoLaneOfArg :: MCtx -> LEnv -> MstgArg -> GenM HoLane
hoLaneOfArg ctx env arg
  | voidFormalArg ctx env arg = GenM (\st -> Right (HoV, st))
  | otherwise = case arg of
      MVarArg ident -> case lookup (locKey ident) (leLocs env) of
        Just (LWParam _) -> GenM (\st -> Right (HoW, st))
        Just (LWExpr _) -> GenM (\st -> Right (HoW, st))
        Just (LWField _ _) -> GenM (\st -> Right (HoW, st))
        Just (LRParam _) -> GenM (\st -> Right (HoR, st))
        Just (LRJava _) -> GenM (\st -> Right (HoR, st))
        Just (LFun _) -> GenM (\st -> Right (HoR, st))
        Just (LRtsFlags {}) -> refuseGen "RTS flag address cannot escape as an argument"
        Just (LJoin {}) -> refuseGen "join escapes as an argument"
        Just LVoid -> GenM (\st -> Right (HoV, st))
        -- No lexical location (unshadowed): a planned statics slot
        -- carries a reference object (addr\/static\/caf kinds only,
        -- loaded by 'staticSlotLoad'); an unshadowed declared top
        -- or import function object carries a reference PAP (see
        -- 'hoTopImportLane'); anything else has no typed lane source.
        Nothing -> case lookupStaticSlot ctx ident of
          Just _ -> GenM (\st -> Right (HoR, st))
          Nothing -> hoTopImportLane ctx env ident
      -- The literal's representation spelling is its typed lane
      -- source ('repLane' refuses float\/double and unknown reps).
      MLitArg (NumberLit typ _) -> case repLane typ of
        Right WL -> GenM (\st -> Right (HoW, st))
        Right RL -> GenM (\st -> Right (HoR, st))
        Left why -> liftEither (Left why)
      MLitArg (CharLit _) -> GenM (\st -> Right (HoW, st))
      -- Genuine address literals: exactly the @Addr@-producing rows
      -- 'lowerRArg' already admits, so 'hoArgOps' (HoR -> 'lowerRArg')
      -- emits their typed ops unchanged -- @Addr.nullAddr@ for
      -- @NullAddrLit@ (the @null-addr@ trailing arguments of the
      -- @$s$w$j@\/@$w$j@ applications in @Data.ByteString.Lazy@
      -- @isPrefixOf@\/@$l$wdropEndBytes@, final54), the pinned RTS
      -- address call for @free@\/@libdwPoolRelease@\/@backtraceFree@,
      -- and the shared @$lit@ slot load for the pinned read-only
      -- data labels (which still refuses in 'lowerRArg' when no
      -- @addr@ slot is planned). No other literal widens here.
      MLitArg NullAddrLit -> GenM (\st -> Right (HoR, st))
      MLitArg (LabelLit name what)
        | Just _ <- pinnedLabelAddrCall name what ->
          GenM (\st -> Right (HoR, st))
      MLitArg lit
        | Just _ <- pinnedDataLitIdent (mcUnit ctx) (mcMod ctx) lit ->
          GenM (\st -> Right (HoR, st))
      MLitArg lit -> refuseGen ("higher-order argument lane unknown "
        ++ "for literal " ++ show lit)

-- | Reference lane for an unshadowed actual that names a declared
-- function object with no lexical location and no statics slot:
-- own-module tops ('mcTops'), sibling-module tops ('mcOthers'), or
-- a pinned\/archive import row ('mcImports', matched exactly by
-- 'matchImportIdx' inside 'resolveCallee'). The decision delegates
-- to 'resolveCallee' with no supplied actuals -- the exact path
-- 'lowerRArg' takes for the same variable (PAP over the resolved
-- @CalLabel@\/@CalImport@ info via @Pap.ofFunction@) -- so the lane
-- can never disagree with the lowering that consumes it: a lifted
-- CAF top (refused there), an import whose physical reps mismatch
-- its logical arity (refused there), and an unknown identity all
-- refuse here with the lane-unknown refusal instead of widening.
-- A qualifying callee additionally needs known arity at least one
-- ('hoCalleeArityKnown'): @Pap.ofFunction@ requires a FUNCTION
-- info with formal arity >= 1, so a nullary top\/import is never
-- widened into a PAP lane. Real corpus shapes: @breakpoint@
-- (@ghc-internal\/GHC.Internal.Base@, arity 1) and
-- @$fApplicativeP_$cpure@
-- (@ghc-internal\/GHC.Internal.Text.ParserCombinators.ReadP@,
-- arity 1) passed as higher-order arguments from
-- @Control.Applicative@ \/ @Data.Semigroup@, where neither is a
-- linked sibling top and both arrive only as import rows.
hoTopImportLane :: MCtx -> LEnv -> MstgIdent -> GenM HoLane
hoTopImportLane ctx env ident = do
  resolved <- hoResolveQuiet ctx env ident
  case resolved of
    Just (Left callee) | hoCalleeArityKnown callee -> pure HoR
    _ -> refuseGen ("higher-order argument lane unknown "
      ++ "for unbound variable " ++ miName ident)
  where
    -- 'resolveCallee' with @[]@ supplied is pure lookup (no label
    -- or slot allocation on either path), so a refusal here carries
    -- no state change worth keeping; remap it to the lane refusal.
    hoResolveQuiet c e i = GenM (\st -> case runGenM (resolveCallee c e [] i) st of
      Left _ -> Right (Nothing, st)
      Right (target, _) -> Right (Just target, st))

-- | Known-arity evidence for a 'resolveCallee' result used as a
-- function object: a top callee's logical reps are its full formal
-- list, so arity is the rep count (void formals counting one) and
-- the physical lane counts must cover exactly the non-void reps
-- (the capture\/lane consistency 'planBind' established); an
-- import carries its logical arity directly (its reps here may be
-- the empty supplied-actual recovery, never a guess).
hoCalleeArityKnown :: Callee -> Bool
hoCalleeArityKnown (CalLabel _ nw nr reps _) =
  not (null reps)
    && nw + nr == length (filter (not . isVoidRep) reps)
hoCalleeArityKnown (CalImport _ _ _ arity _ _) = arity >= 1

-- | Raise argument ops for one lane, reusing the lane lowerers that
-- 'lowerCallTail' uses for direct calls (they refuse a location
-- whose kind disagrees with the resolved lane).
hoArgOps :: MCtx -> LEnv -> (MstgArg, HoLane) -> GenM [COp]
hoArgOps ctx env (arg, HoW) = lowerWArg ctx env arg
hoArgOps ctx env (arg, HoR) = lowerRArg ctx env arg
hoArgOps _ _ (_, HoV) = GenM (\st -> Right ([], st))

-- | @Apply@ entry name and descriptor for a head lane (verified
-- against @ghcjvm\/rts\/Apply@ in the pinned RTS sources):
-- @apply1W(Fiber,Object,long)int@, @apply1R(Fiber,Object,Object)int@,
-- @applyVoid(Fiber,Object)int@. Each returns an @Abi@ status the
-- dispatcher consumes: saturation installs @f.next@ and returns
-- @CONTINUE@ (returning it here resumes the dispatcher loop),
-- undersaturation leaves the combined PAP in @f.r[0]@ and returns
-- @RETURN@, thunk targets push @ApplyFrame@s and return @ENTER@.
hoHeadApply :: HoLane -> (String, String)
hoHeadApply HoW = ("apply1W", "(Lghcjvm/rts/Fiber;Ljava/lang/Object;J)I")
hoHeadApply HoR = ("apply1R", "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)I")
hoHeadApply HoV = ("applyVoid", "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I")

-- | One surplus-argument @ApplyFrame@ push, mirroring the Java
-- codegen's @pushApplyFrame@\/@pushVoidFrame@: guarded
-- @Fiber.reserve@ (word @(1,1)@, ref @(0,2)@, void @(0,1)@) with
-- @reserveFailed@ propagated on exhaustion, the lane value pushed
-- (void frames carry none), then the frame @Info@ as a continuation.
hoFrameOps :: MCtx -> LEnv -> (MstgArg, HoLane) -> GenM [COp]
hoFrameOps ctx env (arg, lane) = do
  lOk <- freshLabel "hofr"
  argOps <- hoArgOps ctx env (arg, lane)
  let (nw, nr) = case lane of
        HoW -> (1, 1)
        HoR -> (0, 2)
        HoV -> (0, 1)
      frame = case lane of
        HoW -> ("word", argOps ++
          [CInvokeVirtual "ghcjvm/rts/Fiber" "pushW" "(J)V"])
        HoR -> ("ref", argOps ++
          [CInvokeVirtual "ghcjvm/rts/Fiber" "pushR" "(Ljava/lang/Object;)V"])
        HoV -> ("voidFrame", [])
  GenM (\st -> Right
    ( [ CLoadRef 1, CPushInt nw, CPushInt nr
      , CInvokeVirtual "ghcjvm/rts/Fiber" "reserve" "(II)Z"
      , CIfNe lOk
      , CLoadRef 1
      , CInvokeVirtual "ghcjvm/rts/Fiber" "reserveFailed" "()I"
      , CIReturn, CLabel lOk, CLoadRef 1 ]
      ++ snd frame
      ++ [CLoadRef 1 | lane /= HoV]
      ++ [ CInvokeStatic "ghcjvm/rts/ApplyFrame" (fst frame)
             "()Lghcjvm/rts/Info;"
         , CInvokeVirtual "ghcjvm/rts/Fiber" "pushContinuation"
             "(Lghcjvm/rts/Info;)V" ]
    , st))

-- | Higher-order tail call through @Apply@. The @Apply@ entry is
-- selected by each argument's own lane ('hoLaneOfArg'), never by
-- the call's result shape, mirroring the Java codegen's
-- @genericApply@ tail protocol: one lane argument alone rides
-- @apply1W@\/@apply1R@, one trailing void rides the void-carrying
-- @applyWordVoid@\/@applyRefVoid@ entries, two lane arguments ride
-- the typed @apply2WW@\/@apply2WR@\/@apply2RW@\/@apply2RR@ entries,
-- and wider or void-mixed applications push surplus arguments as
-- @ApplyFrame@s (rightmost first) under the head apply, exactly as
-- sequential single-argument applies would. Every shape returns
-- the @Apply@ status int to the dispatcher with @f.next@ installed
-- by @Apply@ itself on saturation.
--
-- Zero-argument application to a lifted closure (@MApp f []@, e.g.
-- a @bool@ arm returning its @f@\/@ds@ parameter) is evaluation of
-- that closure, not a void apply: the slot may hold an unevaluated
-- thunk, so it is forced through the RTS enter protocol
-- ('forceEnter': @Thunk.enterForCaseReturn@, whose ENTER decline
-- blackholes and updates via the dispatcher) rather than delivered
-- as if already in WHNF. A word result from a lifted slot is a lane
-- mismatch and fails closed, mirroring 'lowerVarTail'; multi-result
-- Result registers are filled by the callee.
lowerHigherOrderTail :: MCtx -> LEnv -> Loc -> [MstgArg] -> ResShape -> GenM [COp]
lowerHigherOrderTail ctx env loc args res = case loc of
  LRJava slot -> hoApply slot
  LRParam slot -> hoApply slot
  _ -> refuseGen "higher-order call shape"
  where
    hoApply slot
      | null args = if res == ResR
          then forceEnter slot
          else refuseGen "zero-argument lifted closure in word position"
      | otherwise = do
          lanes <- mapM (hoLaneOfArg ctx env) args
          applyLanes ctx env slot (zip args lanes)

applyLanes :: MCtx -> LEnv -> Int -> [(MstgArg, HoLane)] -> GenM [COp]
applyLanes ctx env target pairedArgs = applyTo target pairedArgs
  where
    applyTo slot paired = case paired of
            [(a, HoW)] -> hoHead slot (a, HoW) []
            [(a, HoR)] -> hoHead slot (a, HoR) []
            [pair@(_, HoV)] -> hoHead slot pair []
            [(a, HoW), (_, HoV)] -> do
              aops <- lowerWArg ctx env a
              GenM (\st -> Right
                (hoCallOps slot aops "applyWordVoid"
                  "(Lghcjvm/rts/Fiber;Ljava/lang/Object;J)I", st))
            [(a, HoR), (_, HoV)] -> do
              aops <- lowerRArg ctx env a
              GenM (\st -> Right
                (hoCallOps slot aops "applyRefVoid"
                  "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)I", st))
            [(a, la), (b, lb)]
              | la /= HoV && lb /= HoV -> do
                  aops <- hoArgOps ctx env (a, la)
                  bops <- hoArgOps ctx env (b, lb)
                  let (nm, desc) = case (la, lb) of
                        (HoW, HoW) -> ("apply2WW",
                          "(Lghcjvm/rts/Fiber;Ljava/lang/Object;JJ)I")
                        (HoW, HoR) -> ("apply2WR",
                          "(Lghcjvm/rts/Fiber;Ljava/lang/Object;JLjava/lang/Object;)I")
                        (HoR, HoW) -> ("apply2RW",
                          "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;J)I")
                        _ -> ("apply2RR",
                          "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;Ljava/lang/Object;)I")
                  GenM (\st -> Right
                    ([CLoadRef 1, CLoadRef slot] ++ aops ++ bops
                      ++ [CInvokeStatic "ghcjvm/rts/Apply" nm desc
                         , CIReturn], st))
            _ -> hoGeneral slot paired
    hoCallOps slot aops nm desc =
      [CLoadRef 1, CLoadRef slot] ++ aops
        ++ [CInvokeStatic "ghcjvm/rts/Apply" nm desc, CIReturn]
    -- Head apply with surplus frames already on the explicit stack.
    hoHead slot headArg surplus = do
      hOps <- hoArgOps ctx env headArg
      let (nm, desc) = hoHeadApply (snd headArg)
      GenM (\st -> Right
        (surplus ++ [CLoadRef 1, CLoadRef slot] ++ hOps
          ++ [CInvokeStatic "ghcjvm/rts/Apply" nm desc, CIReturn], st))
    -- Wider shapes: surplus arguments (application order after the
    -- head) become @ApplyFrame@s pushed rightmost-first, then the
    -- head argument applies now -- the @pushApplyFrames@ discipline.
    hoGeneral slot paired = case paired of
      (h : rest) -> do
        frames <- mapM (hoFrameOps ctx env) (reverse rest)
        hoHead slot h (concat frames)
      [] -> refuseGen "higher-order call shape"

-- | Instance @$direct@ worker name and descriptor for a label.
workerName :: Int -> String
workerName label = "b" ++ show label ++ "$direct"

-- | @$direct@ descriptor for @nw@ words and @nr@ refs.
directDesc :: Int -> Int -> String
directDesc nw nr =
  "(Lghcjvm/rts/Fiber;" ++ concat (replicate nw "J")
    ++ concat (replicate nr "Ljava/lang/Object;") ++ ")I"

-- | Generate a body with a fresh slot supply, returning ops and slots.
withBodyGen :: Int -> GenM [COp] -> GenM ([COp], [(Int, SlotType)])
withBodyGen base gen = withBody base gen

-- ---------------------------------------------------------------------------
-- Closure-tier bytecode
-- ---------------------------------------------------------------------------

-- | Java local types in closure-tier methods. Long locals take two
-- slots (like long params); frames declare one entry per variable
-- (@long@, mirroring @boot-archive@ classes).
data SlotType = SInt | SLong | SRef deriving (Eq, Show)

-- | Slots occupied by one local.
slotSize :: SlotType -> Int
slotSize SLong = 2
slotSize _ = 1

-- | Closure-tier instructions. Symbolic references (owners, names,
-- descriptors, strings) are interned by the encoder; the operand
-- stack is empty at every label. All branches must be forward.
data COp
  = CLabel String
  | CGoTo String
  | CGoToW String
  | CIfEq String | CIfNe String
  | CIfGt String | CIfLe String
  | CIfCmpEq String | CIfCmpNe String | CIfCmpLt String
  | CIfCmpLe String | CIfCmpGt String | CIfCmpGe String
  | CIfNull String | CIfNonNull String
  | CIfAcmpEq String | CIfAcmpNe String
  | CTableSwitch String [String]
  | CPushInt Int
  | CPushLong Integer
  | CPushString String
  | CNull
  | CPop | CPop2 | CDup | CDup2
  | CLoadInt Int | CStoreInt Int
  | CLoadRef Int | CStoreRef Int
  | CLoadLong Int | CStoreLong Int
  | CGetField String String String
  | CPutField String String String
  | CGetStatic String String String
  | CNew String
  | CCheckCast String
  | CInstanceOf String
  | CNewByteArray | CAStoreByte
  | CNewLongArray
  | CNewRefArray String
  | CALoadW | CAStoreW | CALoadR | CAStoreR | CALoadI
  | CInvokeStatic String String String
  | CInvokeVirtual String String String
  | CInvokeSpecial String String String
  | CLAdd | CLSub | CLMul | CLDiv | CLRem | CLNeg
  | CLAnd | CLOr | CLXor | CLShl | CLShr | CLShrL | CLCmp
  | CFAdd | CFSub | CFMul | CFDiv | CFCmpL | CFCmpG
  | CDAdd | CDSub | CDMul | CDDiv | CDCmpL | CDCmpG
  | CL2I | CI2L
  | CL2F | CL2D | CF2L | CD2L | CF2D | CD2F
  | CIReturn | CAReturn | CReturn
  | CLdcCondy String String String
  | CFault Int String
  deriving (Eq, Show)

-- | One closure-tier method: params occupy @[0..paramSlots)@, added
-- locals are zeroed at the top and declared once by an append frame.
data CMethod = CMethod
  { cmName :: String
  , cmDesc :: String
  , cmAccess :: Int
  , cmParamSlots :: Int
  , cmLocals :: [(Int, SlotType)]
  , cmOps :: [COp]
  } deriving (Eq, Show)

-- | Bootstrap key for the single condy shape used here.
data BsmKey = BsmKey String String String deriving (Eq, Show)

-- | Words on the operand stack pushed by one descriptor's return.
retWords :: String -> Either String Int
retWords desc = case dropWhile (/= ')') desc of
  (')' : 'V' : _) -> Right 0
  (')' : 'J' : _) -> Right 2
  (')' : 'D' : _) -> Right 2
  (')' : _ : _) -> Right 1
  _ -> Left ("production-rts: bad descriptor " ++ desc)

-- | Words popped for one descriptor's arguments (no @this@).
argWords :: String -> Either String Int
argWords desc = case desc of
  ('(' : rest) -> go rest 0
  _ -> Left ("production-rts: bad descriptor " ++ desc)
  where
    go (')' : _) n = Right n
    go ('J' : xs) n = go xs (n + 2)
    go ('D' : xs) n = go xs (n + 2)
    go ('L' : xs) n = go (drop 1 (dropWhile (/= ';') xs)) (n + 1)
    go ('[' : xs) n = go (skipArray xs) (n + 1)
    go (_ : xs) n = go xs (n + 1)
    go [] _ = Left ("production-rts: bad descriptor " ++ desc)
    skipArray xs = case xs of
      ('L' : _) -> drop 1 (dropWhile (/= ';') xs)
      ('[' : rest) -> skipArray rest
      (_ : rest) -> rest
      [] -> []

-- | Field/method type words: @J@\/@D@ take two, @V@ takes none.
typeWords :: String -> Int
typeWords "J" = 2
typeWords "D" = 2
typeWords "V" = 0
typeWords _ = 1

-- | Operand-stack depth change (in words) of one instruction.
-- Positive pushes, negative pops. Calls and field access resolve
-- through their descriptors.
stackDelta :: COp -> Either String Int
stackDelta op = case op of
  CLabel _ -> Right 0
  CGoTo _ -> Right 0
  CGoToW _ -> Right 0
  CIfEq _ -> Right (-1)
  CIfNe _ -> Right (-1)
  CIfGt _ -> Right (-1)
  CIfLe _ -> Right (-1)
  CIfCmpEq _ -> Right (-2)
  CIfCmpNe _ -> Right (-2)
  CIfCmpLt _ -> Right (-2)
  CIfCmpLe _ -> Right (-2)
  CIfCmpGt _ -> Right (-2)
  CIfCmpGe _ -> Right (-2)
  CIfNull _ -> Right (-1)
  CIfNonNull _ -> Right (-1)
  CIfAcmpEq _ -> Right (-2)
  CIfAcmpNe _ -> Right (-2)
  CTableSwitch _ _ -> Right (-1)
  CPushInt _ -> Right 1
  CPushLong _ -> Right 2
  CPushString _ -> Right 1
  CNull -> Right 1
  CPop -> Right (-1)
  CPop2 -> Right (-2)
  CDup -> Right 1
  CDup2 -> Right 2
  CLoadInt _ -> Right 1
  CStoreInt _ -> Right (-1)
  CLoadRef _ -> Right 1
  CStoreRef _ -> Right (-1)
  CLoadLong _ -> Right 2
  CStoreLong _ -> Right (-2)
  CGetField _ _ desc -> Right (typeWords (fieldType desc) - 1)
  CPutField _ _ desc -> Right (-1 - typeWords (fieldType desc))
  CGetStatic _ _ desc -> Right (typeWords (fieldType desc))
  CNew _ -> Right 1
  CCheckCast _ -> Right 0
  CInstanceOf _ -> Right 0
  CNewByteArray -> Right 0
  CAStoreByte -> Right (-3)
  CNewLongArray -> Right 0
  CNewRefArray _ -> Right 0
  CALoadW -> Right 0
  CAStoreW -> Right (-4)
  CALoadR -> Right (-1)
  CALoadI -> Right (-1)
  CAStoreR -> Right (-3)
  CInvokeStatic _ _ desc -> do
    args <- argWords desc
    ret <- retWords desc
    Right (ret - args)
  CInvokeVirtual _ _ desc -> callDelta desc
  CInvokeSpecial _ _ desc -> callDelta desc
  CLAdd -> Right (-2)
  CLSub -> Right (-2)
  CLMul -> Right (-2)
  CLDiv -> Right (-2)
  CLRem -> Right (-2)
  CLNeg -> Right 0
  CLAnd -> Right (-2)
  CLOr -> Right (-2)
  CLXor -> Right (-2)
  CLShl -> Right (-1)
  CLShr -> Right (-1)
  CLShrL -> Right (-1)
  CLCmp -> Right (-3)
  CFAdd -> Right (-1)
  CFSub -> Right (-1)
  CFMul -> Right (-1)
  CFDiv -> Right (-1)
  CFCmpL -> Right (-1)
  CFCmpG -> Right (-1)
  CDAdd -> Right (-2)
  CDSub -> Right (-2)
  CDMul -> Right (-2)
  CDDiv -> Right (-2)
  CDCmpL -> Right (-3)
  CDCmpG -> Right (-3)
  CL2I -> Right (-1)
  CL2F -> Right (-1)
  CL2D -> Right 0
  CF2L -> Right 1
  CD2L -> Right 0
  CF2D -> Right 1
  CD2F -> Right (-1)
  CI2L -> Right 1
  CIReturn -> Right (-1)
  CAReturn -> Right (-1)
  CReturn -> Right 0
  CLdcCondy _ _ _ -> Right 1
  CFault _ _ -> Right 0
  where
    callDelta desc = do
      args <- argWords desc
      ret <- retWords desc
      Right (ret - args - 1)
    -- Array descriptors (@[J@, @[L...;@) are single-slot references;
    -- only a bare @J@\/@D@ field takes two slots ('typeWords').
    fieldType desc = desc

-- ---------------------------------------------------------------------------
-- Closure-tier encoder
-- ---------------------------------------------------------------------------

-- | Byte size of one instruction. Constant-pool loads are always
-- the wide form (@ldc_w@ for ints\/strings\/condy, @ldc2_w@ for
-- longs): layout runs before interning, so an instruction's size
-- must not depend on its pool index (see 'shortLdcPool').
opSize :: Int -> COp -> Int
opSize off op = case op of
  CLabel _ -> 0
  CGoTo _ -> 3
  CGoToW _ -> 5
  CIfEq _ -> 3
  CIfNe _ -> 3
  CIfGt _ -> 3
  CIfLe _ -> 3
  CIfCmpEq _ -> 3
  CIfCmpNe _ -> 3
  CIfCmpLt _ -> 3
  CIfCmpLe _ -> 3
  CIfCmpGt _ -> 3
  CIfCmpGe _ -> 3
  CIfNull _ -> 3
  CIfNonNull _ -> 3
  CIfAcmpEq _ -> 3
  CIfAcmpNe _ -> 3
  CTableSwitch _ arms -> 1 + pad + 12 + 4 * length arms
    where pad = (4 - ((off + 1) `mod` 4)) `mod` 4
  CPushInt n
    | n >= -1 && n <= 5 -> 1
    | n >= -128 && n <= 127 -> 2
    | n >= -32768 && n <= 32767 -> 3
    | otherwise -> 3
  CPushLong _ -> 3
  CPushString _ -> 3
  CNull -> 1
  CPop -> 1
  CPop2 -> 1
  CDup -> 1
  CDup2 -> 1
  CLoadInt s -> Closure.localSlotSize s
  CStoreInt s -> Closure.localSlotSize s
  CLoadRef s -> Closure.localSlotSize s
  CStoreRef s -> Closure.localSlotSize s
  CLoadLong s -> Closure.localSlotSize s
  CStoreLong s -> Closure.localSlotSize s
  CGetField _ _ _ -> 3
  CPutField _ _ _ -> 3
  CGetStatic _ _ _ -> 3
  CNew _ -> 3
  CCheckCast _ -> 3
  CInstanceOf _ -> 3
  CNewByteArray -> 2
  CAStoreByte -> 1
  CNewLongArray -> 2
  CNewRefArray _ -> 3
  CALoadW -> 1
  CAStoreW -> 1
  CALoadR -> 1
  CALoadI -> 1
  CAStoreR -> 1
  CInvokeStatic _ _ _ -> 3
  CInvokeVirtual _ _ _ -> 3
  CInvokeSpecial _ _ _ -> 3
  CLAdd -> 1
  CLSub -> 1
  CLMul -> 1
  CLDiv -> 1
  CLRem -> 1
  CLNeg -> 1
  CLAnd -> 1
  CLOr -> 1
  CLXor -> 1
  CLShl -> 1
  CLShr -> 1
  CLShrL -> 1
  CLCmp -> 1
  CFAdd -> 1
  CFSub -> 1
  CFMul -> 1
  CFDiv -> 1
  CFCmpL -> 1
  CFCmpG -> 1
  CDAdd -> 1
  CDSub -> 1
  CDMul -> 1
  CDDiv -> 1
  CDCmpL -> 1
  CDCmpG -> 1
  CL2I -> 1
  CL2F -> 1
  CL2D -> 1
  CF2L -> 1
  CD2L -> 1
  CF2D -> 1
  CD2F -> 1
  CI2L -> 1
  CIReturn -> 1
  CAReturn -> 1
  CReturn -> 1
  CLdcCondy _ _ _ -> 3
  CFault s _ -> Closure.localSlotSize s + 7

-- | Lay out offsets for one method's ops in a single forward pass
-- (tableswitch padding depends on its own offset only).
layoutOps :: [COp] -> [(Int, COp)]
layoutOps = go 0
  where
    go _ [] = []
    go off (op : rest) = (off, op) : go (off + opSize off op) rest

-- | Branch target names referenced by one op.
opTargets :: COp -> [String]
opTargets op = case op of
  CGoTo t -> [t]
  CGoToW t -> [t]
  CIfEq t -> [t]
  CIfNe t -> [t]
  CIfGt t -> [t]
  CIfLe t -> [t]
  CIfCmpEq t -> [t]
  CIfCmpNe t -> [t]
  CIfCmpLt t -> [t]
  CIfCmpLe t -> [t]
  CIfCmpGt t -> [t]
  CIfCmpGe t -> [t]
  CIfNull t -> [t]
  CIfNonNull t -> [t]
  CIfAcmpEq t -> [t]
  CIfAcmpNe t -> [t]
  CTableSwitch def arms -> def : arms
  _ -> []

-- Note [Branch widening]
-- ~~~~~~~~~~~~~~~~~~~~~~~
-- Short branches (@goto@ and the conditional @if*@ forms) carry a
-- signed 16-bit target offset from the branch instruction (JVMS
-- @6.5.goto@, @6.5.if*)@; a method whose branch spans more than
-- 32767 bytes (in either direction) cannot use them, and there is
-- no wide conditional form. 'widenBranches' rewrites only the
-- branches whose offset falls outside @[-32768,32767]@ in the
-- current layout, then re-lays out, because widening one branch
-- grows the span (and may push the @tableswitch@ padding) of
-- others crossing it. The pass is monotone: a widened branch never
-- narrows back, each pass widens at least one branch, and the fuel
-- bound (one pass per original instruction, plus one) therefore
-- reaches a fixed point where every remaining short branch fits.
-- Methods with no out-of-range branch are returned unchanged, so
-- normal methods keep their deterministic minimal encoding and
-- code size.
--
-- @goto t@ widens to the single @goto_w t@ (@0xC8@, signed 32-bit
-- offset, JVMS @6.5.goto_w@), which fits every offset in a method
-- whose @code_length@ already passed the @u2@ bound. A conditional
-- @if t@ widens to the three-instruction expansion
--
-- > if<not-cond> $widen<n>   (short, offset +9)
-- > goto_w t
-- > $widen<n>:
--
-- The inverted short branch always fits (it skips exactly the
-- five-byte @goto_w@); the synthetic label sits at an empty-stack
-- point (the conditional popped its operands, @goto_w@ pushes
-- nothing), so the walk emits its stack-map frame there under the
-- same empty-label invariant as producer labels, and adjacent
-- producer\/synthetic labels sharing one offset still emit a
-- single frame ('enterLabel'). Synthetic names are chosen
-- deterministically as the first @$widen<n>@ not already used as a
-- label in the stream. A widened branch whose target label is
-- missing is left short: 'encodeCMethod' refuses it by name
-- before any bytes are emitted, exactly as before. Backward
-- branches widen by the same rule on the signed offset; their
-- target label was already passed by the walk, which emitted its
-- frame at its (smaller) offset.
widenBranches :: [COp] -> [COp]
widenBranches ops = go (length ops + 2) ops
  where
    go 0 current = current
    go fuel current =
      let placed = layoutOps current
          labelAt = Map.fromList [(name, off) | (off, CLabel name) <- placed]
          used0 = Set.fromList [name | (_, CLabel name) <- placed]
          (next, changed) = rewrite labelAt used0 placed
      in if changed then go (fuel - 1) next else current
    rewrite _ _ [] = ([], False)
    rewrite labelAt used ((off, op) : rest) =
      let adapted = adapt labelAt used off op
      in case adapted of
           Left used1 ->
             let (tailOps, changed1) = rewrite labelAt used1 rest
             in (op : tailOps, changed1)
           Right (used1, expanded) ->
             let (tailOps, _) = rewrite labelAt used1 rest
             in (expanded ++ tailOps, True)
    adapt labelAt used off op = case op of
      CGoTo t | outOfRange labelAt off t -> Right (used, [CGoToW t])
      _ -> case (invertCond op, opTargets op) of
             (Just inv, [t])
               | outOfRange labelAt off t ->
                   let syn = freshSynthetic used
                   in Right (Set.insert syn used, [inv syn, CGoToW t, CLabel syn])
             _ -> Left used
    outOfRange labelAt off t = case Map.lookup t labelAt of
      Nothing -> False
      Just tgt -> let rel = tgt - off in rel < -32768 || rel > 32767
    freshSynthetic used = go (1 :: Int)
      where
        go n | Set.notMember ("$widen" ++ show n) used = "$widen" ++ show n
             | otherwise = go (n + 1)

-- | The inverse short conditional for one conditional branch (the
-- same operands, opposite outcome), or 'Nothing' for non-conditional
-- and already-wide ops. Every conditional 'COp' has an inverse here.
invertCond :: COp -> Maybe (String -> COp)
invertCond op = case op of
  CIfEq _ -> Just CIfNe
  CIfNe _ -> Just CIfEq
  CIfGt _ -> Just CIfLe
  CIfLe _ -> Just CIfGt
  CIfCmpEq _ -> Just CIfCmpNe
  CIfCmpNe _ -> Just CIfCmpEq
  CIfCmpLt _ -> Just CIfCmpGe
  CIfCmpGe _ -> Just CIfCmpLt
  CIfCmpLe _ -> Just CIfCmpGt
  CIfCmpGt _ -> Just CIfCmpLe
  CIfNull _ -> Just CIfNonNull
  CIfNonNull _ -> Just CIfNull
  CIfAcmpEq _ -> Just CIfAcmpNe
  CIfAcmpNe _ -> Just CIfAcmpEq
  _ -> Nothing

-- | Stack-map frame kinds used here: every join carries an empty
-- operand stack and unchanged locals, so @same_frame@ (plus one
-- leading @append@ when the method adds locals) suffices. Longs never
-- appear in frames because no method declares long locals.
data FrameKind = SameFrame | AppendFrame [(Int, SlotType)]
  deriving (Eq, Show)

-- | Encode one closure-tier method: code bytes, @(offset, frame)@
-- pairs, maximum stack depth, pool and condy bootstraps. Out-of-range
-- short branches are widened first (Note [Branch widening]). Fails
-- closed on missing labels, nonempty stacks at labels, or stack
-- underflow.
encodeCMethod :: Pool -> String -> CMethod
              -> Either String ([Word8], [(Int, Int, Bool)], Int, Pool, [BsmKey])
encodeCMethod pool _owner cm = do
  let placed = layoutOps (widenBranches (cmOps cm))
  let labelAt = Map.fromList [(name, off) | (off, CLabel name) <- placed]
  -- Total end offset in one strict pass: the accumulator after the
  -- final op is exactly what 'last placed' used to project (0 on the
  -- empty layout, no partial, no lazy fold).
  let endOff = endOffset placed
  mapM_ (checkLabel labelAt endOff) (concatMap (opTargets . snd) placed)
  let initSt = WalkSt 0 0 (-1) False [] pool []
  (bytes, st1) <- walk cm placed labelAt endOff initSt
  Right (bytes, reverse (walkFrames st1), walkMax st1, walkPool st1, walkBsms st1)
  where
    checkLabel labelAt endOff name = case Map.lookup name labelAt of
      Nothing -> Left ("production-rts: missing label " ++ name)
      Just off ->
        if off >= 0 && off < endOff then Right ()
        else Left ("production-rts: label out of range " ++ name)
    -- Total strict end offset over a laid-out op stream: 0 on the
    -- empty layout, else the end of the final op (the layout is
    -- contiguous, so the last op's end is the code size). The
    -- accumulator is forced at every step (INV-QUAL-004: total strict
    -- explicit recursion, identical values on every input).
    endOffset :: [(Int, COp)] -> Int
    endOffset = go 0
      where
        go acc [] = acc
        go _ ((off, op) : rest) =
          let acc' = off + opSize off op in acc' `seq` go acc' rest

-- | Encode collected frame specs with the final pool.
encodeFrames :: Pool -> String -> CMethod -> [(Int, Int, Bool)]
             -> Either String ([Word8], Pool)
encodeFrames pool owner cm specs = do
  mapM_ (\(_, delta, _) -> Closure.checkFrameDelta "production-rts" delta) specs
  if any (\(_, _, first) -> first) specs then do
    (locals, pool1) <- workerFrame pool owner cm
    let encode (_, delta, first)
          | first = [255] ++ putU2 delta ++ putU2 (length locals)
              ++ concat locals ++ putU2 0
          | otherwise = sameFrame delta
    pure (concatMap encode specs, pool1)
  else pure (concatMap (\(_, delta, _) -> sameFrame delta) specs, pool)

-- Note [Worker locals at branch targets]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A worker can restore many saved values before its first case split.
-- A JVM append_frame admits at most three added locals and has no
-- explicit count. Emit a full_frame at the first target instead. All
-- slots have a fixed kind and are initialized in the worker prologue
-- so subsequent empty-stack targets can use same_frame. Long locals
-- occupy two slots but just one verification_type_info (JVMS 4.7.4).
workerFrame :: Pool -> String -> CMethod -> Either String ([[Word8]], Pool)
workerFrame pool owner cm = do
  let suffix = drop (length "(Lghcjvm/rts/Fiber;") (cmDesc cm)
      nw = length (takeWhile (== 'J') suffix)
      nr = cmParamSlots cm - instanceBase nw 0
  if nr < 0 || cmDesc cm /= directDesc nw nr || cmAccess cm .&. 8 /= 0
    then Left ("production-rts: invalid worker frame " ++ cmName cm)
    else pure ()
  (thisIdx, pool1) <- internClass owner pool
  (fiberIdx, pool2) <- internClass "ghcjvm/rts/Fiber" pool1
  (objIdx, pool3) <- internClass "java/lang/Object" pool2
  let object i = 7 : putU2 i
      local (_, SInt) = [1]
      local (_, SLong) = [4]
      local (_, SRef) = object objIdx
      types = [object thisIdx, object fiberIdx] ++ replicate nw [4]
        ++ replicate nr (object objIdx) ++ map local (sortOn fst (cmLocals cm))
  Closure.checkU2Limit "production-rts: frame locals" (length types)
  pure (types, pool3)

-- | Encoder walk state. Frames are collected as @(offset, delta,
-- append?)@ specs and encoded after the pool is complete (frame bytes
-- reference pool class indices).
data WalkSt = WalkSt
  { walkDepth :: Int
  , walkMax :: Int
  , walkPrev :: Int
  , walkAppended :: Bool
  , walkFrames :: [(Int, Int, Bool)]
  , walkPool :: Pool
  , walkBsms :: [BsmKey]
  }

-- | Encode placed ops to bytes.
walk :: CMethod -> [(Int, COp)] -> Map.Map String Int -> Int -> WalkSt
     -> Either String ([Word8], WalkSt)
walk _ [] _ _ st = Right ([], st)
walk cm ((off, op) : rest) labelAt endOff st = do
  st1 <- enterLabel cm off op st
  delta <- stackDelta op
  let depth1 = walkDepth st1 + delta
  _ <- if depth1 < 0
    then Left ("production-rts: stack underflow at offset " ++ show off
         ++ " in " ++ cmName cm ++ " at " ++ take 128 (show op))
    else Right ()
  -- CFault expands to aload, ldc, invokevirtual, ireturn. It has
  -- zero net effect but needs two slots even in a code-free module.
  let peak = case op of
        CFault _ _ -> walkDepth st1 + 2
        _ -> depth1
      max1 = max (walkMax st1) peak
  let st2 = st1 { walkDepth = depth1, walkMax = max1 }
  st3 <- checkReturn off op st2
  (bytes, pool1, bsms1) <- encodeOpAt off op labelAt (walkPool st3)
  (restBytes, st4) <- walk cm rest labelAt endOff
    (st3 { walkPool = pool1, walkBsms = walkBsms st3 ++ bsms1 })
  Right (bytes ++ restBytes, st4)

-- | Handle labels: empty stack required, frame emitted. The first
-- frame declares added locals (@append@); the rest are @same_frame@
-- (locals provably unchanged: fixed slot types, no long locals).
enterLabel :: CMethod -> Int -> COp -> WalkSt -> Either String WalkSt
enterLabel cm off (CLabel _) st =
  if walkDepth st /= 0
  then Left "production-rts: nonempty stack at label"
  else
    let delta = off - walkPrev st - 1
    -- Adjacent branch targets denote one JVM offset. Its frame
    -- was emitted for the first label. A backward branch targets a
    -- label already passed here, whose frame was emitted at its
    -- smaller offset; the walk needs no second frame for it.
    in if off == walkPrev st then Right st
    else if delta < 0
      then Left "production-rts: backward branch"
      else Right (emitFrame cm off delta st)
enterLabel _ _ _ st = Right st

-- | Emit one frame spec at a label.
emitFrame :: CMethod -> Int -> Int -> WalkSt -> WalkSt
emitFrame cm off delta st
  | null (cmLocals cm) =
      st { walkPrev = off
         , walkFrames = (off, delta, False) : walkFrames st }
  | not (walkAppended st) =
      st { walkPrev = off, walkAppended = True
         , walkFrames = (off, delta, True) : walkFrames st }
  | otherwise =
      st { walkPrev = off
         , walkFrames = (off, delta, False) : walkFrames st }

-- | @same_frame@ (or extended) for an empty-stack join.
sameFrame :: Int -> [Word8]
sameFrame delta
  | delta >= 0 && delta < 64 = [fromIntegral delta]
  | otherwise = 251 : putU2 delta

-- | Return-shape depth checks.
checkReturn :: Int -> COp -> WalkSt -> Either String WalkSt
checkReturn off op st = case op of
  -- Depth is post-delta here (the walk applies 'stackDelta' first),
  -- so a well-formed ireturn\/areturn leaves depth 0: its single
  -- result slot was consumed by the return itself.
  CIReturn ->
    if walkDepth st == 0 then Right st
    else Left ("production-rts: bad stack at ireturn " ++ show off)
  CAReturn ->
    if walkDepth st == 0 then Right st
    else Left ("production-rts: bad stack at areturn " ++ show off)
  CReturn ->
    if walkDepth st == 0 then Right st
    else Left ("production-rts: bad stack at return " ++ show off)
  CFault _ _ ->
    if walkDepth st == 0 then Right st
    else Left ("production-rts: bad stack at fault " ++ show off)
  _ -> Right st

-- | Small-int encodings (@iconst@\/@bipush@\/@sipush@). Larger
-- constants go through the pool (@pushIntPool@).
pushInt :: Int -> [Word8]
pushInt n
  | n >= -1 && n <= 5 = [fromIntegral (n + 3)]
  | n >= -128 && n <= 127 = [0x10, fromIntegral n]
  | otherwise = [0x11] ++ putI2 n

-- | Int constant, spilling to the pool past @sipush@ range.
pushIntPool :: Int -> Pool -> Either String ([Word8], Pool)
pushIntPool n pool
  | n >= -32768 && n <= 32767 = Right (pushInt n, pool)
  | otherwise =
      let (intIdx, pool1) = intern (CpInt n) pool
      in shortLdcPool 0x12 intIdx pool1

-- | Wide @ldc_w@ (opcode @0x13@, unsigned two-byte pool index,
-- JVMS @6.5.ldc_w@) with a pool-overflow guard. The wide form is
-- emitted for every index, small or large: layout ('opSize') runs
-- before interning and cannot know whether an index will fit in
-- the short @ldc@ @u1@ form, so a pool-dependent length would
-- desynchronise label offsets and branch distances from the
-- emitted bytes. @ldc_w@ accepts any valid @u2@ index, including
-- small ones; indices past the @u2@ bound (or negative, or a
-- non-@ldc@ opcode) fail closed. The class-level
-- @constant_pool_count@ bound stays with 'freezePool'.
shortLdcPool :: Word8 -> Int -> Pool -> Either String ([Word8], Pool)
shortLdcPool opcode idx pool
  | opcode == 0x12 && idx >= 0 && idx <= 65535 =
      Right ([0x13] ++ putU2 idx, pool)
  | otherwise = Left "production-rts: constant pool index overflow"

-- | Short load\/store forms (@x_0..3@, else @x@, else @wide x@):
-- slots past the @u1@ range ride the @wide@ encoding instead of
-- truncating, and slots past the @u2@ bound are refused.
shortOpE :: Word8 -> Word8 -> Int -> Either String [Word8]
shortOpE base short0 s
  | s >= 0 && s < 4 = Right [short0 + fromIntegral s]
  | otherwise = localSlotBytes base s


-- | Signed 32-bit big-endian.
putI4 :: Int -> [Word8]
putI4 n = concatMap byte [24, 16, 8, 0]
  where
    byte sh = [fromIntegral ((n `shiftR` sh) .&. 0xFF)]

-- | Intern a long constant.
internLong :: Integer -> Pool -> Either String (Int, Pool)
internLong n pool = Right (intern (CpLong n) pool)

-- | Intern a string constant.
internString :: String -> Pool -> Either String (Int, Pool)
internString text pool = do
  (utfIdx, pool1) <- internUtf8 text pool
  Right (intern (CpString utfIdx) pool1)

-- | Intern a @NameAndType@ entry.
internNameAndType :: String -> String -> Pool -> Either String (Int, Pool)
internNameAndType name desc pool = do
  (nameIdx, pool1) <- internUtf8 name pool
  (descIdx, pool2) <- internUtf8 desc pool1
  Right (intern (CpNameAndType nameIdx descIdx) pool2)

-- | Intern the single condy shape: @Dynamic@ (@code@\/@Object@) on the
-- @LinkerCondyBootstrap.bootstrap@ handle at bootstrap-table index 0
-- with @(unit, module, symbol)@ string arguments.
internCondy :: Pool -> String -> String -> String -> Either String (Int, Pool)
internCondy pool unit modName symbol = do
  (bsmRef, pool1) <- methodRef pool "ghcjvm/rts/LinkerCondyBootstrap"
    "bootstrap"
    "(Ljava/lang/invoke/MethodHandles$Lookup;Ljava/lang/String;Ljava/lang/Class;Ljava/lang/String;Ljava/lang/String;Ljava/lang/String;)Ljava/lang/Object;"
  let (_, pool2) = intern (CpMethodHandle 6 bsmRef) pool1
  (unitUtf, pool3) <- internUtf8 unit pool2
  (modUtf, pool4) <- internUtf8 modName pool3
  (symUtf, pool5) <- internUtf8 symbol pool4
  let (_, pool6) = intern (CpString unitUtf) pool5
      (_, pool7) = intern (CpString modUtf) pool6
      (_, pool8) = intern (CpString symUtf) pool7
  (natIdx, pool9) <- internNameAndType "code" "Ljava/lang/Object;" pool8
  Right (intern (CpDynamic 0 natIdx) pool9)

-- | Encode one placed instruction at its laid-out offset. Pool
-- loads use the wide forms (@ldc_w@ via 'shortLdcPool', @ldc2_w@
-- for longs) whose fixed three-byte length matches 'opSize' at
-- every pool index; the single condy shape uses bootstrap table
-- index 0 and is deduplicated by the class assembler.
encodeOpAt :: Int -> COp -> Map.Map String Int -> Pool
           -> Either String ([Word8], Pool, [BsmKey])
encodeOpAt off op labelAt pool = case op of
  CLabel _ -> Right ([], pool, [])
  CGoTo t -> branch 0xA7 t
  CGoToW t -> branchW t
  CIfEq t -> branch 0x99 t
  CIfNe t -> branch 0x9A t
  CIfGt t -> branch 0x9D t
  CIfLe t -> branch 0x9E t
  CIfCmpEq t -> branch 0x9F t
  CIfCmpNe t -> branch 0xA0 t
  CIfCmpLt t -> branch 0xA1 t
  CIfCmpLe t -> branch 0xA4 t
  CIfCmpGt t -> branch 0xA3 t
  CIfCmpGe t -> branch 0xA2 t
  CIfNull t -> branch 0xC6 t
  CIfNonNull t -> branch 0xC7 t
  CIfAcmpEq t -> branch 0xA5 t
  CIfAcmpNe t -> branch 0xA6 t
  CTableSwitch def arms -> do
    defOff <- target def
    armOffs <- mapM target arms
    let pad = replicate ((4 - ((off + 1) `mod` 4)) `mod` 4) 0
        rel o = putI4 (o - off)
    Right ([0xAA] ++ pad ++ rel defOff ++ putI4 0
             ++ putI4 (length arms - 1) ++ concatMap rel armOffs, pool, [])
  CPushInt n -> do
    (bytes, pool1) <- pushIntPool n pool
    Right (bytes, pool1, [])
  CPushLong n -> do
    (idx, pool1) <- internLong n pool
    Right ([0x14] ++ putU2 idx, pool1, [])
  CPushString text -> do
    (idx, pool1) <- internString text pool
    (bytes, pool2) <- shortLdcPool 0x12 idx pool1
    Right (bytes, pool2, [])
  CNull -> Right ([0x01], pool, [])
  CPop -> Right ([0x57], pool, [])
  CPop2 -> Right ([0x58], pool, [])
  CDup -> Right ([0x59], pool, [])
  CDup2 -> Right ([0x5C], pool, [])
  CLoadInt s -> do bytes <- shortOpE 0x15 0x1A s; Right (bytes, pool, [])
  CStoreInt s -> do bytes <- shortOpE 0x36 0x3B s; Right (bytes, pool, [])
  CLoadRef s -> do bytes <- shortOpE 0x19 0x2A s; Right (bytes, pool, [])
  CStoreRef s -> do bytes <- shortOpE 0x3A 0x4B s; Right (bytes, pool, [])
  CLoadLong s -> do bytes <- shortOpE 0x16 0x1E s; Right (bytes, pool, [])
  CStoreLong s -> do bytes <- shortOpE 0x37 0x3F s; Right (bytes, pool, [])
  CGetField owner name desc -> do
    (idx, pool1) <- fieldRef pool owner name desc
    Right ([0xB4] ++ putU2 idx, pool1, [])
  CPutField owner name desc -> do
    (idx, pool1) <- fieldRef pool owner name desc
    Right ([0xB5] ++ putU2 idx, pool1, [])
  CGetStatic owner name desc -> do
    (idx, pool1) <- fieldRef pool owner name desc
    Right ([0xB2] ++ putU2 idx, pool1, [])
  CNew owner -> do
    (idx, pool1) <- internClass owner pool
    Right ([0xBB] ++ putU2 idx, pool1, [])
  CCheckCast owner -> do
    (idx, pool1) <- internClass owner pool
    Right ([0xC0] ++ putU2 idx, pool1, [])
  CInstanceOf owner -> do
    (idx, pool1) <- internClass owner pool
    Right ([0xC1] ++ putU2 idx, pool1, [])
  CNewByteArray -> Right ([0xBC, 0x08], pool, [])
  CAStoreByte -> Right ([0x54], pool, [])
  CNewLongArray -> Right ([0xBC, 0x0B], pool, [])
  CNewRefArray owner -> do
    (idx, pool1) <- internClass owner pool
    Right ([0xBD] ++ putU2 idx, pool1, [])
  CALoadW -> Right ([0x2F], pool, [])
  CAStoreW -> Right ([0x50], pool, [])
  CALoadR -> Right ([0x32], pool, [])
  CALoadI -> Right ([0x2E], pool, [])
  CAStoreR -> Right ([0x53], pool, [])
  CInvokeStatic owner name desc -> do
    (idx, pool1) <- methodRef pool owner name desc
    Right ([0xB8] ++ putU2 idx, pool1, [])
  CInvokeVirtual owner name desc -> do
    (idx, pool1) <- methodRef pool owner name desc
    Right ([0xB6] ++ putU2 idx, pool1, [])
  CInvokeSpecial owner name desc -> do
    (idx, pool1) <- methodRef pool owner name desc
    Right ([0xB7] ++ putU2 idx, pool1, [])
  CLAdd -> Right ([0x61], pool, [])
  CLSub -> Right ([0x65], pool, [])
  CLMul -> Right ([0x69], pool, [])
  CLDiv -> Right ([0x6D], pool, [])
  CLRem -> Right ([0x71], pool, [])
  CLNeg -> Right ([0x75], pool, [])
  CLAnd -> Right ([0x7F], pool, [])
  CLOr -> Right ([0x81], pool, [])
  CLXor -> Right ([0x83], pool, [])
  CLShl -> Right ([0x79], pool, [])
  CLShr -> Right ([0x7B], pool, [])
  CLShrL -> Right ([0x7D], pool, [])
  CLCmp -> Right ([0x94], pool, [])
  CFAdd -> Right ([0x62], pool, [])
  CFSub -> Right ([0x66], pool, [])
  CFMul -> Right ([0x6A], pool, [])
  CFDiv -> Right ([0x6E], pool, [])
  CFCmpL -> Right ([0x95], pool, [])
  CFCmpG -> Right ([0x96], pool, [])
  CDAdd -> Right ([0x63], pool, [])
  CDSub -> Right ([0x67], pool, [])
  CDMul -> Right ([0x6B], pool, [])
  CDDiv -> Right ([0x6F], pool, [])
  CDCmpL -> Right ([0x97], pool, [])
  CDCmpG -> Right ([0x98], pool, [])
  CL2I -> Right ([0x88], pool, [])
  CL2F -> Right ([0x89], pool, [])
  CL2D -> Right ([0x8A], pool, [])
  CF2L -> Right ([0x8C], pool, [])
  CD2L -> Right ([0x8F], pool, [])
  CF2D -> Right ([0x8D], pool, [])
  CD2F -> Right ([0x90], pool, [])
  CI2L -> Right ([0x85], pool, [])
  CIReturn -> Right ([0xAC], pool, [])
  CAReturn -> Right ([0xB0], pool, [])
  CReturn -> Right ([0xB1], pool, [])
  CLdcCondy unit modName symbol -> do
    (dynIdx, pool1) <- internCondy pool unit modName symbol
    (bytes, pool2) <- shortLdcPool 0x12 dynIdx pool1
    Right (bytes, pool2, [BsmKey unit modName symbol])
  CFault slot msg -> do
    (msgIdx, pool1) <- internString msg pool
    (bytes, pool2) <- shortLdcPool 0x12 msgIdx pool1
    (refIdx, pool3) <- methodRef pool2 "ghcjvm/rts/Fiber" "fault"
      "(Ljava/lang/String;)I"
    slotBytes <- shortOpE 0x19 0x2A slot
    Right (slotBytes ++ bytes ++ [0xB6] ++ putU2 refIdx ++ [0xAC], pool3, [])
  where
    target name = case Map.lookup name labelAt of
      Nothing -> Left ("production-rts: missing label " ++ name)
      Just tgt
        | tgt <= off -> Left ("production-rts: backward branch to " ++ name)
        | otherwise -> Right tgt
    branch opcode name = do
      tgt <- target name
      let rel = tgt - off
      _ <- if rel >= -32768 && rel <= 32767 then Right ()
        else Left ("production-rts: branch out of range to " ++ name)
      Right ([opcode] ++ putI2 rel, pool, [])
    -- @goto_w@ (JVMS @6.5.goto_w@): opcode @0xC8@ with a signed
    -- 32-bit offset. Reachable only through 'widenBranches', whose
    -- fixed point guarantees the short form did not fit; the
    -- 32-bit guard stays fail-closed for any other caller.
    branchW name = do
      tgt <- target name
      let rel = tgt - off
      _ <- if rel >= -2147483648 && rel <= 2147483647 then Right ()
        else Left ("production-rts: branch out of range to " ++ name)
      Right ([0xC8] ++ putI4 rel, pool, [])

-- ---------------------------------------------------------------------------
-- Closure-tier class assembly
-- ---------------------------------------------------------------------------

-- | Assemble one closure-tier method into @method_info@ bytes.
assembleMethod :: String -> Pool -> CMethod -> Either String ([Word8], Pool, [BsmKey])
assembleMethod owner pool cm = do
  (code, frameSpecs, maxStack, pool1, bsms) <- encodeCMethod pool "" cm
  let maxLocals0 = cmParamSlots cm + sum (map (slotSize . snd) (cmLocals cm))
  Closure.checkU2Limit "production-rts: max_stack" maxStack
  Closure.checkU2Limit "production-rts: max_locals" maxLocals0
  Closure.checkU2Limit "production-rts: code_length" (length code)
  Closure.checkU2Limit "production-rts: frame count" (length frameSpecs)
  (frameBytes, pool2) <- encodeFrames pool1 owner cm frameSpecs
  (nameIdx, pool3) <- internUtf8 (cmName cm) pool2
  (descIdx, pool4) <- internUtf8 (cmDesc cm) pool3
  (codeIdx, pool5) <- internUtf8 "Code" pool4
  (smtIdx, pool6) <- internUtf8 "StackMapTable" pool5
  let maxLocals = maxLocals0
      smtAttr
        | null frameSpecs = []
        | otherwise =
            putU2 smtIdx ++ putU4 (2 + length frameBytes)
              ++ putU2 (length frameSpecs) ++ frameBytes
      codeBody =
        putU2 maxStack ++ putU2 maxLocals
          ++ putU4 (length code) ++ code
          ++ putU2 0
          ++ putU2 (if null frameSpecs then 0 else 1)
          ++ smtAttr
      methodInfo =
        putU2 (cmAccess cm) ++ putU2 nameIdx ++ putU2 descIdx
          ++ putU2 1
          ++ putU2 codeIdx ++ putU4 (length codeBody) ++ codeBody
  Right (methodInfo, pool6, bsms)

-- | Assemble a full closure-tier class: @Code@ subclass with fields,
-- methods and the single condy bootstrap table.
assembleClosureClass :: String -> [(String, String)] -> [CMethod] -> BsmKey
                     -> Either String BS.ByteString
assembleClosureClass owner fields methods bsm = do
  Closure.checkU2Limit "production-rts: field count" (length fields)
  Closure.checkU2Limit "production-rts: method count" (length methods)
  (methodBytesList, pool1, bsms) <- assembleAll emptyPool methods
  -- All bootstrap keys must agree: a single linear scan decides
  -- emptiness, unanimity, and conflict directly instead of allocating
  -- a deduplicated copy with 'nub' first (identical outcomes).
  _ <- case bsms of
    [] -> Right ()
    (key : rest) ->
      if all (== key) rest
        then
          if key == bsm then Right ()
          else Left "production-rts: condy bootstrap mismatch"
        else Left "production-rts: multiple condy bootstraps"
  (thisIdx, pool2) <- internClass owner pool1
  (superIdx, pool3) <- internClass "ghcjvm/rts/Code" pool2
  (fieldBytesList, pool4) <- assembleFields pool3 fields
  (bsmAttr, pool5) <- assembleBsm pool4 bsm (not (null bsms))
  poolBytes <- freezePool pool5
  let header = [0xCA, 0xFE, 0xBA, 0xBE, 0x00, 0x00, 0x00, 0x45]
      body = header ++ putU2 (poolCount pool5)
        ++ poolBytes
        ++ putU2 0x0031 ++ putU2 thisIdx ++ putU2 superIdx
        ++ putU2 0
        ++ putU2 (length fields) ++ concat fieldBytesList
        ++ putU2 (length methods) ++ concat methodBytesList
        ++ putU2 (if null bsmAttr then 0 else 1) ++ bsmAttr
  Right (BS.pack body)
  where
    assembleAll pool [] = Right ([], pool, [])
    assembleAll pool (m : rest) = do
      (bytes, pool1, bsms1) <- assembleMethod owner pool m
      (restBytes, pool2, bsms2) <- assembleAll pool1 rest
      Right (bytes : restBytes, pool2, bsms1 ++ bsms2)

-- | Assemble @private final@ fields.
assembleFields :: Pool -> [(String, String)] -> Either String ([[Word8]], Pool)
assembleFields pool [] = Right ([], pool)
assembleFields pool ((name, desc) : rest) = do
  (nameIdx, pool1) <- internUtf8 name pool
  (descIdx, pool2) <- internUtf8 desc pool1
  (restBytes, pool3) <- assembleFields pool2 rest
  Right ((putU2 0x0012 ++ putU2 nameIdx ++ putU2 descIdx ++ putU2 0)
           : restBytes, pool3)

-- | Assemble the single-entry @BootstrapMethods@ attribute (or nothing
-- when the class uses no condy).
assembleBsm :: Pool -> BsmKey -> Bool -> Either String ([Word8], Pool)
assembleBsm pool _ False = Right ([], pool)
assembleBsm pool (BsmKey unit modName symbol) True = do
  (bsmRef, pool1) <- methodRef pool "ghcjvm/rts/LinkerCondyBootstrap"
    "bootstrap"
    "(Ljava/lang/invoke/MethodHandles$Lookup;Ljava/lang/String;Ljava/lang/Class;Ljava/lang/String;Ljava/lang/String;Ljava/lang/String;)Ljava/lang/Object;"
  let (mhIdx, pool2) = intern (CpMethodHandle 6 bsmRef) pool1
  (unitIdx, pool3) <- internString unit pool2
  (modIdx, pool4) <- internString modName pool3
  (symIdx, pool5) <- internString symbol pool4
  (nameIdx, pool6) <- internUtf8 "BootstrapMethods" pool5
  let entry = putU2 mhIdx ++ putU2 3
        ++ putU2 unitIdx ++ putU2 modIdx ++ putU2 symIdx
      body = putU2 1 ++ entry
  Right (putU2 nameIdx ++ putU4 (length body) ++ body, pool6)
