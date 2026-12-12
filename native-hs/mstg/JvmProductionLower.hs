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
  , lowerDataArchive
  , productionModuleClass
  , packageProductionLink
  , closureCoverage
  ) where

import Data.Bits (shiftR, (.&.))
import Data.Char (ord)
import Data.Int (Int64)
import Data.List (sort, sortOn)
import Data.Word (Word8)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BSC
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import JarWriter (writeJar)
import qualified JvmClosureLower as Closure
  ( checkCpLimit, checkFrameDelta, checkLocalSlot, checkU2Limit
  , checkUtf8Limit, escapeBase, localSlotSize, mutf8ByteLength )
import qualified JvmPrimopLower as Primop (unsignedDivRemCall)
import qualified LinkMetadata as LM
import JvmProductionStatics (dataManifest)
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
  , miName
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
  , "word", "word8", "word16", "word32", "word64", "addr"]

-- Reference-lane representation spellings (see 'repLane').
refLaneReps :: Set.Set String
refLaneReps = Set.fromList ["lifted", "unboxed", "unlifted", "boxed"]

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

-- Word-lane argument representations (see 'resolveCallee').
wordArgReps :: Set.Set String
wordArgReps = Set.fromList
  ["int", "int8", "int16", "int32", "int64", "word"
  , "word8", "word16", "word32", "word64", "addr"]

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

-- | Lower an integer literal to a 64-bit value. JSTG number spellings
-- are decimal strings (a trailing @#@ from the GHC pretty-printer is
-- tolerated); the value wraps to 64 bits exactly like @Int#@.
longLit :: MstgLit -> Either String Integer
longLit (NumberLit _ raw) = case reads raw of
  [(value, "")] -> Right (wrap64 value)
  _ -> case reads (stripHash raw) of
    [(value, "")] -> Right (wrap64 value)
    _ -> Left ("production-rts: non-integer literal " ++ raw
      ++ " (" ++ kernelCoverage ++ ")")
  where
    wrap64 :: Integer -> Integer
    wrap64 value = toInteger (fromInteger value :: Int64)
    stripHash text = reverse (dropWhile (== '#') (reverse text))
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
-- Coverage (Slice 2): multi-module @MApp@\/@MCon@\/@MCase@ (multi-alt
-- constructor tags plus default arms, word-literal alts),
-- non-recursive @MLet@ thunks as real (memoized) @Thunk@ cells,
-- recursive @MLet True@ groups and top-level thunks as re-entrant
-- blocks (CAF sharing staged: recompute-per-demand is
-- termination-equivalent for the supported terminating corpus),
-- cross-module @MVar@\/@MApp@ calls (intra-program via @invokestatic@
-- @$sdirect@, boot-archive via @imports@\/@Info.invokeDirect*@), and
-- @ghc-internal@ boot imports. Everything else (float\/double\/vec
-- lanes, @MSelector@, managed nodes, strings, higher-arity partial
-- application, multi-result case arms) is refused fail-closed with the
-- offending node named.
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
  "production slice 2: multi-module closures "
    ++ "(MApp/MCon/MCase multi-alt+default/MLet/MLet-True/cross-module/boot-imports); "
    ++ "float/double/vec lanes, MSelector, managed nodes, strings, IO/State#, "
    ++ "higher-arity higher-order apply, and multi-result case arms are staged"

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
  plans <- mapM planModule mods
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
      && cbArgReps cb == ["int"] && cbResReps cb == ["int"] = Right ()
  | otherwise = Left ("production-rts: entry must be Int# -> Int# (" ++ closureCoverage
      ++ "): " ++ entry ++ " has " ++ show (cbWords cb) ++ " words, "
      ++ show (cbRefs cb) ++ " refs, " ++ show (cbArgReps cb)
      ++ " -> " ++ show (cbResReps cb) ++ ")")

-- | Emit a complete entryless library. See Note [Static boot bindings].
-- Validate every binding before emitting a code-free class. Never declare
-- one of the data modules as a program main.
lowerDataArchive :: [MstgModule] -> Either String ([(String, BS.ByteString)], BS.ByteString)
lowerDataArchive [] = Left "production-rts: no boot modules"
lowerDataArchive modules = do
  manifests <- mapM (dataManifest manifestIdent) modules
  case firstDuplicate (map LM.manifestClass manifests) of
    Just name -> Left ("production-rts: duplicate boot module " ++ name)
    Nothing -> Right ()
  let plans = zipWith (\mm m -> ModulePlan mm (LM.manifestClass m) [] [] []) modules manifests
  classes <- mapM (\plan -> lowerModuleClass [plan] plan) plans
  let docs = [(LM.manifestClass m ++ ".link.json", utf8Encode (LM.encodeManifest m)) | m <- manifests]
  jar <- productionJarWith (docs ++ [(n ++ ".class", bytes) | (n, bytes) <- classes]) Nothing
  pure (classes, jar)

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
    manifestRows = [(owner ++ ".link.json", BSC.pack text) | (owner, text) <- plManifests link]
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

-- | Block result shapes. 'ResWW' (two words) is only callable through
-- the @$unboxed@ static (there is no two-word register delivery).
data ResShape = ResW | ResR | ResWW deriving (Eq, Show)

-- | One compiled top-level (or local) code block.
data CodeBind = CodeBind
  { cbIdent :: MstgIdent
  , cbLabel :: Int
  , cbWords :: Int
  , cbRefs :: Int
  , cbArity :: Int
  , cbArgReps :: [String]
  , cbResReps :: [String]
  , cbRes :: ResShape
  , cbRhs :: MstgRhs
  } deriving (Eq, Show)

-- | One constructor row (local or pinned boot).
data CtorRow = CtorRow
  { crIdent :: MstgIdent
  , crTag :: Integer
  , crReps :: [String]
  } deriving (Eq, Show)

-- | One cross-module function import row.
data ImportRow = ImportRow
  { irIdent :: MstgIdent
  , irArity :: Int
  , irArgReps :: [String]
  , irResReps :: [String]
  } deriving (Eq, Show)

-- | One analyzed module.
data ModulePlan = ModulePlan
  { mpModule :: MstgModule
  , mpOwner :: String
  , mpBinds :: [CodeBind]
  , mpCtors :: [CtorRow]
  , mpImports :: [ImportRow]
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

-- | Split argument reps into @(words, refs)@ lane counts.
laneCounts :: [String] -> Either String (Int, Int)
laneCounts reps = do
  lanes <- mapM repLane reps
  Right (length (filter (== WL) lanes), length (filter (== RL) lanes))

-- | Result shape from result reps: one word, one reference, or two
-- words (multi-result, @$unboxed@-only).
resultShape :: [String] -> Either String ResShape
resultShape reps = do
  lanes <- mapM repLane reps
  case lanes of
    [WL] -> Right ResW
    [RL] -> Right ResR
    [WL, WL] -> Right ResWW
    _ -> Left ("production-rts: unsupported result lanes " ++ show reps
        ++ " (" ++ closureCoverage ++ ")")

-- | Top-level binds across all binding groups, in module order.
planTopBinds :: MstgModule -> [(MstgIdent, MstgRhs)]
planTopBinds mm =
  [ (binderIdent binder, rhs)
  | MBindGroup _ binds <- mstgItems mm
  , MstgBind binder rhs <- binds
  ]

-- | Analyze one module: assign labels, lanes, constructor and import
-- rows. Local (let-bound) closures get labels during body lowering;
-- only top-level binds appear here.
planModule :: MstgModule -> Either String ModulePlan
planModule mm = do
  let owner = productionModuleClass mm
      binds = planTopBinds mm
  codeBinds <- planBinds (mstgUnit mm) (mstgName mm) 0 binds
  ctorRows <- planLocalCtors mm
  let needBoot = needsBootCtor codeBinds
  bootRows <- mapM pinnedCtorRow (if needBoot then bootPinnedCtors else [])
  imports <- planImports mm codeBinds
  let ctors = nubOnKey crKey (ctorRows ++ bootRows)
  Right ModulePlan
    { mpModule = mm
    , mpOwner = owner
    , mpBinds = codeBinds
    , mpCtors = ctors
    , mpImports = imports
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
    litTouchesBoot _ = False
    conIsBoot con = miName con == "I#" || miName con == "C#"

-- | Build a 'CtorRow' from a pinned boot entry.
pinnedCtorRow :: (String, String, String, Integer, [String]) -> Either String CtorRow
pinnedCtorRow (unit, modName, name, tag, reps) = do
  _ <- mapM repValid reps
  Right CtorRow
    { crIdent = MstgIdent (Just unit) (Just modName) "d" name Nothing Nothing
    , crTag = tag
    , crReps = reps
    }

-- | Analyze top-level binds: functions, thunks and static
-- constructor values all become code blocks (a static value is a
-- nullary block that constructs it on demand; CAF sharing is staged).
-- Labels are dense from the given base.
planBinds :: String -> String -> Int -> [(MstgIdent, MstgRhs)]
          -> Either String [CodeBind]
planBinds _unit _mod _ [] = Right []
planBinds unit modName base ((ident, rhs) : rest) = do
  bind <- planBind unit modName base ident rhs
  binds <- planBinds unit modName (base + 1) rest
  Right (bind : binds)

-- | Analyze one top-level bind.
planBind :: String -> String -> Int -> MstgIdent -> MstgRhs
         -> Either String CodeBind
planBind _unit _mod label ident rhs = case rhs of
  MClosure _ _ _ args _ typeReps _ -> do
    argReps <- planBinderReps args
    resReps <- planResultReps typeReps rhs
    mkFun argReps resReps rhs
  MThunk _ -> do
    resReps <- planResultReps Nothing rhs
    mkFun [] resReps rhs
  MSingleEntry _ -> do
    resReps <- planResultReps Nothing rhs
    mkFun [] resReps rhs
  MConRhs _ con conArgs _ -> do
    _ <- mapM conArgOk conArgs
    mkFun [] ["lifted"] (MThunk (MCon con conArgs))
  MSelector _ _ _ ->
    Left ("production-rts: selector binding " ++ miName ident
      ++ " (" ++ closureCoverage ++ ")")
  where
    mkFun argReps resReps useRhs = do
      _ <- mapM repValid argReps
      _ <- mapM repValid resReps
      (nw, nr) <- laneCounts argReps
      res <- resultShape resReps
      Right CodeBind
        { cbIdent = ident
        , cbLabel = label
        , cbWords = nw
        , cbRefs = nr
        , cbArity = nw + nr
        , cbArgReps = argReps
        , cbResReps = resReps
        , cbRes = res
        , cbRhs = useRhs
        }
    conArgOk (MVarArg _) = Right ()
    conArgOk (MLitArg (NumberLit _ raw)) = case reads raw :: [(Integer, String)] of
      [(_, "")] -> Right ()
      _ -> Left ("production-rts: bad numeric literal " ++ raw
        ++ " (" ++ closureCoverage ++ ")")
    conArgOk (MLitArg lit) = Left ("production-rts: non-numeric static arg "
      ++ take 80 (show lit) ++ " (" ++ closureCoverage ++ ")")

-- | Argument reps from binder lanes ('unboxed' spellings stay as-is).
planBinderReps :: [MstgBinder] -> Either String [String]
planBinderReps = mapM one
  where
    one binder = case binderReps binder of
      [rep] -> repValid (repSpelling rep)
      reps -> Left ("production-rts: multi-rep binder " ++ miName (binderIdent binder)
        ++ " " ++ show (map repSpelling reps) ++ " (" ++ closureCoverage ++ ")")

-- | Result reps: the declared type reps when present, else inferred
-- from a trivial right-hand side (numeric literals are words,
-- variables and constructors are references).
planResultReps :: Maybe [MstgRep] -> MstgRhs -> Either String [String]
planResultReps (Just reps) _ = mapM (repValid . repSpelling) reps
planResultReps Nothing rhs = case rhs of
  MThunk body -> inferBody body
  MSingleEntry body -> inferBody body
  MClosure _ _ _ _ body _ _ -> inferBody body
  MConRhs {} -> Right ["lifted"]
  MSelector {} -> Right ["lifted"]
  where
    inferBody body = case body of
      MLit (NumberLit _ _) -> Right ["int"]
      MLit _ -> Left ("production-rts: uninferrable literal result ("
        ++ closureCoverage ++ ")")
      MVar _ -> Right ["lifted"]
      MCon _ _ -> Right ["lifted"]
      MApp _ _ -> Right ["lifted"]
      MCase {} -> Right ["lifted"]
      MOp _ _ _ _ -> Right ["int"]
      MLet _ _ inner -> inferBody inner
      MLetNoEscape _ _ inner -> inferBody inner
      MTick _ e -> inferBody e
      MChargeBytes _ e -> inferBody e
      _ -> Left ("production-rts: uninferrable result shape ("
        ++ closureCoverage ++ ")")

-- | Local constructor rows from the module's data-con table.
planLocalCtors :: MstgModule -> Either String [CtorRow]
planLocalCtors mm = mapM one (mstgDataCons mm)
  where
    one (MstgDataCon ident _ tag _ layout) = case layout of
      FieldReps reps -> do
        valid <- mapM (repValid . repSpelling) reps
        Right CtorRow { crIdent = ident, crTag = tag, crReps = valid }
      UnboxedLayout what -> Left ("production-rts: unboxed constructor layout "
        ++ miName ident ++ " " ++ what ++ " (" ++ closureCoverage ++ ")")

-- | Cross-module function imports referenced by bodies: idents with an
-- explicit unit\/module that name a different module than our own.
-- Lanes come from the import's declared reps when the callee module is
-- linked alongside (same lowering run), else from the pinned boot
-- import table ('bootPinnedImports').
planImports :: MstgModule -> [CodeBind] -> Either String [ImportRow]
planImports mm binds = do
  let ownMod = mstgName mm
      seen = freeIdents binds
      xmod = filter (isForeign ownMod) seen
  mapM (importRow mm) xmod
  where
    isForeign ownMod ident = case (miUnit ident, miModule ident) of
      (Just _, Just m) -> m /= ownMod
      _ -> False

-- | All free references that may need import rows: callees of 'MApp',
-- scrutinized constructors are local or pinned (handled separately).
freeIdents :: [CodeBind] -> [MstgIdent]
freeIdents binds = nubOnKey key (concatMap (freeRhs . cbRhs) binds)
  where
    key ident = (miUnit ident, miModule ident, miName ident)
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
  ]

-- | Build one import row: same-run modules contribute their analyzed
-- lanes; anything else must be pinned.
importRow :: MstgModule -> MstgIdent -> Either String ImportRow
importRow _ ident = case pinned of
    Just (_, _, _, arity, argReps, resReps) ->
      Right ImportRow
        { irIdent = ident, irArity = arity
        , irArgReps = argReps, irResReps = resReps }
    Nothing -> Left ("production-rts: unknown import "
      ++ show (miUnit ident, miModule ident, miName ident)
      ++ " (" ++ closureCoverage ++ ")")
  where
    pinned = matchBoot (miUnit ident) (miModule ident) (miName ident)
    matchBoot (Just unit) (Just modName) name =
      case filter (\(u, m, n, _, _, _) -> u == unit && m == modName && n == name)
                 bootPinnedImports of
        (row : _) -> Just row
        [] -> Nothing
    matchBoot _ _ _ = Nothing

-- ---------------------------------------------------------------------------
-- Closure-tier manifests
-- ---------------------------------------------------------------------------

-- | Build the real 'LM.Manifest' for one planned module: function
-- bindings with labels and lanes, cross-module imports, constructor
-- descriptors (local plus referenced pinned boot rows) and no statics
-- (static values lower to constructing blocks).
planManifest :: ModulePlan -> Either String LM.Manifest
planManifest plan = Right LM.Manifest
  { LM.manifestUnit = mstgUnit (mpModule plan)
  , LM.manifestModule = mstgName (mpModule plan)
  , LM.manifestClass = mpOwner plan
  , LM.manifestBindings = map (manifestBinding plan) (mpBinds plan)
  , LM.manifestImports = map manifestImport (mpImports plan)
  , LM.manifestStatics = []
  , LM.manifestConstructors = map manifestCtor (mpCtors plan)
  , LM.manifestStaticDefs = []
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

-- | One function binding row with direct references (called imports
-- plus referenced constructors).
manifestBinding :: ModulePlan -> CodeBind -> LM.Binding
manifestBinding plan cb = LM.Binding
  { LM.bindingId = manifestIdent (cbIdent cb)
  , LM.bindingRefs = map manifestIdent (bindRefs plan cb)
  , LM.bindingKind = LM.KindFunction
  , LM.bindingLabel = Just (cbLabel cb)
  , LM.bindingArity = Just (cbArity cb)
  , LM.bindingArgReps = Just (cbArgReps cb)
  , LM.bindingResultReps = Just (cbResReps cb)
  , LM.bindingBytes = Nothing
  , LM.bindingRefusal = Nothing
  }

-- | Direct references of one bind: imported callees plus referenced
-- constructors (local and pinned boot).
bindRefs :: ModulePlan -> CodeBind -> [MstgIdent]
bindRefs plan cb = nubOnKey key (importRefs ++ ctorRefs)
  where
    key ident = (miUnit ident, miModule ident, miNamespace ident, miName ident)
    importKeys = Set.fromList (map (key . irIdent) (mpImports plan))
    ctorKeys = Set.fromList (map (key . crIdent) (mpCtors plan))
    importRefs = filter (isKnown importKeys) (freeCallees (cbRhs cb))
    ctorRefs = filter (isKnown ctorKeys) (usedCtors (cbRhs cb))
    isKnown keys ident = Set.member (key ident) keys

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
  , LM.importArgReps = irArgReps row
  , LM.importResultReps = Just (irResReps row)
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

-- | Callee resolution for 'MApp'.
data Callee
  = CalLabel Int Int Int ResShape
  | CalProg String Int Int Int ResShape
  | CalImport Int Int Int ResShape
  deriving (Eq, Show)

-- | Lexical value locations. Words live in long params, on the operand
-- stack, or as recomputable pure expressions (never in Java long
-- locals, keeping every frame long-free); references live in ref
-- params, Java Object locals, or as function descriptors.
data Loc
  = LWParam Int
  | LRParam Int
  | LWExpr MstgExpr
  | LWField Int Int
  | LRJava Int
  | LFun Callee
  deriving (Eq, Show)

-- | Lowering environment: lexical locations. Pushes and pops stay
-- paired at each block boundary by construction (saves are pushed by
-- the forcer and popped at the continuation entry).
data LEnv = LEnv
  { leLocs :: [(LocKey, Loc)]
  } deriving (Eq, Show)

-- | Empty environment.
emptyEnv :: LEnv
emptyEnv = LEnv []

-- | Extend an environment (shadowing allowed: newest first).
extendEnv :: [(MstgIdent, Loc)] -> LEnv -> LEnv
extendEnv binds env = extendEnvKeys
  [(locKey ident, loc) | (ident, loc) <- binds] env

-- | Extend an environment with pre-keyed locations (sibling block
-- labels and save restores).
extendEnvKeys :: [(LocKey, Loc)] -> LEnv -> LEnv
extendEnvKeys pairs env = env { leLocs = pairs ++ leLocs env }

-- | Ident key: unit, module, name and ordinal. Ordinals distinguish
-- shadowed locals; top-level idents carry no ordinal.
locKey :: MstgIdent -> (Maybe String, Maybe String, String, Maybe Integer)
locKey ident = (miUnit ident, miModule ident, miName ident, miOrdinal ident)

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
allocLabel kind nws refs arity name = GenM (\st ->
  let label = gsNext st
      spec = InfoSpec label kind nws refs arity name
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
  , mcCtors :: [CtorRow]
  , mcImports :: [ImportRow]
  , mcTops :: Map.Map (Maybe String, Maybe String, String, Maybe Integer) CodeBind
  , mcOthers :: Map.Map (Maybe String, Maybe String, String, Maybe Integer) (String, CodeBind)
  , mcExts :: [MstgExternal]
  } deriving (Eq, Show)

-- | Build the context: own top binds plus every other linked module's
-- top binds (for statically-bound cross-module calls).
mkCtx :: [ModulePlan] -> ModulePlan -> MCtx
mkCtx allPlans plan = MCtx
  { mcOwner = mpOwner plan
  , mcUnit = mstgUnit (mpModule plan)
  , mcMod = mstgName (mpModule plan)
  , mcCtors = mpCtors plan
  , mcImports = mpImports plan
  , mcTops = Map.fromList
      [(locKey (cbIdent cb), cb) | cb <- mpBinds plan]
  , mcOthers = Map.fromList
      [ (locKey (cbIdent cb), (mpOwner other, cb))
      | other <- allPlans
      , mpOwner other /= mpOwner plan
      , cb <- mpBinds other
      ]
  , mcExts = mstgExternals (mpModule plan)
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
  (_, st1) <- runGenM (mapM_ (genTopBody ctx) tops) st0
  let allBlocks = reverse (gsBlocks st1)
      allSpecs = reverse (gsSpecs st1)
  methods <- mapM (emitBlockMethods ctx) allBlocks
  let allMethods = concat methods
      bsm = BsmKey (mcUnit ctx) (mcMod ctx) (mcOwner ctx ++ "#$code")
      fields =
        [ ("infos", "[Lghcjvm/rts/Info;")
        , ("imports", "[Lghcjvm/rts/Info;")
        , ("statics", "[Ljava/lang/Object;")
        , ("cons", "[Lghcjvm/rts/Info;")
        ]
  initMethod <- emitInit ctx allSpecs
  runMethod <- emitRun ctx allBlocks
  infoMethod <- emitInfo ctx
  directMethods <- mapM (emitRunDirect ctx) (usedDirectShapes allBlocks)
  bytes <- assembleClosureClass (mcOwner ctx) fields
    (initMethod : runMethod : infoMethod : directMethods ++ allMethods) bsm
  Right (mcOwner ctx, bytes)

-- ---------------------------------------------------------------------------
-- Closure-tier method emitters
-- ---------------------------------------------------------------------------

-- | Static cross-module entry name for one label. Cross-module calls
-- are @invokestatic@ to this forwarder (the only static shape
-- 'Loader.isDirectWorkerRef' admits); the instance worker keeps the
-- @$direct@ name and the @run@ dispatcher uses the lane-reading
-- @b\<N\>@ forwarder.
staticWorkerName :: Int -> String
staticWorkerName label = "b" ++ show label ++ "$sdirect"

-- | Java slot of word param @i@ (static layout: fiber@0).
swParamSlot :: Int -> Int
swParamSlot i = 1 + 2 * i

-- | Java slot of ref param @j@ (static layout: fiber@0, then words).
srParamSlot :: Int -> Int -> Int
srParamSlot nw j = 1 + 2 * nw + j

-- | Emit one block as three methods: the instance @$direct@ worker
-- holding the block body (Java-locals layout), the lane-reading
-- @b\<N\>@ forwarder used by @run@ (and forcing, which enters through
-- @Code.run@), and the static @$sdirect@ forwarder used by
-- cross-module @invokestatic@ (condy singleton, same shape as
-- @boot-archive@ classes).
emitBlockMethods :: MCtx -> GenBlock -> Either String [CMethod]
emitBlockMethods ctx gb = Right [direct, fwd, sd]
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
      , cmOps = gbOps gb
      }
    fwd = CMethod
      { cmName = "b" ++ show label
      , cmDesc = "(Lghcjvm/rts/Fiber;)I"
      , cmAccess = 0x0002
      , cmParamSlots = 2
      , cmLocals = []
      , cmOps =
          [CLoadRef 0, CLoadRef 1]
          ++ concat
            [ [ CLoadRef 1
              , CGetField "ghcjvm/rts/Fiber" "w" "[J"
              , CPushInt i, CALoadW ]
            | i <- [0 .. nw - 1] ]
          ++ concat
            [ [ CLoadRef 1
              , CGetField "ghcjvm/rts/Fiber" "r" "[Ljava/lang/Object;"
              , CPushInt j, CALoadR ]
            | j <- [0 .. nr - 1] ]
          ++ [CInvokeVirtual owner (workerName label) desc, CIReturn]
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

-- | @\<init\>(imports, statics, cons)@: the @Linker@ instantiation
-- shape (also accepted by @Loader.check@). Stores the three tables
-- and builds @infos@ through @Info.initPackedInfos@, exactly like
-- @boot-archive@ classes.
emitInit :: MCtx -> [(Int, InfoSpec)] -> Either String CMethod
emitInit ctx specs = Right CMethod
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
      , CLoadRef 0, CLoadRef 4
      , CPushString packed, CPushString names, CPushInt 0
      , CInvokeStatic "ghcjvm/rts/Info" "initPackedInfos"
          "(Lghcjvm/rts/Code;[Lghcjvm/rts/Info;Ljava/lang/String;Ljava/lang/String;I)V"
      , CLoadRef 0, CLoadRef 4
      , CPutField owner "infos" "[Lghcjvm/rts/Info;"
      , CReturn
      ]
  }
  where
    owner = mcOwner ctx
    ordered = map snd (sortOn fst specs)
    packed = concatMap packedSpec ordered
    names = concatMap (\s -> isName s ++ "\0") ordered
    packedSpec s =
      show (isLabel s) ++ "," ++ show (isKind s) ++ "," ++ show (isWords s)
        ++ "," ++ show (isRefs s) ++ "," ++ show (isArity s) ++ ",0,0,0;"

-- | @run(int, Fiber)@: tableswitch over block labels to the
-- lane-reading forwarders. Thunk forcing enters here through
-- @Code.run@, so no @runDirect*@ overrides are needed (the inherited
-- ones install lanes and delegate to @run@).
emitRun :: MCtx -> [GenBlock] -> Either String CMethod
emitRun ctx blocks
  | null sorted = Right CMethod
      { cmName = "run"
      , cmDesc = "(ILghcjvm/rts/Fiber;)I"
      , cmAccess = 0x0001
      , cmParamSlots = 3
      , cmLocals = []
      , cmOps = [CFault 2 ("no blocks in " ++ mcMod ctx)]
      }
  | otherwise = Right CMethod
      { cmName = "run"
      , cmDesc = "(ILghcjvm/rts/Fiber;)I"
      , cmAccess = 0x0001
      , cmParamSlots = 3
      , cmLocals = []
      , cmOps =
          [CLoadInt 1, CTableSwitch noMatch (map armLabel sorted)]
          ++ concatMap armOps sorted
          ++ [CLabel noMatch, CFault 2 ("bad run label in " ++ mcMod ctx)]
      }
  where
    sorted = sortOn gbLabel blocks
    armLabel gb = "run" ++ show (gbLabel gb)
    armOps gb =
      [ CLabel (armLabel gb)
      , CLoadRef 0, CLoadRef 2
      , CInvokeVirtual (mcOwner ctx) ("b" ++ show (gbLabel gb))
          "(Lghcjvm/rts/Fiber;)I"
      , CIReturn
      ]
    noMatch = "runNoMatch"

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

-- | Multi-result (@ResWW@) block body. Staged: such blocks fault
-- loudly if entered; only the single-result @$direct@ path runs.
genUnboxedBody :: MCtx -> CodeBind -> LEnv -> GenM [COp]
genUnboxedBody _ _ _ =
  refuseGen ("multi-result block staged (" ++ closureCoverage ++ ")")

-- | Branch-free @$jvmDirect@ leaf worker for one block. Staged: every
-- block runs through its @$direct@ worker.
genLeafFor :: MCtx -> CodeBind -> LEnv -> MstgExpr -> GenM (Maybe [COp])
genLeafFor _ _ _ _ = GenM (\st -> Right (Nothing, st))

-- | Info spec for a top-level bind (functions and thunks-as-functions
-- share kind 1; continuations use kind 2).
topSpec :: MCtx -> CodeBind -> InfoSpec
topSpec ctx cb = InfoSpec
  { isLabel = cbLabel cb
  , isKind = 1
  , isWords = cbWords cb
  , isRefs = cbRefs cb
  , isArity = cbArity cb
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
paramEnv :: MCtx -> CodeBind -> LEnv
paramEnv _ctx cb =
  case cbRhs cb of
    MClosure _ _ _ args _ _ _ ->
      emptyEnv { leLocs = concat
        [ wordBind i binder | (i, binder) <- zip [0..] (take (cbWords cb) args) ]
        ++ concat
        [ refBind j binder | (j, binder) <- zip [0..] (drop (cbWords cb) args) ] }
    _ -> emptyEnv
  where
    wordBind i binder = [(locKey (binderIdent binder), LWParam (wParamSlot i))]
    refBind j binder = [(locKey (binderIdent binder), LRParam (rParamSlot (cbWords cb) j))]

-- | Lift an 'Either' into the lowering monad.
liftEither :: Either String a -> GenM a
liftEither (Left why) = refuseGen why
liftEither (Right a) = GenM (\st -> Right (a, st))

-- | Generate one top-level block body.
genTopBody :: MCtx -> CodeBind -> GenM ()
genTopBody ctx cb = do
  let label = cbLabel cb
      nw = cbWords cb
      nr = cbRefs cb
      env = paramEnv ctx cb
  body <- liftEither (case cbRhs cb of
    MClosure _ _ _ _ found _ _ -> Right found
    MThunk found -> Right found
    MSingleEntry found -> Right found
    MConRhs {} -> Left "MConRhs survived analysis"
    MSelector {} -> Left "MSelector survived analysis")
  case cbRes cb of
    ResWW -> do
      unboxed <- genUnboxedBody ctx cb env
      recordBlock GenBlock
        { gbLabel = label, gbWords = nw, gbRefs = nr
        , gbName = gbNameOf ctx cb, gbRes = ResWW, gbKind = 1
        , gbOps = [CFault 1 ("multi-result block entered directly: "
            ++ miName (cbIdent cb))]
        , gbLocals = [], gbUnboxed = Just unboxed, gbLeaf = Nothing
        }
    _ -> do
      (ops, kinds) <- withBodyGen (instanceBase nw nr)
        (lowerTail ctx env body (cbRes cb))
      leaf <- genLeafFor ctx cb env body
      recordBlock GenBlock
        { gbLabel = label, gbWords = nw, gbRefs = nr
        , gbName = gbNameOf ctx cb, gbRes = cbRes cb, gbKind = 1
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
lowerRefCase :: MCtx -> LEnv -> MstgExpr -> MstgIdent
            -> [(MstgIdent, [MstgBinder], MstgExpr)] -> Maybe MstgExpr
            -> ResShape -> GenM [COp]
lowerRefCase ctx env scrut binder dataAlts defBody res = do
  _ <- liftEither (if res == ResR then Right ()
    else Left "production-rts: reference case in word position")
  case scrut of
    MCon con args -> do
      conOps <- lowerConValue ctx env con args
      vSlot <- freshSlot SRef
      armOps <- analyzeRefInline ctx env binder dataAlts defBody res vSlot
      GenM (\st -> Right (conOps ++ [CStoreRef vSlot] ++ armOps, st))
    MLit lit@(NumberLit _ _) -> do
      conOps <- lowerConValue ctx env intBoxIdent [MLitArg lit]
      vSlot <- freshSlot SRef
      armOps <- analyzeRefInline ctx env binder dataAlts defBody res vSlot
      GenM (\st -> Right (conOps ++ [CStoreRef vSlot] ++ armOps, st))
    MVar v -> do
      vOps <- lowerRArg ctx env (MVarArg v)
      sSlot <- freshSlot SRef
      (prelude, _aLabel) <- nonTailPrelude ctx "caseA" env $ \envA ->
        analyzeRefForced ctx envA binder dataAlts defBody res
      forceOps <- forceEnter sSlot
      GenM (\st -> Right (vOps ++ [CStoreRef sSlot] ++ prelude ++ forceOps, st))
    MApp callee args -> do
      rLabel <- allocRet ctx "caseR"
      aLabel <- allocRet ctx "caseA"
      let saves = planSaves env
      resOps <- emitReserve 0 (2 + length (saveRefs saves))
      pushOps <- emitPushSaves ctx env saves
      contR <- emitPushCont ctx rLabel
      transfer <- lowerAppTail ctx env callee args ResR
      fillRet ctx rLabel "caseR" env $ \envR -> do
        (popR, _envR1) <- emitPopRestores saves envR
        sSlot <- freshSlot SRef
        contA <- emitPushCont ctx aLabel
        forceOps <- forceEnter sSlot
        GenM (\st -> Right (popR ++ takeR0Store sSlot
          ++ resOps ++ pushOps ++ contA ++ forceOps, st))
      fillRet ctx aLabel "caseA" env $ \envA -> do
        (popA, envA1) <- emitPopRestores saves envA
        armOps <- analyzeRefForced ctx envA1 binder dataAlts defBody res
        GenM (\st -> Right (popA ++ armOps, st))
      GenM (\st -> Right (resOps ++ pushOps ++ contR ++ transfer, st))
    MCase {} -> refuseGen "nested reference case"
    _ -> refuseGen "reference scrutinee shape"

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
analyzeRefForced :: MCtx -> LEnv -> MstgIdent
                -> [(MstgIdent, [MstgBinder], MstgExpr)] -> Maybe MstgExpr
                -> ResShape -> GenM [COp]
analyzeRefForced ctx env binder dataAlts defBody res = do
  vSlot <- freshSlot SRef
  armOps <- analyzeRefInline ctx env binder dataAlts defBody res vSlot
  GenM (\st -> Right (takeR0Store vSlot ++ armOps, st))

-- | Dispatch on a @Con@ in a local: check, tag, per-alt arms.
analyzeRefInline :: MCtx -> LEnv -> MstgIdent
                -> [(MstgIdent, [MstgBinder], MstgExpr)] -> Maybe MstgExpr
                -> ResShape -> Int -> GenM [COp]
analyzeRefInline ctx env binder dataAlts defBody res vSlot = do
  rows <- mapM (liftEither . findCtor ctx) [con | (con, _, _) <- dataAlts]
  tagSlot <- freshSlot SInt
  lOk <- freshLabel "con"
  let envB = extendEnv [(binder, LRJava vSlot)] env
      check =
        [ CLoadRef vSlot, CInstanceOf "ghcjvm/rts/Con", CIfNe lOk
        , CFault 1 "case on non-constructor", CLabel lOk
        , CLoadRef vSlot, CCheckCast "ghcjvm/rts/Con"
        , CGetField "ghcjvm/rts/Con" "info" "Lghcjvm/rts/Info;"
        , CGetField "ghcjvm/rts/Info" "tag" "I", CStoreInt tagSlot ]
  lEnd <- freshLabel "cse"
  arms <- mapM (dataArm envB tagSlot lEnd res) (zip rows dataAlts)
  defOps <- case defBody of
    Just body -> lowerTail ctx envB body res
    Nothing -> GenM (\st -> Right ([CFault 1 "no case alternative matched"], st))
  GenM (\st -> Right (check ++ concat arms ++ defOps ++ [CLabel lEnd], st))
  where
    -- One constructor arm: tag compare, field binds, body.
    dataArm envB tagSlot lEnd resA (row, (con, binders, body)) = do
      let tag = fromInteger (crTag row) :: Int
          reps = crReps row
      _ <- liftEither (if length binders == length reps then Right ()
        else Left ("production-rts: field arity mismatch for "
          ++ miName con))
      lNext <- freshLabel "csn"
      (binds, storeOps) <- fieldBinds envB vSlot row binders
      armOps <- lowerTail ctx binds body resA
      GenM (\st -> Right ([CLoadInt tagSlot, CPushInt tag, CIfNe lNext]
        ++ storeOps ++ armOps ++ [CGoTo lEnd, CLabel lNext], st))
    -- Bind fields positionally: references stored once into fresh
    -- locals, words re-read from the (immutable) constructor per use.
    fieldBinds envB vSlotA row binders = do
      lanes <- liftEither (mapM repLane (crReps row))
      let idxs = fieldIndices lanes
      pairs <- mapM (bindOne vSlotA) (zip binders idxs)
      GenM (\st -> Right
        ((extendEnv (concatMap fst pairs) envB, concatMap snd pairs), st))
      where
        fieldIndices = go 0 0
          where
            go _ _ [] = []
            go nw nr (WL : rest) = (WL, nw) : go (nw + 1) nr rest
            go nw nr (RL : rest) = (RL, nr) : go nw (nr + 1) rest
        bindOne slot (bnd, (WL, i)) = GenM (\st -> Right
          (([(binderIdent bnd, LWField slot i)], []), st))
        bindOne _ (bnd, (RL, i)) = do
          s <- freshSlot SRef
          GenM (\st -> Right (([(binderIdent bnd, LRJava s)],
            [CLoadRef vSlotA, CCheckCast "ghcjvm/rts/Con", CPushInt i
            , CInvokeVirtual "ghcjvm/rts/Con" "ref"
                "(I)Ljava/lang/Object;"
            , CStoreRef s]), st))

-- | Tail-position case. Word cases dispatch on literals; reference
-- cases force the scrutinee then dispatch on constructor tags with a
-- default arm. Every arm is itself tail-lowered.
lowerCaseTail :: MCtx -> LEnv -> MstgExpr -> MstgIdent -> MstgAltType -> [MstgAlt]
             -> ResShape -> GenM [COp]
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
  case ty of
    MPrimAlt _ -> lowerWordCase ctx env scrut binder litAlts defBody res
    MPolyAlt -> lowerRefCase ctx env scrut binder dataAlts defBody res
    MAlgAlt _ -> lowerRefCase ctx env scrut binder dataAlts defBody res
    MMultiAlt _ -> refuseGen "unboxed-sum case"

-- | Word case: the scrutinee is a word (variable, literal, primop or
-- call result); dispatch compares against literal arms.
lowerWordCase :: MCtx -> LEnv -> MstgExpr -> MstgIdent
             -> [(MstgLit, [MstgBinder], MstgExpr)] -> Maybe MstgExpr
             -> ResShape -> GenM [COp]
lowerWordCase ctx env scrut binder litAlts defBody res = do
  _ <- liftEither (if res == ResW then Right ()
    else Left "production-rts: word case in reference position")
  case scrut of
    MVar v -> do
      wops <- lowerWArg ctx env (MVarArg v)
      dispatchWordId wops
    MLit lit@(NumberLit _ _) -> do
      wops <- lowerWArg ctx env (MLitArg lit)
      dispatchWordId wops
    MOp op args _ _ -> do
      wops <- lowerClosurePrimop ctx env op args
      dispatchWordId wops
    MApp callee args -> do
      (prelude, _rLabel) <- nonTailPrelude ctx "wcase" env dispatchWordReg
      transfer <- lowerAppTail ctx env callee args ResW
      GenM (\st -> Right (prelude ++ transfer, st))
    MCase {} -> refuseGen "nested word case"
    _ -> refuseGen "word scrutinee shape"
  where
    litWord (NumberLit _ raw) = case reads raw :: [(Integer, String)] of
      [(n, "")] | n >= -2147483648 && n <= 2147483647 -> Right (fromInteger n :: Int)
      _ -> Left ("production-rts: bad case literal " ++ raw)
    litWord lit = Left ("production-rts: non-numeric case literal "
      ++ take 60 (show lit))
    litVals = mapM (liftEither . litWord) [lit | (lit, _, _) <- litAlts]
    -- Dispatch with the word computed inline (re-evaluated per
    -- alternative; pure by construction). A failed alternative leaves
    -- its copy behind, dropped at the next label.
    dispatchWordId wops = do
      lEnd <- freshLabel "wce"
      vals <- litVals
      let envB = extendEnv [(binder, LWExpr scrut)] env
      arms <- mapM (wordArm wops lEnd envB) (zip vals litAlts)
      defOps <- case defBody of
        Just body -> lowerTail ctx envB body res
        Nothing -> GenM (\st -> Right
          ([CFault 1 "no case alternative matched"], st))
      GenM (\st -> Right (concat arms ++ defOps ++ [CLabel lEnd], st))
    -- Dispatch with the word in @f.w[0]@ (call result). The case
    -- binder stays unbound (a use refuses loudly).
    dispatchWordReg envA = do
      lEnd <- freshLabel "wce"
      vals <- litVals
      let getW = [CLoadRef 1, CGetField "ghcjvm/rts/Fiber" "w" "[J"
                 , CPushInt 0, CALoadW]
      arms <- mapM (wordArmReg getW lEnd envA) (zip vals litAlts)
      defOps <- case defBody of
        Just body -> lowerTail ctx envA body res
        Nothing -> GenM (\st -> Right
          ([CFault 1 "no case alternative matched"], st))
      GenM (\st -> Right (concat arms ++ defOps ++ [CLabel lEnd], st))
    wordArm wops lEnd envB (n, (lit, binders, body)) = do
      lNext <- freshLabel "wcn"
      let envArm = extendEnv [(binderIdent b, LWExpr (MLit lit)) | b <- binders] envB
      armOps <- lowerTail ctx envArm body res
      GenM (\st -> Right (wops ++ [CDup2] ++ [CPushLong (fromIntegral n)]
        ++ [CLCmp, CIfNe lNext] ++ [CPop2] ++ armOps
        ++ [CGoTo lEnd, CLabel lNext, CPop2], st))
    wordArmReg getW lEnd envA (n, (_, _, body)) = do
      lNext <- freshLabel "wcn"
      armOps <- lowerTail ctx envA body res
      GenM (\st -> Right (getW ++ [CPushLong (fromIntegral n)]
        ++ [CLCmp, CIfNe lNext] ++ armOps
        ++ [CGoTo lEnd, CLabel lNext], st))

-- | Lexical key: unit, module, name and ordinal.
type LocKey = (Maybe String, Maybe String, String, Maybe Integer)

-- | Live values saved across a transfer: references and word params
-- ride the explicit stacks (registers are clobbered by lane install);
-- recomputable words and function descriptors are rebuilt, not saved.
data Saves = Saves
  { saveRefs :: [(LocKey, Int)]
  , saveWords :: [(LocKey, Int)]
  } deriving (Eq, Show)

-- | Plan saves: every live reference and word param. (Over-approximation
-- is sound: pushes and pops stay paired at each block boundary.)
planSaves :: LEnv -> Saves
planSaves env = Saves
  { saveRefs =
      [(k, s) | (k, LRParam s) <- leLocs env]
      ++ [(k, s) | (k, LRJava s) <- leLocs env]
  , saveWords = [(k, s) | (k, LWParam s) <- leLocs env]
  }

-- | Push saves: references then words. Fails closed if a planned save
-- is missing (impossible by construction).
emitPushSaves :: MCtx -> LEnv -> Saves -> GenM [COp]
emitPushSaves _ctx env saves = do
  refOps <- mapM pushRef (saveRefs saves)
  wordOps <- mapM pushWord (saveWords saves)
  GenM (\st -> Right (concat refOps ++ concat wordOps, st))
  where
    pushRef (k, _) = case lookup k (leLocs env) of
      Just (LRParam s) -> GenM (\st -> Right ([CLoadRef s, CPushR], st))
      Just (LRJava s) -> GenM (\st -> Right ([CLoadRef s, CPushR], st))
      _ -> refuseGen "save of missing reference"
    pushWord (k, _) = case lookup k (leLocs env) of
      Just (LWParam s) -> GenM (\st -> Right ([CLoadLong s, CPushW], st))
      _ -> refuseGen "save of missing word"

-- | Pop saves in a return block into fresh locals, extending the
-- environment. Pops reverse pushes per stack (words first: they were
-- pushed last). The return block restores reference and word depth to
-- the forcer's pre-push level by construction.
emitPopRestores :: Saves -> LEnv -> GenM ([COp], LEnv)
emitPopRestores saves env = do
  wordPairs <- mapM freshWord (reverse (saveWords saves))
  refPairs <- mapM freshRef (reverse (saveRefs saves))
  let pops = concatMap (\(_, _, ops) -> ops) wordPairs
        ++ concatMap (\(_, _, ops) -> ops) refPairs
      env1 = extendEnvKeys [(k, loc) | (k, loc, _) <- wordPairs ++ refPairs] env
  GenM (\st -> Right ((pops, env1), st))
  where
    freshWord (k, _) = do
      s <- freshSlot SLong
      GenM (\st -> Right ((k, LWParam s, [CPopW, CStoreLong s]), st))
    freshRef (k, _) = do
      s <- freshSlot SRef
      GenM (\st -> Right ((k, LRJava s, [CPopR, CStoreRef s]), st))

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
  ( [ CLoadRef 0
    , CGetField (mcOwner ctx) "infos" "[Lghcjvm/rts/Info;"
    , CPushInt label, CALoadR
    , CLoadRef 1
    , CInvokeVirtual "ghcjvm/rts/Fiber" "pushContinuation"
        "(Lghcjvm/rts/Info;)V" ]
  , st))

-- | Allocate a return-continuation label (kind 2, no lanes).
allocRet :: MCtx -> String -> GenM Int
allocRet ctx name = allocLabel 2 0 0 0 (mcMod ctx ++ "." ++ name)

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
nonTailPrelude :: MCtx -> String -> LEnv -> (LEnv -> GenM [COp]) -> GenM ([COp], Int)
nonTailPrelude ctx name env gen = do
  let saves = planSaves env
  label <- allocRet ctx name
  resOps <- emitReserve 0 (1 + length (saveRefs saves))
  pushOps <- emitPushSaves ctx env saves
  contOps <- emitPushCont ctx label
  fillRet ctx label name env $ \envA -> do
    (popOps, envA1) <- emitPopRestores saves envA
    restOps <- gen envA1
    GenM (\st -> Right (popOps ++ restOps, st))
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

-- | Tail-position lowering: every path ends in a transfer, a value
-- delivery (@RETURN@), or a fault. Non-tail strict evaluation exists
-- only for case scrutinees (force machines below); everything else is
-- straight-line or tail.
lowerTail :: MCtx -> LEnv -> MstgExpr -> ResShape -> GenM [COp]
lowerTail ctx env expr res = case expr of
  MLit lit -> lowerLitTail ctx env lit res
  MVar ident -> lowerVarTail ctx env ident res
  MCon con args
    | res == ResR -> deliverR <$> lowerConValue ctx env con args
    | otherwise -> refuseGen "constructor in word position"
  MOp op args _ _
    | res == ResW -> deliverW <$> lowerClosurePrimop ctx env op args
    | otherwise -> refuseGen "primop in reference position"
  MApp callee args -> lowerAppTail ctx env callee args res
  MCase scrut binder ty alts -> lowerCaseTail ctx env scrut (binderIdent binder) ty alts res
  MLet isRec binds body -> lowerLetTail ctx env isRec binds body res
  MLetNoEscape _ binds body -> lowerLetTail ctx env False binds body res
  MTick _ inner -> lowerTail ctx env inner res
  MChargeBytes _ inner -> lowerTail ctx env inner res
  _ -> refuseGen "expression shape"

-- | Module-external keys: top binds, intra-program binds and pinned
-- import rows. Local bodies may reference these from any block.
globalKeys :: MCtx -> [LocKey]
globalKeys ctx =
  Map.keys (mcTops ctx)
  ++ Map.keys (mcOthers ctx)
  ++ map (locKey . irIdent) (mcImports ctx)

-- | Module-external keys as a set: identical membership to
-- 'globalKeys', logarithmic lookup. The old check scanned the
-- concatenated list with @`notElem`@ per free variable (quadratic in
-- the body size); the reported @bad@ sequence is unchanged.
globalKeySet :: MCtx -> Set.Set LocKey
globalKeySet ctx = Set.fromList (globalKeys ctx)

-- | Closed check for a local body: free variables must be closure
-- parameters, sibling local labels, or module-external. Anything else
-- (enclosing case binders, method locals) is refused: blocks run as
-- separate methods and cannot see the enclosing frame.
checkLocalBody :: MCtx -> String -> [LocKey] -> MstgExpr -> GenM ()
checkLocalBody ctx what extra body = do
  let allowed = Set.union (Set.fromList extra) (globalKeySet ctx)
      bad = [k | k <- freeVars body, not (Set.member k allowed)]
  case bad of
    [] -> GenM (\st -> Right ((), st))
    (k : _) -> refuseGen ("open local " ++ what ++ " captures "
      ++ showKey k ++ " (" ++ closureCoverage ++ ")")
  where
    showKey (u, m, n, o) = show (u, m, n, o)

-- | Display name for a local block.
localName :: MCtx -> MstgIdent -> String
localName ctx ident = mcMod ctx ++ "." ++ Closure.escapeBase (miName ident)

-- | Tail-position @let@: non-recursive binds elaborate to prefix
-- operations (eager constructors, memoized thunk cells, recomputed
-- words, callable local blocks) before the body; recursive groups
-- elaborate to re-entrant sibling blocks (recompute-per-demand, which
-- is termination-equivalent for the supported terminating corpus).
lowerLetTail :: MCtx -> LEnv -> Bool -> [MstgBind] -> MstgExpr -> ResShape -> GenM [COp]
lowerLetTail ctx env False binds body res = do
  (env', prefix) <- lowerNonRecBinds ctx env [] binds
  bodyOps <- lowerTail ctx env' body res
  GenM (\st -> Right (prefix ++ bodyOps, st))
lowerLetTail ctx env True binds body res = do
  fns <- liftEither (mapM asFun binds)
  cbs <- liftEither (mapM planOne fns)
  labels <- mapM planLabel cbs
  let funEnv = extendEnvKeys
        [(locKey ident, LFun (CalLabel lab (cbWords cb) (cbRefs cb) (cbRes cb)))
        | ((ident, _, _), cb, lab) <- zip3 fns cbs labels] env
  mapM_ (compileOne funEnv) (zip3 fns cbs labels)
  lowerTail ctx funEnv body res
  where
    asFun (MstgBind binder rhs@(MClosure _ _ _ args _ _ _))
      | not (null args) = Right (binderIdent binder, rhs, map binderIdent args)
    asFun (MstgBind binder _) =
      Left ("production-rts: recursive value bind staged ("
        ++ closureCoverage ++ "): " ++ miName (binderIdent binder))
    planOne (ident, rhs, _) =
      planBind (mcUnit ctx) (mcMod ctx) (-1) ident rhs
    planLabel cb =
      allocLabel 1 (cbWords cb) (cbRefs cb) (cbArity cb)
        (localName ctx (cbIdent cb))
    compileOne funEnv' ((ident, _, params), cb0, lab) = do
      let cb = cb0 { cbLabel = lab }
          extra = map locKey params
            ++ [k | (k, LFun _) <- leLocs funEnv']
      checkLocalBody ctx ("recursive " ++ miName ident) extra (rhsBody cb)
      genTopBody ctx cb
    rhsBody cb = case cbRhs cb of
      MClosure _ _ _ _ found _ _ -> found
      MThunk found -> found
      MSingleEntry found -> found
      _ -> MLit (NumberLit "int" "0")

-- | Non-recursive binds: elaborate each bind to prefix operations and
-- an extended environment. The extra key list tracks sibling local
-- labels callable from later bodies (value cells stay invisible to
-- block bodies: blocks run as separate methods).
lowerNonRecBinds :: MCtx -> LEnv -> [LocKey] -> [MstgBind]
                 -> GenM (LEnv, [COp])
lowerNonRecBinds _ env _ [] = GenM (\st -> Right ((env, []), st))
lowerNonRecBinds ctx env funKeys (MstgBind binder rhs : rest) = do
  (env1, ops1, funKeys1) <- lowerNonRecBind ctx env funKeys binder rhs
  (env2, ops2) <- lowerNonRecBinds ctx env1 funKeys1 rest
  GenM (\st -> Right ((env2, ops1 ++ ops2), st))

-- | Elaborate one non-recursive bind.
lowerNonRecBind :: MCtx -> LEnv -> [LocKey] -> MstgBinder -> MstgRhs
                -> GenM (LEnv, [COp], [LocKey])
lowerNonRecBind ctx env funKeys binder rhs = case rhs of
  MConRhs _ con args _ -> do
    conOps <- lowerConValue ctx env con args
    s <- freshSlot SRef
    let env1 = extendEnv [(binderIdent binder, LRJava s)] env
    GenM (\st -> Right ((env1, conOps ++ [CStoreRef s], funKeys), st))
  MThunk found -> lowerThunk ctx env funKeys binder rhs found
  MSingleEntry found -> lowerThunk ctx env funKeys binder rhs found
  MClosure _ _ _ args _ _ _ | null args ->
    lowerThunk ctx env funKeys binder rhs (rhsBodyOf rhs)
  MClosure _ _ _ args _ _ _ -> do
    cb0 <- liftEither (planBind (mcUnit ctx) (mcMod ctx) (-1)
      (binderIdent binder) rhs)
    checkLocalBody ctx ("function " ++ miName (binderIdent binder))
      (map (locKey . binderIdent) args ++ funKeys) (rhsBodyOf rhs)
    lab <- allocLabel 1 (cbWords cb0) (cbRefs cb0) (cbArity cb0)
      (localName ctx (binderIdent binder))
    genTopBody ctx (cb0 { cbLabel = lab })
    let key = locKey (binderIdent binder)
        env1 = extendEnvKeys [(key, LFun
          (CalLabel lab (cbWords cb0) (cbRefs cb0) (cbRes cb0)))] env
    GenM (\st -> Right ((env1, [], key : funKeys), st))
  MSelector {} ->
    refuseGen ("selector bind staged (" ++ closureCoverage ++ ")")
  where
    rhsBodyOf (MClosure _ _ _ _ found _ _) = found
    rhsBodyOf _ = MLit (NumberLit "int" "0")

-- | Elaborate a non-recursive thunk bind: word thunks recompute per
-- use (lazy and pure); reference thunks become memoized @Thunk@ cells
-- over a closed body block.
lowerThunk :: MCtx -> LEnv -> [LocKey] -> MstgBinder -> MstgRhs -> MstgExpr
           -> GenM (LEnv, [COp], [LocKey])
lowerThunk ctx env funKeys binder rhs found = do
  cb0 <- liftEither (planBind (mcUnit ctx) (mcMod ctx) (-1)
    (binderIdent binder) rhs)
  case cbRes cb0 of
    ResW -> GenM (\st -> Right
      ((extendEnv [(binderIdent binder, LWExpr found)] env, [], funKeys), st))
    ResR -> do
      checkLocalBody ctx ("thunk " ++ miName (binderIdent binder)) funKeys found
      lab <- allocLabel 1 0 0 0 (localName ctx (binderIdent binder))
      genTopBody ctx (cb0 { cbLabel = lab })
      s <- freshSlot SRef
      let cellOps =
            [ CLoadRef 0
            , CGetField (mcOwner ctx) "infos" "[Lghcjvm/rts/Info;"
            , CPushInt lab, CALoadR
            , CInvokeStatic "ghcjvm/rts/Thunk" "of0"
                "(Lghcjvm/rts/Info;)Lghcjvm/rts/Thunk;"
            , CStoreRef s ]
          env1 = extendEnv [(binderIdent binder, LRJava s)] env
      GenM (\st -> Right ((env1, cellOps, funKeys), st))
    ResWW -> refuseGen ("multi-result local thunk staged ("
      ++ closureCoverage ++ ")")

-- | The pinned @I#@ identity used to box numeric literals in lazy
-- position (verified against @boot-archive@ by the canonical-RTS
-- check).
intBoxIdent :: MstgIdent
intBoxIdent =
  MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "I#"
    Nothing Nothing

-- | Literal in tail position.
lowerLitTail :: MCtx -> LEnv -> MstgLit -> ResShape -> GenM [COp]
lowerLitTail ctx env lit res = case (lit, res) of
  (NumberLit _ raw, ResW) -> case reads raw :: [(Integer, String)] of
    [(n, "")] -> GenM (\st -> Right (deliverW [CPushLong n], st))
    _ -> refuseGen ("bad numeric literal " ++ raw)
  (NumberLit _ _, ResR) ->
    deliverR <$> lowerConValue ctx env intBoxIdent [MLitArg lit]
  _ -> refuseGen "literal shape"

-- | Variable in tail position.
lowerVarTail :: MCtx -> LEnv -> MstgIdent -> ResShape -> GenM [COp]
lowerVarTail ctx env ident res = do
  loc <- lookupLoc env ident
  case (loc, res) of
    (LWParam slot, ResW) -> GenM (\st -> Right (deliverW [CLoadLong slot], st))
    (LWExpr sub, ResW) -> deliverW <$> lowerWStraight ctx env sub
    (LWField con idx, ResW) ->
      deliverW <$> lowerWField con idx
    (LRParam slot, ResR) -> GenM (\st -> Right (deliverR [CLoadRef slot], st))
    (LRJava slot, ResR) -> GenM (\st -> Right (deliverR [CLoadRef slot], st))
    (LFun callee, _) -> lowerCallTail ctx env callee [] res
    _ -> refuseGen ("variable lane mismatch " ++ miName ident)

-- | Straight-line word expression onto the stack (no calls or cases;
-- those split the block and never appear here).
lowerWStraight :: MCtx -> LEnv -> MstgExpr -> GenM [COp]
lowerWStraight ctx env sub = case sub of
  MVar v -> do
    loc2 <- lookupLoc env v
    case loc2 of
      LWParam slot -> GenM (\st -> Right ([CLoadLong slot], st))
      LWField con idx -> GenM (\st -> Right (lowerWFieldOps con idx, st))
      _ -> refuseGen "nested word variable"
  MLit (NumberLit _ raw) -> case reads raw :: [(Integer, String)] of
    [(n, "")] -> GenM (\st -> Right ([CPushLong n], st))
    _ -> refuseGen "bad numeric literal"
  MOp op args _ _ -> lowerClosurePrimop ctx env op args
  _ -> refuseGen "word expression shape"

-- | Re-read an immutable word field.
lowerWField :: Int -> Int -> GenM [COp]
lowerWField con idx = GenM (\st -> Right (lowerWFieldOps con idx, st))

-- | Word field read instructions.
lowerWFieldOps :: Int -> Int -> [COp]
lowerWFieldOps con idx =
  [ CLoadRef con, CCheckCast "ghcjvm/rts/Con", CPushInt idx
  , CInvokeVirtual "ghcjvm/rts/Con" "word" "(I)J" ]

-- | Word argument (trivial by ANF): variable or numeric literal.
lowerWArg :: MCtx -> LEnv -> MstgArg -> GenM [COp]
lowerWArg ctx env arg = case arg of
  MVarArg ident -> do
    loc <- lookupLoc env ident
    case loc of
      LWParam slot -> GenM (\st -> Right ([CLoadLong slot], st))
      LWExpr sub -> lowerWStraightArg sub
      LWField con idx -> lowerWField con idx
      _ -> refuseGen ("word argument is a reference " ++ miName ident)
  MLitArg (NumberLit _ raw) -> case reads raw :: [(Integer, String)] of
    [(n, "")] -> GenM (\st -> Right ([CPushLong n], st))
    _ -> refuseGen ("bad numeric literal " ++ raw)
  MLitArg _ -> refuseGen "non-numeric word argument"
  where
    lowerWStraightArg sub = case sub of
      MVar v -> lowerWArg ctx env (MVarArg v)
      MLit lit -> lowerWArg ctx env (MLitArg lit)
      MOp op args _ _ -> lowerClosurePrimop ctx env op args
      _ -> refuseGen "word argument shape"

-- | Reference argument (trivial by ANF): variable as-is, numeric
-- literal boxed through the pinned @I#@ row.
lowerRArg :: MCtx -> LEnv -> MstgArg -> GenM [COp]
lowerRArg ctx env arg = case arg of
  MVarArg ident -> do
    loc <- lookupLoc env ident
    case loc of
      LRParam slot -> GenM (\st -> Right ([CLoadRef slot], st))
      LRJava slot -> GenM (\st -> Right ([CLoadRef slot], st))
      LFun callee -> papOf callee
      LWParam _ -> refuseGen ("reference argument is a word " ++ miName ident)
      LWExpr _ -> refuseGen ("reference argument is a word " ++ miName ident)
      LWField _ _ -> refuseGen ("reference argument is a word field " ++ miName ident)
  MLitArg (NumberLit _ _) ->
    lowerConValue ctx env intBoxIdent [arg]
  MLitArg _ -> refuseGen "non-numeric reference argument"
  where
    -- A closed function as a first-class value: a @Pap@ over its
    -- (same-module or imported) info.
    papOf (CalLabel label _ _ _) = GenM (\st -> Right
      ( [ CLoadRef 0, CGetField (mcOwner ctx) "infos" "[Lghcjvm/rts/Info;"
        , CPushInt label, CALoadR
        , CInvokeStatic "ghcjvm/rts/Pap" "ofFunction"
            "(Lghcjvm/rts/Info;)Lghcjvm/rts/Pap;" ]
      , st))
    -- Cross-module function values would need another class's
    -- private @infos@ table: staged (cross-module calls stay direct).
    papOf (CalProg _ _ _ _ _) =
      refuseGen "cross-module function value"
    papOf (CalImport idx _ _ _) = GenM (\st -> Right
      ( [ CLoadRef 0, CGetField (mcOwner ctx) "imports" "[Lghcjvm/rts/Info;"
        , CPushInt idx, CALoadR
        , CInvokeStatic "ghcjvm/rts/Pap" "ofFunction"
            "(Lghcjvm/rts/Info;)Lghcjvm/rts/Pap;" ]
      , st))

-- | Constructor table index of an identity.
ctorIndex :: MCtx -> MstgIdent -> GenM Int
ctorIndex ctx con =
  case [i | (i, row) <- zip [0..] (mcCtors ctx)
          , ctorKey (crIdent row) == ctorKey con] of
    (i : _) -> GenM (\st -> Right (i, st))
    [] -> refuseGen ("unknown constructor " ++ miName con)
  where
    ctorKey ident = (miUnit ident, miModule ident, miName ident)

-- | Load @cons[i]@ (the constructor's canonical info).
loadCons :: MCtx -> Int -> [COp]
loadCons ctx i =
  [ CLoadRef 0, CGetField (mcOwner ctx) "cons" "[Lghcjvm/rts/Info;"
  , CPushInt i, CALoadR ]

-- | Construct a value on the stack: shape-selected canonical
-- factories (@of0@, @new Con$W1\/R1\/W2\/R2@, general @make@).
lowerConValue :: MCtx -> LEnv -> MstgIdent -> [MstgArg] -> GenM [COp]
lowerConValue ctx env con args = do
  row <- liftEither (findCtor ctx con)
  let reps = crReps row
  _ <- liftEither (if length reps == length args then Right ()
    else Left ("production-rts: arity mismatch for " ++ miName con))
  lanes <- liftEither (mapM repLane reps)
  idx <- ctorIndex ctx con
  wordOps <- mapM (lowerWArg ctx env) [arg | (arg, WL) <- zip args lanes]
  refOps <- mapM (lowerRArg ctx env) [arg | (arg, RL) <- zip args lanes]
  let nw = length wordOps
      nr = length refOps
      tag = fromInteger (crTag row) :: Int
  case (nw, nr) of
    (0, 0) -> GenM (\st -> Right
      ([CPushInt tag
       , CInvokeStatic "ghcjvm/rts/Con" "of0" "(I)Lghcjvm/rts/Con;"], st))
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
    (2, 0) -> GenM (\st -> Right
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

-- | Find a constructor row by identity.
findCtor :: MCtx -> MstgIdent -> Either String CtorRow
findCtor ctx con =
  case [row | row <- mcCtors ctx
            , (miUnit (crIdent row), miModule (crIdent row)
              , miName (crIdent row))
              == (miUnit con, miModule con, miName con)] of
    (row : _) -> Right row
    [] -> Left ("production-rts: unknown constructor " ++ miName con
      ++ " (" ++ closureCoverage ++ ")")

-- | Word primop on the stack. Total kernels only: division faults
-- loudly through the JVM (matching native traps), and comparisons use
-- unsigned helpers where the spelling demands it.
lowerClosurePrimop :: MCtx -> LEnv -> MstgOp -> [MstgArg] -> GenM [COp]
lowerClosurePrimop ctx env op args = case op of
  MPrimOp name -> do
    argOps <- mapM (lowerWArg ctx env) args
    primopOps name (concat argOps)
  _ -> refuseGen "primop shape"

-- | One primop's instruction sequence from evaluated lane values.
primopOps :: String -> [COp] -> GenM [COp]
primopOps name vals = case name of
  "+#" -> straight [CLAdd]
  "-#" -> straight [CLSub]
  "*#" -> straight [CLMul]
  "negateInt#" -> straight [CLNeg]
  "quotInt#" -> straight [CLDiv]
  "remInt#" -> straight [CLRem]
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
  "ord#" -> straight []
  "chr#" -> straight []
  n | Just (owner, meth, desc) <- Primop.unsignedDivRemCall n ->
      straight [CInvokeStatic owner meth desc]
  _ -> case cmpBranch name of
    Just mkTrue -> do
      lTrue <- freshLabel "cmpT"
      lEnd <- freshLabel "cmpE"
      let cmp = if isUnsigned name
            then [CInvokeStatic "java/lang/Long" "compareUnsigned" "(JJ)I"]
            else [CLCmp]
      GenM (\st -> Right
        (vals ++ cmp ++ [mkTrue lTrue, CPushLong 0, CGoTo lEnd
                        , CLabel lTrue, CPushLong 1, CLabel lEnd], st))
    Nothing -> refuseGen ("unsupported primop " ++ name)
  where
    straight ops = GenM (\st -> Right (vals ++ ops, st))

-- | True-branch constructor for a comparison primop, if supported.
cmpBranch :: String -> Maybe (String -> COp)
cmpBranch name = case name of
  "==#" -> Just CIfEq
  "/=#" -> Just CIfNe
  "<#" -> Just CIfLt
  "<=#" -> Just CIfLe
  ">#" -> Just CIfGt
  ">=#" -> Just CIfGe
  "eqInt#" -> Just CIfEq
  "neInt#" -> Just CIfNe
  "ltInt#" -> Just CIfLt
  "leInt#" -> Just CIfLe
  "gtInt#" -> Just CIfGt
  "geInt#" -> Just CIfGe
  "eqWord#" -> Just CIfEq
  "neWord#" -> Just CIfNe
  "ltWord#" -> Just CIfLt
  "leWord#" -> Just CIfLe
  "gtWord#" -> Just CIfGt
  "geWord#" -> Just CIfGe
  "eqWord64#" -> Just CIfEq
  "neWord64#" -> Just CIfNe
  "ltWord64#" -> Just CIfLt
  "leWord64#" -> Just CIfLe
  "gtWord64#" -> Just CIfGt
  "geWord64#" -> Just CIfGe
  "eqChar#" -> Just CIfEq
  "neChar#" -> Just CIfNe
  "ltChar#" -> Just CIfLt
  "leChar#" -> Just CIfLe
  "gtChar#" -> Just CIfGt
  "geChar#" -> Just CIfGe
  _ -> Nothing

-- | Whether a comparison primop compares unsigned words.
isUnsigned :: String -> Bool
isUnsigned name = Set.member name unsignedCmpNames

-- | Resolve an application head to a callee: local functions first,
-- then same-module tops, intra-program modules, pinned boot imports,
-- and finally first-class function values.
resolveCallee :: MCtx -> LEnv -> MstgIdent -> GenM (Either Callee Loc)
resolveCallee ctx env ident = do
  let key = locKey ident
  case lookup key (leLocs env) of
    Just (LFun callee) -> GenM (\st -> Right (Left callee, st))
    Just loc -> GenM (\st -> Right (Right loc, st))
    Nothing ->
      case (Map.lookup key (mcTops ctx), Map.lookup key (mcOthers ctx)) of
        (Just cb, _) -> GenM (\st -> Right
          (Left (CalLabel (cbLabel cb) (cbWords cb) (cbRefs cb) (cbRes cb)), st))
        (_, Just (owner, cb)) -> GenM (\st -> Right
          (Left (CalProg owner (cbLabel cb) (cbWords cb) (cbRefs cb) (cbRes cb)), st))
        _ -> case matchImportIdx ctx ident of
          Just (idx, row) -> do
            want <- liftEither (importRes row)
            let nw = length [() | r <- irArgReps row, isW r]
                nr = length (irArgReps row) - nw
            _ <- liftEither (if irArity row == nw + nr then Right ()
              else Left ("production-rts: import arity mismatch "
                ++ miName ident))
            GenM (\st -> Right
              (Left (CalImport idx nw nr want), st))
          Nothing -> refuseGen ("unknown callee " ++ miName ident)
  where
    isW r = Set.member r wordArgReps
    importRes row = case irResReps row of
      [r] | isW r -> Right ResW
      [_] -> Right ResR
      _ -> Left ("production-rts: unsupported import result "
        ++ show (irResReps row) ++ " (" ++ closureCoverage ++ ")")

-- | Pinned-import key: unit, module and name (ordinals are local).
importKeyOf :: MstgIdent -> (Maybe String, Maybe String, String)
importKeyOf ident = (miUnit ident, miModule ident, miName ident)

-- | Find the pinned import row for an identity, with its table index,
-- in a single pass. The old 'resolveCallee' scanned the table twice
-- (once for the row, once for the index); one fused scan halves that
-- work with an identical first-match result.
matchImportIdx :: MCtx -> MstgIdent -> Maybe (Int, ImportRow)
matchImportIdx ctx ident = go 0 (mcImports ctx)
  where
    want = importKeyOf ident
    go _ [] = Nothing
    go i (row : rest)
      | importKeyOf (irIdent row) == want = Just (i, row)
      | otherwise = go (i + 1) rest

-- | Tail call: resolve, check arity and shape, evaluate lanes, and
-- transfer. Same-module calls bounce through @f.next@ (zero Java
-- growth); intra-program calls go through the static @$sdirect@
-- forwarder; boot imports through @imports[i].invokeDirect*@; unknown
-- functions of one argument through @Apply@.
lowerAppTail :: MCtx -> LEnv -> MstgIdent -> [MstgArg] -> ResShape -> GenM [COp]
lowerAppTail ctx env callee args res = do
  resolved <- resolveCallee ctx env callee
  case resolved of
    Left cal -> lowerCallTail ctx env cal args res
    Right loc -> lowerHigherOrderTail ctx env loc args res

-- | Tail call to a resolved callee.
lowerCallTail :: MCtx -> LEnv -> Callee -> [MstgArg] -> ResShape -> GenM [COp]
lowerCallTail ctx env callee args res = do
  let (nw, nr, want) = case callee of
        CalLabel _ w r s -> (w, r, s)
        CalProg _ _ w r s -> (w, r, s)
        CalImport _ w r s -> (w, r, s)
  _ <- liftEither (if length args == nw + nr then Right ()
    else Left ("production-rts: arity mismatch calling "
      ++ show (length args) ++ " against " ++ show (nw + nr)))
  _ <- liftEither (if res == want then Right ()
    else Left "production-rts: result shape mismatch in tail call")
  wordOps <- mapM (lowerWArg ctx env) (take nw args)
  refOps <- mapM (lowerRArg ctx env) (drop nw args)
  let wops = concat wordOps
      rops = concat refOps
  case callee of
    CalLabel label _ _ _ -> do
      cont <- fuelChecked (laneNext label)
      GenM (\st -> Right (laneStores wordOps refOps ++ cont, st))
    CalProg owner label _ _ _ -> GenM (\st -> Right
      ([CLoadRef 1] ++ wops ++ rops
        ++ [CInvokeStatic owner (staticWorkerName label) (directDesc nw nr)
           , CIReturn], st))
    CalImport idx _ _ _ -> GenM (\st -> Right
      ([ CLoadRef 0
       , CGetField (mcOwner ctx) "imports" "[Lghcjvm/rts/Info;"
       , CPushInt idx, CALoadR
       , CLoadRef 1 ] ++ wops ++ rops
        ++ [ CInvokeVirtual "ghcjvm/rts/Info" (invokeName nw nr)
               (invokeDesc nw nr)
           , CIReturn ], st))
  where
    -- Install lanes into registers then bounce through @f.next@.
    laneStores wops rops =
      storeLane "w" "[J" CAStoreW (zip [0..] wops)
        ++ storeLane "r" "[Ljava/lang/Object;" CAStoreR (zip [0..] rops)
    storeLane _ _ _ [] = []
    storeLane field desc store ((i, ops) : rest) =
      [CLoadRef 1, CGetField "ghcjvm/rts/Fiber" field desc
      , CPushInt i] ++ ops ++ [store] ++ storeLane field desc store rest
    laneNext label =
      [ CLoadRef 1, CLoadRef 0
      , CGetField (mcOwner ctx) "infos" "[Lghcjvm/rts/Info;"
      , CPushInt label, CALoadR
      , CPutField "ghcjvm/rts/Fiber" "next" "Lghcjvm/rts/Info;"
      ]
    -- Fuel: @--f.fuel <= 0@ yields with @f.next@ already installed.
    fuelChecked next = do
      lCont <- freshLabel "cth"
      GenM (\st -> Right (next
        ++ [ CLoadRef 1, CDup
           , CGetField "ghcjvm/rts/Fiber" "fuel" "J"
           , CPushLong 1, CLSub, CDup2
           , CPutField "ghcjvm/rts/Fiber" "fuel" "J"
           , CPushLong 0, CLCmp
           , CIfGt lCont, CPushInt 4, CIReturn
           , CLabel lCont, CPushInt 0, CIReturn ], st))
    invokeName a b = "invokeDirect" ++ replicate a 'W' ++ replicate b 'R'
      ++ if a + b == 0 then "0" else ""
    invokeDesc a b =
      "(Lghcjvm/rts/Fiber;" ++ concat (replicate a "J")
        ++ concat (replicate b "Ljava/lang/Object;") ++ ")I"

-- | Higher-order tail call through @Apply@ (single lane only; wider
-- application is staged).
lowerHigherOrderTail :: MCtx -> LEnv -> Loc -> [MstgArg] -> ResShape -> GenM [COp]
lowerHigherOrderTail ctx env loc args res = case (loc, args, res) of
  (LRJava slot, [arg], ResW) -> do
    wops <- lowerWArg ctx env arg
    GenM (\st -> Right
      ([CLoadRef 1, CLoadRef slot] ++ wops
        ++ [CInvokeStatic "ghcjvm/rts/Apply" "apply1W"
              "(Lghcjvm/rts/Fiber;Ljava/lang/Object;J)I", CIReturn], st))
  (LRJava slot, [arg], ResR) -> do
    rops <- lowerRArg ctx env arg
    GenM (\st -> Right
      ([CLoadRef 1, CLoadRef slot] ++ rops
        ++ [CInvokeStatic "ghcjvm/rts/Apply" "apply1R"
              "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)I"
           , CIReturn], st))
  (LRParam slot, [arg], ResW) -> do
    wops <- lowerWArg ctx env arg
    GenM (\st -> Right
      ([CLoadRef 1, CLoadRef slot] ++ wops
        ++ [CInvokeStatic "ghcjvm/rts/Apply" "apply1W"
              "(Lghcjvm/rts/Fiber;Ljava/lang/Object;J)I", CIReturn], st))
  (LRParam slot, [arg], ResR) -> do
    rops <- lowerRArg ctx env arg
    GenM (\st -> Right
      ([CLoadRef 1, CLoadRef slot] ++ rops
        ++ [CInvokeStatic "ghcjvm/rts/Apply" "apply1R"
              "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)I"
           , CIReturn], st))
  _ -> refuseGen "higher-order call shape"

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
-- descriptors, strings) are interned by the encoder; control flow is
-- forward-only (no loops) with an empty stack at every label.
data COp
  = CLabel String
  | CGoTo String
  | CIfEq String | CIfNe String | CIfLt String | CIfLe String
  | CIfGt String | CIfGe String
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
  | CPushR | CPopR | CPushW | CPopW
  | CGetField String String String
  | CPutField String String String
  | CGetStatic String String String
  | CNew String
  | CCheckCast String
  | CInstanceOf String
  | CNewLongArray
  | CNewRefArray String
  | CALoadW | CAStoreW | CALoadR | CAStoreR
  | CInvokeStatic String String String
  | CInvokeVirtual String String String
  | CInvokeSpecial String String String
  | CLAdd | CLSub | CLMul | CLDiv | CLRem | CLNeg
  | CLAnd | CLOr | CLXor | CLShl | CLShr | CLShrL | CLCmp
  | CL2I | CI2L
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
      _ -> xs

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
  CIfEq _ -> Right (-1)
  CIfNe _ -> Right (-1)
  CIfLt _ -> Right (-1)
  CIfLe _ -> Right (-1)
  CIfGt _ -> Right (-1)
  CIfGe _ -> Right (-1)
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
  CPushR -> Right (-1)
  CPopR -> Right 1
  CPushW -> Right (-2)
  CPopW -> Right 2
  CGetField _ _ desc -> Right (typeWords (fieldType desc) - 1)
  CPutField _ _ desc -> Right (-1 - typeWords (fieldType desc))
  CGetStatic _ _ desc -> Right (typeWords (fieldType desc))
  CNew _ -> Right 1
  CCheckCast _ -> Right 0
  CInstanceOf _ -> Right 0
  CNewLongArray -> Right 0
  CNewRefArray _ -> Right 0
  CALoadW -> Right 0
  CAStoreW -> Right (-4)
  CALoadR -> Right (-1)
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
  CL2I -> Right (-1)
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

-- | Byte size of one instruction. Pool indices are assumed short
-- (@ldc@ for ints\/strings, @ldc2_w@ for longs).
opSize :: Int -> COp -> Int
opSize off op = case op of
  CLabel _ -> 0
  CGoTo _ -> 3
  CIfEq _ -> 3
  CIfNe _ -> 3
  CIfLt _ -> 3
  CIfLe _ -> 3
  CIfGt _ -> 3
  CIfGe _ -> 3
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
    | otherwise -> 2
  CPushLong _ -> 3
  CPushString _ -> 2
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
  CPushR -> 3
  CPopR -> 3
  CPushW -> 3
  CPopW -> 3
  CGetField _ _ _ -> 3
  CPutField _ _ _ -> 3
  CGetStatic _ _ _ -> 3
  CNew _ -> 3
  CCheckCast _ -> 3
  CInstanceOf _ -> 3
  CNewLongArray -> 2
  CNewRefArray _ -> 3
  CALoadW -> 1
  CAStoreW -> 1
  CALoadR -> 1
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
  CL2I -> 1
  CI2L -> 1
  CIReturn -> 1
  CAReturn -> 1
  CReturn -> 1
  CLdcCondy _ _ _ -> 2
  CFault s _ -> Closure.localSlotSize s + 6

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
  CIfEq t -> [t]
  CIfNe t -> [t]
  CIfLt t -> [t]
  CIfLe t -> [t]
  CIfGt t -> [t]
  CIfGe t -> [t]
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

-- | Stack-map frame kinds used here: every join carries an empty
-- operand stack and unchanged locals, so @same_frame@ (plus one
-- leading @append@ when the method adds locals) suffices. Longs never
-- appear in frames because no method declares long locals.
data FrameKind = SameFrame | AppendFrame [(Int, SlotType)]
  deriving (Eq, Show)

-- | Encode one closure-tier method: code bytes, @(offset, frame)@
-- pairs, maximum stack depth, pool and condy bootstraps. Fails closed
-- on missing labels, backward branches, nonempty stacks at labels, or
-- stack underflow.
encodeCMethod :: Pool -> String -> CMethod
              -> Either String ([Word8], [(Int, Int, Bool)], Int, Pool, [BsmKey])
encodeCMethod pool _owner cm = do
  let placed = layoutOps (cmOps cm)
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
        if off >= 0 && off <= endOff then Right ()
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
encodeFrames :: Pool -> CMethod -> [(Int, Int, Bool)]
             -> Either String ([Word8], Pool)
encodeFrames pool cm specs = do
  mapM_ (\(_, delta, _) -> Closure.checkFrameDelta "production-rts" delta) specs
  _ <- if any (\(_, _, isAppend) -> isAppend) specs
    then Closure.checkU2Limit "production-rts: frame locals" (length (cmLocals cm))
    else Right ()
  (objIdx, pool1) <- internClass "java/lang/Object" pool
  let one (_, delta, append) =
        if append then appendFrame objIdx delta (cmLocals cm)
        else sameFrame delta
  Right (concatMap one specs, pool1)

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
    then Left ("production-rts: stack underflow at offset " ++ show off)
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
    in if delta < 0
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

-- | @append@ frame declaring added int\/reference locals.
appendFrame :: Int -> Int -> [(Int, SlotType)] -> [Word8]
appendFrame objIdx delta locals =
  252 : putU2 delta ++ putU2 (length locals)
    ++ concatMap encodeLocal (sortOn fst locals)
  where
    encodeLocal (_, SInt) = [1]
    encodeLocal (_, SLong) = [4]
    encodeLocal (_, SRef) = [7] ++ putU2 objIdx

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

-- | Short @ldc@ with a pool-overflow guard.
shortLdcPool :: Word8 -> Int -> Pool -> Either String ([Word8], Pool)
shortLdcPool opcode idx pool
  | idx >= 0 && idx < 256 = Right ([opcode, fromIntegral idx], pool)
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

-- | Encode one placed instruction. Pool indices are asserted short
-- (@ldc@); the single condy shape uses bootstrap table index 0 and is
-- deduplicated by the class assembler.
encodeOpAt :: Int -> COp -> Map.Map String Int -> Pool
           -> Either String ([Word8], Pool, [BsmKey])
encodeOpAt off op labelAt pool = case op of
  CLabel _ -> Right ([], pool, [])
  CGoTo t -> branch 0xA7 t
  CIfEq t -> branch 0x99 t
  CIfNe t -> branch 0x9A t
  CIfLt t -> branch 0x9B t
  CIfLe t -> branch 0x9E t
  CIfGt t -> branch 0x9D t
  CIfGe t -> branch 0x9C t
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
  CStoreLong s -> do bytes <- shortOpE 0x17 0x1F s; Right (bytes, pool, [])
  CPushR -> do
    (idx, pool1) <- methodRef pool "ghcjvm/rts/Fiber" "pushR"
      "(Ljava/lang/Object;)V"
    Right ([0xB6] ++ putU2 idx, pool1, [])
  CPopR -> do
    (idx, pool1) <- methodRef pool "ghcjvm/rts/Fiber" "popR"
      "()Ljava/lang/Object;"
    Right ([0xB6] ++ putU2 idx, pool1, [])
  CPushW -> do
    (idx, pool1) <- methodRef pool "ghcjvm/rts/Fiber" "pushW" "(J)V"
    Right ([0xB6] ++ putU2 idx, pool1, [])
  CPopW -> do
    (idx, pool1) <- methodRef pool "ghcjvm/rts/Fiber" "popW" "()J"
    Right ([0xB6] ++ putU2 idx, pool1, [])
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
  CNewLongArray -> Right ([0xBC, 0x0B], pool, [])
  CNewRefArray owner -> do
    (idx, pool1) <- internClass owner pool
    Right ([0xBD] ++ putU2 idx, pool1, [])
  CALoadW -> Right ([0x2F], pool, [])
  CAStoreW -> Right ([0x50], pool, [])
  CALoadR -> Right ([0x32], pool, [])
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
  CL2I -> Right ([0x88], pool, [])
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
      Just tgt ->
        if tgt <= off
        then Left ("production-rts: backward branch to " ++ name)
        else Right tgt
    branch opcode name = do
      tgt <- target name
      let rel = tgt - off
      _ <- if rel >= -32768 && rel <= 32767 then Right ()
        else Left ("production-rts: branch out of range to " ++ name)
      Right ([opcode] ++ putI2 rel, pool, [])

-- ---------------------------------------------------------------------------
-- Closure-tier class assembly
-- ---------------------------------------------------------------------------

-- | Assemble one closure-tier method into @method_info@ bytes.
assembleMethod :: Pool -> CMethod -> Either String ([Word8], Pool, [BsmKey])
assembleMethod pool cm = do
  (code, frameSpecs, maxStack, pool1, bsms) <- encodeCMethod pool "" cm
  let maxLocals0 = cmParamSlots cm + sum (map (slotSize . snd) (cmLocals cm))
  Closure.checkU2Limit "production-rts: max_stack" maxStack
  Closure.checkU2Limit "production-rts: max_locals" maxLocals0
  Closure.checkU2Limit "production-rts: code_length" (length code)
  Closure.checkU2Limit "production-rts: frame count" (length frameSpecs)
  (frameBytes, pool2) <- encodeFrames pool1 cm frameSpecs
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
      (bytes, pool1, bsms1) <- assembleMethod pool m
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
