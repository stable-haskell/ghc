-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Whole-module scaffold assembly: joins one validated Hello tail-call
-- lowering run into the single record the downstream Code emitter consumes.
--
-- The assembly owns no lowering and emits no code: it pins the module
-- context (the enclosing owner, the five methods in @b0@..@b4@ order with
-- per-position info agreement), resolves the callable-import triple and
-- the four statics positions internally from the bound document and
-- tables through 'resolveTailTables' (the single source of truth), and
-- carries the 64-char hash provenance, then reuses
-- 'validateFinishedMethod' with the five methods as their own module
-- context for every structural gate. A binding gate re-lowers the bound
-- document against the same tables and demands equality, so a method body
-- lowered against one layout can never join an assembly bound to another.
-- Anything else — a wrong count or order, a foreign owner, a duplicate
-- @(owner,index)@ declaration, an info index/kind/formal/physical
-- disagreement, a binding disagreement with the five tail targets, a
-- non-triple imports table, a statics table in another layout or carrying
-- @void#@, a method that is not the lowering of the bound tables, or a
-- hash grammar or agreement failure — refuses with 'Left' and yields no
-- assembly.
--
-- The CAF/static registration facts below are admitted DATA for the
-- downstream Code emitter, recorded here so the emitter and this join
-- cannot drift; the emitter owns every byte:
--
-- * the module extends @Code@ with @run(label,Fiber)->int@ and
--   @info(label)->Info@, and its constructor takes
--   @(Info[],Object[],Info[])@ (imported infos, static values,
--   constructor infos), exactly as the current Codegen emits;
-- * each own FUNCTION info is built with an explicit @blockWithFormal@
--   while the @b0@ THUNK uses @thunkBlock@;
-- * function values ride @Pap.ofFunction@;
-- * @stdout@, the own @main2@ CAF value and the canonical @True@ value
--   ride @statics@, while the @main3@ address bytes ride
--   @Addr.staticBytes@;
-- * the six data bindings keep their identities and document order;
-- * the compiler entry is @Main.main@ with formal-1/empty representations.
module ModuleScaffold
  ( ModuleAssembly (..)
  , StaticFacts (..)
  , helloUnit
  , expectedImports
  , expectedStatics
  , expectedBindings
  , expectedNames
  , expectedDataBindings
  , importUnpack
  , importHPutStr2
  , importRunMainIO1
  , main3Identity
  , stdoutIdentity
  , main2Identity
  , trueIdentity
  , voidIdentity
  , trNameSIdentity
  , moduleIdentity
  , staticFacts
  , checkPos
  , assembleModule
  ) where

import Control.Monad (unless)
import Data.List (nub)
import qualified LinkMetadata as LM
import FinishedMethod
  ( FinishedMethod
  , FinishedOp (FLabel)
  , InfoKind (..)
  , fmBinding
  , fmCode
  , fmDescriptor
  , fmDocHash
  , fmInfos
  , fmMaxLocals
  , fmName
  , fmOwner
  , fmSrcHash
  , miCaptureFullWidth
  , miFormalArity
  , miIncomingR
  , miIncomingW
  , miIndex
  , miKind
  , miSavedR
  , miSavedW
  , validateFinishedMethod
  )
import Jstg.Ast (AstDoc)
import ModuleTailLower
  ( TailTables (..)
  , lowerHelloTailCalls
  , resolveTailTables
  , tailDescriptor
  , tailEntryLabel
  , tailMaxLocals
  , tailOwner
  , tailTargets
  )

-- | The Hello document unit every scaffold identity lives in, pinned by
-- the lowering header gate (unit @main@, module @Main@). The assembly
-- takes no document, so the unit is carried here, never inferred.
helloUnit :: String
helloUnit = "main"

-- | The single callable import: @unpackCString#@ at imports position 0.
importUnpack :: LM.Identity
importUnpack = LM.Identity "binding" "ghc-internal" "GHC.Internal.CString" "unpackCString#" "v" Nothing Nothing

-- | @hPutStr2@ at imports position 1.
importHPutStr2 :: LM.Identity
importHPutStr2 = LM.Identity "binding" "ghc-internal" "GHC.Internal.IO.Handle.Text" "hPutStr2" "v" Nothing Nothing

-- | @runMainIO1@ at imports position 2.
importRunMainIO1 :: LM.Identity
importRunMainIO1 = LM.Identity "binding" "ghc-internal" "GHC.Internal.TopHandler" "runMainIO1" "v" Nothing Nothing

-- | The pinned callable-import triple in document order: the executable
-- runtime import contract, hence the actual collection ownership.
expectedImports :: [LM.Identity]
expectedImports = [importUnpack, importHPutStr2, importRunMainIO1]

-- | The @main3@ address bytes at statics position 0 in first-use order.
main3Identity :: LM.Identity
main3Identity = LM.Identity "binding" "main" "Main" "main3" "v" Nothing Nothing

-- | The imported @stdout@ value at statics position 1.
stdoutIdentity :: LM.Identity
stdoutIdentity = LM.Identity "binding" "ghc-internal" "GHC.Internal.IO.Handle.FD" "stdout" "v" Nothing Nothing

-- | The own @main2@ CAF cell at statics position 2.
main2Identity :: LM.Identity
main2Identity = LM.Identity "binding" "main" "Main" "main2" "v" Nothing Nothing

-- | The canonical @True@ value at statics position 3.
trueIdentity :: LM.Identity
trueIdentity = LM.Identity "binding" "ghc-internal" "GHC.Internal.Types" "True" "v" Nothing Nothing

-- | The four scaffold statics in first-use order across @b0@..@b4@.
expectedStatics :: [LM.Identity]
expectedStatics = [main3Identity, stdoutIdentity, main2Identity, trueIdentity]

-- | The erased external: @void#@ has no physical value and is admitted
-- in neither table.
voidIdentity :: LM.Identity
voidIdentity = LM.Identity "binding" "ghc-internal" "GHC.Internal.Prim" "void#" "v" Nothing Nothing

-- | The @TrNameS@ constructor identity behind the @$trModule3@ and
-- @$trModule1@ statics.
trNameSIdentity :: LM.Identity
trNameSIdentity = LM.Identity "constructor" "ghc-internal" "GHC.Internal.Types" "TrNameS" "d" Nothing Nothing

-- | The @Module@ constructor identity behind the @$trModule@ static.
moduleIdentity :: LM.Identity
moduleIdentity = LM.Identity "constructor" "ghc-internal" "GHC.Internal.Types" "Module" "d" Nothing Nothing

-- | The five tail bindings in @b0@..@b4@ document order, projected from
-- 'tailTargets' so the lowering order and this join cannot drift.
expectedBindings :: [LM.Identity]
expectedBindings =
  [ LM.Identity "binding" helloUnit modul name "v" Nothing Nothing
  | (modul, name, _) <- tailTargets
  ]

-- | The five method names in document order.
expectedNames :: [String]
expectedNames = [method | (_, _, method) <- tailTargets]

-- | The six data bindings the Hello inventory keeps, in document order:
-- the three interned strings (@$trModule2@, @$trModule4@, @main3@) then
-- the three constructor statics (@$trModule3@, @$trModule1@, @$trModule@).
expectedDataBindings :: [LM.Identity]
expectedDataBindings =
  [ LM.Identity "binding" helloUnit "Main" name "v" Nothing Nothing
  | name <- ["$trModule2", "$trModule4", "main3", "$trModule3", "$trModule1", "$trModule"]
  ]

-- | Downstream Code-emitter registration facts, admitted as DATA: which
-- identities ride the CAF cell, the value statics and the address bytes,
-- which constructor identities back the constructor statics, and the six
-- data bindings in document order.
data StaticFacts = StaticFacts
  { sfMain2Caf :: LM.Identity
  , sfStdout :: LM.Identity
  , sfTrueVal :: LM.Identity
  , sfMain3Addr :: LM.Identity
  , sfTrNameS :: LM.Identity
  , sfModuleCon :: LM.Identity
  , sfDataOrder :: [LM.Identity]
  } deriving (Eq, Show)

-- | The pinned registration facts for the Hello scaffold.
staticFacts :: StaticFacts
staticFacts = StaticFacts
  { sfMain2Caf = main2Identity
  , sfStdout = stdoutIdentity
  , sfTrueVal = trueIdentity
  , sfMain3Addr = main3Identity
  , sfTrNameS = trNameSIdentity
  , sfModuleCon = moduleIdentity
  , sfDataOrder = expectedDataBindings
  }

-- | One joined module: the enclosing owner, the carried hash provenance,
-- the imports and statics tables as supplied, the resolved table
-- positions, the five validated methods in @b0@..@b4@ order, and the
-- downstream registration facts.
data ModuleAssembly = ModuleAssembly
  { asmOwner :: String
  , asmDocHash :: String
  , asmSrcHash :: String
  , asmImports :: [LM.Identity]
  , asmStatics :: [LM.Identity]
  , asmTables :: TailTables
  , asmMethods :: [FinishedMethod]
  , asmFacts :: StaticFacts
  } deriving (Eq, Show)

-- | Join one validated lowering run: document hash, source hash, the
-- lowered document, imports table, statics table, five methods. Hashes
-- are carried, never computed, and every joined method must carry exactly
-- the bound hashes: grammar alone never admits foreign provenance. The
-- scaffold tables resolve internally through 'resolveTailTables', the
-- single source of truth, and the binding gate re-lowers the bound
-- document against the same tables and demands equality: a method body
-- lowered against one layout can never join an assembly bound to another,
-- so the emitted @ldc@ indices stay bound to the actual same table
-- layout. Refuses every other scaffold disagreement, then reuses
-- 'validateFinishedMethod' with the methods as their own module context,
-- so no second info map is hardcoded here.
assembleModule :: String -> String -> AstDoc -> [LM.Identity] -> [LM.Identity] -> [FinishedMethod] -> Either String ModuleAssembly
assembleModule docHash srcHash doc importsTable staticsTable methods = do
  checkHex "doc_sha256" docHash
  checkHex "source_sha256" srcHash
  checkHashAgreement docHash srcHash methods
  tables <- resolveTailTables doc importsTable staticsTable
  unless (importsTable == expectedImports)
    (Left "scaffold imports table is not the callable triple in document order")
  unless (ttUnpack tables == 0 && ttHPutStr2 tables == 1 && ttRunMainIO1 tables == 2)
    (Left "scaffold imports positions are not the callable triple positions")
  checkPos "main3" staticsTable (ttMain3Addr tables) main3Identity
  checkPos "stdout" staticsTable (ttStdout tables) stdoutIdentity
  checkPos "main2" staticsTable (ttMain2Val tables) main2Identity
  checkPos "True" staticsTable (ttTrueVal tables) trueIdentity
  fresh <- lowerHelloTailCalls docHash srcHash doc importsTable staticsTable
  unless (fresh == methods)
    (Left "scaffold methods are not the lowering of the bound tables")
  unless (length methods == 5)
    (Left "scaffold expects exactly the five tail methods b0..b4")
  unless (map fmName methods == expectedNames)
    (Left "scaffold methods are not b0..b4 in document order")
  mapM_ checkOwner methods
  unless (map fmBinding methods == expectedBindings)
    (Left "scaffold bindings disagree with the five tail targets")
  checkDuplicateDecls methods
  mapM_ (uncurry checkMethod) (zip methods [0 :: Int ..])
  let provided = map fmBinding methods
      labelMap = zip provided ([0, 1, 2, 3, 4] :: [Integer])
  mapM_ (validateFinishedMethod provided labelMap methods) methods
  pure (ModuleAssembly tailOwner docHash srcHash importsTable staticsTable tables methods staticFacts)

-- | Every joined method lives under the single scaffold owner.
checkOwner :: FinishedMethod -> Either String ()
checkOwner m =
  unless (fmOwner m == tailOwner)
    (Left ("foreign method owner: " ++ fmOwner m))

-- | Module info uniqueness: every declared info belongs to exactly one
-- @(owner,index)@ declaration across the joined methods. Checked before
-- the per-method agreement so a duplicated index names this gate.
checkDuplicateDecls :: [FinishedMethod] -> Either String ()
checkDuplicateDecls methods = do
  let decls = [(fmOwner m, miIndex info) | m <- methods, info <- fmInfos m]
  unless (nub decls == decls)
    (Left "scaffold carries a duplicate (owner,index) info declaration")

-- | Per-method scaffold agreement at @bN@ position @n@: the shared
-- descriptor and local count, the single tail entry label, and exactly
-- one owned info whose index, kind and formal arity are pinned (@b0@ is
-- the THUNK of formal 0, the rest are FUNCTIONs of formal 1). Every
-- physical word count is pinned at zero: saturated tail calls pass no
-- incoming or saved words, and no info captures a full word. A @VOID@
-- formal counts toward the formal arity but passes no physical word, so
-- it never admits a nonzero count here.
checkMethod :: FinishedMethod -> Int -> Either String ()
checkMethod m n = do
  let ctx = "scaffold." ++ fmName m
  unless (fmDescriptor m == tailDescriptor)
    (Left ("method descriptor disagrees at " ++ ctx))
  unless (fmMaxLocals m == tailMaxLocals)
    (Left ("method max_locals disagrees at " ++ ctx))
  case fmCode m of
    (FLabel entry : _) | entry == tailEntryLabel -> pure ()
    _ -> Left ("method misses the single tail entry label at " ++ ctx)
  case fmInfos m of
    [info] -> do
      unless (miIndex info == n)
        (Left ("info index disagrees at " ++ ctx))
      unless (miKind info == expectedKind n)
        (Left ("info kind disagrees at " ++ ctx))
      unless (miFormalArity info == expectedArity n)
        (Left ("info arity disagrees at " ++ ctx))
      unless (miIncomingW info == 0)
        (Left ("info incoming_w disagrees at " ++ ctx))
      unless (miIncomingR info == 0)
        (Left ("info incoming_r disagrees at " ++ ctx))
      unless (miSavedW info == 0)
        (Left ("info saved_w disagrees at " ++ ctx))
      unless (miSavedR info == 0)
        (Left ("info saved_r disagrees at " ++ ctx))
      unless (not (miCaptureFullWidth info))
        (Left ("info capture disagrees at " ++ ctx))
    _ -> Left ("method does not declare exactly one info at " ++ ctx)

-- | Pinned info kind by @bN@ position: only @b0@ is a THUNK.
expectedKind :: Int -> InfoKind
expectedKind 0 = Thunk
expectedKind _ = Function

-- | Pinned formal arity by @bN@ position: only @b0@ takes no formals.
expectedArity :: Int -> Int
expectedArity 0 = 0
expectedArity _ = 1

-- | Hash agreement: every joined method carries exactly the bound
-- document and source hashes. Grammar alone never admits a method
-- recorded under different provenance.
checkHashAgreement :: String -> String -> [FinishedMethod] -> Either String ()
checkHashAgreement docHash srcHash methods = do
  unless (all ((== docHash) . fmDocHash) methods)
    (Left "scaffold method doc_sha256 disagrees with the bound document hash")
  unless (all ((== srcHash) . fmSrcHash) methods)
    (Left "scaffold method source_sha256 disagrees with the bound source hash")

-- | Pin one internally resolved table position: the wanted identity must
-- sit exactly where the resolved position addresses it, so the method
-- bodies' emitted @ldc@ indices stay bound to the actual same table
-- layout. A negative index refuses instead of throwing on '(!!)'.
checkPos :: String -> [LM.Identity] -> Int -> LM.Identity -> Either String ()
checkPos what table pos want =
  unless (0 <= pos && pos < length table && table !! pos == want)
    (Left ("scaffold statics layout disagrees at " ++ what))

-- | Exact carrier hash grammar, mirroring the finished-method side:
-- 64 lowercase hex characters, carried but never computed here.
checkHex :: String -> String -> Either String ()
checkHex ctx text =
  unless (length text == 64 && all isLowerHexChar text)
    (Left (ctx ++ " is not 64 lowercase hex characters"))
  where
    isLowerHexChar c =
      (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f')
