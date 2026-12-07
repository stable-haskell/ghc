-- SPDX-License-Identifier: Apache-2.0
-- | MSTG to pure-A32 atom lowering (direct-ELF32 slice).
--
-- 'lowerMstg' compiles one 'MstgModule' to a 'AtomProg': a flat,
-- literal-pool-free A32 word stream ('atomText', 4-byte aligned,
-- @ET_DYN@-ready base-0 offsets), a split @__ghc_info_table@ side array
-- ('atomCold', via 'GotInfoLayout' 28-byte records), and a dense
-- @__ghc_entry_got@ slot array ('atomGot', 32-bit slots indexed by
-- 'InfoId').
--
-- Calling convention (atom level): r0-r3 carry call arguments and the
-- unboxed multi-return lanes; r4 is the frame base ('regBase'), r5 the
-- explicit Haskell stack ('regSp'), r6 the bump-heap pointer ('regHp').
-- All locals are spilled to @[r4, #-4k]@ slots, so r0-r3 and ip are free
-- scratch inside straight-line code. Tail calls ('MPureRecCall' and tail
-- 'MApp'\/'MDirectCall') compile to a plain branch (O(1) stack, no
-- push); non-tail calls spill @lr@\/r4 to the r5 stack around a @BL@.
-- Indirect (higher-order\/external) targets dispatch through two
-- PC-relative words: @LDR r12, [pc, #off]@ (GOT base, resolved at
-- finalize to @4 * textWords@, i.e. the GOT immediately follows @.text@)
-- then @LDR pc, [r12, #slot*4]@. Constants use MOVW\/MOVT only.
--
-- Heap objects carry the simplified 32-bit header word
-- @(infoId << 16) | (conTag << 8) | kind@, where @kind@ is the
-- 'closureKindCode' with bit 3 set for update-in-place memoized thunks
-- ('MLet' recursive flag). Allocation bumps r6 and traps to @.trap@
-- (exit code 1) when r6 reaches r4.
--
-- Thunks are evaluated strictly at their binding site (atoms have no
-- suspension machinery); the header still records 'KindThunk' so the
-- cold table stays faithful.
--
-- 'MOp' covers the integer primops @+#\/-#\/*#\/==#\/\/=#\/<#\/<=#\/>#\/>=#@
-- (and the @plusInt#@-style spellings) plus @negateInt#@. Anything else
-- -- 'MForeign*', 'MPrimCall', 'MMakeHaskellWeak', 'MSimdCountedLoop',
-- 'MManagedSlice', 'MTmcLoop', unknown primops, unbound variables,
-- arities above 4, frames above 1024 slots -- fails closed with
-- @Left "refuse-arm32: ..."@. 'MStringItem' payloads are not emitted
-- (atoms have no @.rodata@); any live 'LabelLit' reference is refused.
-- Reps are assumed 32-bit lanes. Atom bounds: the PC-relative GOT load
-- limits @.text@ to 1024 words past the load, and GOT slots to
-- @slot*4 <= 4095@.
--
-- The @_start@ prelude (offset 0) installs r5\/r6, @BL@s the entry
-- closure (which must take no arguments), prints r0 as unsigned decimal
-- via @sys_write@ (r7=4), then @sys_exit@ (r7=1, code 0). Raw @SVC@
-- words are the only hand-encoded words; everything else goes through
-- 'Arm32BinaryEncode.encodeInstr', and any relocation or unencodable
-- instruction fails the lowering.
module MstgToArm32Atoms
  ( AtomProg (..)
  , lowerMstg
  , patchTextGotDelta
  , patchTextGotDeltaChecked
  , atomDstErrors
  -- * B3 O(N log N) lowering helpers (See Note [B3 BcoV2 Arm32 Perf]).
  , topIndexB3
  , findTopB3
  , findEntryB3
  , patchTextGotDeltaB3
  ) where

import Data.Bits ((.&.), (.|.), shiftL, shiftR)
import Data.Char (ord)
import qualified Data.IntMap.Strict as IntMap
import Data.List (sortBy)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Ord (comparing)
import Data.Word (Word16, Word32)

import Arm32BinaryEncode (EncWord (..), encodeInstr)
import Arm32Cond (Cond (..), condCode)
import Arm32Instr (Instr (..), amodeMem, matConst)
import Arm32Regs
  ( Gpr (..)
  , MemAddr (..)
  , MemWidth (..)
  , Operand2 (..)
  , regBase
  , regHp
  , regIp
  , regLr
  , regPc
  , regSp
  , regSpC
  )
import GotInfoLayout
  ( ClosureKind (..)
  , ColdInfoEntry (..)
  , InfoId
  , InfoRegistry
  , closureKindCode
  , emptyRegistry
  , registerInfo
  )
import MstgAst

-- ---------------------------------------------------------------------------
-- * Public product
-- ---------------------------------------------------------------------------

-- | Lowered atom: base-0 A32 words, cold info table, GOT slots.
-- 'atomGot' is dense over 'InfoId': callable ids hold the callee byte
-- offset; constructor ids and unlinked externals hold 0. 'atomRefuses'
-- carries non-fatal link notes (external slots left for the linker);
-- hard failures use @Left@.
data AtomProg = AtomProg
  { atomText :: ![Word32]
  , atomCold :: ![ColdInfoEntry]
  , atomGot :: ![Word32]
  , atomGotSites :: ![Int]
  , atomEntry :: !Word32
  , atomRefuses :: ![String]
  } deriving (Eq, Show)

-- | Patch every PC-relative GOT base materialization site (@MOVW r12@ +
-- @MOVT r12@ followed by @ADD r12, pc, r12@) in 'atomText' once the
-- constant PIE delta @gotDelta = gotBase - textBase@ is known. Because
-- @gotBase - textBase@ is invariant under any ASLR slide, the resulting
-- @.text@ word stream is 100% literal-pool-free and byte-identical
-- across link bases.
patchTextGotDelta :: Word32 -> AtomProg -> [Word32]
patchTextGotDelta = patchTextGotDeltaB3

-- | Checked GOT-delta patch: refuses a delta smaller than the patched
-- text (the legacy 'Word32' subtraction would wrap around and plant a
-- bogus GOT base into every @MOVW@\/@MOVT@ site), otherwise exactly
-- 'patchTextGotDelta'.
patchTextGotDeltaChecked :: Word32 -> AtomProg -> Either String [Word32]
patchTextGotDeltaChecked gotDelta prog
  | any underflows (atomGotSites prog) =
      Left "refuse-arm32: GOT delta underflows patched text size"
  | otherwise = Right (patchTextGotDeltaB3 gotDelta prog)
  where
    underflows pos = toInteger (4 * (pos + 4)) > toInteger gotDelta

-- | Lower a module, entering at the top-level binder named @entryName@.
lowerMstg :: MstgModule -> String -> Either String AtomProg
lowerMstg mod_ entryName =
  case findTopB3 (mstgItems mod_) entryName of
    Nothing -> Left ("refuse-arm32: entry `" ++ entryName ++ "' not found")
    Just _ -> runLower (lowerModule mod_ entryName) (initLS (conTable mod_))

-- ---------------------------------------------------------------------------
-- B3 O(N log N) lowering helpers.
-- ---------------------------------------------------------------------------
--
-- Note [B3 BcoV2 Arm32 Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The legacy paths above scan top-level binders once per lookup:
-- 'lowerMstg' filters every group for the entry name and 'findEntry'
-- filters every group per call, and 'patchTextGotDelta' probes a
-- 'Map.Map' of patch sites per text word.
--
-- The @B3@ entry points below keep exactly identical results while
-- replacing the scans with indexed single passes: 'topIndexB3'
-- indexes top-level binders once (first binder wins, like the legacy
-- filters), 'findTopB3'\/'findEntryB3' are one 'Map.Map' lookup each
-- with the same fail-closed messages, and 'patchTextGotDeltaB3'
-- probes a strict 'IntMap.IntMap' keyed by word position. The entry
-- lookup and GOT patch paths are rewired to the B3 helpers. No new
-- flags, no benchmark-name special-casing (INV-QUAL-006); output is
-- deterministic across runs and platforms. See Note [B3 BcoV2 Arm32
-- Perf].

-- | Single-pass top-level binder index: entry name to binding.
-- First binder wins, like the legacy 'findTop'\/'findEntry' filters.
topIndexB3 :: [MstgItem] -> Map.Map String MstgBind
topIndexB3 items = Map.fromListWith keepFirst
  [ (miName (binderIdent b), MstgBind b rhs)
  | MBindGroup _ binds <- items
  , MstgBind b rhs <- binds
  ]
  where
    -- 'Map.fromListWith' combines as @f later earlier@.
    keepFirst _later earlier = earlier

-- | Indexed entry lookup. Agrees with the legacy @findTop@ exactly.
findTopB3 :: [MstgItem] -> String -> Maybe (MstgIdent, MstgRhs)
findTopB3 items name = case Map.lookup name (topIndexB3 items) of
  Just (MstgBind b rhs) -> Just (binderIdent b, rhs)
  Nothing -> Nothing

-- | Indexed entry lookup in 'Lower'. Agrees with 'findEntry'
-- exactly, including the fail-closed message.
findEntryB3 :: [MstgItem] -> String -> Lower MstgIdent
findEntryB3 items name = case Map.lookup name (topIndexB3 items) of
  Just (MstgBind b _) -> return (binderIdent b)
  Nothing -> refuse ("entry `" ++ name ++ "' not found")

-- | Patch every PC-relative GOT base materialization site once the
-- constant PIE delta is known. Identical output to the legacy
-- 'patchTextGotDelta'; sites are probed in a strict 'IntMap.IntMap'
-- instead of a 'Map.Map'.
patchTextGotDeltaB3 :: Word32 -> AtomProg -> [Word32]
patchTextGotDeltaB3 gotDelta prog =
  let siteMap = IntMap.fromList
        [ pair
        | pos <- atomGotSites prog
        , let delta = gotDelta - fromIntegral (4 * (pos + 4))
              lo16 = fromIntegral (delta .&. 0xFFFF) :: Word16
              hi16 = fromIntegral ((delta `shiftR` 16) .&. 0xFFFF) :: Word16
              wLo = encodeWordOrErrB3 (IMovw regIp lo16)
              wHi = encodeWordOrErrB3 (IMovt regIp hi16)
        , pair <- [(pos, wLo), (pos + 1, wHi)]
        ]
  in [ IntMap.findWithDefault w idx siteMap
     | (idx, w) <- zip [0 ..] (atomText prog)
     ]
  where
    encodeWordOrErrB3 ins = case encodeInstr ins of
      Just (Just (EWord w)) -> w
      _ -> error "patchTextGotDelta: internal MOVW/MOVT encoding error"

-- | Constructor tag table: (namespace, name) -> tag.
conTable :: MstgModule -> Map (String, String) Integer
conTable mod_ = Map.fromList
  [ (conKey ident, tag)
  | MstgDataCon ident _ tag _ _ <- mstgDataCons mod_
  ]

conKey :: MstgIdent -> (String, String)
conKey ident = (miNamespace ident, miName ident)

-- ---------------------------------------------------------------------------
-- * Internal code model
-- ---------------------------------------------------------------------------

-- | Emitted units. 'AGotBase', 'AGotJump', 'ABranch' and 'ACall' are
-- position-dependent and resolved in 'finalize' once label positions and
-- the text length are known, keeping every 'AInstr' relocation-free.
data Atom
  = AInstr !Instr
  | ARaw !Word32
  | AGotMovw
  | AGotMovt
  | ABranch !Cond !String
  | ACall !String
  deriving (Eq, Show)

-- | Local binding: spilled frame slot (negative byte offset from r4)
-- or a code-only closure reference (callable, never materialized).
data Loc = Slot !Int | ClosureRef
  deriving (Eq, Show)

data Env = Env
  { envVars :: !(Map MstgIdent Loc)
  , envFuns :: !(Map MstgIdent String)
  } deriving (Eq, Show)

data LS = LS
  { lsAtoms :: ![Atom]
  , lsFresh :: !Int
  , lsNextInfo :: !Word32
  , lsReg :: !InfoRegistry
  , lsCold :: ![(InfoId, ColdInfoEntry)]
  , lsFun :: !(Map MstgIdent String)
  , lsFunInfo :: !(Map MstgIdent InfoId)
  , lsCodeOf :: !(Map InfoId String)
  , lsConInfo :: !(Map (String, String) InfoId)
  , lsConTag :: !(Map (String, String) Integer)
  , lsSlots :: !Int
  , lsNotes :: ![String]
  }

newtype Lower a = Lower { unLower :: LS -> Either String (a, LS) }

instance Functor Lower where
  fmap f m = Lower $ \s -> case unLower m s of
    Left e -> Left e
    Right (a, s') -> Right (f a, s')

instance Applicative Lower where
  pure a = Lower $ \s -> Right (a, s)
  mf <*> mx = Lower $ \s -> case unLower mf s of
    Left e -> Left e
    Right (f, s') -> case unLower mx s' of
      Left e -> Left e
      Right (x, s'') -> Right (f x, s'')

instance Monad Lower where
  m >>= k = Lower $ \s -> case unLower m s of
    Left e -> Left e
    Right (a, s') -> unLower (k a) s'

runLower :: Lower a -> LS -> Either String a
runLower m s = case unLower m s of
  Left e -> Left e
  Right (a, _) -> Right a

initLS :: Map (String, String) Integer -> LS
initLS tags = LS
  { lsAtoms = []
  , lsFresh = 0
  , lsNextInfo = 0
  , lsReg = emptyRegistry
  , lsCold = []
  , lsFun = Map.empty
  , lsFunInfo = Map.empty
  , lsCodeOf = Map.empty
  , lsConInfo = Map.empty
  , lsConTag = tags
  , lsSlots = 0
  , lsNotes = []
  }

refuse :: String -> Lower a
refuse reason = Lower $ \_ -> Left ("refuse-arm32: " ++ reason)

getLS :: Lower LS
getLS = Lower $ \s -> Right (s, s)

modLS :: (LS -> LS) -> Lower ()
modLS f = Lower $ \s -> Right ((), f s)

emit :: Atom -> Lower ()
emit a = modLS $ \s -> s { lsAtoms = a : lsAtoms s }

emitI :: Instr -> Lower ()
emitI = emit . AInstr

emitL :: String -> Lower ()
emitL = emitI . ILabel

emitB :: Cond -> String -> Lower ()
emitB c l = emit (ABranch c l)

emitC :: String -> Lower ()
emitC = emit . ACall

emitMat :: Gpr -> Word32 -> Lower ()
emitMat d w = mapM_ emitI (matConst d w)

fresh :: String -> Lower String
fresh prefix = do
  s <- getLS
  modLS $ \st -> st { lsFresh = lsFresh st + 1 }
  return (prefix ++ show (lsFresh s))

note :: String -> Lower ()
note n = modLS $ \s -> s { lsNotes = n : lsNotes s }

trapLab :: String
trapLab = ".trap"

g0, g1, g2, g3, g7 :: Gpr
g0 = Gpr 0
g1 = Gpr 1
g2 = Gpr 2
g3 = Gpr 3
g7 = Gpr 7

svcWord :: Word32
svcWord = 0xEF000000

-- | Allocate a fresh 'InfoId' with its cold entry.
allocInfo :: ClosureKind -> Int -> Lower InfoId
allocInfo kind arity = do
  s <- getLS
  let iid = lsNextInfo s
      entry = ColdInfoEntry
        { iePtrBitmap = 0
        , ieNonPtrWords = fromIntegral arity
        , iePtrWords = 0
        , ieSrtOffset = 0
        , ieCostCenterId = 0
        , ieClosureKind = kind
        , ieArity = fromIntegral arity
        }
  case registerInfo iid entry (lsReg s) of
    Left e -> refuse ("registerInfo failed: " ++ e)
    Right reg' -> do
      modLS $ \st -> st
        { lsNextInfo = iid + 1
        , lsReg = reg'
        , lsCold = (iid, entry) : lsCold st
        }
      return iid

-- | 'InfoId' for a data constructor (allocated once, reused).
conInfo :: MstgIdent -> Int -> Lower InfoId
conInfo con nfields = do
  s <- getLS
  case Map.lookup (conKey con) (lsConInfo s) of
    Just iid -> return iid
    Nothing -> do
      iid <- allocInfo KindCon nfields
      modLS $ \st -> st
        { lsConInfo = Map.insert (conKey con) iid (lsConInfo st) }
      return iid

conTagOf :: MstgIdent -> Lower Integer
conTagOf con = do
  s <- getLS
  case Map.lookup (conKey con) (lsConTag s) of
    Just tag -> return tag
    Nothing -> refuse ("unknown data constructor `" ++ miName con ++ "'")

-- ---------------------------------------------------------------------------
-- * Module lowering
-- ---------------------------------------------------------------------------

lowerModule :: MstgModule -> String -> Lower AtomProg
lowerModule mod_ entryName = do
  preRegister (mstgItems mod_)
  entryIdent <- findEntry (mstgItems mod_) entryName
  entryLab <- requireFun entryIdent
  emitL "_start"
  emitI (IMov False C_AL regSp (OpReg regSpC))
  emitI (ISub False C_AL regSp regSp (OpImm 4096))
  emitI (IMov False C_AL regHp (OpReg regSp))
  emitI (ISub False C_AL regHp regHp (OpImm 262144))
  emitC entryLab
  emitPrint
  emitI (IMov False C_AL g0 (OpImm 0))
  emitI (IMov False C_AL g7 (OpImm 1))
  emit (ARaw svcWord)
  lowerBinders (mstgItems mod_)
  emitL trapLab
  emitI (IMov False C_AL g0 (OpImm 1))
  emitI (IMov False C_AL g7 (OpImm 1))
  emit (ARaw svcWord)
  finalize entryLab

-- | Print r0 as unsigned decimal via sys_write, clobbering r0-r4.
emitPrint :: Lower ()
emitPrint = do
  emitI (ISub False C_AL regSp regSp (OpImm 32))
  emitI (IAdd False C_AL g3 regSp (OpImm 32))
  emitI (IMov False C_AL g1 (OpImm 10))
  loop <- fresh "P"
  emitL loop
  emitI (IUdiv C_AL g2 g0 g1)
  emitI (IMls C_AL regBase g2 g1 g0)
  emitI (IAdd False C_AL regBase regBase (OpImm 48))
  emitI (ISub False C_AL g3 g3 (OpImm 1))
  emitI (IStr MW_Byte C_AL regBase (MemAddr g3 0 MW_Byte))
  emitI (IMov False C_AL g0 (OpReg g2))
  emitI (ICmp C_AL g2 (OpImm 0))
  emitB C_NE loop
  emitI (IAdd False C_AL g2 regSp (OpImm 32))
  emitI (ISub False C_AL g2 g2 (OpReg g3))
  emitI (IMov False C_AL g1 (OpReg g3))
  emitI (IMov False C_AL g0 (OpImm 1))
  emitI (IMov False C_AL g7 (OpImm 4))
  emit (ARaw svcWord)

-- | Register every top-level binder before compiling bodies.
preRegister :: [MstgItem] -> Lower ()
preRegister [] = return ()
preRegister (MBindGroup _ binds : rest) = do
  mapM_ preBind binds
  preRegister rest
preRegister (_ : rest) = preRegister rest

preBind :: MstgBind -> Lower ()
preBind (MstgBind binder rhs) = do
  lab <- fresh "F"
  iid <- allocInfo (rhsKind rhs) (rhsArity rhs)
  modLS $ \s -> s
    { lsFun = Map.insert (binderIdent binder) lab (lsFun s)
    , lsFunInfo = Map.insert (binderIdent binder) iid (lsFunInfo s)
    , lsCodeOf = Map.insert iid lab (lsCodeOf s)
    }

rhsKind :: MstgRhs -> ClosureKind
rhsKind rhs = case rhs of
  MClosure {} -> KindFun
  MConRhs {} -> KindCon
  MThunk _ -> KindThunk
  MSingleEntry _ -> KindFun
  MSelector {} -> KindCon

rhsArity :: MstgRhs -> Int
rhsArity rhs = case rhs of
  MClosure _ _ _ args _ _ _ -> length args
  MConRhs _ _ args _ -> length args
  MThunk _ -> 1
  MSingleEntry _ -> 0
  MSelector {} -> 1

findEntry :: [MstgItem] -> String -> Lower MstgIdent
findEntry = findEntryB3

requireFun :: MstgIdent -> Lower String
requireFun ident = do
  s <- getLS
  case Map.lookup ident (lsFun s) of
    Just lab -> return lab
    Nothing -> refuse ("unbound function `" ++ miName ident ++ "'")

lowerBinders :: [MstgItem] -> Lower ()
lowerBinders [] = return ()
lowerBinders (MBindGroup _ binds : rest) = do
  mapM_ lowerTopBind binds
  lowerBinders rest
lowerBinders (_ : rest) = lowerBinders rest

lowerTopBind :: MstgBind -> Lower ()
lowerTopBind (MstgBind binder rhs) = do
  lab <- requireFun (binderIdent binder)
  emitL lab
  emitI (IMov False C_AL regBase (OpReg regSp))
  modLS $ \s -> s { lsSlots = 0 }
  let base = baseEnv (Map.singleton (binderIdent binder) lab)
  case rhs of
    MClosure _ _ free args body _ _ -> do
      checkFree free
      checkArity (length args)
      env <- spillArgs base args
      lowerExpr env body g0 True
    _ -> lowerRhsVal base False rhs g0
  emitI (IMov False C_AL regSp (OpReg regBase))
  emitI (IBxReg regLr)

checkFree :: [MstgIdent] -> Lower ()
checkFree [] = return ()
checkFree free = refuse
  ("closure captures " ++ show (length free) ++ " free vars; needs lambda-lifting")

checkArity :: Int -> Lower ()
checkArity n =
  if n <= 4
    then return ()
    else refuse ("arity " ++ show n ++ " exceeds 4-register atom bound")

-- ---------------------------------------------------------------------------
-- * Environments and slots
-- ---------------------------------------------------------------------------

baseEnv :: Map MstgIdent String -> Env
baseEnv funs = Env Map.empty funs

allocSlot :: Env -> MstgIdent -> Lower Env
allocSlot env ident = do
  s <- getLS
  let n = lsSlots s + 1
  if n > 1024
    then refuse "frame exceeds 1024-slot atom bound"
    else do
      modLS $ \st -> st { lsSlots = n }
      return env { envVars = Map.insert ident (Slot (-4 * n)) (envVars env) }

spillArgs :: Env -> [MstgBinder] -> Lower Env
spillArgs env binders = go env binders 0
  where
    go acc [] _ = return acc
    go acc (b : bs) i = do
      acc' <- allocSlot acc (binderIdent b)
      off <- lookupVar acc' (binderIdent b)
      emitI (IStr MW_Word C_AL (Gpr i) (MemAddr regBase off MW_Word))
      go acc' bs (i + 1)

lookupVar :: Env -> MstgIdent -> Lower Int
lookupVar env ident =
  case Map.lookup ident (envVars env) of
    Just (Slot off) -> return off
    Just ClosureRef ->
      refuse ("first-class closure value `" ++ miName ident ++ "' unsupported (call it directly)")
    Nothing -> refuse ("unbound variable `" ++ miName ident ++ "'")

-- ---------------------------------------------------------------------------
-- * Arguments and literals
-- ---------------------------------------------------------------------------

loadArg :: Env -> MstgArg -> Gpr -> Lower ()
loadArg env arg dst = case arg of
  MVarArg ident -> do
    off <- lookupVar env ident
    emitI (ILdr MW_Word C_AL dst (MemAddr regBase off MW_Word))
  MLitArg lit -> do
    w <- litWord lit
    emitMat dst w

loadArgs :: Env -> [MstgArg] -> Lower ()
loadArgs env args = do
  checkArity (length args)
  go args 0
  where
    go [] _ = return ()
    go (a : as) i = loadArg env a (Gpr i) >> go as (i + 1)

litWord :: MstgLit -> Lower Word32
litWord lit = case lit of
  NumberLit _ s -> parseNum s
  CharLit s -> case s of
    [c] -> return (fromIntegral (ord c))
    _ -> refuse "multi-char CharLit"
  NullAddrLit -> return 0
  RubbishLit _ -> return 0
  StringLit _ -> refuse "StringLit needs .rodata (no string payloads in atoms)"
  LabelLit _ _ -> refuse "LabelLit needs .rodata (no string payloads in atoms)"
  FloatBits _ -> refuse "FloatBits unsupported in this slice"
  DoubleBits _ -> refuse "DoubleBits unsupported in this slice"

parseNum :: String -> Lower Word32
parseNum s = case reads s :: [(Integer, String)] of
  [(n, "")] ->
    if n >= -2147483648 && n <= 4294967295
      then return (fromIntegral n)
      else refuse ("literal out of 32-bit range: " ++ s)
  _ -> refuse ("unparseable numeric literal: " ++ s)

-- ---------------------------------------------------------------------------
-- * Primops
-- ---------------------------------------------------------------------------

data PrimKind = PAdd | PSub | PMul | PEq | PNe | PLt | PLe | PGt | PGe | PNeg
  deriving (Eq, Show)

primKind :: String -> Maybe PrimKind
primKind name = case name of
  "+#" -> Just PAdd
  "plusInt#" -> Just PAdd
  "-#" -> Just PSub
  "subInt#" -> Just PSub
  "*#" -> Just PMul
  "mulInt#" -> Just PMul
  "==#" -> Just PEq
  "eqInt#" -> Just PEq
  "/=#" -> Just PNe
  "neInt#" -> Just PNe
  "<#" -> Just PLt
  "ltInt#" -> Just PLt
  "<=#" -> Just PLe
  "leInt#" -> Just PLe
  ">#" -> Just PGt
  "gtInt#" -> Just PGt
  ">=#" -> Just PGe
  "geInt#" -> Just PGe
  "negateInt#" -> Just PNeg
  _ -> Nothing

cmpCond :: PrimKind -> Cond
cmpCond PEq = C_EQ
cmpCond PNe = C_NE
cmpCond PLt = C_LT
cmpCond PLe = C_LE
cmpCond PGt = C_GT
cmpCond PGe = C_GE
cmpCond _ = C_AL

lowerPrim :: Env -> String -> [MstgArg] -> Gpr -> Lower ()
lowerPrim env name args dst = case primKind name of
  Nothing -> refuse ("unknown primop `" ++ name ++ "'")
  Just PNeg -> case args of
    [a] -> do
      loadArg env a g1
      emitI (IRsb False C_AL g1 g1 (OpImm 0))
      moveTo dst g1
    _ -> refuse "negateInt# takes exactly 1 argument"
  Just kind -> case args of
    [a, b] -> do
      loadArg env a g1
      loadArg env b g2
      case kind of
        PAdd -> emitI (IAdd False C_AL g1 g1 (OpReg g2)) >> moveTo dst g1
        PSub -> emitI (ISub False C_AL g1 g1 (OpReg g2)) >> moveTo dst g1
        PMul -> emitI (IMul False C_AL g1 g1 g2) >> moveTo dst g1
        _ -> do
          emitI (ICmp C_AL g1 (OpReg g2))
          emitI (IMov False C_AL dst (OpImm 0))
          emitI (IMov False (cmpCond kind) dst (OpImm 1))
    _ -> refuse ("primop `" ++ name ++ "' takes exactly 2 arguments")

moveTo :: Gpr -> Gpr -> Lower ()
moveTo dst src =
  if dst == src
    then return ()
    else emitI (IMov False C_AL dst (OpReg src))

-- ---------------------------------------------------------------------------
-- * Calls
-- ---------------------------------------------------------------------------

-- | Resolve a callee to a local/self label or a Post-TNTC GOT slot
-- (cross-top-level or external).
resolveCall :: Env -> MstgIdent -> Lower (Either String InfoId)
resolveCall env fun =
  case Map.lookup fun (envFuns env) of
    Just lab -> return (Left lab)
    Nothing -> do
      s <- getLS
      case Map.lookup fun (lsFunInfo s) of
        Just iid -> return (Right iid)
        Nothing -> do
          iid <- allocInfo KindFun 0
          note ("external GOT slot " ++ show iid ++ " for `"
            ++ miName fun ++ "' left as 0; link provides R_ARM_RELATIVE target")
          return (Right iid)

emitGotBase :: Lower ()
emitGotBase = do
  emit AGotMovw
  emit AGotMovt
  emitI (IAdd False C_AL regIp regPc (OpReg regIp))

saveRegs :: Lower ()
saveRegs = do
  emitI (ISub False C_AL regSp regSp (OpImm 8))
  emitI (IStr MW_Word C_AL regLr (MemAddr regSp 4 MW_Word))
  emitI (IStr MW_Word C_AL regBase (MemAddr regSp 0 MW_Word))

restoreRegs :: Lower ()
restoreRegs = do
  emitI (ILdr MW_Word C_AL regBase (MemAddr regSp 0 MW_Word))
  emitI (ILdr MW_Word C_AL regLr (MemAddr regSp 4 MW_Word))
  emitI (IAdd False C_AL regSp regSp (OpImm 8))

lowerCall :: Env -> MstgIdent -> [MstgArg] -> Gpr -> Bool -> Lower ()
lowerCall env fun args dst isTail = do
  loadArgs env args
  tgt <- resolveCall env fun
  case (tgt, isTail) of
    (Left lab, True) -> emitB C_AL lab
    (Left lab, False) -> do
      saveRegs
      emitC lab
      restoreRegs
      moveTo dst g0
    (Right iid, True) -> do
      emitGotSlotLoad iid
      emitI (IBxReg regIp)
    (Right iid, False) -> do
      saveRegs
      emitGotSlotLoad iid
      emitI (IBlxReg regIp)
      restoreRegs
      moveTo dst g0
  where
    emitGotSlotLoad iid = do
      let off = fromIntegral (iid * 4) :: Int
      if off < 0 || off > 4095
        then refuse "GOT slot out of 12-bit atom bound"
        else do
          emitGotBase
          emitI (ILdr MW_Word C_AL regIp (MemAddr regIp off MW_Word))

-- ---------------------------------------------------------------------------
-- * Heap objects
-- ---------------------------------------------------------------------------

-- | Reserve @nwords@ heap words; object base arrives in r1.
reserveObj :: Int -> Lower ()
reserveObj nwords = do
  if nwords > 64
    then refuse "object exceeds 64-word atom bound"
    else do
      emitI (IMov False C_AL g1 (OpReg regHp))
      emitI (IAdd False C_AL regHp regHp (OpImm (fromIntegral (4 * nwords))))
      emitI (ICmp C_AL regHp (OpReg regBase))
      emitB C_HI trapLab

storeHeader :: Word32 -> Lower ()
storeHeader hdr = do
  emitMat regIp hdr
  emitI (IStr MW_Word C_AL regIp (MemAddr g1 0 MW_Word))

-- | Simplified 32-bit header: @(conTag << 8) | kind@, the low 32 bits
-- of the canonical 64-bit closure header. The 16-bit tag occupies
-- bits 8..23 so @UBFX(8,16)@ dispatch recovers it exactly; the
-- @InfoId@ lives in the cold table and @__ghc_entry_got@ slot index,
-- never in the object header (any nonzero bits at 16..31 would
-- corrupt tag dispatch).
packHeader32 :: InfoId -> Integer -> Word32 -> Word32
packHeader32 _iid tag kindByte =
  (fromIntegral tag `shiftL` 8) .|. kindByte

allocCon :: Env -> Bool -> MstgIdent -> [MstgArg] -> Gpr -> Lower ()
allocCon env upd con args dst = do
  checkArity (length args)
  tag <- conTagOf con
  if tag < 0 || tag > 0xFFFF
    then refuse "constructor tag exceeds 16-bit atom bound"
    else do
      iid <- conInfo con (length args)
      let kindByte = fromIntegral (closureKindCode KindCon)
            .|. (if upd then 0x08 else 0x00 :: Word32)
      reserveObj (1 + length args)
      storeHeader (packHeader32 iid tag kindByte)
      storeFields env args 1
      moveTo dst g1

storeFields :: Env -> [MstgArg] -> Int -> Lower ()
storeFields _ [] _ = return ()
storeFields env (a : as) i = do
  loadArg env a g2
  emitI (IStr MW_Word C_AL g2 (MemAddr g1 (4 * i) MW_Word))
  storeFields env as (i + 1)

-- | Strict thunk: evaluate now, record 'KindThunk' in the header.
allocThunk :: Env -> Bool -> MstgExpr -> Gpr -> Lower ()
allocThunk env upd body dst = do
  iid <- allocInfo KindThunk 1
  let kindByte = fromIntegral (closureKindCode KindThunk)
        .|. (if upd then 0x08 else 0x00 :: Word32)
  reserveObj 2
  storeHeader (packHeader32 iid 0 kindByte)
  lowerExpr env body g2 False
  emitI (IStr MW_Word C_AL g2 (MemAddr g1 4 MW_Word))
  moveTo dst g1

loadField :: Env -> MstgArg -> Int -> Gpr -> Lower ()
loadField env scrut n dst = do
  if n < 0 || n > 64
    then refuse "selector index out of atom bound"
    else do
      loadArg env scrut g0
      let off = 4 * (n + 1)
          (prefix, addr) = amodeMem MW_Word g0 off
      mapM_ emitI prefix
      emitI (ILdr MW_Word C_AL dst addr)

-- ---------------------------------------------------------------------------
-- * Expressions
-- ---------------------------------------------------------------------------

-- | Result-register ABI errors: only r0-r3 may receive expression
-- results. The frame base (r4), the Haskell stack (r5) and the heap
-- pointer (r6) keep live state across calls, and ip\/lr\/sp\/pc are
-- reserved; directing a result at any of them clobbers that state.
-- Every 'lowerExpr' root passes r0-r3, so a clean lowering reports no
-- errors; the guard pins the invariant against future call-site edits.
atomDstErrors :: Gpr -> [String]
atomDstErrors dst
  | dst == g0 || dst == g1 || dst == g2 || dst == g3 = []
  | otherwise =
      [ "result register r" ++ show (gprNum dst)
        ++ " clobbers frame/ABI state (want r0-r3)"
      ]

lowerExpr :: Env -> MstgExpr -> Gpr -> Bool -> Lower ()
lowerExpr env expr dst isTail
  | null (atomDstErrors dst) = lowerExprBody env expr dst isTail
  | otherwise = refuse ("result register r" ++ show (gprNum dst) ++ " clobbers frame/ABI state (want r0-r3)")

lowerExprBody :: Env -> MstgExpr -> Gpr -> Bool -> Lower ()
lowerExprBody env expr dst isTail = case expr of
  MApp fun args -> lowerCall env fun args dst isTail
  MVar ident -> do
    off <- lookupVar env ident
    emitI (ILdr MW_Word C_AL dst (MemAddr regBase off MW_Word))
  MLit lit -> do
    w <- litWord lit
    emitMat dst w
  MCon con args -> allocCon env False con args dst
  MOp op args _ _ -> case op of
    MPrimOp name -> lowerPrim env name args dst
    MPrimCall _ _ -> refuse "MPrimCall unsupported (no native boundary in atoms)"
    MForeignDynamic _ _ -> refuse "MForeignDynamic unsupported (no FFI in atoms)"
    MForeignStatic _ _ _ _ -> refuse "MForeignStatic unsupported (no FFI in atoms)"
  MCase scrut bndr altTy alts -> lowerCase env scrut bndr altTy alts dst isTail
  MLet rec binds body -> lowerLet env rec binds body dst isTail
  MLetNoEscape rec binds body -> lowerLet env rec binds body dst isTail
  MTick _ body -> lowerExpr env body dst isTail
  MDirectCall fun args _ -> lowerCall env fun args dst isTail
  MPureRecCall fun args depth _ -> do
    if depth < 1 || depth > maxPureRecDepth
      then refuse "MPureRecCall depth outside 1..64"
      else lowerCall env fun args dst True
  MUnboxedReturn _ args -> do
    loadArgs env args
    if isTail
      then do
        emitI (IMov False C_AL regSp (OpReg regBase))
        emitI (IBxReg regLr)
      else return ()
  MAllocCon mode con args -> do
    allocCon env False con args dst
    case mode of
      InitPlain -> return ()
      _ -> emitI IDmb
  MAllocSelector n _ scrut -> loadField env scrut n dst
  MSpeculativeEval _ fast _ -> lowerExpr env fast dst isTail
  MRegionVirtualCon con args -> allocCon env False con args dst
  MTmcLoop {} -> refuse "MTmcLoop needs destination-passing codegen (unsupported)"
  MManagedSlice _ _ _ -> refuse "MManagedSlice unsupported (no managed slices in atoms)"
  MSimdCountedLoop {} -> refuse "MSimdCountedLoop unsupported (no SIMD in atoms)"
  MMakeHaskellWeak {} -> refuse "MMakeHaskellWeak unsupported (no weak refs in atoms)"
  MChargeBytes _ body -> lowerExpr env body dst isTail

lowerLet :: Env -> Bool -> [MstgBind] -> MstgExpr -> Gpr -> Bool -> Lower ()
lowerLet env _ [] body dst isTail = lowerExpr env body dst isTail
lowerLet env rec (b : bs) body dst isTail = do
  env' <- lowerBind env rec b
  lowerLet env' rec bs body dst isTail

lowerBind :: Env -> Bool -> MstgBind -> Lower Env
lowerBind env _ (MstgBind binder rhs@(MClosure {})) =
  lowerClosureBind env binder rhs
lowerBind env rec (MstgBind binder rhs) = do
  env' <- allocSlot env (binderIdent binder)
  off <- lookupVar env' (binderIdent binder)
  lowerRhsVal env' rec rhs g0
  emitI (IStr MW_Word C_AL g0 (MemAddr regBase off MW_Word))
  return env'

-- | Closure bindings emit a jumped-over code block and register the
-- binder as callable; no value is materialized (first-class use is a
-- fail-closed 'ClosureRef').
lowerClosureBind :: Env -> MstgBinder -> MstgRhs -> Lower Env
lowerClosureBind env binder rhs = case rhs of
  MClosure _ _ free args body _ _ -> do
    checkFree free
    checkArity (length args)
    lab <- fresh "F"
    let envF = env
          { envFuns = Map.insert (binderIdent binder) lab (envFuns env)
          , envVars = Map.insert (binderIdent binder) ClosureRef (envVars env)
          }
    after <- fresh "A"
    emitB C_AL after
    emitL lab
    envArgs <- spillArgs envF args
    lowerExpr envArgs body g0 True
    emitI (IBxReg regLr)
    emitL after
    return envF
  _ -> refuse "lowerClosureBind on non-closure (internal)"

lowerRhsVal :: Env -> Bool -> MstgRhs -> Gpr -> Lower ()
lowerRhsVal env rec rhs dst = case rhs of
  MClosure {} -> refuse "unexpected nested closure (internal)"
  MConRhs _ con args _ -> allocCon env rec con args dst
  MThunk body -> allocThunk env rec body dst
  MSingleEntry body -> lowerExpr env body dst False
  MSelector n _ scrut -> loadField env scrut n dst

-- ---------------------------------------------------------------------------
-- * Case expressions
-- ---------------------------------------------------------------------------

lowerCase
  :: Env -> MstgExpr -> MstgBinder -> MstgAltType -> [MstgAlt] -> Gpr -> Bool -> Lower ()
lowerCase env scrut bndr altTy alts dst isTail = case altTy of
  MPrimAlt _ -> do
    lowerExpr env scrut g0 False
    envS <- bindScrut env bndr
    join <- fresh "J"
    targets <- dispatchPrim alts
    endAlts envS alts dst isTail join targets True
  MAlgAlt _ -> do
    lowerExpr env scrut g0 False
    envS <- bindScrut env bndr
    emitI (ILdr MW_Word C_AL g1 (MemAddr g0 0 MW_Word))
    emitI (IUbfx C_AL g1 g1 8 16)
    join <- fresh "J"
    targets <- dispatchAlg alts
    endAlts envS alts dst isTail join targets False
  MMultiAlt _ -> lowerSingleDefault env scrut bndr alts dst isTail True
  MPolyAlt -> lowerSingleDefault env scrut bndr alts dst isTail False

-- | Dispatch targets: value-alt labels in source order plus an optional
-- default label. The default must come last.
type Targets = ([String], Maybe String)

dispatchPrim :: [MstgAlt] -> Lower Targets
dispatchPrim = go Nothing
  where
    go def [] = return ([], def)
    go def (MstgAlt con _ _ : alts) = case con of
      MDefaultAlt -> case def of
        Just _ -> refuse "multiple default alternatives"
        Nothing -> case alts of
          [] -> do
            lab <- fresh "D"
            return ([], Just lab)
          _ -> refuse "default alternative must come last"
      MLitAlt lit -> case def of
        Just _ -> refuse "alternative after default"
        Nothing -> do
          w <- litWord lit
          lab <- fresh "A"
          emitMat regIp w
          emitI (ICmp C_AL g0 (OpReg regIp))
          emitB C_EQ lab
          (labs, def') <- go Nothing alts
          return (lab : labs, def')
      MDataAlt _ -> refuse "data alternative in primitive case"

dispatchAlg :: [MstgAlt] -> Lower Targets
dispatchAlg = go Nothing
  where
    go def [] = return ([], def)
    go def (MstgAlt con _ _ : alts) = case con of
      MDefaultAlt -> case def of
        Just _ -> refuse "multiple default alternatives"
        Nothing -> case alts of
          [] -> do
            lab <- fresh "D"
            return ([], Just lab)
          _ -> refuse "default alternative must come last"
      MLitAlt _ -> refuse "literal alternative in algebraic case"
      MDataAlt ident -> case def of
        Just _ -> refuse "alternative after default"
        Nothing -> do
          tag <- conTagOf ident
          if tag < 0 || tag > 0xFFFF
            then refuse "constructor tag exceeds 16-bit atom bound"
            else do
              lab <- fresh "A"
              emitMat g2 (fromIntegral tag)
              emitI (ICmp C_AL g1 (OpReg g2))
              emitB C_EQ lab
              (labs, def') <- go Nothing alts
              return (lab : labs, def')

bindScrut :: Env -> MstgBinder -> Lower Env
bindScrut env bndr = do
  env' <- allocSlot env (binderIdent bndr)
  off <- lookupVar env' (binderIdent bndr)
  emitI (IStr MW_Word C_AL g0 (MemAddr regBase off MW_Word))
  return env'

-- | Emit alternative bodies under the exact labels minted by dispatch.
endAlts :: Env -> [MstgAlt] -> Gpr -> Bool -> String -> Targets -> Bool -> Lower ()
endAlts env alts dst isTail join (valLabs, defLab) isPrim = do
  case defLab of
    Just def -> emitB C_AL def
    Nothing -> emitB C_AL join
  go alts valLabs
  emitL join
  where
    go [] [] = return ()
    go [] (_ : _) = refuse "extra alternative label (internal)"
    go (MstgAlt con binders rhs : rest) labs = case con of
      MDefaultAlt -> case defLab of
        Nothing -> refuse "default without label (internal)"
        Just def -> do
          emitL def
          env' <- bindAlt env binders isPrim
          lowerExpr env' rhs dst isTail
          emitB C_AL join
          go rest labs
      _ -> case labs of
        [] -> refuse "alternative/label mismatch (internal)"
        (lab : labs') -> do
          emitL lab
          env' <- bindAlt env binders isPrim
          lowerExpr env' rhs dst isTail
          emitB C_AL join
          go rest labs'

-- | Bind alternative binders: prim-case binders alias the scrutinee in
-- r0; algebraic fields load from @[r0, #4*(i+1)]@ with an explicit index.
bindAlt :: Env -> [MstgBinder] -> Bool -> Lower Env
bindAlt env binders isPrim = go env binders 0
  where
    go acc [] _ = return acc
    go acc (b : bs) f = do
      acc' <- allocSlot acc (binderIdent b)
      off <- lookupVar acc' (binderIdent b)
      if isPrim
        then emitI (IStr MW_Word C_AL g0 (MemAddr regBase off MW_Word))
        else do
          emitI (ILdr MW_Word C_AL g2 (MemAddr g0 (4 * (f + 1)) MW_Word))
          emitI (IStr MW_Word C_AL g2 (MemAddr regBase off MW_Word))
      go acc' bs (f + 1)

-- | Single-default cases (multi-return lanes and poly): no dispatch.
lowerSingleDefault
  :: Env -> MstgExpr -> MstgBinder -> [MstgAlt] -> Gpr -> Bool -> Bool -> Lower ()
lowerSingleDefault env scrut bndr alts dst isTail isMulti = do
  lowerExpr env scrut g0 False
  envS <- bindScrut env bndr
  case alts of
    [MstgAlt MDefaultAlt binders rhs] -> do
      env' <- bindLanes envS binders isMulti
      lowerExpr env' rhs dst isTail
    _ -> refuse "multi/poly case needs exactly one default alternative"

bindLanes :: Env -> [MstgBinder] -> Bool -> Lower Env
bindLanes env binders isMulti = go env binders 0
  where
    go acc [] _ = return acc
    go acc (b : bs) i = do
      acc' <- allocSlot acc (binderIdent b)
      off <- lookupVar acc' (binderIdent b)
      if isMulti
        then
          if i > 3
            then refuse "multi-return arity exceeds r0-r3"
            else do
              emitI (IStr MW_Word C_AL (Gpr i) (MemAddr regBase off MW_Word))
              go acc' bs (i + 1)
        else do
          emitI (IStr MW_Word C_AL g0 (MemAddr regBase off MW_Word))
          go acc' bs (i + 1)

-- ---------------------------------------------------------------------------
-- * Finalize: resolve labels, encode words
-- ---------------------------------------------------------------------------

atomSize :: Atom -> Int
atomSize (AInstr (ILabel _)) = 0
atomSize (AInstr (IComment _)) = 0
atomSize (AInstr (IDirective _)) = 0
atomSize _ = 1

finalize :: String -> Lower AtomProg
finalize entryLab = do
  s <- getLS
  let atoms = reverse (lsAtoms s)
  labels <- collectAtoms atoms 0 Map.empty
  let sites = collectGotSites atoms 0
  words_ <- encodeAtoms atoms labels 0 (wordCount atoms)
  let n = fromIntegral (lsNextInfo s) :: Int
      cold = map snd (sortBy (comparing fst) (lsCold s))
      got = [ maybe 0 (\lab -> wordOff labels lab) (Map.lookup i (lsCodeOf s))
            | i <- map fromIntegral [0 .. n - 1] ]
  entryOff <- case Map.lookup entryLab labels of
    Just w -> return (fromIntegral w * 4)
    Nothing -> refuse "entry label missing (internal)"
  return AtomProg
    { atomText = words_
    , atomCold = cold
    , atomGot = got
    , atomGotSites = sites
    , atomEntry = entryOff
    , atomRefuses = reverse (lsNotes s)
    }
  where
    wordOff labels lab = case Map.lookup lab labels of
      Just w -> fromIntegral w * 4
      Nothing -> 0
    collectGotSites [] _ = []
    collectGotSites (AGotMovw : rest) pos = pos : collectGotSites rest (pos + 1)
    collectGotSites (a : rest) pos = collectGotSites rest (pos + atomSize a)

wordCount :: [Atom] -> Int
wordCount = sum . map atomSize

collectAtoms :: [Atom] -> Int -> Map String Int -> Lower (Map String Int)
collectAtoms [] _ acc = return acc
collectAtoms (AInstr (ILabel l) : rest) pos acc =
  if Map.member l acc
    then refuse ("duplicate label `" ++ l ++ "' (internal)")
    else collectAtoms rest pos (Map.insert l pos acc)
collectAtoms (a : rest) pos acc = collectAtoms rest (pos + atomSize a) acc

encodeAtoms :: [Atom] -> Map String Int -> Int -> Int -> Lower [Word32]
encodeAtoms [] _ _ _ = return []
encodeAtoms (a : rest) labels pos total = do
  w <- encodeAtom a labels pos total
  ws <- encodeAtoms rest labels (pos + atomSize a) total
  case w of
    Nothing -> return ws
    Just word -> return (word : ws)

encodeAtom :: Atom -> Map String Int -> Int -> Int -> Lower (Maybe Word32)
encodeAtom atom labels pos _total = case atom of
  AInstr (ILabel _) -> return Nothing
  AInstr (IComment _) -> return Nothing
  AInstr (IDirective _) -> return Nothing
  AInstr i -> case encodeInstr i of
    Just (Just (EWord w)) -> return (Just w)
    Just (Just (EReloc {})) -> refuse "relocation in atom (linker symbols forbidden)"
    Just Nothing -> refuse "meta instruction leaked into atom stream (internal)"
    Nothing -> refuse "unencodable instruction in atom stream"
  ARaw w -> return (Just w)
  AGotMovw -> case encodeInstr (IMovw regIp 0) of
    Just (Just (EWord w)) -> return (Just w)
    _ -> refuse "MOVW encoding failed (internal)"
  AGotMovt -> case encodeInstr (IMovt regIp 0) of
    Just (Just (EWord w)) -> return (Just w)
    _ -> refuse "MOVT encoding failed (internal)"
  ABranch c lab -> do
    tgt <- lookupLabel labels lab
    let rel = tgt - (pos + 2)
    if rel < -8388608 || rel > 8388607
      then refuse "branch out of range (internal)"
      else return (Just (fromIntegral (condCode c) `shiftL` 28 .|. 0x0A000000 .|. (fromIntegral rel .&. 0x00FFFFFF)))
  ACall lab -> do
    tgt <- lookupLabel labels lab
    let rel = tgt - (pos + 2)
    if rel < -8388608 || rel > 8388607
      then refuse "call out of range (internal)"
      else return (Just (0xEB000000 .|. (fromIntegral rel .&. 0x00FFFFFF)))

lookupLabel :: Map String Int -> String -> Lower Int
lookupLabel labels lab =
  case Map.lookup lab labels of
    Just w -> return w
    Nothing -> refuse ("unknown label `" ++ lab ++ "' (internal)")

