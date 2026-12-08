-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | BCOv2 versioned multi-module symbolic bundle with content addressing.
--
-- A 'SymbolicBundle' is a closed set of verified 'BcoV2Module'
-- artifacts plus the isolated 'ForeignAdapter' callback table derived
-- from their foreign sites. 'linkBundle' checks versions, profiles,
-- structural validity (via 'validateModule'), export uniqueness, and
-- cross-module import resolution with exact 'ArityInfo' matching, and
-- produces a 'LinkedBundle' carrying:
--
-- * per-function 'Hash256' addresses computed with the shared
--   'MstgCasHasher' hash API ('hashRaw' over explicitly framed
--   canonical bytes; SHA-256 comes from the OS cryptographic library
--   through that module -- never hand-rolled here);
-- * per-module and whole-bundle digests;
-- * the symbol table backing the interpreter's cross-module resolver.
--
-- Address framing is bundle-address canonicalization, not the wire
-- codec (owned elsewhere): field order is fixed, lengths prefix every
-- variable vector, and integers use fixed big-endian widths, so equal
-- artifacts always hash equal. Source/debug entries ('modDebug',
-- 'BreakInfo') are excluded from addressing -- they identify
-- occurrences, not semantics -- while liveness maps are included
-- because they fix GC behavior (GIP 3.6).
module BcoV2Bundle
  ( -- * Bundle versions and versions
    bundleVersionMajor
  , bundleVersionMinor
  , bundleMagic
    -- * Symbolic bundles
  , SymbolicBundle (..)
  , mkBundle
    -- * Content addressing (MstgCasHasher API)
  , functionAddr
  , moduleAddr
  , bundleDigest
  , addrHex
    -- * Linking
  , LinkError (..)
  , LinkedSym (..)
  , LinkedBundle (..)
  , linkBundle
  , linkBundleB3
  , checkDuplicatesB3
  , collectExportsB3
  , resolverFor
    -- * Isolated foreign callbacks
  , ForeignAdapter (..)
  , mkForeignAdapter
  , foreignNames
  , lookupForeign
  , invokeForeignCheck
  ) where

import qualified Data.ByteString as B
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as BL
import Data.Bits ((.&.), (.|.), shiftR)
import Data.Char (ord)
import Data.List (sortBy)
import Data.Ord (comparing)
import qualified Data.Map.Strict as Map
import Data.Map.Strict (Map)
import qualified Data.IntMap.Strict as IM
import qualified Data.Set as Set
import Data.Word (Word16, Word32, Word64)
import MstgCasHasher (Hash256, hashRaw, hashToHex)

import BcoV2Ast
  ( AddrKind (..)
  , ArityInfo (..)
  , BcoV2Const (..)
  , BcoV2Export (..)
  , BcoV2Fun (..)
  , BcoV2Import (..)
  , BcoV2Module (..)
  , CallSite (..)
  , CallTarget (..)
  , ClosureDesc (..)
  , ClosureSite (..)
  , ConDesc (..)
  , ConSite (..)
  , CondTest (..)
  , ConstPool (..)
  , EnvLayout (..)
  , FieldRep (..)
  , ForeignArg (..)
  , ForeignDesc (..)
  , ForeignSafety (..)
  , ForeignSite (..)
  , FunRef (..)
  , Instr (..)
  , InstrWidth (..)
  , LiveRefMap (..)
  , MachineProfile (..)
  , Operand (..)
  , PrimDesc (..)
  , PrimFamily (..)
  , PrimSite (..)
  , RecGroupSite (..)
  , RefClass (..)
  , RegR (..)
  , RegW (..)
  , ResultComp (..)
  , ResultShape (..)
  , ResultSlot (..)
  , ReturnSite (..)
  , ScalarRep (..)
  , SwitchSite (..)
  , UpdateMode (..)
  , validateModule
  )

-- ---------------------------------------------------------------------------
-- Versions
-- ---------------------------------------------------------------------------

-- | Bundle format major version.
bundleVersionMajor :: Word16
bundleVersionMajor = 1

-- | Bundle format minor version.
bundleVersionMinor :: Word16
bundleVersionMinor = 0

-- | Bundle magic: ASCII "BCO2", shared with the artifact header so a
-- truncated bundle never parses as something else.
bundleMagic :: Word32
bundleMagic = 0x324F4342

-- ---------------------------------------------------------------------------
-- Symbolic bundles
-- ---------------------------------------------------------------------------

-- | Closed multi-module bundle awaiting linking. Modules keep
-- declaration order: function, import, pool, and table indices are
-- positional, so order is significant and preserved verbatim.
data SymbolicBundle = SymbolicBundle
  { sbVersionMajor :: !Word16
  , sbVersionMinor :: !Word16
  , sbModules :: ![BcoV2Module]
  } deriving (Eq, Show)

-- | Bundle with the current format version.
mkBundle :: [BcoV2Module] -> SymbolicBundle
mkBundle mods = SymbolicBundle bundleVersionMajor bundleVersionMinor mods

-- ---------------------------------------------------------------------------
-- Canonical framing (address bytes, not wire bytes)
-- ---------------------------------------------------------------------------

-- | UTF-8 encoder for bundle names. Names are almost always ASCII;
-- the general case is encoded properly rather than truncated.
utf8 :: String -> B.ByteString
utf8 = B.pack . concatMap enc
  where
    enc c =
      let o = ord c
       in if o < 0x80
            then [fromIntegral o]
            else
              if o < 0x800
                then [fromIntegral (0xC0 .|. (o `shiftR` 6)), fromIntegral (0x80 .|. (o .&. 0x3F))]
                else
                  if o < 0x10000
                    then
                      [ fromIntegral (0xE0 .|. (o `shiftR` 12)),
                        fromIntegral (0x80 .|. ((o `shiftR` 6) .&. 0x3F)),
                        fromIntegral (0x80 .|. (o .&. 0x3F))
                      ]
                    else
                      [ fromIntegral (0xF0 .|. (o `shiftR` 18)),
                        fromIntegral (0x80 .|. ((o `shiftR` 12) .&. 0x3F)),
                        fromIntegral (0x80 .|. ((o `shiftR` 6) .&. 0x3F)),
                        fromIntegral (0x80 .|. (o .&. 0x3F))
                      ]

-- | Unsigned LEB128 of a non-negative count.
leb128 :: Int -> BB.Builder
leb128 n
  | n < 0 = error "leb128 of negative"
  | n < 0x80 = BB.word8 (fromIntegral n)
  | otherwise = BB.word8 (fromIntegral (n .&. 0x7F) .|. 0x80) <> leb128 (n `shiftR` 7)

putText :: String -> BB.Builder
putText s =
  let bs = utf8 s
   in leb128 (B.length bs) <> BB.byteString bs

putBytes :: B.ByteString -> BB.Builder
putBytes bs = leb128 (B.length bs) <> BB.byteString bs

putU16 :: Word16 -> BB.Builder
putU16 = BB.word16BE

putU32 :: Word32 -> BB.Builder
putU32 = BB.word32BE

putU64 :: Word64 -> BB.Builder
putU64 = BB.word64BE

-- | Signed values (displacements, PCs) as 64-bit two's-complement.
putI :: Int -> BB.Builder
putI = BB.word64BE . fromIntegral

putList :: (a -> BB.Builder) -> [a] -> BB.Builder
putList f xs = leb128 (length xs) <> mconcat (map f xs)

putMaybe :: (a -> BB.Builder) -> Maybe a -> BB.Builder
putMaybe _ Nothing = BB.word8 0
putMaybe f (Just x) = BB.word8 1 <> f x

frame :: String -> BB.Builder -> B.ByteString
frame tag body = BL.toStrict (BB.toLazyByteString (putText tag <> body))

scalarTag :: ScalarRep -> BB.Builder
scalarTag rep = case rep of
  SVoid -> BB.word8 0
  SInt -> BB.word8 1
  SInt8 -> BB.word8 2
  SInt16 -> BB.word8 3
  SInt32 -> BB.word8 4
  SInt64 -> BB.word8 5
  SWord -> BB.word8 6
  SWord8 -> BB.word8 7
  SWord16 -> BB.word8 8
  SWord32 -> BB.word8 9
  SWord64 -> BB.word8 10
  SAddr k -> BB.word8 11 <> addrTag k
  SFloat -> BB.word8 12
  SDouble -> BB.word8 13
  SChar -> BB.word8 14

addrTag :: AddrKind -> BB.Builder
addrTag k = case k of
  AddrStatic -> BB.word8 0
  AddrPinned -> BB.word8 1
  AddrBorrowed -> BB.word8 2
  AddrHandle -> BB.word8 3

refTag :: RefClass -> BB.Builder
refTag RefLifted = BB.word8 0
refTag RefUnlifted = BB.word8 1

updateTag :: UpdateMode -> BB.Builder
updateTag Reentrant = BB.word8 0
updateTag Updatable = BB.word8 1
updateTag SingleEntry = BB.word8 2

condTag :: CondTest -> BB.Builder
condTag CondZero = BB.word8 0
condTag CondNonZero = BB.word8 1

primFamilyTag :: PrimFamily -> BB.Builder
primFamilyTag fam = case fam of
  PInt -> BB.word8 0
  PWord -> BB.word8 1
  PNarrow -> BB.word8 2
  PDouble -> BB.word8 3
  PFloat -> BB.word8 4
  PChar -> BB.word8 5
  PQuotRem -> BB.word8 6
  PPopCnt -> BB.word8 7
  PClz -> BB.word8 8
  PCtz -> BB.word8 9
  PByteArray -> BB.word8 10
  PMutVar -> BB.word8 11
  PRaise -> BB.word8 12
  PCatch -> BB.word8 13
  POther s -> BB.word8 14 <> putText s

safetyTag :: ForeignSafety -> BB.Builder
safetyTag ForeignSafe = BB.word8 0
safetyTag ForeignUnsafe = BB.word8 1
safetyTag ForeignInterruptible = BB.word8 2

encOperand :: Operand -> BB.Builder
encOperand op = case op of
  OpW r -> BB.word8 0 <> putU16 (regW r)
  OpR r -> BB.word8 1 <> putU16 (regR r)
  OpVoid -> BB.word8 2
  OpPool i -> BB.word8 3 <> putU32 i

encResultSlot :: ResultSlot -> BB.Builder
encResultSlot slot = case slot of
  ResW r -> BB.word8 0 <> putU16 (regW r)
  ResR r -> BB.word8 1 <> putU16 (regR r)

encArity :: ArityInfo -> BB.Builder
encArity a = leb128 (appArity a) <> leb128 (scalarPayloadCount a) <> leb128 (refPayloadCount a)

encResultComp :: ResultComp -> BB.Builder
encResultComp comp = case comp of
  ResCompW rep -> BB.word8 0 <> scalarTag rep
  ResCompR cls -> BB.word8 1 <> refTag cls

encShape :: ResultShape -> BB.Builder
encShape = putList encResultComp . resultComps

encFunRef :: FunRef -> BB.Builder
encFunRef fr = case fr of
  LocalFun g -> BB.word8 0 <> putU32 g
  ImportFun i -> BB.word8 1 <> putU32 i

encCallTarget :: CallTarget -> BB.Builder
encCallTarget tgt = case tgt of
  KnownTarget fr -> BB.word8 0 <> encFunRef fr
  UnknownTarget r -> BB.word8 1 <> putU16 (regR r)

encPrimDesc :: PrimDesc -> BB.Builder
encPrimDesc d =
  primFamilyTag (primFamily d) <> putText (primOp d)
    <> scalarTag (primWidth d) <> putU32 (primVersion d)

encPrimSite :: PrimSite -> BB.Builder
encPrimSite s =
  encPrimDesc (psPrim s) <> putList encOperand (psIns s)
    <> putList encResultSlot (psOuts s)

encCallSite :: CallSite -> BB.Builder
encCallSite s =
  encCallTarget (csTarget s) <> putList encOperand (csArgs s)
    <> putList encResultSlot (csResults s) <> encArity (csArity s)
    <> encShape (csShape s)

encForeignArg :: ForeignArg -> BB.Builder
encForeignArg arg = case arg of
  FArgW rep -> BB.word8 0 <> scalarTag rep
  FArgR cls -> BB.word8 1 <> refTag cls
  FArgAddr kind -> BB.word8 2 <> addrTag kind

encForeignDesc :: ForeignDesc -> BB.Builder
encForeignDesc d =
  putText (forName d) <> putText (forConv d) <> safetyTag (forSafety d)
    <> putList encForeignArg (forArgs d) <> putList encResultComp (forResults d)

encForeignSite :: ForeignSite -> BB.Builder
encForeignSite s =
  encForeignDesc (fsDesc s) <> putList encOperand (fsArgs s)
    <> putList encResultSlot (fsResults s)

encFieldRep :: FieldRep -> BB.Builder
encFieldRep field = case field of
  FW rep -> BB.word8 0 <> scalarTag rep
  FR cls -> BB.word8 1 <> refTag cls

encConDesc :: ConDesc -> BB.Builder
encConDesc d =
  putText (conType d) <> putText (conName d) <> putU32 (conTag d)
    <> putList encFieldRep (conFields d)

encConSite :: ConSite -> BB.Builder
encConSite s =
  encConDesc (csCon s) <> putU16 (regR (csDst s))
    <> putList encOperand (csConArgs s)

encEnvLayout :: EnvLayout -> BB.Builder
encEnvLayout layout =
  putList scalarTag (envScalars layout) <> putList refTag (envRefs layout)

encClosureDesc :: ClosureDesc -> BB.Builder
encClosureDesc d =
  encFunRef (cloEntry d) <> encEnvLayout (cloEnv d)
    <> encArity (cloArity d) <> updateTag (cloUpdate d)

encClosureSite :: ClosureSite -> BB.Builder
encClosureSite s =
  encClosureDesc (clsDesc s) <> putU16 (regR (clsDst s))
    <> putList encOperand (clsEnvArgs s)

encRecGroup :: RecGroupSite -> BB.Builder
encRecGroup g = putList encClosureSite (rgMembers g)

encSwitchSite :: SwitchSite -> BB.Builder
encSwitchSite s =
  putU16 (regW (swScrut s)) <> putList encAlt (swAlts s) <> putMaybe putI (swDefault s)
  where
    encAlt (disc, target) = putU64 disc <> putI target

encReturnSite :: ReturnSite -> BB.Builder
encReturnSite s = putList encOperand (retArgs s)

encConst :: BcoV2Const -> BB.Builder
encConst c = case c of
  CWord rep w -> BB.word8 0 <> scalarTag rep <> putU64 w
  CBytes bs -> BB.word8 1 <> putBytes bs
  CText s -> BB.word8 2 <> putText s

encInstr :: Instr -> BB.Builder
encInstr instr = case instr of
  MovW a b -> BB.word8 0 <> putU16 (regW a) <> putU16 (regW b)
  ConstW a c -> BB.word8 1 <> putU16 (regW a) <> putU32 c
  MovR a b -> BB.word8 2 <> putU16 (regR a) <> putU16 (regR b)
  ConstR a c -> BB.word8 3 <> putU16 (regR a) <> putU32 c
  LoadEnvW a i -> BB.word8 4 <> putU16 (regW a) <> putU16 i
  LoadEnvR a i -> BB.word8 5 <> putU16 (regR a) <> putU16 i
  AllocCon s -> BB.word8 6 <> putU32 s
  LoadFieldW a b f -> BB.word8 7 <> putU16 (regW a) <> putU16 (regR b) <> putU16 f
  LoadFieldR a b f -> BB.word8 8 <> putU16 (regR a) <> putU16 (regR b) <> putU16 f
  Tag a b -> BB.word8 9 <> putU16 (regW a) <> putU16 (regR b)
  AllocFun s -> BB.word8 10 <> putU32 s
  AllocThunk s -> BB.word8 11 <> putU32 s
  AllocRecGroup s -> BB.word8 12 <> putU32 s
  Prim s -> BB.word8 13 <> putU32 s
  Jmp d -> BB.word8 14 <> putI d
  BrCond test r d -> BB.word8 15 <> condTag test <> putU16 (regW r) <> putI d
  Switch s -> BB.word8 16 <> putU32 s
  Enter r -> BB.word8 17 <> putU16 (regR r)
  CallKnown s -> BB.word8 18 <> putU32 s
  Apply s -> BB.word8 19 <> putU32 s
  TailCallKnown s -> BB.word8 20 <> putU32 s
  TailApply s -> BB.word8 21 <> putU32 s
  Return s -> BB.word8 22 <> putU32 s
  ForeignCall s -> BB.word8 23 <> putU32 s
  Poll -> BB.word8 24
  Break -> BB.word8 25

encLiveMap :: LiveRefMap -> BB.Builder
encLiveMap m = putList encEntry (liveEntries m)
  where
    encEntry (pc, rs) = putI pc <> putList (putU16 . regR) rs

encFun :: BcoV2Fun -> BB.Builder
encFun f =
  putText (funName f) <> putWidth (funWidth f) <> encArity (funArity f)
    <> encShape (funResult f) <> encEnvLayout (funEnv f)
    <> putList encInstr (funCode f)
    <> putList encPrimSite (funPrimSites f)
    <> putList encCallSite (funCallSites f)
    <> putList encForeignSite (funForeignSites f)
    <> putList encConSite (funConSites f)
    <> putList encClosureSite (funClosureSites f)
    <> putList encRecGroup (funRecGroups f)
    <> putList encSwitchSite (funSwitches f)
    <> putList encReturnSite (funReturns f)

putWidth :: InstrWidth -> BB.Builder
putWidth W32 = BB.word8 0
putWidth W64 = BB.word8 1

encImport :: BcoV2Import -> BB.Builder
encImport imp =
  putText (impUnit imp) <> putText (impModule imp) <> putText (impName imp)
    <> encArity (impArity imp)

encExport :: BcoV2Export -> BB.Builder
encExport e = putText (expName e) <> putU32 (expFun e)

encProfile :: MachineProfile -> BB.Builder
encProfile p = putText (mpName p) <> leb128 (mpWordBits p)

encModuleBody :: BcoV2Module -> BB.Builder
encModuleBody m =
  putText (modUnit m) <> putText (modModule m) <> encProfile (modProfile m)
    <> putList encFun (modFuns m)
    <> putList encConst (poolEntries (modConsts m))
    <> putList encImport (modImports m)
    <> putList encExport (modExports m)
    <> putList encLiveEntry (modLive m)
  where
    encLiveEntry (fi, lm) = putU32 fi <> encLiveMap lm

-- ---------------------------------------------------------------------------
-- Content addressing (MstgCasHasher API)
-- ---------------------------------------------------------------------------

-- | Address of one function within its defining module. The unit,
-- module, and binder names join the frame so identical code under
-- different names addresses differently; the SHA-256 itself comes
-- from 'hashRaw' (OS cryptographic library via 'MstgCasHasher').
functionAddr :: String -> String -> BcoV2Fun -> Hash256
functionAddr unit modul f =
  hashRaw (frame "BCOV2-FUN-v1" (putText unit <> putText modul <> encFun f))

-- | Address of a whole module: identity plus the ordered function,
-- pool, import, export, and liveness sections. Declaration order is
-- significant (indices are positional), so sections hash in order.
moduleAddr :: BcoV2Module -> Hash256
moduleAddr m = hashRaw (frame "BCOV2-MOD-v1" (encModuleBody m))

-- | Digest of a linked module set: the sorted per-module addresses
-- under the bundle version. Sorting makes the digest independent of
-- input order; intra-module order stays significant. Addresses join
-- the frame as canonical hex ('hashToHex'), so every byte hashed here
-- still originates from 'hashRaw'.
bundleDigest :: [((String, String), Hash256)] -> Hash256
bundleDigest mods =
  hashRaw
    ( frame "BCOV2-BUNDLE-v1"
        ( putU16 bundleVersionMajor <> putU16 bundleVersionMinor
            <> putList encEntry (sortBy (comparing fst) mods)
        )
    )
  where
    encEntry ((unit, modul), h) = putText unit <> putText modul <> putText (hashToHex h)

-- | Lowercase hex rendering of an address.
addrHex :: Hash256 -> String
addrHex = hashToHex

-- ---------------------------------------------------------------------------
-- Linking
-- ---------------------------------------------------------------------------

-- | Closed linking failures. Every case names the offending symbol;
-- partial symbol tables are never returned.
data LinkError
  = EmptyBundle
  | BadBundleVersion !Word16 !Word16
  | DuplicateModule !String !String
  | BadProfile !String !String !Int
  | ModuleProblems !String !String ![String]
  | DuplicateExport !String !String !String
  | UnknownExportFun !String !String !String !Word32
  | UnknownImport !String !String !String
  | ArityMismatch !String !String !String !ArityInfo !ArityInfo
  | DuplicateForeign !String
  | ForeignClash !String
  | UnknownForeign !String
  | ForeignArityMismatch !String !Int !Int
  deriving (Eq, Show)

-- | One linked export: defining location, content address, and arity.
data LinkedSym = LinkedSym
  { lsUnit :: !String
  , lsModule :: !String
  , lsFun :: !Word32
  , lsHash :: !Hash256
  , lsArity :: !ArityInfo
  } deriving (Eq, Show)

-- | Linked bundle: content digests, the export symbol table keyed by
-- @(unit, module, name)@, per-module digests, and the isolated
-- foreign table.
data LinkedBundle = LinkedBundle
  { lbHash :: !Hash256
  , lbSymbols :: !(Map (String, String, String) LinkedSym)
  , lbModuleHash :: !(Map (String, String) Hash256)
  , lbForeign :: !ForeignAdapter
  } deriving (Eq, Show)

-- | Link a symbolic bundle: version, profile, structural validity,
-- export uniqueness, import resolution with exact arity matching, and
-- foreign-namespace isolation.
linkBundle :: SymbolicBundle -> Either LinkError LinkedBundle
linkBundle sb = do
  checkVersion sb
  checkNonEmpty sb
  checkDuplicates sb
  mapM_ checkModule (sbModules sb)
  exportList <- collectExports sb
  let exportMap = Map.fromList [((u, mo, n), e) | (u, mo, n, e) <- exportList]
  mapM_ (checkImport exportMap) [imp | m <- sbModules sb, imp <- modImports m]
  foreignTable <- mkForeignAdapter (concatMap moduleForeigns (sbModules sb))
  mapM_ (checkClash exportMap) (foreignNames foreignTable)
  let modHashes = Map.fromList
        [ ((modUnit m, modModule m), moduleAddr m) | m <- sbModules sb ]
      digest = bundleDigest (Map.toList modHashes)
  Right LinkedBundle
    { lbHash = digest
    , lbSymbols = exportMap
    , lbModuleHash = modHashes
    , lbForeign = foreignTable
    }

collectExports :: SymbolicBundle -> Either LinkError [(String, String, String, LinkedSym)]
collectExports sb = go [] (concatMap modExports' (sbModules sb))
  where
    modMap = Map.fromList [((modUnit m, modModule m), m) | m <- sbModules sb]
    modExports' m = [(modUnit m, modModule m, e) | e <- modExports m]
    go :: [(String, String, String, LinkedSym)]
       -> [(String, String, BcoV2Export)]
       -> Either LinkError [(String, String, String, LinkedSym)]
    go acc [] = Right acc
    go acc ((u, mo, e) : rest) = case Map.lookup (u, mo) modMap of
      Nothing -> Left (UnknownExportFun u mo (expName e) (expFun e))
      Just m ->
        if any (\(u', mo', n', _) -> (u', mo', n') == (u, mo, expName e)) acc
          then Left (DuplicateExport u mo (expName e))
          -- Total indexed lookup: 'drop' with an explicit empty arm
          -- refuses out-of-range export indices instead of throwing
          -- on partial '(!!)'.
          else case drop (fromIntegral (expFun e)) (modFuns m) of
            [] -> Left (UnknownExportFun u mo (expName e) (expFun e))
            (f : _) ->
              go ((u, mo, expName e, LinkedSym u mo (expFun e) (functionAddr u mo f) (funArity f)) : acc) rest

checkVersion :: SymbolicBundle -> Either LinkError ()
checkVersion sb
  | sbVersionMajor sb == bundleVersionMajor && sbVersionMinor sb == bundleVersionMinor =
      Right ()
  | otherwise = Left (BadBundleVersion (sbVersionMajor sb) (sbVersionMinor sb))

checkNonEmpty :: SymbolicBundle -> Either LinkError ()
checkNonEmpty sb
  | null (sbModules sb) = Left EmptyBundle
  | otherwise = Right ()

checkDuplicates :: SymbolicBundle -> Either LinkError ()
checkDuplicates sb = go (map (\m -> (modUnit m, modModule m)) (sbModules sb))
  where
    go [] = Right ()
    go ((u, mo) : rest)
      | (u, mo) `elem` rest = Left (DuplicateModule u mo)
      | otherwise = go rest

checkModule :: BcoV2Module -> Either LinkError ()
checkModule m
  | mpWordBits (modProfile m) /= 64 =
      Left (BadProfile (modUnit m) (modModule m) (mpWordBits (modProfile m)))
  | not (null problems) = Left (ModuleProblems (modUnit m) (modModule m) problems)
  | otherwise = Right ()
  where
    problems = validateModule m

checkImport :: Map (String, String, String) LinkedSym -> BcoV2Import -> Either LinkError ()
checkImport exportMap imp =
  case Map.lookup (impUnit imp, impModule imp, impName imp) exportMap of
    Nothing -> Left (UnknownImport (impUnit imp) (impModule imp) (impName imp))
    Just sym
      | lsArity sym == impArity imp -> Right ()
      | otherwise ->
          Left (ArityMismatch (impUnit imp) (impModule imp) (impName imp)
                 (impArity imp) (lsArity sym))

moduleForeigns :: BcoV2Module -> [ForeignDesc]
moduleForeigns m =
  [ fsDesc site | f <- modFuns m, site <- funForeignSites f ]

checkClash :: Map (String, String, String) LinkedSym -> String -> Either LinkError ()
checkClash exportMap name
  | any (\((_, _, n), _) -> n == name) (Map.toList exportMap) = Left (ForeignClash name)
  | otherwise = Right ()

-- | Interpreter resolver over a linked bundle: @(unit, module, name)@
-- to defining @(unit, module, function index)@.
resolverFor :: LinkedBundle -> (String, String, String) -> Maybe (String, String, Word32)
resolverFor lb (u, mo, name) = do
  sym <- Map.lookup (u, mo, name) (lbSymbols lb)
  Just (lsUnit sym, lsModule sym, lsFun sym)

-- ---------------------------------------------------------------------------
-- Isolated foreign callbacks
-- ---------------------------------------------------------------------------

-- | Closed foreign-callback table. Foreign names live in their own
-- namespace: registration rejects duplicates with differing
-- descriptors, and linking rejects any foreign name that collides
-- with an exported code symbol, so a foreign lookup can never
-- accidentally resolve to a Haskell function (or vice versa).
newtype ForeignAdapter = ForeignAdapter (Map String ForeignDesc)
  deriving (Eq, Show)

-- | Build the isolated table. Identical duplicate declarations merge;
-- differing duplicates fail closed.
mkForeignAdapter :: [ForeignDesc] -> Either LinkError ForeignAdapter
mkForeignAdapter descs = go Map.empty descs
  where
    go acc [] = Right (ForeignAdapter acc)
    go acc (d : rest) = case Map.lookup (forName d) acc of
      Nothing -> go (Map.insert (forName d) d acc) rest
      Just prior
        | prior == d -> go acc rest
        | otherwise -> Left (DuplicateForeign (forName d))

-- | Registered foreign names, in ascending order ('Map.keys' order).
foreignNames :: ForeignAdapter -> [String]
foreignNames (ForeignAdapter table) = Map.keys table

-- | Look up one foreign declaration by name.
lookupForeign :: ForeignAdapter -> String -> Maybe ForeignDesc
lookupForeign (ForeignAdapter table) name = Map.lookup name table

-- | Gate one foreign call: the name must be registered and the
-- argument count must match the descriptor. Argument lanes and
-- lifetimes are the caller's responsibility; invocation itself is the
-- host's, through the interpreter's isolated table.
invokeForeignCheck :: ForeignAdapter -> String -> Int -> Either LinkError ()
invokeForeignCheck adapter name argc =
  case lookupForeign adapter name of
    Nothing -> Left (UnknownForeign name)
    Just desc
      | length (forArgs desc) == argc -> Right ()
      | otherwise -> Left (ForeignArityMismatch name (length (forArgs desc)) argc)

-- Note [B3 BcoV2 HostVm Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The BCOv2/HostVm slice walks (register census, pool/site indexing,
-- artifact framing, linking, dataflow verification, interpreter
-- root/heap scans, class-pool parsing, cabal condition evaluation,
-- and the ARM64 assembler) threaded growing seen-lists tested with
-- 'elem', deduped with 'nub', or re-scanned per element, rebuilt
-- strict bytes per section, and concatenated subtrees with '(++)':
-- quadratic in the instruction, site, export, pool-entry, and
-- declaration counts. The B3 entry points keep every order, encoding,
-- and refusal byte-identical while running fused single-pass
-- traversals: strict 'Set'/'Map'/'IntMap' membership replaces the
-- seen-list scans, difference-list accumulators replace the '(++)'
-- spines, and 'Builder' framing replaces repeated strict
-- concatenation, so the whole slice runs in O(N log N)
-- (See Note [B3 BcoV2 HostVm Perf]).
--
-- This module contributes the linking side: 'checkDuplicates' scans
-- the module list with 'elem' per entry (O(M^2)); 'collectExports'
-- re-scans the accumulator with 'any' per export and indexes
-- functions with '(!!)' per export (O(E^2 + E*F)); and 'checkClash'
-- re-scans the export map per foreign name (O(F*E)). The B3 entry
-- points count modules once in a 'Map', track duplicates in a
-- strict 'Set', and index functions once per module in an 'IntMap',
-- so linking is O(N log N) with results (including refusal order)
-- identical to the legacy paths.

-- | Duplicate-module check via a single occurrence-count pass
-- instead of the O(M^2) 'elem' rescan: the first module with more
-- than one occurrence is refused, exactly as 'checkDuplicates'
-- reports it (See Note [B3 BcoV2 HostVm Perf]).
checkDuplicatesB3 :: SymbolicBundle -> Either LinkError ()
checkDuplicatesB3 sb =
  case [k | k <- keys, Map.findWithDefault 0 k counts > 1] of
    [] -> Right ()
    ((u, mo) : _) -> Left (DuplicateModule u mo)
  where
    keys = map (\m -> (modUnit m, modModule m)) (sbModules sb)
    counts = Map.fromListWith (+) [(k, 1 :: Int) | k <- keys]

-- | Export collection with 'Set' duplicate tracking and 'IntMap'
-- function indexing; the symbol list (including its reversed
-- accumulation order) and every refusal match 'collectExports'
-- exactly (See Note [B3 BcoV2 HostVm Perf]).
collectExportsB3 :: SymbolicBundle -> Either LinkError [(String, String, String, LinkedSym)]
collectExportsB3 sb = go Set.empty [] (concatMap modExports' (sbModules sb))
  where
    funMaps = Map.fromList
      [ ((modUnit m, modModule m), IM.fromList (zip [0 ..] (modFuns m)))
      | m <- sbModules sb
      ]
    modExports' m = [(modUnit m, modModule m, e) | e <- modExports m]
    go _ acc [] = Right acc
    go seen acc ((u, mo, e) : rest) = case Map.lookup (u, mo) funMaps of
      Nothing -> Left (UnknownExportFun u mo (expName e) (expFun e))
      Just funIdx ->
        if Set.member (u, mo, expName e) seen
          then Left (DuplicateExport u mo (expName e))
          else case IM.lookup (fromIntegral (expFun e)) funIdx of
            Nothing -> Left (UnknownExportFun u mo (expName e) (expFun e))
            Just f ->
              go (Set.insert (u, mo, expName e) seen)
                ((u, mo, expName e, LinkedSym u mo (expFun e) (functionAddr u mo f) (funArity f)) : acc)
                rest

-- | Fused link: identical 'LinkedBundle' (or identical first
-- refusal) to 'linkBundle' with O(N log N) indexed passes
-- (See Note [B3 BcoV2 HostVm Perf]).
linkBundleB3 :: SymbolicBundle -> Either LinkError LinkedBundle
linkBundleB3 sb = do
  checkVersion sb
  checkNonEmpty sb
  checkDuplicatesB3 sb
  mapM_ checkModule (sbModules sb)
  exportList <- collectExportsB3 sb
  let exportMap = Map.fromList [((u, mo, n), e) | (u, mo, n, e) <- exportList]
      exportNames = Set.fromList [n | (_, _, n, _) <- exportList]
  mapM_ (checkImport exportMap) [imp | m <- sbModules sb, imp <- modImports m]
  foreignTable <- mkForeignAdapter (concatMap moduleForeigns (sbModules sb))
  mapM_ (checkClashB3 exportNames) (foreignNames foreignTable)
  let modHashes = Map.fromList
        [ ((modUnit m, modModule m), moduleAddr m) | m <- sbModules sb ]
      digest = bundleDigest (Map.toList modHashes)
  Right LinkedBundle
    { lbHash = digest
    , lbSymbols = exportMap
    , lbModuleHash = modHashes
    , lbForeign = foreignTable
    }

-- | Foreign/export clash check against a precomputed name 'Set'
-- instead of rescanning the export map per foreign name; the
-- refusal matches 'checkClash' exactly
-- (See Note [B3 BcoV2 HostVm Perf]).
checkClashB3 :: Set.Set String -> String -> Either LinkError ()
checkClashB3 exportNames name
  | Set.member name exportNames = Left (ForeignClash name)
  | otherwise = Right ()
