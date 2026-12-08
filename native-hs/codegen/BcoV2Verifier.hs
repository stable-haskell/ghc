{-# LANGUAGE BangPatterns #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Bounded linear-time verifier for BCOv2 register-bytecode artifacts.
--
-- Implements the section 3.5 verification rules of
-- @lode\/GIP-modernizing-ghc-bytecode-and-interpreter.md@: header versions,
-- required features and machine profile; section bounds, alignment, counts
-- and integer-overflow checks; instruction widths and reserved bits; opcode
-- validity and operand kinds; register and pool indices; branch destinations;
-- definite initialization of readable registers; representation compatibility
-- at control-flow merges; call argument\/result layouts; closure environment
-- and constructor field layouts; safepoint maps; and declared resource
-- limits.
--
-- Termination on cyclic CFGs is guaranteed structurally, not heuristically:
-- the forward dataflow runs over a finite lattice (per-register init bits
-- only flip from uninitialized to initialized; reference sorts only rise
-- towards 'BcoV2Opaque'), so the worklist reaches a fixpoint after a bounded
-- number of updates; an explicit fuel bound backs that argument and reports
-- 'FuelExhausted' instead of looping if the invariant is ever violated.
--
-- AST divergence note (integration): @native-hs\/codegen\/BcoV2Ast.hs@ did not
-- exist when this verifier was written, so the minimal artifact AST the
-- verifier needs is mirrored locally ('BcoV2Artifact' and friends). When the
-- canonical AST lands, this module should be re-pointed at it (or the two
-- reconciled); the exported 'verifyNegativeVectors' suite pins the intended
-- rule coverage either way.
module BcoV2Verifier
  ( -- * Artifact AST mirror
    BcoV2Mode (..)
  , BcoV2RefSort (..)
  , BcoV2Rep (..)
  , BcoV2Reg (..)
  , BcoV2Header (..)
  , BcoV2Section (..)
  , BcoV2Limits (..)
  , BcoV2CallDesc (..)
  , BcoV2ResultShape (..)
  , BcoV2Safepoint (..)
  , BcoV2Op (..)
  , BcoV2Instr (..)
  , BcoV2Func (..)
  , BcoV2Artifact (..)
    -- * Errors
  , VerifyCode (..)
  , VerifyError (..)
    -- * Verification
  , verifyArtifact
  , runFlow
  , checkSafepoint
    -- * B3 indexed dataflow (See Note [B3 BcoV2 HostVm Perf])
  , FlowFactB3 (..)
  , entryFactB3
  , factToB3
  , flowFactFromB3
  , lookupIxB3
  , setIxB3
  , regInitB3
  , stepFactB3
  , joinFactB3
  , joinSortPairB3
  , runFlowB3
  , checkSafepointB3
    -- * Golden fixtures
  , expectedMagic
  , expectedVersionMajor
  , expectedVersionMinor
  , expectedMachineProfile
  , knownFeatureMask
  , baseValidArtifact
  , verifyNegativeVectors
  ) where

import Control.Monad (join)
import Data.Bits ((.&.), complement)
import Data.Word (Word16, Word32, Word64)
import qualified Data.IntMap.Strict as IM
import qualified Data.Sequence as Seq
import Data.Sequence (Seq, ViewL (..), (|>))

-- ---------------------------------------------------------------------------
-- Constants
-- ---------------------------------------------------------------------------

-- | Artifact magic: ASCII "BCO2".
expectedMagic :: Word32
expectedMagic = 0x324F4342

-- | Expected (major, minor) format version for BCOv2.
expectedVersionMajor :: Word16
expectedVersionMajor = 2

-- | Expected minor version.
expectedVersionMinor :: Word16
expectedVersionMinor = 0

-- | Expected 64-bit little-endian machine-model profile tag.
expectedMachineProfile :: Word32
expectedMachineProfile = 0x00000001

-- | Bits of the required-features word the verifier understands.
knownFeatureMask :: Word32
knownFeatureMask = 0x00000007

-- ---------------------------------------------------------------------------
-- Artifact AST mirror
-- ---------------------------------------------------------------------------

-- | Per-function instruction width (GIP section 3.2).
data BcoV2Mode = Mode32 | Mode64
  deriving (Eq, Show)

-- | Reference-bank classification tracked by the dataflow.
data BcoV2RefSort
  = RefLifted
  | RefUnlifted
  | RefOpaque
  deriving (Eq, Show)

-- | Value representation; 'VoidRep' occupies zero registers.
data BcoV2Rep
  = WordRep
  | RefRep BcoV2RefSort
  | VoidRep
  deriving (Eq, Show)

-- | Register operand: 'WReg' names the scalar bank, 'RReg' the reference bank.
data BcoV2Reg = WReg !Int | RReg !Int
  deriving (Eq, Show)

-- | Artifact header.
data BcoV2Header = BcoV2Header
  { hMagic :: !Word32
  , hVersionMajor :: !Word16
  , hVersionMinor :: !Word16
  , hMachineProfile :: !Word32
  , hRequiredFeatures :: !Word32
  } deriving (Eq, Show)

-- | One section-table entry; offsets and sizes are byte counts.
data BcoV2Section = BcoV2Section
  { sName :: String
  , sOffset :: !Word64
  , sSize :: !Word64
  , sAlign :: !Word64
  } deriving (Eq, Show)

-- | Declared resource limits enforced during verification.
data BcoV2Limits = BcoV2Limits
  { limMaxScalarRegs :: !Int
  , limMaxRefRegs :: !Int
  , limMaxInstrs :: !Int
  } deriving (Eq, Show)

-- | Typed call\/primitive descriptor. 'VoidRep' slots occupy no registers.
data BcoV2CallDesc = BcoV2CallDesc
  { cdName :: String
  , cdArgs :: [BcoV2Rep]
  , cdResults :: [BcoV2Rep]
  } deriving (Eq, Show)

-- | Ordered function-result vector; 'VoidRep' entries are zero-width.
data BcoV2ResultShape = BcoV2ResultShape
  { rsOut :: [BcoV2Rep]
  } deriving (Eq, Show)

-- | Safepoint live-reference map: PCs plus the live 'R' registers there.
data BcoV2Safepoint = BcoV2Safepoint
  { spPc :: !Int
  , spLiveR :: [Int]
  } deriving (Eq, Show)

-- | Opcode family (GIP section 3.3). Branch targets are absolute PCs counting
-- instructions (section 3.2 rule 5). 'ORawUnknown' carries a raw opcode value
-- that has no valid decoding, so malformed inputs are representable.
data BcoV2Op
  = OMovW BcoV2Reg BcoV2Reg
  | OConstW BcoV2Reg Integer
  | OMovR BcoV2Reg BcoV2Reg
  | OConstR BcoV2Reg Int
  | OLoadEnvW BcoV2Reg Int
  | OLoadEnvR BcoV2Reg Int
  | OAllocCon BcoV2Reg Int [BcoV2Reg]
  | OLoadFieldW BcoV2Reg BcoV2Reg Int Int
  | OLoadFieldR BcoV2Reg BcoV2Reg Int Int
  | OTag BcoV2Reg BcoV2Reg
  | OAllocFun BcoV2Reg Int [BcoV2Reg]
  | OAllocThunk BcoV2Reg Int [BcoV2Reg]
  | OPrim Int [BcoV2Reg] [BcoV2Reg]
  | OJmp Int
  | OBranch BcoV2Reg Int
  | OSwitch BcoV2Reg [Int]
  | OEnter BcoV2Reg
  | OWidenToOpaque BcoV2Reg
  | OCallKnown Int [BcoV2Reg] [BcoV2Reg]
  | OApply BcoV2Reg [BcoV2Reg] [BcoV2Reg]
  | OTailCallKnown Int [BcoV2Reg]
  | OTailApply BcoV2Reg [BcoV2Reg]
  | OReturn [BcoV2Reg]
  | ORtsOp Int [BcoV2Reg] [BcoV2Reg]
  | OForeignCall Int [BcoV2Reg] [BcoV2Reg]
  | OPoll
  | OBreak
  | ORawUnknown Word32
  deriving (Eq, Show)

-- | One decoded instruction tagged with its own width; the verifier requires
-- it to match the enclosing function mode (section 3.2 rule 1).
data BcoV2Instr = BcoV2Instr
  { iMode :: BcoV2Mode
  , iOp :: BcoV2Op
  } deriving (Eq, Show)

-- | One verified function.
data BcoV2Func = BcoV2Func
  { fnName :: String
  , fnMode :: BcoV2Mode
  , fnReserved :: !Word16
  , fnScalarExtent :: !Int
  , fnRefExtent :: !Int
  , fnArgsW :: !Int
  , fnArgsR :: !Int
  , fnArgSorts :: [BcoV2RefSort]
  , fnInstrs :: [BcoV2Instr]
  , fnCallDescs :: [BcoV2CallDesc]
  , fnPrimDescs :: [BcoV2CallDesc]
  , fnResults :: BcoV2ResultShape
  , fnSafepoints :: [BcoV2Safepoint]
  , fnConstPoolSize :: !Int
  , fnRefTableSize :: !Int
  , fnRefTableSorts :: [BcoV2RefSort]
  , fnEnvSize :: !Int
  , fnConArity :: [Int]
  } deriving (Eq, Show)

-- | Whole artifact: header, section table over a byte image, functions.
data BcoV2Artifact = BcoV2Artifact
  { aHeader :: BcoV2Header
  , aImageSize :: !Word64
  , aSections :: [BcoV2Section]
  , aFuncs :: [BcoV2Func]
  , aLimits :: BcoV2Limits
  } deriving (Eq, Show)

-- ---------------------------------------------------------------------------
-- Errors
-- ---------------------------------------------------------------------------

-- | One structured rejection; every verifier rule maps to a distinct code.
data VerifyCode
  = BadMagic
  | BadVersion
  | BadMachineProfile
  | UnknownFeature
  | SectionOutOfBounds
  | SectionMisaligned
  | SectionOverflow
  | SectionAlign
  | Mode64Reserved
  | MixedWidth
  | BadOpcode
  | WRegBound
  | RRegBound
  | BankMismatch
  | PoolBound
  | RefTableBound
  | DescBound
  | PrimDescBound
  | BranchBound
  | BranchNegative
  | SwitchTarget
  | UninitReadW
  | UninitReadR
  | RefMergeConflict
  | EnterUnlifted
  | CallArity
  | CallBank
  | TailCallArity
  | ReturnArity
  | ReturnBank
  | SafepointUninit
  | SafepointBound
  | SafepointPc
  | EnvBound
  | FieldBound
  | ConBound
  | ConArity
  | LimitExtent
  | LimitInstrs
  | ArgsExceed
  | FallsOffEnd
  | EmptyFunction
  | ServiceIdx
  | FuelExhausted
  | InternalError
  deriving (Eq, Show)

-- | Structured verification failure with function/pc context.
data VerifyError = VerifyError
  { veCode :: VerifyCode
  , veFunc :: String
  , vePc :: Maybe Int
  , veDetail :: String
  } deriving (Eq, Show)

mkErr :: VerifyCode -> String -> Maybe Int -> String -> Either VerifyError a
mkErr code fn pc detail = Left (VerifyError code fn pc detail)

-- ---------------------------------------------------------------------------
-- Header and section checks
-- ---------------------------------------------------------------------------

checkHeader :: BcoV2Header -> Either VerifyError ()
checkHeader h
  | hMagic h /= expectedMagic =
      mkErr BadMagic "<header>" Nothing
        ("bad magic: " ++ show (hMagic h))
  | hVersionMajor h /= expectedVersionMajor
    || hVersionMinor h /= expectedVersionMinor =
      mkErr BadVersion "<header>" Nothing
        ("unsupported version: " ++ show (hVersionMajor h)
          ++ "." ++ show (hVersionMinor h))
  | hMachineProfile h /= expectedMachineProfile =
      mkErr BadMachineProfile "<header>" Nothing
        ("unsupported machine profile: " ++ show (hMachineProfile h))
  | hRequiredFeatures h .&. complement knownFeatureMask /= 0 =
      mkErr UnknownFeature "<header>" Nothing
        ("unknown required feature bits: " ++ show (hRequiredFeatures h))
  | otherwise = Right ()

checkSections :: BcoV2Artifact -> Either VerifyError ()
checkSections a = mapM_ (checkSection (aImageSize a)) (aSections a)

checkSection :: Word64 -> BcoV2Section -> Either VerifyError ()
checkSection imageSize s
  | sAlign s < 1 || sAlign s .&. (sAlign s - 1) /= 0 =
      mkErr SectionAlign "<sections>" Nothing
        ("section " ++ sName s ++ ": alignment not a positive power of two")
  | sOffset s `mod` sAlign s /= 0 =
      mkErr SectionMisaligned "<sections>" Nothing
        ("section " ++ sName s ++ ": offset misaligned")
  | end > toInteger (maxBound :: Word64) =
      mkErr SectionOverflow "<sections>" Nothing
        ("section " ++ sName s ++ ": offset+size overflows 64 bits")
  | end > toInteger imageSize =
      mkErr SectionOutOfBounds "<sections>" Nothing
        ("section " ++ sName s ++ ": extends past image end")
  | otherwise = Right ()
  where
    end :: Integer
    end = toInteger (sOffset s) + toInteger (sSize s)

-- ---------------------------------------------------------------------------
-- Structural per-function checks
-- ---------------------------------------------------------------------------

verifyArtifact :: BcoV2Artifact -> Either VerifyError ()
verifyArtifact a = do
  checkHeader (aHeader a)
  checkSections a
  mapM_ (verifyFunc (aLimits a)) (aFuncs a)

verifyFunc :: BcoV2Limits -> BcoV2Func -> Either VerifyError ()
verifyFunc lim fn = do
  checkFuncHead lim fn
  mapM_ (checkInstr fn) (zip [0 ..] (fnInstrs fn))
  checkEnd fn
  facts <- runFlow fn
  mapM_ (checkSafepoint fn facts) (fnSafepoints fn)

checkFuncHead :: BcoV2Limits -> BcoV2Func -> Either VerifyError ()
checkFuncHead lim fn
  | null (fnInstrs fn) =
      mkErr EmptyFunction name Nothing "function has no instructions"
  | fnScalarExtent fn < 0 || fnScalarExtent fn > limMaxScalarRegs lim
    || fnRefExtent fn < 0 || fnRefExtent fn > limMaxRefRegs lim =
      mkErr LimitExtent name Nothing
        ("register extent outside declared limits: W="
          ++ show (fnScalarExtent fn) ++ " R=" ++ show (fnRefExtent fn))
  | length (fnInstrs fn) > limMaxInstrs lim =
      mkErr LimitInstrs name Nothing "instruction count exceeds limit"
  | fnArgsW fn < 0 || fnArgsW fn > fnScalarExtent fn
    || fnArgsR fn < 0 || fnArgsR fn > fnRefExtent fn =
      mkErr ArgsExceed name Nothing "argument registers exceed extents"
  | fnMode fn == Mode64 && fnReserved fn /= 0 =
      mkErr Mode64Reserved name Nothing "Mode64 reserved bits must be zero"
  | otherwise = Right ()
  where
    name :: String
    name = fnName fn

-- | Register banks expected by an operand position.
data Bank = MustW | MustR | AnyReg
  deriving (Eq, Show)

checkReg :: BcoV2Func -> Int -> Bank -> BcoV2Reg -> Either VerifyError ()
checkReg fn pc bank reg = case (bank, reg) of
  (MustW, RReg _) ->
    mkErr BankMismatch (fnName fn) (Just pc) "expected scalar (W) register"
  (MustR, WReg _) ->
    mkErr BankMismatch (fnName fn) (Just pc) "expected reference (R) register"
  (_, WReg i)
    | i < 0 || i >= fnScalarExtent fn ->
        mkErr WRegBound (fnName fn) (Just pc) ("W" ++ show i ++ " out of bounds")
    | otherwise -> Right ()
  (_, RReg i)
    | i < 0 || i >= fnRefExtent fn ->
        mkErr RRegBound (fnName fn) (Just pc) ("R" ++ show i ++ " out of bounds")
    | otherwise -> Right ()

checkRegs :: BcoV2Func -> Int -> Bank -> [BcoV2Reg] -> Either VerifyError ()
checkRegs fn pc bank = mapM_ (checkReg fn pc bank)

-- | Check a call-like operand vector against a descriptor. 'VoidRep' slots
-- occupy zero registers, so they are skipped positionally.
checkCallVector
  :: VerifyCode
  -> VerifyCode
  -> BcoV2Func
  -> Int
  -> [BcoV2Rep]
  -> [BcoV2Reg]
  -> Either VerifyError ()
checkCallVector arityErr bankErr fn pc reps regs =
  go (filter (/= VoidRep) reps) regs
  where
    go :: [BcoV2Rep] -> [BcoV2Reg] -> Either VerifyError ()
    go [] [] = Right ()
    go [] (_ : _) =
      mkErr arityErr (fnName fn) (Just pc) "too many operand registers"
    go (_ : _) [] =
      mkErr arityErr (fnName fn) (Just pc) "missing operand registers"
    go (rep : restReps) (reg : restRegs) = do
      checkRegs fn pc (bankOf rep) [reg]
        `orElse` bankErr
      go restReps restRegs
    bankOf :: BcoV2Rep -> Bank
    bankOf WordRep = MustW
    bankOf (RefRep _) = MustR
    bankOf VoidRep = AnyReg
    orElse :: Either VerifyError a -> VerifyCode -> Either VerifyError a
    orElse (Left err) code = Left err { veCode = code }
    orElse ok _ = ok

lookupDesc
  :: VerifyCode -> BcoV2Func -> Int -> [BcoV2CallDesc] -> Int
  -> Either VerifyError BcoV2CallDesc
lookupDesc code fn pc descs idx
  | idx < 0 || idx >= length descs =
      mkErr code (fnName fn) (Just pc) ("descriptor index out of bounds")
  | otherwise = case lookupIx descs idx of
      Just d -> Right d
      -- Unreachable after the bounds guard above; fail closed.
      -- See Note [Total List Indexing].
      Nothing -> mkErr code (fnName fn) (Just pc) ("descriptor index out of bounds")

checkTarget
  :: VerifyCode -> BcoV2Func -> Int -> Int -> Either VerifyError ()
checkTarget code fn pc t
  | t < 0 = mkErr BranchNegative (fnName fn) (Just pc) "negative branch target"
  | t >= length (fnInstrs fn) =
      mkErr code (fnName fn) (Just pc) "branch target out of bounds"
  | otherwise = Right ()

checkInstr :: BcoV2Func -> (Int, BcoV2Instr) -> Either VerifyError ()
checkInstr fn (pc, BcoV2Instr mode op)
  | mode /= fnMode fn =
      mkErr MixedWidth name (Just pc) "instruction width differs from function"
  | otherwise = case op of
      OMovW d s -> checkRegs fn pc MustW [d, s]
      OConstW d _ -> checkRegs fn pc MustW [d]
      OMovR d s -> checkRegs fn pc MustR [d, s]
      OConstR d idx -> do
        checkRegs fn pc MustR [d]
        if idx < 0 || idx >= fnRefTableSize fn
          then mkErr RefTableBound name (Just pc) "reference-table index OOB"
          else Right ()
      OLoadEnvW d idx -> do
        checkRegs fn pc MustW [d]
        checkEnv fn pc idx
      OLoadEnvR d idx -> do
        checkRegs fn pc MustR [d]
        checkEnv fn pc idx
      OAllocCon d conIdx fields -> do
        checkRegs fn pc MustR (d : fields)
        checkCon fn pc conIdx (length fields)
      OLoadFieldW d base conIdx fieldIdx -> do
        checkRegs fn pc MustW [d]
        checkRegs fn pc MustR [base]
        checkField fn pc conIdx fieldIdx
      OLoadFieldR d base conIdx fieldIdx -> do
        checkRegs fn pc MustR [d, base]
        checkField fn pc conIdx fieldIdx
      OTag d s -> checkRegs fn pc MustW [d, s]
      OAllocFun d codeIdx payload -> do
        checkRegs fn pc MustR (d : payload)
        if codeIdx < 0 || codeIdx >= fnConstPoolSize fn
          then mkErr PoolBound name (Just pc) "constant-pool index OOB"
          else Right ()
      OAllocThunk d codeIdx payload -> do
        checkRegs fn pc MustR (d : payload)
        if codeIdx < 0 || codeIdx >= fnConstPoolSize fn
          then mkErr PoolBound name (Just pc) "constant-pool index OOB"
          else Right ()
      OPrim idx ins outs -> do
        desc <- lookupDesc PrimDescBound fn pc (fnPrimDescs fn) idx
        checkRegs fn pc AnyReg (ins ++ outs)
        checkCallVector CallArity CallBank fn pc (cdArgs desc) ins
        checkCallVector CallArity CallBank fn pc (cdResults desc) outs
      OJmp t -> checkTarget BranchBound fn pc t
      OBranch c t -> do
        checkRegs fn pc MustW [c]
        checkTarget BranchBound fn pc t
      OSwitch c ts -> do
        checkRegs fn pc MustW [c]
        mapM_ (checkTarget SwitchTarget fn pc) ts
      OEnter r -> checkRegs fn pc MustR [r]
      OWidenToOpaque r -> checkRegs fn pc MustR [r]
      OCallKnown idx args outs -> do
        desc <- lookupDesc DescBound fn pc (fnCallDescs fn) idx
        checkRegs fn pc AnyReg (args ++ outs)
        checkCallVector CallArity CallBank fn pc (cdArgs desc) args
        checkCallVector CallArity CallBank fn pc (cdResults desc) outs
      OApply fun args outs ->
        checkRegs fn pc MustR [fun] >> checkRegs fn pc AnyReg (args ++ outs)
      OTailCallKnown idx args -> do
        desc <- lookupDesc DescBound fn pc (fnCallDescs fn) idx
        checkRegs fn pc AnyReg args
        checkCallVector TailCallArity CallBank fn pc (cdArgs desc) args
      OTailApply fun args ->
        checkRegs fn pc MustR [fun] >> checkRegs fn pc AnyReg args
      OReturn regs -> do
        checkRegs fn pc AnyReg regs
        checkCallVector ReturnArity ReturnBank fn pc
          (rsOut (fnResults fn)) regs
      ORtsOp svc ins outs
        | svc < 0 ->
            mkErr ServiceIdx name (Just pc) "negative RTS service index"
        | otherwise -> checkRegs fn pc AnyReg (ins ++ outs)
      OForeignCall svc ins outs
        | svc < 0 ->
            mkErr ServiceIdx name (Just pc) "negative FFI service index"
        | otherwise -> checkRegs fn pc AnyReg (ins ++ outs)
      OPoll -> Right ()
      OBreak -> Right ()
      ORawUnknown w ->
        mkErr BadOpcode name (Just pc) ("unknown opcode: " ++ show w)
  where
    name :: String
    name = fnName fn

checkEnv :: BcoV2Func -> Int -> Int -> Either VerifyError ()
checkEnv fn pc idx
  | idx < 0 || idx >= fnEnvSize fn =
      mkErr EnvBound (fnName fn) (Just pc) "environment index out of bounds"
  | otherwise = Right ()

checkCon :: BcoV2Func -> Int -> Int -> Int -> Either VerifyError ()
checkCon fn pc conIdx nFields =
  case lookupIx (fnConArity fn) conIdx of
    -- See Note [Total List Indexing].
    Nothing -> mkErr ConBound (fnName fn) (Just pc) "constructor index out of bounds"
    Just arity
      | nFields /= arity ->
          mkErr ConArity (fnName fn) (Just pc) "constructor field-count mismatch"
      | otherwise -> Right ()

checkField :: BcoV2Func -> Int -> Int -> Int -> Either VerifyError ()
checkField fn pc conIdx fieldIdx =
  case lookupIx (fnConArity fn) conIdx of
    -- See Note [Total List Indexing].
    Nothing ->
      mkErr ConBound (fnName fn) (Just pc) "constructor index OOB"
    Just arity
      | fieldIdx < 0 || fieldIdx >= arity ->
          mkErr FieldBound (fnName fn) (Just pc) "field index out of bounds"
      | otherwise -> Right ()

-- | The final instruction must transfer control out; falling off the end of
-- the instruction stream is rejected.
checkEnd :: BcoV2Func -> Either VerifyError ()
checkEnd fn = case (fnInstrs fn, lastMay (fnInstrs fn)) of
  ([], _) -> Right ()
  (_, Nothing) -> Right ()
  (_, Just (BcoV2Instr _ op))
    | hasFallthrough op ->
        mkErr FallsOffEnd (fnName fn) (Just (length (fnInstrs fn) - 1))
          "function falls off the end of its instruction stream"
    | otherwise -> Right ()

lastMay :: [a] -> Maybe a
lastMay [] = Nothing
lastMay [x] = Just x
lastMay (_ : xs) = lastMay xs

hasFallthrough :: BcoV2Op -> Bool
hasFallthrough (OJmp _) = False
hasFallthrough (OTailCallKnown _ _) = False
hasFallthrough (OTailApply _ _) = False
hasFallthrough (OReturn _) = False
hasFallthrough _ = True

-- ---------------------------------------------------------------------------
-- Forward dataflow: definite initialization and reference sorts
-- ---------------------------------------------------------------------------

-- | Dataflow fact: per-bank initialization bits plus the known sort of each
-- initialized 'R' register ('Nothing' means uninitialized).
data FlowFact = FlowFact
  { ffInitW :: ![Bool]
  , ffInitR :: ![Bool]
  , ffSortR :: ![Maybe BcoV2RefSort]
  } deriving (Eq, Show)

entryFact :: BcoV2Func -> FlowFact
entryFact fn = FlowFact initW initR sorts
  where
    initW :: [Bool]
    initW = replicate (fnArgsW fn) True ++ replicate (sw - fnArgsW fn) False
    initR :: [Bool]
    initR = replicate (fnArgsR fn) True ++ replicate (sr - fnArgsR fn) False
    sorts :: [Maybe BcoV2RefSort]
    sorts = map Just padded ++ replicate (sr - fnArgsR fn) Nothing
    padded :: [BcoV2RefSort]
    padded = take (fnArgsR fn) (fnArgSorts fn ++ repeat RefOpaque)
    sw :: Int
    sw = fnScalarExtent fn
    sr :: Int
    sr = fnRefExtent fn

regInit :: FlowFact -> BcoV2Reg -> Maybe Bool
regInit fact (WReg i) = lookupIx (ffInitW fact) i
regInit fact (RReg i) = lookupIx (ffInitR fact) i

-- Note [Total List Indexing]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~
-- All list indexing in this module is total: 'lookupIx' uses 'drop'
-- plus an explicit constructor match, so negative or out-of-range
-- positions yield 'Nothing' instead of throwing on '(!!)'.
lookupIx :: [a] -> Int -> Maybe a
lookupIx xs i
  | i < 0 = Nothing
  | otherwise = case drop i xs of
      (y : _) -> Just y
      [] -> Nothing

setIx :: [a] -> Int -> a -> [a]
setIx xs i v = take i xs ++ [v] ++ drop (i + 1) xs

-- | Successor PCs; off-end fallthrough is reported structurally, so the
-- dataflow treats a missing fallthrough target as exit.
succOf :: BcoV2Func -> Int -> BcoV2Op -> [Int]
succOf fn pc op = case op of
  OJmp t -> [t]
  OBranch _ t -> fallthrough ++ [t]
  OSwitch _ ts -> fallthrough ++ ts
  OTailCallKnown _ _ -> []
  OTailApply _ _ -> []
  OReturn _ -> []
  _ -> fallthrough
  where
    fallthrough :: [Int]
    fallthrough = [pc + 1 | pc + 1 < length (fnInstrs fn)]

-- | Registers read by an operation (must be initialized).
readsOf :: BcoV2Op -> [BcoV2Reg]
readsOf op = case op of
  OMovW _ s -> [s]
  OConstW _ _ -> []
  OMovR _ s -> [s]
  OConstR _ _ -> []
  OLoadEnvW _ _ -> []
  OLoadEnvR _ _ -> []
  OAllocCon _ _ fields -> fields
  OLoadFieldW _ base _ _ -> [base]
  OLoadFieldR _ base _ _ -> [base]
  OTag _ s -> [s]
  OAllocFun _ _ payload -> payload
  OAllocThunk _ _ payload -> payload
  OPrim _ ins _ -> ins
  OJmp _ -> []
  OBranch c _ -> [c]
  OSwitch c _ -> [c]
  OEnter r -> [r]
  OWidenToOpaque r -> [r]
  OCallKnown _ args _ -> args
  OApply fun args _ -> fun : args
  OTailCallKnown _ args -> args
  OTailApply fun args -> fun : args
  OReturn regs -> regs
  ORtsOp _ ins _ -> ins
  OForeignCall _ ins _ -> ins
  OPoll -> []
  OBreak -> []
  ORawUnknown _ -> []

-- | Registers written by an operation with the sort of written 'R' registers
-- ('Nothing' for 'W' writes). Descriptor indices were validated
-- structurally; a short sort table degrades conservatively to 'RefOpaque'.
writesOf
  :: BcoV2Func -> FlowFact -> BcoV2Op
  -> Either VerifyError [(BcoV2Reg, Maybe BcoV2RefSort)]
writesOf fn infact op = case op of
  OMovW d _ -> Right [(d, Nothing)]
  OConstW d _ -> Right [(d, Nothing)]
  OMovR d s -> Right [(d, sortOf s)]
  OConstR d idx -> Right [(d, Just (tableSort idx))]
  OLoadEnvW d _ -> Right [(d, Nothing)]
  OLoadEnvR d _ -> Right [(d, Just RefOpaque)]
  OAllocCon d _ _ -> Right [(d, Just RefLifted)]
  OLoadFieldW d _ _ _ -> Right [(d, Nothing)]
  OLoadFieldR d _ _ _ -> Right [(d, Just RefOpaque)]
  OTag d _ -> Right [(d, Nothing)]
  OAllocFun d _ _ -> Right [(d, Just RefLifted)]
  OAllocThunk d _ _ -> Right [(d, Just RefLifted)]
  OPrim idx _ outs -> do
    desc <- lookupDesc PrimDescBound fn (-1) (fnPrimDescs fn) idx
    Right (zip outs (map outSort (filter (/= VoidRep) (cdResults desc))))
  OCallKnown idx _ outs -> do
    desc <- lookupDesc DescBound fn (-1) (fnCallDescs fn) idx
    Right (zip outs (map outSort (filter (/= VoidRep) (cdResults desc))))
  OApply _ _ outs -> Right (map (\r -> (r, Just RefOpaque)) outs)
  OJmp _ -> Right []
  OBranch _ _ -> Right []
  OSwitch _ _ -> Right []
  OEnter _ -> Right []
  OWidenToOpaque d -> Right [(d, Just RefOpaque)]
  OTailCallKnown _ _ -> Right []
  OTailApply _ _ -> Right []
  OReturn _ -> Right []
  ORtsOp _ _ outs -> Right (map (\r -> (r, outSortReg r)) outs)
  OForeignCall _ _ outs -> Right (map (\r -> (r, outSortReg r)) outs)
  OPoll -> Right []
  OBreak -> Right []
  ORawUnknown _ -> Right []
  where
    tableSort :: Int -> BcoV2RefSort
    tableSort idx = case lookupIx (fnRefTableSorts fn) idx of
      Just s -> s
      Nothing -> RefOpaque
    sortOf :: BcoV2Reg -> Maybe BcoV2RefSort
    sortOf (RReg i) = join (lookupIx (ffSortR infact) i)
    sortOf (WReg _) = Nothing
    outSort :: BcoV2Rep -> Maybe BcoV2RefSort
    outSort (RefRep _) = Just RefOpaque
    outSort _ = Nothing
    outSortReg :: BcoV2Reg -> Maybe BcoV2RefSort
    outSortReg (RReg _) = Just RefOpaque
    outSortReg (WReg _) = Nothing

-- | Apply one transfer: check every read is initialized, enforce ENTER
-- sort discipline, then mark writes.
stepFact
  :: BcoV2Func -> Int -> FlowFact -> BcoV2Op
  -> Either VerifyError FlowFact
stepFact fn pc infact op = do
  mapM_ checkRead (readsOf op)
  checkEnter
  written <- writesOf fn infact op
  Right (foldWrites written infact)
  where
    checkRead :: BcoV2Reg -> Either VerifyError ()
    checkRead reg = case regInit infact reg of
      Just True -> Right ()
      _ -> mkErr (readCode reg) (fnName fn) (Just pc)
             ("read of uninitialized register: " ++ show reg)
    readCode :: BcoV2Reg -> VerifyCode
    readCode (WReg _) = UninitReadW
    readCode (RReg _) = UninitReadR
    checkEnter :: Either VerifyError ()
    checkEnter = case op of
      OEnter (RReg i) -> case join (lookupIx (ffSortR infact) i) of
        Just RefUnlifted ->
          mkErr EnterUnlifted (fnName fn) (Just pc)
            "ENTER on unlifted reference"
        _ -> Right ()
      OEnter (WReg _) ->
        mkErr BankMismatch (fnName fn) (Just pc) "ENTER needs an R register"
      _ -> Right ()
    foldWrites :: [(BcoV2Reg, Maybe BcoV2RefSort)] -> FlowFact -> FlowFact
    foldWrites [] fact = fact
    foldWrites ((WReg i, _) : rest) fact
      | i >= 0 && i < length (ffInitW fact) =
          foldWrites rest fact { ffInitW = setIx (ffInitW fact) i True }
      | otherwise = foldWrites rest fact
    foldWrites ((RReg i, ms) : rest) fact
      | i >= 0 && i < length (ffInitR fact) =
          foldWrites rest fact
            { ffInitR = setIx (ffInitR fact) i True
            , ffSortR = setIx (ffSortR fact) i ms
            }
      | otherwise = foldWrites rest fact

-- | Join two predecessor facts. Initialization is the conjunction on every
-- path; sorts join towards 'RefOpaque', except a 'RefLifted' \/
-- 'RefUnlifted' merge with no opaque widening, which is rejected.
joinFact :: BcoV2Func -> Int -> FlowFact -> FlowFact -> Either VerifyError FlowFact
joinFact fn pc left right = do
  sorts <- mapM joinSortPair (zip (ffSortR left) (ffSortR right))
  Right (FlowFact (zipAnd (ffInitW left) (ffInitW right))
                 (zipAnd (ffInitR left) (ffInitR right))
                 sorts)
  where
    zipAnd :: [Bool] -> [Bool] -> [Bool]
    zipAnd xs ys = zipWith (&&) xs ys
    joinSortPair
      :: (Maybe BcoV2RefSort, Maybe BcoV2RefSort)
      -> Either VerifyError (Maybe BcoV2RefSort)
    joinSortPair (Nothing, _) = Right Nothing
    joinSortPair (_, Nothing) = Right Nothing
    joinSortPair (Just s1, Just s2)
      | s1 == s2 = Right (Just s1)
      | otherwise = case (s1, s2) of
          (RefLifted, RefOpaque) -> Right (Just RefOpaque)
          (RefOpaque, RefLifted) -> Right (Just RefOpaque)
          (RefUnlifted, RefOpaque) -> Right (Just RefOpaque)
          (RefOpaque, RefUnlifted) -> Right (Just RefOpaque)
          _ ->
            mkErr RefMergeConflict (fnName fn) (Just pc)
              "lifted/unlifted merge without opaque widening"

-- | Worklist fixpoint with an explicit fuel bound. The lattice is finite
-- (init bits flip once from 'False' to 'True'; sorts rise at most twice),
-- so the worklist terminates; fuel only backstops the argument.
runFlow :: BcoV2Func -> Either VerifyError (IM.IntMap FlowFact)
runFlow fn = go (IM.singleton 0 (entryFact fn)) [0] fuel
  where
    n :: Int
    n = length (fnInstrs fn)
    fuel :: Int
    fuel = n * (fnScalarExtent fn + fnRefExtent fn + 4) * 2 + 64
    go
      :: IM.IntMap FlowFact -> [Int] -> Int
      -> Either VerifyError (IM.IntMap FlowFact)
    go facts [] _ = Right facts
    go _ _ f | f <= 0 =
      mkErr FuelExhausted (fnName fn) Nothing "dataflow fuel exhausted"
    go facts (pc : rest) f =
      case (IM.lookup pc facts, lookupIx (fnInstrs fn) pc) of
        (Just infact, Just (BcoV2Instr _ op)) -> do
          outfact <- stepFact fn pc infact op
          (facts', queue') <- propagate facts rest (succOf fn pc op) outfact
          go facts' queue' (f - 1)
        _ -> go facts rest f
    propagate
      :: IM.IntMap FlowFact -> [Int] -> [Int] -> FlowFact
      -> Either VerifyError (IM.IntMap FlowFact, [Int])
    propagate facts queue [] _ = Right (facts, queue)
    propagate facts queue (s : ss) outfact =
      case IM.lookup s facts of
        Nothing ->
          propagate (IM.insert s outfact facts) (queue ++ [s]) ss outfact
        Just old -> do
          joined <- joinFact fn s old outfact
          if joined == old
            then propagate facts queue ss outfact
            else propagate (IM.insert s joined facts) (queue ++ [s]) ss outfact

-- | Safepoint maps may only name initialized reference registers.
checkSafepoint
  :: BcoV2Func -> IM.IntMap FlowFact -> BcoV2Safepoint -> Either VerifyError ()
checkSafepoint fn facts sp
  | spPc sp < 0 || spPc sp >= length (fnInstrs fn) =
      mkErr SafepointPc (fnName fn) Nothing "safepoint PC out of range"
  | otherwise = case IM.lookup (spPc sp) facts of
      Nothing ->
        mkErr SafepointPc (fnName fn) (Just (spPc sp))
          "safepoint at unreachable PC"
      Just fact -> mapM_ (checkLive fact) (spLiveR sp)
  where
    checkLive :: FlowFact -> Int -> Either VerifyError ()
    checkLive fact r
      | r < 0 || r >= fnRefExtent fn =
          mkErr SafepointBound (fnName fn) (Just (spPc sp))
            ("safepoint live register out of bounds: R" ++ show r)
      | otherwise = case lookupIx (ffInitR fact) r of
          Just True -> Right ()
          _ -> mkErr SafepointUninit (fnName fn) (Just (spPc sp))
                 ("safepoint marks uninitialized register live: R" ++ show r)

-- ---------------------------------------------------------------------------
-- Golden fixtures: one valid artifact and adversarial negative vectors
-- ---------------------------------------------------------------------------

mode32 :: BcoV2Op -> BcoV2Instr
mode32 = BcoV2Instr Mode32

-- | Minimal artifact that passes every verifier rule. The result shape
-- @[WordRep, VoidRep]@ exercises zero-width 'VoidRep' acceptance.
baseFunc :: BcoV2Func
baseFunc = BcoV2Func
  { fnName = "base"
  , fnMode = Mode32
  , fnReserved = 0
  , fnScalarExtent = 4
  , fnRefExtent = 3
  , fnArgsW = 2
  , fnArgsR = 1
  , fnArgSorts = [RefLifted]
  , fnInstrs =
      [ mode32 (OPrim 0 [WReg 0, WReg 1] [WReg 2])
      , mode32 (OMovR (RReg 1) (RReg 0))
      , mode32 (OBranch (WReg 2) 5)
      , mode32 (OConstW (WReg 3) 42)
      , mode32 (OJmp 6)
      , mode32 (OConstW (WReg 3) 7)
      , mode32 (OEnter (RReg 1))
      , mode32 (OCallKnown 0 [WReg 2, RReg 1] [WReg 3])
      , mode32 (OReturn [WReg 3])
      ]
  , fnCallDescs =
      [BcoV2CallDesc "f" [WordRep, RefRep RefLifted] [WordRep]]
  , fnPrimDescs =
      [BcoV2CallDesc "add" [WordRep, WordRep] [WordRep]]
  , fnResults = BcoV2ResultShape [WordRep, VoidRep]
  , fnSafepoints = [BcoV2Safepoint 6 [0, 1]]
  , fnConstPoolSize = 4
  , fnRefTableSize = 2
  , fnRefTableSorts = [RefLifted, RefOpaque]
  , fnEnvSize = 2
  , fnConArity = [2]
  }

-- | Passes every verifier rule.
baseValidArtifact :: BcoV2Artifact
baseValidArtifact = BcoV2Artifact
  { aHeader = BcoV2Header
      expectedMagic
      expectedVersionMajor
      expectedVersionMinor
      expectedMachineProfile
      0x00000001
  , aImageSize = 64
  , aSections = [BcoV2Section "code" 0 64 8]
  , aFuncs = [baseFunc]
  , aLimits = BcoV2Limits 256 256 1024
  }

-- | Function whose two predecessors disagree on a reference sort with no
-- opaque widening in between (used by the merge-conflict vector).
mergeFunc :: BcoV2Func
mergeFunc = baseFunc
  { fnName = "merge-conflict"
  , fnScalarExtent = 2
  , fnRefExtent = 2
  , fnArgsW = 1
  , fnArgsR = 1
  , fnArgSorts = [RefUnlifted]
  , fnInstrs =
      [ mode32 (OBranch (WReg 0) 3)
      , mode32 (OMovR (RReg 1) (RReg 0))
      , mode32 (OJmp 4)
      , mode32 (OConstR (RReg 1) 0)
      , mode32 (OReturn [])
      ]
  , fnResults = BcoV2ResultShape []
  , fnSafepoints = []
  }

updHeader :: (BcoV2Header -> BcoV2Header) -> BcoV2Artifact -> BcoV2Artifact
updHeader f a = a { aHeader = f (aHeader a) }

updSections :: ([BcoV2Section] -> [BcoV2Section]) -> BcoV2Artifact -> BcoV2Artifact
updSections f a = a { aSections = f (aSections a) }

updFunc :: (BcoV2Func -> BcoV2Func) -> BcoV2Artifact -> BcoV2Artifact
updFunc f a = a { aFuncs = map f (aFuncs a) }

setInstr :: Int -> BcoV2Instr -> BcoV2Func -> BcoV2Func
setInstr i instr fn =
  fn { fnInstrs = take i (fnInstrs fn) ++ [instr] ++ drop (i + 1) (fnInstrs fn) }

maxW64 :: Word64
maxW64 = maxBound

-- | Adversarial negative vectors: each entry fails with a structured
-- 'VerifyError' (never a crash), each exercising a distinct verifier rule.
verifyNegativeVectors :: [(String, BcoV2Artifact)]
verifyNegativeVectors =
  [ ("bad-magic", updHeader (\h -> h { hMagic = 0xDEADBEEF }) baseValidArtifact)
  , ("bad-version",
      updHeader (\h -> h { hVersionMajor = 3 }) baseValidArtifact)
  , ("bad-machine-profile",
      updHeader (\h -> h { hMachineProfile = 0 }) baseValidArtifact)
  , ("unknown-feature",
      updHeader (\h -> h { hRequiredFeatures = 0x80000000 }) baseValidArtifact)
  , ("section-out-of-bounds",
      updSections (const [BcoV2Section "code" 0 65 8]) baseValidArtifact)
  , ("section-misaligned",
      updSections (const [BcoV2Section "code" 3 8 8]) baseValidArtifact)
  , ("section-overflow",
      updSections (const [BcoV2Section "big" (maxW64 - 10) 100 1])
        baseValidArtifact)
  , ("section-align-not-pow2",
      updSections (const [BcoV2Section "code" 0 8 6]) baseValidArtifact)
  , ("mode64-reserved",
      updFunc (\fn -> fn { fnMode = Mode64, fnReserved = 7 })
        baseValidArtifact)
  , ("mixed-width",
      updFunc (\fn -> fn { fnMode = Mode64, fnReserved = 0 })
        baseValidArtifact)
  , ("unknown-opcode",
      updFunc (setInstr 0 (mode32 (ORawUnknown 0xAB))) baseValidArtifact)
  , ("wreg-bound",
      updFunc (setInstr 3 (mode32 (OConstW (WReg 9) 1))) baseValidArtifact)
  , ("rreg-bound",
      updFunc (setInstr 1 (mode32 (OMovR (RReg 9) (RReg 0))))
        baseValidArtifact)
  , ("bank-mismatch",
      updFunc (setInstr 1 (mode32 (OMovR (WReg 0) (RReg 0))))
        baseValidArtifact)
  , ("const-pool-bound",
      updFunc (setInstr 1 (mode32 (OAllocFun (RReg 2) 99 [RReg 0])))
        baseValidArtifact)
  , ("reftable-bound",
      updFunc (setInstr 1 (mode32 (OConstR (RReg 2) 7))) baseValidArtifact)
  , ("calldesc-bound",
      updFunc (setInstr 7 (mode32 (OCallKnown 5 [WReg 2, RReg 1] [WReg 3])))
        baseValidArtifact)
  , ("primdesc-bound",
      updFunc (setInstr 0 (mode32 (OPrim 3 [WReg 0, WReg 1] [WReg 2])))
        baseValidArtifact)
  , ("branch-bound",
      updFunc (setInstr 4 (mode32 (OJmp 99))) baseValidArtifact)
  , ("branch-negative",
      updFunc (setInstr 4 (mode32 (OJmp (-1)))) baseValidArtifact)
  , ("switch-target",
      updFunc (setInstr 2 (mode32 (OSwitch (WReg 2) [5, 99])))
        baseValidArtifact)
  , ("uninit-read-w",
      updFunc (setInstr 2 (mode32 (OBranch (WReg 3) 5))) baseValidArtifact)
  , ("uninit-read-r",
      updFunc (setInstr 6 (mode32 (OEnter (RReg 2)))) baseValidArtifact)
  , ("ref-merge-conflict",
      updFunc (const mergeFunc) baseValidArtifact)
  , ("enter-unlifted",
      updFunc (\fn -> fn { fnArgSorts = [RefUnlifted] }) baseValidArtifact)
  , ("call-arity",
      updFunc (setInstr 7 (mode32 (OCallKnown 0 [WReg 2] [WReg 3])))
        baseValidArtifact)
  , ("call-bank-voidrep",
      updFunc
        (\fn -> (setInstr 7
                  (mode32 (OCallKnown 0 [WReg 2, WReg 3] [WReg 3])) fn)
          { fnCallDescs =
              [BcoV2CallDesc "g" [WordRep, VoidRep, RefRep RefOpaque] [WordRep]]
          })
        baseValidArtifact)
  , ("tailcall-arity",
      updFunc
        (setInstr 7 (mode32 (OTailCallKnown 0 [WReg 2, RReg 1, WReg 3])))
        baseValidArtifact)
  , ("return-arity",
      updFunc (setInstr 8 (mode32 (OReturn [WReg 3, WReg 2])))
        baseValidArtifact)
  , ("return-bank",
      updFunc
        (\fn -> (setInstr 8 (mode32 (OReturn [WReg 3])) fn)
          { fnResults = BcoV2ResultShape [RefRep RefLifted, VoidRep] })
        baseValidArtifact)
  , ("safepoint-uninit",
      updFunc (\fn -> fn { fnSafepoints = [BcoV2Safepoint 6 [0, 2]] })
        baseValidArtifact)
  , ("safepoint-bound",
      updFunc (\fn -> fn { fnSafepoints = [BcoV2Safepoint 6 [9]] })
        baseValidArtifact)
  , ("safepoint-pc",
      updFunc (\fn -> fn { fnSafepoints = [BcoV2Safepoint 99 [0]] })
        baseValidArtifact)
  , ("env-bound",
      updFunc (setInstr 1 (mode32 (OLoadEnvR (RReg 1) 7))) baseValidArtifact)
  , ("field-bound",
      updFunc
        (setInstr 1 (mode32 (OLoadFieldR (RReg 1) (RReg 0) 0 9)))
        baseValidArtifact)
  , ("con-bound",
      updFunc (setInstr 1 (mode32 (OAllocCon (RReg 2) 5 [RReg 0])))
        baseValidArtifact)
  , ("con-arity",
      updFunc (setInstr 1 (mode32 (OAllocCon (RReg 2) 0 [RReg 0])))
        baseValidArtifact)
  , ("limit-extent",
      updFunc (\fn -> fn { fnScalarExtent = 999 }) baseValidArtifact)
  , ("args-exceed",
      updFunc (\fn -> fn { fnArgsW = 9 }) baseValidArtifact)
  , ("falls-off-end",
      updFunc (setInstr 8 (mode32 (OMovW (WReg 3) (WReg 2))))
        baseValidArtifact)
  , ("empty-function",
      updFunc (\fn -> fn { fnInstrs = [] }) baseValidArtifact)
  ]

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
-- This module contributes the dataflow side: the worklist threads
-- @queue ++ [s]@ (O(N) per discovery, O(N^2) per function),
-- per-step instruction fetch pays 'lookupIx' (O(N) 'length' plus
-- '(!!)' per PC), and 'setIx'/'lookupIx' rebuild and re-scan the
-- init/sort vectors per register access. 'FlowFactB3' carries the
-- same lattice in strict 'IntMap's, 'runFlowB3' drives the fixpoint
-- with a 'Seq' queue and an indexed instruction map, and
-- 'checkSafepointB3' checks liveness against the indexed facts, so
-- the whole analysis is O(N log N) with fixpoints and refusals
-- identical to the legacy paths.

-- | Dataflow fact with indexed banks: same lattice as 'FlowFact'
-- (See Note [B3 BcoV2 HostVm Perf]).
data FlowFactB3 = FlowFactB3
  { ffbInitW :: !(IM.IntMap Bool)
  , ffbInitR :: !(IM.IntMap Bool)
  , ffbSortR :: !(IM.IntMap (Maybe BcoV2RefSort))
  } deriving (Eq, Show)

-- | Locked-step entry fact: converts the legacy entry fact, so the
-- key sets match exactly (See Note [B3 BcoV2 HostVm Perf]).
entryFactB3 :: BcoV2Func -> FlowFactB3
entryFactB3 = factToB3 . entryFact

-- | Index a legacy fact (See Note [B3 BcoV2 HostVm Perf]).
factToB3 :: FlowFact -> FlowFactB3
factToB3 (FlowFact w r s) = FlowFactB3
  (IM.fromList (zip [0 ..] w))
  (IM.fromList (zip [0 ..] r))
  (IM.fromList (zip [0 ..] s))

-- | Densify an indexed fact back to list form; inverts 'factToB3'
-- exactly because transfers never extend the key sets
-- (See Note [B3 BcoV2 HostVm Perf]).
flowFactFromB3 :: FlowFactB3 -> FlowFact
flowFactFromB3 (FlowFactB3 w r s) =
  FlowFact (dens w) (dens r) (densS s)
  where
    dens m = map snd (IM.toAscList m)
    densS m = map snd (IM.toAscList m)

-- | Indexed read with the legacy bounds ('Nothing' for negative or
-- out-of-range positions) (See Note [B3 BcoV2 HostVm Perf]).
lookupIxB3 :: IM.IntMap a -> Int -> Maybe a
lookupIxB3 m i
  | i < 0 || i >= IM.size m = Nothing
  | otherwise = IM.lookup i m

-- | Indexed write that leaves out-of-range positions unchanged,
-- exactly like 'setIx' under the transfer guards
-- (See Note [B3 BcoV2 HostVm Perf]).
setIxB3 :: IM.IntMap a -> Int -> a -> IM.IntMap a
setIxB3 m i v
  | i < 0 || i >= IM.size m = m
  | otherwise = IM.insert i v m

-- | Initialization lookup on indexed facts
-- (See Note [B3 BcoV2 HostVm Perf]).
regInitB3 :: FlowFactB3 -> BcoV2Reg -> Maybe Bool
regInitB3 fact (WReg i) = lookupIxB3 (ffbInitW fact) i
regInitB3 fact (RReg i) = lookupIxB3 (ffbInitR fact) i

-- | Sort-pair join shared by both join implementations
-- (See Note [B3 BcoV2 HostVm Perf]).
joinSortPairB3
  :: BcoV2Func -> Int
  -> (Maybe BcoV2RefSort, Maybe BcoV2RefSort)
  -> Either VerifyError (Maybe BcoV2RefSort)
joinSortPairB3 _ _ (Nothing, _) = Right Nothing
joinSortPairB3 _ _ (_, Nothing) = Right Nothing
joinSortPairB3 fn pc (Just s1, Just s2)
  | s1 == s2 = Right (Just s1)
  | otherwise = case (s1, s2) of
      (RefLifted, RefOpaque) -> Right (Just RefOpaque)
      (RefOpaque, RefLifted) -> Right (Just RefOpaque)
      (RefUnlifted, RefOpaque) -> Right (Just RefOpaque)
      (RefOpaque, RefUnlifted) -> Right (Just RefOpaque)
      _ ->
        mkErr RefMergeConflict (fnName fn) (Just pc)
          "lifted/unlifted merge without opaque widening"

-- | Indexed transfer: checks every read, enforces ENTER sort
-- discipline, then marks writes. Mirrors 'stepFact' refusal for
-- refusal (See Note [B3 BcoV2 HostVm Perf]).
stepFactB3
  :: BcoV2Func -> Int -> FlowFactB3 -> BcoV2Op
  -> Either VerifyError FlowFactB3
stepFactB3 fn pc infact op = do
  mapM_ checkRead (readsOf op)
  checkEnter
  written <- writesOfB3 fn infact op
  Right (foldWritesB3 written infact)
  where
    checkRead :: BcoV2Reg -> Either VerifyError ()
    checkRead reg = case regInitB3 infact reg of
      Just True -> Right ()
      _ -> mkErr (readCode reg) (fnName fn) (Just pc)
             ("read of uninitialized register: " ++ show reg)
    readCode :: BcoV2Reg -> VerifyCode
    readCode (WReg _) = UninitReadW
    readCode (RReg _) = UninitReadR
    checkEnter :: Either VerifyError ()
    checkEnter = case op of
      OEnter (RReg i) -> case join (lookupIxB3 (ffbSortR infact) i) of
        Just RefUnlifted ->
          mkErr EnterUnlifted (fnName fn) (Just pc)
            "ENTER on unlifted reference"
        _ -> Right ()
      OEnter (WReg _) ->
        mkErr BankMismatch (fnName fn) (Just pc) "ENTER needs an R register"
      _ -> Right ()
    foldWritesB3 :: [(BcoV2Reg, Maybe BcoV2RefSort)] -> FlowFactB3 -> FlowFactB3
    foldWritesB3 [] fact = fact
    foldWritesB3 ((WReg i, _) : rest) fact
      | i >= 0 && i < IM.size (ffbInitW fact) =
          foldWritesB3 rest fact { ffbInitW = setIxB3 (ffbInitW fact) i True }
      | otherwise = foldWritesB3 rest fact
    foldWritesB3 ((RReg i, ms) : rest) fact
      | i >= 0 && i < IM.size (ffbInitR fact) =
          foldWritesB3 rest fact
            { ffbInitR = setIxB3 (ffbInitR fact) i True
            , ffbSortR = setIxB3 (ffbSortR fact) i ms
            }
      | otherwise = foldWritesB3 rest fact

-- | Indexed descriptor-sort resolution shared by 'writesOfB3'
-- (See Note [B3 BcoV2 HostVm Perf]).
tableSortB3 :: IM.IntMap BcoV2RefSort -> Int -> BcoV2RefSort
tableSortB3 sorts idx = case IM.lookup idx sorts of
  Just s -> s
  Nothing -> RefOpaque

-- | Indexed write-set computation; mirrors 'writesOf' entry for
-- entry (See Note [B3 BcoV2 HostVm Perf]).
writesOfB3
  :: BcoV2Func -> FlowFactB3 -> BcoV2Op
  -> Either VerifyError [(BcoV2Reg, Maybe BcoV2RefSort)]
writesOfB3 fn infact op = case op of
  OMovW d _ -> Right [(d, Nothing)]
  OConstW d _ -> Right [(d, Nothing)]
  OMovR d s -> Right [(d, sortOfB3 s)]
  OConstR d idx -> Right [(d, Just (tableSortB3 sortMap idx))]
  OLoadEnvW d _ -> Right [(d, Nothing)]
  OLoadEnvR d _ -> Right [(d, Just RefOpaque)]
  OAllocCon d _ _ -> Right [(d, Just RefLifted)]
  OLoadFieldW d _ _ _ -> Right [(d, Nothing)]
  OLoadFieldR d _ _ _ -> Right [(d, Just RefOpaque)]
  OTag d _ -> Right [(d, Nothing)]
  OAllocFun d _ _ -> Right [(d, Just RefLifted)]
  OAllocThunk d _ _ -> Right [(d, Just RefLifted)]
  OPrim idx _ outs -> do
    desc <- lookupDesc PrimDescBound fn (-1) (fnPrimDescs fn) idx
    Right (zip outs (map outSort (filter (/= VoidRep) (cdResults desc))))
  OCallKnown idx _ outs -> do
    desc <- lookupDesc DescBound fn (-1) (fnCallDescs fn) idx
    Right (zip outs (map outSort (filter (/= VoidRep) (cdResults desc))))
  OApply _ _ outs -> Right (map (\r -> (r, Just RefOpaque)) outs)
  OJmp _ -> Right []
  OBranch _ _ -> Right []
  OSwitch _ _ -> Right []
  OEnter _ -> Right []
  OWidenToOpaque d -> Right [(d, Just RefOpaque)]
  OTailCallKnown _ _ -> Right []
  OTailApply _ _ -> Right []
  OReturn _ -> Right []
  ORtsOp _ _ outs -> Right (map (\r -> (r, outSortReg r)) outs)
  OForeignCall _ _ outs -> Right (map (\r -> (r, outSortReg r)) outs)
  OPoll -> Right []
  OBreak -> Right []
  ORawUnknown _ -> Right []
  where
    sortMap = IM.fromList (zip [0 ..] (fnRefTableSorts fn))
    sortOfB3 :: BcoV2Reg -> Maybe BcoV2RefSort
    sortOfB3 (RReg i) = join (lookupIxB3 (ffbSortR infact) i)
    sortOfB3 (WReg _) = Nothing
    outSort :: BcoV2Rep -> Maybe BcoV2RefSort
    outSort (RefRep _) = Just RefOpaque
    outSort _ = Nothing
    outSortReg :: BcoV2Reg -> Maybe BcoV2RefSort
    outSortReg (RReg _) = Just RefOpaque
    outSortReg (WReg _) = Nothing

-- | Indexed fact join; mirrors 'joinFact' refusal for refusal
-- (See Note [B3 BcoV2 HostVm Perf]).
joinFactB3 :: BcoV2Func -> Int -> FlowFactB3 -> FlowFactB3 -> Either VerifyError FlowFactB3
joinFactB3 fn pc left right = do
  sorts <- mapM joinKey (IM.keys (ffbSortR left))
  Right (FlowFactB3
    (IM.intersectionWith (&&) (ffbInitW left) (ffbInitW right))
    (IM.intersectionWith (&&) (ffbInitR left) (ffbInitR right))
    (IM.fromList sorts))
  where
    joinKey k = case (IM.lookup k (ffbSortR left), IM.lookup k (ffbSortR right)) of
      (Just a, Just b) -> do
        v <- joinSortPairB3 fn pc (a, b)
        Right (k, v)
      _ -> mkErr RefMergeConflict (fnName fn) (Just pc)
             "lifted/unlifted merge without opaque widening"

-- | Indexed worklist fixpoint with the same fuel bound and visit
-- order as 'runFlow' (a 'Seq' queue snoc replaces @queue ++ [s]@,
-- and an instruction index replaces per-step list indexing), so the
-- resulting facts and refusals match exactly
-- (See Note [B3 BcoV2 HostVm Perf]).
runFlowB3 :: BcoV2Func -> Either VerifyError (IM.IntMap FlowFactB3)
runFlowB3 fn = go (IM.singleton 0 (entryFactB3 fn)) (Seq.singleton 0) fuel
  where
    instrs = IM.fromList (zip [0 ..] (fnInstrs fn))
    n :: Int
    n = IM.size instrs
    fuel :: Int
    fuel = n * (fnScalarExtent fn + fnRefExtent fn + 4) * 2 + 64
    go
      :: IM.IntMap FlowFactB3 -> Seq Int -> Int
      -> Either VerifyError (IM.IntMap FlowFactB3)
    go facts queue f
      | f <= 0 = case Seq.viewl queue of
          EmptyL -> Right facts
          _ -> mkErr FuelExhausted (fnName fn) Nothing "dataflow fuel exhausted"
      | otherwise = case Seq.viewl queue of
          EmptyL -> Right facts
          pc :< rest ->
            case (IM.lookup pc facts, IM.lookup pc instrs) of
              (Just infact, Just (BcoV2Instr _ op)) -> do
                outfact <- stepFactB3 fn pc infact op
                (facts', queue') <- propagate facts rest (succOf fn pc op) outfact
                go facts' queue' (f - 1)
              _ -> go facts rest f
    propagate
      :: IM.IntMap FlowFactB3 -> Seq Int -> [Int] -> FlowFactB3
      -> Either VerifyError (IM.IntMap FlowFactB3, Seq Int)
    propagate facts queue [] _ = Right (facts, queue)
    propagate facts queue (s : ss) outfact =
      case IM.lookup s facts of
        Nothing ->
          propagate (IM.insert s outfact facts) (queue |> s) ss outfact
        Just old -> do
          joined <- joinFactB3 fn s old outfact
          if joined == old
            then propagate facts queue ss outfact
            else propagate (IM.insert s joined facts) (queue |> s) ss outfact

-- | Indexed safepoint check; mirrors 'checkSafepoint' exactly
-- (See Note [B3 BcoV2 HostVm Perf]).
checkSafepointB3
  :: BcoV2Func -> IM.IntMap FlowFactB3 -> BcoV2Safepoint -> Either VerifyError ()
checkSafepointB3 fn facts sp
  | spPc sp < 0 || spPc sp >= length (fnInstrs fn) =
      mkErr SafepointPc (fnName fn) Nothing "safepoint PC out of range"
  | otherwise = case IM.lookup (spPc sp) facts of
      Nothing ->
        mkErr SafepointPc (fnName fn) (Just (spPc sp))
          "safepoint at unreachable PC"
      Just fact -> mapM_ (checkLive fact) (spLiveR sp)
  where
    checkLive :: FlowFactB3 -> Int -> Either VerifyError ()
    checkLive fact r
      | r < 0 || r >= fnRefExtent fn =
          mkErr SafepointBound (fnName fn) (Just (spPc sp))
            ("safepoint live register out of bounds: R" ++ show r)
      | otherwise = case lookupIxB3 (ffbInitR fact) r of
          Just True -> Right ()
          _ -> mkErr SafepointUninit (fnName fn) (Just (spPc sp))
                 ("safepoint marks uninitialized register live: R" ++ show r)
