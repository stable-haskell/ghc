-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Focused checks for the pure-Haskell classfile writer: a real
-- adapter-built arithmetic method plus a branching method emit
-- deterministic Java 25 bytes whose binary structure parses
-- (magic, version, pool indexing, flags, fields, methods, @Code@
-- and @StackMapTable@ attributes), six negative writer controls
-- refuse, and @--emit-arithmetic-dir@ writes a loadable
-- @hs/main/ArithSample.class@ for a JVM harness. Pure legs only:
-- no @java@ call, no oracle weakening.
module Main (main) where

import Control.Monad (forM_, unless, when)
import Data.Bits (shiftL)
import Data.Char (chr)
import qualified Data.ByteString as BS
import Data.Word (Word8)
import System.Directory (createDirectoryIfMissing)
import System.Environment (getArgs)
import System.FilePath ((</>))
import qualified LinkMetadata as LM
import FinishedBodyAdapter (adaptPureBody)
import FinishedMethod
  ( FinishedMethod (..)
  , FinishedOp (..)
  , InfoKind (..)
  , MethodInfo (..)
  )
import PlanModel
  ( Admission (..)
  , MethodRef (..)
  , Op (..)
  , Plan (..)
  , ReservedSlot (..)
  , SlotDecl (..)
  , SlotType (..)
  , WorkerIdent (..)
  , planGate
  , validatePlan
  )
import ClassFileWriter (writeCodeClass)

main :: IO ()
main = do
  args <- getArgs
  case args of
    [] -> runChecks
    ["--emit-arithmetic-dir", dir] -> emitArithmetic dir
    _ -> ioError (userError "usage: classfile-writer-check [--emit-arithmetic-dir DIR]")

-- ------------------------------------------------------------ samples

docHash :: String
docHash = replicate 64 'a'

srcHash :: String
srcHash = replicate 64 'b'

vIdent :: LM.Identity
vIdent = LM.Identity "binding" "main" "ArithSample" "arith" "v" Nothing Nothing

vWorker :: WorkerIdent
vWorker = WorkerIdent "main" "ArithSample" "arith" "v"

reservedSlots :: [ReservedSlot]
reservedSlots =
  [ ReservedSlot 0 1 TyRef "receiver"
  , ReservedSlot 1 1 TyRef "fiber"
  ]

className :: String
className = "hs/main/ArithSample"

mkPlan :: String -> [SlotDecl] -> [Op] -> Plan
mkPlan mname slots code =
  Plan
    vWorker
    (MethodRef className mname)
    docHash
    srcHash
    reservedSlots
    slots
    code
    (Admission vWorker docHash srcHash planGate)

longSlot :: [SlotDecl]
longSlot = [SlotDecl 2 2 TyLong]

bankRead :: Int -> [Op]
bankRead idx = [OALoad 1, OGetField, OLdcInt (toInteger idx), OLALoad]

-- | The frozen word-bank result write plus @RETURN = 2@: bank @w0@
-- from slot 2, then @ldc_int 2, ireturn@.
bankTail :: [Op]
bankTail =
  [ OALoad 1, OGetField, OLdcInt 0, OLLoad 2, OLAStore
  , OLdcInt 2, OIReturn
  ]

-- | @(w0 + w1) * 3 - 7@ into @w0@: add, scaled multiply, subtract,
-- chained through the word local, then the @RETURN@ tail.
planArith :: Plan
planArith = mkPlan "b0" longSlot
  ( [OLabel "e" [0, 1]]
    ++ bankRead 0 ++ bankRead 1 ++ [OLAdd, OLStore 2]
    ++ [OLLoad 2, OLdcLong 3, OLMul, OLStore 2]
    ++ [OLLoad 2, OLdcLong 7, OLSub, OLStore 2]
    ++ bankTail
  )

-- | Branching equality probe: @1@ when @w0 == w1@ else @0@, through
-- @ifeq@/@goto@/labels plus the @RETURN@ tail.
planBranch :: Plan
planBranch = mkPlan "b1" longSlot
  ( [OLabel "e" [0, 1]]
    ++ bankRead 0 ++ bankRead 1 ++ [OLCmp, OIfeq "t"]
    ++ [OLdcLong 0, OLStore 2, OGoto "done"]
    ++ [OLabel "t" [0, 1], OLdcLong 1, OLStore 2]
    ++ [OLabel "done" [0, 1, 2]]
    ++ bankTail
  )

info0 :: MethodInfo
info0 = MethodInfo 0 Function "b0" 0 0 0 0 0 False

info1 :: MethodInfo
info1 = MethodInfo 1 Function "b1" 0 0 0 0 0 False

adapt :: String -> LM.Identity -> Integer -> [MethodInfo] -> Plan -> IO FinishedMethod
adapt ctx ident label infos plan = do
  case validatePlan plan of
    Left why -> ioError (userError (ctx ++ ": plan refused: " ++ why))
    Right () -> pure ()
  case adaptPureBody ident label infos plan of
    Left why -> ioError (userError (ctx ++ ": adapter refused: " ++ why))
    Right method -> pure method

sampleMethods :: IO [FinishedMethod]
sampleMethods = do
  arith <- adapt "arith" vIdent 0 [info0] planArith
  branch <- adapt "branch" vIdent 1 [info1] planBranch
  pure [arith, branch]

sampleBytes :: IO BS.ByteString
sampleBytes = do
  methods <- sampleMethods
  case writeCodeClass className methods of
    Left why -> ioError (userError ("emission refused: " ++ why))
    Right bytes -> pure bytes

-- ------------------------------------------------------------ classfile parser

pU1 :: [Word8] -> Either String (Int, [Word8])
pU1 (b : rest) = Right (fromIntegral b, rest)
pU1 [] = Left "classfile parser: truncated"

pU2 :: [Word8] -> Either String (Int, [Word8])
pU2 (a : b : rest) = Right (fromIntegral a `shiftL` 8 + fromIntegral b, rest)
pU2 _ = Left "classfile parser: truncated"

pU4 :: [Word8] -> Either String (Integer, [Word8])
pU4 (a : b : c : d : rest) =
  Right (fromIntegral a `shiftL` 24 + fromIntegral b `shiftL` 16
    + fromIntegral c `shiftL` 8 + fromIntegral d, rest)
pU4 _ = Left "classfile parser: truncated"

pBytes :: Int -> [Word8] -> Either String ([Word8], [Word8])
pBytes n input
  | length input >= n = Right (take n input, drop n input)
  | otherwise = Left "classfile parser: truncated"

data CPEnt
  = CP_Utf8 String
  | CP_Int Int
  | CP_Long Integer
  | CP_Skip8
  | CP_Class Int
  | CP_String Int
  | CP_Field Int Int
  | CP_Method Int Int
  | CP_Iface Int Int
  | CP_NT Int Int
  | CP_Handle Int Int
  | CP_MType Int
  | CP_Dyn Int Int
  | CP_ModPack Int
  deriving (Eq, Show)

-- | Parse @cpCount - 1@ slots: @Long@/@Double@ consume two, and the
-- padding index is recorded so the check can prove the 2-slot rule.
parseCP :: Int -> [Word8] -> Either String ([(Int, CPEnt)], [Int], [Word8])
parseCP count input = go 1 input [] []
  where
    go :: Int -> [Word8] -> [(Int, CPEnt)] -> [Int] -> Either String ([(Int, CPEnt)], [Int], [Word8])
    go idx rest acc pads
      | idx >= count = Right (reverse acc, reverse pads, rest)
      | otherwise = do
          (tag, rest1) <- pU1 rest
          case tag of
            1 -> do
              (len, rest2) <- pU2 rest1
              (bytes, rest3) <- pBytes len rest2
              go (idx + 1) rest3 ((idx, CP_Utf8 (decodeUtf8 bytes)) : acc) pads
            3 -> do
              (val, rest2) <- pU4 rest1
              go (idx + 1) rest2 ((idx, CP_Int (fromInteger (signed32 val))) : acc) pads
            4 -> do
              (_, rest2) <- pBytes 4 rest1
              go (idx + 1) rest2 ((idx, CP_Skip8) : acc) pads
            5 -> do
              (hi, rest2) <- pU4 rest1
              (lo, rest3) <- pU4 rest2
              go (idx + 2) rest3 ((idx, CP_Long (signed64 hi lo)) : acc) ((idx + 1) : pads)
            6 -> do
              (_, rest2) <- pBytes 8 rest1
              go (idx + 2) rest2 ((idx, CP_Skip8) : acc) ((idx + 1) : pads)
            7 -> do
              (name, rest2) <- pU2 rest1
              go (idx + 1) rest2 ((idx, CP_Class name) : acc) pads
            8 -> do
              (text, rest2) <- pU2 rest1
              go (idx + 1) rest2 ((idx, CP_String text) : acc) pads
            9 -> refPair CP_Field rest1 idx acc pads
            10 -> refPair CP_Method rest1 idx acc pads
            11 -> refPair CP_Iface rest1 idx acc pads
            12 -> refPair CP_NT rest1 idx acc pads
            15 -> do
              (kind, rest2) <- pU1 rest1
              (ref, rest3) <- pU2 rest2
              go (idx + 1) rest3 ((idx, CP_Handle kind ref) : acc) pads
            16 -> do
              (desc, rest2) <- pU2 rest1
              go (idx + 1) rest2 ((idx, CP_MType desc) : acc) pads
            17 -> refPair CP_Dyn rest1 idx acc pads
            18 -> refPair CP_Dyn rest1 idx acc pads
            19 -> do
              (name, rest2) <- pU2 rest1
              go (idx + 1) rest2 ((idx, CP_ModPack name) : acc) pads
            20 -> do
              (name, rest2) <- pU2 rest1
              go (idx + 1) rest2 ((idx, CP_ModPack name) : acc) pads
            _ -> Left ("classfile parser: unknown constant pool tag: " ++ show tag)
    refPair :: (Int -> Int -> CPEnt) -> [Word8] -> Int -> [(Int, CPEnt)] -> [Int]
      -> Either String ([(Int, CPEnt)], [Int], [Word8])
    refPair mk rest1 idx acc pads = do
      (a, rest2) <- pU2 rest1
      (b, rest3) <- pU2 rest2
      go (idx + 1) rest3 ((idx, mk a b) : acc) pads
    signed32 :: Integer -> Integer
    signed32 v = if v >= 0x80000000 then v - 0x100000000 else v
    signed64 :: Integer -> Integer -> Integer
    signed64 hi lo =
      let raw = hi `shiftL` 32 + lo
      in if raw >= 0x8000000000000000 then raw - 0x10000000000000000 else raw

decodeUtf8 :: [Word8] -> String
decodeUtf8 [] = []
decodeUtf8 (b : rest)
  | b < 0x80 = chr (fromIntegral b) : decodeUtf8 rest
  | otherwise = '?' : decodeUtf8 rest

lookupCP :: [(Int, CPEnt)] -> Int -> Either String CPEnt
lookupCP entries idx = case lookup idx entries of
  Just ent -> Right ent
  Nothing -> Left ("classfile parser: missing pool entry: " ++ show idx)

cpUtf8At :: [(Int, CPEnt)] -> Int -> Either String String
cpUtf8At entries idx = do
  ent <- lookupCP entries idx
  case ent of
    CP_Utf8 text -> Right text
    _ -> Left ("classfile parser: pool entry is not Utf8: " ++ show idx)

classNameAt :: [(Int, CPEnt)] -> Int -> Either String String
classNameAt entries idx = do
  ent <- lookupCP entries idx
  case ent of
    CP_Class nameIdx -> cpUtf8At entries nameIdx
    _ -> Left ("classfile parser: pool entry is not Class: " ++ show idx)

-- | One parsed attribute: name plus raw body.
data Attr = Attr
  { attrName :: String
  , attrBody :: [Word8]
  } deriving (Show)

parseAttrs :: [(Int, CPEnt)] -> Int -> [Word8] -> Either String ([Attr], [Word8])
parseAttrs cp count input = go count input []
  where
    go :: Int -> [Word8] -> [Attr] -> Either String ([Attr], [Word8])
    go 0 rest acc = Right (reverse acc, rest)
    go n rest acc = do
      (nameIdx, rest1) <- pU2 rest
      (len, rest2) <- pU4 rest1
      (body, rest3) <- pBytes (fromInteger len) rest2
      name <- cpUtf8At cp nameIdx
      go (n - 1) rest3 (Attr name body : acc)

data FieldRow = FieldRow
  { fieldFlags :: Int
  , fieldName :: String
  , fieldDesc :: String
  } deriving (Show)

parseFields :: [(Int, CPEnt)] -> Int -> [Word8] -> Either String ([FieldRow], [Word8])
parseFields cp count input = go count input []
  where
    go :: Int -> [Word8] -> [FieldRow] -> Either String ([FieldRow], [Word8])
    go 0 rest acc = Right (reverse acc, rest)
    go n rest acc = do
      (flags, rest1) <- pU2 rest
      (nameIdx, rest2) <- pU2 rest1
      (descIdx, rest3) <- pU2 rest2
      (attrCount, rest4) <- pU2 rest3
      (attrs, rest5) <- parseAttrs cp attrCount rest4
      name <- cpUtf8At cp nameIdx
      desc <- cpUtf8At cp descIdx
      when (not (null attrs)) (Left "classfile parser: field carries attributes")
      go (n - 1) rest5 (FieldRow flags name desc : acc)

data CodeAttr = CodeAttr
  { codeMaxStack :: Int
  , codeMaxLocals :: Int
  , codeBytes :: [Word8]
  , codeSMT :: Maybe [Word8]
  } deriving (Show)

data MethodRow = MethodRow
  { methodFlags :: Int
  , methodName :: String
  , methodDesc :: String
  , methodCode :: CodeAttr
  } deriving (Show)

parseMethods :: [(Int, CPEnt)] -> Int -> [Word8] -> Either String ([MethodRow], [Word8])
parseMethods cp count input = go count input []
  where
    go :: Int -> [Word8] -> [MethodRow] -> Either String ([MethodRow], [Word8])
    go 0 rest acc = Right (reverse acc, rest)
    go n rest acc = do
      (flags, rest1) <- pU2 rest
      (nameIdx, rest2) <- pU2 rest1
      (descIdx, rest3) <- pU2 rest2
      (attrCount, rest4) <- pU2 rest3
      (attrs, rest5) <- parseAttrs cp attrCount rest4
      name <- cpUtf8At cp nameIdx
      desc <- cpUtf8At cp descIdx
      code <- findCode attrs
      go (n - 1) rest5 (MethodRow flags name desc code : acc)
    findCode :: [Attr] -> Either String CodeAttr
    findCode attrs = case [bd | Attr an bd <- attrs, an == "Code"] of
      [body] -> decodeCode body
      _ -> Left "classfile parser: method without exactly one Code attribute"
    decodeCode :: [Word8] -> Either String CodeAttr
    decodeCode body = do
      (maxStack, rest1) <- pU2 body
      (maxLocals, rest2) <- pU2 rest1
      (codeLen, rest3) <- pU4 rest2
      (code, rest4) <- pBytes (fromInteger codeLen) rest3
      (exLen, rest5) <- pU2 rest4
      (_, rest6) <- pBytes (exLen * 8) rest5
      (attrCount, rest7) <- pU2 rest6
      (inner, rest8) <- parseAttrs cp attrCount rest7
      when (not (null rest8)) (Left "classfile parser: trailing Code bytes")
      let smt = case [ib | Attr ina ib <- inner, ina == "StackMapTable"] of
            [innerBody] -> Just innerBody
            _ -> Nothing
          others = [ina | Attr ina _ <- inner, ina /= "StackMapTable"]
      when (not (null others)) (Left "classfile parser: unexpected Code attribute")
      Right (CodeAttr maxStack maxLocals code smt)

data ClassFile = ClassFile
  { clsMinor :: Int
  , clsMajor :: Int
  , clsCP :: [(Int, CPEnt)]
  , clsPads :: [Int]
  , clsCount :: Int
  , clsFlags :: Int
  , clsThis :: String
  , clsSuper :: String
  , clsFields :: [FieldRow]
  , clsMethods :: [MethodRow]
  } deriving (Show)

parseClassFile :: BS.ByteString -> Either String ClassFile
parseClassFile bytes = do
  let input = BS.unpack bytes
  (magic, rest1) <- pU4 input
  when (magic /= 0xcafebabe) (Left "classfile parser: bad magic")
  (minor, rest2) <- pU2 rest1
  (major, rest3) <- pU2 rest2
  (count, rest4) <- pU2 rest3
  (entries, pads, rest5) <- parseCP count rest4
  (flags, rest6) <- pU2 rest5
  (thisIdx, rest7) <- pU2 rest6
  (superIdx, rest8) <- pU2 rest7
  (ifaceCount, rest9) <- pU2 rest8
  (_, rest10) <- pBytes (ifaceCount * 2) rest9
  (fieldCount, rest11) <- pU2 rest10
  (fields, rest12) <- parseFields entries fieldCount rest11
  (methodCount, rest13) <- pU2 rest12
  (methods, rest14) <- parseMethods entries methodCount rest13
  (classAttrCount, rest15) <- pU2 rest14
  (classAttrs, rest16) <- parseAttrs entries classAttrCount rest15
  when (not (null rest16)) (Left "classfile parser: trailing class bytes")
  when (not (null classAttrs)) (Left "classfile parser: unexpected class attributes")
  thisName <- classNameAt entries thisIdx
  superName <- classNameAt entries superIdx
  Right ClassFile
    { clsMinor = minor
    , clsMajor = major
    , clsCP = entries
    , clsPads = pads
    , clsCount = count
    , clsFlags = flags
    , clsThis = thisName
    , clsSuper = superName
    , clsFields = fields
    , clsMethods = methods
    }

-- ------------------------------------------------------------ assertions

assert :: String -> Bool -> IO ()
assert label cond = unless cond (ioError (userError ("check failed: " ++ label)))

parseOrDie :: BS.ByteString -> IO ClassFile
parseOrDie bytes = case parseClassFile bytes of
  Left why -> ioError (userError ("binary parse refused: " ++ why))
  Right cls -> pure cls

findMethod :: ClassFile -> String -> IO MethodRow
findMethod cls name = case [m | m <- clsMethods cls, methodName m == name] of
  [m] -> pure m
  _ -> ioError (userError ("method missing or duplicated: " ++ name))

checkStructure :: ClassFile -> IO ()
checkStructure cls = do
  assert "magic minor is 0" (clsMinor cls == 0)
  assert "major is Java 25 (69)" (clsMajor cls == 69)
  assert "pool is nontrivial" (clsCount cls > 30)
  let entries = clsCP cls
      pads = clsPads cls
      longs = [idx | (idx, CP_Long _) <- entries]
  assert "a Long entry exists (ldc2_w constants)" (not (null longs))
  forM_ longs $ \idx -> do
    assert "Long padding index is skipped" (idx + 1 `elem` pads)
    assert "padding index carries no entry" (lookup (idx + 1) entries == Nothing)
  assert "valid plus padding slots cover the pool"
    (length entries + length pads == clsCount cls - 1)
  assert "class flags are PUBLIC|FINAL|SUPER" (clsFlags cls == 0x0031)
  assert "this class" (clsThis cls == className)
  assert "superclass is ghcjvm/rts/Code" (clsSuper cls == "ghcjvm/rts/Code")
  let fieldShapes =
        [(fieldFlags f, fieldName f, fieldDesc f) | f <- clsFields cls]
  assert "four module tables" (fieldShapes ==
    [ (0x0012, "infos", "[Lghcjvm/rts/Info;")
    , (0x0012, "imports", "[Lghcjvm/rts/Info;")
    , (0x0012, "statics", "[Ljava/lang/Object;")
    , (0x0012, "cons", "[Lghcjvm/rts/Info;")
    ])
  assert "five methods" (length (clsMethods cls) == 5)
  initM <- findMethod cls "<init>"
  infoM <- findMethod cls "info"
  runM <- findMethod cls "run"
  b0 <- findMethod cls "b0"
  b1 <- findMethod cls "b1"
  assert "ctor descriptor" (methodDesc initM == "([Lghcjvm/rts/Info;[Ljava/lang/Object;[Lghcjvm/rts/Info;)V")
  assert "ctor flags" (methodFlags initM == 0x0001)
  assert "info descriptor" (methodDesc infoM == "(I)Lghcjvm/rts/Info;")
  assert "info flags" (methodFlags infoM == 0x0011)
  assert "run descriptor" (methodDesc runM == "(ILghcjvm/rts/Fiber;)I")
  assert "run flags" (methodFlags runM == 0x0011)
  assert "b0 descriptor" (methodDesc b0 == "(Lghcjvm/rts/Fiber;)I")
  assert "b0 flags" (methodFlags b0 == 0x0012)
  assert "b1 descriptor" (methodDesc b1 == "(Lghcjvm/rts/Fiber;)I")
  assert "b1 flags" (methodFlags b1 == 0x0012)
  let codeOf = methodCode
  assert "ctor max_locals" (codeMaxLocals (codeOf initM) == 4)
  assert "info max_locals" (codeMaxLocals (codeOf infoM) == 2)
  assert "run max_locals" (codeMaxLocals (codeOf runM) == 3)
  assert "b0 max_locals" (codeMaxLocals (codeOf b0) == 4)
  assert "b1 max_locals" (codeMaxLocals (codeOf b1) == 4)
  forM_ [initM, infoM, runM, b0, b1] $ \m ->
    assert ("nonempty code in " ++ methodName m) (not (null (codeBytes (codeOf m))))
  forM_ [initM, infoM, runM, b0, b1] $ \m ->
    assert ("positive max_stack in " ++ methodName m) (codeMaxStack (codeOf m) > 0)
  assert "ctor returns" (last (codeBytes (codeOf initM)) == 0xb1)
  assert "info areturns" (last (codeBytes (codeOf infoM)) == 0xb0)
  let infoCode = codeBytes (codeOf infoM)
  assert "info is the 7-byte direct read" (length infoCode == 7)
  assert "info opens aload_0; getfield" (take 2 infoCode == [0x2a, 0xb4])
  assert "info reads slot 1" (take 1 (drop 4 infoCode) == [0x1b])
  assert "info aaloads" (take 1 (drop 5 infoCode) == [0x32])
  assert "b0 carries ladd" (0x61 `elem` codeBytes (codeOf b0))
  assert "b0 carries lmul" (0x69 `elem` codeBytes (codeOf b0))
  assert "b0 carries lsub" (0x65 `elem` codeBytes (codeOf b0))
  assert "b0 carries lastore for the bank write" (0x50 `elem` codeBytes (codeOf b0))
  assert "b0 ireturns" (last (codeBytes (codeOf b0)) == 0xac)
  assert "run carries tableswitch" (0xaa `elem` codeBytes (codeOf runM))
  assert "run opens iload_1" (take 1 (codeBytes (codeOf runM)) == [0x1b])
  assert "ctor carries anewarray" (0xbd `elem` codeBytes (codeOf initM))
  assert "run has StackMapTable" (codeSMT (codeOf runM) /= Nothing)
  assert "branching b1 has StackMapTable" (codeSMT (codeOf b1) /= Nothing)
  assert "straight-line b0 has no StackMapTable" (codeSMT (codeOf b0) == Nothing)
  assert "ctor has no StackMapTable" (codeSMT (codeOf initM) == Nothing)
  assert "info has no StackMapTable" (codeSMT (codeOf infoM) == Nothing)
  case codeSMT (codeOf runM) of
    Just smt -> checkRunFrames smt
    Nothing -> ioError (userError "run StackMapTable vanished")
  case codeSMT (codeOf b1) of
    Just smt -> checkFramesDecode smt
    Nothing -> ioError (userError "b1 StackMapTable vanished")

-- | Decode one verification type, returning its entry count (wide
-- frame locals count once but represent two slots).
frameTypeSize :: [Word8] -> Either String (Int, [Word8])
frameTypeSize input = do
  (tag, rest) <- pU1 input
  case tag of
    _ | tag <= 6 -> Right (1, rest)
    7 -> do
      (_, rest1) <- pU2 rest
      Right (1, rest1)
    8 -> do
      (_, rest1) <- pU2 rest
      Right (1, rest1)
    _ -> Left ("frames: bad verification type tag: " ++ show tag)

-- | Decode every frame: strictly increasing offsets from the
-- @-1$-based delta chain.
decodeFrames :: [Word8] -> Either String [(Int, Int, Int)]
decodeFrames input = do
  (count, rest) <- pU2 input
  go (-1) count rest []
  where
    go :: Int -> Int -> [Word8] -> [(Int, Int, Int)] -> Either String [(Int, Int, Int)]
    go _ 0 rest acc = do
      when (not (null rest)) (Left "frames: trailing StackMapTable bytes")
      Right (reverse acc)
    go prev n rest acc = do
      (tag, rest1) <- pU1 rest
      if tag <= 63
        then go (off tag 0) (n - 1) rest1 ((off tag 0, 0, 0) : acc)
        else if tag <= 127
          then do
            (_, rest2) <- frameTypeSize rest1
            go (off tag 64) (n - 1) rest2 ((off tag 64, 0, 1) : acc)
          else case tag of
            247 -> do
              (delta, rest2) <- pU2 rest1
              (_, rest3) <- frameTypeSize rest2
              go (prevDelta delta) (n - 1) rest3 ((prevDelta delta, 0, 1) : acc)
            _ | tag >= 248 && tag <= 250 -> do
              (delta, rest2) <- pU2 rest1
              go (prevDelta delta) (n - 1) rest2 ((prevDelta delta, 0, 0) : acc)
            251 -> do
              (delta, rest2) <- pU2 rest1
              go (prevDelta delta) (n - 1) rest2 ((prevDelta delta, 0, 0) : acc)
            _ | tag >= 252 && tag <= 254 -> do
              (delta, rest2) <- pU2 rest1
              rest3 <- skipTypes (tag - 251) rest2
              go (prevDelta delta) (n - 1) rest3 ((prevDelta delta, tag - 251, 0) : acc)
            255 -> do
              (delta, rest2) <- pU2 rest1
              (nLoc, rest3) <- pU2 rest2
              rest4 <- skipTypes nLoc rest3
              (nStack, rest5) <- pU2 rest4
              rest6 <- skipTypes nStack rest5
              go (prevDelta delta) (n - 1) rest6 ((prevDelta delta, nLoc, nStack) : acc)
            _ -> Left ("frames: bad frame tag: " ++ show tag)
      where
        prevDelta delta = prev + delta + 1
        off tag base = prev + (tag - base) + 1
    skipTypes :: Int -> [Word8] -> Either String [Word8]
    skipTypes 0 rest = Right rest
    skipTypes k rest = do
      (_, rest1) <- frameTypeSize rest
      skipTypes (k - 1) rest1

checkFramesDecode :: [Word8] -> IO ()
checkFramesDecode smt = case decodeFrames smt of
  Left why -> ioError (userError ("frame decode refused: " ++ why))
  Right frames -> do
    assert "branch frames exist" (not (null frames))
    let offs = [off | (off, _, _) <- frames]
    assert "frame offsets strictly increase" (strictlyIncreasing offs)
  where
    strictlyIncreasing :: [Int] -> Bool
    strictlyIncreasing [] = True
    strictlyIncreasing [_] = True
    strictlyIncreasing (a : b : rest) = a < b && strictlyIncreasing (b : rest)

-- | The @run@ arms share one shape: @full_frame@ over exactly
-- @[this, int, Fiber]@ with an empty stack.
checkRunFrames :: [Word8] -> IO ()
checkRunFrames smt = case decodeFrames smt of
  Left why -> ioError (userError ("run frame decode refused: " ++ why))
  Right frames -> do
    assert "run frames exist" (not (null frames))
    forM_ frames $ \(_, nLoc, nStack) -> do
      assert "run frame carries 3 locals" (nLoc == 3)
      assert "run frame carries an empty stack" (nStack == 0)

-- ------------------------------------------------------------ negative controls

expectLeft :: String -> Either String a -> IO ()
expectLeft label result = case result of
  Left _ -> pure ()
  Right _ -> ioError (userError ("negative control passed unexpectedly: " ++ label))

mkMethod :: String -> String -> Int -> [FinishedOp] -> FinishedMethod
mkMethod owner name maxLocals code =
  FinishedMethod
    { fmBinding = vIdent
    , fmOwner = owner
    , fmName = name
    , fmDescriptor = "(Lghcjvm/rts/Fiber;)I"
    , fmDocHash = docHash
    , fmSrcHash = srcHash
    , fmMaxLocals = maxLocals
    , fmInfos = []
    , fmCode = code
    }

checkNegatives :: IO ()
checkNegatives = do
  let good = mkMethod className "b0" 4 [FLoadRef 1, FIReturn]
  expectLeft "unresolved branch label"
    (writeCodeClass className [good { fmCode = [FGoto "missing", FIReturn] }])
  expectLeft "duplicate label"
    (writeCodeClass className [good { fmCode = [FLabel "x", FLabel "x", FIReturn] }])
  expectLeft "invalid descriptor"
    (writeCodeClass className [good { fmDescriptor = "(I)V", fmCode = [FReturn] }])
  expectLeft "invalid owner name"
    (writeCodeClass "bad.name" [good { fmOwner = "bad.name" }])
  expectLeft "store slot below receiver/fiber"
    (writeCodeClass className [good { fmCode = [FStoreWord 1, FReturn] }])
  expectLeft "load slot out of bounds"
    (writeCodeClass className [good { fmCode = [FLoadRef 99, FAReturn] }])
  expectLeft "empty method list"
    (writeCodeClass className [])

-- ------------------------------------------------------------ driver

checkDeterminism :: IO ()
checkDeterminism = do
  first <- sampleBytes
  second <- sampleBytes
  assert "repeated emission is byte-identical" (first == second)
  assert "emitted class is nontrivial" (BS.length first > 500)

runChecks :: IO ()
runChecks = do
  bytes <- sampleBytes
  cls <- parseOrDie bytes
  checkStructure cls
  checkDeterminism
  checkNegatives
  putStrLn "ClassFileWriterCheck: focused checks passed"

-- | CLI emission mode: write the sample class so a JVM harness can
-- load @hs.main.ArithSample@, instantiate it with @(new Info[0],
-- new Object[0], new Info[0])@, and execute @run(0, fiber)@ on the
-- real RTS @Fiber@.
emitArithmetic :: FilePath -> IO ()
emitArithmetic dir = do
  bytes <- sampleBytes
  cls <- parseOrDie bytes
  checkStructure cls
  let outDir = dir </> "hs" </> "main"
      outFile = outDir </> "ArithSample.class"
  createDirectoryIfMissing True outDir
  BS.writeFile outFile bytes
  putStrLn ("ClassFileWriterCheck: wrote " ++ outFile)
