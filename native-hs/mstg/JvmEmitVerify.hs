-- SPDX-License-Identifier: Apache-2.0
-- | Per-class emission gate for JVM programs lowered in pure Haskell.
--
-- 'verifyEmittedClasses' checks every class of an emitted program
-- (main plus @Fun@\/@Thunk@ closure subclasses, @Pap@ carriers, and
-- the shared @bridge\/rt@ runtime) before jar assembly: non-empty
-- bytes, @0xCAFEBABE@ magic, @ClassFile v69@ version (minor @0@,
-- major @69@), and a readable constant-pool count. Anything else
-- fails closed naming the offending class, so a corrupt class can
-- never reach HotSpot: @jvmAssembleJar@ runs this gate before
-- 'JarWriter.writeJar', and HotSpot @-Xverify:all@ stays the live
-- second leg at test time (zero @java@ at compile time,
-- 'INV-COMP-006').
--
-- The gate is intentionally dependency-free (@base@ plus
-- @bytestring@ only): the header and pool reads duplicate the
-- two 4-line scans of 'MstgToJvmClass.classFilePoolCount' and
-- 'MstgToJvmClass.hasStackMapTable' so test harnesses and
-- @native-hs\/codegen@ users get the check without importing the
-- whole lowering closure.
--
-- Note [Emitted-Class Verification Gate]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- One home owns the per-class facts every jar assembly must prove:
-- the magic, the v69 version, and the pool-count readability. The
-- @StackMapTable@ count is reported, never gated: straight-line
-- classes (a constant-only worker, a forwarder @apply@) legitimately
-- assemble with no branch frames, and refusing them would reject a
-- valid program (the same reason 'JvmPureRtsGen.needsSMT' names only
-- the branching runtime classes). Likewise an empty program or a
-- missing main class fails closed here rather than producing a jar
-- HotSpot would reject at load.
-- See Note [Emitted-Class Verification Gate].
module JvmEmitVerify
  ( EmitVerifyReport (..)
  , emitClassMinor
  , emitClassMajor
  , verifyEmittedClasses
  ) where

import qualified Data.ByteString as BS

-- | Minor version every emitted class must carry (Java 25 @v69@).
-- See Note [Emitted-Class Verification Gate].
emitClassMinor :: Int
emitClassMinor = 0

-- | Major version every emitted class must carry (Java 25 @v69@).
-- See Note [Emitted-Class Verification Gate].
emitClassMajor :: Int
emitClassMajor = 69

-- | Outcome of one emission-gate run: class count, how many carry a
-- @StackMapTable@ attribute, and total class bytes.
-- See Note [Emitted-Class Verification Gate].
data EmitVerifyReport = EmitVerifyReport
  { evrClasses :: Int
  , evrStackMap :: Int
  , evrBytes :: Int
  } deriving (Eq, Show)

-- | Gate one emitted program before jar assembly: the program must be
-- non-empty, name its main class, and clear 'verifyOneClass' for
-- every entry. Fails closed naming the offending class.
-- See Note [Emitted-Class Verification Gate].
verifyEmittedClasses :: String -> [(String, BS.ByteString)] -> Either String EmitVerifyReport
verifyEmittedClasses mainName classes = do
  checkNonEmpty classes
  checkMain (lookup mainName classes)
  mapM_ verifyOneClass classes
  Right (EmitVerifyReport (length classes) smt total)
  where
    smt = length (filter (hasStackMapTable . snd) classes)
    total = sum (map (BS.length . snd) classes)
    checkNonEmpty [] = Left "emit-verify: empty program has no classes to verify"
    checkNonEmpty (_ : _) = Right ()
    checkMain Nothing =
      Left ("emit-verify: main class " ++ mainName ++ " missing from program")
    checkMain (Just _) = Right ()

-- | Gate one class file: length, magic, v69 version, pool count.
-- See Note [Emitted-Class Verification Gate].
verifyOneClass :: (String, BS.ByteString) -> Either String ()
verifyOneClass (name, bytes)
  | BS.length bytes < 10 = Left ("emit-verify: class file too short in " ++ name)
  | magic /= [0xCA, 0xFE, 0xBA, 0xBE] = Left ("emit-verify: bad magic in " ++ name)
  | minor /= Just emitClassMinor || major /= Just emitClassMajor =
      Left ("emit-verify: bad version in " ++ name ++ " (want minor 0 major 69)")
  | otherwise = checkPool poolCount
  where
    magic = map fromEnum (BS.unpack (BS.take 4 bytes))
    minor = word16beOpt (BS.take 2 (BS.drop 4 bytes))
    major = word16beOpt (BS.take 2 (BS.drop 6 bytes))
    poolCount = word16beOpt (BS.take 2 (BS.drop 8 bytes))
    checkPool (Just _) = Right ()
    checkPool Nothing =
      Left ("emit-verify: class file pool count unreadable in " ++ name)

-- | Big-endian 16-bit word, 'Nothing' unless exactly two bytes follow.
-- The length guard above guarantees two bytes for every read, so a
-- 'Nothing' here is unreachable and fails closed, never silently.
word16beOpt :: BS.ByteString -> Maybe Int
word16beOpt bs = pairValue (map fromEnum (BS.unpack bs))
  where
    pairValue [hi, lo] = Just (hi * 256 + lo)
    pairValue _ = Nothing

-- | Structural check: the class bytes carry a @StackMapTable@
-- attribute (same byte-substring scan as
-- 'MstgToJvmClass.hasStackMapTable', kept local so this gate stays
-- dependency-free).
-- See Note [Emitted-Class Verification Gate].
hasStackMapTable :: BS.ByteString -> Bool
hasStackMapTable bytes =
  let text = map (toEnum . fromEnum) (BS.unpack bytes) :: String
      needle = "StackMapTable"
  in contains needle text
  where
    contains _ [] = False
    contains n hay@(_ : rest)
      | take (length n) hay == n = True
      | otherwise = contains n rest
