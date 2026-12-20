-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for the unsafe @strerror@ FFI row (T14125,
-- wave277 slot a70-cerrno277), through the public emitter only
-- ('lowerProductionArchive', entryless):
--
-- * Regression: the pinned @ccall unsafe static strerror@
--   (@IOErrno UnixReturn -> IO CString@, @CInt@ payload, @CString@
--   result) was refused as an unsupported foreign call or
--   signature @(\"ccall\",\"unsafe\",\"strerror\",[addr])@ before
--   this family (delta2683.log:858).
-- * Positive: an @int32@ variable payload and @int32@ literals
--   (including the canonical boundaries) emit the operand on
--   the long lane narrowed with @l2i@ into the exact approved
--   static RTS leg
--   @StrerrorOps.strerrorCString(I)Lghcjvm/rts/Addr;@ (the
--   @0x88 0xB8@ adjacency in the emitted code), with no boxing
--   and no generic downcall: the emitted class bytes contain
--   neither @MallocOps.invokeForeign@ nor the boxed
--   @java\/lang\/Long@ argument path (regression: the pre-fix
--   generic emission failed both the exact-leg needles and
--   the absence assertions). The native call and the returned
--   @Addr@'s lifetime\/bounding are owned by that RTS leg. A
--   trailing void result rep is filtered from the physical
--   reps.
-- * Negative: the safe\\/capi\\/non-function spellings, wrong
--   result reps, extra\\/missing operands, a word-lane state
--   token, non-@int32@ payload lanes (variable or literal,
--   recorded or not), and non-canonical or out-of-range
--   @int32@ literals refuse fail-closed (@Left@).
--
-- No allowlist widening and no generic-symbol fallback: the
-- bare label is admitted only at this exact synchronous shape
-- calling the exact approved RTS leg; every other shape refuses
-- in this family's name with no fall-through. (The RTS leg
-- itself is implemented separately; this check pins only the
-- emitted call shape through the public emitter.)
-- Run with make -f mk/goal0037-stage12.mk library-checks CHECKS=JvmProductionFfistrerrorCheck
module Main (main) where
import Control.Monad (unless)
import Data.Char (ord)
import Data.List (isInfixOf)
import Data.Word (Word8)
import qualified Data.ByteString as BS
import MstgAst
import JvmProductionLower
  ( ProductionProgram (..), lowerProductionArchive )
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
unitName, moduleName :: String
unitName = "main"; moduleName = "FfistrerrorCheck"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
rwId :: MstgIdent
rwId = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Prim") "v" "realWorld#" Nothing Nothing
errId, wideId :: MstgIdent
errId = loc "e" 0; wideId = loc "w" 2
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
errB, wideB :: MstgBinder
errB = b "e" ["int32"] 0; wideB = b "w" ["int64"] 2
v :: MstgIdent -> MstgArg
v = MVarArg
rwA :: MstgArg
rwA = v rwId
lit :: String -> String -> MstgArg
lit t r = MLitArg (NumberLit t r)
-- | Entryless module whose sole bind body is the foreign op itself
-- (the synchronous addr-result shape, cf. JvmProductionDlhs62Check).
mkMod :: String -> String -> Bool -> [MstgArg] -> [String] -> [MstgBinder] -> MstgModule
mkMod safety conv isFn args resReps formals = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where
    op = MOp (MForeignStatic conv safety "strerror" isFn) args
           (map MstgRep resReps) Nothing
    entryRes = case filter (/= "void") resReps of
      [] -> "lifted"
      (r:_) -> r
    bind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] formals op
        (Just [MstgRep entryRes]) Nothing)
run :: MstgModule -> Either String ProductionProgram
run m = case lowerProductionArchive [m] of
  Left why -> Left why
  Right (classes, _) -> Right (ProductionProgram moduleName classes)
hasUtf8 :: String -> ProductionProgram -> Bool
hasUtf8 needle prog = map (fromIntegral . ord :: Char -> Word8) needle
  `isInfixOf` concatMap (BS.unpack . snd) (prodClasses prog)
-- | @l2i@ (@0x88@) immediately before @invokestatic@ (@0xB8@): the
-- long-lane operand narrowed straight into the exact RTS leg.
hasNarrowCall :: ProductionProgram -> Bool
hasNarrowCall prog = ([0x88, 0xb8] :: [Word8])
  `isInfixOf` concatMap (BS.unpack . snd) (prodClasses prog)
failCheck :: String -> IO ()
failCheck msg = hPutStrLn stderr ("FAIL: " ++ msg) >> exitFailure
expectCall :: String -> MstgModule -> [String] -> IO ()
expectCall label m required = case run m of
  Left why -> failCheck (label ++ " refused: " ++ why)
  Right prog -> do
    unless (all (`hasUtf8` prog) required)
      (failCheck (label ++ " emitted no " ++ show required))
    unless (hasNarrowCall prog)
      (failCheck (label ++ " emitted no l2i;invokestatic narrowing"))
    unless (not (any (`hasUtf8` prog) forbidden))
      (failCheck (label ++ " emitted generic downcall " ++ show forbidden))
expectLeft :: String -> MstgModule -> IO ()
expectLeft label m = case run m of
  Right _ -> failCheck (label ++ " unexpectedly accepted")
  Left _ -> pure ()
needles :: [String]
needles =
  [ "ghcjvm/rts/StrerrorOps", "strerrorCString"
  , "(I)Lghcjvm/rts/Addr;"
  , "ghcjvm/rts/Addr" ]
-- | The generic FFM downcall path must be gone entirely: no
-- symbol-string resolution, no boxed @Long@ argument array.
forbidden :: [String]
forbidden =
  [ "MallocOps", "invokeForeign", "int32->addr"
  , "java/lang/Long", "valueOf", "(J)Ljava/lang/Long;" ]
goodArgs :: [MstgArg]
goodArgs = [v errId, rwA]
goodFormals :: [MstgBinder]
goodFormals = [errB]
main :: IO ()
main = do
  -- (+) regression/positive: pinned row, variable CInt payload.
  expectCall "strerror-var"
    (mkMod "unsafe" "ccall" True goodArgs ["addr"] goodFormals) needles
  -- (+) pinned row, int32 literal payloads incl. boundaries.
  expectCall "strerror-lit9"
    (mkMod "unsafe" "ccall" True [lit "int32" "9", rwA] ["addr"] goodFormals)
    needles
  expectCall "strerror-lit-neg1"
    (mkMod "unsafe" "ccall" True [lit "int32" "-1", rwA] ["addr"] goodFormals)
    needles
  expectCall "strerror-lit-max"
    (mkMod "unsafe" "ccall" True [lit "int32" "2147483647", rwA]
      ["addr"] goodFormals)
    needles
  expectCall "strerror-lit-min"
    (mkMod "unsafe" "ccall" True [lit "int32" "-2147483648", rwA]
      ["addr"] goodFormals)
    needles
  -- (+) trailing void result rep is filtered from physical reps.
  expectCall "strerror-voidrep"
    (mkMod "unsafe" "ccall" True goodArgs ["addr", "void"] goodFormals)
    needles
  -- (-) wrong result reps for the pinned shape.
  expectLeft "wrong-result-int32"
    (mkMod "unsafe" "ccall" True goodArgs ["int32"] goodFormals)
  expectLeft "empty-result"
    (mkMod "unsafe" "ccall" True goodArgs [] goodFormals)
  -- (-) safe / capi / non-function spellings are outside the family.
  expectLeft "safe-spelling"
    (mkMod "safe" "ccall" True goodArgs ["addr"] goodFormals)
  expectLeft "capi-spelling"
    (mkMod "unsafe" "capi" True goodArgs ["addr"] goodFormals)
  expectLeft "nonfunction-spelling"
    (mkMod "unsafe" "ccall" False goodArgs ["addr"] goodFormals)
  -- (-) arity and state-token discipline.
  expectLeft "extra-arg"
    (mkMod "unsafe" "ccall" True [v errId, v errId, rwA] ["addr"]
      goodFormals)
  expectLeft "missing-token"
    (mkMod "unsafe" "ccall" True [v errId] ["addr"] goodFormals)
  expectLeft "word-token"
    (mkMod "unsafe" "ccall" True [v errId, lit "word64" "0"] ["addr"]
      goodFormals)
  -- (-) payload lane discipline: recorded rep must be exactly int32.
  expectLeft "wide-payload"
    (mkMod "unsafe" "ccall" True [v wideId, rwA] ["addr"] [wideB])
  expectLeft "unrecorded-payload"
    (mkMod "unsafe" "ccall" True [v (loc "z" 42), rwA] ["addr"] goodFormals)
  expectLeft "word32-payload"
    (mkMod "unsafe" "ccall" True [v errId, rwA] ["addr"]
      [b "e" ["word32"] 0])
  expectLeft "int64-lit-payload"
    (mkMod "unsafe" "ccall" True [lit "int64" "9", rwA] ["addr"] goodFormals)
  expectLeft "int32-lit-overflow"
    (mkMod "unsafe" "ccall" True [lit "int32" "2147483648", rwA]
      ["addr"] goodFormals)
  expectLeft "int32-lit-leading-zero"
    (mkMod "unsafe" "ccall" True [lit "int32" "09", rwA] ["addr"] goodFormals)
  putStrLn "JvmProductionFfistrerrorCheck: ok"
