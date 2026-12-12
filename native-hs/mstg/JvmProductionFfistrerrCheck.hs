-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for the SAFE @base_strerror_r@ terminal transfer
-- (slot ffistrerr, Goal 0037), through the public emitter only
-- ('lowerProductionArchive', entryless):
--
-- * Regression: the pinned @ccall safe static base_strerror_r@
--   row (@GHC.Internal.Foreign.C.Error.errnoToIOError@, ffi16:
--   int32, addr, word64-lit 512, void# -> int32) was refused as an
--   unsupported foreign static before this family.
-- * Positive: the row emits @StrerrorOps.request@ behind a
--   @ContinueResume@ install, with the exact @Addr@ cast and the
--   @I@ narrowing of the errno lane, in the class bytes. Both a
--   variable errno and an @int32@ literal errno are accepted.
-- * Negative: a wrong result rep, a non-512\\/non-literal buflen, a
--   non-token state argument, a short arity, an @int64@ errno lane
--   and a word-lane buffer refuse fail-closed (@Left@), as does the
--   unsafe spelling, which is outside the blocking family.
--
-- The helper is wired into @primTransfer@ by the integrator;
-- this check exercises the integrated public path.
-- Run with make -f mk/goal0037-stage12.mk library-checks CHECKS=JvmProductionFfistrerrCheck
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
unitName = "main"; moduleName = "FfistrerrCheck"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
rwId :: MstgIdent
rwId = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Prim") "v" "realWorld#" Nothing Nothing
errId, bufId, wideId :: MstgIdent
errId = loc "e" 0; bufId = loc "p" 1; wideId = loc "w" 2
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
errB, bufB, wideB :: MstgBinder
errB = b "e" ["int32"] 0; bufB = b "p" ["addr"] 1; wideB = b "w" ["int64"] 2
v :: MstgIdent -> MstgArg
v = MVarArg
rwA :: MstgArg
rwA = v rwId
lit :: String -> String -> MstgArg
lit t r = MLitArg (NumberLit t r)
buflen512 :: MstgArg
buflen512 = lit "word64" "512"
-- | Entryless module whose sole bind body is the foreign op itself.
mkMod :: String -> [MstgArg] -> [String] -> [MstgBinder] -> MstgModule
mkMod safety args resReps formals = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where
    op = MOp (MForeignStatic "ccall" safety "base_strerror_r" True) args
           (map MstgRep resReps) Nothing
    entryRes = case resReps of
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
  `isInfixOf` concatMap (map fromIntegral . BS.unpack . snd) (prodClasses prog)
failCheck :: String -> IO ()
failCheck msg = hPutStrLn stderr ("FAIL: " ++ msg) >> exitFailure
expectCall :: String -> MstgModule -> [String] -> IO ()
expectCall label m needles = case run m of
  Left why -> failCheck (label ++ " refused: " ++ why)
  Right prog -> unless (all (`hasUtf8` prog) needles)
    (failCheck (label ++ " emitted no " ++ show needles))
expectLeft :: String -> MstgModule -> IO ()
expectLeft label m = case run m of
  Right _ -> failCheck (label ++ " unexpectedly accepted")
  Left _ -> pure ()
goodArgs :: [MstgArg]
goodArgs = [v errId, v bufId, buflen512, rwA]
goodFormals :: [MstgBinder]
goodFormals = [errB, bufB]
main :: IO ()
main = do
  -- (+) regression/positive: pinned row, variable errno lane.
  expectCall "strerror-var"
    (mkMod "safe" goodArgs ["int32"] goodFormals)
    [ "ghcjvm/rts/StrerrorOps", "request"
    , "(Lghcjvm/rts/Fiber;ILghcjvm/rts/Addr;J)I"
    , "ghcjvm/rts/ContinueResume", "ghcjvm/rts/Addr" ]
  -- (+) pinned row, int32 literal errno.
  expectCall "strerror-lit"
    (mkMod "safe" [lit "int32" "2", v bufId, buflen512, rwA]
      ["int32"] goodFormals)
    ["ghcjvm/rts/StrerrorOps", "request"]
  -- (-) wrong result rep for the pinned shape.
  expectLeft "wrong-result-rep"
    (mkMod "safe" goodArgs ["int64"] goodFormals)
  -- (-) buflen is not the pinned word64 literal 512.
  expectLeft "buflen-256"
    (mkMod "safe" [v errId, v bufId, lit "word64" "256", rwA]
      ["int32"] goodFormals)
  -- (-) buflen as a variable, not the pinned literal.
  expectLeft "buflen-var"
    (mkMod "safe" [v errId, v bufId, v wideId, rwA]
      ["int32"] (goodFormals ++ [wideB]))
  -- (-) non-token state argument (addr lane in token position).
  expectLeft "nontoken-state"
    (mkMod "safe" [v errId, v bufId, buflen512, v bufId]
      ["int32"] goodFormals)
  -- (-) short arity.
  expectLeft "short-arity"
    (mkMod "safe" [v errId, v bufId, rwA] ["int32"] goodFormals)
  -- (-) int64 errno lane.
  expectLeft "wide-errno"
    (mkMod "safe" [v wideId, v bufId, buflen512, rwA]
      ["int32"] (wideB : goodFormals))
  -- (-) word-lane buffer.
  expectLeft "word-buffer"
    (mkMod "safe" [v errId, v errId, buflen512, rwA]
      ["int32"] goodFormals)
  -- (-) unsafe spelling is outside the blocking family.
  expectLeft "unsafe-outside"
    (mkMod "unsafe" goodArgs ["int32"] goodFormals)
  putStrLn "JvmProductionFfistrerrCheck: ok"
