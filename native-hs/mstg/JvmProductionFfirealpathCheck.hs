-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for the @realpath@ terminal transfer (slot
-- ffirealpath, Goal 0037), through the public emitter only
-- ('lowerProductionArchive', entryless):
--
-- * Regression: the pinned @ccall unsafe static realpath@ row
--   (@GHC.Internal.System.Environment.ExecutablePath@
--   @executablePath14@: addr, addr, void# -> addr, caller
--   @allocaBytes 1024@ buffer) was refused as an unsupported
--   foreign call or signature before this family.
-- * Positive: the row emits the real @DirectoryAndProcessOps@
--   legs (@realpath@ resolution, then @writeRealpathBuffer@
--   into the caller Addr buffer) behind a @CStringOps@
--   decode of the path Addr, with the exact descriptors in
--   the class bytes. A trailing void result rep is filtered.
-- * Negative: a wrong result rep, short\\/long arity, a
--   non-token state argument, a word-lane path, literal
--   path\\/buffer operands, and the safe\\/non-function
--   spellings refuse fail-closed (@Left@).
--
-- The helper is wired into @primTransfer@ by the integrator;
-- this check exercises the integrated public path.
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
unitName = "main"; moduleName = "FfirealpathCheck"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
rwId :: MstgIdent
rwId = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Prim") "v" "realWorld#" Nothing Nothing
pathId, bufId, wideId :: MstgIdent
pathId = loc "p" 0; bufId = loc "b" 1; wideId = loc "w" 2
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
pathB, bufB, wideB :: MstgBinder
pathB = b "p" ["addr"] 0; bufB = b "b" ["addr"] 1; wideB = b "w" ["int"] 2
v :: MstgIdent -> MstgArg
v = MVarArg
rwA, nullA :: MstgArg
rwA = v rwId
nullA = MLitArg NullAddrLit
-- | Entryless module whose sole bind body is the foreign op itself.
mkMod :: String -> String -> Bool -> [MstgArg] -> [String] -> [MstgBinder] -> MstgModule
mkMod safety conv isFn args resReps formals = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where
    op = MOp (MForeignStatic conv safety "realpath" isFn) args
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
  `isInfixOf` concatMap (map fromIntegral . BS.unpack . snd) (prodClasses prog)
failCheck :: String -> IO ()
failCheck msg = hPutStrLn stderr ("FAIL: " ++ msg) >> exitFailure
expectCall :: String -> MstgModule -> [String] -> IO ()
expectCall label m needles = case run m of
  Left why -> failCheck (label ++ " refused: " ++ why)
  Right prog -> unless (all (`hasUtf8` prog) needles)
    (failCheck (label ++ " emitted no " ++ show needles))
expectLeft :: String -> MstgModule -> String -> IO ()
expectLeft label m needle = case run m of
  Right _ -> failCheck (label ++ " unexpectedly accepted")
  Left why -> unless (needle `isInfixOf` why)
    (failCheck (label ++ " refusal lacks '" ++ needle ++ "': " ++ why))
goodArgs :: [MstgArg]
goodArgs = [v pathId, v bufId, rwA]
goodFormals :: [MstgBinder]
goodFormals = [pathB, bufB]
needles :: [String]
needles =
  [ "ghcjvm/rts/DirectoryAndProcessOps", "realpath"
  , "(Ljava/lang/String;)Ljava/lang/String;"
  , "writeRealpathBuffer"
  , "(Lghcjvm/rts/Addr;Ljava/lang/String;)Lghcjvm/rts/Addr;"
  , "ghcjvm/rts/CStringOps", "decodeCString"
  , "(Lghcjvm/rts/Addr;)Ljava/lang/String;"
  , "ghcjvm/rts/Addr" ]
main :: IO ()
main = do
  -- (+) regression/positive: pinned row, both Addr operands.
  expectCall "realpath-pinned"
    (mkMod "unsafe" "ccall" True goodArgs ["addr"] goodFormals) needles
  -- (+) trailing void result rep is filtered from the physical reps.
  expectCall "realpath-voidrep"
    (mkMod "unsafe" "ccall" True goodArgs ["addr", "void"] goodFormals)
    needles
  -- (-) wrong result reps for the pinned shape.
  expectLeft "wrong-result-rep"
    (mkMod "unsafe" "ccall" True goodArgs ["int"] goodFormals)
    "foreign-realpath result reps"
  expectLeft "empty-result-reps"
    (mkMod "unsafe" "ccall" True goodArgs [] goodFormals)
    "foreign-realpath result reps"
  -- (-) short and long arity.
  expectLeft "short-arity"
    (mkMod "unsafe" "ccall" True [v pathId, rwA] ["addr"] goodFormals)
    "foreign-realpath realpath arity"
  expectLeft "long-arity"
    (mkMod "unsafe" "ccall" True (goodArgs ++ [v bufId]) ["addr"]
      goodFormals)
    "foreign-realpath realpath arity"
  -- (-) non-token state argument (addr lane in token position).
  expectLeft "nontoken-state"
    (mkMod "unsafe" "ccall" True [v pathId, v bufId, v bufId] ["addr"]
      goodFormals)
    "State# token"
  -- (-) word-lane path operand.
  expectLeft "word-path"
    (mkMod "unsafe" "ccall" True [v wideId, v bufId, rwA] ["addr"]
      (wideB : goodFormals))
    "foreign-realpath path lane int"
  -- (-) literal path and literal buffer operands.
  expectLeft "null-path"
    (mkMod "unsafe" "ccall" True [nullA, v bufId, rwA] ["addr"] goodFormals)
    "foreign-realpath path argument must be a variable"
  expectLeft "null-buffer"
    (mkMod "unsafe" "ccall" True [v pathId, nullA, rwA] ["addr"] goodFormals)
    "foreign-realpath buffer argument must be a variable"
  -- (-) safe and non-function spellings are malformed in-family.
  expectLeft "safe-spelling"
    (mkMod "safe" "ccall" True goodArgs ["addr"] goodFormals)
    "foreign-realpath realpath shape"
  expectLeft "nonfunction-spelling"
    (mkMod "unsafe" "ccall" False goodArgs ["addr"] goodFormals)
    "foreign-realpath realpath shape"
  putStrLn "JvmProductionFfirealpathCheck: ok"
