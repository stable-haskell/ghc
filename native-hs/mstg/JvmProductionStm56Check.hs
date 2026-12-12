-- SPDX-License-Identifier: Apache-2.0
-- | Triad for STM transfer return shapes (slot stm56): @retry#@ in a
-- unit-result @STM ()@ worker through production lowering.
--
-- Regression: the pinned @Control.Concurrent.STM.TBQueue.$wwriteTBQueue@,
-- @$wunGetTBQueue@ and @Control.Concurrent.STM.TSem.$wwaitTSem@ workers
-- plan @type_reps []@ (@ResTuple []@) while their @retry#@ nodes carry
-- @["lifted"]@; the generic transfer shape check refused them although
-- @retry#@ diverges and never delivers that lane. Positive: @retry#@ in
-- both pinned shapes (empty and lifted), plus an @atomically#@ control.
-- Negative: a word or multi-lane @retry#@ position, an @int@ node rep, an
-- @atomically#@ in the empty shape, wrong arity and a non-token state
-- argument all refuse.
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
unitName = "main"; moduleName = "Stm56Check"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
voidId, actId, stId :: MstgIdent
voidId = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Prim")
  "v" "void#" Nothing Nothing
actId = loc "action" 0
stId = loc "st" 0
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
v :: MstgIdent -> MstgArg
v = MVarArg
voidB, actB, stB :: MstgBinder
voidB = b "void" [] 0
actB = b "action" ["lifted"] 0
stB = b "st" ["lifted"] 0
-- | Entryless module whose sole bind body is the STM op itself, with
-- the entry result reps given exactly (empty = the @STM ()@ worker).
mkMod :: String -> [MstgArg] -> [String] -> [String] -> [MstgBinder] -> MstgModule
mkMod opName args nodeReps entryReps formals = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where
    op = MOp (MPrimOp opName) args (map MstgRep nodeReps) Nothing
    bind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] formals op
        (Just (map MstgRep entryReps)) Nothing)
retryMod :: [MstgArg] -> [String] -> [String] -> MstgModule
retryMod args nodeReps entryReps = mkMod "retry#" args nodeReps entryReps [voidB]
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
main :: IO ()
main = do
  -- Regression (+): @retry#@ in the pinned empty (@STM ()@ worker) shape.
  expectCall "retry-empty-result"
    (retryMod [v voidId] ["lifted"] [])
    ["ghcjvm/rts/Stm", "retry", "(Lghcjvm/rts/Fiber;)I"]
  -- (+) @retry#@ in the pinned lifted (polymorphic wrapper) shape.
  expectCall "retry-lifted-result"
    (retryMod [v voidId] ["lifted"] ["lifted"])
    ["ghcjvm/rts/Stm", "retry"]
  expectCall "retry-unlifted-node"
    (retryMod [v voidId] ["unlifted"] ["unlifted"])
    ["ghcjvm/rts/Stm", "retry"]
  -- (+) value-producing control: @atomically#@ in its lifted shape.
  expectCall "atomically-lifted-result"
    (mkMod "atomically#" [v actId, v voidId] ["lifted"] ["lifted"]
      [actB, voidB])
    ["ghcjvm/rts/AtomicallyFrame", "push"]
  -- (-) arbitrary shapes stay refused: word and multi-lane positions.
  expectLeft "retry-word-result"
    (retryMod [v voidId] ["lifted"] ["int"])
  expectLeft "retry-multi-result"
    (retryMod [v voidId] ["lifted"] ["lifted", "lifted"])
  expectLeft "retry-empty-with-unlifted-node-in-word"
    (retryMod [v voidId] ["unlifted"] ["int"])
  -- (-) node-rep, arity and state-token malformations refuse.
  expectLeft "retry-int-node-rep"
    (retryMod [v voidId] ["int"] ["lifted"])
  expectLeft "retry-arity"
    (retryMod [] ["lifted"] [])
  expectLeft "retry-nontoken-state"
    (mkMod "retry#" [v stId] ["lifted"] [] [stB])
  -- (-) the empty-shape admission is retry-only: @atomically#@ delivers
  -- its action result, so the strict equality still applies to it.
  expectLeft "atomically-empty-result"
    (mkMod "atomically#" [v actId, v voidId] ["lifted"] [] [actB, voidB])
  putStrLn "JvmProductionStm56Check: ok"
