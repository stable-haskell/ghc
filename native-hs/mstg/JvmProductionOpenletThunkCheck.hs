-- SPDX-License-Identifier: Apache-2.0
-- | Triad for open non-recursive local updatable\/single-entry
-- thunks in 'JvmProductionLower' (slot openlet):
-- (R) regression: an open local thunk capturing an enclosing word
-- and reference was refused ("open local thunk captures ...");
-- now it lowers to a THUNK cell whose saved lanes carry both
-- captures ('Thunk.of' \/ 'Thunk.singleEntry'), entered through
-- the RTS protocol (update on the updatable cell only).
-- (+) updatable @MClosure@ with declared free vars and
-- single-entry @MSingleEntry@ with syntactic frees both produce
-- info row @1,6,1,1,0,0,0,1;@ (THUNK, 1 word + 1 ref saved lanes).
-- (-) self-capture, unknown capture, and void-token capture all
-- refuse deterministically.
-- Standalone (not run this wave): ghc --make -inative-hs/mstg
-- -inative-hs/driver -inative-hs/jstg JvmProductionOpenletThunkCheck.hs
module Main (main) where

import Control.Monad (unless)
import Data.List (isInfixOf)
import qualified Data.ByteString as BS
import MstgAst
import JvmProductionLower (lowerProductionArchive)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

u :: String
u = "tu"
m :: String
m = "Openlet"
top :: String -> String -> String -> MstgIdent
top mm ns n = MstgIdent (Just u) (Just mm) ns n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
binder :: MstgIdent -> [String] -> MstgBinder
binder i reps = MstgBinder i (map MstgRep reps) Nothing

xI, pI, vI, tI, scrI, fI, gI, ghostI :: MstgIdent
xI = loc "x" 1
pI = loc "p" 5
vI = loc "v" 8
tI = loc "t" 3
scrI = loc "scr" 4
fI = loc "f" 6
gI = loc "g" 7
ghostI = loc "ghost" 9
mkT :: MstgIdent
mkT = top m "d" "MkT"

mkMod :: [MstgBind] -> MstgModule
mkMod binds = MstgModule
  { mstgUnit = u, mstgName = m, mstgTarget = "jvm25", mstgJstgVersion = "3.0"
  , mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [MstgDataCon mkT (top m "t" "T") 1 2
      (FieldReps [MstgRep "word", MstgRep "lifted"])]
  , mstgTyCons = [], mstgExternals = [], mstgItems = [MBindGroup False binds] }

thunkBody :: MstgExpr
thunkBody = MCon mkT [MVarArg xI, MVarArg pI]

letBody :: MstgExpr
letBody = MCase (MVar tI) (binder scrI ["lifted"]) MPolyAlt
  [MstgAlt (MDataAlt mkT) [binder fI ["word"], binder gI ["lifted"]] (MVar fI)]

entryFun :: MstgRhs -> [MstgBinder] -> MstgBind
entryFun rhs args = MstgBind (binder (top m "v" "entry") ["int"])
  (MClosure "reentrant" "" [] args
    (MLet False [MstgBind (binder tI ["lifted"]) rhs] letBody)
    (Just [MstgRep "int"]) Nothing)

baseArgs :: [MstgBinder]
baseArgs = [binder xI ["int"], binder pI ["lifted"]]

posUpdatable, posSingle, negSelf, negUnknown, negVoid :: MstgModule
posUpdatable = mkMod [entryFun
  (MClosure "updatable" "" [xI, pI] [] thunkBody (Just [MstgRep "lifted"]) Nothing)
  baseArgs]
posSingle = mkMod [entryFun (MSingleEntry thunkBody) baseArgs]
negSelf = mkMod [entryFun
  (MClosure "updatable" "" [tI] [] (MVar tI) (Just [MstgRep "lifted"]) Nothing)
  baseArgs]
negUnknown = mkMod [entryFun
  (MSingleEntry (MCon mkT [MVarArg ghostI, MVarArg pI])) baseArgs]
negVoid = mkMod [entryFun
  (MSingleEntry (MCon mkT [MLitArg (NumberLit "word" "7"), MVarArg vI]))
  (baseArgs ++ [binder vI ["void"]])]

-- The entry here takes @Int#@ plus a lifted capture source
-- (@Int# -> lifted -> Int#@), so 'lowerProductionProgram' refuses it
-- on entry shape ("entry must be Int# -> Int#") before any thunk
-- lowering runs. These are non-entry codegen tests: the archive
-- path plans and lowers the same module classes with no launcher
-- entry gate.
run :: MstgModule -> Either String String
run mm = case lowerProductionArchive [mm] of
  Left why -> Left why
  Right (classes, _jar) ->
    Right (concatMap (map (toEnum . fromEnum) . BS.unpack)
             (map snd classes))

isLeft :: Either String String -> Bool
isLeft (Left _) = True
isLeft _ = False

has :: String -> Either String String -> Bool
has frag (Right bytes) = frag `isInfixOf` bytes
has _ (Left _) = False

refusedWith :: String -> Either String String -> Bool
refusedWith frag (Left why) = frag `isInfixOf` why
refusedWith _ (Right _) = False

-- Packed Info rows embedded in the class bytes, for failure output.
infoRows :: String -> [String]
infoRows bytes =
  [ chunk ++ ";" | chunk <- splitSemi bytes, isRow chunk ]
  where
    isRow chunk = not (null chunk) && ',' `elem` chunk
      && all (\c -> (c >= '0' && c <= '9') || c == ',') chunk
    splitSemi [] = [[]]
    splitSemi (';' : rest) = [] : splitSemi rest
    splitSemi (c : rest) = case splitSemi rest of
      (h : t) -> (c : h) : t
      [] -> [[c]]

-- Actual outcome of one lowering, for stderr on failure.
detail :: Either String String -> String
detail (Left why) = "actual refusal: " ++ why
detail (Right bytes) = "actual info rows: " ++ show (infoRows bytes)

checks :: [(String, Bool, String)]
checks =
  let resU = run posUpdatable
      resS = run posSingle
      resSelf = run negSelf
      resUnk = run negUnknown
      resVoid = run negVoid
  in
  [ ("R-open-updatable-thunk", not (isLeft resU), detail resU)
  , ("R-open-single-thunk", not (isLeft resS), detail resS)
  , ("+updatable-info-row", has "1,6,1,1,0,0,0,1;" resU, detail resU)
  , ("+single-info-row", has "1,6,1,1,0,0,0,1;" resS, detail resS)
  , ("+updatable-factory", has "ghcjvm/rts/Thunk" resU, detail resU)
  , ("+updatable-not-single", not (has "singleEntry" resU), detail resU)
  , ("+single-factory", has "singleEntry" resS, detail resS)
  , ("-self-capture", refusedWith "captures itself" resSelf, detail resSelf)
  , ("-unknown-capture", refusedWith "captures unknown" resUnk, detail resUnk)
  , ("-void-capture", refusedWith "erased state token" resVoid, detail resVoid)
  ]

main :: IO ()
main = do
  let fails = [(n, d) | (n, ok, d) <- checks, not ok]
  mapM_ (\(n, d) -> hPutStrLn stderr ("FAIL " ++ n ++ ": " ++ d)) fails
  unless (null fails) exitFailure
  putStrLn ("JvmProductionOpenletThunkCheck ok=" ++ show (length checks))
