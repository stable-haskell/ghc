-- SPDX-License-Identifier: Apache-2.0
-- | Triad for the array-free direct thunk arms in 'lowerThunk':
-- a non-recursive (0 words, 1|2 refs) thunk used to emit a fresh
-- zero @long[]@ plus a fresh @Object[n]@ (thunkLaneArray) and hand
-- them to @Thunk.of@, which dispatched straight to @new R1/R2@ --
-- two dead allocations per cell (measured: append worker sat
-- thunk, 11.5 MB @Object[2]@ + 8.4 MB zero @long[]@ per run on
-- Temurin). The (0,1)/(0,2) arms now emit the capture loads in
-- @refCaps@ order directly to @Thunk.ofRef1@/@ofRef2@ (resp.
-- @singleEntryOfRef1@/@singleEntryOfRef2@ for single-entry
-- binds), the factories @Thunk.of@/@singleEntry@ dispatch to for
-- exactly these lanes: same cell class, same descriptor order,
-- same entry kind and update semantics. Every other shape and
-- the recursive arm keep the lane-array/setEnv forms verbatim.
--
-- (R) (0,2) updatable thunk emits @ofRef2@ and no array-form
-- @Thunk.of@/@singleEntry@ call.
-- (+) (0,1) emits @ofRef1@; single-entry (0,1)/(0,2) emit
-- @singleEntryOfRef1@/@singleEntryOfRef2@; zero-capture keeps
-- @of0@.
-- (-) a word+ref (1,1) and a (0,3) capture keep the array-form
-- @Thunk.of@ descriptor and emit no @ofRef*@ factory; a
-- recursive (self-capturing) twin keeps @setEnv@ and emits no
-- @ofRef*@; an unknown capture still refuses fail-closed.
-- Standalone: ghc --make -inative-hs/mstg -inative-hs/driver
-- -inative-hs/jstg JvmProductionThunkRefCheck.hs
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
m = "ThunkRef"
top :: String -> String -> String -> MstgIdent
top mm ns n = MstgIdent (Just u) (Just mm) ns n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
binder :: MstgIdent -> [String] -> MstgBinder
binder i reps = MstgBinder i (map MstgRep reps) Nothing

fI, pI, qI, wI, jI, unkI :: MstgIdent
fI = loc "f" 6
pI = loc "p" 7
qI = loc "q" 8
wI = loc "w" 9
jI = loc "j" 4
unkI = loc "u" 99
mkT :: MstgIdent
mkT = top m "d" "MkT"
mkW :: MstgIdent
mkW = top m "d" "MkW"

mkMod :: [MstgBinder] -> [MstgDataCon] -> Bool -> MstgBind -> MstgModule
mkMod args cons recursive bind = MstgModule
  { mstgUnit = u, mstgName = m, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = cons, mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False
      [MstgBind (binder (top m "v" "entry") ["lifted"])
        (MClosure "reentrant" "" [] args
          (MLet recursive [bind] (MVar jI))
          (Just [MstgRep "lifted"]) Nothing)]]
  }

con2, con1, conW :: MstgDataCon
con2 = MstgDataCon mkT (top m "t" "T") 1 2
  (FieldReps [MstgRep "lifted", MstgRep "lifted"])
con1 = MstgDataCon mkT (top m "t" "T") 1 1 (FieldReps [MstgRep "lifted"])
conW = MstgDataCon mkW (top m "t" "W") 1 1 (FieldReps [MstgRep "word"])

refP :: MstgIdent -> MstgBinder
refP i = binder i ["lifted"]
intP :: MstgIdent -> MstgBinder
intP i = binder i ["int"]

thunkBind :: MstgRhs -> MstgBind
thunkBind rhs = MstgBind (binder jI ["lifted"]) rhs

r2Mod, r1Mod, se1Mod, se2Mod, zeroMod, mixedMod, wideMod, unkMod, recMod
  :: MstgModule
r2Mod = mkMod [refP fI, refP pI] [con2] False
  (thunkBind (MThunk (MCon mkT [MVarArg fI, MVarArg pI])))
r1Mod = mkMod [refP fI] [con1] False
  (thunkBind (MThunk (MCon mkT [MVarArg fI])))
se1Mod = mkMod [refP fI] [con1] False
  (thunkBind (MSingleEntry (MCon mkT [MVarArg fI])))
se2Mod = mkMod [refP fI, refP pI] [con2] False
  (thunkBind (MSingleEntry (MCon mkT [MVarArg fI, MVarArg pI])))
zeroMod = mkMod [intP wI] [conW] False
  (thunkBind (MThunk (MCon mkW [MLitArg (NumberLit "word" "7")])))
mixedMod = mkMod [intP wI, refP fI] [con1] False
  (thunkBind (MClosure "updatable" "" [wI, fI] []
    (MCon mkT [MVarArg fI]) (Just [MstgRep "lifted"]) Nothing))
wideMod = mkMod [refP fI, refP pI, refP qI] [con1] False
  (thunkBind (MClosure "updatable" "" [fI, pI, qI] []
    (MCon mkT [MVarArg fI]) (Just [MstgRep "lifted"]) Nothing))
-- Keep a valid function argument and one known capture so the
-- refusal must come from the other capture, not the entry shape.
unkMod = mkMod [refP pI] [con2] False
  (thunkBind (MThunk (MCon mkT [MVarArg unkI, MVarArg pI])))
recMod = mkMod [refP fI, refP pI] [con2] True
  (thunkBind (MClosure "updatable" "" [fI, pI, jI] []
    (MCon mkT [MVarArg fI, MVarArg pI]) (Just [MstgRep "lifted"]) Nothing))

run :: MstgModule -> Either String String
run mm = case lowerProductionArchive [mm] of
  Left why -> Left why
  Right (classes, _jar) ->
    Right (concatMap (map (toEnum . fromEnum) . BS.unpack)
             (map snd classes))

has :: String -> Either String String -> Bool
has frag (Right bytes) = frag `isInfixOf` bytes
has _ (Left _) = False
lacks :: String -> Either String String -> Bool
lacks needle r = case r of
  Right bytes -> not (needle `isInfixOf` bytes)
  Left _ -> False
allOf :: [Either String String -> Bool] -> Either String String -> Bool
allOf ps r = all (\p -> p r) ps
leftWith :: String -> Either String String -> Bool
leftWith needle (Left why) = needle `isInfixOf` why
leftWith _ (Right _) = False

infoObj :: String
infoObj = "Ljava/lang/Object;"
arrDesc, ofRef1Desc, ofRef2Desc :: String
arrDesc = "(Lghcjvm/rts/Info;[J[Ljava/lang/Object;)Lghcjvm/rts/Thunk;"
ofRef1Desc = "(Lghcjvm/rts/Info;" ++ infoObj ++ ")Lghcjvm/rts/Thunk;"
ofRef2Desc = "(Lghcjvm/rts/Info;" ++ infoObj ++ infoObj
  ++ ")Lghcjvm/rts/Thunk;"
seNames :: [String]
seNames = ["singleEntry", "singleEntryOfRef1", "singleEntryOfRef2"]
refNames :: [String]
refNames = ["ofRef1", "ofRef2"]

checks :: [(String, Bool)]
checks =
  [ ("R-r2-direct", allOf
      ([has "ghcjvm/rts/Thunk", has "ofRef2", has ofRef2Desc
       , lacks arrDesc, lacks "singleEntry"] ++ map lacks seNames)
      (run r2Mod))
  , ("+r1-direct", allOf
      ([has "ofRef1", has ofRef1Desc, lacks arrDesc,
        lacks "ofRef2"] ++ map lacks seNames)
      (run r1Mod))
  , ("+se1-direct", allOf
      [has "singleEntryOfRef1", has ofRef1Desc, lacks arrDesc,
       lacks "ofRef2", lacks "singleEntryOfRef2"]
      (run se1Mod))
  , ("+se2-direct", allOf
      [has "singleEntryOfRef2", has ofRef2Desc, lacks arrDesc,
       lacks "singleEntryOfRef1"]
      (run se2Mod))
  , ("+zero-of0", allOf
      [has "of0", lacks arrDesc, lacks "ofRef1", lacks "ofRef2"]
      (run zeroMod))
  , ("-mixed-keeps-array", allOf
      ([has arrDesc] ++ map lacks refNames ++ map lacks seNames)
      (run mixedMod))
  , ("-wide-keeps-array", allOf
      ([has arrDesc] ++ map lacks refNames ++ map lacks seNames)
      (run wideMod))
  , ("-recursive-keeps-setEnv", allOf
      ([has "setEnv"] ++ map lacks refNames ++ map lacks seNames)
      (run recMod))
  , ("-unknown-capture-refused",
      leftWith "captures unknown" (run unkMod))
  ]

main :: IO ()
main = do
  let fails = [n | (n, ok) <- checks, not ok]
  mapM_ (\n -> hPutStrLn stderr ("FAIL " ++ n)) fails
  unless (null fails) exitFailure
  putStrLn ("JvmProductionThunkRefCheck ok=" ++ show (length checks))
