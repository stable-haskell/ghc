-- SPDX-License-Identifier: Apache-2.0
-- | Triad for recursive-group value binds in 'JvmProductionLower'
-- (slot groupvalue):
-- (R) regression: a self-referencing lifted value thunk in a
-- recursive let was refused ("recursive value bind staged");
-- now every group cell is allocated empty first
-- (@new Thunk(info)@) and filled via @Thunk.setEnv@ in the shared
-- fill phase before @Pap.seal@, so sibling/self captures name
-- initialized slots.
-- (+) singleton self-recursive thunk (word + self-ref captures)
-- and a mixed cyclic group (value thunk capturing a recursive
-- function sibling that captures the thunk back) both lower with
-- a @setEnv@ fill on a @ghcjvm/rts/Thunk@ cell.
-- (-) recursive word-result, single-entry, and void-capturing
-- value binds refuse deterministically.
-- Standalone (not run this wave): ghc --make -inative-hs/mstg
-- -inative-hs/driver -inative-hs/jstg JvmProductionGroupvalueCheck.hs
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
m = "Groupvalue"
top :: String -> String -> String -> MstgIdent
top mm ns n = MstgIdent (Just u) (Just mm) ns n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
binder :: MstgIdent -> [String] -> MstgBinder
binder i reps = MstgBinder i (map MstgRep reps) Nothing

xI, pI, vI, scrI, fI, gI, aI, voidI :: MstgIdent
xI = loc "x" 1
pI = loc "p" 5
vI = loc "v" 8
scrI = loc "scr" 4
fI = loc "f" 6
gI = loc "g" 7
aI = loc "a" 10
voidI = loc "st" 11
mkT :: MstgIdent
mkT = top m "d" "MkT"

mkMod :: [MstgBinder] -> [MstgBind] -> MstgModule
mkMod args binds = MstgModule
  { mstgUnit = u, mstgName = m, mstgTarget = "jvm25", mstgJstgVersion = "3.0"
  , mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [MstgDataCon mkT (top m "t" "T") 1 2
      (FieldReps [MstgRep "word", MstgRep "lifted"])]
  , mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False
      [MstgBind (binder (top m "v" "entry") ["int"])
        (MClosure "reentrant" "" [] args
          (MLet True binds
            (MCase (MVar vI) (binder scrI ["lifted"]) MPolyAlt
              [MstgAlt (MDataAlt mkT) [binder fI ["word"], binder gI ["lifted"]]
                 (MVar fI)]))
          (Just [MstgRep "int"]) Nothing)]]
  }

baseArgs :: [MstgBinder]
baseArgs = [binder xI ["int"], binder pI ["lifted"]]

selfThunk :: MstgBind
selfThunk = MstgBind (binder vI ["lifted"])
  (MClosure "updatable" "" [pI, vI] []
    (MCon mkT [MVarArg xI, MVarArg vI]) (Just [MstgRep "lifted"]) Nothing)

funSibling :: MstgBind
funSibling = MstgBind (binder gI ["lifted"])
  (MClosure "reentrant" "" [vI] [binder aI ["lifted"]]
    (MVar vI) (Just [MstgRep "lifted"]) Nothing)

mixedThunk :: MstgBind
mixedThunk = MstgBind (binder vI ["lifted"])
  (MClosure "updatable" "" [gI] []
    (MCon mkT [MVarArg xI, MVarArg gI]) (Just [MstgRep "lifted"]) Nothing)

posSelf, posMixed, negWord, negSingle, negVoid :: MstgModule
posSelf = mkMod baseArgs [selfThunk]
posMixed = mkMod baseArgs [mixedThunk, funSibling]
negWord = mkMod baseArgs
  [MstgBind (binder vI ["int"])
    (MClosure "updatable" "" [] [] (MLit (NumberLit "int" "7"))
      (Just [MstgRep "int"]) Nothing)]
negSingle = mkMod baseArgs
  [MstgBind (binder vI ["lifted"])
    (MSingleEntry (MCon mkT [MVarArg xI, MVarArg vI]))]
negVoid = mkMod (baseArgs ++ [binder voidI ["void"]])
  [MstgBind (binder vI ["lifted"])
    (MClosure "updatable" "" [voidI, vI] []
      (MCon mkT [MLitArg (NumberLit "word" "7"), MVarArg vI])
      (Just [MstgRep "lifted"]) Nothing)]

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

detail :: Either String String -> String
detail (Left why) = "actual refusal: " ++ why
detail (Right _) = "actual: lowered"

checks :: [(String, Bool, String)]
checks =
  let resSelf = run posSelf
      resMixed = run posMixed
      resWord = run negWord
      resSingle = run negSingle
      resVoid = run negVoid
  in
  [ ("R-self-recursive-value", not (isLeft resSelf), detail resSelf)
  , ("+self-setEnv", has "setEnv" resSelf, detail resSelf)
  , ("+self-thunk-cell", has "ghcjvm/rts/Thunk" resSelf, detail resSelf)
  , ("+mixed-cyclic", not (isLeft resMixed), detail resMixed)
  , ("+mixed-setEnv", has "setEnv" resMixed, detail resMixed)
  , ("-word-value", refusedWith "recursive word value bind" resWord
      , detail resWord)
  , ("-single-entry-value", refusedWith "recursive single-entry" resSingle
      , detail resSingle)
  , ("-void-capture", refusedWith "erased state token" resVoid
      , detail resVoid)
  ]

main :: IO ()
main = do
  let fails = [(n, d) | (n, ok, d) <- checks, not ok]
  mapM_ (\(n, d) -> hPutStrLn stderr ("FAIL " ++ n ++ ": " ++ d)) fails
  unless (null fails) exitFailure
  putStrLn ("JvmProductionGroupvalueCheck ok=" ++ show (length checks))
