-- SPDX-License-Identifier: Apache-2.0
-- | Triad for the thunk info flag (@Info.captureWordsFullWidth@) in
-- 'JvmProductionLower' @lowerThunk@\/@partitionCaps@: (R) float\/narrow
-- pack flag 0 (Java @Codegen.captureWordsFullWidth@ proves only
-- INT\/INT64\/WORD\/WORD64\/DOUBLE). (+) int\/double, ref-only, and
-- exactly 64 word (case field, flag 0) \/ 64 ref (flag 1) captures
-- admit. (-) 65 in either lane refuses. 64\/65 modules use 63\/64
-- valid formals + a case-bound extra, so the 65th capture reaches
-- @thunkCaptures@ (65 formals die in @planBind@ first). Behavioral
-- via public 'lowerProductionArchive' + packed info rows in bytes.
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
m = "Capinfo"
top :: String -> String -> String -> MstgIdent
top mm ns n = MstgIdent (Just u) (Just mm) ns n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
binder :: MstgIdent -> [String] -> MstgBinder
binder i reps = MstgBinder i (map MstgRep reps) Nothing

wI, pI, tI, scrI, fI, gI :: MstgIdent
wI = loc "w" 1
pI = loc "p" 5
tI = loc "t" 3
scrI = loc "scr" 4
fI = loc "f" 6
gI = loc "g" 7
mkT :: MstgIdent
mkT = top m "d" "MkT"
cI :: Int -> MstgIdent
cI i = loc ("c" ++ show i) (100 + fromIntegral i)

mkMod :: [MstgBind] -> MstgModule
mkMod binds = MstgModule
  { mstgUnit = u, mstgName = m, mstgTarget = "jvm25", mstgJstgVersion = "3.0"
  , mstgHeader = [], mstgAdvisory = [], mstgTyCons = [], mstgExternals = []
  , mstgDataCons = [MstgDataCon mkT (top m "t" "T") 1 2 (FieldReps [MstgRep "word", MstgRep "lifted"])]
  , mstgItems = [MBindGroup False binds] }

letBody :: MstgExpr
letBody = MCase (MVar tI) (binder scrI ["lifted"]) MPolyAlt
  [MstgAlt (MDataAlt mkT) [binder fI ["word"], binder gI ["lifted"]] (MVar fI)]

entryFun :: MstgRhs -> [MstgBinder] -> MstgBind
entryFun rhs args = MstgBind (binder (top m "v" "entry") ["int"])
  (MClosure "reentrant" "" [] args (MLet False [MstgBind (binder tI ["lifted"]) rhs] letBody)
    (Just [MstgRep "int"]) Nothing)

-- One word formal of the given rep plus one lifted formal, thunk-captured.
oneWord :: String -> MstgModule
oneWord rep = mkMod [entryFun
  (MClosure "updatable" "" [wI, pI] []
    (MCon mkT [MVarArg wI, MVarArg pI]) (Just [MstgRep "lifted"]) Nothing)
  [binder wI [rep], binder pI ["lifted"]]]

refOnly :: MstgModule
refOnly = mkMod [entryFun
  (MSingleEntry (MCon mkT [MLitArg (NumberLit "word" "7"), MVarArg pI]))
  [binder pI ["lifted"]]]

-- | Valid-formal entry (<=64\/lane, @planBind@ admits) casing on a
-- lifted formal (arm binds @f@ word\/@g@ ref); arm thunk declares
-- formals + case extra, so 65th capture hits @thunkCaptures@.
capMod :: [MstgBinder] -> MstgIdent -> [MstgIdent] -> MstgExpr -> MstgModule
capMod args scrut caps body = mkMod [MstgBind (binder (top m "v" "entry") ["int"])
  (MClosure "reentrant" "" [] args
    (MCase (MVar scrut) (binder scrI ["lifted"]) MPolyAlt
      [MstgAlt (MDataAlt mkT) [binder fI ["word"], binder gI ["lifted"]]
        (MLet False [MstgBind (binder tI ["lifted"])
          (MClosure "updatable" "" caps [] body (Just [MstgRep "lifted"]) Nothing)] letBody)])
    (Just [MstgRep "int"]) Nothing)]

-- | @n@ int formals + lifted scrutinee @p@; captures + @f@\/@g@.
capWords :: Int -> MstgModule
capWords n = capMod (map (\c -> binder c ["int"]) cs ++ [binder pI ["lifted"]]) pI
  (cs ++ [fI, gI]) (MCon mkT [MVarArg fI, MVarArg gI]) where cs = map cI [1 .. n]

-- | @n@ lifted formals, scrutinee @c1@; captures + @g@ (ref).
capRefs :: Int -> MstgModule
capRefs n = capMod (map (\c -> binder c ["lifted"]) cs) (cI 1)
  (cs ++ [gI]) (MCon mkT [MLitArg (NumberLit "word" "7"), MVarArg gI])
  where cs = map cI [1 .. n]

run :: MstgModule -> Either String String
run mm = case lowerProductionArchive [mm] of
  Left why -> Left why
  Right (classes, _jar) -> Right (concatMap (map (toEnum . fromEnum) . BS.unpack) (map snd classes))
has :: String -> Either String String -> Bool
has frag (Right bytes) = frag `isInfixOf` bytes
has _ (Left _) = False

refusedWith :: String -> Either String String -> Bool
refusedWith frag (Left why) = frag `isInfixOf` why
refusedWith _ (Right _) = False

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

detail :: Either String String -> String
detail (Left why) = "actual refusal: " ++ why
detail (Right bytes) = "actual info rows: " ++ show (infoRows bytes)

checks :: [(String, Bool, String)]
checks =
  let resFloat = run (oneWord "float")
      resNarrow = run (oneWord "int32")
      resInt = run (oneWord "int")
      resDouble = run (oneWord "double")
      resRefOnly = run refOnly
      resW64 = run (capWords 63)
      resW65 = run (capWords 64)
      resR64 = run (capRefs 63)
      resR65 = run (capRefs 64)
  in
  [ ("R-float-thunk-flag0", has "1,6,1,1,0,0,0,0;" resFloat, detail resFloat)
  , ("R-narrow-thunk-flag0", has "1,6,1,1,0,0,0,0;" resNarrow, detail resNarrow)
  , ("+int-thunk-flag1", has "1,6,1,1,0,0,0,1;" resInt, detail resInt)
  , ("+double-thunk-flag1", has "1,6,1,1,0,0,0,1;" resDouble, detail resDouble)
  , ("+refonly-thunk-flag1", has "1,6,0,1,0,0,0,1;" resRefOnly, detail resRefOnly)
  , ("+words64-case-flag0", has "2,6,64,1,0,0,0,0;" resW64, detail resW64)
  , ("-words65-refused", refusedWith "captures 65w/1r lanes, more than 64 registers per lane" resW65, detail resW65)
  , ("+refs64-case-flag1", has "2,6,0,64,0,0,0,1;" resR64, detail resR64)
  , ("-refs65-refused", refusedWith "captures 0w/65r lanes, more than 64 registers per lane" resR65, detail resR65)
  ]

main :: IO ()
main = do
  let fails = [(n, d) | (n, ok, d) <- checks, not ok]
  mapM_ (\(n, d) -> hPutStrLn stderr ("FAIL " ++ n ++ ": " ++ d)) fails
  unless (null fails) exitFailure
  putStrLn ("JvmProductionCapinfoCheck ok=" ++ show (length checks))
