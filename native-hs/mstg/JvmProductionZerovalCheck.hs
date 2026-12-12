-- SPDX-License-Identifier: Apache-2.0
-- | Triad for zero-argument tail evaluation in 'JvmProductionLower'
-- ('lowerAppTail'\/'lowerVarTail'), through the public
-- 'lowerProductionProgram' output only:
-- (R) @MApp static []@\/@MApp addr []@ in reference position was
-- refused as "static value applied as function" although the slot
-- is already WHNF, and @MVar g@ for a local function was lowered as
-- an implicit zero-argument call (arity refusal) instead of the
-- @Pap.ofFunction@ value.
-- (+) WHNF static\/addr zero-arg returns, CAF zero-arg demand via
-- @enterForCaseReturn@ (no demand bypass), local-function @Pap@
-- value, unboxed word local return.
-- (-) static\/addr\/CAF zero-arg in word position, static\/CAF
-- applied to arguments, function\/word values in the wrong lane.
-- Standalone (not run this wave): ghc --make -inative-hs/mstg
-- -inative-hs/driver -inative-hs/jstg JvmProductionZerovalCheck.hs
module Main (main) where
import Control.Monad (unless)
import Data.Char (ord)
import Data.List (isInfixOf)
import qualified Data.ByteString as BS
import MstgAst
import JvmProductionLower
  (ProductionLink (..), ProductionProgram (..), lowerProductionProgram)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
u :: String
u = "tu"
top :: String -> String -> String -> MstgIdent
top m ns n = MstgIdent (Just u) (Just m) ns n Nothing Nothing
binder :: String -> String -> String -> [String] -> MstgBinder
binder m ns n reps = MstgBinder (top m ns n) (map MstgRep reps) Nothing
fun :: String -> String -> [MstgBinder] -> MstgExpr -> [String] -> MstgBind
fun m n args body res = MstgBind (binder m "v" n [])
  (MClosure "reentrant" "" [] args body (Just (map MstgRep res)) Nothing)
intB :: String -> String -> MstgBinder
intB m n = binder m "v" n ["int"]
liftB :: String -> String -> MstgBinder
liftB m n = binder m "v" n ["lifted"]
mkMod :: String -> [MstgItem] -> MstgModule
mkMod m items = MstgModule
  { mstgUnit = u, mstgName = m, mstgTarget = "jvm25", mstgJstgVersion = "3.0"
  , mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [MstgDataCon (top m "d" "MkT") (top m "t" "T") 1 1
      (FieldReps [MstgRep "word"])]
  , mstgTyCons = [], mstgExternals = [], mstgItems = items }
entry :: String -> MstgExpr -> MstgItem
entry m body = MBindGroup False [fun m "main" [intB m "x"] body ["int"]]
caseWord :: String -> MstgExpr -> MstgExpr
caseWord m scrut = MCase scrut (binder m "v" "scr" ["lifted"]) MPolyAlt
  [MstgAlt (MDataAlt (top m "d" "MkT")) [binder m "v" "f" ["word"]]
    (MVar (top m "v" "f"))]
tblBind :: String -> MstgItem
tblBind m = MBindGroup False [MstgBind (binder m "v" "tbl1" ["lifted"])
  (MConRhs "singleton" (top m "d" "MkT") [MLitArg (NumberLit "word" "7")] Nothing)]
cafBind :: String -> MstgItem
cafBind m = MBindGroup False [MstgBind (binder m "v" "caf1" ["lifted"])
  (MClosure "updatable" "caf" [] []
    (MCon (top m "d" "MkT") [MLitArg (NumberLit "word" "7")])
    (Just [MstgRep "lifted"]) Nothing)]
strItem :: String -> MstgItem
strItem m = MStringItem (binder m "v" "str1" ["addr"]) "6869"
-- local function g (int -> int) bound by a non-recursive let
letFun :: String -> MstgExpr -> MstgExpr
letFun m body = MLet False
  [fun m "g" [intB m "y"] (MVar (top m "v" "y")) ["int"]] body
retFun :: String -> [String] -> MstgBind
retFun m res = fun m "retFun" [liftB m "a"] (letFun m (MVar (top m "v" "g"))) res
link :: Either a ProductionLink -> Maybe BS.ByteString
link res = case res of
  Left _ -> Nothing; Right l -> Just (BS.concat (map snd (prodClasses (plProgram l))))
link1 :: MstgModule -> Either String ProductionLink
link1 mm = lowerProductionProgram [mm] (mstgName mm ++ ".main")
resOf :: MstgModule -> Maybe BS.ByteString
resOf mm = link (link1 mm)
isL :: Either a b -> Bool
isL (Left _) = True; isL (Right _) = False
hasL :: Eq a => Either [a] b -> [a] -> Bool
hasL (Left why) n = n `isInfixOf` why; hasL (Right _) _ = False
hasB :: MstgModule -> [Char] -> Bool
hasB mm s = case resOf mm of
  Just b -> BS.pack ([0, fromIntegral (length s)] ++ map (fromIntegral . ord) s)
    `BS.isInfixOf` b; Nothing -> False
mStatic :: MstgModule
mStatic = mkMod "Zs" [tblBind "Zs", entry "Zs" (caseWord "Zs" (MApp (top "Zs" "v" "tbl1") []))]
mAddr :: MstgModule
mAddr = mkMod "Za" [strItem "Za", MBindGroup False
  [ fun "Za" "useAddrApp" [liftB "Za" "a"] (MApp (top "Za" "v" "str1") []) ["lifted"]
  , fun "Za" "main" [intB "Za" "x"] (MVar (top "Za" "v" "x")) ["int"] ]]
mCaf :: MstgModule
mCaf = mkMod "Zc" [cafBind "Zc", entry "Zc" (caseWord "Zc" (MApp (top "Zc" "v" "caf1") []))]
mStaticW :: MstgModule
mStaticW = mkMod "Zsw" [tblBind "Zsw", entry "Zsw" (MApp (top "Zsw" "v" "tbl1") [])]
mAddrArgs :: MstgModule
mAddrArgs = mkMod "Zaa" [strItem "Zaa", MBindGroup False
  [ fun "Zaa" "bad" [liftB "Zaa" "a"]
      (MApp (top "Zaa" "v" "str1") [MVarArg (top "Zaa" "v" "a")]) ["lifted"]
  , fun "Zaa" "main" [intB "Zaa" "x"] (MVar (top "Zaa" "v" "x")) ["int"] ]]
mCafW :: MstgModule
mCafW = mkMod "Zcw" [cafBind "Zcw", entry "Zcw" (MApp (top "Zcw" "v" "caf1") [])]
mCafArgs :: MstgModule
mCafArgs = mkMod "Zca" [cafBind "Zca", MBindGroup False
  [ fun "Zca" "bad" [liftB "Zca" "a"]
      (MApp (top "Zca" "v" "caf1") [MVarArg (top "Zca" "v" "a")]) ["lifted"]
  , fun "Zca" "main" [intB "Zca" "x"] (MVar (top "Zca" "v" "x")) ["int"] ]]
mFunVal :: MstgModule
mFunVal = mkMod "Zfv" [MBindGroup False
  [retFun "Zfv" ["lifted"], fun "Zfv" "main" [intB "Zfv" "x"] (MVar (top "Zfv" "v" "x")) ["int"]]]
mFunValW :: MstgModule
mFunValW = mkMod "Zfvw" [MBindGroup False
  [retFun "Zfvw" ["int"], fun "Zfvw" "main" [intB "Zfvw" "x"] (MVar (top "Zfvw" "v" "x")) ["int"]]]
mWord :: MstgModule
mWord = mkMod "Zw" [entry "Zw" (MVar (top "Zw" "v" "x"))]
mWordR :: MstgModule
mWordR = mkMod "Zwr" [MBindGroup False
  [fun "Zwr" "bad" [intB "Zwr" "x"] (MVar (top "Zwr" "v" "x")) ["lifted"]
  , fun "Zwr" "main" [intB "Zwr" "y"] (MVar (top "Zwr" "v" "y")) ["int"]]]
checks :: [(String, Bool)]
checks =
  [ ("R-static-zeroapp-scrutinee", not (isL (link1 mStatic)))
  , ("R-addr-zeroapp-return", not (isL (link1 mAddr)) && hasB mAddr "ghcjvm/rts/Addr")
  , ("R-localfun-var-pap", not (isL (link1 mFunVal)) && hasB mFunVal "ofFunction")
  , ("+caf-zeroapp-demand", not (isL (link1 mCaf)) && hasB mCaf "enterForCaseReturn")
  , ("+word-local-return", not (isL (link1 mWord)))
  , ("R-static-zeroapp-notword", hasL (link1 mStaticW) "zero-argument static value in word position")
  , ("-addr-applied-to-args", hasL (link1 mAddrArgs) "static value applied as function")
  , ("-caf-zeroapp-word", hasL (link1 mCafW) "zero-argument CAF in word position")
  , ("-caf-applied-to-args", hasL (link1 mCafArgs) "CAF applied to arguments")
  , ("-localfun-var-word", hasL (link1 mFunValW) "variable lane mismatch")
  , ("-word-var-lifted", hasL (link1 mWordR) "variable lane mismatch")
  ]
main :: IO ()
main = do
  let fails = [n | (n, ok) <- checks, not ok]
  mapM_ (\n -> hPutStrLn stderr ("FAIL " ++ n)) fails
  unless (null fails) exitFailure
  putStrLn ("JvmProductionZerovalCheck ok=" ++ show (length checks))
