-- SPDX-License-Identifier: Apache-2.0
-- | Triad for trusted ConN lane adoption in 'JvmProductionLower'
-- (@lowerConValue@ general arm), exercised only through the public
-- 'lowerProductionProgram' output bytes:
-- (R) @Shape.N@ constructors (mixed (4,5), word-only (5,0),
-- ref-only (0,9)) adopt their fresh lane arrays via
-- @Con.ofTrustedArrays@ (was: @Con.make@ -> @ConN@ defensive clones);
-- (+) results are accepted allocations;
-- (-) flat shapes keep @Con.make@, and arity mismatches refuse.
-- Standalone: ghc --make -inative-hs/mstg -inative-hs/driver
-- -inative-hs/jstg JvmProductionConTrustedCheck.hs (not run in the
-- authoring wave; the coordinator runs installed checks).
module Main (main) where
import Control.Monad (unless)
import Data.Char (ord)
import qualified Data.ByteString as BS
import MstgAst
import JvmProductionLower
  ( ProductionLink (..), ProductionProgram (..), lowerProductionProgram )
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
unitName :: String
unitName = "tu"
top :: String -> String -> String -> MstgIdent
top m ns n = MstgIdent (Just unitName) (Just m) ns n Nothing Nothing
binder :: String -> String -> String -> [String] -> MstgBinder
binder m ns n reps = MstgBinder (top m ns n) (map MstgRep reps) Nothing
fun :: String -> String -> [MstgBinder] -> MstgExpr -> [String] -> MstgBind
fun m name args body res = MstgBind (binder m "v" name [])
  (MClosure "reentrant" "" [] args body (Just (map MstgRep res)) Nothing)
dc :: String -> String -> Integer -> [String] -> MstgDataCon
dc m n tag rs = MstgDataCon (top m "d" n) (top m "t" "T") tag
  (fromIntegral (length rs)) (FieldReps (map MstgRep rs))
mkMod :: String -> [MstgDataCon] -> [MstgItem] -> MstgModule
mkMod m cons items = MstgModule
  { mstgUnit = unitName, mstgName = m, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = cons, mstgTyCons = [], mstgExternals = [], mstgItems = items }
lit7 :: MstgExpr
lit7 = MLit (NumberLit "int" "7")
bytesOf :: Either String ProductionLink -> BS.ByteString
bytesOf (Right link) = BS.concat (map snd (prodClasses (plProgram link))); bytesOf (Left _) = BS.empty
hasUtf8 :: String -> BS.ByteString -> Bool
hasUtf8 s bs = BS.isInfixOf (BS.pack ([0, fromIntegral (length s)] ++ map (fromIntegral . ord) s)) bs
isLeft :: Either String a -> Bool
isLeft (Left _) = True; isLeft (Right _) = False
link1 :: MstgModule -> String -> Either String ProductionLink
link1 mm name = lowerProductionProgram [mm] (mstgName mm ++ "." ++ name)
-- One-constructor module: entry cases on a freshly built value.
-- Word lanes read the @x@ binder, ref lanes the @s@ string binder;
-- the body is the first word binder, or @7@ when there is none.
conMod :: String -> String -> [String] -> Int -> MstgModule
conMod m cn reps resultIdx =
  let con = top m "d" cn
      argFor "lifted" = MVarArg (top m "v" "s")
      argFor _ = MVarArg (top m "v" "x")
      alts = [ ( "f" ++ show i
               , if r == "lifted" then "lifted" else r)
             | (i, r) <- zip [0 :: Int ..] reps ]
      body = if resultIdx < 0 then lit7
             else MVar (top m "v" ("f" ++ show resultIdx))
      caseExpr = MCase (MCon con (map argFor reps)) (binder m "v" "scr" ["lifted"])
        MPolyAlt [MstgAlt (MDataAlt con)
            [binder m "v" n [r] | (n, r) <- alts] body]
      entry = MBindGroup False [fun m "main" [binder m "v" "x" ["int"]]
        caseExpr ["int"]]
  in mkMod m [dc m cn 1 reps]
       [ MStringItem (binder m "v" "s" ["addr"]) "6869", entry ]
trustedRes, wordsRes, refsRes, flatRes, w3r1Res :: Either String ProductionLink
trustedRes = link1 (conMod "ConTrustWide" "MkWide"
  ["int","int","int","int","lifted","lifted","lifted","lifted","lifted"] 0) "main"
wordsRes = link1 (conMod "ConTrustWords" "MkWords"
  ["int","int","int","int","int"] 0) "main"
refsRes = link1 (conMod "ConTrustRefs" "MkRefs"
  (replicate 9 "lifted") (-1)) "main"
flatRes = link1 (conMod "ConTrustFlat" "MkFlat"
  ["int","lifted","lifted"] 0) "main"
w3r1Res = link1 (conMod "ConTrustW3R1" "MkW3R1"
  ["int","int","int","lifted"] 0) "main"
-- Negative: a Shape.N name with a dropped lane still refuses.
arityMod :: MstgModule
arityMod =
  let m = "ConTrustArity"
      con = top m "d" "MkWide"
      caseExpr = MCase (MCon con [MVarArg (top m "v" "x")])
        (binder m "v" "scr" ["lifted"]) MPolyAlt
        [MstgAlt (MDataAlt con) [binder m "v" "f" ["int"]] lit7]
  in mkMod m [dc m "MkWide" 1 ["int","int","int","int","lifted"]]
       [MBindGroup False [fun m "main" [binder m "v" "x" ["int"]] caseExpr ["int"]]]
checks :: [(String, Bool)]
checks =
  [ ("R-wide-trusted", not (isLeft trustedRes)
      && hasUtf8 "ofTrustedArrays" (bytesOf trustedRes)
      && not (hasUtf8 "make" (bytesOf trustedRes)))
  , ("+words5-trusted", not (isLeft wordsRes)
      && hasUtf8 "ofTrustedArrays" (bytesOf wordsRes))
  , ("+refs9-trusted", not (isLeft refsRes)
      && hasUtf8 "ofTrustedArrays" (bytesOf refsRes))
  , ("-flat12-keeps-make", not (isLeft flatRes)
      && hasUtf8 "make" (bytesOf flatRes)
      && not (hasUtf8 "ofTrustedArrays" (bytesOf flatRes)))
  , ("-flat31-keeps-make", not (isLeft w3r1Res)
      && hasUtf8 "make" (bytesOf w3r1Res)
      && not (hasUtf8 "ofTrustedArrays" (bytesOf w3r1Res)))
  , ("-arity-mismatch", isLeft (link1 arityMod "main"))
  ]
main :: IO ()
main = do
  let failures = [name | (name, ok) <- checks, not ok]
  mapM_ (\name -> hPutStrLn stderr ("FAIL " ++ name)) failures
  unless (null failures) exitFailure
  putStrLn ("JvmProductionConTrustedCheck ok=" ++ show (length checks))
