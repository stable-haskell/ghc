-- SPDX-License-Identifier: Apache-2.0
-- | Triad for constructor-value lowering in 'JvmProductionLower'
-- (@lowerConValue@/@findCtor@/@loadCons@/@lowerWFieldOps@), exercised
-- only through the public 'lowerProductionProgram' output bytes:
-- (R) nullary values carry the canonical cons info via @Con$C0@ (was:
-- anonymous @Con.of0@), canonical @I#@\/@C#@ boxes use the shared
-- @boxIntW1@\/@boxCharW1@ seam (was: fresh @W1@), and the canonical
-- two-word @StaticPtr@ registers through @Con.make@ (was: direct
-- @W2@); (+) mixed-field, plain-word, and word-field re-read shapes
-- keep their exact factories; (-) unknown constructors, arity
-- mismatches, unsupported reps, and duplicate rows refuse.
-- Standalone: ghc --make -inative-hs/mstg -inative-hs/driver
-- -inative-hs/jstg JvmProductionCtorValueCheck.hs (not run this wave).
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
ghcInternal :: String -> String -> MstgIdent
ghcInternal m n = MstgIdent (Just "ghc-internal") (Just m) "d" n Nothing Nothing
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
entry :: String -> MstgExpr -> MstgItem
entry m body = MBindGroup False [fun m "main" [binder m "v" "x" ["int"]] body ["int"]]
caseOn :: String -> MstgExpr -> MstgIdent -> [(String, String)] -> MstgExpr -> MstgExpr
caseOn m scrut con bs body = MCase scrut (binder m "v" "scr" ["lifted"]) MPolyAlt
  [MstgAlt (MDataAlt con) [binder m "v" n [r] | (n, r) <- bs] body]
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
iHash, cHash, spCon :: MstgIdent
iHash = ghcInternal "GHC.Internal.Types" "I#"
cHash = ghcInternal "GHC.Internal.Types" "C#"
spCon = ghcInternal "GHC.Internal.StaticPtr" "StaticPtr"
-- R: nullary constructor value under a tag-dispatching case.
nullaryMod :: MstgModule
nullaryMod = mkMod "CtorVNull" [dc "CtorVNull" "Unit" 1 []]
  [entry "CtorVNull" (caseOn "CtorVNull" (MCon (top "CtorVNull" "d" "Unit") [])
     (top "CtorVNull" "d" "Unit") [] lit7)]
nullaryRes :: Either String ProductionLink
nullaryRes = link1 nullaryMod "main"
-- R/+: canonical I# box, then its word field re-read in word position.
intBoxMod :: MstgModule
intBoxMod = mkMod "CtorVInt" []
  [entry "CtorVInt" (caseOn "CtorVInt"
     (MCon iHash [MVarArg (top "CtorVInt" "v" "x")]) iHash [("f", "int")]
     (MVar (top "CtorVInt" "v" "f")))]
intBoxRes :: Either String ProductionLink
intBoxRes = link1 intBoxMod "main"
-- R: canonical C# box from the pinned boot row.
charBoxMod :: MstgModule
charBoxMod = mkMod "CtorVChar" []
  [ entry "CtorVChar" (MVar (top "CtorVChar" "v" "x"))
  , MBindGroup False [fun "CtorVChar" "mkC" [binder "CtorVChar" "v" "a" ["word"]]
      (MCon cHash [MVarArg (top "CtorVChar" "v" "a")]) ["lifted"]] ]
charBoxRes :: Either String ProductionLink
charBoxRes = link1 charBoxMod "main"
-- +: mixed (word, ref, word) fields through general Con.make; the
-- second word field is re-read by word-lane index 1.
mixCons :: [MstgDataCon]
mixCons = [dc "CtorVMix" "MkMix" 1 ["int", "lifted", "word"]]
mixMod :: MstgModule
mixMod = mkMod "CtorVMix" mixCons
  [ MStringItem (binder "CtorVMix" "v" "s" ["addr"]) "6869"
  , entry "CtorVMix" (caseOn "CtorVMix"
      (MCon (top "CtorVMix" "d" "MkMix")
        [ MVarArg (top "CtorVMix" "v" "x"), MVarArg (top "CtorVMix" "v" "s")
        , MVarArg (top "CtorVMix" "v" "x") ])
      (top "CtorVMix" "d" "MkMix") [("a", "int"), ("b", "lifted"), ("c", "word")]
      (MVar (top "CtorVMix" "v" "c"))) ]
mixRes :: Either String ProductionLink
mixRes = link1 mixMod "main"
-- R: canonical two-word StaticPtr takes the registering Con.make leg.
spMod :: MstgModule
spMod = mkMod "CtorVSp"
  [MstgDataCon spCon (ghcInternal "GHC.Internal.StaticPtr" "StaticPtrT") 1 2
     (FieldReps [MstgRep "word64", MstgRep "word64"])]
  [ entry "CtorVSp" (MVar (top "CtorVSp" "v" "x"))
  , MBindGroup False [fun "CtorVSp" "mkSp"
      [binder "CtorVSp" "v" "a" ["word64"], binder "CtorVSp" "v" "b" ["word64"]]
      (MCon spCon [MVarArg (top "CtorVSp" "v" "a"), MVarArg (top "CtorVSp" "v" "b")])
      ["lifted"]] ]
spRes :: Either String ProductionLink
spRes = link1 spMod "main"
-- +: a non-canonical single-word shape keeps the direct W1 allocation.
plainMod :: MstgModule
plainMod = mkMod "CtorVW1" [dc "CtorVW1" "MkW" 1 ["word64"]]
  [ entry "CtorVW1" (MVar (top "CtorVW1" "v" "x"))
  , MBindGroup False [fun "CtorVW1" "mkW" [binder "CtorVW1" "v" "a" ["word64"]]
      (MCon (top "CtorVW1" "d" "MkW") [MVarArg (top "CtorVW1" "v" "a")]) ["lifted"]] ]
plainRes :: Either String ProductionLink
plainRes = link1 plainMod "main"
-- -: unknown constructor, arity mismatch, unsupported rep, duplicates.
unknownMod, arityMod, doubleMod, dupMod :: MstgModule
unknownMod = mkMod "CtorVUnk" []
  [entry "CtorVUnk" (caseOn "CtorVUnk" (MCon (top "CtorVUnk" "d" "Nope") [])
     (top "CtorVUnk" "d" "Nope") [] lit7)]
arityMod = mkMod "CtorVArity" mixCons
  [entry "CtorVArity" (caseOn "CtorVArity"
     (MCon (top "CtorVMix" "d" "MkMix") [MVarArg (top "CtorVArity" "v" "x")])
     (top "CtorVMix" "d" "MkMix") [("a", "int"), ("b", "lifted"), ("c", "word")] lit7)]
doubleMod = mkMod "CtorVDbl" [dc "CtorVDbl" "MkD" 1 ["double"]]
  [entry "CtorVDbl" (caseOn "CtorVDbl"
     (MCon (top "CtorVDbl" "d" "MkD") [MVarArg (top "CtorVDbl" "v" "x")])
     (top "CtorVDbl" "d" "MkD") [("f", "double")] lit7)]
dupMod = mkMod "CtorVDup" [dc "CtorVDup" "MkW" 1 ["word64"], dc "CtorVDup" "MkW" 1 ["word64"]]
  [entry "CtorVDup" (MVar (top "CtorVDup" "v" "x"))]
checks :: [(String, Bool)]
checks =
  [ ("R-nullary-ok", not (isLeft nullaryRes))
  , ("R-nullary-canonical-C0", hasUtf8 "ghcjvm/rts/Con$C0" (bytesOf nullaryRes))
  , ("R-intbox-ok", not (isLeft intBoxRes))
  , ("R-intbox-shared-seam", hasUtf8 "boxIntW1" (bytesOf intBoxRes))
  , ("+word-field-read", hasUtf8 "word" (bytesOf intBoxRes) && hasUtf8 "(I)J" (bytesOf intBoxRes))
  , ("R-charbox-shared-seam", not (isLeft charBoxRes) && hasUtf8 "boxCharW1" (bytesOf charBoxRes))
  , ("+mixed-make", not (isLeft mixRes) && hasUtf8 "make" (bytesOf mixRes))
  , ("R-staticptr-make", not (isLeft spRes) && hasUtf8 "make" (bytesOf spRes)
      && not (hasUtf8 "ghcjvm/rts/Con$W2" (bytesOf spRes)))
  , ("+plain-W1-direct", not (isLeft plainRes)
      && hasUtf8 "ghcjvm/rts/Con$W1" (bytesOf plainRes)
      && not (hasUtf8 "boxIntW1" (bytesOf plainRes)))
  , ("-unknown-constructor", isLeft (link1 unknownMod "main"))
  , ("-arity-mismatch", isLeft (link1 arityMod "main"))
  , ("-unsupported-double-rep", isLeft (link1 doubleMod "main"))
  , ("-duplicate-constructor-row", isLeft (link1 dupMod "main"))
  ]
main :: IO ()
main = do
  let failures = [name | (name, ok) <- checks, not ok]
  mapM_ (\name -> hPutStrLn stderr ("FAIL " ++ name)) failures
  unless (null failures) exitFailure
  putStrLn ("JvmProductionCtorValueCheck ok=" ++ show (length checks))