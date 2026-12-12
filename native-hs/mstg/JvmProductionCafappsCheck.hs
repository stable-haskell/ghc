-- SPDX-License-Identifier: Apache-2.0
-- | Triad for a @caf@ statics-slot cell applied to arguments in
-- 'JvmProductionLower.lowerAppTail' (cafapps):
-- (R) @MApp caf [args]@ refused with "CAF applied to arguments
-- staged" instead of lowering through the real @Apply@ entries
-- with the bare @Thunk.cafThunk@ cell as target (the Java
-- compiler's CALL-OF-THUNK @genericApply@ path; @Apply@ enters
-- the thunk itself, so no @forceEnter@ precedes the apply).
-- (+) word (@apply1W@), reference (@apply1R@), single-void
-- (@applyVoid@), word/void and ref/void, two-word (@apply2WW@),
-- and three-argument @ApplyFrame@ shapes all link.
-- (-) noncallable @addr@\/@static@ slots applied as functions,
-- a zero-argument CAF in word position, an untyped-lane argument,
-- an unbound argument, and an unlinked foreign CAF all refuse.
-- Standalone (not run this wave): ghc --make -inative-hs/mstg
-- -inative-hs/driver -inative-hs/jstg JvmProductionCafappsCheck.hs
module Main (main) where

import Control.Monad (unless)
import Data.List (isInfixOf)
import qualified Data.ByteString as BS
import MstgAst
import JvmProductionBootIndex (readProductionBootIndex)
import JvmProductionLower (lowerProductionArchive, lowerProductionArchiveWith)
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
mkMod :: String -> [MstgItem] -> MstgModule
mkMod m items = MstgModule
  { mstgUnit = u, mstgName = m, mstgTarget = "jvm25", mstgJstgVersion = "3.0"
  , mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [MstgDataCon (top m "d" "MkT") (top m "t" "T") 1 1 (FieldReps [MstgRep "word"])]
  , mstgTyCons = [], mstgExternals = [], mstgItems = items }
fun :: String -> String -> [MstgBinder] -> MstgExpr -> [String] -> MstgBind
fun m n args body res = MstgBind (binder m "v" n [])
  (MClosure "reentrant" "" [] args body (Just (map MstgRep res)) Nothing)
cafA, tblA, str1A, xId :: MstgIdent
cafA = top "CafA" "v" "caf1"; tblA = top "CafA" "v" "tbl1"
str1A = top "CafA" "v" "str1"; xId = top "CafA" "v" "x"
voidA :: MstgIdent
voidA = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Prim") "v" "void#" Nothing Nothing
cafBind :: MstgBind
cafBind = MstgBind (binder "CafA" "v" "caf1" ["lifted"])
  (MClosure "updatable" "caf" [] []
    (MVar (top "CafA" "v" "worker"))
    (Just [MstgRep "lifted"]) Nothing)
caseWord :: String -> MstgExpr -> MstgExpr
caseWord m scrut = MCase scrut (binder m "v" "scr" ["lifted"]) MPolyAlt
  [MstgAlt (MDataAlt (top m "d" "MkT")) [binder m "v" "f" ["word"]] (MVar (top m "v" "f"))]
modA :: MstgExpr -> MstgModule
modA entry = mkMod "CafA"
  [ MStringItem (binder "CafA" "v" "str1" ["addr"]) "6869"
  , MBindGroup False [ MstgBind (binder "CafA" "v" "tbl1" ["lifted"])
      (MConRhs "singleton" (top "CafA" "d" "MkT") [MLitArg (NumberLit "word" "7")] Nothing)
    , fun "CafA" "worker" [binder "CafA" "v" "y" ["int"]]
        (MVar (top "CafA" "v" "y")) ["int"]
    , cafBind
    , fun "CafA" "entry" [binder "CafA" "v" "x" ["int"]] entry ["int"] ] ]
modB :: MstgModule
modB = mkMod "CafB" [ MBindGroup False
  [ fun "CafB" "entry" [binder "CafB" "v" "x" ["int"]]
      (caseWord "CafB" (MApp cafA [MVarArg (top "CafB" "v" "x")])) ["int"] ] ]
run :: [MstgModule] -> String -> Either String ProductionProgram
run mods entry = case lowerProductionProgram mods entry of
  Left why -> Left why
  Right link -> Right (plProgram link)
bytesOf :: ProductionProgram -> String
bytesOf prog = map (toEnum . fromIntegral)
  (concatMap (BS.unpack . snd) (prodClasses prog))
has :: String -> Either String ProductionProgram -> Bool
has needle (Right prog) = needle `isInfixOf` bytesOf prog
has _ (Left _) = False
lacks :: String -> Either String ProductionProgram -> Bool
lacks needle (Right prog) = not (needle `isInfixOf` bytesOf prog)
lacks _ (Left _) = False
isL :: Either String ProductionProgram -> Bool
isL (Left _) = True; isL (Right _) = False
xA, tblArg, voidArg, lit1 :: MstgArg
xA = MVarArg xId; tblArg = MVarArg tblA; voidArg = MVarArg voidA
lit1 = MLitArg (NumberLit "int" "1")
cafApp :: [MstgArg] -> MstgExpr
cafApp = MApp cafA
-- BenchmarkHarness.runBenchmark1 enters an imported arity-zero cell
-- (exitFailure) with a void state token under a one-lane tuple case.
archiveApply :: MstgIdent -> [MstgArg] -> Either String String
archiveApply target args = do
  let provider = mkMod "CafA" [MBindGroup False
        [ MstgBind (binder "CafA" "v" "tbl1" ["lifted"])
            (MConRhs "singleton" (top "CafA" "d" "MkT") [MLitArg (NumberLit "word" "7")] Nothing)
        , fun "CafA" "worker" [binder "CafA" "v" "s" ["void"]] (MVar tblA) ["lifted"]
        , cafBind ]]
      out = binder "CafB" "v" "out" ["lifted"]
      solo = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "MkSolo#" Nothing Nothing
      body = MCase (MApp target args) (binder "CafB" "v" "ds" ["lifted"]) (MMultiAlt 1)
        [MstgAlt (MDataAlt solo) [out] (MVar (top "CafB" "v" "out"))]
      client = mkMod "CafB" [MBindGroup False
        [fun "CafB" "use" [binder "CafB" "v" "state" ["void"]] body ["lifted"]]]
  (_, jar) <- lowerProductionArchive [provider]
  boot <- readProductionBootIndex jar
  (classes, _) <- lowerProductionArchiveWith boot [client]
  pure (concatMap (map (toEnum . fromEnum) . BS.unpack . snd) classes)

checks :: [(String, Bool)]
checks =
  [ ("R-archive-caf-multi-void", either (const False) ("applyVoid" `isInfixOf`) archiveVoid)
  , ("+archive-caf-multi-state", either (const False) ("applyVoid" `isInfixOf`)
      (archiveApply cafA [MVarArg (top "CafB" "v" "state")]))
  , ("-archive-static-multi", either (const True) (const False) (archiveApply tblA [voidArg]))
  , ("-archive-caf-nullary-multi", either (const True) (const False) (archiveApply cafA []))
  , -- (R) regression: CAF applied to a word arg formerly refused staged;
    -- now apply1W on the bare cell, with no prior forceEnter.
    ("R-caf-word-apply", has "apply1W" rWord && lacks "enterForCaseReturn" rWord)
    -- (+): exact Apply entries selected by each argument's lane
  , ("+caf-ref-apply", has "apply1R" (run [modA (caseWord "CafA" (cafApp [tblArg]))] "CafA.entry"))
  , ("+caf-void-apply", has "applyVoid" (run [modA (cafApp [voidArg])] "CafA.entry"))
  , ("+caf-word-void", has "applyWordVoid" (run [modA (cafApp [xA, voidArg])] "CafA.entry"))
  , ("+caf-ref-void", has "applyRefVoid" (run [modA (cafApp [tblArg, voidArg])] "CafA.entry"))
  , ("+caf-two-word", has "apply2WW" (run [modA (cafApp [xA, lit1])] "CafA.entry"))
  , ("+caf-three-frames", has "apply1W" rThree && has "ghcjvm/rts/ApplyFrame" rThree)
    -- (-): noncallable slots, word-position nullary CAF, bad lanes refuse
  , ("-static-applied", isL (run [modA (MApp tblA [xA])] "CafA.entry"))
  , ("-addr-applied", isL (run [modA (MApp str1A [xA])] "CafA.entry"))
  , ("-caf-nullary-word", isL (run [modA (cafApp [])] "CafA.entry"))
  , ("-caf-double-arg", isL (run [modA (cafApp [MLitArg (NumberLit "double" "1.0")])] "CafA.entry"))
  , ("-caf-unbound-arg", isL (run [modA (cafApp [MVarArg (top "CafA" "v" "ghost")])] "CafA.entry"))
  , ("-caf-foreign-unlinked", isL (run [modB] "CafB.entry"))
  ]
  where
    archiveVoid = archiveApply cafA [voidArg]
    rWord = run [modA (cafApp [xA])] "CafA.entry"
    rThree = run [modA (cafApp [xA, lit1, tblArg])] "CafA.entry"
main :: IO ()
main = do
  let fails = [n | (n, ok) <- checks, not ok]
  mapM_ (\n -> hPutStrLn stderr ("FAIL " ++ n)) fails
  case archiveApply cafA [voidArg] of
    Left why -> hPutStrLn stderr why
    Right _ -> pure ()
  unless (null fails) exitFailure
  putStrLn ("JvmProductionCafappsCheck ok=" ++ show (length checks))
