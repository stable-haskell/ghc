-- SPDX-License-Identifier: Apache-2.0
-- | Behavioral triad for shared nullary join workers (slot
-- joinblock33) through the public 'lowerProductionArchive' only.
-- (R) Nested jumped-to joins whose arms each jump to the next join:
-- per-use inlining multiplies the innermost body by every arm
-- path (the @GHC.Internal.IO.Encoding.UTF8@ @code_length@ 178180
-- shape); the shared-worker lowering emits each body once and
-- the module lowers. (+) Single jumps (variable and nullary
-- application spellings), a void\/state-only join, and a join
-- captured by a local function (lanes restored from the capturing
-- worker's parameters). (-) Result-shape mismatch, a join applied
-- to arguments, a self-capturing join, and a join body capturing
-- an unknown non-global all refuse fail-closed.
-- Standalone: ghc --make -inative-hs/mstg -inative-hs/driver
-- -inative-hs/jstg JvmProductionJoinblock33Check.hs
-- (not run this wave: source-only, integrator-owned checks).
module Main (main) where

import Control.Monad (unless)
import Data.List (isInfixOf)
import qualified Data.ByteString as BS
import JvmProductionLower (lowerProductionArchive)
import MstgAst
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

unitName, modName :: String
unitName = "main"; modName = "Joinblock33Check"
top :: MstgIdent
top = MstgIdent (Just unitName) (Just modName) "v" "entry" Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
xId, tokenId, wildId, yId, fId :: MstgIdent
xId = loc "x" 0; tokenId = loc "s" 1; wildId = loc "wild" 2
yId = loc "y" 3; fId = loc "f" 4
jId :: Int -> MstgIdent
jId i = loc ("j" ++ show i) (10 + toInteger i)
ghostId :: MstgIdent
ghostId = MstgIdent (Just "ghost-unit") (Just "Ghost") "v" "g" Nothing Nothing
bnd :: MstgIdent -> String -> MstgBinder
bnd i r = MstgBinder i [MstgRep r] Nothing
intOp :: MstgExpr
intOp = MOp (MPrimOp "+#") [MVarArg xId, MLitArg (NumberLit "int" "1")]
  [MstgRep "int"] Nothing
pairOp :: MstgExpr
pairOp = MOp (MPrimOp "quotRemInt#")
  [MVarArg xId, MLitArg (NumberLit "int" "3")]
  (map MstgRep ["int", "int"]) Nothing
joinBind :: MstgIdent -> [String] -> MstgExpr -> MstgBind
joinBind j reps body = MstgBind (bnd j "lifted")
  (MClosure "jumped-to" "dont-care" [] [] body (Just (map MstgRep reps)) Nothing)
-- Deeply nested joins: each body cases on @x@ and jumps to the next
-- join from both arms, so per-use expansion is exponential in depth.
nestedBody :: Int -> Int -> MstgExpr
nestedBody depth i
  | i >= depth = intOp
  | otherwise = MLetNoEscape False [joinBind (jId (i + 1)) ["int"] (nestedBody depth (i + 1))]
      (MCase (MVar xId) (bnd wildId "int") (MPrimAlt (MstgRep "int"))
        [ MstgAlt MDefaultAlt [] (MVar (jId (i + 1)))
        , MstgAlt (MLitAlt (NumberLit "int" "1")) [] (MVar (jId (i + 1))) ])
nestedExpr :: MstgExpr
nestedExpr = MLetNoEscape False [joinBind (jId 0) ["int"] (nestedBody 14 0)] (MVar (jId 0))
-- A local function capturing the join: its worker must capture the
-- join's underlying lanes and transfer to the shared worker.
capturedExpr :: MstgExpr
capturedExpr = MLetNoEscape False [joinBind (jId 0) ["int"] intOp]
  (MLetNoEscape False
    [MstgBind (bnd fId "lifted")
      (MClosure "reentrant" "current" [jId 0, xId] [bnd yId "int"]
        (MVar (jId 0)) (Just [MstgRep "int"]) Nothing)]
    (MApp fId [MVarArg xId]))
example :: [String] -> [String] -> MstgExpr -> MstgExpr -> Either String Int
example entryRes declRes joinBody body =
  (\(classes, _) -> sum (map (BS.length . snd) classes)) <$>
    lowerProductionArchive [m]
  where
    entry = MstgBind (bnd top "lifted")
      (MClosure "reentrant" "dont-care" []
        [bnd xId "int", bnd tokenId "void"]
        (MLetNoEscape False [joinBind (jId 0) declRes joinBody] body)
        (Just (map MstgRep entryRes)) Nothing)
    m = MstgModule unitName modName "jvm25" "3.0" [] [] [] [] [] [MBindGroup False [entry]]
intExample :: MstgExpr -> Either String Int
intExample body = example ["int"] ["int"] intOp body
run :: Either String Int -> Bool
run (Right n) = n > 0 && n < 300000
run (Left _) = False
rejects :: String -> Either String Int -> Bool
rejects needle = either (isInfixOf needle) (const False)
checks :: [(String, Bool)]
checks =
  [ ("R-nested-joins-shared", run (intExample nestedExpr))
  , ("+-single-jump-var", run (intExample (MVar (jId 0))))
  , ("+-single-jump-app", run (intExample (MApp (jId 0) [])))
  , ("+-captured-join", run (intExample capturedExpr))
  , ("+-void-join", run (example [] []
      (MOp (MPrimOp "yield#") [MVarArg tokenId] [] Nothing) (MVar (jId 0))))
  , ("-shape-mismatch", rejects "join result shape"
      (example ["int"] ["int", "int"] pairOp (MVar (jId 0))))
  , ("-applied-to-args", rejects "nullary join"
      (intExample (MApp (jId 0) [MVarArg xId])))
  , ("-self-capture", rejects "recursive join captures itself"
      (example ["int"] ["int"] (MVar (jId 0)) (MVar (jId 0))))
  , ("-unknown-capture", rejects "join body captures unknown"
      (example ["int"] ["int"] (MVar ghostId) (MVar (jId 0))))
  ]
main :: IO ()
main = do
  let failures = [n | (n, ok) <- checks, not ok]
  mapM_ (\n -> hPutStrLn stderr ("FAIL " ++ n)) failures
  unless (null failures) exitFailure
  putStrLn ("JvmProductionJoinblock33Check ok=" ++ show (length checks))
