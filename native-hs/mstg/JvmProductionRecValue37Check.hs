-- SPDX-License-Identifier: Apache-2.0
-- | Triad for recursive constructor knots in 'JvmProductionLower':
-- (R) @let rec xs = MkC x xs in xs@ (the @GHC.Internal.List.repeat@
-- shape) lowered to the Java @linkHolder@\/@publish@ knot instead of
-- refusing @recursive value bind staged@, (+) a mutually recursive
-- two-constructor knot, (-) a non-lifted knot binder, an unknown
-- constructor, and a recursive selector bind all refuse fail-closed.
-- Standalone: ghc --make -inative-hs/mstg -inative-hs/driver
-- -inative-hs/jstg JvmProductionRecValue37Check.hs (not run this wave).
module Main (main) where

import Control.Monad (unless)
import qualified LinkMetadata as L
import MstgAst
import JvmProductionLower (lowerProductionProgram, plManifests)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

unitName :: String
unitName = "tu"

top :: String -> String -> String -> MstgIdent
top m ns n = MstgIdent (Just unitName) (Just m) ns n Nothing Nothing

binder :: String -> String -> String -> [String] -> MstgBinder
binder m ns n reps = MstgBinder (top m ns n) (map MstgRep reps) Nothing

mkMod :: String -> [MstgItem] -> MstgModule
mkMod modName items = MstgModule
  { mstgUnit = unitName
  , mstgName = modName
  , mstgTarget = "jvm25", mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [MstgDataCon (top modName "d" "MkC") (top modName "t" "T")
                      1 2 (FieldReps [MstgRep "lifted", MstgRep "lifted"])]
  , mstgTyCons = [], mstgExternals = []
  , mstgItems = MBindGroup False [entry] : items
  }
  where
    x = top modName "v" "input"
    entry = MstgBind (local modName "entry" ["lifted"])
      (MClosure "reentrant" "current" [] [local modName "input" ["int"]]
        (MVar x) (Just [MstgRep "int"]) Nothing)

conId, conX :: String -> MstgIdent
conId m = top m "d" "MkC"
conX m = top m "d" "MkX"

local :: String -> String -> [String] -> MstgBinder
local m n reps = binder m "v" n reps

knotBind :: String -> String -> [String] -> MstgIdent -> [MstgArg] -> MstgBind
knotBind m n reps con args =
  MstgBind (local m n reps) (MConRhs "current" con args Nothing)

xArg, xsArg, ysArg :: String -> MstgArg
xArg m = MVarArg (top m "v" "x")
xsArg m = MVarArg (top m "v" "xs")
ysArg m = MVarArg (top m "v" "ys")

fun :: String -> String -> MstgExpr -> MstgBind
fun m name body = MstgBind (local m name [])
  (MClosure "reentrant" "current" [] [local m "x" ["lifted"]] body
    (Just [MstgRep "lifted"]) Nothing)

-- R: self-knot xs = MkC x xs, body xs (repeat shape).
selfMod :: MstgModule
selfMod = mkMod "RecA"
  [ MBindGroup False
      [ fun "RecA" "rep"
          (MLet True
            [knotBind "RecA" "xs" ["lifted"] (conId "RecA") [xArg "RecA", xsArg "RecA"]]
            (MVar (top "RecA" "v" "xs"))) ] ]

-- +: mutual knot xs = MkC x ys; ys = MkC x xs, body xs.
mutualMod :: MstgModule
mutualMod = mkMod "RecB"
  [ MBindGroup False
      [ fun "RecB" "mut"
          (MLet True
            [ knotBind "RecB" "xs" ["lifted"] (conId "RecB") [xArg "RecB", ysArg "RecB"]
            , knotBind "RecB" "ys" ["lifted"] (conId "RecB") [xArg "RecB", xsArg "RecB"] ]
            (MVar (top "RecB" "v" "xs"))) ] ]

negMod :: String -> MstgBind -> MstgModule
negMod m bind = mkMod m
  [ MBindGroup False [fun m "main" (MLet True [bind] (MVar (top m "v" "xs")))] ]

negBinder, negCon, negSelector :: MstgModule
negBinder = negMod "RecC"
  (knotBind "RecC" "xs" ["unlifted"] (conId "RecC") [xArg "RecC", xsArg "RecC"])
negCon = negMod "RecD"
  (knotBind "RecD" "xs" ["lifted"] (conX "RecD") [xArg "RecD", xsArg "RecD"])
negSelector = negMod "RecE"
  (MstgBind (local "RecE" "xs" ["lifted"])
    (MSelector 0 (conId "RecE") (xArg "RecE")))

result :: MstgModule -> String -> Either String [(String, L.Manifest)]
result mod_ entry = case lowerProductionProgram [mod_] entry of
  Left why -> Left why
  Right link -> mapM over (plManifests link)
  where
    over (owner, text) = case L.decodeManifest text of
      Left why -> Left why
      Right man -> Right (owner, man)

isLeft :: Either String a -> Bool
isLeft (Left _) = True
isLeft (Right _) = False

hasBinding :: String -> Either String [(String, L.Manifest)] -> Bool
hasBinding _ (Left _) = False
hasBinding name (Right rows) =
  any (\man -> any (\b -> L.identName (L.bindingId b) == name) (L.manifestBindings man))
    [man | (_, man) <- rows]

diagLeft :: String -> Either String [(String, L.Manifest)] -> IO ()
diagLeft name (Left why) = hPutStrLn stderr (name ++ " refused: " ++ why)
diagLeft _ (Right _) = pure ()

diagAccepted :: String -> Either String [(String, L.Manifest)] -> IO ()
diagAccepted name (Right _) = hPutStrLn stderr (name ++ " unexpectedly accepted")
diagAccepted _ (Left _) = pure ()

regSelf, posMutual, negB, negC, negS :: Either String [(String, L.Manifest)]
regSelf = result selfMod "RecA.entry"
posMutual = result mutualMod "RecB.entry"
negB = result negBinder "RecC.entry"
negC = result negCon "RecD.entry"
negS = result negSelector "RecE.entry"

checks :: [(String, Bool)]
checks =
  [ ("R-repeat-self-knot", not (isLeft regSelf))
  , ("R-repeat-binding", hasBinding "rep" regSelf)
  , ("+mutual-knot", not (isLeft posMutual))
  , ("+mutual-binding", hasBinding "mut" posMutual)
  , ("-nonlifted-binder", isLeft negB)
  , ("-unknown-constructor", isLeft negC)
  , ("-recursive-selector", isLeft negS)
  ]

main :: IO ()
main = do
  let failures = [name | (name, ok) <- checks, not ok]
  mapM_ (\name -> hPutStrLn stderr ("FAIL " ++ name)) failures
  mapM_ (uncurry diagLeft) [("regSelf", regSelf), ("posMutual", posMutual)]
  mapM_ (uncurry diagAccepted)
    [("-nonlifted-binder", negB), ("-unknown-constructor", negC), ("-recursive-selector", negS)]
  unless (null failures) exitFailure
  putStrLn ("JvmProductionRecValue37Check ok=" ++ show (length checks))
