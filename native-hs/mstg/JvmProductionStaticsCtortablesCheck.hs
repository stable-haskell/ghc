-- SPDX-License-Identifier: Apache-2.0
-- | Triad for heap constructor selection (g37-ctortables):
-- (R) regression: a module whose table carries unboxed tuple/sum
-- rows (the 136\/207 census failure, e.g. GHC.Internal.Arr) now
-- plans, with heap rows only; (+)(positive) erased-field rows
-- (@HRefl@: arity 2, no physical reps; @STret@: arity 2, one) keep
-- their exact identities; (-)(negative) malformed layouts,
-- duplicate identities and unsafe arities refuse, and a static
-- binding over an unboxed constructor still refuses (not dropped).
-- Standalone: ghc --make -inative-hs/mstg -inative-hs/driver
-- -inative-hs/jstg JvmProductionStaticsCtortablesCheck.hs
module Main (main) where

import Control.Monad (unless)
import qualified LinkMetadata as L
import MstgAst
import JvmProductionStatics (dataManifest, heapConstructors)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

unitName, moduleName :: String
unitName = "ghc-internal"
moduleName = "GHC.Internal.CtortablesCheck"

top :: String -> String -> MstgIdent
top ns name = MstgIdent (Just unitName) (Just moduleName) ns name Nothing Nothing

identOf :: MstgIdent -> L.Identity
identOf i = L.Identity
  { L.identEntity = if miNamespace i == "d" then "constructor" else "binding"
  , L.identUnit = maybe "" id (miUnit i)
  , L.identModule = maybe "" id (miModule i)
  , L.identName = miName i
  , L.identNs = miNamespace i
  , L.identOrd = fmap fromInteger (miOrdinal i)
  , L.identParent = miParent i
  }

con :: String -> String -> Integer -> Integer -> MstgConLayout -> MstgDataCon
con name ty tag arity layout =
  MstgDataCon (top "d" name) (top "t" ty) tag arity layout

heap :: String -> Integer -> Integer -> [String] -> MstgDataCon
heap name tag arity reps = con name "T" tag arity (FieldReps (map MstgRep reps))

mkModule :: [MstgDataCon] -> [MstgItem] -> MstgModule
mkModule cons items = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = cons, mstgTyCons = [], mstgExternals = []
  , mstgItems = items
  }

-- R: census shape: unboxed tuple (#,#), MkSolo#, a sum row, and one
-- ordinary heap constructor; no items at all in Arr-like modules.
censusModule :: MstgModule
censusModule = mkModule
  [ con "(##)" "Void#" 1 0 (UnboxedLayout "tuple")
  , con "(#,#)" "(,)" 1 2 (UnboxedLayout "tuple")
  , con "MkSolo#" "Solo" 1 1 (UnboxedLayout "tuple")
  , con "(#_|_|#)" "Sum3" 2 1 (UnboxedLayout "sum")
  , con "Array" "Array" 1 4 (FieldReps (map MstgRep ["lifted", "lifted", "int", "unlifted"]))
  ] []

heapNames :: Either String [MstgDataCon] -> [String]
heapNames (Right cs) = [miName c | MstgDataCon c _ _ _ _ <- cs]
heapNames (Left _) = []

ctorRows :: Either String L.Manifest -> [(String, Int, [String])]
ctorRows (Right m) = [(L.identName (L.ctorId c), L.ctorTag c, L.ctorFieldReps c)
                     | c <- L.manifestConstructors m]
ctorRows (Left _) = []

isLeft :: Either a b -> Bool
isLeft (Left _) = True
isLeft (Right _) = False

erasedModule :: MstgModule
erasedModule = mkModule
  [ heap "HRefl" 1 2 []
  , heap "Refl" 1 1 []
  , heap "STret" 1 2 ["lifted"]
  , heap "TrApp" 3 6 ["word64", "word64", "lifted", "lifted", "lifted"]
  ] []

oneBad :: MstgDataCon -> MstgModule
oneBad c = mkModule [c] []

dupModule :: MstgModule
dupModule = mkModule [heap "MkT" 1 0 [], heap "MkT" 2 0 []] []

dupMixedModule :: MstgModule
dupMixedModule = mkModule
  [ heap "MkT" 1 0 [], con "MkT" "T" 1 1 (UnboxedLayout "tuple") ] []

-- A static (code-free) binding whose RHS constructs an unboxed
-- tuple: must refuse, never silently omit the row.
unboxedUseModule :: MstgModule
unboxedUseModule = mkModule
  [ con "(#,#)" "(,)" 1 2 (UnboxedLayout "tuple") ]
  [ MBindGroup False
      [ MstgBind (MstgBinder (top "v" "tbl1") [MstgRep "lifted"] Nothing)
          (MConRhs "singleton" (top "d" "(#,#)")
            [MLitArg (NumberLit "int" "1"), MLitArg (NumberLit "int" "2")] Nothing) ] ]

checks :: [(String, Bool)]
checks =
  [ -- R: unboxed rows no longer refuse the whole module; heap rows exact.
    ("R-census-heap-only", heapNames (heapConstructors identOf censusModule) == ["Array"])
  , ("R-census-manifest", ctorRows (dataManifest identOf censusModule)
      == [("Array", 1, ["lifted", "lifted", "int", "unlifted"])])
    -- +: erased fields: rep_arity > physical reps is valid GHC.
  , ("+erased-heap", heapNames (heapConstructors identOf erasedModule)
      == ["HRefl", "Refl", "STret", "TrApp"])
  , ("+erased-manifest", ctorRows (dataManifest identOf erasedModule)
      == [ ("HRefl", 1, []), ("Refl", 1, []), ("STret", 1, ["lifted"])
         , ("TrApp", 3, ["word64", "word64", "lifted", "lifted", "lifted"]) ])
    -- -: malformed layouts and unsafe arities fail closed.
  , ("-reps-exceed-arity", isLeft (heapConstructors identOf (oneBad (heap "MkT" 1 1 ["int", "int"]))))
  , ("-negative-arity", isLeft (heapConstructors identOf (oneBad (heap "MkT" 1 (-1) []))))
  , ("-arity-overflow", isLeft (heapConstructors identOf (oneBad (heap "MkT" 1 2147483648 []))))
  , ("-tag-zero", isLeft (heapConstructors identOf (oneBad (heap "MkT" 0 0 []))))
  , ("-tag-overflow", isLeft (heapConstructors identOf (oneBad (heap "MkT" 2147483648 0 []))))
  , ("-unknown-rep", isLeft (heapConstructors identOf (oneBad (heap "MkT" 1 1 ["bogus"]))))
  , ("-void-rep", isLeft (heapConstructors identOf (oneBad (heap "MkT" 1 1 ["void"]))))
  , ("-unknown-unboxed-kind", isLeft (heapConstructors identOf (oneBad (con "U" "U" 1 0 (UnboxedLayout "word")))))
  , ("-duplicate-heap", isLeft (heapConstructors identOf dupModule))
  , ("-duplicate-mixed-layout", isLeft (heapConstructors identOf dupMixedModule))
  , ("-manifest-duplicate", isLeft (dataManifest identOf dupModule))
    -- -: executable static use of an unboxed layout is not dropped.
  , ("-unboxed-static-use", isLeft (dataManifest identOf unboxedUseModule))
  ]

main :: IO ()
main = do
  let failures = [name | (name, ok) <- checks, not ok]
  mapM_ (\name -> hPutStrLn stderr ("FAIL " ++ name)) failures
  unless (null failures) exitFailure
  putStrLn ("JvmProductionStaticsCtortablesCheck ok=" ++ show (length checks))
