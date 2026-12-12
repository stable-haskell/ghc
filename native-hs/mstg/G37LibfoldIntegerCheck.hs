-- SPDX-License-Identifier: Apache-2.0
-- | G37 libfold triad (INV-QUAL-007) for exact @$fNumInteger@
-- @(+,-,*)@ folding on the non-JVM library path. Module shape mirrors
-- the pinned @-O0@ @LibA.baseVal = 40 + 2@ capture (defaulted
-- @Integer@: saturated @IS@ satellites feeding the class-op
-- application): pre-fix the LLVM whole-module emitter refuses with
-- @unknown callee ... GHC.Internal.Num.+@; the folded @IS@ result
-- emits. Overflow and spoofed-identity legs stay unfolded and fail
-- closed downstream. All legs go through 'compileLibraryTargets'.
-- Build: ghc --make -O1 -Wall -Werror -threaded -package base
--   -package bytestring -package containers -package directory
--   -package filepath -package unix
--   -inative-hs/mstg -inative-hs/jstg -inative-hs/clr
--   -inative-hs/llvm -inative-hs/wasmgc -inative-hs/driver
--   -inative-hs/codegen -inative-hs/declscc
--   -main-is Main native-hs/mstg/G37LibfoldIntegerCheck.hs
--   -o /tmp/g37libfold-check
module Main (main) where

import Control.Monad (unless, when)
import qualified Data.ByteString as BS
import MstgAst
import MstgLibraryTargets (compileLibraryTargets)
import StgMultiTargetPipeline (MultiTarget (..), TargetArtifact (..))
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

lifted :: MstgRep
lifted = MstgRep "lifted"
intRep :: MstgRep
intRep = MstgRep "int"
conId :: String -> String -> MstgIdent
conId ns n = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Bignum.Integer") ns n Nothing Nothing
isCon, ipCon, inCon, integerTy :: MstgIdent
isCon = conId "d" "IS"
ipCon = conId "d" "IP"
inCon = conId "d" "IN"
integerTy = conId "t" "Integer"
numId :: String -> MstgIdent
numId n = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Num") "v" n Nothing Nothing
satId :: Integer -> MstgIdent
satId o = MstgIdent (Just "main") (Just "LibA") "v" "baseVal_sat" Nothing (Just o)
valId :: MstgIdent
valId = MstgIdent (Just "main") (Just "LibA") "v" "baseVal" Nothing Nothing

-- | Saturated @IS@ satellite binder, exactly the pinned @-O0@ shape.
satItem :: Integer -> Integer -> MstgItem
satItem ord v = MBindGroup False [MstgBind binder rhs]
  where
    binder = MstgBinder (satId ord) [lifted] (Just False)
    rhs = MConRhs "dont-care" isCon [MLitArg (NumberLit "int" (show v))] Nothing

-- | @LibA@ module: @baseVal = op $dict (IS x) (IS y)@ as an updatable CAF.
libModule :: MstgIdent -> MstgIdent -> Integer -> Integer -> MstgModule
libModule op dict x y = MstgModule
  { mstgUnit = "main"
  , mstgName = "LibA"
  , mstgTarget = "jvm25"
  , mstgJstgVersion = "2.2-draft"
  , mstgHeader = []
  , mstgAdvisory = []
  , mstgDataCons = [MstgDataCon isCon integerTy 1 1 (FieldReps [intRep])]
  , mstgTyCons = [MstgTyCon integerTy [(isCon, 1), (ipCon, 2), (inCon, 3)]]
  , mstgExternals =
      [ MstgExternal dict 0 "absent" "other" (Just [lifted]) Nothing
      , MstgExternal op 1 "absent" "class-op" (Just [lifted]) Nothing
      ]
  , mstgItems = [satItem 0 y, satItem 1 x, valItem]
  }
  where
    valItem = MBindGroup False [MstgBind (MstgBinder valId [lifted] (Just True)) rhs]
    rhs = MClosure "updatable" "caf" [] [] body (Just [lifted]) Nothing
    body = MApp op [MVarArg dict, MVarArg (satId 1), MVarArg (satId 0)]

dictOk :: MstgIdent
dictOk = numId "$fNumInteger"

-- | @LibA@ module with caller-supplied items (satellites, chains,
-- cycles, shadowed lets) over the standard declarations.
withItems :: [MstgItem] -> MstgModule
withItems items = (libModule (numId "+") dictOk 40 2) {mstgItems = items}

plusBody :: MstgIdent -> MstgIdent -> MstgExpr
plusBody a b = MApp (numId "+") [MVarArg dictOk, MVarArg a, MVarArg b]

valWithBody :: MstgExpr -> MstgItem
valWithBody body = MBindGroup False [MstgBind (MstgBinder valId [lifted] (Just True)) rhs]
  where rhs = MClosure "updatable" "caf" [] [] body (Just [lifted]) Nothing

-- | Chain satellite @x_n@: @x_0 = IS 1@, @x_{n+1} = x_n + x_n@.
chainId :: Int -> MstgIdent
chainId n = MstgIdent (Just "main") (Just "LibA") "v" "chain" Nothing (Just (toInteger n))

chainItem :: Int -> MstgItem
chainItem 0 = MBindGroup False [MstgBind binder rhs]
  where
    binder = MstgBinder (chainId 0) [lifted] (Just False)
    rhs = MConRhs "dont-care" isCon [MLitArg (NumberLit "int" "1")] Nothing
chainItem n = MBindGroup False [MstgBind binder rhs]
  where
    binder = MstgBinder (chainId n) [lifted] (Just False)
    body = plusBody (chainId (n - 1)) (chainId (n - 1))
    rhs = MClosure "updatable" "caf" [] [] body (Just [lifted]) Nothing

-- | @x_levels + x_levels@ over the doubling chain from @IS 1@.
chainModule :: Int -> MstgModule
chainModule levels = withItems (map chainItem [0 .. levels] ++ [valWithBody finalBody])
  where finalBody = plusBody (chainId levels) (chainId levels)

-- | Two-satellite cycle @a = b + s0@, @b = a + s0@, used by the result.
cyclicModule :: MstgModule
cyclicModule = withItems [satItem 0 2, satItem 1 40, cycItem (chainId 100) (chainId 101), cycItem (chainId 101) (chainId 100), valWithBody (plusBody (chainId 100) (satId 0))]

-- | Self-cycle @s = s + s0@, used by the result.
selfCyclicModule :: MstgModule
selfCyclicModule = withItems [satItem 0 2, satItem 1 40, cycItem (chainId 102) (chainId 102), valWithBody (plusBody (chainId 102) (satId 0))]

cycItem :: MstgIdent -> MstgIdent -> MstgItem
cycItem mine other = MBindGroup False [MstgBind binder rhs]
  where
    binder = MstgBinder mine [lifted] (Just False)
    body = plusBody other (satId 0)
    rhs = MClosure "updatable" "caf" [] [] body (Just [lifted]) Nothing

-- | A closed, nullary integer binding accepted by the library
-- emitter. Keeping this binding identical in every lexical test
-- isolates whether the local identifier shadows an operand.
localValue :: MstgRhs
localValue = MConRhs "dont-care" isCon [MLitArg (NumberLit "int" "11")] Nothing

letShadowModule :: MstgIdent -> MstgModule
letShadowModule shadowed = withItems [satItem 0 2, satItem 1 40, valWithBody body]
  where
    body = MLet False [MstgBind (MstgBinder shadowed [lifted] (Just False)) localValue]
      (plusBody (satId 1) (satId 0))

-- | Result closure capturing a satellite identity as a free local.
freeCaptureModule :: MstgModule
freeCaptureModule = withItems [satItem 0 2, satItem 1 40, freeValItem]
  where
    freeValItem = MBindGroup False [MstgBind (MstgBinder valId [lifted] (Just True)) rhs]
    rhs = MClosure "updatable" "caf" [satId 1] [] (plusBody (satId 1) (satId 0)) (Just [lifted]) Nothing

run :: MstgModule -> IO (Either String [TargetArtifact])
run mm = compileLibraryTargets (\_ -> pure (Left "jvm archive leg unused")) False [TargetLlvmBc] [mm]

leg :: String -> Bool -> IO Bool
leg name ok = do
  unless ok $ hPutStrLn stderr ("FAIL " ++ name)
  when ok $ putStrLn ("PASS " ++ name)
  pure ok

isRightWithArtifact :: Either String [TargetArtifact] -> Bool
isRightWithArtifact (Right [TargetArtifact TargetLlvmBc bytes _]) = not (BS.null bytes)
isRightWithArtifact _ = False

main :: IO ()
main = do
  let good op x y = run (libModule (numId op) dictOk x y)
  -- Regression: the exact captured shape (40 + 2) refused pre-fix.
  r1 <- leg "R1 40+2 folds and emits llvm-bc" . isRightWithArtifact =<< good "+" 40 2
  -- Positives: every eligible operator, negative operands, i64 bounds.
  p1 <- leg "P1 40-2 emits" . isRightWithArtifact =<< good "-" 40 2
  p2 <- leg "P2 6*7 emits" . isRightWithArtifact =<< good "*" 6 7
  p3 <- leg "P3 -5+5 emits" . isRightWithArtifact =<< good "+" (-5) 5
  p4 <- leg "P4 maxint+0 emits" . isRightWithArtifact =<< good "+" 9223372036854775807 0
  p5 <- leg "P5 minint-0 emits" . isRightWithArtifact =<< good "-" (-9223372036854775808) 0
  -- Negatives: unchanged applications refuse downstream, fail-closed.
  n1 <- leg "N1 spoofed dict refused" . isLeft =<< run (libModule (numId "+") spoofDict 40 2)
  n2 <- leg "N2 overflow result refused (no truncation)" . isLeft =<< good "+" 9223372036854775807 1
  n3 <- leg "N3 unsupported op refused" . isLeft =<< good "div" 40 2
  n4 <- leg "N4 mul overflow refused (no truncation)" . isLeft =<< good "*" 4611686018427387904 2
  -- Regression: 40-level repeated-operand chain from IS 1
  -- (x_{n+1} = x_n + x_n) re-evaluated exponentially pre-fix.
  r2 <- leg "R2 40-level doubling chain folds and emits" . isRightWithArtifact =<< run (chainModule 40)
  -- Negatives: chains and cycles refuse promptly, truncated never.
  n5 <- leg "N5 63-level doubling overflow refused" . isLeft =<< run (chainModule 63)
  n6 <- leg "N6 two-satellite cycle refused" . isLeft =<< run cyclicModule
  n7 <- leg "N7 self-cycle refused" . isLeft =<< run selfCyclicModule
  -- Negatives: lexical collisions refuse (head, dict, captured
  -- operand, let-bound operand); an unrelated local still folds.
  n8 <- leg "N8 let-bound head refused" . isLeft =<< run (letShadowModule (numId "+"))
  n9 <- leg "N9 let-bound dict refused" . isLeft =<< run (letShadowModule dictOk)
  n10 <- leg "N10 let-bound operand refused" . isLeft =<< run (letShadowModule (satId 1))
  n11 <- leg "N11 free-captured operand refused" . isLeft =<< run freeCaptureModule
  local <- run (letShadowModule (MstgIdent Nothing Nothing "v" "unrelated" Nothing (Just 901)))
  case local of
    Left why -> hPutStrLn stderr ("local binding refused: " ++ why)
    Right _ -> pure ()
  p6 <- leg "P6 unrelated let local still folds" (isRightWithArtifact local)
  unless (and [r1, p1, p2, p3, p4, p5, n1, n2, n3, n4, r2, n5, n6, n7, n8, n9, n10, n11, p6]) exitFailure
  putStrLn "G37LibfoldIntegerCheck: all checks passed"
  where
    spoofDict = MstgIdent (Just "ghc-interna1") (Just "GHC.Internal.Num") "v" "$fNumInteger" Nothing Nothing
    isLeft (Left _) = True
    isLeft (Right _) = False
