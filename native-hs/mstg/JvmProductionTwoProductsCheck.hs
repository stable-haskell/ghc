-- SPDX-License-Identifier: Apache-2.0
-- | Triad for the two-product Integer region (Note [Two-product
-- Integer region without intermediate boxes] in
-- 'JvmProductionLower'): two strict @IS@ boxes over signed word
-- variables feeding two pinned @integerMul@ calls, summed by a
-- pinned @integerAdd@ and a tail pinned @integerAdd@, must link
-- @ghcjvm\/rts\/BigNatOps.evalTwoProductsOrNull@ through the public
-- emitter only ('lowerProductionArchive' /
-- 'lowerProductionArchiveWith').  The caller checks use the production
-- archive path and inspect the emitted classes.
--
-- * Regression (pre-fix reproducer on base e4f328a15): the same
--   clients emit the two @IS@ constructions plus four ordinary
--   binary trials and never @evalTwoProductsOrNull@, so every "+"
--   leg below fails on the base emitter.
-- * Positive: the canonical region (folded @+#@ primop between the
--   products, commuted sum), the direct second box, fully commuted
--   actuals with a literal-first primop, @-#@ in both orders and
--   @negateInt#@ link the region entry.
-- * Negative (declines never link the region entry; the boxes are
--   constructed and the ordinary trials run, or the shape refuses):
--   a tail @integerSub@, an @integerAdd@ in place of the second
--   multiply, a @*#@ primop, a @word@ primop binder, a duplicated
--   product binder, the bias aliasing the first multiplier, a
--   non-application tail, a duplicated sum actual, a literal
--   multiplier actual, a spoofed @IS@ identity, unsigned word
--   formals, an unlifted product binder and a callee shadowed by a
--   product binder.
--
-- Standalone: ghc --make -inative-hs/mstg -inative-hs/driver
-- -inative-hs/jstg JvmProductionTwoProductsCheck.hs
module Main (main) where

import Control.Monad (unless)
import Data.List (isInfixOf)
import qualified Data.ByteString as BS
import MstgAst
import JvmProductionBootIndex (readProductionBootIndex)
import JvmProductionLower
  ( lowerProductionArchive, lowerProductionArchiveWith )
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

intMod :: String
intMod = "GHC.Internal.Bignum.Integer"

intId :: String -> String -> MstgIdent
intId ns n = MstgIdent (Just "ghc-internal") (Just intMod) ns n Nothing Nothing
worker :: String -> MstgIdent
worker = intId "v"
isCon, ipCon, inCon, integerTy :: MstgIdent
isCon = intId "d" "IS"; ipCon = intId "d" "IP"; inCon = intId "d" "IN"
integerTy = intId "t" "Integer"

intCtors :: [MstgDataCon]
intCtors =
  [ MstgDataCon isCon integerTy 1 1 (FieldReps [MstgRep "int"])
  , MstgDataCon ipCon integerTy 2 1 (FieldReps [MstgRep "unlifted"])
  , MstgDataCon inCon integerTy 3 1 (FieldReps [MstgRep "unlifted"]) ]

binder :: MstgIdent -> [String] -> MstgBinder
binder ident reps = MstgBinder ident (map MstgRep reps) Nothing

localId :: String -> Integer -> MstgIdent
localId n k = MstgIdent Nothing Nothing "v" n Nothing (Just k)

s1Id, m1Id, s2Id, m2Id, biasId, box1Id, p1Id, wId, box2Id, p2Id, sumId
  :: MstgIdent
s1Id = localId "s1" 0; m1Id = localId "m1" 1; s2Id = localId "s2" 2
m2Id = localId "m2" 3; biasId = localId "bias" 4; box1Id = localId "box1" 5
p1Id = localId "p1" 6; wId = localId "w" 7; box2Id = localId "box2" 8
p2Id = localId "p2" 9; sumId = localId "sum" 10

mulF, addF, subF :: MstgIdent
mulF = worker "integerMul"; addF = worker "integerAdd"
subF = worker "integerSub"

xId, yId :: MstgIdent
xId = localId "x" 20; yId = localId "y" 21

-- | One pinned worker definition: @name x y = x@ over lifted reps.
workerBind :: String -> MstgBind
workerBind name = MstgBind (binder (worker name) ["lifted"])
  (MClosure "reentrant" "dont-care" []
    [binder xId ["lifted"], binder yId ["lifted"]]
    (MVar xId) (Just [MstgRep "lifted"]) Nothing)

provider :: MstgModule
provider = MstgModule
  { mstgUnit = "ghc-internal", mstgName = intMod, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = intCtors
  , mstgTyCons = [MstgTyCon integerTy [(isCon, 1), (ipCon, 2), (inCon, 3)]]
  , mstgExternals = []
  , mstgItems = [MBindGroup False
      (map workerBind ["integerMul", "integerAdd", "integerSub"])] }

clientId :: MstgIdent
clientId = MstgIdent (Just "main") (Just "TwoProdClient") "v" "entry" Nothing Nothing

-- | Archive client: @entry s1 m1 s2 m2 bias = body@ with
-- caller-supplied reps for the two signed word formals.
clientWith :: String -> String -> MstgExpr -> MstgModule
clientWith s1Rep s2Rep body = MstgModule
  { mstgUnit = "main", mstgName = "TwoProdClient", mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = intCtors
  , mstgTyCons = [MstgTyCon integerTy [(isCon, 1), (ipCon, 2), (inCon, 3)]]
  , mstgExternals = []
  , mstgItems = [MBindGroup False [entryBind]] }
  where
    entryBind = MstgBind (binder clientId ["lifted"])
      (MClosure "reentrant" "dont-care" []
        [ binder s1Id [s1Rep], binder m1Id ["lifted"], binder s2Id [s2Rep]
        , binder m2Id ["lifted"], binder biasId ["lifted"] ]
        body (Just [MstgRep "lifted"]) Nothing)

bytesOfClasses :: [(String, BS.ByteString)] -> String
bytesOfClasses classes =
  map (toEnum . fromIntegral) (concatMap (BS.unpack . snd) classes)

archiveClient :: String -> String -> MstgExpr -> Either String String
archiveClient s1Rep s2Rep body = do
  let intBox n k = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") n k Nothing Nothing
      intTy = intBox "t" "Int"
      intCon = intBox "d" "I#"
      charTy = intBox "t" "Char"
      charCon = intBox "d" "C#"
      types = provider
        { mstgName = "GHC.Internal.Types"
        , mstgDataCons = [MstgDataCon intCon intTy 1 1 (FieldReps [MstgRep "int"]), MstgDataCon charCon charTy 1 1 (FieldReps [MstgRep "word"])]
        , mstgTyCons = [MstgTyCon intTy [(intCon, 1)], MstgTyCon charTy [(charCon, 1)]]
        , mstgItems = [] }
  (_, jar) <- lowerProductionArchive [provider, types]
  boot <- readProductionBootIndex jar
  (classes, _) <- lowerProductionArchiveWith boot
    [clientWith s1Rep s2Rep body]
  Right (bytesOfClasses classes)

regionDesc :: String
regionDesc = "(Lghcjvm/rts/Fiber;JLjava/lang/Object;JLjava/lang/Object;Ljava/lang/Object;Lghcjvm/rts/Info;Lghcjvm/rts/Info;Lghcjvm/rts/Info;)Lghcjvm/rts/Con;"

hasTwo :: Either String String -> Bool
hasTwo (Right text) =
  "evalTwoProductsOrNull" `isInfixOf` text
    && regionDesc `isInfixOf` text
hasTwo (Left _) = False

refused :: Either String String -> Bool
refused (Left _) = True
refused (Right _) = False

lacksTwo :: Either String String -> Bool
lacksTwo (Right text) = not ("evalTwoProductsOrNull" `isInfixOf` text)
lacksTwo (Left _) = False

noTwoOrRefusal :: Either String String -> Bool
noTwoOrRefusal (Left _) = True
noTwoOrRefusal ok = lacksTwo ok

varA :: MstgIdent -> MstgArg
varA = MVarArg

litI :: String -> MstgArg
litI n = MLitArg (NumberLit "int" n)

boxBind :: MstgIdent -> MstgIdent -> MstgArg -> MstgBind
boxBind con box payload = MstgBind (binder box ["lifted"])
  (MConRhs "dont-care" con [payload] Nothing)

let1 :: MstgBind -> MstgExpr -> MstgExpr
let1 b e = MLet False [b] e

caseApp :: MstgIdent -> MstgIdent -> MstgIdent -> MstgIdent -> MstgExpr
        -> MstgExpr
caseApp fun a b res inner = MCase (MApp fun [varA a, varA b])
  (binder res ["lifted"]) (MAlgAlt integerTy)
  [MstgAlt MDefaultAlt [] inner]

primCase :: String -> String -> [MstgArg] -> MstgIdent -> MstgExpr -> MstgExpr
primCase op wbRep args wb inner =
  MCase (MOp (MPrimOp op) args [MstgRep "int"] Nothing)
    (binder wb [wbRep]) (MPrimAlt (MstgRep "int"))
    [MstgAlt MDefaultAlt [] inner]

-- | From the second box let onward, canonical order.
tailStage :: MstgExpr
tailStage = caseApp mulF box2Id m2Id p2Id
  (caseApp addF p2Id p1Id sumId
    (MApp addF [varA sumId, varA biasId]))

bodyPlus :: MstgExpr
bodyPlus = let1 (boxBind isCon box1Id (varA s1Id))
  (caseApp mulF box1Id m1Id p1Id
    (primCase "+#" "int" [varA s2Id, litI "1"] wId
      (let1 (boxBind isCon box2Id (varA wId)) tailStage)))

checks :: [(String, Bool)]
checks =
  -- (R/+) region hits link the region entry with the agreed
  -- descriptor; the pre-fix emitter lacked it (see header).
  [ ("+plus-commuted-sum", hasTwo (archiveClient "int" "int" bodyPlus))
  , ("+direct-second-box", hasTwo (archiveClient "int" "int"
      (let1 (boxBind isCon box1Id (varA s1Id))
        (caseApp mulF box1Id m1Id p1Id
          (let1 (boxBind isCon box2Id (varA s2Id)) tailStage)))))
  , ("+commuted-all-lit-first", hasTwo (archiveClient "int" "int"
      (let1 (boxBind isCon box1Id (varA s1Id))
        (caseApp mulF m1Id box1Id p1Id
          (primCase "+#" "int" [litI "1", varA s2Id] wId
            (let1 (boxBind isCon box2Id (varA wId))
              (caseApp mulF m2Id box2Id p2Id
                (caseApp addF p1Id p2Id sumId
                  (MApp addF [varA biasId, varA sumId])))))))))
  , ("+minus-var-lit", hasTwo (archiveClient "int" "int"
      (let1 (boxBind isCon box1Id (varA s1Id))
        (caseApp mulF box1Id m1Id p1Id
          (primCase "-#" "int" [varA s2Id, litI "5"] wId
            (let1 (boxBind isCon box2Id (varA wId)) tailStage))))))
  , ("+minus-lit-var", hasTwo (archiveClient "int" "int"
      (let1 (boxBind isCon box1Id (varA s1Id))
        (caseApp mulF box1Id m1Id p1Id
          (primCase "-#" "int" [litI "5", varA s2Id] wId
            (let1 (boxBind isCon box2Id (varA wId)) tailStage))))))
  , ("+negate", hasTwo (archiveClient "int" "int"
      (let1 (boxBind isCon box1Id (varA s1Id))
        (caseApp mulF box1Id m1Id p1Id
          (primCase "negateInt#" "int" [varA s2Id] wId
            (let1 (boxBind isCon box2Id (varA wId)) tailStage))))))
  ]
  -- (-): declined shapes never link the region entry.
  ++ [ ("-tail-sub", lacksTwo (archiveClient "int" "int"
        (let1 (boxBind isCon box1Id (varA s1Id))
          (caseApp mulF box1Id m1Id p1Id
            (primCase "+#" "int" [varA s2Id, litI "1"] wId
              (let1 (boxBind isCon box2Id (varA wId))
                (caseApp mulF box2Id m2Id p2Id
                  (caseApp addF p2Id p1Id sumId
                    (MApp subF [varA sumId, varA biasId])))))))))
     , ("-second-add", lacksTwo (archiveClient "int" "int"
        (let1 (boxBind isCon box1Id (varA s1Id))
          (caseApp mulF box1Id m1Id p1Id
            (primCase "+#" "int" [varA s2Id, litI "1"] wId
              (let1 (boxBind isCon box2Id (varA wId))
                (caseApp addF box2Id m2Id p2Id
                  (caseApp addF p2Id p1Id sumId
                    (MApp addF [varA sumId, varA biasId])))))))))
     , ("-times-primop", lacksTwo (archiveClient "int" "int"
        (let1 (boxBind isCon box1Id (varA s1Id))
          (caseApp mulF box1Id m1Id p1Id
            (primCase "*#" "int" [varA s2Id, litI "1"] wId
              (let1 (boxBind isCon box2Id (varA wId)) tailStage))))))
     , ("-word-primop-binder", lacksTwo (archiveClient "int" "int"
        (let1 (boxBind isCon box1Id (varA s1Id))
          (caseApp mulF box1Id m1Id p1Id
            (primCase "+#" "word" [varA s2Id, litI "1"] wId
              (let1 (boxBind isCon box2Id (varA wId)) tailStage))))))
     , ("-duplicated-product-binder", lacksTwo (archiveClient "int" "int"
        (let1 (boxBind isCon box1Id (varA s1Id))
          (caseApp mulF box1Id m1Id p1Id
            (primCase "+#" "int" [varA s2Id, litI "1"] wId
              (let1 (boxBind isCon box2Id (varA wId))
                (caseApp mulF box2Id m2Id p1Id
                  (caseApp addF p1Id p1Id sumId
                    (MApp addF [varA sumId, varA biasId])))))))))
     , ("-unbound-product", refused (archiveClient "int" "int"
        (let1 (boxBind isCon box1Id (varA s1Id))
          (caseApp mulF box1Id m1Id p1Id
            (primCase "+#" "int" [varA s2Id, litI "1"] wId
              (let1 (boxBind isCon box2Id (varA wId))
                (caseApp mulF box2Id m2Id p1Id
                  (caseApp addF p2Id p1Id sumId
                    (MApp addF [varA sumId, varA biasId])))))))))
     , ("-bias-aliases-multiplier", lacksTwo (archiveClient "int" "int"
        (let1 (boxBind isCon box1Id (varA s1Id))
          (caseApp mulF box1Id m1Id p1Id
            (primCase "+#" "int" [varA s2Id, litI "1"] wId
              (let1 (boxBind isCon box2Id (varA wId))
                (caseApp mulF box2Id m2Id p2Id
                  (caseApp addF p2Id p1Id sumId
                    (MApp addF [varA sumId, varA m1Id])))))))))
     , ("-non-application-tail", lacksTwo (archiveClient "int" "int"
        (let1 (boxBind isCon box1Id (varA s1Id))
          (caseApp mulF box1Id m1Id p1Id
            (primCase "+#" "int" [varA s2Id, litI "1"] wId
              (let1 (boxBind isCon box2Id (varA wId))
                (caseApp mulF box2Id m2Id p2Id
                  (caseApp addF p2Id p1Id sumId (MVar sumId)))))))))
     , ("-duplicated-sum-actual", lacksTwo (archiveClient "int" "int"
        (let1 (boxBind isCon box1Id (varA s1Id))
          (caseApp mulF box1Id m1Id p1Id
            (primCase "+#" "int" [varA s2Id, litI "1"] wId
              (let1 (boxBind isCon box2Id (varA wId))
                (caseApp mulF box2Id m2Id p2Id
                  (caseApp addF p1Id p1Id sumId
                    (MApp addF [varA sumId, varA biasId])))))))))
     , ("-literal-multiplier", lacksTwo (archiveClient "int" "int"
        (let1 (boxBind isCon box1Id (varA s1Id))
          (MCase (MApp mulF [varA box1Id, litI "3"])
            (binder p1Id ["lifted"]) (MAlgAlt integerTy)
            [MstgAlt MDefaultAlt []
              (primCase "+#" "int" [varA s2Id, litI "1"] wId
                (let1 (boxBind isCon box2Id (varA wId)) tailStage))]))))
     , ("-spoofed-is", noTwoOrRefusal (archiveClient "int" "int"
        (let1 (boxBind (MstgIdent (Just "ghc-interna1") (Just intMod)
                          "d" "IS" Nothing Nothing) box1Id (varA s1Id))
          (caseApp mulF box1Id m1Id p1Id
            (primCase "+#" "int" [varA s2Id, litI "1"] wId
              (let1 (boxBind isCon box2Id (varA wId)) tailStage))))))
     , ("-unsigned-first-word", lacksTwo (archiveClient "word" "int" bodyPlus))
     , ("-unsigned-second-word", lacksTwo (archiveClient "int" "word" bodyPlus))
     , ("-unlifted-product-binder", lacksTwo (archiveClient "int" "int"
        (let1 (boxBind isCon box1Id (varA s1Id))
          (MCase (MApp mulF [varA box1Id, varA m1Id])
            (binder p1Id ["unlifted"]) (MAlgAlt integerTy)
            [MstgAlt MDefaultAlt []
              (primCase "+#" "int" [varA s2Id, litI "1"] wId
                (let1 (boxBind isCon box2Id (varA wId)) tailStage))]))))
     , ("-callee-shadowed-by-product", noTwoOrRefusal
        (archiveClient "int" "int"
          (let1 (boxBind isCon box1Id (varA s1Id))
            (caseApp mulF box1Id m1Id p1Id
              (primCase "+#" "int" [varA s2Id, litI "1"] wId
                (let1 (boxBind isCon box2Id (varA wId))
                  (caseApp p1Id box2Id m2Id p2Id
                    (caseApp addF p2Id p1Id sumId
                      (MApp addF [varA sumId, varA biasId])))))))))
     ]

main :: IO ()
main = do
  let fails = [n | (n, ok) <- checks, not ok]
  mapM_ (\n -> hPutStrLn stderr ("FAIL " ++ n)) fails
  case archiveClient "int" "int" bodyPlus of
    Left why -> hPutStrLn stderr why
    Right _ -> pure ()
  unless (null fails) exitFailure
  putStrLn ("JvmProductionTwoProductsCheck ok=" ++ show (length checks))
