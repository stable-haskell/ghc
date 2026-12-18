-- SPDX-License-Identifier: Apache-2.0
-- | Triad for the fused word-carry multi-case scrutinee
-- (Note [Fused word-carry scrutinee in a multi case] in
-- 'JvmProductionLower'): a proved synchronous two-result carry
-- primop (@plusWord2#@ \/ @addWordC#@ \/ @subWordC#@ \/
-- @timesWord2#@) scrutining a single-tuple 'MMultiAlt' arm used to
-- bounce through a return continuation -- the primop stored into
-- @Fiber.w[0]@ \/ @w[1]@ and returned 2, then the continuation
-- block grabbed the registers and lowered the body (the measured
-- @b182@ -> @b183@ pair of @GHC.Internal.Bignum.Backend.Native@ in
-- the production JFR capture). The fused lane emits the identical
-- shared scalar core ('lowerCarryCore') straight into two fresh
-- locals and lowers the arm body inline: no continuation is
-- installed, observable in the class bytes as the absence of
-- @pushContinuation@ (the marker every 'nonTailPrelude' install
-- carries) alongside the carry arithmetic itself.
--
-- (R) the measured shape: @subWordC#@ over two word-slot
-- variables, decl\/case-binder reps @[word,int]@, arm binders
-- @[word]@ \/ @[int]@ -- lowers with @compareUnsigned@ present and
-- no @pushContinuation@.
-- (R-size) the same fused expression over a padding arm body
-- (inline constructor dispatch, fixed bytes per arm, as in
-- 'JvmProductionLongjumpCheck') sized so the fused single method
-- crosses the 65535 @code_length@ limit while each unfused
-- method fits: fusion merges two methods into one, so size does
-- not only shrink.  The block body falls back transactionally
-- ('withBody' in 'JvmProductionLower') to the exact unfused
-- continuation lowering -- lowers, @compareUnsigned@ and
-- @pushContinuation@ both present.  The same overflow inside a
-- case continuation block likewise falls back within that block;
-- there the outer case already installs a continuation, so
-- @pushContinuation@ presence alone cannot witness the fallback
-- (it is present fused too).  The witness is the block count:
-- every block emits one @$direct@ worker ('workerName' in
-- 'JvmProductionLower'), fusion merges the carry's continuation
-- block into its enclosing block, and fallback re-splits it, so
-- a fell-back continuation shape has strictly more @$direct@
-- workers than the same shape fused at fitting sizes.
-- (+) a large body that still fits (2200 padding arms, branch
-- widening only) stays fused, in a top block and in a
-- continuation block; a small padding body stays fused.
-- (-) the padding body far past the limit still refuses with
-- the assembler's @code_length@ u2 refusal, unchanged.
-- (+) the other three family members, literal operands in either
-- position, the same variable in both operand positions, and a
-- body consuming both result binders at once likewise fuse.
-- (-) every deviation keeps the exact unfused continuation
-- (@pushContinuation@ present): a loose case-binder rep list, a
-- result-tycon annotation, an exported arm binder, an arm binder
-- shadowing an operand, a case binder shadowing an operand, and
-- duplicate arm-binder keys. Malformed calls refuse fail-closed:
-- a reference-lane operand, an out-of-range word literal, wrong
-- declared result reps and wrong arity never lower at all.
--
-- Standalone: ghc --make -inative-hs/mstg -inative-hs/driver
-- -inative-hs/jstg JvmProductionCarryJoinCheck.hs
module Main (main) where
import Control.Monad (unless)
import Data.Char (ord)
import Data.List (isInfixOf, isPrefixOf)
import Data.Word (Word8)
import qualified Data.ByteString as BS
import MstgAst
import JvmProductionLower
  ( ProductionProgram (..), lowerProductionArchive )
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
unitName, moduleName :: String
unitName = "main"; moduleName = "CarryJoinCheck"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
conD :: String -> MstgIdent
conD n = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" n Nothing Nothing
tyId, pairCon :: MstgIdent
tyId = conD "Solo#"; pairCon = conD "(#,#)"
xId, yId, qId, rId :: MstgIdent
xId = loc "x" 1; yId = loc "y" 2; qId = loc "q" 3; rId = loc "r" 4
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
bE :: String -> [String] -> Integer -> MstgBinder
bE n rs o = MstgBinder (loc n o) (map MstgRep rs) (Just True)
wordL :: String -> MstgArg
wordL v = MLitArg (NumberLit "word" v)
tupleCons :: [MstgDataCon]
tupleCons = [MstgDataCon pairCon tyId 1 2 (UnboxedLayout "tuple")]
-- | @entry entryArgs -> case prim args of caseB -> (# armBs #) -> body@.
mkMod :: String -> [MstgArg] -> [String] -> Maybe MstgIdent
      -> MstgBinder -> [MstgBinder] -> [MstgBinder] -> MstgExpr -> MstgModule
mkMod prim args reps tycon caseB armBs entryArgs body = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = tupleCons, mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where
    scrut = MOp (MPrimOp prim) args (map MstgRep reps) tycon
    caseE = MCase scrut caseB (MMultiAlt 2)
      [MstgAlt (MDataAlt pairCon) armBs body]
    bind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] entryArgs caseE
        (Just [MstgRep "int"]) Nothing)
w2iQ, w2iX, plusQR :: MstgExpr
w2iQ = MOp (MPrimOp "word2Int#") [MVarArg qId] [MstgRep "int"] Nothing
w2iX = MOp (MPrimOp "word2Int#") [MVarArg xId] [MstgRep "int"] Nothing
plusQR = MOp (MPrimOp "+#") [MVarArg qId, MVarArg rId] [MstgRep "int"] Nothing
run :: MstgModule -> Either String ProductionProgram
run moduled = case lowerProductionArchive [moduled] of
  Left why -> Left why
  Right (classes, _) -> Right (ProductionProgram moduleName classes)
hasUtf8 :: String -> ProductionProgram -> Bool
hasUtf8 needle prog = map (fromIntegral . ord :: Char -> Word8) needle
  `isInfixOf` concatMap (BS.unpack . snd) (prodClasses prog)
isR :: Either String ProductionProgram -> Bool
isR (Right _) = True; isR (Left _) = False
has :: String -> Either String ProductionProgram -> Bool
has needle (Right prog) = hasUtf8 needle prog
has _ (Left _) = False
lacks :: String -> Either String ProductionProgram -> Bool
lacks needle r = case r of
  Right prog -> not (hasUtf8 needle prog)
  Left _ -> False
-- | Fused: the carry arithmetic is emitted, inline (no
-- continuation install anywhere in the class).
fused :: String -> Either String ProductionProgram -> Bool
fused needle r = isR r && has needle r && lacks "pushContinuation" r
-- | Declined: the exact unfused continuation lowering survives.
declined :: Either String ProductionProgram -> Bool
declined r = isR r && has "pushContinuation" r
wordArgs :: [MstgBinder]
wordArgs = [b "x" ["word"] 1, b "y" ["word"] 2]
xy :: [MstgArg]
xy = [MVarArg xId, MVarArg yId]
ww, wi :: [String]
ww = ["word", "word"]; wi = ["word", "int"]
armWI, armWW :: [MstgBinder]
armWI = [b "q" ["word"] 3, b "r" ["int"] 4]
armWW = [b "q" ["word"] 3, b "r" ["word"] 4]
mk :: String -> [MstgArg] -> [String] -> [MstgBinder] -> [MstgBinder]
   -> MstgExpr -> MstgModule
mk prim args reps entryArgs armBs = mkMod prim args reps Nothing
  (b "ds" reps 9) armBs entryArgs
-- Size-fallback padding: an inline constructor dispatch whose
-- nullary-con scrutinee stays in the same method (the
-- 'JvmProductionLongjumpCheck' shape; fixed bytes per arm).
padTy :: MstgIdent
padTy = MstgIdent (Just unitName) (Just moduleName) "t" "PadT" Nothing Nothing
padCon :: Integer -> MstgIdent
padCon i = MstgIdent (Just unitName) (Just moduleName) "d" ("P" ++ show i) Nothing Nothing
padBody :: Integer -> MstgExpr
padBody n = MCase (MCon (padCon 1) []) (b "s" ["lifted"] 100) (MAlgAlt padTy)
  ([MstgAlt (MDataAlt (padCon i)) [] (MLit (NumberLit "int" "3"))
    | i <- [1 .. n]]
   ++ [MstgAlt MDefaultAlt [] (MLit (NumberLit "int" "0"))])
padCons :: Integer -> [MstgDataCon]
padCons n = tupleCons
  ++ [MstgDataCon (padCon i) padTy i 0 (FieldReps []) | i <- [1 .. n]]
-- | @entry wordArgs -> case subWordC# xy of (# q r #) -> padBody n@
-- (a case-only top block).
mkBig :: Integer -> MstgModule
mkBig n = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = padCons n, mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where
    scrut = MOp (MPrimOp "subWordC#") xy (map MstgRep wi) Nothing
    caseE = MCase scrut (b "ds" wi 9) (MMultiAlt 2)
      [MstgAlt (MDataAlt pairCon) armWI (padBody n)]
    bind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] wordArgs caseE
        (Just [MstgRep "int"]) Nothing)
aId :: MstgIdent
aId = loc "a" 6
-- | The fused carry case (over 'padBody') as the sole arm of a
-- reference case over a variable: the arm body lowers in a case
-- continuation block, a separate method with its own fallback.
mkBigCont :: Integer -> MstgModule
mkBigCont n = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = padCons n, mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where
    scrut = MOp (MPrimOp "subWordC#") xy (map MstgRep wi) Nothing
    fusedCase = MCase scrut (b "ds" wi 9) (MMultiAlt 2)
      [MstgAlt (MDataAlt pairCon) armWI (padBody n)]
    caseE = MCase (MVar aId) (b "ca" ["lifted"] 101) (MAlgAlt padTy)
      [MstgAlt (MDataAlt (padCon 1)) [] fusedCase]
    bind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" []
        (wordArgs ++ [b "a" ["lifted"] 6]) caseE
        (Just [MstgRep "int"]) Nothing)
-- At 3443 padding arms both bodies still fuse. At 3450 the merged
-- method crosses code_length 65535 while the separate methods fit.
-- Both the top-level and nested shapes must recover.
boundaryPadArms :: Integer
boundaryPadArms = 3450
-- | Fused overflow fell back: lowered, carry arithmetic present,
-- and the exact unfused continuation install present.  Sound for
-- the top-block shape ('mkBig'), whose fused form installs no
-- continuation anywhere in the class.
fellBack :: Either String ProductionProgram -> Bool
fellBack r = declined r && has "compareUnsigned" r
-- | Occurrences of @needle@ in @haystack@, overlapping allowed.
countOcc :: [Word8] -> [Word8] -> Int
countOcc needle hay = go hay
  where
    go [] = 0
    go xs@(_ : rest) = (if needle `isPrefixOf` xs then 1 else 0) + go rest
directNeedle :: [Word8]
directNeedle = map (fromIntegral . ord :: Char -> Word8) "$direct"
-- | Number of @$direct@ block workers in the class bytes: one
-- per emitted block ('emitBlockMethods' always emits the
-- @$direct@ worker; the optional @$sdirect@ static worker does
-- not contain the @$direct@ needle).  Compared only between
-- forms of the same module shape, where each block contributes
-- equally, so the count discriminates merged vs.\ split blocks
-- regardless of any other method in the class.
directBlocks :: Either String ProductionProgram -> Int
directBlocks (Right prog) = sum
  [ countOcc directNeedle (BS.unpack raw) | (_, raw) <- prodClasses prog ]
directBlocks (Left _) = 0
-- | A continuation-shape overflow fell back, witnessed against
-- the same shape at a fitting size ('rRef', fused): the carry
-- arithmetic is present and falling back added the split
-- continuation block.  @pushContinuation@ present alone would
-- pass vacuously here, since the outer case installs one in
-- both forms.
fellBackCont :: Either String ProductionProgram
             -> Either String ProductionProgram -> Bool
fellBackCont rRef r = isR r && isR rRef && has "compareUnsigned" r
  && directBlocks r > directBlocks rRef
-- | A continuation shape at a large fitting size stayed fused:
-- same block count as the small fused form of the same shape.
staysFusedCont :: Either String ProductionProgram
               -> Either String ProductionProgram -> Bool
staysFusedCont rRef r = isR r && isR rRef && has "compareUnsigned" r
  && directBlocks r == directBlocks rRef
checks :: [(String, Bool)]
checks =
  [ ("R-measured-subWordC-fused", fused "compareUnsigned"
      (run (mk "subWordC#" xy wi wordArgs armWI w2iQ)))
  , ("+-addWordC-fused", fused "compareUnsigned"
      (run (mk "addWordC#" xy wi wordArgs armWI w2iQ)))
  , ("+-plusWord2-fused", fused "compareUnsigned"
      (run (mk "plusWord2#" xy ww wordArgs armWW w2iQ)))
  , ("+-timesWord2-fused", fused "unsignedMultiplyHigh"
      (run (mk "timesWord2#" xy ww wordArgs armWW w2iQ)))
  , ("+-lit-rhs-fused", fused "compareUnsigned"
      (run (mk "addWordC#" [MVarArg xId, wordL "1"] wi
        [b "x" ["word"] 1] armWI w2iQ)))
  , ("+-lit-lhs-fused", fused "compareUnsigned"
      (run (mk "subWordC#" [wordL "5", MVarArg yId] wi
        [b "y" ["word"] 2] armWI w2iQ)))
  , ("+-same-operand-both-fused", fused "compareUnsigned"
      (run (mk "subWordC#" [MVarArg xId, MVarArg xId] wi
        [b "x" ["word"] 1] armWI w2iQ)))
  , ("+-both-results-body-fused", fused "compareUnsigned"
      (run (mk "addWordC#" xy wi wordArgs armWI plusQR)))
  , ("-loose-case-binder-reps-declines", declined
      (run (mkMod "subWordC#" xy wi Nothing (b "ds" ["word"] 9)
        armWI wordArgs w2iQ)))
  , ("-tycon-annotated-declines", declined
      (run (mkMod "subWordC#" xy wi (Just (top "T")) (b "ds" wi 9)
        armWI wordArgs w2iQ)))
  , ("-exported-arm-binder-declines", declined
      (run (mk "subWordC#" xy wi wordArgs
        [bE "q" ["word"] 3, b "r" ["int"] 4] w2iQ)))
  , ("-arm-binder-shadows-operand-declines", declined
      (run (mk "subWordC#" xy wi wordArgs
        [b "x" ["word"] 1, b "r" ["int"] 4] w2iX)))
  , ("-case-binder-shadows-operand-declines", declined
      (run (mkMod "subWordC#" xy wi Nothing (b "x" wi 1)
        armWI wordArgs w2iQ)))
  , ("-duplicate-arm-binders-decline", declined
      (run (mk "subWordC#" xy wi wordArgs
        [b "q" ["word"] 3, b "q" ["int"] 3] w2iQ)))
  , ("--ref-operand-refused", not (isR
      (run (mk "addWordC#" xy wi [b "x" ["word"] 1, b "y" ["lifted"] 2]
        armWI w2iQ))))
  , ("--bad-literal-refused", not (isR
      (run (mk "subWordC#" [wordL "18446744073709551616", MVarArg yId] wi
        [b "y" ["word"] 2] armWI w2iQ))))
  , ("--wrong-decl-reps-refused", not (isR
      (run (mk "subWordC#" xy ww wordArgs armWI w2iQ))))
  , ("--arity1-refused", not (isR
      (run (mk "subWordC#" [MVarArg xId] wi [b "x" ["word"] 1]
        armWI w2iQ))))
  , ("--outside-family-refused", not (isR
      (run (mk "plusWord2Foo#" xy ww wordArgs armWW w2iQ))))
  , ("R-fused-overflow-falls-back-unfused", fellBack
      (run (mkBig boundaryPadArms)))
  , ("R-cont-fused-overflow-falls-back", fellBackCont
      (run (mkBigCont 3)) (run (mkBigCont boundaryPadArms)))
  , ("+-large-fitting-body-stays-fused", fused "compareUnsigned"
      (run (mkBig 2200)))
  , ("+-small-padding-body-stays-fused", fused "compareUnsigned"
      (run (mkBig 3)))
  , ("+-cont-large-fitting-stays-fused", staysFusedCont
      (run (mkBigCont 3)) (run (mkBigCont 2200)))
  , ("--oversized-fused-still-refused",
      either (isInfixOf "code_length: u2 limit exceeded") (const False)
        (lowerProductionArchive [mkBig (boundaryPadArms + 2000)]))
  ]
main :: IO ()
main = do
  let failures = [n | (n, ok) <- checks, not ok]
  unless (null failures) $ do
    mapM_ (\n -> hPutStrLn stderr ("FAIL " ++ n)) failures
    exitFailure
  putStrLn ("JvmProductionCarryJoinCheck: " ++ show (length checks) ++ " checks passed")
