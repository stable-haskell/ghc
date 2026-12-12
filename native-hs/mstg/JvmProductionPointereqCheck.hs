-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for pointer-identity primops (slot pointereq,
-- Goal 0037), through the public emitter only
-- ('lowerProductionArchive'):
--
-- * Regression: an @MOp reallyUnsafePtrEquality#@ scrutinee (and the
--   same primop in tail position) was refused as an unsupported
--   primop, since the closure primop path lowers every argument on
--   the word lane, misreading reference operands.
-- * Positive: @reallyUnsafePtrEquality#@ over lifted and unlifted
--   reference variables emits the holder-resolving identity compare
--   (@Thunk.derefLinkHolder@ -- never entering an ordinary thunk),
--   and @reallyUnsafePtrEqualityUpToTag#@ emits the allowlisted
--   @ClosurePtrOps.reallyUnsafePtrEqualityUpToTag@ call, in the
--   produced class bytes.
-- * Negative: wrong arity, a literal operand, a word-lane operand,
--   and primop spellings outside the validated family
--   (@sameMutableArray#@ as a primop -- in JSTG it desugars to
--   @reallyUnsafePtrEquality#@) refuse fail-closed.
--
-- Run with make -f mk/goal0037-stage12.mk library-checks CHECKS=JvmProductionPointereqCheck
module Main (main) where
import Control.Monad (unless)
import Data.Char (ord)
import Data.List (isInfixOf)
import Data.Word (Word8)
import qualified Data.ByteString as BS
import MstgAst
import JvmProductionLower
  ( ProductionProgram (..), lowerProductionArchive )
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
unitName, moduleName :: String
unitName = "main"; moduleName = "PointereqCheck"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
soloCon :: MstgIdent
soloCon = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "MkSolo#" Nothing Nothing
aId, bId :: MstgIdent
aId = loc "a" 1; bId = loc "b" 2
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
intL :: String -> MstgArg
intL r = MLitArg (NumberLit "int" r)
-- | @entry a b -> case prim a b of MkSolo# r -> r@ (multi scrutinee).
mkMod :: String -> [MstgArg] -> [MstgBinder] -> MstgModule
mkMod prim args entryArgs = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where
    scrut = MOp (MPrimOp prim) args [MstgRep "int"] Nothing
    body = MCase scrut (b "ds" ["int"] 9) (MMultiAlt 1)
      [MstgAlt (MDataAlt soloCon) [b "r" ["int"] 3] (MVar (loc "r" 3))]
    bind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] entryArgs body
        (Just [MstgRep "int"]) Nothing)
-- | @entry a b -> prim a b@ (tail position).
mkModTail :: String -> [MstgArg] -> [MstgBinder] -> MstgModule
mkModTail prim args entryArgs = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where
    body = MOp (MPrimOp prim) args [MstgRep "int"] Nothing
    bind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] entryArgs body
        (Just [MstgRep "int"]) Nothing)
run :: MstgModule -> Either String ProductionProgram
run moduled = case lowerProductionArchive [moduled] of
  Left why -> Left why
  Right (classes, _) -> Right (ProductionProgram moduleName classes)
hasUtf8 :: String -> ProductionProgram -> Bool
hasUtf8 needle prog = map (fromIntegral . ord :: Char -> Word8) needle
  `isInfixOf` concatMap (map fromIntegral . BS.unpack . snd) (prodClasses prog)
failCheck :: String -> IO ()
failCheck msg = hPutStrLn stderr ("FAIL: " ++ msg) >> exitFailure
expectBytes :: String -> Either String ProductionProgram -> [String] -> IO ()
expectBytes label res needles = case res of
  Left why -> failCheck (label ++ " refused: " ++ why)
  Right prog -> unless (all (`hasUtf8` prog) needles)
    (failCheck (label ++ " emitted no " ++ show needles ++ " call"))
expectLeft :: String -> Either String ProductionProgram -> String -> IO ()
expectLeft label res needle = case res of
  Right _ -> failCheck (label ++ " unexpectedly accepted")
  Left why -> unless (needle `isInfixOf` why)
    (failCheck (label ++ " refusal lacks '" ++ needle ++ "': " ++ why))
liftedArgs, unliftedArgs :: [MstgBinder]
liftedArgs = [b "a" ["lifted"] 1, b "b" ["lifted"] 2]
unliftedArgs = [b "a" ["unlifted"] 1, b "b" ["unlifted"] 2]
eqCall :: [String]
eqCall = ["ghcjvm/rts/Thunk", "derefLinkHolder"]
main :: IO ()
main = do
  -- (+) regression/positive: multi scrutinee, both reference lanes.
  expectBytes "ptreq-lifted"
    (run (mkMod "reallyUnsafePtrEquality#" [MVarArg aId, MVarArg bId] liftedArgs))
    eqCall
  expectBytes "ptreq-unlifted"
    (run (mkMod "reallyUnsafePtrEquality#" [MVarArg aId, MVarArg bId] unliftedArgs))
    eqCall
  -- (+) tail position takes the same identity compare.
  expectBytes "ptreq-tail"
    (run (mkModTail "reallyUnsafePtrEquality#" [MVarArg aId, MVarArg bId] liftedArgs))
    eqCall
  -- (+) the up-to-tag twin routes through ClosurePtrOps.
  expectBytes "ptreq-uptotag"
    (run (mkMod "reallyUnsafePtrEqualityUpToTag#" [MVarArg aId, MVarArg bId] liftedArgs))
    ["ghcjvm/rts/ClosurePtrOps", "reallyUnsafePtrEqualityUpToTag"]
  -- (-) malformed in-family shapes refuse before any compare.
  expectLeft "arity-1" (run (mkMod "reallyUnsafePtrEquality#"
    [MVarArg aId] liftedArgs)) "pointer-equality arity"
  expectLeft "arity-3" (run (mkMod "reallyUnsafePtrEquality#"
    [MVarArg aId, MVarArg bId, MVarArg bId] liftedArgs)) "pointer-equality arity"
  expectLeft "literal-operand" (run (mkMod "reallyUnsafePtrEquality#"
    [intL "1", MVarArg bId] liftedArgs)) "pointer-equality operand"
  expectLeft "word-operand" (run (mkMod "reallyUnsafePtrEquality#"
    [MVarArg aId, MVarArg bId] [b "a" ["int"] 1, b "b" ["lifted"] 2]))
    "reference argument is a word"
  -- (-) sameMutable* primop spellings stay outside the family.
  expectLeft "sameMutable-primop" (run (mkMod "sameMutableArray#"
    [MVarArg aId, MVarArg bId] unliftedArgs)) ""
  putStrLn "JvmProductionPointereqCheck: ok"
