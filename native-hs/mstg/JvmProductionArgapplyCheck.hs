-- SPDX-License-Identifier: Apache-2.0
-- | Triad for higher-order @Apply@ dispatch in 'JvmProductionLower'
-- (slot argapply): the @Apply@ entry must be selected by each
-- argument's own lane (resolved from 'LEnv' locations, literal
-- representation spellings, and exact state-token identities),
-- never by the call's result shape.
-- (R) a reference argument in a word-result tail and a word
-- argument in a reference-scrutinee tail both refused (or linked
-- through the wrong descriptor) when the result shape chose the
-- lane. (+) one/two/three-argument shapes emit the exact
-- @apply1W@, the sole-ref @applyRef@ PIC (surplus-head @apply1R@ stays
-- static), @applyVoid@, @applyWordVoid@\/@applyRefVoid@,
-- @apply2WW\/WR\/RW\/RR@ entries and @ApplyFrame@ pushes; nullary
-- force is preserved. (-) unknown-rep literals, unbound-variable
-- arguments, non-function callees, and string literals refuse.
-- Standalone (not run this wave): ghc --make -inative-hs/mstg
-- -inative-hs/driver -inative-hs/jstg JvmProductionArgapplyCheck.hs
module Main (main) where

import Data.Word (Word8)
import Control.Monad (unless)
import Data.List (isInfixOf)
import qualified Data.ByteString as BS
import MstgAst
import JvmProductionLower
  (ProductionLink (..), ProductionProgram (..), lowerProductionProgram)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

unitName, modName :: String
unitName = "ghc-internal"; modName = "ArgapplyCheck"
top :: String -> String -> MstgIdent
top ns n = MstgIdent (Just unitName) (Just modName) ns n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
binder :: MstgIdent -> [String] -> MstgBinder
binder i reps = MstgBinder i (map MstgRep reps) Nothing
fun :: String -> [MstgBinder] -> [String] -> MstgExpr -> MstgBind
fun n args res body = MstgBind (binder (top "v" n) [])
  (MClosure "reentrant" "dont-care" [] args body (Just (map MstgRep res)) Nothing)
xId, fId, wfId, scrId, wbId :: MstgIdent
xId = loc "x" 1; fId = loc "f" 2; wfId = loc "wf" 3
scrId = loc "scr" 4; wbId = loc "wb" 5
voidGlobal :: MstgIdent
voidGlobal = MstgIdent (Just unitName) (Just "GHC.Internal.Prim") "v" "void#" Nothing Nothing
mkF, mkT :: MstgIdent
mkF = top "d" "MkF"; mkT = top "d" "MkT"
fnBind :: MstgBind
fnBind = fun "fn" [binder (loc "fx" 6) ["int"], binder (loc "fr" 7) ["lifted"]]
  ["int"] (MVar (loc "fx" 6))
-- | @case MkF fn of MkF f -> body@ (f: LRJava, x: entry word param).
withF :: MstgExpr -> MstgExpr
withF body = MCase (MCon mkF [MVarArg (top "v" "fn")]) (binder scrId ["lifted"])
  MPolyAlt [MstgAlt (MDataAlt mkF) [binder fId ["lifted"]] body]
refWordCase :: MstgExpr -> MstgExpr
refWordCase scrut = MCase scrut (binder wbId ["lifted"]) MPolyAlt
  [MstgAlt (MDataAlt mkT) [binder wfId ["word"]] (MVar wfId)]
mkMod :: MstgExpr -> MstgModule
mkMod entryBody = MstgModule
  { mstgUnit = unitName, mstgName = modName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons =
      [ MstgDataCon mkF (top "t" "F") 1 1 (FieldReps [MstgRep "lifted"])
      , MstgDataCon mkT (top "t" "T") 2 1 (FieldReps [MstgRep "word"]) ]
  , mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False
      [ fnBind
      , fun "entry" [binder xId ["int"]] ["int"] entryBody ]] }
entryName :: String
entryName = modName ++ ".entry"
run :: MstgExpr -> Either String ProductionProgram
run body = case lowerProductionProgram [mkMod body] entryName of
  Left why -> Left why
  Right link -> Right (plProgram link)
bytesOf :: ProductionProgram -> String
bytesOf prog = map (toEnum . fromIntegral)
  (concatMap (BS.unpack . snd) (prodClasses prog))
has :: String -> Either String ProductionProgram -> Bool
has needle (Right prog) = needle `isInfixOf` bytesOf prog
has _ (Left _) = False
lacks :: String -> Either String ProductionProgram -> Bool
lacks needle r = case r of
  Right prog -> not (needle `isInfixOf` bytesOf prog)
  Left _ -> False
-- | Exact dynamic outcome for a sole-ref apply to the unknown @f@:
-- one class carries the @applyRef@ PIC site (bootstrap handle, site
-- name/descriptor, @BootstrapMethods@ entry and the @invokedynamic@
-- opcode past its header) and no class retains static @apply1R@.
picClass :: (String, BS.ByteString) -> Bool
picClass (_, bs) =
  let s = map (toEnum . fromIntegral) (BS.unpack bs)
  in all (`isInfixOf` s)
       [ "bootstrapRef", "applyRef", "ghcjvm/rts/ApplyBootstrap"
       , "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)I"
       , "BootstrapMethods" ]
       && indyOpcode (drop 8 (BS.unpack bs))
dynPic :: Either String ProductionProgram -> Bool
dynPic (Right prog) =
  any picClass (prodClasses prog)
    && not ("apply1R" `isInfixOf` bytesOf prog)
dynPic (Left _) = False
-- | JVMS @invokedynamic@ (@0xBA@, pool index, two zero bytes),
-- scanned past the 8-byte class header (magic contains @0xBA@).
indyOpcode :: [Word8] -> Bool
indyOpcode (186 : _ : _ : 0 : 0 : _) = True
indyOpcode (_ : rest) = indyOpcode rest
indyOpcode [] = False
isL :: Either String ProductionProgram -> Bool
isL (Left _) = True; isL (Right _) = False
app :: [MstgArg] -> MstgExpr
app = MApp fId
xA, fA, lit1, voidA :: MstgArg
xA = MVarArg xId; fA = MVarArg fId
lit1 = MLitArg (NumberLit "int" "1"); voidA = MVarArg voidGlobal
checks :: [(String, Bool)]
checks =
  [ -- (R) lane from argument, never from result shape
    ("R-ref-arg-word-result", dynPic rRefArgW
      && lacks "apply1W" rRefArgW && lacks "apply1R" rRefArgW)
  , ("R-word-arg-ref-scrut", has "apply1W" rWordArgR && lacks "apply1R" rWordArgR)
    -- (+) exact Apply entries per argument lane(s)
  , ("+apply1W", has "apply1W" (run (withF (app [xA]))))
  , ("+apply1W-lit", has "apply1W" (run (withF (app [lit1]))))
  , ("+applyVoid", has "applyVoid" (run (withF (app [voidA]))))
  , ("+applyWordVoid", has "applyWordVoid" (run (withF (app [xA, voidA]))))
  , ("+applyRefVoid", has "applyRefVoid" (run (withF (app [fA, voidA]))))
  , ("+apply2WW", has "apply2WW" (run (withF (app [xA, lit1]))))
  , ("+apply2WR", has "apply2WR" (run (withF (app [xA, fA]))))
  , ("+apply2RW", has "apply2RW" (run (withF (app [fA, xA]))))
  , ("+apply2RR", has "apply2RR" (run (withF (app [fA, fA]))))
  , ("+three-arg-frames", has "apply1W" rThree
      && has "ghcjvm/rts/ApplyFrame" rThree && has "pushContinuation" rThree)
  , ("+three-arg-head-ref", has "apply1R" rThreeR
      && has "ghcjvm/rts/ApplyFrame" rThreeR)
  , ("+void-mixed-frames", has "apply1W" rVoidMix
      && has "voidFrame" rVoidMix)
  , ("+nullary-force", has "enterForCaseReturn"
      (run (withF (refWordCase (app [])))))
    -- (-) fail closed on untyped / unknown lanes
  , ("-double-lit-arg", isL (run (withF (app [MLitArg (NumberLit "double" "1.0")]))))
  , ("-float-lit-arg", isL (run (withF (app [MLitArg (NumberLit "float" "1.0")]))))
  , ("-string-lit-arg", isL (run (withF (app [MLitArg (StringLit "6869")]))))
  , ("-unbound-arg", isL (run (withF (app [MVarArg (top "v" "ghost")]))))
  , ("-word-callee", isL (run (MApp xId [xA])))
  , ("-bad-second-lane", isL (run (withF (app [xA, MLitArg (NumberLit "double" "2.0")]))))
  ]
  where
    rRefArgW = run (withF (app [fA]))
    rWordArgR = run (withF (refWordCase (app [xA])))
    rThree = run (withF (app [xA, lit1, fA]))
    rThreeR = run (withF (app [fA, xA, lit1]))
    rVoidMix = run (withF (app [xA, voidA, lit1]))
main :: IO ()
main = do
  let fails = [n | (n, ok) <- checks, not ok]
  mapM_ (\n -> hPutStrLn stderr ("FAIL " ++ n)) fails
  unless (null fails) exitFailure
  putStrLn ("JvmProductionArgapplyCheck ok=" ++ show (length checks))
