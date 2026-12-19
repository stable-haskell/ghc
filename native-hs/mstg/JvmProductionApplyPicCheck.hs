-- SPDX-License-Identifier: Apache-2.0
-- | Triad for the sole-reference unknown generic apply in
-- 'JvmProductionLower' (ADR 0012 S1a @invokedynamic@ PIC):
-- (R) a sole lifted argument applied to an unknown lifted local
-- formerly emitted a static @Apply.apply1R@ site; it now emits a
-- true @invokedynamic@ site (@applyRef@, bootstrapped by
-- @ApplyBootstrap.bootstrapRef@) beside the class condy bootstrap.
-- (+) the eligible shape carries both bootstraps, the exact site
-- descriptor, and no static @apply1R@.
-- (-) word, ref-void, two-ref and surplus-frame shapes keep their
-- static @Apply@ entries and never intern the PIC bootstrap.
-- Standalone: ghc --make -inative-hs/mstg -inative-hs/driver
-- -inative-hs/jstg JvmProductionApplyPicCheck.hs (not run this wave).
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
unitName = "ghc-internal"; modName = "ApplyPicCheck"
top :: String -> String -> MstgIdent
top ns n = MstgIdent (Just unitName) (Just modName) ns n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
binder :: MstgIdent -> [String] -> MstgBinder
binder i reps = MstgBinder i (map MstgRep reps) Nothing
fun :: String -> [MstgBinder] -> [String] -> MstgExpr -> MstgBind
fun n args res body = MstgBind (binder (top "v" n) [])
  (MClosure "reentrant" "dont-care" [] args body (Just (map MstgRep res)) Nothing)
xId, fId, scrId :: MstgIdent
xId = loc "x" 1; fId = loc "f" 2; scrId = loc "scr" 4
voidGlobal :: MstgIdent
voidGlobal = MstgIdent (Just unitName) (Just "GHC.Internal.Prim") "v" "void#" Nothing Nothing
mkF :: MstgIdent
mkF = top "d" "MkF"
fnBind :: MstgBind
fnBind = fun "fn" [binder (loc "fx" 6) ["int"], binder (loc "fr" 7) ["lifted"]]
  ["int"] (MVar (loc "fx" 6))
-- | @case MkF fn of MkF f -> body@ (f: LRJava, x: entry word param).
withF :: MstgExpr -> MstgExpr
withF body = MCase (MCon mkF [MVarArg (top "v" "fn")]) (binder scrId ["lifted"])
  MPolyAlt [MstgAlt (MDataAlt mkF) [binder fId ["lifted"]] body]
mkMod :: MstgExpr -> MstgModule
mkMod entryBody = MstgModule
  { mstgUnit = unitName, mstgName = modName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons =
      [ MstgDataCon mkF (top "t" "F") 1 1 (FieldReps [MstgRep "lifted"]) ]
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
-- | Class-level proof: a single class carries the PIC bootstrap
-- handle, site name/descriptor, @BootstrapMethods@ entry and the
-- @invokedynamic@ opcode (past its 8-byte header, whose magic
-- contains a spurious @0xBA@) -- not merely scattered needles.
picClass :: (String, BS.ByteString) -> Bool
picClass (_, bs) =
  let s = map (toEnum . fromIntegral) (BS.unpack bs)
  in all (`isInfixOf` s)
       [ "bootstrapRef", "applyRef", "ghcjvm/rts/ApplyBootstrap"
       , "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)I"
       , "BootstrapMethods" ]
       && indyOpcode (drop 8 (BS.unpack bs))
hasPicClass :: Either String ProductionProgram -> Bool
hasPicClass (Right prog) = any picClass (prodClasses prog)
hasPicClass (Left _) = False
hasIndyOpcode :: Either String ProductionProgram -> Bool
hasIndyOpcode (Right prog) =
  any (indyOpcode . drop 8 . BS.unpack . snd) (prodClasses prog)
hasIndyOpcode (Left _) = False
indyOpcode :: [Word8] -> Bool
indyOpcode (186 : _ : _ : 0 : 0 : _) = True
indyOpcode (_ : rest) = indyOpcode rest
indyOpcode [] = False
app :: [MstgArg] -> MstgExpr
app = MApp fId
xA, fA, lit1, voidA :: MstgArg
xA = MVarArg xId; fA = MVarArg fId
lit1 = MLitArg (NumberLit "int" "1"); voidA = MVarArg voidGlobal
checks :: [(String, Bool)]
checks =
  [ -- (R) regression: sole-ref unknown apply leaves the static site
    -- for the PIC site (pre-fix emitted @apply1R@ here).
    ("R-sole-ref-pic", has "bootstrapRef" rSole
      && lacks "apply1R" rSole)
    -- (+) condy + indy together, exact site descriptor and name
  , ("+condy-and-indy", has "LinkerCondyBootstrap" rSole
      && has "ghcjvm/rts/ApplyBootstrap" rSole
      && has "BootstrapMethods" rSole)
  , ("+site-name-desc", has "applyRef" rSole)
  , ("+site-desc", has "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)I" rSole)
  , ("+pic-class-opcode", hasPicClass rSole && hasIndyOpcode rSole)
    -- (-) every other shape keeps its static entry, no PIC interned
  , ("-word-sole-static", has "apply1W" rWord && lacks "bootstrapRef" rWord
      && not (hasIndyOpcode rWord))
  , ("-ref-void-static", has "applyRefVoid" rRefVoid
      && lacks "bootstrapRef" rRefVoid && not (hasIndyOpcode rRefVoid))
  , ("-two-ref-static", has "apply2RR" rTwoRef && lacks "bootstrapRef" rTwoRef
      && not (hasIndyOpcode rTwoRef))
  , ("-surplus-head-static", has "apply1R" rSurplus
      && has "ghcjvm/rts/ApplyFrame" rSurplus
      && lacks "bootstrapRef" rSurplus && not (hasIndyOpcode rSurplus))
  ]
  where
    rSole = run (withF (app [fA]))
    rWord = run (withF (app [xA]))
    rRefVoid = run (withF (app [fA, voidA]))
    rTwoRef = run (withF (app [fA, fA]))
    rSurplus = run (withF (app [fA, xA, lit1]))
main :: IO ()
main = do
  let fails = [n | (n, ok) <- checks, not ok]
  mapM_ (\n -> hPutStrLn stderr ("FAIL " ++ n)) fails
  unless (null fails) exitFailure
  putStrLn ("JvmProductionApplyPicCheck ok=" ++ show (length checks))
