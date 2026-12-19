-- SPDX-License-Identifier: Apache-2.0
-- | Triad for higher-order lane classification of genuine address
-- literals in 'JvmProductionLower' (slot nullho55; final54 failures
-- @Data.ByteString.Lazy.$l$wdropEndBytes@,
-- @isPrefixOf_$sisPrefixOf@ and @isPrefixOf@: "higher-order argument
-- lane unknown for literal NullAddrLit"). Those bindings apply a
-- local lifted worker (@$s$w$j@\/@$w$j@) to a trailing @null-addr@
-- argument; 'hoLaneOfArg' classified number\/char literals only, so
-- the @Addr@-producing rows 'lowerRArg' already proves refused here.
--
-- * Regression (+): @f nullAddr#@ emits the @applyRef@ PIC over
--   @Addr.nullAddr@, @f x nullAddr#@ emits @apply2WR@, and a wider
--   application pushes the literal as a @pushR@ surplus frame.
-- * Positive (+): the other well-established address literals take
--   the same lane through their exact 'lowerRArg' rows -- pinned
--   function labels @free@\/@libdwPoolRelease@\/@backtraceFree@ emit
--   their RTS address calls, and a pinned read-only data label is
--   classified (any downstream slot refusal is not a lane refusal).
-- * Positive (+): canonical FloatBits use the word lane, never the PIC.
-- * Negative (-): malformed FloatBits reject at the literal check.
--   Strings, rubbish and unpinned or
--   wrong-kind label literals keep the lane-unknown refusal; no
--   broad allow.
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
unitName = "main"; modName = "Nullho55Check"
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
mkF :: MstgIdent
mkF = top "d" "MkF"
fnBind :: MstgBind
fnBind = fun "fn" [binder (loc "fx" 6) ["int"], binder (loc "fr" 7) ["lifted"]]
  ["int"] (MVar (loc "fx" 6))
-- | @case MkF fn of MkF f -> body@ (f: LRJava, entry param: LWParam).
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
      [ fnBind, fun "entry" [binder xId ["int"]] ["int"] entryBody ]] }
entryName :: String
entryName = modName ++ ".entry"
run1 :: MstgExpr -> Either String ProductionProgram
run1 body = case lowerProductionProgram [mkMod body] entryName of
  Left why -> Left why
  Right link -> Right (plProgram link)
bytesOf :: ProductionProgram -> String
bytesOf prog = map (toEnum . fromIntegral)
  (concatMap (BS.unpack . snd) (prodClasses prog))
app :: [MstgArg] -> MstgExpr
app = MApp fId
xA, nullA, freeA, libdwA, backtraceA, dataA, ghostA, freeDataA, strA, f32A, rubA :: MstgArg
xA = MVarArg xId
nullA = MLitArg NullAddrLit
freeA = MLitArg (LabelLit "free" "function")
libdwA = MLitArg (LabelLit "libdwPoolRelease" "function")
backtraceA = MLitArg (LabelLit "backtraceFree" "function")
dataA = MLitArg (LabelLit "hs_bytestring_lower_hex_table" "data")
ghostA = MLitArg (LabelLit "nope" "function")
freeDataA = MLitArg (LabelLit "free" "data")
strA = MLitArg (StringLit "abc")
f32A = MLitArg (FloatBits "3f800000")
rubA = MLitArg (RubbishLit [MstgRep "addr"])
laneNeedle :: String
laneNeedle = "higher-order argument lane unknown"
has :: String -> Either String ProductionProgram -> Bool
has needle (Right prog) = needle `isInfixOf` bytesOf prog
has _ (Left _) = False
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
refusedLane :: Either String ProductionProgram -> Bool
refusedLane (Left why) = laneNeedle `isInfixOf` why
refusedLane (Right _) = False
notLaneRefused :: Either String ProductionProgram -> Bool
notLaneRefused (Left why) = not (laneNeedle `isInfixOf` why)
notLaneRefused (Right _) = True
badFloat :: String -> Bool
badFloat bits = case run1 (withF (app [MLitArg (FloatBits bits)])) of
  Left why -> ("bad FloatBits word argument " ++ bits) `isInfixOf` why
  Right _ -> False

checks :: [(String, Bool)]
checks =
  [ -- (R) regression: genuine NullAddrLit through the HO lane
    ("R-nulladdr-apply1R", dynPic (run1 (withF (app [nullA]))))
  , ("R-nulladdr-op", has "nullAddr" (run1 (withF (app [nullA]))))
  , ("R-nulladdr-apply2WR", has "apply2WR" (run1 (withF (app [xA, nullA]))))
  , ("R-nulladdr-surplus-frame", has "pushR" (run1 (withF (app [xA, nullA, nullA]))))
  , ("R-nulladdr-surplus-head", has "apply1W" (run1 (withF (app [xA, nullA, nullA]))))
    -- (+) other well-established address literals, exact lowerRArg rows
  , ("+free-label", has "finalizerFreeAddress" (run1 (withF (app [freeA]))))
  , ("+libdw-label", has "poolReleaseAddress" (run1 (withF (app [libdwA]))))
  , ("+backtrace-label", has "backtraceFreeAddress" (run1 (withF (app [backtraceA]))))
  , ("+pinneddata-classified", notLaneRefused (run1 (withF (app [dataA]))))
  , ("+word-control", has "apply1W" (run1 (withF (app [xA]))))
    -- (-) no broad allow: unproved literal shapes keep the refusal
  , ("-stringlit", refusedLane (run1 (withF (app [strA]))))
  , ("R-floatbits-word", has "apply1W" (run1 (withF (app [f32A]))))
  , ("+floatbits-not-ref", case run1 (withF (app [f32A])) of
        Right prog -> not ("bootstrapRef" `isInfixOf` bytesOf prog)
        Left _ -> False)
  , ("-floatbits-malformed", all badFloat ["3F800000", "3f80000", "3f8000000"])
  , ("-rubbish-addr", refusedLane (run1 (withF (app [rubA]))))
  , ("-unpinned-label", refusedLane (run1 (withF (app [ghostA]))))
  , ("-free-as-data", refusedLane (run1 (withF (app [freeDataA]))))
  ]
main :: IO ()
main = do
  let failures = [n | (n, okv) <- checks, not okv]
  mapM_ (\n -> hPutStrLn stderr ("FAIL " ++ n)) failures
  unless (null failures) exitFailure
  putStrLn ("JvmProductionNullho55Check ok=" ++ show (length checks))
