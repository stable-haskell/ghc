-- SPDX-License-Identifier: Apache-2.0
-- Exercise production memcmp/memset foreign lowering and reject bad variants.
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
unitName = "main"; moduleName = "Mem49Check"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
rwId :: MstgIdent
rwId = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Prim") "v" "realWorld#" Nothing Nothing
aId, bId, nId, n64Id, cId :: MstgIdent
aId = loc "a" 0; bId = loc "b" 1; nId = loc "n" 2; n64Id = loc "n64" 3
cId = loc "c" 4
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
aB, bB, nB, n64B, cB :: MstgBinder
aB = b "a" ["addr"] 0; bB = b "b" ["addr"] 1; nB = b "n" ["word64"] 2
n64B = b "n64" ["int64"] 3; cB = b "c" ["int32"] 4
v :: MstgIdent -> MstgArg
v = MVarArg
rwA :: MstgArg
rwA = v rwId
lit :: String -> String -> MstgArg
lit t r = MLitArg (NumberLit t r)
-- | Entryless module whose sole bind body is the foreign op itself.
-- The closure result reps are the op reps verbatim (the production
-- planner preserves 'MClosure' @type_reps@; see 'planResultReps').
-- An @IO ()@ foreign op carries @[]@ physical reps (pinned pixel
-- log: @("ccall","unsafe","memset",[])@ in @Bug.zeroMemory1@); the
-- old @[] -> "lifted"@ collapse here made 'checkStateResult' refuse
-- the shape before the @RtsAddrDiscard@ lane (and its @CPop@) was
-- ever reached. The @IO ()@ legs below use the production multi-0
-- scrutinee shape; the lifted tail survives only as a negative.
mkMod :: String -> String -> String -> [MstgArg] -> [String] -> [MstgBinder] -> MstgModule
mkMod conv safety label args resReps formals = mkModRes conv safety label args resReps formals resReps
mkModRes :: String -> String -> String -> [MstgArg] -> [String] -> [MstgBinder] -> [String] -> MstgModule
mkModRes conv safety label args resReps formals entryResReps = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where
    op = MOp (MForeignStatic conv safety label True) args
           (map MstgRep resReps) Nothing
    bind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] formals op
        (Just (map MstgRep entryResReps)) Nothing)
-- | The pinned @IO ()@ foreign shape as a multi-0 case scrutinee
-- (@JvmProductionForeignMemoryCheck.mkVoid@ precedent): empty case
-- binder reps, @(##)@ with no arm binders, body delivers the closure
-- result. The @RtsAddrDiscard@ lane pops @fill@'s destination inside
-- 'opState' before the arm body, leaving an empty operand stack.
voidCon :: MstgIdent
voidCon = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "(##)" Nothing Nothing
mkModMulti :: String -> String -> String -> [MstgArg] -> [MstgBinder] -> MstgModule
mkModMulti conv safety label args formals = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [MstgDataCon voidCon (MstgIdent (Just "ghc-internal")
      (Just "GHC.Internal.Types") "t" "Unit#" Nothing Nothing) 1 0 (UnboxedLayout "tuple")]
  , mstgTyCons = [], mstgExternals = [], mstgItems = [MBindGroup False [bind]] }
  where
    scrut = MOp (MForeignStatic conv safety label True) args [] Nothing
    body = MCase scrut (b "ds" [] 9) (MMultiAlt 0)
      [MstgAlt (MDataAlt voidCon) [] (MLit (NumberLit "int" "41"))]
    bind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] formals body
        (Just [MstgRep "int"]) Nothing)
run :: MstgModule -> Either String ProductionProgram
run m = case lowerProductionArchive [m] of
  Left why -> Left why
  Right (classes, _) -> Right (ProductionProgram moduleName classes)
hasUtf8 :: String -> ProductionProgram -> Bool
hasUtf8 needle prog = map (fromIntegral . ord :: Char -> Word8) needle
  `isInfixOf` concatMap (map fromIntegral . BS.unpack . snd) (prodClasses prog)
failCheck :: String -> IO ()
failCheck msg = hPutStrLn stderr ("FAIL: " ++ msg) >> exitFailure
expectCall :: String -> MstgModule -> [String] -> IO ()
expectCall label m needles = case run m of
  Left why -> failCheck (label ++ " refused: " ++ why)
  Right prog -> unless (all (`hasUtf8` prog) needles)
    (failCheck (label ++ " emitted no " ++ show needles))
expectLeft :: String -> MstgModule -> IO ()
expectLeft label m = case run m of
  Right _ -> failCheck (label ++ " unexpectedly accepted")
  Left _ -> pure ()
cmpArgs :: [MstgArg]
cmpArgs = [v aId, v bId, v nId, rwA]
cmpFormals :: [MstgBinder]
cmpFormals = [aB, bB, nB]
setArgs :: [MstgArg]
setArgs = [v aId, v cId, v nId, rwA]
setFormals :: [MstgBinder]
setFormals = [aB, cB, nB]
cmpDesc, setDesc :: String
cmpDesc = "(Lghcjvm/rts/Addr;Lghcjvm/rts/Addr;J)I"
setDesc = "(Lghcjvm/rts/Addr;IJ)Lghcjvm/rts/Addr;"
main :: IO ()
main = do
  -- (+) regression/positive: memcmp word64 size into MemMoveOps.compare.
  expectCall "memcmp-word64"
    (mkMod "ccall" "unsafe" "memcmp" cmpArgs ["int32"] cmpFormals)
    ["ghcjvm/rts/MemMoveOps", "compare", cmpDesc]
  -- (+) memcmp int64 size variant on the same compare lane.
  expectCall "memcmp-int64"
    (mkMod "ccall" "unsafe" "memcmp" [v aId, v bId, v n64Id, rwA]
      ["int32"] [aB, bB, n64B])
    ["ghcjvm/rts/MemMoveOps", "compare", cmpDesc]
  -- (+) memcmp pinned literal size lane.
  expectCall "memcmp-lit"
    (mkMod "ccall" "unsafe" "memcmp"
      [v aId, v bId, lit "word64" "3", rwA] ["int32"] [aB, bB, nB])
    ["compare", cmpDesc]
  -- (+) regression/positive: memset int32 byte + word64 size into fill.
  expectCall "memset-word64"
    (mkMod "ccall" "unsafe" "memset" setArgs ["addr"] setFormals)
    ["ghcjvm/rts/MemMoveOps", "fill", setDesc]
  -- (+) memset int64 size variant on the same fill lane.
  expectCall "memset-int64"
    (mkMod "ccall" "unsafe" "memset" [v aId, v cId, v n64Id, rwA]
      ["addr"] [aB, cB, n64B])
    ["ghcjvm/rts/MemMoveOps", "fill", setDesc]
  -- (+) memset pinned literal byte and size lanes.
  expectCall "memset-lit"
    (mkMod "ccall" "unsafe" "memset"
      [v aId, lit "int32" "65", lit "word64" "3", rwA] ["addr"] setFormals)
    ["fill", setDesc]
  -- (+) regression / exact production case: IO ()-typed memset
  -- (result reps []) as the multi-0 case scrutinee of @Bug.zeroMemory1@,
  -- into the same fill lane; the returned destination is popped by
  -- the @RtsAddrDiscard@ lane before the arm body.
  expectCall "memset-io-word64"
    (mkModMulti "ccall" "unsafe" "memset" setArgs setFormals)
    ["ghcjvm/rts/MemMoveOps", "fill", setDesc]
  -- (+) IO ()-typed memset int64 size variant on the same fill lane.
  expectCall "memset-io-int64"
    (mkModMulti "ccall" "unsafe" "memset" [v aId, v cId, v n64Id, rwA]
      [aB, cB, n64B])
    ["ghcjvm/rts/MemMoveOps", "fill", setDesc]
  -- (+) IO ()-typed memset pinned literal byte and size lanes.
  expectCall "memset-io-lit"
    (mkModMulti "ccall" "unsafe" "memset"
      [v aId, lit "int32" "0", lit "word64" "110", rwA] setFormals)
    ["fill", setDesc]
  -- (-) memcmp with a word64 result rep (only int32 admits).
  expectLeft "memcmp-wrong-result"
    (mkMod "ccall" "unsafe" "memcmp" cmpArgs ["word64"] cmpFormals)
  -- (-) memset with an int32 result rep (only addr admits).
  expectLeft "memset-wrong-result"
    (mkMod "ccall" "unsafe" "memset" setArgs ["int32"] setFormals)
  -- (-) safe memcmp (only the unsafe rows admit).
  expectLeft "memcmp-safe"
    (mkMod "ccall" "safe" "memcmp" cmpArgs ["int32"] cmpFormals)
  -- (-) word lane where the second addr lane belongs.
  expectLeft "memcmp-word-second"
    (mkMod "ccall" "unsafe" "memcmp" [v aId, v nId, v nId, rwA]
      ["int32"] cmpFormals)
  -- (-) word64 lane where the int32 fill byte belongs.
  expectLeft "memset-word-byte"
    (mkMod "ccall" "unsafe" "memset" [v aId, v nId, v nId, rwA]
      ["addr"] setFormals)
  -- (-) short arity on memset.
  expectLeft "memset-short-arity"
    (mkMod "ccall" "unsafe" "memset" [v aId, v cId, rwA]
      ["addr"] setFormals)
  -- (-) safe IO ()-typed memset (only the unsafe rows admit).
  expectLeft "memset-io-safe"
    (mkModMulti "ccall" "safe" "memset" setArgs setFormals)
  -- (-) IO ()-typed memset with a word64 fill-byte lane.
  expectLeft "memset-io-word-byte"
    (mkModMulti "ccall" "unsafe" "memset" [v aId, v nId, v nId, rwA]
      setFormals)
  -- (-) short arity on IO ()-typed memset.
  expectLeft "memset-io-short-arity"
    (mkModMulti "ccall" "unsafe" "memset" [v aId, v cId, rwA] setFormals)
  -- (-) the pre-repair fixture shape: IO () memset as the tail of a
  -- ["lifted"]-result closure. 'checkStateResult' must keep refusing
  -- it (the popped @Addr@ leaves no reference for the lifted result
  -- lane); loosening that validation would emit a store from an
  -- empty operand stack.
  expectLeft "memset-io-lifted-tail"
    (mkModRes "ccall" "unsafe" "memset" setArgs [] setFormals ["lifted"])
  putStrLn "JvmProductionMem49Check: ok"
