-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for stateful @HsArray@ primops as @MMultiAlt@
-- scrutinees (slot heaparrays, Goal 0037), through the public
-- emitter only ('lowerProductionArchive'):
--
-- * Regression: @newArray#@ (the bare primop inside
--   @GHC.Internal.ArrayArray.newArrayArray#@) and its
--   @readArray#@\/@writeArray#@\/@unsafeFreezeArray#@ stages were
--   refused as unsupported primops in production lowering.
-- * Positive: @newArray#@\/@newSmallArray#@, @readArray#@,
--   @indexArray#@, @writeArray#@, @unsafeFreezeArray#@,
--   @sizeofArray#@\/@sizeofMutableArray#@ and
--   @getSizeofSmallMutableArray#@ emit the exact RTS @HsArray@
--   call (@newFilled@\/@read@\/@write@\/@unsafeFreeze@\/@length@).
-- * Negative: wrong arity, a non-token @State#@, a literal or
--   word-lane carrier, a word result rep on a reference row, and
--   an out-of-family primop (@cloneArray#@) refuse fail-closed.
--
-- Run with make -f mk/goal0037-stage12.mk library-checks CHECKS=JvmProductionHeaparraysCheck
module Main (main) where
import Control.Monad (unless)
import Data.List (isInfixOf)
import qualified Data.ByteString as BS
import MstgAst
import JvmProductionLower (lowerProductionArchive)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
unitName, moduleName :: String
unitName = "main"; moduleName = "HeaparraysCheck"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
soloCon :: MstgIdent
soloCon = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "MkSolo#" Nothing Nothing
arrId, iId, valId, sId, szId, initId :: MstgIdent
arrId = loc "arr" 1; iId = loc "i" 2; valId = loc "val" 3
sId = loc "s" 4; szId = loc "sz" 5; initId = loc "init" 6
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
intL :: String -> MstgArg
intL r = MLitArg (NumberLit "int" r)
-- | @entry args -> case prim args of MkSolo# f -> f@ (arity 1).
mkMod :: String -> String -> [MstgArg] -> [MstgBinder] -> MstgModule
mkMod prim rep args entryArgs = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where
    scrut = MOp (MPrimOp prim) args [MstgRep rep] Nothing
    body = MCase scrut (b "ds" [rep] 9) (MMultiAlt 1)
      [MstgAlt (MDataAlt soloCon) [b "f" [rep] 3] (MVar (loc "f" 3))]
    bind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] entryArgs body
        (Just [MstgRep rep]) Nothing)
-- | @entry arr i val s -> case writeArray# arr i val s of MkSolo# -> val@.
writeMod :: [MstgBinder] -> MstgModule
writeMod entryArgs = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where
    scrut = MOp (MPrimOp "writeArray#")
      [MVarArg arrId, MVarArg iId, MVarArg valId, MVarArg sId] [] Nothing
    body = MCase scrut (b "ds" [] 9) (MMultiAlt 0)
      [MstgAlt (MDataAlt soloCon) [] (MVar valId)]
    bind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] entryArgs body
        (Just [MstgRep "lifted"]) Nothing)
stdArgs, newArgs, writeArgs :: [MstgBinder]
stdArgs = [b "arr" ["unlifted"] 1, b "i" ["int"] 2, b "s" ["void"] 4]
newArgs = [b "sz" ["int"] 5, b "init" ["lifted"] 6, b "s" ["void"] 4]
writeArgs = [b "arr" ["unlifted"] 1, b "i" ["int"] 2
            , b "val" ["lifted"] 3, b "s" ["void"] 4]
runMod :: MstgModule -> Either String String
runMod mm = case lowerProductionArchive [mm] of
  Left why -> Left why
  Right (classes, _) ->
    Right (concatMap (map (toEnum . fromEnum) . BS.unpack . snd) classes)
failCheck :: String -> IO ()
failCheck msg = hPutStrLn stderr ("FAIL: " ++ msg) >> exitFailure
expectCall :: String -> MstgModule -> String -> IO ()
expectCall label mm meth = case runMod mm of
  Left why -> failCheck (label ++ " refused: " ++ why)
  Right bytes -> unless ("ghcjvm/rts/HsArray" `isInfixOf` bytes
                        && meth `isInfixOf` bytes)
    (failCheck (label ++ " emitted no HsArray." ++ meth))
expectLeft :: String -> MstgModule -> String -> IO ()
expectLeft label mm needle = case runMod mm of
  Right _ -> failCheck (label ++ " unexpectedly accepted")
  Left why -> unless (needle `isInfixOf` why)
    (failCheck (label ++ " refusal lacks '" ++ needle ++ "': " ++ why))
main :: IO ()
main = do
  -- (+) regression/positive: every admitted stem emits its RTS call.
  expectCall "newArray#" (mkMod "newArray#" "unlifted"
    [MVarArg szId, MVarArg initId, MVarArg sId] newArgs) "newFilled"
  expectCall "newSmallArray#" (mkMod "newSmallArray#" "unlifted"
    [MVarArg szId, MVarArg initId, MVarArg sId] newArgs) "newFilled"
  expectCall "readArray#" (mkMod "readArray#" "lifted"
    [MVarArg arrId, MVarArg iId, MVarArg sId] stdArgs) "read"
  expectCall "indexArray#" (mkMod "indexArray#" "lifted"
    [MVarArg arrId, MVarArg iId] [b "arr" ["unlifted"] 1, b "i" ["int"] 2]) "read"
  expectCall "unsafeFreezeArray#" (mkMod "unsafeFreezeArray#" "unlifted"
    [MVarArg arrId, MVarArg sId]
    [b "arr" ["unlifted"] 1, b "s" ["void"] 4]) "unsafeFreeze"
  expectCall "sizeofMutableArray#" (mkMod "sizeofMutableArray#" "int"
    [MVarArg arrId] [b "arr" ["unlifted"] 1]) "length"
  expectCall "getSizeofSmallMutableArray#"
    (mkMod "getSizeofSmallMutableArray#" "int"
      [MVarArg arrId, MVarArg sId]
      [b "arr" ["unlifted"] 1, b "s" ["void"] 4]) "length"
  expectCall "writeArray#" (writeMod writeArgs) "write"
  -- (-) malformed in-family shapes refuse before any RTS call.
  expectLeft "read-arity" (mkMod "readArray#" "lifted"
    [MVarArg arrId, MVarArg iId] stdArgs) "arity"
  expectLeft "read-state" (mkMod "readArray#" "lifted"
    [MVarArg arrId, MVarArg iId, MVarArg valId]
    [b "arr" ["unlifted"] 1, b "i" ["int"] 2, b "val" ["lifted"] 3]) "state token"
  expectLeft "index-literal-carrier" (mkMod "indexArray#" "lifted"
    [intL "1", MVarArg iId] [b "i" ["int"] 2]) "carrier"
  expectLeft "write-word-carrier" (writeMod
    [b "arr" ["int"] 1, b "i" ["int"] 2, b "val" ["lifted"] 3
    , b "s" ["void"] 4]) "word"
  expectLeft "new-word-reps" (mkMod "newArray#" "int"
    [MVarArg szId, MVarArg initId, MVarArg sId] newArgs) "result reps"
  expectLeft "sizeof-arity" (mkMod "sizeofArray#" "int"
    [MVarArg arrId, MVarArg iId] stdArgs) "arity"
  -- (-) out-of-family primop: helper returns Nothing, dispatcher refuses.
  expectLeft "clone-outside-family" (mkMod "cloneArray#" "unlifted"
    [MVarArg arrId, MVarArg iId, MVarArg iId] stdArgs) ""
  putStrLn "JvmProductionHeaparraysCheck: ok"
