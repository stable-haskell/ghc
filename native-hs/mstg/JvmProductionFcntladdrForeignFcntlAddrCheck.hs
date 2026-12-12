-- SPDX-License-Identifier: Apache-2.0
-- | Triad for the @foreignFcntlAddr@ address-carrying @fcntl@ wrapper
-- in 'JvmProductionLower', through the public emitter only
-- ('lowerProductionArchive'):
--
-- * Regression: the exact CAPI @unsafe@ ZC15 shape
--   @(int32, int32, addr, void#) -> int32@ was refused as an
--   unsupported foreign call before this row existed; the ZC16\/ZC17
--   siblings already lowered.
-- * Positive: ZC15 emits @PosixFdOps.fcntlAddr@ (the direct kernel
--   flock-pointer leg, NOT the OFD-only @fcntlOfdLock@ envelope)
--   with descriptor @(JJLghcjvm\/rts\/Addr;)I@, and the ZC17 sibling
--   still emits @fcntlRead@.
-- * Negative: the @safe@ and @interruptible@ spellings, the distinct
--   interruptible OFD label, a wrong result rep, a non-@addr@ third
--   operand, a non-token state argument, and the @ccall@ convention
--   all refuse fail-closed.
module Main (main) where

import Control.Monad (unless)
import Data.Char (ord)
import Data.List (isInfixOf)
import Data.Word (Word8)
import qualified Data.ByteString as BS
import MstgAst
import JvmProductionLower (lowerProductionArchive)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

unitName, moduleName :: String
unitName = "main"
moduleName = "ForeignFcntlAddrFcntladdrCheck"

top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing

loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)

b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing

sB, fdB, cmdB, argB, aB :: MstgBinder
sB = b "s" ["void"] 9
fdB = b "fd" ["int32"] 1
cmdB = b "cmd" ["int32"] 2
argB = b "arg" ["int64"] 3
aB = b "a" ["addr"] 4

v :: MstgBinder -> MstgArg
v (MstgBinder i _ _) = MVarArg i

sArg :: MstgArg
sArg = v sB

-- | @entry args -> foreignStatic ...@ in tail position, entry
-- result reps matching the foreign result reps.
tailMod :: MstgOp -> [MstgArg] -> [String] -> [MstgBinder] -> MstgModule
tailMod op args resReps entryArgs = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgTyCons = [], mstgExternals = [], mstgDataCons = []
  , mstgItems = [MBindGroup False [bind]] }
  where
    body = MOp op args (map MstgRep resReps) Nothing
    bind = MstgBind (MstgBinder (top "entry") (map MstgRep resReps) (Just False))
      (MClosure "reentrant" "dont-care" [] entryArgs body
        (Just (map MstgRep resReps)) Nothing)

zc15, zc17, zc0 :: String
zc15 = "ghczuwrapperZC15ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZCfcntl"
zc17 = "ghczuwrapperZC17ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZCfcntl"
zc0 = "ghczuwrapperZC0ZCghczminternalZCGHCziInternalziIOziHandleziLockziLinuxOFDZCfcntl"

run :: MstgModule -> Either String BS.ByteString
run m = case lowerProductionArchive [m] of
  Left why -> Left why
  Right (classes, _jar) -> Right (BS.concat (map snd classes))

hasUtf8 :: String -> Either String BS.ByteString -> Bool
hasUtf8 needle (Right bytes) =
  map (fromIntegral . ord :: Char -> Word8) needle `isInfixOf` BS.unpack bytes
hasUtf8 _ (Left _) = False

isLeft :: Either String BS.ByteString -> Bool
isLeft (Left _) = True
isLeft (Right _) = False

detail :: Either String BS.ByteString -> String
detail (Left why) = "actual refusal: " ++ why
detail (Right _) = "actual: accepted"

checks :: [(String, Bool, String)]
checks =
  let op conv safety label = MForeignStatic conv safety label True
      stdArgs = [v fdB, v cmdB, v aB, sArg]
      stdBinders = [fdB, cmdB, aB, sB]
      rAddr = run (tailMod (op "capi" "unsafe" zc15) stdArgs ["int32"] stdBinders)
      rRead = run (tailMod (op "capi" "unsafe" zc17)
        [v fdB, v cmdB, sArg] ["int32"] [fdB, cmdB, sB])
      rSafe = run (tailMod (op "capi" "safe" zc15) stdArgs ["int32"] stdBinders)
      rInterruptible = run (tailMod (op "capi" "interruptible" zc15)
        stdArgs ["int32"] stdBinders)
      rOfdLabel = run (tailMod (op "capi" "interruptible" zc0)
        stdArgs ["int32"] stdBinders)
      rBadRes = run (tailMod (op "capi" "unsafe" zc15) stdArgs ["int64"] stdBinders)
      rBadThird = run (tailMod (op "capi" "unsafe" zc15)
        [v fdB, v cmdB, v argB, sArg] ["int32"] [fdB, cmdB, argB, sB])
      rBadState = run (tailMod (op "capi" "unsafe" zc15)
        [v fdB, v cmdB, v aB, v fdB] ["int32"] stdBinders)
      rBadConv = run (tailMod (op "ccall" "unsafe" zc15) stdArgs ["int32"] stdBinders)
  in
  [ ("R-fcntladdr-owner", hasUtf8 "ghcjvm/rts/PosixFdOps" rAddr && hasUtf8 "fcntlAddr" rAddr && not (hasUtf8 "fcntlOfdLock" rAddr), detail rAddr)
  , ("+fcntladdr-descriptor", hasUtf8 "(JJLghcjvm/rts/Addr;)I" rAddr, detail rAddr)
  , ("+fcntl-read-sibling-kept", hasUtf8 "fcntlRead" rRead && hasUtf8 "(JJ)I" rRead, detail rRead)
  , ("-safe-refused", isLeft rSafe, detail rSafe)
  , ("-interruptible-refused", isLeft rInterruptible, detail rInterruptible)
  , ("+ofd-label", hasUtf8 "ghcjvm/rts/OfdWaitOps" rOfdLabel, detail rOfdLabel)
  , ("-bad-result-refused", isLeft rBadRes, detail rBadRes)
  , ("-bad-third-operand-refused", isLeft rBadThird, detail rBadThird)
  , ("-bad-state-refused", isLeft rBadState, detail rBadState)
  , ("-bad-convention-refused", isLeft rBadConv, detail rBadConv)
  ]

main :: IO ()
main = do
  let fails = [(n, d) | (n, ok, d) <- checks, not ok]
  mapM_ (\(n, d) -> hPutStrLn stderr ("FAIL " ++ n ++ ": " ++ d)) fails
  unless (null fails) exitFailure
  putStrLn ("JvmProductionFcntladdrForeignFcntlAddrCheck ok=" ++ show (length checks))
