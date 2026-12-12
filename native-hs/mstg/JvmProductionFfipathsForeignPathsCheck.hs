-- SPDX-License-Identifier: Apache-2.0
-- | Triad for the @foreignPaths@ direct fcntl\/path wrappers in
-- 'JvmProductionLower', through the public emitter only
-- ('lowerProductionArchive'):
--
-- * Regression: the exact CAPI @fcntl@ read\/write shapes (ZC17\/
--   ZC16) were refused before this family existed.
-- * Positive: @fcntlRead@, @fcntlWrite@, @__hscore_f_setfd@ and
--   @__hscore_fd_cloexec@ emit their exact owner and descriptor.
-- * Negative: a @safe@ spelling, a wrong result rep, a non-token
--   state argument, and the unproven @realpath@\/@access@\/
--   interruptible-OFD shapes refuse fail-closed.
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
moduleName = "ForeignPathsFfipathsCheck"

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

zc17, zc16, zc0 :: String
zc17 = "ghczuwrapperZC17ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZCfcntl"
zc16 = "ghczuwrapperZC16ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZCfcntl"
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
  let readOp safety = MForeignStatic "capi" safety zc17 True
      rRead = run (tailMod (readOp "unsafe") [v fdB, v cmdB, sArg] ["int32"] [fdB, cmdB, sB])
      rWrite = run (tailMod (MForeignStatic "capi" "unsafe" zc16 True)
        [v fdB, v cmdB, v argB, sArg] ["int32"] [fdB, cmdB, argB, sB])
      rSetfd = run (tailMod (MForeignStatic "ccall" "unsafe" "__hscore_f_setfd" True)
        [sArg] ["int32"] [sB])
      rCloexec = run (tailMod (MForeignStatic "ccall" "unsafe" "__hscore_fd_cloexec" True)
        [sArg] ["int64"] [sB])
      rBadSafety = run (tailMod (readOp "safe") [v fdB, v cmdB, sArg] ["int32"] [fdB, cmdB, sB])
      rBadRes = run (tailMod (readOp "unsafe") [v fdB, v cmdB, sArg] ["int64"] [fdB, cmdB, sB])
      rBadState = run (tailMod (readOp "unsafe") [v fdB, v cmdB, v fdB] ["int32"] [fdB, cmdB, sB])
      rRealpath = run (tailMod (MForeignStatic "ccall" "unsafe" "realpath" True)
        [v aB, v aB, sArg] ["addr"] [aB, sB])
      rAccess = run (tailMod (MForeignStatic "ccall" "safe" "access" True)
        [v aB, v fdB, sArg] ["int32"] [aB, fdB, sB])
      rOfd = run (tailMod (MForeignStatic "capi" "interruptible" zc0 True)
        [v fdB, v cmdB, v aB, sArg] ["int32"] [fdB, cmdB, aB, sB])
  in
  [ ("R-fcntl-read-owner", hasUtf8 "ghcjvm/rts/PosixFdOps" rRead && hasUtf8 "fcntlRead" rRead, detail rRead)
  , ("+fcntl-read-descriptor", hasUtf8 "(JJ)I" rRead, detail rRead)
  , ("+fcntl-write-owner", hasUtf8 "fcntlWrite" rWrite, detail rWrite)
  , ("+fcntl-write-descriptor", hasUtf8 "(JJJ)I" rWrite, detail rWrite)
  , ("+f-setfd-owner", hasUtf8 "fcntlSetfd" rSetfd, detail rSetfd)
  , ("+f-setfd-descriptor", hasUtf8 "()I" rSetfd, detail rSetfd)
  , ("+fd-cloexec-owner", hasUtf8 "fdCloexec" rCloexec, detail rCloexec)
  , ("+fd-cloexec-descriptor", hasUtf8 "()J" rCloexec, detail rCloexec)
  , ("-bad-safety-refused", isLeft rBadSafety, detail rBadSafety)
  , ("-bad-result-refused", isLeft rBadRes, detail rBadRes)
  , ("-bad-state-refused", isLeft rBadState, detail rBadState)
  , ("+realpath", hasUtf8 "ghcjvm/rts/DirectoryAndProcessOps" rRealpath && hasUtf8 "realpath" rRealpath, detail rRealpath)
  , ("-realpath-no-token", isLeft (run (tailMod (MForeignStatic "ccall" "unsafe" "realpath" True)
       [v aB, v aB] ["addr"] [aB, sB])), "missing State#")
  , ("-access-wrong-safety", isLeft rAccess, detail rAccess)
  , ("+ofd-interruptible", hasUtf8 "ghcjvm/rts/OfdWaitOps" rOfd, detail rOfd)
  ]

main :: IO ()
main = do
  let fails = [(n, d) | (n, ok, d) <- checks, not ok]
  mapM_ (\(n, d) -> hPutStrLn stderr ("FAIL " ++ n ++ ": " ++ d)) fails
  unless (null fails) exitFailure
  putStrLn ("JvmProductionFfipathsForeignPathsCheck ok=" ++ show (length checks))
