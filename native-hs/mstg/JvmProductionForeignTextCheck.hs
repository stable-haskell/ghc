-- SPDX-License-Identifier: Apache-2.0
-- | Triad for the @foreignText@ direct foreign wrappers in
-- 'JvmProductionLower', through the public emitter only
-- ('lowerProductionArchive'):
--
-- * Regression: the exact @getenv(addr, void#) -> addr@ shape was
--   refused before this family existed.
-- * Positive: @getenv@, @hs_iconv_open@ and @localeEncoding@ emit
--   their exact owner and descriptor in the class bytes.
-- * Negative: a non-token state argument, a @safe@ spelling of an
--   @unsafe@ label, and a wrong result rep refuse fail-closed.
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
moduleName = "ForeignTextCheck"

top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing

loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)

b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing

aId, a2Id, sId :: MstgIdent
aId = loc "a" 1
a2Id = loc "b" 2
sId = loc "s" 3

aArg, sArg :: MstgArg
aArg = MVarArg aId
sArg = MVarArg sId

stdArgs :: [MstgBinder]
stdArgs = [b "a" ["addr"] 1, b "s" ["void"] 3]

-- | @entry args -> foreignStatic ...@ in tail position.
tailMod :: MstgOp -> [MstgArg] -> [String] -> [String] -> [MstgBinder] -> MstgModule
tailMod op args resReps entryRes entryArgs = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgTyCons = [], mstgExternals = [], mstgDataCons = []
  , mstgItems = [MBindGroup False [bind]] }
  where
    body = MOp op args (map MstgRep resReps) Nothing
    bind = MstgBind (MstgBinder (top "entry") (map MstgRep entryRes) (Just False))
      (MClosure "reentrant" "dont-care" [] entryArgs body
        (Just (map MstgRep entryRes)) Nothing)

getenvOp :: String -> MstgOp
getenvOp safety = MForeignStatic "ccall" safety "getenv" True

getenvMod :: MstgOp -> [MstgArg] -> [String] -> MstgModule
getenvMod op args resReps = tailMod op args resReps ["addr"] stdArgs

iconvOpenMod :: MstgModule
iconvOpenMod = tailMod
  (MForeignStatic "ccall" "unsafe" "hs_iconv_open" True)
  [MVarArg aId, MVarArg a2Id, sArg] ["int64"] ["int64"]
  [b "a" ["addr"] 1, b "b" ["addr"] 2, b "s" ["void"] 3]

localeMod :: MstgModule
localeMod = tailMod
  (MForeignStatic "ccall" "unsafe" "localeEncoding" True)
  [sArg] ["addr"] ["addr"] [b "s" ["void"] 3]

run :: MstgModule -> Either String BS.ByteString
run m = case lowerProductionArchive [m] of
  Left why -> Left why
  Right (classes, _jar) -> Right (BS.concat (map snd classes))

hasUtf8 :: String -> Either String BS.ByteString -> Bool
hasUtf8 needle (Right bytes) =
  map (fromIntegral . ord :: Char -> Word8) needle
    `isInfixOf` BS.unpack bytes
hasUtf8 _ (Left _) = False

isLeft :: Either String BS.ByteString -> Bool
isLeft (Left _) = True
isLeft (Right _) = False

detail :: Either String BS.ByteString -> String
detail (Left why) = "actual refusal: " ++ why
detail (Right _) = "actual: accepted"

checks :: [(String, Bool, String)]
checks =
  let rGetenv = run (getenvMod (getenvOp "unsafe") [aArg, sArg] ["addr"])
      rIconv = run iconvOpenMod
      rLocale = run localeMod
      rBadState = run (getenvMod (getenvOp "unsafe") [aArg, aArg] ["addr"])
      rBadSafety = run (getenvMod (getenvOp "safe") [aArg, sArg] ["addr"])
      rBadRes = run (getenvMod (getenvOp "unsafe") [aArg, sArg] ["int32"])
  in
  [ ( "R-getenv-owner"
    , hasUtf8 "ghcjvm/rts/EnvOps" rGetenv && hasUtf8 "getenv" rGetenv
    , detail rGetenv)
  , ( "+getenv-descriptor"
    , hasUtf8 "(Lghcjvm/rts/Addr;)Lghcjvm/rts/Addr;" rGetenv
    , detail rGetenv)
  , ( "+iconv-open-owner"
    , hasUtf8 "ghcjvm/rts/IconvOps" rIconv && hasUtf8 "open" rIconv
    , detail rIconv)
  , ( "+iconv-open-descriptor"
    , hasUtf8 "(Lghcjvm/rts/Addr;Lghcjvm/rts/Addr;)J" rIconv
    , detail rIconv)
  , ( "+locale-owner"
    , hasUtf8 "ghcjvm/rts/LocaleIconvOwner" rLocale
        && hasUtf8 "localeEncodingAddr" rLocale
    , detail rLocale)
  , ( "+locale-descriptor"
    , hasUtf8 "()Lghcjvm/rts/Addr;" rLocale
    , detail rLocale)
  , ("-bad-state-refused", isLeft rBadState, detail rBadState)
  , ("-bad-safety-refused", isLeft rBadSafety, detail rBadSafety)
  , ("-bad-result-refused", isLeft rBadRes, detail rBadRes)
  ]

main :: IO ()
main = do
  let fails = [(n, d) | (n, ok, d) <- checks, not ok]
  mapM_ (\(n, d) -> hPutStrLn stderr ("FAIL " ++ n ++ ": " ++ d)) fails
  unless (null fails) exitFailure
  putStrLn ("JvmProductionForeignTextCheck ok=" ++ show (length checks))
