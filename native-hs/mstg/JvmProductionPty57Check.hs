-- SPDX-License-Identifier: Apache-2.0
-- | Triad for the unix pseudoterminal legs (slot pty57): real
-- @ccall unsafe "openpty"@ (five addr lanes, pinned caller passes
-- three @nullPtr@s) and the exact mangled unix @capi unsafe@
-- @tcgetattr@ (ZC5) \/ @tcsetattr@ (ZC4) wrappers lowered to the
-- @PosixTermOps@ legs through production lowering.
--
-- Regression: all three pinned labels were refused.
-- Positive: pinned openpty shape (two fd out-params, three null
-- addresses) and both tc wrappers emit their exact RTS legs;
-- literal fd lane admitted.
-- Negative: @capi@\/@safe@ twins, wrong result rep, short arity,
-- non-token state, and a word64 termios lane all refuse.
--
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
unitName = "main"; moduleName = "Pty57Check"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
rwId, amId, asId, fdId, actId :: MstgIdent
rwId = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Prim") "v" "realWorld#" Nothing Nothing
amId = loc "am" 1
asId = loc "as" 2
fdId = loc "fd" 3
actId = loc "act" 4
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
amB, asB, fdB, actB :: MstgBinder
amB = b "am" ["addr"] 1
asB = b "as" ["addr"] 2
fdB = b "fd" ["int32"] 3
actB = b "act" ["int32"] 4
v :: MstgIdent -> MstgArg
v = MVarArg
rwA, nullA :: MstgArg
rwA = v rwId
nullA = MLitArg NullAddrLit
lit :: String -> MstgArg
lit r = MLitArg (NumberLit "int32" r)
-- | Entryless module whose sole bind body is the foreign op itself.
mkMod :: String -> String -> String -> [MstgArg] -> [String] -> [MstgBinder] -> MstgModule
mkMod conv safety label args resReps formals = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where
    op = MOp (MForeignStatic conv safety label True) args
           (map MstgRep resReps) Nothing
    entryRes = case resReps of
      [] -> "lifted"
      (r:_) -> r
    bind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] formals op
        (Just [MstgRep entryRes]) Nothing)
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
tcWrap :: String -> String -> String
tcWrap n m = "ghczuwrapperZC" ++ n
  ++ "ZCunixzm2zi8zi8zi0ZCSystemziPosixziTerminalziCommonZC" ++ m
openptyArgs :: [MstgArg]
openptyArgs = [v amId, v asId, nullA, nullA, nullA, rwA]
tcgetArgs, tcsetArgs :: [MstgArg]
tcgetArgs = [v fdId, v amId, rwA]
tcsetArgs = [v fdId, v actId, v amId, rwA]
addr5 :: String
addr5 = "(Lghcjvm/rts/Addr;Lghcjvm/rts/Addr;Lghcjvm/rts/Addr;"
  ++ "Lghcjvm/rts/Addr;Lghcjvm/rts/Addr;)I"
main :: IO ()
main = do
  -- (+) regression/positive: pinned openpty shape, three null lanes.
  expectCall "openpty-nulls"
    (mkMod "ccall" "unsafe" "openpty" openptyArgs ["int32"] [amB, asB])
    ["ghcjvm/rts/PosixTermOps", "openpty", addr5]
  -- (+) variable termios lanes for both tc wrappers.
  expectCall "tcgetattr"
    (mkMod "capi" "unsafe" (tcWrap "5" "tcgetattr") tcgetArgs
      ["int32"] [fdB, amB])
    ["PosixTermOps", "tcgetattr", "(JLghcjvm/rts/Addr;)I"]
  expectCall "tcsetattr"
    (mkMod "capi" "unsafe" (tcWrap "4" "tcsetattr") tcsetArgs
      ["int32"] [fdB, actB, amB])
    ["PosixTermOps", "tcsetattr", "(JJLghcjvm/rts/Addr;)I"]
  -- (+) literal fd / action lanes.
  expectCall "tcgetattr-literal-fd"
    (mkMod "capi" "unsafe" (tcWrap "5" "tcgetattr") [lit "0", v amId, rwA]
      ["int32"] [amB])
    ["PosixTermOps", "tcgetattr"]
  expectCall "tcsetattr-literal"
    (mkMod "capi" "unsafe" (tcWrap "4" "tcsetattr")
      [lit "0", lit "0", v amId, rwA] ["int32"] [amB])
    ["PosixTermOps", "tcsetattr"]
  -- (-) capi twin for openpty, safe twin for tcgetattr.
  expectLeft "openpty-capi-twin"
    (mkMod "capi" "unsafe" "openpty" openptyArgs ["int32"] [amB, asB])
  expectLeft "tcgetattr-safe-twin"
    (mkMod "capi" "safe" (tcWrap "5" "tcgetattr") tcgetArgs
      ["int32"] [fdB, amB])
  -- (-) wrong result rep and short arity (dropped winsize null).
  expectLeft "openpty-wrong-result"
    (mkMod "ccall" "unsafe" "openpty" openptyArgs ["int64"] [amB, asB])
  expectLeft "openpty-short-arity"
    (mkMod "ccall" "unsafe" "openpty"
      [v amId, v asId, nullA, nullA, rwA] ["int32"] [amB, asB])
  -- (-) non-token state and word64 termios lane.
  expectLeft "tcgetattr-nontoken-state"
    (mkMod "capi" "unsafe" (tcWrap "5" "tcgetattr")
      [v fdId, v amId, v amId] ["int32"] [fdB, amB])
  expectLeft "tcgetattr-word64-termios"
    (mkMod "capi" "unsafe" (tcWrap "5" "tcgetattr") tcgetArgs
      ["int32"] [fdB, b "am" ["word64"] 1])
  putStrLn "JvmProductionPty57Check: ok"
