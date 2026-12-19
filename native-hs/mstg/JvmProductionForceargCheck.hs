-- SPDX-License-Identifier: Apache-2.0
-- | Triad for zero-argument application in 'JvmProductionLower'
-- (g37-forcearg, through the public 'lowerProductionArchive'):
-- (R) the pinned @GHC.Internal.Data.Bool.bool@ shape
-- (@case MApp ds1 [] of False -> MApp f []; True -> MApp ds []@ over
-- lifted parameters) lowers with @Thunk.enterForCaseReturn@ in the
-- emitted class bytes instead of the pre-fix "higher-order call
-- shape" refusal -- the slot may hold an unevaluated thunk, so it
-- is forced through the RTS enter protocol, never delivered as
-- already-WHNF; (+) a one-argument lifted apply still lowers via
-- the @applyRef@ PIC (formerly the static @apply1R@ site); (-) a
-- zero-arg lifted closure in word position and a
-- zero-arg call to an unknown callee refuse fail-closed.
-- The emitted archive's owner class is Loader-checked by the
-- integrator's pinned-RTS leg (@Loader.check@); this check asserts
-- the archive lowers and carries the enter call in its bytes.
-- Standalone: ghc --make -inative-hs/mstg -inative-hs/driver
-- -inative-hs/jstg JvmProductionForceargCheck.hs (not run this wave).
module Main (main) where

import Data.Word (Word8)
import Control.Monad (unless)
import Data.List (isInfixOf)
import qualified Data.ByteString as BS
import MstgAst
import JvmProductionLower (lowerProductionArchive)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

ident :: String -> String -> String -> String -> MstgIdent
ident u m ns n = MstgIdent (Just u) (Just m) ns n Nothing Nothing

binder :: String -> String -> String -> String -> MstgBinder
binder u m n r = MstgBinder (ident u m "v" n) [MstgRep r] Nothing

mkMod :: String -> [MstgDataCon] -> [MstgItem] -> MstgModule
mkMod name cons items = MstgModule
  { mstgUnit = "ghc-internal", mstgName = name, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = cons, mstgTyCons = [], mstgExternals = []
  , mstgItems = items }

boolTy :: MstgIdent
boolTy = ident "ghc-internal" "GHC.Internal.Types" "t" "Bool"

ctor :: String -> Integer -> MstgDataCon
ctor n tag = MstgDataCon (ident "ghc-internal" "GHC.Internal.Types" "d" n)
  boolTy tag 0 (FieldReps [])

boolMod :: MstgModule
boolMod = mkMod "GHC.Internal.Data.Bool" [ctor "False" 1, ctor "True" 2]
  [MBindGroup False [MstgBind bb rhs]]
  where
    u = "ghc-internal"; m = "GHC.Internal.Data.Bool"
    fI = ident u m "v" "f"; dsI = ident u m "v" "ds"
    ds1I = ident u m "v" "ds1"
    bb = binder u m "bool" "lifted"
    lb n = binder u m n "lifted"
    body = MCase (MApp ds1I []) (lb "wild") (MAlgAlt boolTy)
      [ MstgAlt (MDataAlt (ident u "GHC.Internal.Types" "d" "False")) []
          (MApp fI [])
      , MstgAlt (MDataAlt (ident u "GHC.Internal.Types" "d" "True")) []
          (MApp dsI []) ]
    rhs = MClosure "reentrant" "current" [] [lb "f", lb "ds", lb "ds1"]
      body (Just [MstgRep "lifted"]) Nothing

simpleMod :: String -> String -> MstgExpr -> [MstgBinder] -> String
  -> MstgModule
simpleMod name bn body args res = mkMod name []
  [MBindGroup False [MstgBind (binder "ghc-internal" name bn "lifted")
    (MClosure "reentrant" "current" [] args body
      (Just [MstgRep res]) Nothing)]]

lb2 :: String -> String -> MstgBinder
lb2 m n = binder "ghc-internal" m n "lifted"

-- | Zero-arg lifted closure forced in word position: refuse.
wordMod :: MstgModule
wordMod = simpleMod "G37ForceArg.WordNeg" "w"
  (MApp (ident "ghc-internal" "G37ForceArg.WordNeg" "v" "g") [])
  [lb2 "G37ForceArg.WordNeg" "g"] "word"

-- | Zero-arg call to an unknown callee: refuse.
unknownMod :: MstgModule
unknownMod = simpleMod "G37ForceArg.Unknown" "w"
  (MApp (ident "ghc-internal" "G37ForceArg.Unknown" "v" "ghost") [])
  [lb2 "G37ForceArg.Unknown" "g"] "lifted"

-- | Pre-existing one-argument lifted apply: still lowers.
apply1Mod :: MstgModule
apply1Mod = simpleMod "G37ForceArg.Apply1" "w"
  (MApp (ident "ghc-internal" "G37ForceArg.Apply1" "v" "g")
    [MVarArg (ident "ghc-internal" "G37ForceArg.Apply1" "v" "x")])
  [lb2 "G37ForceArg.Apply1" "g", lb2 "G37ForceArg.Apply1" "x"] "lifted"

archive :: MstgModule -> Either String [(String, BS.ByteString)]
archive m = case lowerProductionArchive [m] of
  Left why -> Left why
  Right (classes, _) -> Right classes

emitted :: [(String, BS.ByteString)] -> String
emitted classes = map (toEnum . fromIntegral)
  (concatMap (BS.unpack . snd) classes)

hasEnter :: Either String [(String, BS.ByteString)] -> Bool
hasEnter (Right classes) =
  not (null classes) && "enterForCaseReturn" `isInfixOf` emitted classes
hasEnter (Left _) = False

-- | Exact dynamic outcome for the sole lifted apply to the unknown
-- formal @g@: one class carries the @applyRef@ PIC site (bootstrap
-- handle, site name/descriptor, @BootstrapMethods@ entry and the
-- @invokedynamic@ opcode past its header) and no class retains the
-- static @apply1R@ entry. @Left@ (a refusal) never satisfies this.
hasApplyPic :: Either String [(String, BS.ByteString)] -> Bool
hasApplyPic (Right classes) =
  any picClass classes && not ("apply1R" `isInfixOf` emitted classes)
hasApplyPic (Left _) = False

picClass :: (String, BS.ByteString) -> Bool
picClass (_, bs) =
  let s = map (toEnum . fromIntegral) (BS.unpack bs)
  in all (`isInfixOf` s)
       [ "bootstrapRef", "applyRef", "ghcjvm/rts/ApplyBootstrap"
       , "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)I"
       , "BootstrapMethods" ]
       && indyOpcode (drop 8 (BS.unpack bs))

-- | JVMS @invokedynamic@ (@0xBA@, pool index, two zero bytes),
-- scanned past the 8-byte class header (magic contains @0xBA@).
indyOpcode :: [Word8] -> Bool
indyOpcode (186 : _ : _ : 0 : 0 : _) = True
indyOpcode (_ : rest) = indyOpcode rest
indyOpcode [] = False

leftHas :: String -> Either String [(String, BS.ByteString)] -> Bool
leftHas needle (Left why) = needle `isInfixOf` why
leftHas _ (Right _) = False

checks :: [(String, Bool)]
checks =
  [ ("R-bool-zero-arg-force", hasEnter (archive boolMod))
  , ("+one-arg-apply", hasApplyPic (archive apply1Mod))
  , ("-zero-arg-word-position",
      leftHas "zero-argument lifted closure in word position"
        (archive wordMod))
  , ("-unknown-callee", leftHas "unknown callee" (archive unknownMod))
  ]

main :: IO ()
main = do
  let failures = [name | (name, ok) <- checks, not ok]
  mapM_ (\name -> hPutStrLn stderr ("FAIL " ++ name)) failures
  unless (null failures) exitFailure
  putStrLn ("JvmProductionForceargCheck ok=" ++ show (length checks))
