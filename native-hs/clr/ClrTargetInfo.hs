-- SPDX-License-Identifier: Apache-2.0
-- | Configure-time identity for the @clr-unknown-net10-ghc@ family.
--
-- Bindist resolution is strictly by program name: a basename containing
-- @clr-unknown-net10-aot-ghc@ selects the NativeAOT variant, otherwise
-- the CoreCLR JIT variant. No @--target@ runtime switching exists.
module ClrTargetInfo
  ( clrTargetTriple
  , clrAotTriple
  , clrTargetTripleFor
  , clrValidateTriple
  , isAotProgName
  , clrInfoFields
  , clrCppDefines
  , clrValidateTarget
  , clrIsFixedSingleCap
  , clrLeakedHostMacros
  , hostileHostMacros
  ) where

import Data.Char (isDigit, toLower)
import Data.List (isInfixOf)
import System.FilePath (takeFileName)

-- | Canonical target triple for the CoreCLR JIT bindist.
clrTargetTriple :: String
clrTargetTriple = "clr-unknown-net10"

-- | Canonical target triple for the NativeAOT bindist.
clrAotTriple :: String
clrAotTriple = "clr-unknown-net10-aot"

-- | Bindist triple selector: the AOT program name selects the AOT
-- triple, every other program name the JIT triple. Total: unknown
-- inputs fall back to the JIT triple rather than refusing, since
-- triple selection itself must never fail a probe.
clrTargetTripleFor :: Bool -> String
clrTargetTripleFor isAot
  | isAot = clrAotTriple
  | otherwise = clrTargetTriple

-- | Fail-closed triple gate: @Right True@ for the AOT triple, @Right
-- False@ for the JIT triple, @Left@ for anything else (host triples
-- such as @x86_64-linux@ or @aarch64-darwin@, empty strings, and
-- near-miss spellings never pass as the CLR target).
clrValidateTriple :: String -> Either String Bool
clrValidateTriple raw
  | raw == clrAotTriple = Right True
  | raw == clrTargetTriple = Right False
  | otherwise = Left ("refusing non-CLR target triple: " ++ raw)

-- | True when the invoked program name selects the NativeAOT bindist.
isAotProgName :: String -> Bool
isAotProgName argv0 =
  "clr-unknown-net10-aot-ghc" `isInfixOf` map toLower (takeFileName argv0)

-- | Exact GHC-compatible @--info@ key-value list for the bindist.
clrInfoFields :: Bool -> [(String, String)]
clrInfoFields _isAot =
  [ ("Target platform", "clr-unknown-net10")
  , ("Target arch", "ArchCLR")
  , ("Target OS", "OSNet \"10\"")
  , ("Have native code generator", "YES")
  , ("Target word size", "8")
  ]

-- | Target CPP macros synthesised for one bindist. The AOT bindist
-- additionally defines @clr_aot_HOST_ABI=1@.
clrCppDefines :: Bool -> [String]
clrCppDefines isAot =
  [ "-Dclr_HOST_ARCH=1", "-Dnet10_HOST_OS=1" ]
  ++ [ "-Dclr_aot_HOST_ABI=1" | isAot ]

-- | Host macros that must never be defined on this target.
hostileHostMacros :: [String]
hostileHostMacros =
  [ "x86_64_HOST_ARCH"
  , "aarch64_HOST_ARCH"
  , "darwin_HOST_OS"
  , "linux_HOST_OS"
  , "mingw32_HOST_OS"
  ]

-- | From a list of @-D@ macro names, return those that leak host identity.
clrLeakedHostMacros :: [String] -> [String]
clrLeakedHostMacros defs = filter (`elem` defs) hostileHostMacros

-- | Validate @-fclr-target=N@: digits only and @N >= 10@ (.NET 10 baseline).
clrValidateTarget :: String -> Either String Int
clrValidateTarget raw
  | null raw = Left "-fclr-target wants a version number (want 10)"
  | not (all isDigit raw) =
      Left ("-fclr-target wants a numeric version, got: " ++ raw)
  | n < 10 =
      Left ("-fclr-target=" ++ raw ++ " refused: need >= 10 (.NET 10 baseline)")
  | otherwise = Right n
  where
    n :: Int
    n = foldl (\acc c -> acc * 10 + fromEnum c - fromEnum '0') 0 raw

-- | 'IsFixedSingleCap' holds only on the AOT bindist with an explicit
-- @-with-rtsopts=-N1@, since NativeAOT has no JIT deopt.
clrIsFixedSingleCap :: Bool -> [String] -> Bool
clrIsFixedSingleCap isAot rtsOpts =
  isAot && any (== "-N1") rtsOpts
