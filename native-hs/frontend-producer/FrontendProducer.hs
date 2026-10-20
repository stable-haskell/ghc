-- SPDX-License-Identifier: Apache-2.0
-- | Pure emitter for the v1 frontend producer seed record.
--
-- Mirrors the 'parseFrontendProducerSeeds' grammar in
-- installed-resources: line 1 is exactly @frontend \<64 lowercase hex\>@
-- naming the installed frontend binary the record was emitted for;
-- lines 2..n are top-level @\/nix\/store\/@ roots in the exact
-- 'parseToolRuntimeRoots' entry format. Bounds: exactly one @frontend@
-- line plus 1..64 root lines, each line <= 512 bytes, no blanks,
-- ASCII-only, canonical store names, duplicates rejected. The emitted
-- record always ends with a trailing newline. Uses base only.
module FrontendProducer (emitFrontendProducerSeeds) where

import Data.Char (isSpace, ord)
import Data.List (isPrefixOf, nub)

-- | Emit the v1 record for a frontend SHA and its seed roots.
-- 'Left' carries a human-readable refusal; 'Right' is the exact
-- record bytes (trailing newline included).
emitFrontendProducerSeeds :: String -> [FilePath] -> Either String String
emitFrontendProducerSeeds sha roots = do
  check (isSha sha)
    ("frontend producer sha must be 64 lowercase hex digits, got: " ++ show sha)
  check (not (null roots) && length roots <= 64)
    "frontend producer record wants 1..64 seed roots"
  mapM_ checkRoot roots
  check (length (nub roots) == length roots)
    "frontend producer record lists duplicate seed roots"
  let record = unlines (("frontend " ++ sha) : roots)
  check (length record <= 65536)
    "frontend producer record exceeds 64 KiB"
  pure record

-- | Mirror of one 'parseToolRuntimeRoots' entry: ASCII-only, canonical
-- absolute @\/nix\/store\/@ top-level root with an exact 32-character
-- nix-base32 hash, a dash, and a nonempty name.
checkRoot :: FilePath -> Either String ()
checkRoot root = do
  check (not (null root) && '\0' `notElem` root)
    ("frontend producer seed root is blank, got: " ++ show root)
  check (all (\c -> ord c < 128) root)
    ("frontend producer seed root must be ASCII-only, got: " ++ show root)
  check (not (any isSpace root))
    ("frontend producer seed root must not contain whitespace, got: " ++ show root)
  check (length root <= 512)
    ("frontend producer seed root exceeds 512 bytes, got: " ++ show root)
  check (isAbsolute root)
    ("frontend producer seed root must be absolute, got: " ++ show root)
  check (isCanonical root)
    ("frontend producer seed root must be canonical, got: " ++ show root)
  check ("/nix/store/" `isPrefixOf` root)
    ("frontend producer seed root is outside the Nix store, got: " ++ show root)
  check (validStoreName (drop (length "/nix/store/") root))
    ("frontend producer seed root is not a valid store name, got: " ++ show root)

isSha :: String -> Bool
isSha text = length text == 64 && all isHexLower text
  where
    isHexLower c = ('0' <= c && c <= '9') || ('a' <= c && c <= 'f')

isAbsolute :: FilePath -> Bool
isAbsolute ('/' : _) = True
isAbsolute _ = False

-- | Posix canonical form for absolute paths: no trailing slash, no
-- empty components (no @\/\/@), and no @.@ or @..@ components.
isCanonical :: FilePath -> Bool
isCanonical root = case splitOn '/' root of
  ("" : parts) -> not (null parts) && all good parts
  _ -> False
  where
    good part = not (null part) && part /= "." && part /= ".."

-- | Exact Nix store name: 32 nix-base32 hash chars (no e, o, t, u),
-- a dash, then a nonempty ASCII name.
validStoreName :: String -> Bool
validStoreName name = case splitAt 32 name of
  (hash, '-' : rest) -> length hash == 32 && all (`elem` nix32chars) hash
    && not (null rest) && all isStoreChar rest
  _ -> False
  where
    nix32chars = "0123456789abcdfghijklmnpqrsvwxyz"
    isStoreChar c = ('A' <= c && c <= 'Z') || ('a' <= c && c <= 'z')
      || ('0' <= c && c <= '9') || c `elem` "+-_.?="

splitOn :: Char -> String -> [String]
splitOn delim text = case break (== delim) text of
  (word, []) -> [word]
  (word, _ : rest) -> word : splitOn delim rest

check :: Bool -> String -> Either String ()
check True _ = Right ()
check False message = Left message
