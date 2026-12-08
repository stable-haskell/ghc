{-# LANGUAGE BangPatterns #-}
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
--
-- See Note [B3 Frontend Tools Perf].
--
-- Note [B3 Frontend Tools Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Batch 135 linearizes the five @native-hs\/frontend-tools@ helpers
-- without changing a single emitted byte, refusal, or verdict:
--
-- * Difference-list ('ShowS') record rendering instead of per-value
--   '(++)' spines ('FrontendProducer.recordBuilder'); single-pass
--   'Builder' canonical encoding and hex rendering instead of
--   'B.concat'\/'B.append'\/'concatMap' chains ('HsCppCacheKey').
-- * Ordered O(N log N) duplicate and membership probes over one
--   'Data.List.sort'ed copy with single-pass adjacency\/early-exit
--   comparison instead of quadratic 'nub' and repeated 'elem' rescans
--   ('FrontendProducer.hasDuplicate', 'FrontendWrapperSupport' and
--   'FrontendLinkerSupport' 'orderedMember' over one hoisted sorted
--   copy). The modules stay base-only (plus the already-used
--   bytestring\/filepath): the existing Make check closures expose
--   exactly base\/filepath (exec binding), base\/directory\/filepath\/
--   unix (producer), and base\/bytestring (hs-cpp lib), so
--   "containers" 'Set'\/'Map' would break those fixed package lists;
--   'Data.List.sort' plus a single-pass probe is the same O(N log N)
--   complexity class with zero new dependencies and zero new flags.
-- * Single-pass strict left folds ('Data.List.foldl'') fuse the
--   repeated 'length'\/'all'\/'any' traversals ('FrontendProducer'
--   character scan, SHA check, store-name validation;
--   'FrontendWrapperSupport'\/'FrontendLinkerSupport' path-character
--   validation; 'HsCppCacheKey' strict schedule and compress folds).
-- * Single-pass exact-once line selection with early duplicate exit
--   replaces the per-call-site @lines@ comprehensions; suffix probes
--   compare the trailing segment directly instead of allocating two
--   full 'reverse'd copies per line.
-- * 'FrontendExecBinding' extracts the first-line fields in one pass
--   (stop at newline, split on 'isSpace' runs) instead of
--   'takeWhile' plus 'words' re-traversal, keeping the exact
--   CRLF\/whitespace semantics of 'words'.
module FrontendProducer (emitFrontendProducerSeeds) where

import Data.Char (isSpace, ord)
import Data.List (isPrefixOf, sort)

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
  -- B3: O(N log N) duplicate probe over one sorted copy instead of the
  -- quadratic 'nub'; the emitted record keeps first-seen order.
  check (not (hasDuplicate roots))
    "frontend producer record lists duplicate seed roots"
  -- B3: the record and its byte count are built in one pass over the
  -- right-nested 'ShowS' spine instead of 'unlines' plus a second
  -- 'length' traversal.
  let (totalLen, recordD) = buildRecord baseLen baseD roots
      -- Total: explicit strict recursion over roots (no bare 'foldl'').
      buildRecord !n !dl [] = (n, dl)
      buildRecord !n !dl (root : rest) =
        buildRecord (n + length root + 1) (dl . ((root ++) . ('\n' :))) rest
      baseLen = 9 + 64 + 1
      baseD = ("frontend " ++) . ((sha ++) . ('\n' :))
      record = recordD ""
  check (totalLen <= 65536)
    "frontend producer record exceeds 64 KiB"
  pure record

-- | O(N log N) duplicate probe: a sorted copy with a single-pass
-- adjacent comparison instead of quadratic 'nub'.
hasDuplicate :: [FilePath] -> Bool
hasDuplicate roots = any (uncurry (==)) (zip sorted (drop 1 sorted))
  where
    sorted = sort roots

-- | Mirror of one 'parseToolRuntimeRoots' entry: ASCII-only, canonical
-- absolute @\/nix\/store\/@ top-level root with an exact 32-character
-- nix-base32 hash, a dash, and a nonempty name.
checkRoot :: FilePath -> Either String ()
checkRoot root = do
  -- B3: one strict left pass collects length, NUL, whitespace, and
  -- non-ASCII presence instead of four separate traversals.
  let (len, hasNul, hasSpace, nonAscii) = scanChars root
  check (len > 0 && not hasNul)
    ("frontend producer seed root is blank, got: " ++ show root)
  check (not nonAscii)
    ("frontend producer seed root must be ASCII-only, got: " ++ show root)
  check (not hasSpace)
    ("frontend producer seed root must not contain whitespace, got: " ++ show root)
  check (len <= 512)
    ("frontend producer seed root exceeds 512 bytes, got: " ++ show root)
  check (isAbsolute root)
    ("frontend producer seed root must be absolute, got: " ++ show root)
  check (isCanonical root)
    ("frontend producer seed root must be canonical, got: " ++ show root)
  check ("/nix/store/" `isPrefixOf` root)
    ("frontend producer seed root is outside the Nix store, got: " ++ show root)
  check (validStoreName (drop (length ("/nix/store/" :: String)) root))
    ("frontend producer seed root is not a valid store name, got: " ++ show root)

-- | B3: single strict left fold over the root bytes. Returns the byte
-- length and whether a NUL byte, whitespace, or non-ASCII byte occurs.
scanChars :: String -> (Int, Bool, Bool, Bool)
scanChars = go 0 False False False
  where
    -- Total: explicit strict recursion over bytes (no bare 'foldl'').
    go :: Int -> Bool -> Bool -> Bool -> String -> (Int, Bool, Bool, Bool)
    go !n !nul !sp !na [] = (n, nul, sp, na)
    go !n !nul !sp !na (c : cs) =
      go (n + 1) (nul || c == '\0') (sp || isSpace c) (na || ord c >= 128) cs

-- | B3: single-pass SHA check: one traversal counts the characters and
-- validates lowercase hex instead of 'length' plus 'all'.
isSha :: String -> Bool
isSha = go (0 :: Int)
  where
    go :: Int -> String -> Bool
    go n (c : cs) = n < 64 && isHexLower c && go (n + 1) cs
    go n [] = n == 64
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
-- a dash, then a nonempty ASCII name. B3: one recursive left-to-right
-- pass instead of 'splitAt' plus two separate 'all' traversals.
validStoreName :: String -> Bool
validStoreName = goHash (0 :: Int)
  where
    goHash :: Int -> String -> Bool
    goHash n (c : cs)
      | n < 32 = isNix32 c && goHash (n + 1) cs
      | n == 32 = c == '-' && nameOk cs
      | otherwise = False
    goHash _ [] = False
    nameOk [] = False
    nameOk cs = all isStoreChar cs
    isNix32 c =
      ('0' <= c && c <= '9')
        || ('a' <= c && c <= 'd')
        || ('f' <= c && c <= 'i')
        || ('j' <= c && c <= 'n')
        || ('p' <= c && c <= 's')
        || ('v' <= c && c <= 'z')
    isStoreChar c = ('A' <= c && c <= 'Z') || ('a' <= c && c <= 'z')
      || ('0' <= c && c <= '9') || c == '+' || c == '-' || c == '_'
      || c == '.' || c == '?' || c == '='

splitOn :: Char -> String -> [String]
splitOn delim text = case break (== delim) text of
  (word, []) -> [word]
  (word, _ : rest) -> word : splitOn delim rest

check :: Bool -> String -> Either String ()
check True _ = Right ()
check False message = Left message
