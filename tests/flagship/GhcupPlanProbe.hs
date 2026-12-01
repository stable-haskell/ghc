-- SPDX-License-Identifier: Apache-2.0
module Main where

import Data.Bits (complement, rotateR, shiftL, shiftR, xor, (.&.), (.|.))
import Data.Char (isDigit, isSpace, ord)
import Data.List (intercalate, maximumBy)
import Data.Ord (comparing)
import Data.Word (Word8, Word32, Word64)

-- ---------------------------------------------------------------------------
-- Minimal SHA-256 (FIPS 180-4) over base only. ASCII inputs only.
-- ---------------------------------------------------------------------------

k256 :: [Word32]
k256 =
  [ 0x428a2f98, 0x71374491, 0xb5c0fbcf, 0xe9b5dba5
  , 0x3956c25b, 0x59f111f1, 0x923f82a4, 0xab1c5ed5
  , 0xd807aa98, 0x12835b01, 0x243185be, 0x550c7dc3
  , 0x72be5d74, 0x80deb1fe, 0x9bdc06a7, 0xc19bf174
  , 0xe49b69c1, 0xefbe4786, 0x0fc19dc6, 0x240ca1cc
  , 0x2de92c6f, 0x4a7484aa, 0x5cb0a9dc, 0x76f988da
  , 0x983e5152, 0xa831c66d, 0xb00327c8, 0xbf597fc7
  , 0xc6e00bf3, 0xd5a79147, 0x06ca6351, 0x14292967
  , 0x27b70a85, 0x2e1b2138, 0x4d2c6dfc, 0x53380d13
  , 0x650a7354, 0x766a0abb, 0x81c2c92e, 0x92722c85
  , 0xa2bfe8a1, 0xa81a664b, 0xc24b8b70, 0xc76c51a3
  , 0xd192e819, 0xd6990624, 0xf40e3585, 0x106aa070
  , 0x19a4c116, 0x1e376c08, 0x2748774c, 0x34b0bcb5
  , 0x391c0cb3, 0x4ed8aa4a, 0x5b9cca4f, 0x682e6ff3
  , 0x748f82ee, 0x78a5636f, 0x84c87814, 0x8cc70208
  , 0x90befffa, 0xa4506ceb, 0xbef9a3f7, 0xc67178f2
  ]

h256init :: [Word32]
h256init =
  [0x6a09e667, 0xbb67ae85, 0x3c6ef372, 0xa54ff53a
  , 0x510e527f, 0x9b05688c, 0x1f83d9ab, 0x5be0cd19
  ]

padMsg :: [Word8] -> [Word8]
padMsg msg = msg ++ [0x80] ++ replicate padZeros 0x00 ++ lenBytes
  where
    bitLen :: Word64
    bitLen = fromIntegral (length msg) * 8
    padZeros = (56 - ((length msg + 1) `mod` 64)) `mod` 64
    lenBytes = [fromIntegral (bitLen `shiftR` s) | s <- [56,48,40,32,24,16,8,0]]

chunksOf :: Int -> [a] -> [[a]]
chunksOf _ [] = []
chunksOf n xs = take n xs : chunksOf n (drop n xs)

bytesToWords :: [Word8] -> [Word32]
bytesToWords [] = []
bytesToWords (a:b:c:d:rest) =
  (fromIntegral a `shiftL` 24 .|. fromIntegral b `shiftL` 16 .|.
   fromIntegral c `shiftL` 8 .|. fromIntegral d) : bytesToWords rest
bytesToWords _ = [0] -- unreachable: chunks are always 64 bytes

smallSig0 :: Word32 -> Word32
smallSig0 x = rotateR x 7 `xor` rotateR x 18 `xor` (x `shiftR` 3)

smallSig1 :: Word32 -> Word32
smallSig1 x = rotateR x 17 `xor` rotateR x 19 `xor` (x `shiftR` 10)

compress :: [Word32] -> [Word8] -> [Word32]
compress h chunk = zipWith (+) h [a',b',c',d',e',f',g',h']
  where
    w0 = bytesToWords chunk
    w = w0 ++ [ smallSig1 (w !! (t-2)) + (w !! (t-7))
              + smallSig0 (w !! (t-15)) + (w !! (t-16))
              | t <- [16..63] ]
    (a',b',c',d',e',f',g',h') =
      foldl' step (h !! 0, h !! 1, h !! 2, h !! 3,
                   h !! 4, h !! 5, h !! 6, h !! 7)
                 (zip [0..63] w)
    step (a,b,c,d,e,f,g,hh) (t, wt) = (t1 + t2, a, b, c, d + t1, e, f, g)
      where
        bigS1 = rotateR e 6 `xor` rotateR e 11 `xor` rotateR e 25
        ch = (e .&. f) `xor` (complement e .&. g)
        t1 = hh + bigS1 + ch + (k256 !! t) + wt
        bigS0 = rotateR a 2 `xor` rotateR a 13 `xor` rotateR a 22
        maj = (a .&. b) `xor` (a .&. c) `xor` (b .&. c)
        t2 = bigS0 + maj

sha256 :: [Word8] -> [Word8]
sha256 msg = concatMap wordToBE final
  where
    final = foldl' compress h256init (chunksOf 64 (padMsg msg))
    wordToBE w = [fromIntegral (w `shiftR` s) | s <- [24,16,8,0]]

hexOf :: [Word8] -> String
hexOf = concatMap (\b -> [hexChar (b `shiftR` 4), hexChar (b .&. 0x0f)])
  where
    hexChar w = "0123456789abcdef" !! fromIntegral w

sha256hex :: String -> String
sha256hex = hexOf . sha256 . map (fromIntegral . ord)

-- ---------------------------------------------------------------------------
-- SemVer core ordering (major.minor.patch[-prerelease]).
-- ---------------------------------------------------------------------------

-- | PVP/SemVer-style version: two or more numeric parts plus an
-- optional prerelease suffix (prerelease sorts below the release).
data SemVer = SemVer [Int] (Maybe String) deriving (Eq, Show)

instance Ord SemVer where
  compare = cmpSemVer

splitOn :: Char -> String -> [String]
-- Note [Total splitting]: both equations produce a non-empty chunk list,
-- so the tail match is total by construction; the empty case below is
-- dead code written out for the linter.
splitOn _ [] = [""]
splitOn d (c:cs)
  | c == d = "" : splitOn d cs
  | otherwise = case splitOn d cs of
      [] -> [[c]]
      (h:t) -> (c:h) : t

parseSemVer :: String -> Maybe SemVer
parseSemVer s = case (splitOn '.' core, pre) of
  (parts, rest)
    | length parts >= 2 && all isNum parts && validPre rest ->
        Just (SemVer (map read parts) (toPre rest))
  _ -> Nothing
  where
    (core, pre) = break (== '-') s
    isNum x = not (null x) && all isDigit x
    validPre "" = True
    validPre ('-':p) = not (null p) && all (not . isSpace) p
    validPre _ = False
    toPre "" = Nothing
    toPre ('-':p) = Just p
    toPre _ = Nothing

padTo :: Int -> [Int] -> [Int]
padTo n xs = xs ++ replicate (n - length xs) 0

cmpSemVer :: SemVer -> SemVer -> Ordering
cmpSemVer (SemVer a p) (SemVer b q) =
  compare (padTo m a) (padTo m b) `mappend` comparePre p q
  where
    m = max (length a) (length b)
    comparePre Nothing Nothing = EQ
    comparePre Nothing (Just _) = GT -- release beats prerelease
    comparePre (Just _) Nothing = LT
    comparePre (Just u) (Just v) = compare u v

-- ---------------------------------------------------------------------------
-- Strict "key: value" metadata subset (ghcup YAML snapshot shape).
-- ---------------------------------------------------------------------------

trim :: String -> String
trim = reverse . dropWhile isSpace . reverse . dropWhile isSpace

parseYamlKv :: String -> Either String [(String, String)]
parseYamlKv = mapM go . filter keep . lines
  where
    -- Note [Total comment filter]: total by construction -- a trimmed line
    -- is either empty, a '#' comment, or a candidate entry. The previous
    -- `head t` form was safe (guarded by `not (null t)`) but partial.
    keep l = case trim l of
      [] -> False
      ('#':_) -> False
      _ -> True
    go l = case break (== ':') (trim l) of
      (k, ':':v)
        | not (null (trim k)) -> Right (trim k, trim v)
      _ -> Left ("malformed-yaml-line: " ++ l)

-- ---------------------------------------------------------------------------
-- Download plan: max-version selection + SHA-256 verification.
-- Same (tool, version) with differing pins is a hard conflict (refused).
-- ---------------------------------------------------------------------------

data ToolEntry = ToolEntry
  { teName :: String, teVer :: SemVer, tePayload :: String, teSha :: String }

resolvePlan :: [ToolEntry] -> Either String [(String, SemVer)]
resolvePlan entries = mapM pick (groupByName entries)
  where
    groupByName = foldl' ins []
    ins acc e = case lookup (teName e) acc of
      Nothing -> (teName e, [e]) : acc
      Just _ -> map (\(n, es) -> if n == teName e then (n, e:es) else (n, es)) acc
    pick (name, es) =
      let best = maximumBy (comparing teVer) es
          sameVer = filter ((== teVer best) . teVer) es
      in if any ((/= teSha best) . teSha) sameVer
           then Left ("sha-conflict: " ++ name)
           else if sha256hex (tePayload best) /= teSha best
                  then Left ("sha-mismatch: " ++ name)
                  else Right (name, teVer best)

showVer :: SemVer -> String
showVer (SemVer parts Nothing) = intercalate "." (map show parts)
showVer (SemVer parts (Just p)) = intercalate "." (map show parts) ++ "-" ++ p

mustVer :: String -> SemVer
mustVer s = case parseSemVer s of
  Just v -> v
  Nothing -> error ("bad seeded version: " ++ s)

index :: [ToolEntry]
index =
  [ ToolEntry "ghc" (mustVer "9.12.2") "ghc-9.12.2-tarball-seed-v0-unused" ""
  , ToolEntry "ghc" (mustVer "9.14.1")
      "ghc-9.14.1-linux-aarch64-tarball-seed-v1"
      "bc454e0c97058a9d66a762a99dd4a88b6ac693cdb6043843d84ea415f3391117"
  , ToolEntry "cabal-install" (mustVer "3.17.0.0")
      "cabal-install-3.17.0.0-plan-seed-v1"
      "798f0a969d52487da1fe41a61f79a5f6ca94af06a607e0ba902175e6d5e6dcc8"
  , ToolEntry "hls" (mustVer "2.9.0.1")
      "hls-2.9.0.1-exe-seed-v1"
      "02b4cdbcc58f8d26ffc341b80122010fd28c5ac3d5ae51349318437c6862ebb3"
  , ToolEntry "hls" (mustVer "2.8.0.0") "hls-2.8.0.0-exe-seed-v0-unused" ""
  ]

-- Seeded metadata snapshot (mirrors scripts/eco_ghcup.py shape).
sampleMeta :: String
sampleMeta = unlines
  [ "# ghcup metadata snapshot (seeded)"
  , "tool: ghc"
  , "version: 9.14.1"
  , "url: https://downloads.haskell.org/ghc-9.14.1.tar.xz"
  , "sha256: bc454e0c97058a9d66a762a99dd4a88b6ac693cdb6043843d84ea415f3391117"
  ]

main :: IO ()
main = do
  let shaChecks =
        [ sha256hex "abc" ==
            "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"
        , sha256hex "" ==
            "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855"
        ]
      semChecks =
        [ cmpSemVer (mustVer "9.14.1") (mustVer "9.12.2") == GT
        , cmpSemVer (mustVer "1.0.0-alpha") (mustVer "1.0.0") == LT
        , cmpSemVer (mustVer "3.17.0.0") (mustVer "3.17.0.0") == EQ
        , parseSemVer "9.x" == Nothing
        , parseSemVer "3" == Nothing
        ]
      yamlChecks = case parseYamlKv sampleMeta of
        Right kvs -> length kvs == 4 && lookup "version" kvs == Just "9.14.1"
        Left _ -> False
      plan = resolvePlan index
      planOk = plan == Right [ ("hls", mustVer "2.9.0.1")
                             , ("cabal-install", mustVer "3.17.0.0")
                             , ("ghc", mustVer "9.14.1")
                             ]
      conflict = resolvePlan
        [ ToolEntry "ghc" (mustVer "9.14.1") "payload-a" "0"
        , ToolEntry "ghc" (mustVer "9.14.1") "payload-b" "1"
        ]
      tampered = resolvePlan
        [ ToolEntry "ghc" (mustVer "9.14.1")
            "ghc-9.14.1-linux-aarch64-tarball-seed-v1" ("0" ++ drop 1 pin) ]
        where pin = "bc454e0c97058a9d66a762a99dd4a88b6ac693cdb6043843d84ea415f3391117"
      refused = length (filter isLeft [conflict, tampered])
        where isLeft (Left _) = True
              isLeft _ = False
  if and shaChecks && and semChecks && yamlChecks && planOk && refused == 2
    then case plan of
      Right picks ->
        putStrLn ("ghcup-plan ok tools=" ++ show (length picks)
          ++ " selected=" ++ intercalate ","
               (map (\(n, v) -> n ++ "-" ++ showVer v) (reverse picks))
          ++ " shavectors=" ++ show (length (filter id shaChecks))
          ++ " semver=" ++ show (length (filter id semChecks))
          ++ " yaml=4 refused=2")
      Left err -> putStrLn ("ghcup-plan FAIL " ++ err)
    else putStrLn "ghcup-plan FAIL self-check"
