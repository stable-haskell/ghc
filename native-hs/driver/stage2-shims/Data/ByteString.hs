{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE CPP #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}
-- SPDX-License-Identifier: Apache-2.0
-- | Self-hosted @Data.ByteString@ shim backed by @ByteArray#@
-- (@ghcjvm.rts.ByteArray@ on the JVM RTS) and @base@ only.
--
-- Using @ByteArray#@ + offset + length gives $O(1)$ zero-copy
-- 'length', 'index', 'take', 'drop', 'null', and bulk @System.arraycopy@
-- 'append' / 'concat' via @copyByteArray#@, avoiding multi-megabyte
-- boxed @[Word8]@ lists when splicing @boot-archive.jar@ and @bcprov@.
--
-- Host I/O helpers ('readFile', 'writeFile', 'getContents', 'putStr',
-- 'readDirStoredZip', 'pruneStoredLinksZip') call @NOINLINE@ worker
-- hooks that @SelfHostedBootstrapDriver@ wires to
-- @hs/main/Data/ByteString$HostIo@. Each @ByteArray#@ returning hook
-- places status byte @1@ at index @0@ followed by the payload on
-- success (which becomes the zero-copy slice @PS ba# 1# (len# -# 1#)@)
-- or status byte @0@ at index @0@ followed by the UTF-8 error message
-- on failure (which raises a genuine Haskell 'IOError' via 'userError').
module Data.ByteString
  ( ByteString (..)
  , empty
  , singleton
  , pack
  , unpack
  , null
  , length
  , index
  , head
  , tail
  , snoc
  , append
  , concat
  , intercalate
  , take
  , drop
  , splitAt
  , isPrefixOf
  , isSuffixOf
  , isInfixOf
  , foldl'
  , toStrict
  , fromStrict
  , readFile
  , writeFile
  , getContents
  , putStr
  , hGetContents
  , hPut
  , readDirStoredZip
  , pruneStoredLinksZip
  , hostReadFileBa#
  , hostWriteFileBa#
  , hostGetContentsBa#
  , hostPutStrBa#
  , hostReadDirZipBa#
  , hostPruneLinksBa#
  ) where

-- Note [Prelude.foldl' across GHC versions]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- @Prelude@ first exports 'foldl'' in base-4.20 (GHC 9.10), so hiding it
-- is mandatory on GHC >= 9.10 (else the export list below is ambiguous)
-- but a -Wdodgy-imports error on GHC 9.8.4 (whose 'Prelude' lacks it).
-- Condition on '__GLASGOW_HASKELL__' (always defined by GHC, unlike the
-- Cabal-only 'MIN_VERSION_base' family) so the shim builds strict-clean
-- with bare 'ghc --make' on both pinned toolchains.
import Prelude hiding
  ( concat
  , drop
#if __GLASGOW_HASKELL__ >= 910
  -- See Note [Prelude.foldl' across GHC versions].
  , foldl'
#endif
  , getContents
  , head
  , length
  , null
  , putStr
  , readFile
  , splitAt
  , tail
  , take
  , writeFile
  )
import Data.Char (ord)
import GHC.Exts
  ( ByteArray#
  , Char (C#)
  , Int (I#)
  , Int#
  , MutableByteArray#
  , RealWorld
  , State#
  , and#
  , chr#
  , compareByteArrays#
  , copyByteArray#
  , indexWord8Array#
  , int2Word#
  , newByteArray#
  , realWorld#
  , sizeofByteArray#
  , unsafeFreezeByteArray#
  , word2Int#
  , word8ToWord#
  , wordToWord8#
  , writeWord8Array#
  , (+#)
  , (-#)
  , (<#)
  , (<=#)
  , (==#)
  , (>=#)
  )
import GHC.IO (IO (..))
import GHC.Word (Word8 (W8#))
import System.IO (Handle)

-- | Strict byte sequence backed by an immutable @ByteArray#@ plus
-- slice offset and length in bytes.
data ByteString = PS ByteArray# Int# Int#

instance Eq ByteString where
  (PS ba1 off1 len1) == (PS ba2 off2 len2)
    | I# len1 /= I# len2 = False
    | I# len1 == 0 = True
    | otherwise = I# (compareByteArrays# ba1 off1 ba2 off2 len1) == 0

instance Ord ByteString where
  compare (PS ba1 off1 len1) (PS ba2 off2 len2) =
    let !minLen = if I# len1 <= I# len2 then len1 else len2
    in if I# minLen == 0
         then compare (I# len1) (I# len2)
         else case I# (compareByteArrays# ba1 off1 ba2 off2 minLen) of
           c | c < 0 -> LT
             | c > 0 -> GT
             | otherwise -> compare (I# len1) (I# len2)

instance Semigroup ByteString where
  (<>) = append

instance Monoid ByteString where
  mempty = empty
  mconcat = concat

instance Show ByteString where
  showsPrec p bs = showsPrec p (unpack bs)

empty :: ByteString
empty = runAlloc 0# (\_ s -> s)

runAlloc
  :: Int#
  -> ( MutableByteArray# RealWorld
       -> State# RealWorld
       -> State# RealWorld
     )
  -> ByteString
runAlloc len# fill =
  case runRW (\s0 ->
    case newByteArray# len# s0 of
      (# s1, mba# #) ->
        let s2 = fill mba# s1
        in unsafeFreezeByteArray# mba# s2) of
    ba# -> PS ba# 0# len#

runRW
  :: (State# RealWorld -> (# State# RealWorld, ByteArray# #))
  -> ByteArray#
runRW f =
  case IO (\s -> case f s of (# s', r #) -> (# s', PS r 0# 0# #)) of
    IO g ->
      case unsafePerformIO (IO g) of
        PS r _ _ -> r

{-# NOINLINE unsafePerformIO #-}
unsafePerformIO :: IO a -> a
unsafePerformIO (IO m) =
  case m realWorld# of
    (# _, r #) -> r

singleton :: Word8 -> ByteString
singleton (W8# w#) =
  runAlloc 1# (\mba# s0 -> writeWord8Array# mba# 0# w# s0)

-- Total byte counting (INV-QUAL-004): the qualified @List.foldl'@
-- stays banned, so the input length comes from the complete-pattern
-- strict recursion @countBytes@ (@seq@-forced accumulator, the exact
-- @foldl'@ strictness, identical values on every input).
countBytes :: [Word8] -> Int
countBytes = go 0
  where
    go n [] = n
    go n (_ : rest) = let n' = n + 1 in n' `seq` go n' rest

pack :: [Word8] -> ByteString
pack [] = empty
pack ws =
  let !(I# len#) = countBytes ws
      fill _ _ [] s = s
      fill mba# i# (W8# w# : rest) s =
        fill mba# (i# +# 1#) rest (writeWord8Array# mba# i# w# s)
  in runAlloc len# (\mba# s0 -> fill mba# 0# ws s0)

unpack :: ByteString -> [Word8]
unpack (PS ba# off# len#) = go 0#
  where
    go i#
      | isTrue (i# >=# len#) = []
      | otherwise =
          W8# (indexWord8Array# ba# (off# +# i#)) : go (i# +# 1#)

isTrue :: Int# -> Bool
isTrue 0# = False
isTrue _ = True

null :: ByteString -> Bool
null (PS _ _ len#) = isTrue (len# <=# 0#)

length :: ByteString -> Int
length (PS _ _ len#) = I# len#

index :: ByteString -> Int -> Word8
index (PS ba# off# len#) (I# i#)
  | isTrue (i# <# 0#) || isTrue (i# >=# len#) =
      error "Data.ByteString.index: index out of bounds"
  | otherwise = W8# (indexWord8Array# ba# (off# +# i#))

head :: ByteString -> Word8
head bs
  | null bs = error "Data.ByteString.head: empty ByteString"
  | otherwise = index bs 0

tail :: ByteString -> ByteString
tail (PS ba# off# len#)
  | isTrue (len# <=# 0#) = error "Data.ByteString.tail: empty ByteString"
  | otherwise = PS ba# (off# +# 1#) (len# -# 1#)

snoc :: ByteString -> Word8 -> ByteString
snoc (PS ba# off# len#) (W8# w#) =
  runAlloc (len# +# 1#) (\mba# s0 ->
    let s1 = copyByteArray# ba# off# mba# 0# len# s0
    in writeWord8Array# mba# len# w# s1)

append :: ByteString -> ByteString -> ByteString
append a@(PS ba1 off1 len1) b@(PS ba2 off2 len2)
  | isTrue (len1 <=# 0#) = b
  | isTrue (len2 <=# 0#) = a
  | otherwise =
      runAlloc (len1 +# len2) (\mba# s0 ->
        let s1 = copyByteArray# ba1 off1 mba# 0# len1 s0
        in copyByteArray# ba2 off2 mba# len1 len2 s1)

-- Total chunk summing (INV-QUAL-004): the qualified @List.foldl'@
-- stays banned, so the payload total comes from the complete-pattern
-- strict recursion @totalBytes@ (@seq@-forced accumulator, the exact
-- @foldl'@ strictness, identical values on every input).
totalBytes :: [ByteString] -> Int
totalBytes = go 0
  where
    go acc [] = acc
    go acc (PS _ _ l# : rest) = let acc' = acc + I# l# in acc' `seq` go acc' rest

concat :: [ByteString] -> ByteString
concat [] = empty
concat [x] = x
concat xss =
  let !(I# total#) = totalBytes xss
      copyAll _ _ [] s = s
      copyAll mba# pos# (PS ba# off# len# : rest) s
        | isTrue (len# <=# 0#) = copyAll mba# pos# rest s
        | otherwise =
            let s' = copyByteArray# ba# off# mba# pos# len# s
            in copyAll mba# (pos# +# len#) rest s'
  in if isTrue (total# <=# 0#)
       then empty
       else runAlloc total# (\mba# s0 -> copyAll mba# 0# xss s0)

intercalate :: ByteString -> [ByteString] -> ByteString
intercalate _ [] = empty
intercalate _ [x] = x
intercalate sep (x : xs) = concat (x : go xs)
  where
    go [] = []
    go (y : ys) = sep : y : go ys

take :: Int -> ByteString -> ByteString
take (I# n#) bs@(PS ba# off# len#)
  | isTrue (n# <=# 0#) = empty
  | isTrue (n# >=# len#) = bs
  | otherwise = PS ba# off# n#

drop :: Int -> ByteString -> ByteString
drop (I# n#) bs@(PS ba# off# len#)
  | isTrue (n# <=# 0#) = bs
  | isTrue (n# >=# len#) = empty
  | otherwise = PS ba# (off# +# n#) (len# -# n#)

splitAt :: Int -> ByteString -> (ByteString, ByteString)
splitAt n bs = (take n bs, drop n bs)

isPrefixOf :: ByteString -> ByteString -> Bool
isPrefixOf (PS ba1 off1 len1) (PS ba2 off2 len2)
  | isTrue (len1 ==# 0#) = True
  | isTrue (len1 <=# len2) =
      I# (compareByteArrays# ba1 off1 ba2 off2 len1) == 0
  | otherwise = False

isSuffixOf :: ByteString -> ByteString -> Bool
isSuffixOf (PS ba1 off1 len1) (PS ba2 off2 len2)
  | isTrue (len1 ==# 0#) = True
  | isTrue (len1 <=# len2) =
      I# (compareByteArrays# ba1 off1 ba2 (off2 +# (len2 -# len1)) len1) == 0
  | otherwise = False

isInfixOf :: ByteString -> ByteString -> Bool
isInfixOf needle@(PS _ _ nlen#) hay@(PS _ _ hlen#)
  | isTrue (nlen# ==# 0#) = True
  | isTrue (nlen# <=# hlen#) = search 0#
  | otherwise = False
  where
    limit# = hlen# -# nlen#
    search i#
      | isTrue (i# <=# limit#) =
          if isPrefixOf needle (drop (I# i#) hay)
            then True
            else search (i# +# 1#)
      | otherwise = False

foldl' :: (a -> Word8 -> a) -> a -> ByteString -> a
foldl' f z0 (PS ba# off# len#) = go 0# z0
  where
    go i# !acc
      | isTrue (i# >=# len#) = acc
      | otherwise =
          let !w = W8# (indexWord8Array# ba# (off# +# i#))
          in go (i# +# 1#) (f acc w)

toStrict :: ByteString -> ByteString
toStrict bs = bs

fromStrict :: ByteString -> ByteString
fromStrict bs = bs

-- ------------------------------------------------------------ Host I/O hooks

encodeAsciiPath :: String -> ByteString
encodeAsciiPath s = pack [fromIntegral (ord c .&. 0xff) | c <- s]
  where
    (.&.) :: Int -> Int -> Int
    (.&.) a b =
      case (a, b) of
        (I# a#, I# b#) ->
          I# (word2Int# (and# (int2Word# a#) (int2Word# b#)))

decodeAsciiBytes :: ByteArray# -> Int# -> Int# -> String
decodeAsciiBytes ba# off# len# = go 0#
  where
    go i#
      | isTrue (i# >=# len#) = []
      | otherwise =
          let w8# = indexWord8Array# ba# (off# +# i#)
              c# = chr# (word2Int# (word8ToWord# w8#))
          in C# c# : go (i# +# 1#)

decodeStatusBa :: String -> ByteArray# -> IO ByteString
decodeStatusBa ctx ba# =
  let len# = sizeofByteArray# ba#
  in if isTrue (len# <=# 0#)
       then ioError (userError (ctx ++ ": empty status response"))
       else
         let tag# = word2Int# (word8ToWord# (indexWord8Array# ba# 0#))
         in if isTrue (tag# ==# 1#)
              then pure (PS ba# 1# (len# -# 1#))
              else ioError (userError (decodeAsciiBytes ba# 1# (len# -# 1#)))

{-# NOINLINE hostReadFileBa# #-}
hostReadFileBa# :: ByteArray# -> Int# -> State# RealWorld -> (# State# RealWorld, ByteArray# #)
hostReadFileBa# pathBa# pathLen# s0 =
  case newByteArray# (pathLen# +# 1#) s0 of
    (# s1, mba# #) ->
      let s2 = writeWord8Array# mba# 0# (wordToWord8# (int2Word# 1#)) s1
          s3 = copyByteArray# pathBa# 0# mba# 1# pathLen# s2
      in unsafeFreezeByteArray# mba# s3

{-# NOINLINE hostWriteFileBa# #-}
hostWriteFileBa#
  :: ByteArray# -> Int# -> ByteArray# -> Int# -> Int# -> State# RealWorld -> (# State# RealWorld, Int# #)
hostWriteFileBa# pathBa# pathLen# contentBa# contentOff# contentLen# s0 =
  (# s0, sizeofByteArray# pathBa# +# pathLen# +# sizeofByteArray# contentBa# +# contentOff# +# contentLen# #)

{-# NOINLINE hostGetContentsBa# #-}
hostGetContentsBa# :: State# RealWorld -> (# State# RealWorld, ByteArray# #)
hostGetContentsBa# s0 =
  case newByteArray# 1# s0 of
    (# s1, mba# #) ->
      let s2 = writeWord8Array# mba# 0# (wordToWord8# (int2Word# 1#)) s1
      in unsafeFreezeByteArray# mba# s2

{-# NOINLINE hostPutStrBa# #-}
hostPutStrBa# :: ByteArray# -> Int# -> Int# -> State# RealWorld -> (# State# RealWorld, Int# #)
hostPutStrBa# contentBa# contentOff# contentLen# s0 =
  (# s0, sizeofByteArray# contentBa# +# contentOff# +# contentLen# #)

{-# NOINLINE hostReadDirZipBa# #-}
hostReadDirZipBa# :: ByteArray# -> Int# -> State# RealWorld -> (# State# RealWorld, ByteArray# #)
hostReadDirZipBa# pathBa# pathLen# s0 =
  case newByteArray# (pathLen# +# 1#) s0 of
    (# s1, mba# #) ->
      let s2 = writeWord8Array# mba# 0# (wordToWord8# (int2Word# 1#)) s1
          s3 = copyByteArray# pathBa# 0# mba# 1# pathLen# s2
      in unsafeFreezeByteArray# mba# s3

{-# NOINLINE hostPruneLinksBa# #-}
hostPruneLinksBa#
  :: ByteArray# -> Int# -> Int#
  -> ByteArray# -> Int#
  -> ByteArray# -> Int# -> Int#
  -> State# RealWorld
  -> (# State# RealWorld, ByteArray# #)
hostPruneLinksBa# b1 o1 l1 p2 l2 b3 o3 l3 s0 =
  case newByteArray# (l1 +# l2 +# l3) s0 of
    (# s1, mba# #) ->
      let s2 = copyByteArray# b1 o1 mba# 0# l1 s1
          s3 = copyByteArray# p2 0# mba# l1 l2 s2
          s4 = copyByteArray# b3 o3 mba# (l1 +# l2) l3 s3
      in unsafeFreezeByteArray# mba# s4

data BaBox = BaBox ByteArray#

readFile :: FilePath -> IO ByteString
readFile path = do
  let !(PS pba# _ plen#) = encodeAsciiPath path
  BaBox ba# <- IO (\s -> case hostReadFileBa# pba# plen# s of (# s', r #) -> (# s', BaBox r #))
  decodeStatusBa path ba#

writeFile :: FilePath -> ByteString -> IO ()
writeFile path (PS cba# coff# clen#) = do
  let !(PS pba# _ plen#) = encodeAsciiPath path
  status <- IO (\s ->
    case hostWriteFileBa# pba# plen# cba# coff# clen# s of
      (# s', n# #) -> (# s', I# n# #))
  if status == 0
    then pure ()
    else ioError (userError ("Data.ByteString.writeFile failed: " ++ path))

getContents :: IO ByteString
getContents = do
  BaBox ba# <- IO (\s -> case hostGetContentsBa# s of (# s', r #) -> (# s', BaBox r #))
  decodeStatusBa "<stdin>" ba#

putStr :: ByteString -> IO ()
putStr (PS cba# coff# clen#) =
  IO (\s ->
    case hostPutStrBa# cba# coff# clen# s of
      (# s', _ #) -> (# s', () #))

hGetContents :: Handle -> IO ByteString
hGetContents _ = getContents

hPut :: Handle -> ByteString -> IO ()
hPut _ = putStr

-- | Walk a host directory and return its regular files as a @STORED@
-- ZIP archive byte sequence (parsed in Haskell by
-- 'JarWriter.readZipEntriesRaw').
readDirStoredZip :: FilePath -> IO ByteString
readDirStoredZip dir = do
  let !(PS pba# _ plen#) = encodeAsciiPath dir
  BaBox ba# <- IO (\s -> case hostReadDirZipBa# pba# plen# s of (# s', r #) -> (# s', BaBox r #))
  decodeStatusBa dir ba#

-- | Validate @boot-archive.jar@ against @boot-links-stored.jar@,
-- prune unreachable bindings/static definitions across the stored boot
-- links and user link manifests, and return a @STORED@ ZIP archive of
-- the pruned @.link.json@ entries (parsed in Haskell by
-- 'JarWriter.readZipEntriesRaw').
pruneStoredLinksZip :: ByteString -> FilePath -> ByteString -> IO ByteString
pruneStoredLinksZip (PS b1 o1 l1) storedPath (PS b3 o3 l3) = do
  let !(PS p2 _ l2) = encodeAsciiPath storedPath
  BaBox ba# <- IO (\s ->
    case hostPruneLinksBa# b1 o1 l1 p2 l2 b3 o3 l3 s of
      (# s', r #) -> (# s', BaBox r #))
  decodeStatusBa "pruneStoredLinksZip" ba#
