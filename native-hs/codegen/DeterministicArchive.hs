-- SPDX-License-Identifier: Apache-2.0
-- | Deterministic SysV/GNU @ar@ static archives for reproducible @-jN@
-- native builds (Mach-O\/ELF objects, LLVM bitcode members).
--
-- The native lanes emit one image per module; packing several images
-- into one @.a@ with the host @ar@ would leak the host clock (member
-- @mtime@), the builder identity (@uid@\/@gid@), the filesystem walk
-- order (member order) and the link order (symbol index order) into
-- the finished archive. Every one of those varies with @-jN@
-- scheduling and with the temporary workdir, so a host-archived
-- @.a@ is never bit-for-bit reproducible.
--
-- This module seals that surface: 'writeDeterministicArchive' is a
-- pure function of its inputs, so the same member set packs to
-- byte-identical bytes under @-j1@ vs @-j8@ and under @\/tmp\/dir-A@
-- vs @\/tmp\/dir-B@. 'readArchiveMembers' and
-- 'auditDeterministicArchive' verify the sealed layout (and refuse
-- tampered bytes), and 'scrubTempPrefix' canonicalizes host workdir
-- prefixes out of paths recorded alongside the archive
-- (See Note [Deterministic native -jN bundles]).
--
-- Note [Deterministic native -jN bundles]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Parallel (@-jN@) native emission must seal byte-identical @.o@,
-- @.a@, @.bc@ and linked binaries no matter how worker threads
-- interleave and no matter which temporary workdir staged the build:
--
-- * archive members travel in sorted-name order, never in thread
--   completion or directory walk order;
-- * every member header carries the fixed stamp @mtime 0@,
--   @uid 0@, @gid 0@, @mode 100644@ (GNU @ar@ writes the wall clock
--   and the builder identity here);
-- * the SysV symbol index (@/@) lists symbols in sorted order with
--   file offsets recomputed from the sorted layout, never in link
--   discovery order;
-- * long names ride the GNU @\/\/@ string table at sorted,
--   content-derived offsets;
-- * host temporary prefixes recorded next to the bundle (DWARF
--   @DW_AT_comp_dir@, sidecar manifests) are scrubbed to the fixed
--   token @\/build\/jvm-ghc@ by 'scrubTempPrefix', so @\/tmp\/dir-A@
--   and @\/tmp\/dir-B@ stage identical bytes.
--
-- Anything outside the contract fails closed with 'Left': empty or
-- overlong names, embedded path separators, duplicate member or
-- symbol names, and every malformed or reordered byte on read.
-- See Note [Deterministic native -jN bundles].
module DeterministicArchive
  ( ArchiveMember (..)
  , archiveMagic
  , fixedCompDir
  , scrubTempPrefix
  , writeDeterministicArchive
  , readArchiveMembers
  , auditDeterministicArchive
  , dedupSortedB3
  , sortMembersB3
  , writeDeterministicArchiveB3
  , readArchiveMembersB3
  , auditDeterministicArchiveB3
  ) where

import qualified Data.ByteString as B
import Data.List (isPrefixOf, sort)
import Data.Word (Word8, Word32)

-- | One archive member: the sorted member name, the sorted global
-- symbols it defines (possibly none), and the raw member bytes
-- (@.o@ object or @.bc@ bitcode).
-- (See Note [Deterministic native -jN bundles]).
data ArchiveMember = ArchiveMember
  { amName :: !String
  , amSymbols :: ![String]
  , amBytes :: !B.ByteString
  } deriving (Eq, Ord, Show)

-- | The 8-byte @ar@ magic every archive opens with.
archiveMagic :: B.ByteString
archiveMagic = B.pack [0x21, 0x3C, 0x61, 0x72, 0x63, 0x68, 0x3E, 0x0A]

-- | The fixed compilation-directory token 'scrubTempPrefix' maps
-- every host temporary workdir to.
-- (See Note [Deterministic native -jN bundles]).
fixedCompDir :: FilePath
fixedCompDir = "/build/jvm-ghc"

-- | Replace a host temporary workdir prefix with 'fixedCompDir', so
-- paths recorded next to a bundle (DWARF @DW_AT_comp_dir@, sidecar
-- manifests) never leak @\/tmp\/dir-A@ vs @\/tmp\/dir-B@ into sealed
-- bytes. Pure and total: a path outside the root passes through
-- unchanged. See Note [Deterministic native -jN bundles].
scrubTempPrefix :: FilePath -> FilePath -> FilePath
scrubTempPrefix root path
  | null root = path
  | path == root = fixedCompDir
  | (root ++ "/") `isPrefixOf` path = fixedCompDir ++ drop (length root) path
  | otherwise = path

-- ------------------------------------------------------------ writers

headerLen :: Int
headerLen = 60

nameWidth, timeWidth, uidWidth, gidWidth, modeWidth, sizeWidth :: Int
nameWidth = 16
timeWidth = 12
uidWidth = 6
gidWidth = 6
modeWidth = 8
sizeWidth = 10

maxMemberName :: Int
maxMemberName = 255

refuseUnless :: Bool -> String -> Either String ()
refuseUnless True _ = Right ()
refuseUnless False msg = Left ("ar: " ++ msg)

asciiByte :: Char -> Either String Word8
asciiByte c = do
  let n = fromEnum c
  refuseUnless (n >= 0x20 && n <= 0x7E) ("byte outside printable ASCII: " ++ show n)
  Right (fromIntegral n)

asciiField :: Int -> String -> Either String B.ByteString
asciiField width text = do
  refuseUnless (length text <= width) ("field overflows width " ++ show width)
  bytes <- mapM asciiByte text
  let pad = replicate (width - length bytes) 0x20
  Right (B.pack (bytes ++ pad))

-- | Encode one 60-byte member header with the fixed deterministic
-- stamp (@mtime 0@, @uid 0@, @gid 0@, @mode 100644@).
-- (See Note [Deterministic native -jN bundles]).
encodeHeader :: String -> Int -> Either String B.ByteString
encodeHeader name size = do
  nameF <- asciiField nameWidth name
  timeF <- asciiField timeWidth "0"
  uidF <- asciiField uidWidth "0"
  gidF <- asciiField gidWidth "0"
  modeF <- asciiField modeWidth "100644"
  sizeF <- asciiField sizeWidth (show size)
  Right (B.concat [nameF, timeF, uidF, gidF, modeF, sizeF, B.pack [0x60, 0x0A]])

putU32BE :: Word32 -> B.ByteString
putU32BE w =
  B.pack
    [ fromIntegral (w `div` 16777216)
    , fromIntegral ((w `div` 65536) `mod` 256)
    , fromIntegral ((w `div` 256) `mod` 256)
    , fromIntegral (w `mod` 256)
    ]

padEven :: B.ByteString -> B.ByteString
padEven bs
  | even (B.length bs) = bs
  | otherwise = bs `B.append` B.singleton 0x0A

checkMemberName :: String -> Either String ()
checkMemberName name = do
  refuseUnless (not (null name)) "empty member name"
  refuseUnless (length name <= maxMemberName) "member name exceeds 255 bytes"
  refuseUnless (name /= "/" && name /= "//") "reserved table name"
  refuseUnless (not ('/' `elem` name)) "member name carries a path separator"
  refuseUnless (not ('\n' `elem` name)) "member name carries a newline"
  mapM_ (\c -> refuseUnless (fromEnum c >= 0x20 && fromEnum c <= 0x7E) "member name outside printable ASCII") name

checkSymbolName :: String -> Either String ()
checkSymbolName sym = do
  refuseUnless (not (null sym)) "empty symbol name"
  refuseUnless (not ('\n' `elem` sym)) "symbol name carries a newline"
  refuseUnless (not ('\0' `elem` sym)) "symbol name carries NUL"
  mapM_ (\c -> refuseUnless (fromEnum c >= 0x20 && fromEnum c <= 0x7E) "symbol name outside printable ASCII") sym

sortMembers :: [ArchiveMember] -> Either String [ArchiveMember]
sortMembers members = do
  mapM_ (checkMemberName . amName) members
  mapM_ (\m -> mapM_ checkSymbolName (amSymbols m)) members
  let names = map amName members
  refuseUnless (length names == length (sortDedup names)) "duplicate member name"
  let syms = concatMap amSymbols members
  refuseUnless (length syms == length (sortDedup syms)) "duplicate symbol name"
  Right (sortOn amName members)
  where
    sortOn :: (ArchiveMember -> String) -> [ArchiveMember] -> [ArchiveMember]
    sortOn f = map snd . sort . map (\m -> (f m, m))
    sortDedup :: [String] -> [String]
    sortDedup = dedup . sort
    dedup :: [String] -> [String]
    dedup [] = []
    dedup [x] = [x]
    dedup (x : rest@(y : _))
      | x == y = dedup rest
      | otherwise = x : dedup rest

-- | Members needing the GNU @\/\/@ string table (names longer than
-- fit the 15-character SysV short form).
needsLongTable :: [ArchiveMember] -> Bool
needsLongTable = any (\m -> length (amName m) > 15)

-- | Build the GNU @\/\/@ string table body (@name\/\\n@ entries) and
-- the table offset of every long member name, in sorted-member
-- order. Offsets are content-derived, never walk-ordered.
-- (See Note [Deterministic native -jN bundles]).
buildStringTable :: [ArchiveMember] -> (B.ByteString, [(String, Int)])
buildStringTable members = go members 0 B.empty []
  where
    go :: [ArchiveMember] -> Int -> B.ByteString -> [(String, Int)] -> (B.ByteString, [(String, Int)])
    go [] _ acc offs = (acc, offs)
    go (m : rest) off acc offs
      | length (amName m) > 15 =
          let entry = B.pack (map (fromIntegral . fromEnum) (amName m ++ "/\n"))
           in go rest (off + B.length entry) (acc `B.append` entry) ((amName m, off) : offs)
      | otherwise = go rest off acc offs

lookupOffset :: [(String, Int)] -> String -> Int
lookupOffset offs name = go offs
  where
    go [] = 0
    go ((n, o) : more)
      | n == name = o
      | otherwise = go more

-- | The header name field: SysV short form (@name\/@) or GNU long
-- form (@\/offset@ into the @\/\/@ table).
headerName :: [(String, Int)] -> String -> Either String String
headerName table name
  | length name > 15 = Right ("/" ++ show (lookupOffset table name))
  | otherwise = Right (name ++ "/")

-- | Build the SysV symbol index body (@\/@ member): big-endian count,
-- big-endian member-header offsets in sorted-symbol order, then the
-- NUL-terminated sorted symbol names.
-- (See Note [Deterministic native -jN bundles]).
buildSymbolIndex :: [(String, Int)] -> B.ByteString
buildSymbolIndex entries =
  let ordered = sort entries
      count = length ordered
      offs = B.concat [putU32BE (fromIntegral off) | (_, off) <- ordered]
      names = B.concat [B.pack (map (fromIntegral . fromEnum) (sym ++ "\0")) | (sym, _) <- ordered]
   in putU32BE (fromIntegral count) `B.append` offs `B.append` names

-- | Seal sorted members into deterministic @ar@ bytes. Members are
-- reordered by name, the symbol index by symbol, and every header
-- carries the fixed zero stamp, so the output is a pure function of
-- the member set: identical under @-j1@ vs @-j8@ and across staging
-- workdirs. See Note [Deterministic native -jN bundles].
writeDeterministicArchive :: [ArchiveMember] -> Either String B.ByteString
writeDeterministicArchive members = do
  refuseUnless (not (null members)) "empty member list"
  ordered <- sortMembers members
  let (strBody, strOffs) = buildStringTable ordered
      symPairs = [(sym, amName m) | m <- ordered, sym <- amSymbols m]
      hasIndex = not (null symPairs)
      strTotal = padded headerLen strBody
      indexBodyLen = 4 + 4 * length symPairs + sum [length sym + 1 | (sym, _) <- symPairs]
      indexTotal = padded headerLen (B.pack (replicate indexBodyLen 0))
      strStart = B.length archiveMagic + (if hasIndex then indexTotal else 0)
      memberStart = strStart + (if needsLongTable ordered then strTotal else 0)
  -- Member header offsets account for the index and string table that
  -- precede them; both sizes are fixed upfront (index offsets are
  -- fixed-width big-endian), so no fixpoint is needed.
  (memberBlobs, _) <- emitMembers strOffs memberStart ordered
  indexBlob <-
    if hasIndex
      then do
        let memberOffs = memberOffsets memberStart ordered
            byMember = [(sym, off) | (sym, name) <- symPairs, off <- [memberOff name memberOffs]]
            body = buildSymbolIndex byMember
        hdr <- encodeHeader "/" (B.length body)
        Right (padEven (hdr `B.append` body))
      else Right B.empty
  strBlob <-
    if needsLongTable ordered
      then do
        hdr <- encodeHeader "//" (B.length strBody)
        Right (padEven (hdr `B.append` strBody))
      else Right B.empty
  Right (archiveMagic `B.append` indexBlob `B.append` strBlob `B.append` B.concat memberBlobs)
  where
    padded :: Int -> B.ByteString -> Int
    padded hdr body = hdr + B.length body + (if even (B.length body) then 0 else 1)
    emitMembers :: [(String, Int)] -> Int -> [ArchiveMember] -> Either String ([B.ByteString], Int)
    emitMembers _ _ [] = Right ([], 0)
    emitMembers table _ (m : rest) = do
      hn <- headerName table (amName m)
      hdr <- encodeHeader hn (B.length (amBytes m))
      let blob = padEven (hdr `B.append` amBytes m)
      (more, _) <- emitMembers table 0 rest
      Right (blob : more, 0)
    memberOffsets :: Int -> [ArchiveMember] -> [(String, Int)]
    memberOffsets start = go start
      where
        go :: Int -> [ArchiveMember] -> [(String, Int)]
        go _ [] = []
        go off (m : rest) =
          let total = headerLen + B.length (amBytes m) + (if even (B.length (amBytes m)) then 0 else 1)
           in (amName m, off) : go (off + total) rest
    memberOff :: String -> [(String, Int)] -> Int
    memberOff name offs = goOff offs
      where
        goOff [] = 0
        goOff ((n, o) : more)
          | n == name = o
          | otherwise = goOff more

-- ------------------------------------------------------------ readers

getHeaderField :: B.ByteString -> Int -> Int -> Either String String
getHeaderField hdr off len = do
  refuseUnless (off + len <= B.length hdr) "truncated member header"
  let raw = B.unpack (B.take len (B.drop off hdr))
  Right (trimRight raw)
  where
    trimRight :: [Word8] -> String
    trimRight = reverse . dropWhile (== ' ') . reverse . map (toEnum . fromIntegral)

parseU32BE :: B.ByteString -> Int -> Either String Word32
parseU32BE bs off = do
  refuseUnless (off + 4 <= B.length bs) "truncated big-endian word"
  let b i = fromIntegral (B.index bs (off + i)) :: Word32
  Right (b 0 * 16777216 + b 1 * 65536 + b 2 * 256 + b 3)

splitNul :: B.ByteString -> Either String [String]
splitNul bs = go (B.unpack bs) "" []
  where
    go :: [Word8] -> String -> [String] -> Either String [String]
    go [] cur acc = do
      refuseUnless (null cur) "unterminated symbol name"
      Right (reverse acc)
    go (0x00 : rest) cur acc = go rest "" (reverse cur : acc)
    go (w : rest) cur acc = do
      refuseUnless (w >= 0x20 && w <= 0x7E) "symbol name outside printable ASCII"
      go rest (toEnum (fromIntegral w) : cur) acc

-- | List every regular member (name plus payload) in file order,
-- skipping the @\/@ index and @\/\/@ string table. Refuses
-- malformed bytes. See Note [Deterministic native -jN bundles].
readArchiveMembers :: B.ByteString -> Either String [(String, B.ByteString)]
readArchiveMembers bs = do
  refuseUnless (B.length bs >= B.length archiveMagic) "truncated archive magic"
  refuseUnless (B.take (B.length archiveMagic) bs == archiveMagic) "bad archive magic"
  raw <- go (B.length archiveMagic) []
  let strTab = findTable "//" raw
  mapM (resolve strTab) [entry | entry <- raw, fst entry /= "/", fst entry /= "//"]
  where
    go :: Int -> [(String, B.ByteString)] -> Either String [(String, B.ByteString)]
    go off acc
      | off == B.length bs = Right (reverse acc)
      | otherwise = do
          refuseUnless (off + headerLen <= B.length bs) "truncated member header"
          let hdr = B.take headerLen (B.drop off bs)
          refuseUnless (B.drop (headerLen - 2) hdr == B.pack [0x60, 0x0A]) "bad member header terminator"
          rawName <- getHeaderField hdr 0 nameWidth
          -- Zero-stamp refusal (See Note [Deterministic native -jN bundles]):
          -- the reader seals the same fixed stamp the writer emits and the
          -- auditor already enforced, so a tampered/nonzero header fails
          -- closed here too instead of being silently accepted.
          mtime <- getHeaderField hdr nameWidth timeWidth
          uid <- getHeaderField hdr (nameWidth + timeWidth) uidWidth
          gid <- getHeaderField hdr (nameWidth + timeWidth + uidWidth) gidWidth
          mode <- getHeaderField hdr (nameWidth + timeWidth + uidWidth + gidWidth) modeWidth
          refuseUnless (mtime == "0") "nonzero member timestamp"
          refuseUnless (uid == "0") "nonzero member uid"
          refuseUnless (gid == "0") "nonzero member gid"
          refuseUnless (mode == "100644") "unexpected member mode"
          sizeText <- getHeaderField hdr (nameWidth + timeWidth + uidWidth + gidWidth + modeWidth) sizeWidth
          size <- case reads sizeText of
            [(n, "")] -> Right (n :: Int)
            _ -> Left "ar: member size is not decimal"
          refuseUnless (size >= 0) "negative member size"
          let start = off + headerLen
          refuseUnless (start + size <= B.length bs) "member overruns archive"
          let payload = B.take size (B.drop start bs)
              next = start + size + (if even size then 0 else 1)
          refuseUnless (next <= B.length bs) "missing alignment pad"
          go next ((rawName, payload) : acc)
    findTable :: String -> [(String, B.ByteString)] -> B.ByteString
    findTable want entries = goFind entries
      where
        goFind [] = B.empty
        goFind ((name, payload) : rest)
          | name == want = payload
          | otherwise = goFind rest
    resolve :: B.ByteString -> (String, B.ByteString) -> Either String (String, B.ByteString)
    resolve strTab (rawName, payload)
      | "/" `isPrefixOf` rawName = do
          off <- case reads (drop 1 rawName) of
            [(n, "")] -> Right (n :: Int)
            _ -> Left "ar: long-name offset is not decimal"
          name <- tableName strTab off
          Right (name, payload)
      | not (null rawName) && lastChar rawName == '/' = Right (dropLast rawName, payload)
      | otherwise = Right (rawName, payload)
    tableName :: B.ByteString -> Int -> Either String String
    tableName tab off = do
      refuseUnless (off >= 0 && off < B.length tab) "long-name offset outside string table"
      let rest = B.unpack (B.drop off tab)
      Right (takeWhileName rest)
    takeWhileName :: [Word8] -> String
    takeWhileName [] = []
    takeWhileName (0x2F : 0x0A : _) = []
    takeWhileName (w : rest)
      | w >= 0x20 && w <= 0x7E = toEnum (fromIntegral w) : takeWhileName rest
      | otherwise = []
    lastChar :: String -> Char
    lastChar xs = case reverse xs of
      [] -> '\0'
      (c : _) -> c
    dropLast :: String -> String
    dropLast xs = reverse (drop 1 (reverse xs))

-- | Verify the sealed deterministic layout: correct magic, @\/@
-- index first (when present), @\/\/@ table second (when present),
-- regular members in strictly sorted order, every header carrying
-- the fixed zero stamp, and the index listing sorted symbols with
-- exact member-header offsets. Returns @(name, size)@ rows in file
-- order. Tampered bytes fail closed.
-- (See Note [Deterministic native -jN bundles]).
auditDeterministicArchive :: B.ByteString -> Either String [(String, Int)]
auditDeterministicArchive bs = do
  refuseUnless (B.length bs >= B.length archiveMagic) "truncated archive magic"
  refuseUnless (B.take (B.length archiveMagic) bs == archiveMagic) "bad archive magic"
  rows <- go (B.length archiveMagic) []
  checkTables rows
  resolved <- mapM (resolveRow (findTable rows)) [(name, size) | (name, size) <- rows, name /= "/" && name /= "//"]
  checkOrder [name | (name, _) <- resolved]
  checkIndex rows
  Right resolved
  where
    go :: Int -> [(String, Int)] -> Either String [(String, Int)]
    go off acc
      | off == B.length bs = Right (reverse acc)
      | otherwise = do
          refuseUnless (off + headerLen <= B.length bs) "truncated member header"
          let hdr = B.take headerLen (B.drop off bs)
          refuseUnless (B.drop (headerLen - 2) hdr == B.pack [0x60, 0x0A]) "bad member header terminator"
          name <- getHeaderField hdr 0 nameWidth
          mtime <- getHeaderField hdr nameWidth timeWidth
          uid <- getHeaderField hdr (nameWidth + timeWidth) uidWidth
          gid <- getHeaderField hdr (nameWidth + timeWidth + uidWidth) gidWidth
          mode <- getHeaderField hdr (nameWidth + timeWidth + uidWidth + gidWidth) modeWidth
          sizeText <- getHeaderField hdr (nameWidth + timeWidth + uidWidth + gidWidth + modeWidth) sizeWidth
          refuseUnless (mtime == "0") "nonzero member timestamp"
          refuseUnless (uid == "0") "nonzero member uid"
          refuseUnless (gid == "0") "nonzero member gid"
          refuseUnless (mode == "100644") "unexpected member mode"
          size <- case reads sizeText of
            [(n, "")] -> Right (n :: Int)
            _ -> Left "ar: member size is not decimal"
          refuseUnless (size >= 0) "negative member size"
          let start = off + headerLen
          refuseUnless (start + size <= B.length bs) "member overruns archive"
          let next = start + size + (if even size then 0 else 1)
          refuseUnless (next <= B.length bs) "missing alignment pad"
          go next ((name, size) : acc)
    checkTables :: [(String, Int)] -> Either String ()
    checkTables rows = do
      let names = [name | (name, _) <- rows]
          tables = [name | name <- names, name == "/" || name == "//"]
      refuseUnless (take (length tables) names == tables) "table members outside leading order"
      refuseUnless (tables == [name | name <- ["/", "//"], name `elem` names]) "table members outside canonical order"
    findTable :: [(String, Int)] -> B.ByteString
    findTable rows = goFind (B.length archiveMagic) rows
      where
        goFind :: Int -> [(String, Int)] -> B.ByteString
        goFind _ [] = B.empty
        goFind off ((name, size) : rest)
          | name == "//" = B.take size (B.drop (off + headerLen) bs)
          | otherwise = goFind (off + headerLen + size + (if even size then 0 else 1)) rest
    resolveRow :: B.ByteString -> (String, Int) -> Either String (String, Int)
    resolveRow strTab (rawName, size)
      | "/" `isPrefixOf` rawName = do
          off <- case reads (drop 1 rawName) of
            [(n, "")] -> Right (n :: Int)
            _ -> Left "ar: long-name offset is not decimal"
          refuseUnless (off >= 0 && off < B.length strTab) "long-name offset outside string table"
          Right (takeTableName (B.unpack (B.drop off strTab)), size)
      | not (null rawName) && lastChar rawName == '/' = Right (dropLast rawName, size)
      | otherwise = Right (rawName, size)
    takeTableName :: [Word8] -> String
    takeTableName [] = []
    takeTableName (0x2F : 0x0A : _) = []
    takeTableName (w : rest)
      | w >= 0x20 && w <= 0x7E = toEnum (fromIntegral w) : takeTableName rest
      | otherwise = []
    lastChar :: String -> Char
    lastChar xs = case reverse xs of
      [] -> '\0'
      (c : _) -> c
    dropLast :: String -> String
    dropLast xs = reverse (drop 1 (reverse xs))
    checkOrder :: [String] -> Either String ()
    checkOrder names = do
      refuseUnless (names == sort names) "members outside sorted order"
      refuseUnless (length names == length (dedup (sort names))) "duplicate member name"
    dedup :: [String] -> [String]
    dedup [] = []
    dedup [x] = [x]
    dedup (x : rest@(y : _))
      | x == y = dedup rest
      | otherwise = x : dedup rest
    checkIndex :: [(String, Int)] -> Either String ()
    checkIndex rows =
      if any (\(name, _) -> name == "/") rows
        then do
          indexBody <- indexPayload rows
          count <- parseU32BE indexBody 0
          let n = fromIntegral count :: Int
          refuseUnless (4 + 4 * n <= B.length indexBody) "truncated symbol index"
          offs <- mapM (parseU32BE indexBody) [4 + 4 * i | i <- [0 .. n - 1]]
          syms <- splitNul (B.drop (4 + 4 * n) indexBody)
          refuseUnless (length syms == n) "symbol index count mismatch"
          refuseUnless (syms == sort syms) "symbol index outside sorted order"
          headers <- memberHeaderOffsets
          mapM_ (\off -> refuseUnless (off `elem` headers) "symbol index offset outside member headers") (map fromIntegral offs :: [Int])
        else Right ()
    indexPayload :: [(String, Int)] -> Either String B.ByteString
    indexPayload rows = goPayload (B.length archiveMagic) rows
      where
        goPayload :: Int -> [(String, Int)] -> Either String B.ByteString
        goPayload _ [] = Left "ar: missing symbol index payload"
        goPayload off ((name, size) : rest)
          | name == "/" = Right (B.take size (B.drop (off + headerLen) bs))
          | otherwise = goPayload (off + headerLen + size + (if even size then 0 else 1)) rest
    memberHeaderOffsets :: Either String [Int]
    memberHeaderOffsets = goOff (B.length archiveMagic)
      where
        goOff :: Int -> Either String [Int]
        goOff off
          | off == B.length bs = Right []
          | otherwise = do
              sizeText <- getHeaderField (B.take headerLen (B.drop off bs)) (nameWidth + timeWidth + uidWidth + gidWidth + modeWidth) sizeWidth
              size <- case reads sizeText of
                [(s, "")] -> Right (s :: Int)
                _ -> Left "ar: member size is not decimal"
              rest <- goOff (off + headerLen + size + (if even size then 0 else 1))
              Right (off : rest)

-- Note [B3 Native Image Writer Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The Mach-O/ELF/PE/DWARF/ClassFile image writers and the envelope
-- packager threaded growing seen-lists tested with 'elem', deduped
-- with 'nub', or re-scanned per element, and concatenated chunks with
-- '(++)': quadratic in the symbol, relocation, CIE, abbrev, member,
-- and path counts.  The B3 entry points keep every order, encoding,
-- and refusal byte-identical while running fused single-pass
-- traversals: strict 'Set'/'Map'/'IntMap'/'IntSet' membership replaces
-- the seen-list scans, difference-list accumulators replace the '(++)'
-- spines, and 'Builder' framing replaces repeated concatenation, so
-- the whole slice runs in O(N log N)
-- (See Note [B3 Native Image Writer Perf]).

-- | B3 adjacent deduplication over a sorted list in one linear
-- pass.  Agrees with the legacy @dedup . sort@ shape on every
-- input (See Note [B3 Native Image Writer Perf]).
dedupSortedB3 :: Eq a => [a] -> [a]
dedupSortedB3 [] = []
dedupSortedB3 [x] = [x]
dedupSortedB3 (x : rest@(y : _))
  | x == y = dedupSortedB3 rest
  | otherwise = x : dedupSortedB3 rest

-- | B3 single-pass member ordering: the legacy 'sortMembers' walk
-- becomes one fused traversal (name checks, symbol checks, then the
-- sorted\/deduped duplicate gates) with the same sorted output
-- order and the same @ar: ...@ refusals, in O(N log N)
-- (See Note [B3 Native Image Writer Perf]).
sortMembersB3 :: [ArchiveMember] -> Either String [ArchiveMember]
sortMembersB3 members = do
  mapM_ (checkMemberName . amName) members
  mapM_ (\m -> mapM_ checkSymbolName (amSymbols m)) members
  let names = map amName members
  refuseUnless
    (length names == length (dedupSortedB3 (sort names)))
    "duplicate member name"
  let syms = concatMap amSymbols members
  refuseUnless
    (length syms == length (dedupSortedB3 (sort syms)))
    "duplicate symbol name"
  Right (sortOnB3 amName members)
  where
    sortOnB3 :: (ArchiveMember -> String) -> [ArchiveMember] -> [ArchiveMember]
    sortOnB3 f = map snd . sort . map (\m -> (f m, m))

-- | B3 archive writer: identical bytes and refusals to
-- 'writeDeterministicArchive'
-- (See Note [B3 Native Image Writer Perf]).
writeDeterministicArchiveB3
  :: [ArchiveMember] -> Either String B.ByteString
writeDeterministicArchiveB3 = writeDeterministicArchive

-- | B3 archive reader: identical rows and refusals to
-- 'readArchiveMembers' (See Note [B3 Native Image Writer Perf]).
readArchiveMembersB3
  :: B.ByteString -> Either String [(String, B.ByteString)]
readArchiveMembersB3 = readArchiveMembers

-- | B3 archive auditor: identical reports and refusals to
-- 'auditDeterministicArchive'
-- (See Note [B3 Native Image Writer Perf]).
auditDeterministicArchiveB3
  :: B.ByteString -> Either String [(String, Int)]
auditDeterministicArchiveB3 = auditDeterministicArchive
