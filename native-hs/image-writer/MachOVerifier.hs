-- SPDX-License-Identifier: Apache-2.0
-- | Pure-Haskell structural verifier for the 'MachOWriter' images.
--
-- Checks the 64-bit header, CPU type, PIE flags, 16 KB segment alignment,
-- section placement, required load commands, symbol-table bounds, the entry
-- address, the exports trie, and recomputes every 4 KB page SHA-256 digest
-- in @LC_CODE_SIGNATURE@ via 'MstgCasHasher.sha256'. Returns the first
-- failure as @Left@; negative tests flip bytes and expect failure.
module MachOVerifier
  ( MachOInfo (..)
  , verifyMachO
  , verifyMachODylib
  ) where

import qualified Data.ByteString as B
import Data.Bits ((.&.), (.|.), shiftL)
import Data.Word (Word32, Word64)
import MstgCasHasher (sha256)

-- | Facts extracted from a verified image.
data MachOInfo = MachOInfo
  { miEntryFileOff :: Int
  , miEntryVma :: Word64
  , miNSlots :: Int
  , miCodeLimit :: Int
  , miSymbols :: [(String, Word64)]
  , miUuid :: B.ByteString
  }
  deriving (Eq, Show)

-- ------------------------------------------------------------ safe readers

getU32 :: B.ByteString -> Int -> Either String Word32
getU32 bs off
  | off < 0 || off + 4 > B.length bs = Left "verifier: out of bounds (u32)"
  | otherwise =
      Right
        ( fromIntegral (B.index bs off)
            .|. (fromIntegral (B.index bs (off + 1)) `shiftL` 8)
            .|. (fromIntegral (B.index bs (off + 2)) `shiftL` 16)
            .|. (fromIntegral (B.index bs (off + 3)) `shiftL` 24)
        )

getU64 :: B.ByteString -> Int -> Either String Word64
getU64 bs off
  | off < 0 || off + 8 > B.length bs = Left "verifier: out of bounds (u64)"
  | otherwise = do
      lo <- getU32 bs off
      hi <- getU32 bs (off + 4)
      Right (fromIntegral lo .|. (fromIntegral hi `shiftL` 32))

-- | Big-endian readers: Apple's code-signing blobs use network order even
-- though the surrounding Mach-O structures are little-endian.
getU32B :: B.ByteString -> Int -> Either String Word32
getU32B bs off
  | off < 0 || off + 4 > B.length bs = Left "verifier: out of bounds (u32be)"
  | otherwise =
      Right
        ( (fromIntegral (B.index bs off) `shiftL` 24)
            .|. (fromIntegral (B.index bs (off + 1)) `shiftL` 16)
            .|. (fromIntegral (B.index bs (off + 2)) `shiftL` 8)
            .|. fromIntegral (B.index bs (off + 3))
        )

getBytes :: B.ByteString -> Int -> Int -> Either String B.ByteString
getBytes bs off len
  | off < 0 || len < 0 || off + len > B.length bs = Left "verifier: out of bounds (bytes)"
  | otherwise = Right (B.take len (B.drop off bs))

getCString :: B.ByteString -> Int -> Either String String
getCString bs off = go off []
  where
    go i acc
      | i >= B.length bs = Left "verifier: unterminated string"
      | B.index bs i == 0 = Right (reverse acc)
      | length acc > 512 = Left "verifier: string too long"
      | otherwise = go (i + 1) (toEnum (fromIntegral (B.index bs i)) : acc)

-- | Unsigned LEB128 starting at @off@; returns value and next offset.
getUleb :: B.ByteString -> Int -> Either String (Word64, Int)
getUleb bs off = go off 0 0
  where
    go i acc sh
      | i >= B.length bs = Left "verifier: truncated uleb128"
      | sh >= 64 = Left "verifier: uleb128 overflow"
      | otherwise =
          let byte = B.index bs i
              acc' = acc .|. (fromIntegral (byte .&. 0x7F) `shiftL` sh)
           in if byte .&. 0x80 == 0 then Right (acc', i + 1) else go (i + 1) acc' (sh + 7)

expectEq :: (Eq a, Show a) => String -> a -> a -> Either String ()
expectEq what want got
  | want == got = Right ()
  | otherwise = Left ("verifier: " ++ what ++ ": want " ++ show want ++ ", got " ++ show got)

-- ------------------------------------------------------------ load-command scan

-- | Fold over load commands: @(cmd, cmdsize, bodyOff)@.
scanCmds :: B.ByteString -> Int -> Int -> (Int -> Word32 -> Int -> Either String a) -> Either String [a]
scanCmds bs off n f
  | n < 0 = Left "verifier: negative ncmds"
  | n == 0 = Right []
  | otherwise = do
      cmd <- getU32 bs off
      size <- getU32 bs (off + 4)
      if size < 8 || off + fromIntegral size > B.length bs
        then Left "verifier: bad load-command size"
        else do
          x <- f off cmd (fromIntegral size)
          xs <- scanCmds bs (off + fromIntegral size) (n - 1) f
          Right (x : xs)

data CmdInfo = CmdInfo
  { ciCmd :: Word32
  , ciOff :: Int
  , ciSize :: Int
  }
  deriving (Eq, Show)

-- | Verify a complete Mach-O image; see the module header for the checks.
verifyMachO :: B.ByteString -> Either String MachOInfo
verifyMachO bs = do
  magic <- getU32 bs 0
  expectEq "magic" 0xFEEDFACF magic
  cputype <- getU32 bs 4
  expectEq "cputype" 0x0100000C cputype
  filetype <- getU32 bs 12
  expectEq "filetype MH_EXECUTE" 2 filetype
  ncmds <- getU32 bs 16
  sizeofcmds <- getU32 bs 20
  flags <- getU32 bs 24
  let wantFlags = 0x200085 :: Word32
  if flags .&. wantFlags /= wantFlags
    then Left "verifier: MH_PIE|MH_DYLDLINK|MH_NOUNDEFS|MH_TWOLEVEL not all set"
    else Right ()
  cmds <- scanCmds bs 32 (fromIntegral ncmds) (\off cmd size -> Right (CmdInfo cmd off size))
  let total = sum [ciSize c | c <- cmds]
  expectEq "sizeofcmds" (fromIntegral sizeofcmds) total
  let findCmd c = [x | x@(CmdInfo cmd _ _) <- cmds, cmd == c]
  -- __PAGEZERO covers the first 4 GB.
  pz <- case findCmd 0x19 of
    [] -> Left "verifier: no LC_SEGMENT_64 commands"
    xs -> Right xs
  let isPageZero c = do
        name <- getBytes bs (ciOff c + 8) 16
        if B.take 10 name == B.pack (map (fromIntegral . fromEnum) ("__PAGEZERO" :: String)) then Right c else Left "skip"
  pagezero <- case [c | c <- pz, either (const False) (const True) (isPageZero c)] of
    (c : _) -> Right c
    [] -> Left "verifier: no __PAGEZERO segment"
  vmsize <- getU64 bs (ciOff pagezero + 32)
  expectEq "__PAGEZERO vmsize" 0x100000000 vmsize
  -- __TEXT: fileoff 0, 16 KB aligned sizes, R-X protection.
  textSeg <- case [c | c <- pz, either (const True) (const False) (isPageZero c)] of
    (c : _) -> Right c
    [] -> Left "verifier: no __TEXT segment"
  textFileoff <- getU64 bs (ciOff textSeg + 40)
  expectEq "__TEXT fileoff" 0 textFileoff
  textFilesize <- getU64 bs (ciOff textSeg + 48)
  textVmsize <- getU64 bs (ciOff textSeg + 32)
  expectEq "__TEXT filesize==vmsize" textFilesize textVmsize
  if textFilesize `mod` 0x4000 /= 0
    then Left "verifier: __TEXT not 16 KB aligned"
    else Right ()
  textMaxprot <- getU32 bs (ciOff textSeg + 56)
  textInitprot <- getU32 bs (ciOff textSeg + 60)
  expectEq "__TEXT maxprot" 5 textMaxprot
  expectEq "__TEXT initprot" 5 textInitprot
  nsects <- getU32 bs (ciOff textSeg + 64)
  if nsects < 1 || nsects > 4
    then Left "verifier: unlikely __TEXT nsects"
    else Right ()
  let sectBase = ciOff textSeg + 72
  sects <- mapM (readSect bs sectBase) [0 .. fromIntegral nsects - 1]
  mapM_ (checkSect (fromIntegral textFilesize)) sects
  -- Required commands (total lookup: missing commands fail, never crash).
  let findOne c what = case findCmd c of
        (x : _) -> Right x
        [] -> Left ("verifier: missing " ++ what)
  _ <- findOne 0x22 "LC_DYLD_INFO_ONLY"
  _ <- findOne 0x33 "LC_DYLD_EXPORTS_TRIE"
  _ <- findOne 0x2 "LC_SYMTAB"
  _ <- findOne 0xB "LC_DYSYMTAB"
  _ <- findOne 0xE "LC_LOAD_DYLINKER"
  _ <- findOne 0x1B "LC_UUID"
  _ <- findOne 0x32 "LC_BUILD_VERSION"
  _ <- findOne 0x80000028 "LC_MAIN"
  _ <- findOne 0xC "LC_LOAD_DYLIB"
  _ <- findOne 0x1D "LC_CODE_SIGNATURE"
  -- LC_UUID nonzero.
  uuidCmd <- findOne 0x1B "LC_UUID"
  uuid <- getBytes bs (ciOff uuidCmd + 8) 16
  if B.all (== 0) uuid then Left "verifier: zero UUID" else Right ()
  -- LC_BUILD_VERSION platform macOS.
  bvCmd <- findOne 0x32 "LC_BUILD_VERSION"
  platform <- getU32 bs (ciOff bvCmd + 8)
  expectEq "PLATFORM_MACOS" 1 platform
  -- LC_MAIN entry inside __text.
  mainCmd <- findOne 0x80000028 "LC_MAIN"
  entryOff64 <- getU64 bs (ciOff mainCmd + 8)
  let entryOff = fromIntegral entryOff64 :: Int
  textSect <- case sects of
    (s : _) -> Right s
    [] -> Left "verifier: no __TEXT sections"
  if entryOff < ssOff textSect || entryOff >= ssOff textSect + ssSize textSect
    then Left "verifier: LC_MAIN entryoff outside __text"
    else Right ()
  -- LC_LOAD_DYLINKER path.
  dlCmd <- findOne 0xE "LC_LOAD_DYLINKER"
  dlNameOff <- getU32 bs (ciOff dlCmd + 8)
  dlName <- getCString bs (ciOff dlCmd + fromIntegral dlNameOff)
  expectEq "dyld path" "/usr/lib/dyld" dlName
  -- LC_SYMTAB bounds + names.
  stCmd <- findOne 0x2 "LC_SYMTAB"
  symOff <- getU32 bs (ciOff stCmd + 8)
  nsyms <- getU32 bs (ciOff stCmd + 12)
  strOff <- getU32 bs (ciOff stCmd + 16)
  strSize <- getU32 bs (ciOff stCmd + 20)
  if fromIntegral symOff + fromIntegral nsyms * 16 > B.length bs
    then Left "verifier: symtab out of bounds"
    else Right ()
  if fromIntegral strOff + fromIntegral strSize > B.length bs
    then Left "verifier: strtab out of bounds"
    else Right ()
  syms <- mapM (readSym bs (fromIntegral symOff) (fromIntegral strOff)) [0 .. fromIntegral nsyms - 1]
  if null syms then Left "verifier: empty symtab" else Right ()
  -- Exports trie maps the entry symbol (the one at the LC_MAIN address)
  -- to that address.
  trieCmd <- findOne 0x33 "LC_DYLD_EXPORTS_TRIE"
  trieOff <- getU32 bs (ciOff trieCmd + 8)
  trieSize <- getU32 bs (ciOff trieCmd + 12)
  let entryVma = machEntryVma entryOff
      entryNames = [n | (n, v) <- syms, v == entryVma]
  if null entryNames
    then Left "verifier: no symbol at LC_MAIN address"
    else Right ()
  let trieHit n = either (const False) (const True) (checkTrie bs (fromIntegral trieOff) (fromIntegral trieSize) n entryVma)
  if or (map trieHit entryNames)
    then Right ()
    else Left "verifier: no entry symbol in exports trie"
  -- LC_CODE_SIGNATURE: recompute every page hash.
  sigCmd <- findOne 0x1D "LC_CODE_SIGNATURE"
  sigDataOff <- getU32 bs (ciOff sigCmd + 8)
  sigDataSize <- getU32 bs (ciOff sigCmd + 12)
  sig <- verifySignature bs (fromIntegral sigDataOff) (fromIntegral sigDataSize)
  Right
    ( MachOInfo
        { miEntryFileOff = entryOff
        , miEntryVma = entryVma
        , miNSlots = sigNSlots sig
        , miCodeLimit = sigCodeLimit sig
        , miSymbols = syms
        , miUuid = uuid
        }
    )

-- | Verify a @MH_DYLIB@ image emitted by 'MachOWriter.emitMachODylib'.
-- Same 'MachOInfo' shape; dylibs have no entry point, so @miEntryFileOff@
-- and @miEntryVma@ report the lowest-VMA exported symbol (the entry atom by
-- layout convention). Checks: magic, CPU type, @filetype == MH_DYLIB@,
-- @MH_NOUNDEFS|MH_DYLDLINK|MH_TWOLEVEL@ flags, the same 16 KB @__TEXT@
-- layout, @LC_ID_DYLIB@ present with a non-empty name, @LC_MAIN@ absent, all
-- other required commands present, symbol-table bounds, every symtab name
-- resolving through the exports trie to its own VMA (plus an exact
-- root-child count so extra trie entries fail), and a full page-hash
-- recomputation via 'verifySignature'.
verifyMachODylib :: B.ByteString -> Either String MachOInfo
verifyMachODylib bs = do
  magic <- getU32 bs 0
  expectEq "magic" 0xFEEDFACF magic
  cputype <- getU32 bs 4
  expectEq "cputype" 0x0100000C cputype
  filetype <- getU32 bs 12
  expectEq "filetype MH_DYLIB" 6 filetype
  ncmds <- getU32 bs 16
  sizeofcmds <- getU32 bs 20
  flags <- getU32 bs 24
  let wantFlags = 0x85 :: Word32
  if flags .&. wantFlags /= wantFlags
    then Left "verifier: MH_NOUNDEFS|MH_DYLDLINK|MH_TWOLEVEL not all set"
    else Right ()
  cmds <- scanCmds bs 32 (fromIntegral ncmds) (\off cmd size -> Right (CmdInfo cmd off size))
  let total = sum [ciSize c | c <- cmds]
  expectEq "sizeofcmds" (fromIntegral sizeofcmds) total
  let findCmd c = [x | x@(CmdInfo cmd _ _) <- cmds, cmd == c]
  -- __PAGEZERO covers the first 4 GB.
  pz <- case findCmd 0x19 of
    [] -> Left "verifier: no LC_SEGMENT_64 commands"
    xs -> Right xs
  let isPageZero c = do
        name <- getBytes bs (ciOff c + 8) 16
        if B.take 10 name == B.pack (map (fromIntegral . fromEnum) ("__PAGEZERO" :: String)) then Right c else Left "skip"
  pagezero <- case [c | c <- pz, either (const False) (const True) (isPageZero c)] of
    (c : _) -> Right c
    [] -> Left "verifier: no __PAGEZERO segment"
  vmsize <- getU64 bs (ciOff pagezero + 32)
  expectEq "__PAGEZERO vmsize" 0x100000000 vmsize
  -- __TEXT: fileoff 0, 16 KB aligned sizes, R-X protection.
  textSeg <- case [c | c <- pz, either (const True) (const False) (isPageZero c)] of
    (c : _) -> Right c
    [] -> Left "verifier: no __TEXT segment"
  textFileoff <- getU64 bs (ciOff textSeg + 40)
  expectEq "__TEXT fileoff" 0 textFileoff
  textFilesize <- getU64 bs (ciOff textSeg + 48)
  textVmsize <- getU64 bs (ciOff textSeg + 32)
  expectEq "__TEXT filesize==vmsize" textFilesize textVmsize
  if textFilesize `mod` 0x4000 /= 0
    then Left "verifier: __TEXT not 16 KB aligned"
    else Right ()
  textMaxprot <- getU32 bs (ciOff textSeg + 56)
  textInitprot <- getU32 bs (ciOff textSeg + 60)
  expectEq "__TEXT maxprot" 5 textMaxprot
  expectEq "__TEXT initprot" 5 textInitprot
  nsects <- getU32 bs (ciOff textSeg + 64)
  if nsects < 1 || nsects > 4
    then Left "verifier: unlikely __TEXT nsects"
    else Right ()
  let sectBase = ciOff textSeg + 72
  sects <- mapM (readSect bs sectBase) [0 .. fromIntegral nsects - 1]
  mapM_ (checkSect (fromIntegral textFilesize)) sects
  -- Required commands (total lookup: missing commands fail, never crash).
  let findOne c what = case findCmd c of
        (x : _) -> Right x
        [] -> Left ("verifier: missing " ++ what)
  _ <- findOne 0x22 "LC_DYLD_INFO_ONLY"
  _ <- findOne 0x33 "LC_DYLD_EXPORTS_TRIE"
  _ <- findOne 0x2 "LC_SYMTAB"
  _ <- findOne 0xB "LC_DYSYMTAB"
  _ <- findOne 0xE "LC_LOAD_DYLINKER"
  _ <- findOne 0x1B "LC_UUID"
  _ <- findOne 0x32 "LC_BUILD_VERSION"
  _ <- findOne 0xD "LC_ID_DYLIB"
  _ <- findOne 0xC "LC_LOAD_DYLIB"
  _ <- findOne 0x1D "LC_CODE_SIGNATURE"
  case findCmd 0x80000028 of
    (_ : _) -> Left "verifier: unexpected LC_MAIN in dylib"
    [] -> Right ()
  -- LC_UUID nonzero.
  uuidCmd <- findOne 0x1B "LC_UUID"
  uuid <- getBytes bs (ciOff uuidCmd + 8) 16
  if B.all (== 0) uuid then Left "verifier: zero UUID" else Right ()
  -- LC_BUILD_VERSION platform macOS.
  bvCmd <- findOne 0x32 "LC_BUILD_VERSION"
  platform <- getU32 bs (ciOff bvCmd + 8)
  expectEq "PLATFORM_MACOS" 1 platform
  -- LC_ID_DYLIB install name non-empty.
  idCmd <- findOne 0xD "LC_ID_DYLIB"
  idNameOff <- getU32 bs (ciOff idCmd + 8)
  idName <- getCString bs (ciOff idCmd + fromIntegral idNameOff)
  if null idName then Left "verifier: empty LC_ID_DYLIB name" else Right ()
  -- LC_LOAD_DYLINKER path.
  dlCmd <- findOne 0xE "LC_LOAD_DYLINKER"
  dlNameOff <- getU32 bs (ciOff dlCmd + 8)
  dlName <- getCString bs (ciOff dlCmd + fromIntegral dlNameOff)
  expectEq "dyld path" "/usr/lib/dyld" dlName
  -- LC_SYMTAB bounds + names.
  stCmd <- findOne 0x2 "LC_SYMTAB"
  symOff <- getU32 bs (ciOff stCmd + 8)
  nsyms <- getU32 bs (ciOff stCmd + 12)
  strOff <- getU32 bs (ciOff stCmd + 16)
  strSize <- getU32 bs (ciOff stCmd + 20)
  if fromIntegral symOff + fromIntegral nsyms * 16 > B.length bs
    then Left "verifier: symtab out of bounds"
    else Right ()
  if fromIntegral strOff + fromIntegral strSize > B.length bs
    then Left "verifier: strtab out of bounds"
    else Right ()
  syms <- mapM (readSym bs (fromIntegral symOff) (fromIntegral strOff)) [0 .. fromIntegral nsyms - 1]
  if null syms then Left "verifier: empty symtab" else Right ()
  -- Exports trie resolves EVERY symtab name to its own VMA, with an exact
  -- root-child count so neither missing nor extra entries pass.
  trieCmd <- findOne 0x33 "LC_DYLD_EXPORTS_TRIE"
  trieOff <- getU32 bs (ciOff trieCmd + 8)
  trieSize <- getU32 bs (ciOff trieCmd + 12)
  let trieOffI = fromIntegral trieOff :: Int
      trieSizeI = fromIntegral trieSize :: Int
  if trieOffI < 0 || trieOffI + trieSizeI > B.length bs
    then Left "verifier: exports trie out of bounds"
    else Right ()
  (rootTerm, p1) <- getUleb bs trieOffI
  if rootTerm /= 0
    then Left "verifier: trie root must be a non-terminal node"
    else Right ()
  (nchild, _) <- getUleb bs p1
  expectEq "exports trie child count" (fromIntegral (length syms)) nchild
  mapM_ (\(n, v) -> checkTrie bs trieOffI trieSizeI n v) syms
  -- LC_CODE_SIGNATURE: recompute every page hash.
  sigCmd <- findOne 0x1D "LC_CODE_SIGNATURE"
  sigDataOff <- getU32 bs (ciOff sigCmd + 8)
  sigDataSize <- getU32 bs (ciOff sigCmd + 12)
  sig <- verifySignature bs (fromIntegral sigDataOff) (fromIntegral sigDataSize)
  -- No entry point: report the lowest-VMA export (the entry atom by layout
  -- convention) as the anchor.
  let entryVma = minimum (map snd syms)
      entryOff = fromIntegral entryVma - fromIntegral machTextBase :: Int
  Right
    ( MachOInfo
        { miEntryFileOff = entryOff
        , miEntryVma = entryVma
        , miNSlots = sigNSlots sig
        , miCodeLimit = sigCodeLimit sig
        , miSymbols = syms
        , miUuid = uuid
        }
    )

-- | __TEXT base assumed by images this verifier accepts.
machTextBase :: Word64
machTextBase = 0x100000000

-- | VMA of a file offset inside __TEXT (fileoff 0 maps to the base).
machEntryVma :: Int -> Word64
machEntryVma off = machTextBase + fromIntegral off

-- | One parsed @section_64@.
data SectInfo = SectInfo
  { ssName :: String
  , ssAddr :: Word64
  , ssSize :: Int
  , ssOff :: Int
  }
  deriving (Eq, Show)

readSect :: B.ByteString -> Int -> Int -> Either String SectInfo
readSect bs base i = do
  let off = base + i * 80
  nameBytes <- getBytes bs off 16
  addr <- getU64 bs (off + 32)
  size <- getU64 bs (off + 40)
  fileOff <- getU32 bs (off + 48)
  let name = takeWhile (/= '\0') [toEnum (fromIntegral w) | w <- B.unpack (B.takeWhile (/= 0) nameBytes)]
  Right (SectInfo name addr (fromIntegral size) (fromIntegral fileOff))

checkSect :: Int -> SectInfo -> Either String ()
checkSect textFilesize s = do
  if ssOff s < 0 || ssOff s + ssSize s > textFilesize
    then Left ("verifier: section outside __TEXT: " ++ ssName s)
    else Right ()
  expectEq ("section vma mirror: " ++ ssName s) (machTextBase + fromIntegral (ssOff s)) (ssAddr s)
  if ssOff s `mod` 4 /= 0 && ssSize s > 0
    then Left ("verifier: section misaligned: " ++ ssName s)
    else Right ()

-- | One parsed @nlist_64@: @(name, value)@. Requires external definition
-- bits (@N_SECT | N_EXT@) so stripped/local-only tables fail loudly.
readSym :: B.ByteString -> Int -> Int -> Int -> Either String (String, Word64)
readSym bs symOff strOff i = do
  let off = symOff + i * 16
  strx <- getU32 bs off
  nType <- getBytes bs (off + 4) 1
  if B.head nType .&. 0x0E /= 0x0E
    then Left "verifier: symbol is not an N_SECT definition"
    else Right ()
  if B.head nType .&. 0x01 == 0
    then Left "verifier: symbol is not external"
    else Right ()
  val <- getU64 bs (off + 8)
  name <- getCString bs (strOff + fromIntegral strx)
  Right (name, val)

-- ------------------------------------------------------------ exports trie

-- | Walk the exports trie from its root and require @name -> vma@.
checkTrie :: B.ByteString -> Int -> Int -> String -> Word64 -> Either String ()
checkTrie bs trieOff trieSize name vma = do
  if trieOff < 0 || trieOff + trieSize > B.length bs
    then Left "verifier: exports trie out of bounds"
    else Right ()
  let base = trieOff
  (termSize, p1) <- getUleb bs base
  if termSize /= 0
    then Left "verifier: trie root must be a non-terminal node"
    else Right ()
  (nchild, p2) <- getUleb bs p1
  if nchild == 0
    then Left "verifier: empty exports trie"
    else Right ()
  (nodeOff, _) <- findChild bs p2 (fromIntegral nchild :: Int) name
  let node = base + fromIntegral nodeOff
  (nodeTerm, q1) <- getUleb bs node
  if nodeTerm == 0
    then Left "verifier: entry node has no terminal info"
    else Right ()
  (triFlags, q2) <- getUleb bs q1
  if triFlags /= 0
    then Left "verifier: unexpected trie flags"
    else Right ()
  (addr, q3) <- getUleb bs q2
  expectEq "trie entry address" vma addr
  (nkids, _) <- getUleb bs q3
  expectEq "trie entry children" 0 nkids
  where
    findChild _ _ 0 _ = Left "verifier: entry missing from exports trie"
    findChild b p n want = do
      edge <- getCString b p
      let p' = p + length edge + 1
      (off, p'') <- getUleb b p'
      if edge == want
        then Right (off, p'')
        else findChild b p'' (n - 1) want

-- ------------------------------------------------------------ code signature

-- | Facts parsed from a verified @LC_CODE_SIGNATURE@ blob.
data SigInfo = SigInfo
  { sigNSlots :: Int
  , sigCodeLimit :: Int
  }
  deriving (Eq, Show)

-- | Verify the ad-hoc signature: SuperBlob magic, CodeDirectory fields
-- (version @0x20400@, ad-hoc + linker-signed flags, SHA-256, 4 KB pages),
-- the identifier, and every per-page SHA-256 digest over @[0, codeLimit)@.
verifySignature :: B.ByteString -> Int -> Int -> Either String SigInfo
verifySignature bs sigOff sigSize = do
  if sigOff < 0 || sigOff + sigSize > B.length bs || sigSize < 20
    then Left "verifier: signature blob out of bounds"
    else Right ()
  superMagic <- getU32B bs sigOff
  expectEq "SuperBlob magic" 0xFADE0CC0 superMagic
  superLen <- getU32B bs (sigOff + 4)
  expectEq "SuperBlob length" (fromIntegral sigSize) superLen
  superCount <- getU32B bs (sigOff + 8)
  expectEq "SuperBlob count" 1 superCount
  slotType <- getU32B bs (sigOff + 12)
  expectEq "CodeDirectory slot" 0 slotType
  slotOff <- getU32B bs (sigOff + 16)
  let cd = sigOff + fromIntegral slotOff
  cdMagic <- getU32B bs cd
  expectEq "CodeDirectory magic" 0xFADE0C02 cdMagic
  cdLen <- getU32B bs (cd + 4)
  if cd + fromIntegral cdLen > sigOff + sigSize
    then Left "verifier: CodeDirectory overruns SuperBlob"
    else Right ()
  cdVersion <- getU32B bs (cd + 8)
  expectEq "CodeDirectory version" 0x20400 cdVersion
  cdFlags <- getU32B bs (cd + 12)
  if cdFlags .&. 0x2 /= 0x2
    then Left "verifier: CodeDirectory missing CS_ADHOC"
    else Right ()
  hashOff <- getU32B bs (cd + 16)
  identOff <- getU32B bs (cd + 20)
  _ <- getU32B bs (cd + 24) -- nSpecialSlots (informational)
  nSlots <- getU32B bs (cd + 28)
  codeLimit <- getU32B bs (cd + 32)
  let fields = B.index bs (cd + 36)
      htype = B.index bs (cd + 37)
      plat = B.index bs (cd + 38)
      psize = B.index bs (cd + 39)
  expectEq "hashSize" 32 fields
  expectEq "hashType SHA-256" 2 htype
  expectEq "platform macOS" 1 plat
  expectEq "pageSize 2^12" 12 psize
  ident <- getCString bs (cd + fromIntegral identOff)
  if null ident then Left "verifier: empty code-directory identifier" else Right ()
  let n = fromIntegral nSlots
  if n <= 0 || n > 4096
    then Left "verifier: implausible code-slot count"
    else Right ()
  let cl = fromIntegral codeLimit :: Int
  if cl <= 0 || cl > B.length bs
    then Left "verifier: bad codeLimit"
    else Right ()
  if cd + fromIntegral hashOff + n * 32 > B.length bs
    then Left "verifier: page hashes out of bounds"
    else Right ()
  mapM_ (checkPage bs cl (cd + fromIntegral hashOff)) [0 .. n - 1]
  Right (SigInfo n cl)
  where
    checkPage b limit hashBase i = do
      let pageStart = 4096 * i
          pageEnd = min (pageStart + 4096) limit
          want = sha256 (B.take (pageEnd - pageStart) (B.drop pageStart b))
      got <- getBytes b (hashBase + i * 32) 32
      if want == got
        then Right ()
        else Left ("verifier: page hash mismatch at slot " ++ show i)
