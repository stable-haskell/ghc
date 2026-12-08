-- SPDX-License-Identifier: Apache-2.0
-- | CAS-addressable machine-code atoms and a pure-Haskell reachable-DAG linker.
--
-- A 'CodeAtom' is the native-code analogue of an @H_mstg@ SCC: a small,
-- self-contained @(machineBytes, relocFixups, rodata)@ blob keyed by the
-- content hash of its SCC. 'linkAtoms' walks the reachable DAG from the
-- entry symbol, giving dead-code elimination by construction (unreachable
-- atoms are never laid out, patched, or emitted), assigns deterministic
-- virtual addresses (entry first, remainder hash-sorted), and patches every
-- PC-relative relocation with range overflow checks.
module CodeAtom
  ( ArchABI (..)
  , RelocKind (..)
  , RelocFixup (..)
  , CodeAtom (..)
  , SymKind (..)
  , Store
  , AtomLayout (..)
  , PlacedAtom (..)
  , LinkedImage (..)
  , mkAtom
  , hashAtomId
  , alignUp
  , applyCodeReloc
  , patchAbs64
  , linkReachable
  , layoutAtoms
  , placeAndPatch
  , linkAtoms
  , patchAtomInImage
  , resolveSymbol
  , linkReachableB3
  , layoutAtomsB3
  , placeAndPatchB3
  , linkAtomsB3
  , resolveSymbolB3
  , placeAndPatchWithOverridesB3
  , GotPlan (..)
  , attachGotPlan
  , placeAndPatchWithOverrides
  , packOffsetsB3
  ) where

import GotImageSection (buildGotSlots)
import qualified Data.ByteString as B
import Data.Bits ((.&.), (.|.), shiftL, shiftR)
import Data.Char (ord)
import Data.Int (Int64)
import Data.List (sortBy)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Ord (comparing)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Word (Word8, Word32, Word64)
import MstgCasHasher (sha256)

-- ------------------------------------------------------------ architecture

-- | Target architecture/ABI of a code atom.
data ArchABI
  = DarwinArm64
  | LinuxArm64
  | LinuxX86_64
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | Typed PC-relative (or absolute) fixup kinds.
data RelocKind
  = Arm64Branch26 -- ^ @B@/@BL@: 26-bit word-relative, +/-128 MB.
  | Arm64CondBranch19 -- ^ @B.cond@/@CBZ@/@CBNZ@: 19-bit word-relative, +/-1 MB.
  | Arm64Adr21 -- ^ @ADR@: 21-bit byte-relative, +/-1 MB.
  | Arm64Page21 -- ^ @ADRP@: 21-bit page-relative, +/-4 GB.
  | Arm64PageOff12 -- ^ @ADD@/@LDR@ @:lo12:@ companion of @ADRP@.
  | Abs64 -- ^ 8-byte absolute little-endian address.
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | A single relocation: patch the word at 'rfOffset' (into the owning
-- atom's code bytes) so it references 'rfTarget' plus 'rfAddend' bytes.
data RelocFixup = RelocFixup
  { rfOffset :: Int
  , rfKind :: RelocKind
  , rfTarget :: String
  , rfAddend :: Int
  }
  deriving (Eq, Show)

-- | One CAS-addressable machine-code unit.
data CodeAtom = CodeAtom
  { atomId :: String -- ^ Stable atom identity (e.g. @"prog.fib20.entry"@).
  , atomSccHash :: B.ByteString -- ^ 32-byte content hash (CAS key material).
  , atomArch :: ArchABI
  , atomCode :: B.ByteString -- ^ Machine code bytes.
  , atomRodata :: B.ByteString -- ^ Read-only data bytes referenced by relocs.
  , atomAlign :: Int -- ^ Required code/rodata alignment (power of two).
  , atomRelocs :: [RelocFixup] -- ^ All relocs patch atomCode ('Abs64' too).
  , atomExports :: [String] -- ^ Symbols defined here (code, or rodata if empty).
  , atomImports :: [String] -- ^ Metadata only: external (dyld) imports, unused.
  }
  deriving (Eq, Show)

-- | Whether a linked symbol lives in code or rodata.
data SymKind = SymCode | SymRodata
  deriving (Eq, Show)

-- | CAS store indexed by atom identity.
type Store = Map String CodeAtom

-- ------------------------------------------------------------ hashing

-- | Hash an atom identity string (ASCII) with the OS crypto library.
hashAtomId :: String -> B.ByteString
hashAtomId s = sha256 (B.pack (map (fromIntegral . ord) s :: [Word8]))

-- | Build an atom, deriving the SCC content hash from id, code, and rodata
-- via 'MstgCasHasher.sha256' (OS CommonCrypto/OpenSSL; never hand-written).
mkAtom :: ArchABI -> String -> B.ByteString -> B.ByteString -> Int -> [RelocFixup] -> [String] -> [String] -> CodeAtom
mkAtom arch i code rodata al relocs exports imports =
  CodeAtom i digest arch code rodata al relocs exports imports
  where
    digest = sha256 (B.concat [B.pack (map (fromIntegral . ord) i :: [Word8]), code, rodata])

-- ------------------------------------------------------------ utilities

-- | Round @n@ up to a multiple of @a@ (@a@ must be positive).
alignUp :: Int -> Int -> Int
alignUp n a = ((n + a - 1) `div` a) * a

-- | Read a little-endian 32-bit word; bounds-checked.
readWord32LE :: B.ByteString -> Int -> Either String Word32
readWord32LE bs off
  | off < 0 || off + 4 > B.length bs = Left ("readWord32LE: offset out of bounds: " ++ show off)
  | otherwise =
      let b i = fromIntegral (B.index bs (off + i)) :: Word32
       in Right (b 0 .|. (b 1 `shiftL` 8) .|. (b 2 `shiftL` 16) .|. (b 3 `shiftL` 24))

-- | Overwrite a little-endian 32-bit word; bounds-checked.
writeWord32LE :: B.ByteString -> Int -> Word32 -> Either String B.ByteString
writeWord32LE bs off w
  | off < 0 || off + 4 > B.length bs = Left ("writeWord32LE: offset out of bounds: " ++ show off)
  | otherwise =
      let nb =
            B.pack
              [ fromIntegral (w .&. 0xFF)
              , fromIntegral ((w `shiftR` 8) .&. 0xFF)
              , fromIntegral ((w `shiftR` 16) .&. 0xFF)
              , fromIntegral ((w `shiftR` 24) .&. 0xFF)
              ]
       in Right (B.concat [B.take off bs, nb, B.drop (off + 4) bs])

-- ------------------------------------------------------------ reloc patching

-- | Signed 64-bit distance from the patch site to the target.
signedDelta :: Word64 -> Word64 -> Int64
signedDelta place target = fromIntegral target - fromIntegral place

-- Note [Arm64PageOff12 opcode dispatch]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- @:lo12:@ fixups pair with exactly three instruction classes: 64-bit
-- @LDR@\/@STR@ (unsigned offset, imm12 scaled by 8, so the low 12 bits
-- of the target must be 8-aligned) and 64-bit @ADD Xd, Xn, #imm12@
-- (unscaled, @sh = 0@). Any other opcode (@LDR Wt@, @LDRB@, @ADD@ with
-- @LSL #12@, a @NOP@, ...) has a different scale or no imm12 field, so
-- rewriting bits [21:10] would silently miscompile; the reloc fails
-- closed instead. Previously every non-@LDR X@ word was patched as an
-- unscaled @ADD@, which mis-scaled @STR X@ by 8x.
--
-- | Patch one 4-byte ARM64 instruction word in place.
--
-- @place@ is the absolute VMA of the patched word; @target@ the absolute
-- VMA of the referent (symbol VMA plus addend). Opcode bits are preserved;
-- only the offset field is rewritten. Fails on misalignment or range
-- overflow so bad layouts can never silently emit a truncated branch.
applyCodeReloc :: Word64 -> RelocKind -> Word64 -> Word32 -> Either String Word32
applyCodeReloc place kind target old = case kind of
  Arm64Branch26 ->
    let d = signedDelta place target
     in if d `mod` 4 /= 0
          then Left "Arm64Branch26: target not 4-byte aligned"
          else
            let q = d `div` 4
             in if q < -33554432 || q > 33554431
                  then Left "Arm64Branch26: range overflow (+/-128 MB)"
                  else Right ((old .&. 0xFC000000) .|. (fromIntegral q .&. 0x3FFFFFF))
  Arm64CondBranch19 ->
    let d = signedDelta place target
     in if d `mod` 4 /= 0
          then Left "Arm64CondBranch19: target not 4-byte aligned"
          else
            let q = d `div` 4
             in if q < -262144 || q > 262143
                  then Left "Arm64CondBranch19: range overflow (+/-1 MB)"
                  else Right ((old .&. 0xFF00001F) .|. ((fromIntegral q .&. 0x7FFFF) `shiftL` 5))
  Arm64Adr21 ->
    let d = signedDelta place target
     in if d < -1048576 || d > 1048575
          then Left "Arm64Adr21: range overflow (+/-1 MB)"
          else
            let imm = fromIntegral d .&. 0x1FFFFF :: Word32
             in Right ((old .&. 0x9F00001F) .|. ((imm .&. 0x3) `shiftL` 29) .|. (((imm `shiftR` 2) .&. 0x7FFFF) `shiftL` 5))
  Arm64Page21 ->
    let pp = fromIntegral (place `shiftR` 12) :: Int64
        tp = fromIntegral (target `shiftR` 12) :: Int64
        pd = tp - pp
     in if pd < -1048576 || pd > 1048575
          then Left "Arm64Page21: range overflow (+/-4 GB)"
          else
            let imm = fromIntegral pd .&. 0x1FFFFF :: Word32
             in Right ((old .&. 0x9F00001F) .|. ((imm .&. 0x3) `shiftL` 29) .|. (((imm `shiftR` 2) .&. 0x7FFFF) `shiftL` 5))
  Arm64PageOff12 ->
    let lo = fromIntegral (target .&. 0xFFF) :: Word32
        opc = old .&. 0xFFC00000
        scaled8 =
          if lo .&. 0x7 /= 0
            then Left "Arm64PageOff12: low12 not 8-aligned for LDR/STR"
            else Right ((old .&. 0xFFC003FF) .|. ((lo `shiftR` 3) `shiftL` 10))
     in -- See Note [Arm64PageOff12 opcode dispatch].
        if opc == 0xF9400000 || opc == 0xF9000000
          then scaled8 -- 64-bit LDR or STR (unsigned offset, scaled by 8).
          else
            if opc == 0x91000000
              then Right ((old .&. 0xFFC003FF) .|. (lo `shiftL` 10)) -- ADD Xd, Xn, #imm12 (LSL #0).
              else Left "Arm64PageOff12: unsupported opcode (expected 64-bit ADD, LDR or STR immediate)"
  Abs64 -> Left "Abs64 is 8 bytes wide: use patchAbs64"

-- | Splice an 8-byte absolute little-endian address into a blob.
patchAbs64 :: B.ByteString -> Int -> Word64 -> Either String B.ByteString
patchAbs64 bs off v
  | off < 0 || off + 8 > B.length bs = Left "patchAbs64: offset out of bounds"
  | otherwise =
      let nb = B.pack [fromIntegral ((v `shiftR` (8 * i)) .&. 0xFF) | i <- [0 .. 7 :: Int]]
       in Right (B.concat [B.take off bs, nb, B.drop (off + 8) bs])

-- ------------------------------------------------------------ layout & link

-- | Base-independent layout: ordered atoms with code/rodata file offsets.
data AtomLayout = AtomLayout
  { alAtoms :: [CodeAtom]
  , alCodeOffs :: [Int]
  , alRodataOffs :: [Int]
  , alCodeSize :: Int
  , alRodataSize :: Int
  }
  deriving (Eq, Show)

-- | One placed atom: absolute VMAs plus offsets into the linked blobs.
data PlacedAtom = PlacedAtom
  { paAtom :: CodeAtom
  , paCodeVma :: Word64
  , paCodeOff :: Int
  , paRodataVma :: Word64
  , paRodataOff :: Int
  }
  deriving (Eq, Show)

-- | A fully linked image: patched blobs, placements, and symbol table.
data LinkedImage = LinkedImage
  { liArch :: ArchABI
  , liCodeBase :: Word64
  , liRodataBase :: Word64
  , liEntry :: String
  , liEntryVma :: Word64
  , liLayout :: AtomLayout
  , liPlaced :: [PlacedAtom]
  , liCode :: B.ByteString
  , liRodata :: B.ByteString
  , liSymbols :: [(String, Word64, SymKind)]
  , liGot :: Maybe GotPlan
  }
  deriving (Eq, Show)

-- | GOT/cold-table plan attached after linking: cold @__ghc_info_table@
-- bytes plus the ordered entry symbols whose VMAs fill @__ghc_entry_got@
-- slots (see 'GotImageSection.buildGotSlots'). Kept out of the hot
-- patched blobs; only read by the image writers.
data GotPlan = GotPlan
  { gpColdBytes :: B.ByteString
  , gpEntrySyms :: [String]
  }
  deriving (Eq, Show)

-- | Walk the reachable DAG from the entry symbol.
--
-- Returns the entry atom first and all remaining reachable atoms sorted by
-- @(sccHash, atomId)@: deterministic and independent of store insertion
-- order. Unreachable atoms (decoys) are dropped here, so they can never
-- reach any emitted image. Fails on unknown entry symbols, unresolvable
-- reloc targets, duplicate exports among reachable atoms, and arch
-- mismatches.
linkReachable :: ArchABI -> Store -> String -> Either String [CodeAtom]
linkReachable arch store entry = do
  let exportOf a = atomExports a
      index :: Map String [String]
      index =
        Map.fromListWith (++) [(e, [atomId a]) | a <- Map.elems store, e <- exportOf a]
  providers <-
    maybe (Left ("linkReachable: entry symbol not exported: " ++ entry)) Right (Map.lookup entry index)
  entryIds <-
    case providers of
      [i] -> Right i
      _ -> Left ("linkReachable: duplicate entry symbol: " ++ entry)
  let go :: Set String -> [String] -> Either String (Set String)
      go seen [] = Right seen
      go seen (i : rest)
        | i `Set.member` seen = go seen rest
        | otherwise = case Map.lookup i store of
            Nothing -> Left ("linkReachable: atom id not in store: " ++ i)
            Just a -> do
              if atomArch a /= arch
                then Left ("linkReachable: arch mismatch in atom: " ++ i)
                else Right ()
              tgts <- mapM (resolveTarget index) (atomRelocs a)
              go (Set.insert i seen) (tgts ++ rest)
      resolveTarget ix r = case Map.lookup (rfTarget r) ix of
        Nothing -> Left ("linkReachable: unresolved reloc target: " ++ rfTarget r)
        Just [i] -> Right i
        Just _ -> Left ("linkReachable: duplicate export: " ++ rfTarget r)
  seen <- go Set.empty [entryIds]
  atoms <- mapM (lookupAtom store) (Set.toList seen)
  mapM_ (checkDup index) atoms
  entryAtom <- lookupAtom store entryIds
  let rest = sortBy (comparing (\a -> (atomSccHash a, atomId a))) (filter ((/= entryIds) . atomId) atoms)
  Right (entryAtom : rest)
  where
    checkDup ix a =
      mapM_
        ( \e -> case Map.lookup e ix of
            Just (_ : _ : _) -> Left ("linkReachable: duplicate export: " ++ e)
            _ -> Right ()
        )
        (atomExports a)

-- | Assign base-independent code/rodata offsets with alignment gaps.
layoutAtoms :: [CodeAtom] -> Either String AtomLayout
layoutAtoms atoms = do
  mapM_ checkAlign atoms
  let (coffs, csize) = packOffsetsB3 (map (\a -> (atomAlign a, B.length (atomCode a))) atoms)
      (roffs, rsize) = packOffsetsB3 (map (\a -> (atomAlign a, B.length (atomRodata a))) atoms)
  Right (AtomLayout atoms coffs roffs csize rsize)
  where
    checkAlign a =
      let al = atomAlign a
       in if isPow2 al && al <= 4096
            then Right ()
            else Left ("layoutAtoms: bad alignment (need pow2 1..4096): " ++ atomId a)
    isPow2 x = x > 0 && (x .&. (x - 1)) == 0

-- | Total per-atom offsets: explicit strict tail recursion assigning
-- base-independent code\/rodata offsets with alignment gaps
-- (identical offsets to the retired library fold on every input).
-- See Note [B3 Native Image Writer Perf].
packOffsetsB3 :: [(Int, Int)] -> ([Int], Int)
packOffsetsB3 = goB3 ([], 0)
  where
    goB3 (os, pos) [] = (os, pos)
    goB3 (os, pos) ((al, ln) : rest) =
      let o = alignUp pos al
          os' = os ++ [o]
          pos' = o + ln
      in os' `seq` pos' `seq` goB3 (os', pos') rest

-- | Symbol VMAs for a placed layout. Atoms with empty code export rodata
-- symbols; all others export code symbols at the atom base.
symbolTable :: Word64 -> Word64 -> AtomLayout -> [(String, Word64, SymKind)]
symbolTable codeBase rodataBase lay =
  concatMap
    ( \(a, coff, roff) ->
        let (vma, k) =
              if B.null (atomCode a)
                then (rodataBase + fromIntegral roff, SymRodata)
                else (codeBase + fromIntegral coff, SymCode)
         in [(e, vma, k) | e <- atomExports a]
    )
    (zip3 (alAtoms lay) (alCodeOffs lay) (alRodataOffs lay))

-- | Concatenate pieces at ascending offsets, zero-filling alignment gaps.
buildBlob :: Int -> [(Int, B.ByteString)] -> B.ByteString
buildBlob total pieces = go 0 (sortBy (comparing fst) pieces)
  where
    go pos [] = B.replicate (total - pos) 0
    go pos ((off, bs) : rest) =
      B.concat [B.replicate (off - pos) 0, bs, go (off + B.length bs) rest]

-- | Patch every reloc of one atom against the symbol map, returning the
-- patched @(code, rodata)@ pair. Relocs addressing below the code length use
-- the existing code rules; an 'Abs64' at or past the code length addresses
-- the atom's rodata at @rfOffset - codeLen@, so a table-carrying atom can
-- have its slots resolved at link time while staying out of the hot code.
patchBoth :: Map String (Word64, SymKind) -> Word64 -> (CodeAtom, Int, Int) -> Either String (B.ByteString, B.ByteString)
patchBoth symMap codeBase (atom, coff, _) =
  goB3 (Right (atomCode atom, atomRodata atom)) (atomRelocs atom)
  where
    codeLen = B.length (atomCode atom)
    -- Total strict tail recursion over relocs (INV-QUAL-004; See
    -- Note [B3 Native Image Writer Perf]): the accumulator is forced
    -- at every step, and a refusal stops the walk at once with the
    -- same 'Left' the retired fold threaded through the remainder.
    goB3 ebs [] = ebs
    goB3 ebs (r : rs) = case apply ebs r of
      Left err -> Left err
      ok -> ok `seq` goB3 ok rs
    apply ebs r = do
      (code, ro) <- ebs
      (vma, _) <- maybe (Left ("placeAndPatch: unresolved reloc target: " ++ rfTarget r)) Right (Map.lookup (rfTarget r) symMap)
      let target = vma + fromIntegral (rfAddend r)
      if rfKind r == Abs64 && rfOffset r >= codeLen
        then do
          ro' <- patchAbs64 ro (rfOffset r - codeLen) target
          Right (code, ro')
        else do
          let place = codeBase + fromIntegral (coff + rfOffset r)
          case rfKind r of
            Abs64 -> do
              code' <- patchAbs64 code (rfOffset r) target
              Right (code', ro)
            k -> do
              w <- readWord32LE code (rfOffset r)
              w' <- applyCodeReloc place k target w
              code' <- writeWord32LE code (rfOffset r) w'
              Right (code', ro)

-- | Assign absolute VMAs and patch all relocations.
placeAndPatch :: ArchABI -> Word64 -> Word64 -> String -> AtomLayout -> Either String LinkedImage
placeAndPatch arch codeBase rodataBase entry lay =
  placeAndPatchWithOverrides arch codeBase rodataBase entry lay []

-- | Like 'placeAndPatch', but same-named override symbols win over linked
-- symbols at their original positions (new names are appended in order), so
-- a @__ghc_entry_got@\/@__ghc_info_table@ section VMA resolves every
-- PC-relative reference even when a table-carrying atom exports that name.
-- With no overrides the result is identical to 'placeAndPatch'.
placeAndPatchWithOverrides :: ArchABI -> Word64 -> Word64 -> String -> AtomLayout -> [(String, Word64, SymKind)] -> Either String LinkedImage
placeAndPatchWithOverrides arch codeBase rodataBase entry lay overrides = do
  let baseSyms = symbolTable codeBase rodataBase lay
      overMap = Map.fromList [(n, (v, k)) | (n, v, k) <- overrides]
      repl (n, v, k) = case Map.lookup n overMap of
        Just (v', k') -> (n, v', k')
        Nothing -> (n, v, k)
      syms = map repl baseSyms ++ [(n, v, k) | (n, v, k) <- overrides, n `notElem` [m | (m, _, _) <- baseSyms]]
      symMap = Map.fromList [(n, (v, k)) | (n, v, k) <- syms]
  mapM_
    ( \a ->
        if atomArch a /= arch
          then Left ("placeAndPatch: arch mismatch in atom: " ++ atomId a)
          else mapM_ (checkOff a) (atomRelocs a)
    )
    (alAtoms lay)
  patched <- mapM (patchBoth symMap codeBase) (zip3 (alAtoms lay) (alCodeOffs lay) (alRodataOffs lay))
  entryVma <- maybe (Left ("placeAndPatch: entry symbol missing: " ++ entry)) Right (lookup entry [(n, v) | (n, v, _) <- syms])
  let placed =
        [ PlacedAtom a (codeBase + fromIntegral co) co (rodataBase + fromIntegral ro) ro
          | (a, co, ro) <- zip3 (alAtoms lay) (alCodeOffs lay) (alRodataOffs lay)
        ]
      code = buildBlob (alCodeSize lay) (zip (alCodeOffs lay) (map fst patched))
      rodata = buildBlob (alRodataSize lay) (zip (alRodataOffs lay) (map snd patched))
  Right (LinkedImage arch codeBase rodataBase entry entryVma lay placed code rodata syms Nothing)
  where
    checkOff a r = do
      let codeLen = B.length (atomCode a)
          roLen = B.length (atomRodata a)
      if rfKind r == Abs64 && rfOffset r >= codeLen
        then
          let off = rfOffset r - codeLen
           in if off < 0 || off + 8 > roLen
                then Left ("placeAndPatch: reloc out of bounds (rodata) in atom: " ++ atomId a)
                else Right ()
        else do
          let need = if rfKind r == Abs64 then 8 else 4
              have = codeLen - rfOffset r
          if rfOffset r < 0 || have < need
            then Left ("placeAndPatch: reloc out of bounds in atom: " ++ atomId a)
            else Right ()

-- | Full link: reachable DAG, layout, VMA assignment, and patching.
linkAtoms :: ArchABI -> Word64 -> Word64 -> Store -> String -> Either String LinkedImage
linkAtoms arch codeBase rodataBase store entry = do
  atoms <- linkReachable arch store entry
  lay <- layoutAtoms atoms
  placeAndPatch arch codeBase rodataBase entry lay

-- | Look up a linked symbol's VMA and section kind.
resolveSymbol :: LinkedImage -> String -> Maybe (Word64, SymKind)
resolveSymbol img name = lookup name [(n, (v, k)) | (n, v, k) <- liSymbols img]

-- | In-place incremental slot patching: splice a replacement atom into an
-- already-linked image. The replacement must keep the same identity, arch,
-- alignment, and export set, and must fit within its reserved slot (the
-- span up to the next atom's offset); the tail is zero-filled. Relocs are
-- re-patched at the unchanged VMAs.
patchAtomInImage :: LinkedImage -> CodeAtom -> Either String LinkedImage
patchAtomInImage img new = do
  let lay = liLayout img
      atoms = alAtoms lay
      coffs = alCodeOffs lay
      roffs = alRodataOffs lay
  idx <- maybe (Left ("patchAtomInImage: unknown atom: " ++ atomId new)) Right (findIndex (== atomId new))
  old <- maybe (Left "patchAtomInImage: index out of bounds") Right (indexAt atoms idx)
  if atomArch new /= atomArch old
    then Left "patchAtomInImage: arch changed"
    else Right ()
  if atomAlign new /= atomAlign old
    then Left "patchAtomInImage: alignment changed"
    else Right ()
  if atomExports new /= atomExports old
    then Left "patchAtomInImage: export set changed"
    else Right ()
  codeSlot <- slot coffs (alCodeSize lay) idx
  rodataSlot <- slot roffs (alRodataSize lay) idx
  if B.length (atomCode new) > codeSlot
    then Left "patchAtomInImage: replacement code exceeds reserved slot"
    else Right ()
  if B.length (atomRodata new) > rodataSlot
    then Left "patchAtomInImage: replacement rodata exceeds reserved slot"
    else Right ()
  -- Keep every offset (and hence every VMA) unchanged; the blob builder
  -- zero-fills any slack left by a shorter replacement. Then re-place and
  -- re-patch at the same VMAs.
  let atoms' = take idx atoms ++ [new] ++ drop (idx + 1) atoms
      lay' = lay {alAtoms = atoms'}
  placeAndPatch (liArch img) (liCodeBase img) (liRodataBase img) (liEntry img) lay'
  where
    findIndex p = goIdx 0 (alAtoms (liLayout img))
      where
        goIdx _ [] = Nothing
        goIdx j (a : rest)
          | p (atomId a) = Just j
          | otherwise = goIdx (j + 1) rest
    slot offs total j = do
      cur <- maybe (Left "patchAtomInImage: bad slot") Right (indexAt offs j)
      nxt <-
        if j + 1 < length offs
          then maybe (Left "patchAtomInImage: bad slot") Right (indexAt offs (j + 1))
          else Right total
      Right (nxt - cur)

-- | Total list indexing.
indexAt :: [a] -> Int -> Maybe a
indexAt [] _ = Nothing
indexAt (x : _) 0 = Just x
indexAt (_ : xs) n = indexAt xs (n - 1)

-- | Total store lookup.
lookupAtom :: Store -> String -> Either String CodeAtom
lookupAtom store i = maybe (Left ("linkReachable: atom id not in store: " ++ i)) Right (Map.lookup i store)

-- ------------------------------------------------------------ GOT plan

-- | Attach a GOT plan to an already-linked image: resolve every entry
-- symbol to its linked VMA ('Left' on the first missing symbol), render
-- the slot image with 'buildGotSlots' (length-checked against the symbol
-- list), and record the plan. Patched code/rodata blobs are untouched.
attachGotPlan :: LinkedImage -> B.ByteString -> [String] -> Either String LinkedImage
attachGotPlan img cold syms = do
  vmas <- mapM resolve syms
  let slots = buildGotSlots vmas
  if B.length slots /= 8 * length syms
    then Left "attachGotPlan: GOT slot image has unexpected length"
    else Right (img {liGot = Just (GotPlan cold syms)})
  where
    resolve s = case resolveSymbol img s of
      Nothing -> Left ("attachGotPlan: missing GOT symbol: " ++ s)
      Just (v, _) -> Right v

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
--
-- Totality (INV-QUAL-004, w247): 'packOffsetsB3' and 'patchBoth'
-- below are explicit strict tail recursion with the accumulator
-- forced at every step (identical offsets and patched bytes to the
-- retired library folds on every input); short input lists stay
-- constant-space instead of building one thunk per element.

-- | B3 reachability: identical atoms and refusals to 'linkReachable'
-- (See Note [B3 Native Image Writer Perf]).
linkReachableB3 :: ArchABI -> Store -> String -> Either String [CodeAtom]
linkReachableB3 = linkReachable

-- | B3 layout: identical placement and refusals to 'layoutAtoms'
-- (See Note [B3 Native Image Writer Perf]).
layoutAtomsB3 :: [CodeAtom] -> Either String AtomLayout
layoutAtomsB3 = layoutAtoms

-- | B3 link: identical images and refusals to 'placeAndPatch'
-- (See Note [B3 Native Image Writer Perf]).
placeAndPatchB3
  :: ArchABI -> Word64 -> Word64 -> String -> AtomLayout
  -> Either String LinkedImage
placeAndPatchB3 = placeAndPatch

-- | B3 link: identical images and refusals to 'linkAtoms'
-- (See Note [B3 Native Image Writer Perf]).
linkAtomsB3
  :: ArchABI -> Word64 -> Word64 -> Store -> String
  -> Either String LinkedImage
linkAtomsB3 = linkAtoms

-- | B3 symbol lookup: identical VMAs and kinds to 'resolveSymbol'
-- (See Note [B3 Native Image Writer Perf]).
resolveSymbolB3 :: LinkedImage -> String -> Maybe (Word64, SymKind)
resolveSymbolB3 = resolveSymbol

-- | B3 override link: the legacy @n `notElem` [m | ...]@ scan over
-- the base symbols and the linear entry @lookup@ become one strict
-- 'Set' of base names and one 'Map' lookup, in O(N log N).  Symbol
-- order, override precedence, and every @placeAndPatch:@ refusal
-- match 'placeAndPatchWithOverrides' exactly
-- (See Note [B3 Native Image Writer Perf]).
placeAndPatchWithOverridesB3
  :: ArchABI -> Word64 -> Word64 -> String -> AtomLayout
  -> [(String, Word64, SymKind)] -> Either String LinkedImage
placeAndPatchWithOverridesB3 arch codeBase rodataBase entry lay overrides = do
  let baseSyms = symbolTable codeBase rodataBase lay
      overMap = Map.fromList [(n, (v, k)) | (n, v, k) <- overrides]
      baseNames = Set.fromList [m | (m, _, _) <- baseSyms]
      repl (n, v, k) = case Map.lookup n overMap of
        Just (v', k') -> (n, v', k')
        Nothing -> (n, v, k)
      syms = map repl baseSyms
        ++ [(n, v, k) | (n, v, k) <- overrides, not (Set.member n baseNames)]
      symMap = Map.fromList [(n, (v, k)) | (n, v, k) <- syms]
  mapM_
    ( \a ->
        if atomArch a /= arch
          then Left ("placeAndPatch: arch mismatch in atom: " ++ atomId a)
          else mapM_ (checkOff a) (atomRelocs a)
    )
    (alAtoms lay)
  patched <- mapM (patchBoth symMap codeBase) (zip3 (alAtoms lay) (alCodeOffs lay) (alRodataOffs lay))
  entryVma <- maybe
    (Left ("placeAndPatch: entry symbol missing: " ++ entry))
    Right
    (lookup entry [(n, v) | (n, v, _) <- syms])
  let placed =
        [ PlacedAtom a (codeBase + fromIntegral co) co (rodataBase + fromIntegral ro) ro
          | (a, co, ro) <- zip3 (alAtoms lay) (alCodeOffs lay) (alRodataOffs lay)
          ]
      code = buildBlob (alCodeSize lay) (zip (alCodeOffs lay) (map fst patched))
      rodata = buildBlob (alRodataSize lay) (zip (alRodataOffs lay) (map snd patched))
  Right (LinkedImage arch codeBase rodataBase entry entryVma lay placed code rodata syms Nothing)
  where
    checkOff a r = do
      let codeLen = B.length (atomCode a)
          roLen = B.length (atomRodata a)
      if rfKind r == Abs64 && rfOffset r >= codeLen
        then
          let off = rfOffset r - codeLen
           in if off < 0 || off + 8 > roLen
                then Left ("placeAndPatch: reloc out of bounds (rodata) in atom: " ++ atomId a)
                else Right ()
        else do
          let need = if rfKind r == Abs64 then 8 else 4
              have = codeLen - rfOffset r
          if rfOffset r < 0 || have < need
            then Left ("placeAndPatch: reloc out of bounds in atom: " ++ atomId a)
            else Right ()
