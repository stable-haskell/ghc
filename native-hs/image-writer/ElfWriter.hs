-- SPDX-License-Identifier: Apache-2.0
-- | Pure-Haskell 64-bit @ELF64@ emitter for @EM_AARCH64@ and @EM_X86_64@.
--
-- Emits deterministic little-endian executables, either @ET_DYN@ PIE or
-- @ET_EXEC@: an ELF header, @PT_PHDR@ plus @PT_LOAD@ (RX text, R rodata)
-- program headers, @.text@, @.rodata@, @.symtab@, @.strtab@, and @.shstrtab@
-- sections. The entry symbol resolves to the linked entry VMA.
module ElfWriter
  ( ElfKind (..)
  , ElfMachine (..)
  , emitElf
  , elfBase
  ) where

import qualified Data.ByteString as B
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as BL
import Data.Word (Word8, Word32, Word64)
import CodeAtom

-- | Canonical link base (the kernel slides @ET_DYN@ images).
elfBase :: Word64
elfBase = 0x400000

-- | Image flavour.
data ElfKind = ElfPie | ElfExec
  deriving (Eq, Show, Enum, Bounded)

-- | Target machine.
data ElfMachine = ElfAarch64 | ElfX86_64
  deriving (Eq, Show, Enum, Bounded)

-- | Emit a complete ELF64 executable.
emitElf :: ElfKind -> ElfMachine -> [CodeAtom] -> String -> Either String B.ByteString
emitElf kind machine atoms entry = do
  let want = case machine of
        ElfAarch64 -> LinuxArm64
        ElfX86_64 -> LinuxX86_64
  mapM_ (requireArch want) atoms
  lay <- layoutAtoms atoms
  let codeLen = alCodeSize lay
      rodataLen = alRodataSize lay
      hasRodata = rodataLen > 0
      names = concatMap atomExports atoms
      strtab = B.concat (B.singleton 0 : [B.pack (map (fromIntegral . fromEnum) (n ++ "\0")) | n <- names])
      strLen = B.length strtab
      nsyms = 1 + length names -- null + globals
      nph = 3 -- PT_PHDR, PT_LOAD RX, PT_LOAD R
      ehSize = 64
      phSize = nph * 56
      textOff = alignUp (ehSize + phSize) 16
      textVma = elfBase + fromIntegral textOff
      rodataOff = alignUp (textOff + codeLen) 0x1000
      rodataVma = elfBase + fromIntegral rodataOff
      symOff = alignUp (rodataOff + rodataLen) 8
      strOff = symOff + nsyms * 24
      shstrContent = B.pack (map (fromIntegral . fromEnum) "\0.text\0.rodata\0.symtab\0.strtab\0.shstrtab\0")
      shstrOff = alignUp (strOff + strLen) 8
      shOff = alignUp (shstrOff + B.length shstrContent) 8
      shNum = 6 :: Int
      shStrNdx = 5 :: Int
      fileLen = shOff + shNum * 64
  img <- placeAndPatch want textVma rodataVma entry lay
  symtab <- buildElfSymtab img
  let eType = case kind of
        ElfPie -> 3 -- ET_DYN
        ElfExec -> 2 -- ET_EXEC
      eMachine = case machine of
        ElfAarch64 -> 183 -- EM_AARCH64
        ElfX86_64 -> 62 -- EM_X86_64
      hdr =
        BL.toStrict
          ( BB.toLazyByteString
              ( mconcat
                  [ BB.byteString (B.pack [0x7F, 0x45, 0x4C, 0x46, 2, 1, 1, 0])
                  , BB.byteString (B.replicate 8 0) -- e_ident pad
                  , BB.word16LE eType
                  , BB.word16LE eMachine
                  , BB.word32LE 1 -- e_version
                  , BB.word64LE (liEntryVma img) -- e_entry
                  , BB.word64LE (fromIntegral ehSize) -- e_phoff
                  , BB.word64LE (fromIntegral shOff) -- e_shoff
                  , BB.word32LE 0 -- e_flags
                  , BB.word16LE (fromIntegral ehSize) -- e_ehsize
                  , BB.word16LE 56 -- e_phentsize
                  , BB.word16LE (fromIntegral nph) -- e_phnum
                  , BB.word16LE 64 -- e_shentsize
                  , BB.word16LE (fromIntegral shNum) -- e_shnum
                  , BB.word16LE (fromIntegral shStrNdx) -- e_shstrndx
                  -- PT_PHDR
                  , BB.word32LE 6 -- p_type PT_PHDR
                  , BB.word32LE 4 -- p_flags R
                  , BB.word64LE (fromIntegral ehSize) -- p_offset
                  , BB.word64LE (elfBase + fromIntegral ehSize) -- p_vaddr
                  , BB.word64LE (elfBase + fromIntegral ehSize) -- p_paddr
                  , BB.word64LE (fromIntegral phSize) -- p_filesz
                  , BB.word64LE (fromIntegral phSize) -- p_memsz
                  , BB.word64LE 8 -- p_align
                  -- PT_LOAD RX (.text)
                  , BB.word32LE 1 -- p_type PT_LOAD
                  , BB.word32LE 5 -- p_flags R-X
                  , BB.word64LE (fromIntegral textOff) -- p_offset
                  , BB.word64LE textVma -- p_vaddr
                  , BB.word64LE textVma -- p_paddr
                  , BB.word64LE (fromIntegral codeLen) -- p_filesz
                  , BB.word64LE (fromIntegral codeLen) -- p_memsz
                  , BB.word64LE 0x1000 -- p_align
                  -- PT_LOAD R (.rodata; empty range when absent)
                  , BB.word32LE 1 -- p_type PT_LOAD
                  , BB.word32LE 4 -- p_flags R--
                  , BB.word64LE (fromIntegral rodataOff) -- p_offset
                  , BB.word64LE rodataVma -- p_vaddr
                  , BB.word64LE rodataVma -- p_paddr
                  , BB.word64LE (fromIntegral rodataLen) -- p_filesz
                  , BB.word64LE (fromIntegral rodataLen) -- p_memsz
                  , BB.word64LE 0x1000 -- p_align
                  ]
              )
          )
      shSection :: String -> Word32 -> Word64 -> Word64 -> Int -> Int -> Int -> Int -> Int -> Int -> BB.Builder
      shSection name stype sflags addr off size link info sAlign sEntsize =
        mconcat
          [ BB.word32LE (fromIntegral (shNameOff name)) -- sh_name
          , BB.word32LE stype -- sh_type
          , BB.word64LE sflags -- sh_flags
          , BB.word64LE addr -- sh_addr
          , BB.word64LE (fromIntegral off) -- sh_offset
          , BB.word64LE (fromIntegral size) -- sh_size
          , BB.word32LE (fromIntegral link) -- sh_link
          , BB.word32LE (fromIntegral info) -- sh_info
          , BB.word64LE (fromIntegral sAlign) -- sh_addralign
          , BB.word64LE (fromIntegral sEntsize) -- sh_entsize
          ]
      shNameOff :: String -> Int
      shNameOff n = case n of
        ".text" -> 1
        ".rodata" -> 7
        ".symtab" -> 15
        ".strtab" -> 23
        ".shstrtab" -> 31
        _ -> 0
      shdrs =
        BL.toStrict
          ( BB.toLazyByteString
              ( mconcat
                  [ -- 0: null
                    shSection "" 0 0 0 0 0 0 0 0 0
                  , -- 1: .text
                    shSection ".text" 1 6 textVma textOff codeLen 0 0 16 0
                  , -- 2: .rodata
                    shSection ".rodata" 1 2 rodataVma rodataOff rodataLen 0 0 (if hasRodata then 8 else 1) 0
                  , -- 3: .symtab (link=.strtab, info=first global)
                    shSection ".symtab" 2 0 0 symOff (nsyms * 24) 4 1 8 24
                  , -- 4: .strtab
                    shSection ".strtab" 3 0 0 strOff strLen 0 0 1 0
                  , -- 5: .shstrtab
                    shSection ".shstrtab" 3 0 0 shstrOff (B.length shstrContent) 0 0 1 0
                  ]
              )
          )
      body =
        B.concat
          [ hdr
          , B.replicate (textOff - B.length hdr) 0
          , liCode img
          , B.replicate (rodataOff - textOff - B.length (liCode img)) 0
          , liRodata img
          , B.replicate (symOff - rodataOff - B.length (liRodata img)) 0
          , symtab
          , strtab
          , B.replicate (shstrOff - strOff - strLen) 0
          , shstrContent
          , B.replicate (shOff - shstrOff - B.length shstrContent) 0
          , shdrs
          ]
  if B.length hdr /= ehSize + phSize
    then Left "emitElf: header size mismatch"
    else Right ()
  if B.length body /= fileLen
    then Left "emitElf: file size mismatch"
    else Right ()
  Right body
  where
    requireArch want a =
      if atomArch a /= want
        then Left ("emitElf: arch mismatch in atom: " ++ atomId a)
        else Right ()

-- | @.symtab@ contents: null entry plus one @(GLOBAL, FUNC|OBJECT)@ entry
-- per linked symbol, with @st_name@ as a prefix scan over 'strtab'.
buildElfSymtab :: LinkedImage -> Either String B.ByteString
buildElfSymtab img = Right (B.concat (nullEnt : go 1 (liSymbols img)))
  where
    nullEnt = B.replicate 24 0
    go _ [] = []
    go off ((n, v, k) : rest) =
      let (shndx, info) = case k of
            SymCode -> (1 :: Int, 0x12 :: Word8) -- GLOBAL + FUNC
            SymRodata -> (2 :: Int, 0x11 :: Word8) -- GLOBAL + OBJECT
          ent =
            BL.toStrict
              ( BB.toLazyByteString
                  ( mconcat
                      [ BB.word32LE (fromIntegral off) -- st_name
                      , BB.word8 info -- st_info
                      , BB.word8 0 -- st_other
                      , BB.word16LE (fromIntegral shndx) -- st_shndx
                      , BB.word64LE v -- st_value
                      , BB.word64LE 0 -- st_size
                      ]
                  )
              )
       in ent : go (off + length n + 1) rest
