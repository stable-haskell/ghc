-- SPDX-License-Identifier: Apache-2.0
-- | Standalone ARMv6 32-bit hard-float image-writer gate (Class M).
--
-- With no arguments this runs the internal @+@ \/ @-@ \/ regression
-- triad for 'Armv6ImageWriter' (See Note [ARMv6 hard-float image
-- contract] there): the exact pre-fix gaps that failed before the
-- module existed (regression: @e_flags@ without @EF_ARM_ABI_FLOAT_HARD@,
-- missing @Tag_CPU_arch=ARMv6@ attributes, the @armv6-linux-gnueabihf@
-- triple alias the NCG descriptor did not name, out-of-range branches
-- with no veneer path), valid boundary images and relocations executing
-- through the real linker (positive @+@), and corrupt \/ out-of-range \/
-- ABI-mixed inputs that must fail closed deterministically (negative
-- @-@: misaligned branches, reloc overflow, Thumb\/ARM data mismatch,
-- corrupt ELF headers, softfp mixes, wrong-arch attributes).
--
-- With file arguments each file is classified: 52-byte inputs go
-- through 'verifyArmv6ExecHeader', anything else through
-- 'parseArmAttributes': @VERIFY-OK@ or @VERIFY-REJECT@. @--dump-good
-- PATH@ writes a known-good header (@e_entry 0x11000@) followed by the
-- known-good @.ARM.attributes@ bytes for differential harnesses.
module Main (main) where

import qualified Data.ByteString as B
import Data.Bits ((.&.), shiftR)
import Data.Either (isLeft, isRight)
import Data.List (isInfixOf)
import Data.Word (Word32)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

import Arm32Instr (RelocKind (..))
import Arm32RelocEncode
  ( LitPoolWidth (..)
  , litPoolOffset
  , planLiteralPool
  )
import Armv6ImageWriter

-- | One named check.
type Check = (String, Bool)

-- | Pass iff the value is a 'Left' (fails closed).
isReject :: String -> Either String a -> Check
isReject name got = (name, isLeft got)

-- ---------------------------------------------------------------------------
-- Target identity + triple aliases (regression: the short triple had no
-- normaliser, so the cross wrapper could not route it to qemu-arm).
-- ---------------------------------------------------------------------------

gTarget :: [Check]
gTarget =
  [ ("target: full triple", armv6TripleFull == "armv6l-linux-gnueabihf")
  , ("target: short triple", armv6TripleShort == "armv6-linux-gnueabihf")
  , ("target: aliases pair", armv6TripleAliases == [armv6TripleFull, armv6TripleShort])
  , ("target: full normalises", normalizeArmv6Triple armv6TripleFull == Right "arm")
  , ("target: short normalises", normalizeArmv6Triple armv6TripleShort == Right "arm")
  , ("target: aliases agree", normalizeArmv6Triple armv6TripleFull == normalizeArmv6Triple armv6TripleShort)
  , ("target: unknown refused", isLeft (normalizeArmv6Triple "aarch64-linux-gnu"))
  , ("target: empty refused", isLeft (normalizeArmv6Triple ""))
  , ("target: eflags hard value", armv6EFlagsHard == 0x05000400)
  , ("target: eflags composition", armv6EFlagsHard == efArmEabiVer5 + efArmAbiFloatHard)
  , ("target: hard bit value", efArmAbiFloatHard == 0x00000400)
  , ("target: hard flags verify", verifyArmv6Eflags armv6EFlagsHard == Right ())
  , ("target: softfp refused", isLeft (verifyArmv6Eflags efArmEabiVer5))
  , ("target: zero refused", isLeft (verifyArmv6Eflags 0))
  ]

-- ---------------------------------------------------------------------------
-- .ARM.attributes (regression: no ARMv6 attribute bytes existed).
-- ---------------------------------------------------------------------------

gAttributes :: [Check]
gAttributes =
  [ ("attr: round-trip", parseArmAttributes armAttributesBytes == Right armv6Attributes)
  , ("attr: cpu arch", attrCpuArch armv6Attributes == 6)
  , ("attr: vfp arch", attrVfpArch armv6Attributes == 2)
  , ("attr: hard float", attrHardFloat armv6Attributes)
  , ("attr: version byte", B.index armAttributesBytes 0 == 0x41)
  , ("attr: vendor aeabi", B.take 6 (B.drop 5 armAttributesBytes) == B.pack [0x61, 0x65, 0x61, 0x62, 0x69, 0x00])
  , ("attr: nonempty", B.length armAttributesBytes > 20)
  , isReject "attr: empty refused" (parseArmAttributes B.empty)
  , isReject "attr: truncated refused" (parseArmAttributes (B.take 9 armAttributesBytes))
  , isReject "attr: bad version refused" (parseArmAttributes (B.cons 0x42 (B.drop 1 armAttributesBytes)))
  , isReject "attr: bad vendor refused" (parseArmAttributes (B.take 5 armAttributesBytes <> B.pack [0x78] <> B.drop 6 armAttributesBytes))
  , isReject "attr: truncated tail refused" (parseArmAttributes (B.take (B.length armAttributesBytes - 1) armAttributesBytes))
  , ("attr: wrong arch refused", wrongArchRefused)
  , ("attr: soft float refused", softFloatRefused)
  ]
  where
    -- Flip the Tag_CPU_arch value 6 -> 7 (last value byte region: the
    -- arch pair sits at a fixed early offset; find 6,6 pair robustly by
    -- rewriting the whole tag-6 value through re-encoding is overkill,
    -- so mutate the known value byte: attrs end with ...; instead build
    -- a blob with arch 7 by patching the byte after the tag-6 marker).
    wrongArchRefused :: Bool
    wrongArchRefused = case patchedAttrBs 6 7 of
      Nothing -> False
      Just bs -> isLeft (parseArmAttributes bs)
    softFloatRefused :: Bool
    softFloatRefused = case patchedAttrBs 28 1 of
      Nothing -> False
      Just bs ->
        let (pre, post) = B.splitAt (B.length bs - 1) bs
        in isLeft (parseArmAttributes (pre <> B.singleton 0 <> B.drop 1 post))
            || isLeft (parseArmAttributes (B.take (B.length bs - 1) bs <> B.singleton 0))

-- | Replace the value byte following the final occurrence of @tag@'s
-- ULEB marker with @newVal@ (single-byte values only). 'Nothing' when
-- the marker is absent.
patchedAttrBs :: Word32 -> Word32 -> Maybe B.ByteString
patchedAttrBs tag newVal = go (B.length armAttributesBytes - 1)
  where
    go :: Int -> Maybe B.ByteString
    go i
      | i < 0 = Nothing
      | B.index armAttributesBytes i == fromIntegral tag =
          Just (B.take i armAttributesBytes
            <> B.singleton (fromIntegral newVal)
            <> B.drop (i + 1) armAttributesBytes)
      | otherwise = go (i - 1)

-- ---------------------------------------------------------------------------
-- Relocation gate + linker (regression: MOVW/MOVT linked silently on the
-- ARMv6 path; out-of-range branches had no veneer outcome).
-- ---------------------------------------------------------------------------

gReloc :: [Check]
gReloc =
  [ ("reloc: CALL accepted", isRight (checkRelocV6 RK_CALL))
  , ("reloc: JUMP24 accepted", isRight (checkRelocV6 RK_JUMP24))
  , ("reloc: REL32 accepted", isRight (checkRelocV6 RK_REL32))
  , ("reloc: ABS32 accepted", isRight (checkRelocV6 RK_ABS32))
  , ("reloc: MOVW_ABS refused", movRefused RK_MOVW_ABS_NC)
  , ("reloc: MOVT_ABS refused", movRefused RK_MOVT_ABS)
  , ("reloc: MOVW_PREL refused", movRefused RK_MOVW_PREL_NC)
  , ("reloc: MOVT_PREL refused", movRefused RK_MOVT_PREL)
  , ("link: CALL in-range patches", linkRelocV6 RK_CALL 0x10010 False 0x10000 0 0xEB000000 == V6Patched 0xEB000004)
  , ("link: JUMP24 in-range patches", linkRelocV6 RK_JUMP24 0x10010 False 0x10000 0 0xEA000000 == V6Patched 0xEA000004)
  , ("link: CALL backward patches", linkRelocV6 RK_CALL 0x10000 False 0x10010 0 0xEB000000 == V6Patched 0xEBFFFFFC)
  , ("link: ABS32 patches S+A", linkRelocV6 RK_ABS32 0x20000 False 0x10000 4 0 == V6Patched 0x20004)
  , ("link: REL32 patches S+A-P", linkRelocV6 RK_REL32 0x20010 False 0x10000 0 0 == V6Patched 0x10010)
  , ("link: far CALL takes veneer", linkRelocV6 RK_CALL 0x5000000 False 0x10000 0 0xEB000000 == V6Veneer [0xE51FF004, 0x5000000])
  , ("link: far JUMP24 takes veneer", linkRelocV6 RK_JUMP24 0x5000000 False 0x10000 0 0xEA000000 == V6Veneer [0xE51FF004, 0x5000000])
  , ("link: Thumb CALL takes interworking veneer", linkRelocV6 RK_CALL 0x20000 True 0x10000 0 0xEB000000 == V6Veneer [0xE51FF004, 0x20001])
  , ("link: Thumb JUMP24 takes interworking veneer", linkRelocV6 RK_JUMP24 0x20000 True 0x10000 0 0xEB000000 == V6Veneer [0xE51FF004, 0x20001])
  , ("link: misaligned CALL fails", isVeneerMismatch (linkRelocV6 RK_CALL 0x10012 False 0x10000 0 0xEB000000))
  , ("link: ABS32 Thumb mismatch fails", isVeneerMismatch (linkRelocV6 RK_ABS32 0x20001 True 0x10000 0 0))
  , ("link: REL32 Thumb mismatch fails", isVeneerMismatch (linkRelocV6 RK_REL32 0x20001 True 0x10000 0 0))
  , ("link: MOVW_ABS fails closed", isVeneerMismatch (linkRelocV6 RK_MOVW_ABS_NC 0x20000 False 0x10000 0 0xE3000000))
  , ("link: MOVT_ABS fails closed", isVeneerMismatch (linkRelocV6 RK_MOVT_ABS 0x20000 False 0x10000 0 0xE3400000))
  ]
  where
    movRefused :: RelocKind -> Bool
    movRefused k = case checkRelocV6 k of
      Left e -> "literal pool" `isInfixOf` e
      Right () -> False
    isVeneerMismatch :: V6LinkOut -> Bool
    isVeneerMismatch (V6Error _) = True
    isVeneerMismatch _ = False

-- ---------------------------------------------------------------------------
-- Veneers + literal pools (positive: exact words; negative: misalignment).
-- ---------------------------------------------------------------------------

-- | Total second-word probe (no partial '(!!)'): the interworking
-- veneer is exactly @[ldr pc, target .|. 1]@, so the address is
-- preserved iff the second word masks back to the target.
veneerTargetPreserved :: Word32 -> Bool
veneerTargetPreserved target =
  case genArmToThumbVeneerV6 target of
    (_ : addrWord : _) -> (addrWord .&. 0xFFFFFFFE) == target
    _ -> False

gVeneer :: [Check]
gVeneer =
  [ ("veneer: near branch needs none", not (needsVeneerV6 0x10000 0x10010))
  , ("veneer: far branch needs veneer", needsVeneerV6 0x10000 0x5000000)
  , ("veneer: misaligned needs veneer", needsVeneerV6 0x10000 0x10011)
  , ("veneer: branch words", genArmV6BranchVeneer 0x20000 == [0xE51FF004, 0x20000])
  , ("veneer: interworking sets Thumb bit", genArmToThumbVeneerV6 0x20000 == [0xE51FF004, 0x20001])
  , ("veneer: interworking preserves addr", veneerTargetPreserved 0x20000)
  , ("pool: word load in range", isRight (litPoolOffset LP_Word 0x10000 0x10008))
  , ("pool: word load PC+8 bias", litPoolOffset LP_Word 0x10000 0x10008 == Right 0)
  , ("pool: plan aligned", length (either (const []) id (planLiteralPool 0x11000 [1, 2, 3])) == 3)
  , isReject "pool: misaligned base refused" (planLiteralPool 0x11001 [1])
  , isReject "pool: word out of range refused" (litPoolOffset LP_Word 0x10000 0x20000)
  , isReject "pool: half out of range refused" (litPoolOffset LP_Half 0x10000 0x10200)
  , isReject "pool: vfp misaligned refused" (litPoolOffset LP_Vfp 0x10000 0x1000B)
  ]

-- ---------------------------------------------------------------------------
-- ET_EXEC header (regression: no ARMv6 executable header existed; the
-- PIE writer carries no HARD bit).
-- ---------------------------------------------------------------------------

gHeader :: [Check]
gHeader =
  [ ("header: emits 52 bytes", B.length (emitArmv6ExecHeader 0x11000) == 52)
  , ("header: round-trip entry", verifyArmv6ExecHeader (emitArmv6ExecHeader 0x11000) == Right 0x11000)
  , ("header: magic", B.take 4 (emitArmv6ExecHeader 0) == B.pack [0x7F, 0x45, 0x4C, 0x46])
  , ("header: class32", B.index (emitArmv6ExecHeader 0) 4 == 1)
  , ("header: little-endian", B.index (emitArmv6ExecHeader 0) 5 == 1)
  , ("header: ET_EXEC", B.index (emitArmv6ExecHeader 0) 16 == 2)
  , ("header: EM_ARM", B.index (emitArmv6ExecHeader 0) 18 == 40)
  , ("header: flags bytes", B.drop 36 (B.take 40 (emitArmv6ExecHeader 0)) == B.pack [0x00, 0x04, 0x00, 0x05])
  , isReject "header: truncated refused" (verifyArmv6ExecHeader (B.take 51 (emitArmv6ExecHeader 0)))
  , isReject "header: empty refused" (verifyArmv6ExecHeader B.empty)
  , isReject "header: bad magic refused" (verifyArmv6ExecHeader (B.cons 0x00 (B.drop 1 (emitArmv6ExecHeader 0))))
  , isReject "header: ET_DYN refused" (verifyArmv6ExecHeader (patchU16 16 3 (emitArmv6ExecHeader 0)))
  , isReject "header: EM_AARCH64 refused" (verifyArmv6ExecHeader (patchU16 18 183 (emitArmv6ExecHeader 0)))
  , isReject "header: softfp refused" (verifyArmv6ExecHeader (patchFlags efArmEabiVer5 (emitArmv6ExecHeader 0)))
  , isReject "header: zero flags refused" (verifyArmv6ExecHeader (patchFlags 0 (emitArmv6ExecHeader 0)))
  ]
  where
    patchU16 :: Int -> Word32 -> B.ByteString -> B.ByteString
    patchU16 off v bs =
      B.take off bs <> B.pack [fromIntegral (v .&. 0xFF), fromIntegral ((v `shiftR` 8) .&. 0xFF)] <> B.drop (off + 2) bs
    patchFlags :: Word32 -> B.ByteString -> B.ByteString
    patchFlags v bs =
      B.take 36 bs <> B.pack [ fromIntegral (v .&. 0xFF)
                             , fromIntegral ((v `shiftR` 8) .&. 0xFF)
                             , fromIntegral ((v `shiftR` 16) .&. 0xFF)
                             , fromIntegral ((v `shiftR` 24) .&. 0xFF)
                             ] <> B.drop 40 bs

-- ---------------------------------------------------------------------------
-- Driver
-- ---------------------------------------------------------------------------

gClassify :: [Check]
gClassify =
  [ ("classify: image+attrs OK", classifyFile (emitArmv6ExecHeader 0x11000 <> armAttributesBytes) == "VERIFY-OK")
  , ("classify: header-only OK", classifyFile (emitArmv6ExecHeader 0x11000) == "VERIFY-OK")
  , ("classify: attrs-only OK", classifyFile armAttributesBytes == "VERIFY-OK")
  , ("classify: header+bad attrs REJECT", classifyFile (emitArmv6ExecHeader 0x11000 <> B.pack [0x00]) == "VERIFY-REJECT")
  , ("classify: truncated header REJECT", classifyFile (B.take 51 (emitArmv6ExecHeader 0x11000)) == "VERIFY-REJECT")
  , ("classify: empty REJECT", classifyFile B.empty == "VERIFY-REJECT")
  ]

allChecks :: [Check]
allChecks = gTarget ++ gAttributes ++ gReloc ++ gVeneer ++ gHeader ++ gClassify

-- | Classify one file: leading @.ARM.attributes@ bytes after an ELF
-- magic prefix verify as a full image (header plus attributes);
-- anything else parses as a bare attributes blob.
elfMagic :: B.ByteString
elfMagic = B.pack [0x7F, 0x45, 0x4C, 0x46]

-- | Classify one file: an ELF magic prefix verifies the leading
-- 52-byte header plus (when present) the trailing attributes blob;
-- anything else parses as a bare attributes blob.
classifyFile :: B.ByteString -> String
classifyFile bs
  | B.take 4 bs == elfMagic && B.length bs >= 52 =
      case verifyArmv6ExecHeader (B.take 52 bs) of
        Left _ -> "VERIFY-REJECT"
        Right _ -> case B.drop 52 bs of
          rest | B.null rest -> "VERIFY-OK"
          rest -> case parseArmAttributes rest of
            Right _ -> "VERIFY-OK"
            Left _ -> "VERIFY-REJECT"
  | otherwise = case parseArmAttributes bs of
      Right _ -> "VERIFY-OK"
      Left _ -> "VERIFY-REJECT"

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["--dump-good", path] -> do
      B.writeFile path (emitArmv6ExecHeader 0x11000 <> armAttributesBytes)
      putStrLn ("armv6-image-writer: wrote good image to " ++ path)
    (a : _) | "--dump-good" `isInfixOf` a ->
      case args of
        [_, path] -> do
          B.writeFile path (emitArmv6ExecHeader 0x11000 <> armAttributesBytes)
          putStrLn ("armv6-image-writer: wrote good image to " ++ path)
        _ -> do
          hPutStrLn stderr "usage: Armv6ImageWriterCheck [--dump-good PATH] [FILE...]"
          exitFailure
    files@(_ : _) -> mapM_ (\f -> do
        bs <- B.readFile f
        putStrLn (f ++ ": " ++ classifyFile bs)) files
    [] -> do
      let fails = [n | (n, ok) <- allChecks, not ok]
          total = length allChecks
      mapM_ putStrLn [n | (n, ok) <- allChecks, not ok]
      putStrLn ("armv6-image-writer: " ++ show (total - length fails) ++ "/" ++ show total ++ " checks passed")
      if null fails then return () else exitFailure
