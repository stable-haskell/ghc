-- SPDX-License-Identifier: Apache-2.0
-- | Phase 0 + Phase 5 live evidence for the ARMv7-A NCG.
--
-- Unlike 'Arm32NcgCheck' (pure differential checks, base\/bytestring\/
-- containers only), this harness shells out to the pinned toolchain and
-- the pinned GHC source tree:
--
-- * @git apply --check@ of all three ARM32 patches against temp staging
--   copies of the pinned sources;
-- * a live @clang -dM -E@ float-ABI\/FPU\/IDIV matrix parsed by
--   'Arm32ToolchainDetect';
-- * a soft-float zero-VFP scan of real @-mfloat-abi=soft@ assembly;
-- * 'Arm32LrAudit' over the real @rts\/StgCRun.c@ (plus a documented
--   header-prose note for @arm32.h@);
-- * clang-assembled A32 and Thumb @.o@ files through
--   'Arm32ElfRelocLoader', with an encoder-word differential and an
--   'Arm32SimOracle' execution of the A32 lane;
-- * GNU @as@ @.cfi_*@ assembly of the 'Arm32Dwarf' prologue;
-- * a live A32-vs-T32 @.text@ size measurement beside the pure model.
--
-- Environment: @CLANG@ (default @clang@), @GHC_PINNED_SRC@ (default the
-- pinned @ghc-9.14@ source store path), @ARM32_LIVE_BUILD@ (default
-- @.build\/arm32-live@).
module Main (main) where

import Control.Exception (SomeException, try)
import Control.Monad (forM, when)
import Data.Bits (shiftL, (.&.))
import Data.Char (toLower)
import Data.List (isInfixOf, isPrefixOf)
import qualified Data.Map.Strict as Map
import Data.Word (Word32, Word8)
import qualified Data.ByteString as BS
import System.Directory
  ( createDirectoryIfMissing
  , doesFileExist
  , makeAbsolute
  , removeDirectoryRecursive
  )
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..), exitFailure)
import System.FilePath ((</>), takeDirectory, takeFileName)
import System.IO (hPutStrLn, stderr)
import System.Process (CreateProcess (..), proc, readCreateProcessWithExitCode)

import qualified Arm32Dwarf as Dw
import qualified Arm32ElfRelocLoader as EL
import qualified Arm32LrAudit as Lr
import qualified Arm32Thumb2GotEval as TG
import qualified Arm32ToolchainDetect as TD

import Arm32BinaryEncode (EncWord (..), encodeInstr)
import Arm32Cond (Cond (..))
import Arm32ElfInterwork (LinkResult (..), SymInfo (..), applyReloc)
import Arm32Instr (Instr (..), RelocKind (..))
import Arm32Regs (Gpr (..), Operand2 (..), regLr)
import Arm32SimOracle
  ( HostFn
  , Mem
  , StopReason (..)
  , cpuErr
  , loadProc
  , readReg
  , runProc
  )
-- ---------------------------------------------------------------------------
-- Harness.
-- ---------------------------------------------------------------------------

-- | One live check: name, pass flag, evidence detail.
type LiveCheck = (String, Bool, String)

pass :: String -> String -> LiveCheck
pass n d = (n, True, d)

failC :: String -> String -> LiveCheck
failC n d = (n, False, d)

envOr :: String -> String -> IO String
envOr var def = do
  v <- lookupEnv var
  return (maybe def id v)

runIn :: FilePath -> String -> [String] -> String -> IO (ExitCode, String, String)
runIn cwd cmd args stdinText =
  readCreateProcessWithExitCode (proc cmd args) { cwd = Just cwd } stdinText

runQuiet :: String -> [String] -> String -> IO (ExitCode, String, String)
runQuiet cmd args stdinText = readCreateProcessWithExitCode (proc cmd args) stdinText

ok :: ExitCode -> Bool
ok ExitSuccess = True
ok _ = False

short :: String -> String
short s = if length s > 300 then take 300 s ++ "..." else s

-- ---------------------------------------------------------------------------
-- Patch staging: git apply --check against pristine pinned-source copies.
-- ---------------------------------------------------------------------------

patchFiles :: [(String, [FilePath])]
patchFiles =
  [ ( "patches/ghc-9.14-arm32-ncg/0001-ghc-toolchain-arm32-abi-fpu-idiv.patch"
    , [ "libraries/ghc-platform/src/GHC/Platform/ArchOS.hs"
      , "utils/ghc-toolchain/src/GHC/Toolchain/CheckArm.hs"
      , "utils/ghc-toolchain/exe/Main.hs"
      ])
  , ( "patches/ghc-9.14-arm32-ncg/0002-rts-soft-float-and-elf-prel-relocs.patch"
    , [ "rts-headers/include/stg/MachRegs/arm32.h"
      , "rts/StgCRun.c"
      , "rts/linker/Elf.c"
      ])
  , ( "patches/ghc-9.14-arm32-ncg/0003-compiler-cmmtoasm-arm32-wiring.patch"
    , [ "compiler/GHC/CmmToAsm.hs"
      , "compiler/GHC/CmmToAsm/Reg/Target.hs"
      , "compiler/GHC/CmmToAsm/Reg/Linear.hs"
      , "compiler/GHC/CmmToAsm/Reg/Linear/FreeRegs.hs"
      , "compiler/GHC/CmmToAsm/Reg/Graph/TrivColorable.hs"
      , "compiler/GHC/CmmToAsm/PIC.hs"
      , "compiler/GHC/CmmToAsm/Dwarf/Constants.hs"
      , "compiler/GHC/CmmToAsm/Dwarf/Types.hs"
      , "compiler/GHC/Driver/Backend.hs"
      , "compiler/ghc.cabal.in"
      ])
  ]

patchCheck :: FilePath -> FilePath -> Int -> (String, [FilePath]) -> IO [LiveCheck]
patchCheck srcRoot buildDir idx (patchRel, rels) = do
  let stage = buildDir </> ("stage-p" ++ show idx)
  _ <- try (removeDirectoryRecursive stage) :: IO (Either SomeException ())
  missing <- fmap concat $ forM rels $ \rel -> do
    let src = srcRoot </> rel
        dst = stage </> rel
    hit <- doesFileExist src
    if not hit
      then return ["missing pinned source: " ++ rel]
      else do
        createDirectoryIfMissing True (takeDirectory dst)
        bytes <- BS.readFile src
        BS.writeFile dst bytes
        return []
  patchAbs <- makeAbsolute patchRel
  patchHit <- doesFileExist patchRel
  (code, _out, err) <-
    if null missing && patchHit
      then runIn stage "git" ["apply", "--check", "-p1", patchAbs] ""
      else return (ExitFailure 1, "", "skipped: missing inputs")
  let detail
        | not (null missing) = unwords missing
        | not patchHit = "missing patch file: " ++ patchRel
        | ok code = "applies cleanly (" ++ show (length rels) ++ " files staged)"
        | otherwise = short err
      name = "patch-check-" ++ take 4 (takeFileName patchRel)
  return
    [ if null missing && patchHit && ok code then pass name detail else failC name detail
    , if null missing
        then pass (name ++ "-inputs") (show (length rels) ++ " staged files present")
        else failC (name ++ "-inputs") (unwords missing)
    ]

-- ---------------------------------------------------------------------------
-- Live clang -dM -E matrix through Arm32ToolchainDetect.
-- ---------------------------------------------------------------------------

clangVariants :: [(String, [String], TD.ArmFloatAbi, Int, Bool)]
clangVariants =
  [ ( "abi-hard-neon"
    , ["--target=armv7a-linux-gnueabihf", "-mfloat-abi=hard", "-mfpu=neon"]
    , TD.ArmHard, 32, False)
  , ( "abi-softfp-d16"
    , ["--target=armv7a-linux-gnueabihf", "-mfloat-abi=softfp", "-mfpu=vfpv3-d16"]
    , TD.ArmSoftFp, 16, False)
  , ( "abi-soft"
    , ["--target=armv7a-linux-gnueabihf", "-mfloat-abi=soft"]
    , TD.ArmSoft, 0, False)
  , ( "abi-idiv-a15"
    , ["--target=armv7a-linux-gnueabihf", "-mcpu=cortex-a15"]
    , TD.ArmHard, 32, True)
  ]

matrixCheck :: String -> (String, [String], TD.ArmFloatAbi, Int, Bool) -> IO [LiveCheck]
matrixCheck clang (name, flags, wantAbi, wantDregs, wantIdiv) = do
  (code, out, err) <- runQuiet clang (flags ++ ["-dM", "-E", "-"]) ""
  if not (ok code)
    then return [failC ("clang-" ++ name) ("clang failed: " ++ short err)]
    else do
      let macros = TD.macrosFromDefineLines (lines out)
          abi = TD.detectArmFloatAbi macros
          dregs = TD.detectArmDRegs macros
          idiv = TD.detectArmIdiv macros
          detail = "abi=" ++ show abi ++ " dregs=" ++ show dregs ++ " idiv=" ++ show idiv
      return
        [ if abi == wantAbi then pass ("clang-" ++ name ++ "-abi") detail
            else failC ("clang-" ++ name ++ "-abi") ("want " ++ show wantAbi ++ ", " ++ detail)
        , if dregs == wantDregs then pass ("clang-" ++ name ++ "-dregs") detail
            else failC ("clang-" ++ name ++ "-dregs") ("want " ++ show wantDregs ++ ", " ++ detail)
        , if idiv == wantIdiv then pass ("clang-" ++ name ++ "-idiv") detail
            else failC ("clang-" ++ name ++ "-idiv") ("want " ++ show wantIdiv ++ ", " ++ detail)
        ]

softFloatCheck :: String -> FilePath -> IO [LiveCheck]
softFloatCheck clang dir = do
  let cSrc = dir </> "soft.c"
      sOut = dir </> "soft.s"
  writeFile cSrc "double f(double a, double b) { return a * b + a; }\n"
  (code, _, err) <- runQuiet clang
    ["--target=armv7a-linux-gnueabihf", "-mfloat-abi=soft", "-S", cSrc, "-o", sOut] ""
  if not (ok code)
    then return [failC "softfloat-assemble" ("clang -S failed: " ++ short err)]
    else do
      asm <- readFile sOut
      let asmLines = lines asm
          vfpWords =
            [ "vldr", "vstr", "vmov", "vadd", "vsub", "vmul", "vdiv"
            , "vcmp", "vmrs", "vmsr", "vpush", "vpop", "vdup"
            ]
          hasVfp = [ln | ln <- asmLines, any (`isInfixOf` map toLower ln) vfpWords]
          hasAeabi = any ("__aeabi_" `isInfixOf`) asmLines
      return
        [ if null hasVfp then pass "softfloat-zero-vfp" "no VFP mnemonics in soft ABI asm"
            else failC "softfloat-zero-vfp" ("VFP words: " ++ short (unwords hasVfp))
        , if hasAeabi then pass "softfloat-libcall" "soft ABI routes through __aeabi_*"
            else failC "softfloat-libcall" "no __aeabi_* reference in soft ABI asm"
        ]

-- ---------------------------------------------------------------------------
-- LrAudit over the real RTS sources.
-- ---------------------------------------------------------------------------

lrAuditCheck :: FilePath -> IO [LiveCheck]
lrAuditCheck srcRoot = do
  let stg = srcRoot </> "rts/StgCRun.c"
      hdr = srcRoot </> "rts-headers/include/stg/MachRegs/arm32.h"
  stgHit <- doesFileExist stg
  hdrHit <- doesFileExist hdr
  stgChecks <- if not stgHit
    then return [failC "lraudit-stgcrun" ("missing: " ++ stg)]
    else do
      content <- readFile stg
      let (uses, verdict) = Lr.auditLrUses [("rts/StgCRun.c", content)]
          n = length uses
      return
        [ if Lr.lrMayAllocate verdict
            then pass "lraudit-stgcrun" ("Safe over " ++ show n ++ " uses: " ++ short (show verdict))
            else failC "lraudit-stgcrun" ("Unsafe: " ++ short (show verdict))
        , if Lr.lrMayAllocate verdict
            then pass "lraudit-lr-pool" "r14 joins the caller-saved pool (5 GPRs)"
            else failC "lraudit-lr-pool" "r14 withheld from the pool"
        ]
  hdrChecks <- if not hdrHit
    then return [failC "lraudit-header" ("missing: " ++ hdr)]
    else do
      content <- readFile hdr
      let uses = Lr.scanLrUses ("arm32.h") content
          kinds = map Lr.useKind uses
      -- arm32.h carries no executable lr state: every hit must be LrOther
      -- (block-comment register-table prose the scanner does not filter).
      return
        [ if all (== Lr.LrOther) kinds
            then pass "lraudit-header-prose"
                   ("header contributes no executable lr state (" ++ show (length uses) ++ " prose hits)")
            else failC "lraudit-header-prose" ("executable lr use in header: " ++ short (show uses))
        ]
  return (stgChecks ++ hdrChecks)

-- ---------------------------------------------------------------------------
-- Clang .o files through ElfRelocLoader, encoder differential, oracle run.
-- ---------------------------------------------------------------------------

leWords :: [Word8] -> [Word32]
leWords (a : b : c : d : rest) =
  ( fromIntegral a
    + (fromIntegral b `shiftL` 8)
    + (fromIntegral c `shiftL` 16)
    + (fromIntegral d `shiftL` 24)
  ) : leWords rest
leWords _ = []

textSection :: EL.ParsedObject -> Either String [Word8]
textSection obj = case [EL.secBytes s | s <- EL.poSections obj, EL.secName s == ".text"] of
  (bytes : _) -> Right bytes
  [] -> Left "no .text section in parsed object"

objectChecks :: String -> FilePath -> IO [LiveCheck]
objectChecks clang dir = do
  let a32Src = dir </> "mov42.s"
      a32Obj = dir </> "mov42.o"
      relSrc = dir </> "caller.s"
      relObj = dir </> "caller.o"
      t32Src = dir </> "thumb7.s"
      t32Obj = dir </> "thumb7.o"
  writeFile a32Src (unlines
    [ ".syntax unified", ".arch armv7-a", ".text"
    , ".global mov42", ".type mov42, %function"
    , "mov42:", "mov r0, #42", "bx lr"])
  writeFile relSrc (unlines
    [ ".syntax unified", ".arch armv7-a", ".text"
    , ".global caller", ".type caller, %function"
    , "caller:", "bl ext_func", "bx lr"])
  writeFile t32Src (unlines
    [ ".syntax unified", ".arch armv7-a", ".thumb", ".text"
    , ".global thumb7", ".type thumb7, %function", ".thumb_func"
    , "thumb7:", "movs r0, #7", "bx lr"])
  (c1, _, e1) <- runQuiet clang ["--target=armv7a-linux-gnueabihf", "-c", a32Src, "-o", a32Obj] ""
  (c2, _, e2) <- runQuiet clang ["--target=armv7a-linux-gnueabihf", "-c", relSrc, "-o", relObj] ""
  (c3, _, e3) <- runQuiet clang ["--target=armv7a-linux-gnueabihf", "-mthumb", "-c", t32Src, "-o", t32Obj] ""
  let asmOk = ok c1 && ok c2 && ok c3
  asmChecks <- return
    [ if ok c1 then pass "obj-asm-a32" "mov42.o assembled" else failC "obj-asm-a32" (short e1)
    , if ok c2 then pass "obj-asm-rel" "caller.o assembled" else failC "obj-asm-rel" (short e2)
    , if ok c3 then pass "obj-asm-thumb" "thumb7.o assembled" else failC "obj-asm-thumb" (short e3)
    ]
  if not asmOk
    then return asmChecks
    else do
      a32Bytes <- fmap BS.unpack (BS.readFile a32Obj)
      relBytes <- fmap BS.unpack (BS.readFile relObj)
      t32Bytes <- fmap BS.unpack (BS.readFile t32Obj)
      let a32 = EL.parseElf32Object a32Bytes
          rel = EL.parseElf32Object relBytes
          t32 = EL.parseElf32Object t32Bytes
      diffChecks <- return
        [ case a32 of
            Right _ -> pass "obj-parse-a32" "EM_ARM ET_REL parses (machine checked at parse)"
            Left e -> failC "obj-parse-a32" e
        , case rel of
            Right o
              | not (null (EL.poRelocs o)) ->
                  pass "obj-parse-rel" ("relocations present: " ++ show (length (EL.poRelocs o)))
              | otherwise -> failC "obj-parse-rel" "expected relocations in caller.o"
            Left e -> failC "obj-parse-rel" e
        , case t32 of
            Right o ->
              let th = [EL.symName s | s <- EL.poSymbols o
                                     , EL.symType s == EL.sttFunc
                                     , EL.symValue s .&. 1 == 1]
              in if "thumb7" `elem` th
                   then pass "obj-thumb-bit0" "STT_FUNC thumb7 carries bit 0 in .o symtab"
                   else failC "obj-thumb-bit0" ("no odd STT_FUNC thumb7; funcs: " ++ short (show th))
            Left e -> failC "obj-thumb-bit0" e
        ]
      wordChecks <- return $ case a32 of
        Left e -> [failC "obj-words" e]
        Right o -> case textSection o of
          Left e -> [failC "obj-words" e]
          Right bytes ->
            let words32 = leWords bytes
                want =
                  [ case encodeInstr (IMov False C_AL (Gpr 0) (OpImm 42)) of
                      Just (Just (EWord w)) -> w
                      _ -> 0xDEAD0001
                  , case encodeInstr (IBxReg (Gpr 14)) of
                      Just (Just (EWord w)) -> w
                      _ -> 0xDEAD0002
                  ]
            in [ if take 2 words32 == want
                   then pass "obj-encoder-diff" "clang .text words equal encodeInstr words"
                   else failC "obj-encoder-diff"
                          ("clang=" ++ show (take 2 words32) ++ " encoder=" ++ show want)
               ]
      linkChecks <- return $ case rel of
        Left e -> [failC "obj-link" e]
        Right o ->
          let textIdx = [EL.secIndex s | s <- EL.poSections o, EL.secName s == ".text"]
          in case textIdx of
            (ti : _) ->
              let linked = EL.linkObject o [(ti, 0x10000)]
                    (`Map.lookup` Map.fromList [("ext_func", 0x20000)]) (const Nothing)
                  -- Independent oracle: pinned rts/linker/Elf.c R_ARM_CALL.
                  -- A = signExtend32(26, imm24<<2) = -8 for as-emitted
                  -- 0xEBFFFFFE; result = (S+A)-P with NO extra -8 (AAELF
                  -- 4.6.1.1: PC-bias compensation is the producer's job).
                  -- S=0x20000, P=0x10000 -> result 0xFFF8 -> 0xEB003FFE.
                  wantPatch = EL.AppliedPatch ti 0 0xEB003FFE
                  formula = applyReloc RK_CALL (SymInfo 0x20000 False) 0x10000 (-8) 0xEBFFFFFE
              in [ case linked of
                     Right ([p], []) | p == wantPatch ->
                       pass "obj-link" ("CALL patch matches RTS linker: " ++ short (show p))
                     other -> failC "obj-link"
                       ("want Right ([AppliedPatch " ++ show ti ++ " 0 0xEB003FFE],[]), got "
                         ++ short (show other))
                 , case formula of
                     Patched 0xEB003FFE ->
                       pass "obj-call-formula" "applyReloc CALL follows RTS-linker math"
                     other -> failC "obj-call-formula"
                       ("want Patched 0xEB003FFE, got " ++ short (show other))
                 ]
            [] -> [failC "obj-link" "no .text section"]
      -- Execute the equivalent lane on the oracle: mov r0,#42; bx lr.
      let lane = [ILabel "entry", IMov False C_AL (Gpr 0) (OpImm 42), IBxReg regLr]
          execRes = do
            prog <- loadProc 0x10000 lane [] (Map.empty :: Map.Map String HostFn)
            let (cpu, stop) = runProc prog "entry" 40000 [] (Map.empty :: Mem)
            case stop of
              SR_Finished -> case cpuErr cpu of
                Nothing -> Right (readReg cpu 0)
                Just e -> Left e
              _ -> Left ("stop: " ++ show stop)
      oracleChecks <- return
        [ case execRes of
            Right 42 -> pass "obj-oracle-exec" "oracle runs mov42 lane: r0 == 42"
            Right v -> failC "obj-oracle-exec" ("r0 = " ++ show v)
            Left e -> failC "obj-oracle-exec" e
        ]
      return (asmChecks ++ diffChecks ++ wordChecks ++ linkChecks ++ oracleChecks)

-- ---------------------------------------------------------------------------
-- DWARF .cfi assembly and live density measurement.
-- ---------------------------------------------------------------------------

dwarfCheck :: String -> FilePath -> IO [LiveCheck]
dwarfCheck clang dir = do
  let src = dir </> "dwarf.s"
      obj = dir </> "dwarf.o"
      body = unlines
        ( [ ".syntax unified", ".arch armv7-a", ".text"
          , ".global dwarf_fn", ".type dwarf_fn, %function"
          , "dwarf_fn:"
          ]
          ++ map Dw.pprCfi Dw.framePrologue
          ++ [ "push {r11, lr}", "mov r11, sp", "mov r0, #1"
             , "mov sp, r11", "pop {r11, pc}"
             , Dw.pprCfi Dw.CfiEndProc
             ]
        )
  writeFile src body
  (code, _, err) <- runQuiet clang ["--target=armv7a-linux-gnueabihf", "-c", src, "-o", obj] ""
  return
    [ if ".cfi_offset 14" `isInfixOf` body
        then pass "dwarf-cfi-text" "prologue reports lr at DWARF 14"
        else failC "dwarf-cfi-text" "lr offset directive missing"
    , if ok code then pass "dwarf-cfi-asm" ".cfi prologue assembles for ARMv7-A"
        else failC "dwarf-cfi-asm" (short err)
    ]

densityCheck :: String -> FilePath -> IO [LiveCheck]
densityCheck clang dir = do
  let cSrc = dir </> "dens.c"
      a32S = dir </> "dens-a32.s"
      t32S = dir </> "dens-t32.s"
      body = "int dens(int x) { int s = 0; for (int i = 0; i < 8; i++) s += x + i; return s; }\n"
  writeFile cSrc body
  (c1, _, e1) <- runQuiet clang
    ["--target=armv7a-linux-gnueabihf", "-O1", "-S", cSrc, "-o", a32S] ""
  (c2, _, e2) <- runQuiet clang
    ["--target=armv7a-linux-gnueabihf", "-O1", "-mthumb", "-S", cSrc, "-o", t32S] ""
  if not (ok c1 && ok c2)
    then return [failC "density-asm" (short (e1 ++ e2))]
    else do
      a32 <- readFile a32S
      t32 <- readFile t32S
      let countInsns = length . filter isIns . lines
          isIns ln = "\t" `isPrefixOf` ln
            && not ("." `isPrefixOf` dropWhile (== '\t') ln)
          na = countInsns a32
          nt = countInsns t32
          model = TG.compareIsas (TG.Proc "dens" 6 2)
      return
        [ if na > 0 && nt > 0
            then pass "density-live" ("insns a32=" ++ show na ++ " t32=" ++ show nt)
            else failC "density-live" "empty instruction counts"
        , if TG.repA32 model == 32 && TG.repT32 model == 20
            then pass "density-model" "pure model: 8 insns -> 32B A32, 20B T32"
            else failC "density-model" ("model mismatch: " ++ short (show model))
        ]

-- ---------------------------------------------------------------------------
-- Main.
-- ---------------------------------------------------------------------------

main :: IO ()
main = do
  clang <- envOr "CLANG" "clang"
  srcRoot <- envOr "GHC_PINNED_SRC" "/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source"
  buildBase <- envOr "ARM32_LIVE_BUILD" ".build/arm32-live"
  createDirectoryIfMissing True buildBase
  mapM_ (createDirectoryIfMissing True)
    [ buildBase </> "soft", buildBase </> "obj"
    , buildBase </> "dwarf", buildBase </> "dens"]
  patchCs <- fmap concat $
    forM (zip [1 :: Int ..] patchFiles) $ \(i, pf) ->
      patchCheck srcRoot buildBase i pf
  matrixCs <- fmap concat (forM clangVariants (matrixCheck clang))
  softCs <- softFloatCheck clang (buildBase </> "soft")
  lrCs <- lrAuditCheck srcRoot
  objCs <- objectChecks clang (buildBase </> "obj")
  dwarfCs <- dwarfCheck clang (buildBase </> "dwarf")
  densCs <- densityCheck clang (buildBase </> "dens")
  let groups =
        [ ("patches", patchCs)
        , ("clang-matrix", matrixCs)
        , ("softfloat", softCs)
        , ("lraudit", lrCs)
        , ("objects", objCs)
        , ("dwarf", dwarfCs)
        , ("density", densCs)
        ]
      allCs = concatMap snd groups
      total = length allCs
      fails = [(n, d) | (n, False, d) <- allCs]
  mapM_ (\(n, d) -> hPutStrLn stderr ("FAIL " ++ n ++ ": " ++ d)) fails
  putStrLn ("arm32-phase0-live: " ++ show (total - length fails) ++ "/" ++ show total ++ " checks passed")
  mapM_
    (\(g, cs) -> putStrLn ("  " ++ g ++ ": " ++ show (length (filter (\(_, b, _) -> b) cs)) ++ "/" ++ show (length cs)))
    groups
  when (not (null fails)) exitFailure
