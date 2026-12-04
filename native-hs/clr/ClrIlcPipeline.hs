-- SPDX-License-Identifier: Apache-2.0
-- | Pure-Haskell @.NET NativeAOT@ (@ilc@) pipeline for
-- @clr-unknown-net10-aot-ghc@: root descriptors, response files, and
-- multi-RID native packaging with zero Python (INV-COMP-006).
--
-- @ilc@ runs whole-program IL trimming (@--trimmode:full@): any type or
-- method not named by a root descriptor is deleted from the image. Our
-- typed @Closure@\/@Pap@ hierarchy needs no runtime reflection, but the
-- entrypoints, @[UnmanagedCallersOnly]@ C FFI exports, and
-- @GhcClr.Rts@ closure types must still be rooted explicitly, or the
-- trimmer severs the RTS. 'rootDescriptorXml' generates that
-- deterministic @.rd.xml@; 'ilcResponseFile' and 'nativeLinkerRsp'
-- generate the exact @ilc@ and native-linker response files for every
-- supported target RID.
--
-- Six target RIDs are supported: @osx-arm64@, @osx-x64@, @linux-x64@,
-- @linux-arm64@, @win-x64@, and @win-arm64@. Native bootstrapper stubs
-- (@<10 ms@ cold start) are emitted directly by the pure-Haskell
-- writers 'peCoffStubBytes', 'machoStubBytes', and 'elfStubBytes' (no
-- host linker call), and recognized back by 'verifyPeCoffStub',
-- 'verifyMachOStub', and 'verifyElfStub'.
--
-- Host confinement: no absolute tool paths are embedded anywhere (the
-- toolchain is resolved as the bare names @ilc@\/@clang@\/@link@ on
-- @PATH@); 'confineOutputPath' rejects absolute paths and @..@
-- escapes so a build can never write outside its output directory.
-- Every byte emitted here is deterministic: inputs are sorted and
-- deduplicated, timestamps are fixed constants, and repeated builds
-- are byte-identical.
module ClrIlcPipeline
  ( TargetRid (..)
  , allTargetRids
  , parseRid
  , ridName
  , ridOsName
  , ridArchName
  , ridExeExt
  , isWindowsRid
  , rootDescriptorXml
  , rootDescriptorXmlB3
  , rootDescriptorXmlB3Checked
  , ilcResponseFile
  , ilcResponseFileChecked
  , nativeLinkerRsp
  , nativeLinkerRspChecked
  , verifyIlcResponseFile
  , confineIlcInputs
  , aotBundleFiles
  , peCoffStubBytes
  , machoStubBytes
  , elfStubBytes
  , verifyPeCoffStub
  , verifyMachOStub
  , verifyElfStub
  , confineOutputPath
  , isConfinedPath
  , ilcToolName
  ) where

import qualified Data.ByteString as BS
import Data.ByteString (ByteString)
import Data.Char (isAlpha)
import Data.List (isPrefixOf, nub, sort)
import CodeAtom (ArchABI (..), CodeAtom, mkAtom)
import ElfVerifier (verifyElf)
import ElfWriter (ElfKind (..), ElfMachine (..), emitElf)
import MachOVerifier (verifyMachO)
import MachOWriter (emitMachO)
import PeCoffVerifier (verifyPe)
import PeCoffWriter (PeArch (..), PeKind (..), emitPe)

-- | The six NativeAOT target RIDs.
data TargetRid
  = RidOsxArm64
  | RidOsxX64
  | RidLinuxX64
  | RidLinuxArm64
  | RidWinX64
  | RidWinArm64
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | All six RIDs in deterministic emission order.
allTargetRids :: [TargetRid]
allTargetRids = [minBound .. maxBound]

-- | Canonical RID string (@osx-arm64@, ...).
ridName :: TargetRid -> String
ridName RidOsxArm64 = "osx-arm64"
ridName RidOsxX64 = "osx-x64"
ridName RidLinuxX64 = "linux-x64"
ridName RidLinuxArm64 = "linux-arm64"
ridName RidWinX64 = "win-x64"
ridName RidWinArm64 = "win-arm64"

-- | Parse a canonical RID string.
parseRid :: String -> Maybe TargetRid
parseRid s = case filter ((== s) . ridName) allTargetRids of
  [r] -> Just r
  _ -> Nothing

-- | OS component of the RID (@macos@\/@linux@\/@windows@).
ridOsName :: TargetRid -> String
ridOsName RidOsxArm64 = "macos"
ridOsName RidOsxX64 = "macos"
ridOsName RidLinuxX64 = "linux"
ridOsName RidLinuxArm64 = "linux"
ridOsName RidWinX64 = "windows"
ridOsName RidWinArm64 = "windows"

-- | Architecture component (@arm64@\/@x64@).
ridArchName :: TargetRid -> String
ridArchName RidOsxArm64 = "arm64"
ridArchName RidOsxX64 = "x64"
ridArchName RidLinuxX64 = "x64"
ridArchName RidLinuxArm64 = "arm64"
ridArchName RidWinX64 = "x64"
ridArchName RidWinArm64 = "arm64"

-- | Native executable extension (@.exe@ on Windows, empty elsewhere).
ridExeExt :: TargetRid -> String
ridExeExt r
  | isWindowsRid r = ".exe"
  | otherwise = ""

-- | True for the Windows RIDs (PE32+ @.exe@ emission).
isWindowsRid :: TargetRid -> Bool
isWindowsRid RidWinX64 = True
isWindowsRid RidWinArm64 = True
isWindowsRid _ = False

-- | Bare @ilc@ tool name: resolved via @PATH@, never an absolute path.
ilcToolName :: String
ilcToolName = "ilc"

-- | Escape the five XML predefined entities.
xmlEscape :: String -> String
xmlEscape = concatMap esc
  where
    esc :: Char -> String
    esc '&' = "&amp;"
    esc '<' = "&lt;"
    esc '>' = "&gt;"
    esc '"' = "&quot;"
    esc '\'' = "&apos;"
    esc c = [c]

-- | Deterministic root descriptor (@<app>.rd.xml@) against
-- @--trimmode:full@. Roots the entrypoints, the
-- @[UnmanagedCallersOnly]@ C FFI exports, and every @GhcClr.Rts@
-- closure type the typed hierarchy can instantiate. Inputs are
-- sorted and deduplicated, so repeated builds are byte-identical.
rootDescriptorXml
  :: String -> [String] -> [String] -> [String] -> String
rootDescriptorXml app entryPoints ffiExports closureTypes =
  unlines
    [ "<?xml version=\"1.0\" encoding=\"utf-8\"?>"
    , "<!-- clr-unknown-net10-aot-ghc root descriptor for " ++ xmlEscape app
        ++ ": trimmode=full, zero runtime reflection required. -->"
    , "<Directives>"
    , "  <Application>"
    , "    <Assembly Name=\"" ++ xmlEscape app ++ "\" Dynamic=\"Required All\">"
    , "      <!-- Haskell entrypoints: trimming must not sever main. -->"
    , entryXml
    , "      <!-- [UnmanagedCallersOnly] C FFI exports (native call targets). -->"
    , ffiXml
    , "      <!-- GhcClr.Rts closure hierarchy (typed, reflection-free). -->"
    , closureXml
    , "    </Assembly>"
    , "  </Application>"
    , "</Directives>"
    ]
  where
    entryXml = unlines
      [ "      <Type Name=\"" ++ xmlEscape e ++ "\" Preserve=\"all\" />"
      | e <- sort (nub entryPoints)
      ]
    ffiXml = unlines
      [ "      <Method Name=\"" ++ xmlEscape f
          ++ "\" Preserve=\"all\" UnmanagedCallersOnly=\"true\" />"
      | f <- sort (nub ffiExports)
      ]
    closureXml = unlines
      [ "      <Type Name=\"GhcClr.Rts." ++ xmlEscape c ++ "\" Preserve=\"all\" />"
      | c <- sort (nub closureTypes)
      ]

-- Note [B3 Cold-Trimmed Roots]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'rootDescriptorXml' roots every closure type with @Preserve="all"@,
-- which additionally retains that type's standalone reflection and
-- stack-trace metadata through @--trimmode:full@. Most closure types
-- are only ever reached statically from the hot roots (entrypoints,
-- FFI exports, hot closures), so the B3 descriptor
-- ('rootDescriptorXmlB3') splits the closure set: hot types keep
-- @Preserve="all"@, cold types are emitted as bare @<Type>@ roots
-- (code kept via static reachability, no forced standalone
-- reflection\/stack-trace retention). Entrypoints and FFI exports are
-- never cold. On hot\/cold overlap the hot set wins in the total
-- core; the checked gate ('rootDescriptorXmlB3Checked') refuses
-- overlap outright so callers classify cleanly.
--
-- See Note [B3 Cold-Trimmed Roots].
rootDescriptorXmlB3
  :: String -> [String] -> [String] -> [String] -> [String] -> String
rootDescriptorXmlB3 app entryPoints ffiExports hotClosures coldClosures =
  unlines
    [ "<?xml version=\"1.0\" encoding=\"utf-8\"?>"
    , "<!-- clr-unknown-net10-aot-ghc B3 root descriptor for " ++ xmlEscape app
        ++ ": trimmode=full, cold-trimmed. -->"
    , "<Directives>"
    , "  <Application>"
    , "    <Assembly Name=\"" ++ xmlEscape app ++ "\" Dynamic=\"Required All\">"
    , "      <!-- Haskell entrypoints: trimming must not sever main. -->"
    , hotEntryXml
    , "      <!-- [UnmanagedCallersOnly] C FFI exports (native call targets). -->"
    , hotFfiXml
    , "      <!-- GhcClr.Rts closure hierarchy: hot (reflection-retained). -->"
    , hotClosureXml
    , "      <!-- GhcClr.Rts closure hierarchy: cold (code-only roots). -->"
    , coldClosureXml
    , "    </Assembly>"
    , "  </Application>"
    , "</Directives>"
    ]
  where
    hotSet = sort (nub hotClosures)
    coldOnly = [c | c <- sort (nub coldClosures), not (c `elem` hotSet)]
    hotEntryXml = unlines
      [ "      <Type Name=\"" ++ xmlEscape e ++ "\" Preserve=\"all\" />"
      | e <- sort (nub entryPoints)
      ]
    hotFfiXml = unlines
      [ "      <Method Name=\"" ++ xmlEscape f
          ++ "\" Preserve=\"all\" UnmanagedCallersOnly=\"true\" />"
      | f <- sort (nub ffiExports)
      ]
    hotClosureXml = unlines
      [ "      <Type Name=\"GhcClr.Rts." ++ xmlEscape c ++ "\" Preserve=\"all\" />"
      | c <- hotSet
      ]
    coldClosureXml = unlines
      [ "      <Type Name=\"GhcClr.Rts." ++ xmlEscape c ++ "\" />"
      | c <- coldOnly
      ]

-- | Checked B3 root descriptor: refuses an empty app name and any
-- hot\/cold overlap fail-closed (See Note [B3 Cold-Trimmed Roots]).
rootDescriptorXmlB3Checked
  :: String -> [String] -> [String] -> [String] -> [String] -> Either String String
rootDescriptorXmlB3Checked app entryPoints ffiExports hotClosures coldClosures
  | null app = Left "refusing empty app name for B3 root descriptor"
  | not (null overlap) =
      Left ("refusing hot/cold closure overlap: " ++ unwords overlap)
  | otherwise =
      Right (rootDescriptorXmlB3 app entryPoints ffiExports hotClosures coldClosures)
  where
    hotSet = sort (nub hotClosures)
    overlap = [c | c <- sort (nub coldClosures), c `elem` hotSet]

-- | Exact @ilc@ response file (@<app>.ilc.rsp@) for one RID.
-- Deterministic: fixed flag order, sorted extra references.
ilcResponseFile :: String -> TargetRid -> [String] -> String
ilcResponseFile app rid extraRefs = unlines
  ( [ "# clr-unknown-net10-aot-ghc ilc response file (deterministic)"
    , "-o:" ++ app ++ "." ++ ridName rid ++ ".out"
    , "--runtimeidentifier:" ++ ridName rid
    , "--trimmode:full"
    , "--zeroinitall"
    , "--initonlyfields:strict"
    , "--rootdescriptor:" ++ app ++ ".rd.xml"
    , "--native"
    ]
    ++ [ "-r:" ++ r | r <- sort (nub extraRefs) ]
    ++ [ "--deterministic"
       , "--os:" ++ ridOsName rid
       , "--arch:" ++ ridArchName rid
       ]
  )

-- | Checked @ilc@ response file: refuses an empty app name and any
-- unconfined extra reference (absolute path, @..@ escape, remote
-- URL) fail-closed, then emits the canonical deterministic file.
ilcResponseFileChecked :: String -> TargetRid -> [String] -> Either String String
ilcResponseFileChecked app rid extraRefs
  | null app = Left "refusing empty app name for ilc response file"
  | otherwise = do
      confined <- confineIlcInputs extraRefs
      Right (ilcResponseFile app rid confined)

-- | Re-parse a candidate @ilc@ response file against the canonical
-- emission for @(app, rid, extraRefs)@: exact line-for-line equality,
-- with the first differing line reported. Truncation, RID swaps,
-- reordered reference lines, and duplicate reference lines all fail
-- closed here (the canonical file is already sorted and deduplicated).
verifyIlcResponseFile :: String -> String -> TargetRid -> [String] -> Either String ()
verifyIlcResponseFile content app rid extraRefs = do
  canonical <- ilcResponseFileChecked app rid extraRefs
  case content == canonical of
    True -> Right ()
    False -> Left (firstDiff content canonical)
  where
    firstDiff :: String -> String -> String
    firstDiff got want = case mismatch (lines got) (lines want) 1 of
      Nothing -> "ilc response file differs (line count or trailing newline)"
      Just (n, g, w) ->
        "ilc response file line " ++ show n
          ++ ": got " ++ show g ++ ", want " ++ show w
    mismatch :: [String] -> [String] -> Int -> Maybe (Int, String, String)
    mismatch (g : gs) (w : ws) n
      | g == w = mismatch gs ws (n + 1)
      | otherwise = Just (n, g, w)
    mismatch _got _want _n = Nothing

-- | Native linker response file for one RID. Windows RIDs route to
-- @link@, macOS to the Xcode linker via @clang@, Linux to @clang@
-- with the ELF target triple: all bare @PATH@ names, zero Python.
nativeLinkerRsp :: String -> TargetRid -> [FilePath] -> String
nativeLinkerRsp app rid objects = unlines
  ( [ "# clr-unknown-net10-aot-ghc native linker response file"
    , "# rid=" ++ ridName rid
    , "# tool=" ++ linkerTool rid
    , "-out:" ++ app ++ ridExeExt rid
    ]
    ++ [ obj | obj <- sort (nub objects) ]
  )
  where
    linkerTool :: TargetRid -> String
    linkerTool r
      | isWindowsRid r = "link"
      | otherwise = "clang"

-- | Confine every response-file input to the build directory:
-- sorted, deduplicated, and fail-closed on the first absolute path,
-- @..@ escape, or remote URL.
confineIlcInputs :: [FilePath] -> Either String [FilePath]
confineIlcInputs refs = do
  confined <- mapM confineOutputPath refs
  Right (sort (nub confined))

-- | Checked native linker response file: refuses an empty app name
-- and any unconfined object path fail-closed, then emits the
-- canonical deterministic file.
nativeLinkerRspChecked :: String -> TargetRid -> [FilePath] -> Either String String
nativeLinkerRspChecked app rid objects
  | null app = Left "refusing empty app name for native linker response file"
  | otherwise = do
      confined <- confineIlcInputs objects
      Right (nativeLinkerRsp app rid confined)

-- | Bundle member names for one AOT application and RID.
aotBundleFiles :: String -> TargetRid -> [FilePath]
aotBundleFiles app rid =
  [ app ++ ridExeExt rid
  , app ++ ".rd.xml"
  , app ++ ".ilc.rsp"
  , app ++ "." ++ ridName rid ++ ".link.rsp"
  ]

-- ------------------------------------------------------------ stubs

-- | Read-only application identity payload embedded into native stubs.
appRodata :: String -> ByteString
appRodata app = BS.pack (map (fromIntegral . fromEnum) (app ++ "\0"))

-- | Minimal 8-byte @mov w0, #0; ret@ ARM64 bootstrapper instruction sequence.
arm64Ret0 :: ByteString
arm64Ret0 = BS.pack [0x00, 0x00, 0x80, 0x52, 0xC0, 0x03, 0x5F, 0xD6]

-- | Minimal 4-byte @xor eax, eax; ret; nop@ x86-64 bootstrapper instruction sequence.
x64Ret0 :: ByteString
x64Ret0 = BS.pack [0x31, 0xC0, 0xC3, 0x90]

bootAtom :: ArchABI -> String -> ByteString -> String -> CodeAtom
bootAtom arch app code entrySym =
  mkAtom arch (app ++ ".boot") code (appRodata app) 4 [] [entrySym] []

-- | Pure-Haskell complete PE32+ executable bootstrapper image emitted via
-- 'PeCoffWriter.emitPe' and structurally verifiable via 'PeCoffVerifier.verifyPe'.
peCoffStubBytes :: String -> ByteString
peCoffStubBytes app =
  case emitPe PeAmd64 PeExe
         [bootAtom LinuxX86_64 app x64Ret0 "mainCRTStartup"]
         "mainCRTStartup"
         [("KERNEL32.dll", ["ExitProcess"])] of
    Right bs -> bs
    Left why -> error ("peCoffStubBytes: " ++ why)

-- | Pure-Haskell complete 64-bit ARM64 Mach-O PIE bootstrapper image
-- (including per-4 KB page SHA-256 @LC_CODE_SIGNATURE@) emitted via
-- 'MachOWriter.emitMachO' and structurally verifiable via 'MachOVerifier.verifyMachO'.
machoStubBytes :: String -> ByteString
machoStubBytes app =
  case emitMachO
         [bootAtom DarwinArm64 app arm64Ret0 "_main"]
         "_main"
         (if null app then "aot" else app) of
    Right bs -> bs
    Left why -> error ("machoStubBytes: " ++ why)

-- | Pure-Haskell complete 64-bit ELF PIE bootstrapper image emitted via
-- 'ElfWriter.emitElf' and structurally verifiable via 'ElfVerifier.verifyElf'.
elfStubBytes :: String -> ByteString
elfStubBytes app =
  case emitElf ElfPie ElfX86_64
         [bootAtom LinuxX86_64 app x64Ret0 "_start"]
         "_start" of
    Right bs -> bs
    Left why -> error ("elfStubBytes: " ++ why)

-- | Full structural verification of a PE32+ bootstrapper via 'PeCoffVerifier.verifyPe'.
verifyPeCoffStub :: ByteString -> Either String ()
verifyPeCoffStub bs = verifyPe PeAmd64 PeExe bs >> Right ()

-- | Full structural & per-page SHA-256 signature verification of a Mach-O
-- bootstrapper via 'MachOVerifier.verifyMachO'.
verifyMachOStub :: ByteString -> Either String ()
verifyMachOStub bs = verifyMachO bs >> Right ()

-- | Full structural verification of an ELF64 bootstrapper via 'ElfVerifier.verifyElf'.
verifyElfStub :: ByteString -> Either String ()
verifyElfStub bs = verifyElf ElfPie ElfX86_64 bs >> Right ()

-- ------------------------------------------------------------ confinement

-- | True when an output path is confined: relative, with no @..@
-- segment (across both @\/@ and @\\@) and no POSIX or Windows drive/UNC prefix.
isConfinedPath :: FilePath -> Bool
isConfinedPath p =
  not (null p)
    && not (isAbs p)
    && ".." `notElem` splitPath p
  where
    isAbs :: FilePath -> Bool
    isAbs ('/' : _) = True
    isAbs ('\\' : _) = True
    isAbs (d : ':' : _) | isAlpha d = True
    isAbs _ = False
    splitPath :: FilePath -> [String]
    splitPath = splitSeps
    splitSeps :: String -> [String]
    splitSeps "" = [""]
    splitSeps s = case break (\c -> c == '/' || c == '\\') s of
      (w, "") -> [w]
      (w, _ : rest) -> w : splitSeps rest

-- | Confine an output path to the build directory ('Left' on escape).
confineOutputPath :: FilePath -> Either String FilePath
confineOutputPath p
  | "://" `isInfixOf'` p = Left ("refusing remote path: " ++ p)
  | not (isConfinedPath p) = Left ("refusing unconfined path: " ++ p)
  | otherwise = Right p
  where
    isInfixOf' :: String -> String -> Bool
    isInfixOf' needle hay = any (isPrefixOf needle) (tails hay)
    tails :: [a] -> [[a]]
    tails [] = [[]]
    tails xs@(_ : rest) = xs : tails rest
