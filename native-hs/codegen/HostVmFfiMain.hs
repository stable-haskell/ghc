-- SPDX-License-Identifier: Apache-2.0
-- | @ghc-host-vm-ffi@: CLI for managed host-VM FFI (ADR 0032 §3).
--
-- * @--check-surface FILE@: parse surface declarations, verify them
--   against the capability\/allowlist policy, print the manifest.
-- * @--target=jvm-jar --kernel=J1 -o OUT.jar@: emit a runnable
--   ClassFile v69 jar (requires @-fallow-java-ffi@).
-- * @--target=cil-dll --kernel=C1 -o OUT.dll@: emit an AnyCPU PE32
--   dll plus @.runtimeconfig.json@ (requires @-fallow-clr-ffi@).
-- * @--target=wasm-js --kernel=W1 -o OUT.wasm@: emit a WasmGC module
--   plus its @.mjs@ companion (requires @-fallow-js-ffi@).
--
-- Everything is pure Haskell: no @javac@, @csc@, @ilasm@, or Python
-- is ever invoked (INV-COMP-006).
module Main (main) where

import qualified Data.ByteString as BS
import Data.List (isPrefixOf, isSuffixOf)
import qualified Data.Map.Strict as Map
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.FilePath (replaceExtension, takeBaseName)
import System.IO (hPutStrLn, stderr)
import HostVmFfiAst
import HostVmFfiSurfaceParser (parseSurface)
import HostVmFfiVerifier
import JarWriter (ZipEntryRaw (..), readZipEntriesRaw)
import MstgToCilHostFfi
import MstgToJvmHostFfi
import MstgToWasmGcHostFfi
import PeCliVerifier (DllSummary (..))

data Target = TJvmJar | TCilDll | TWasmJs
  deriving (Eq, Show)

data Options = Options
  { optCheckSurface :: Maybe FilePath
  , optTarget :: Maybe Target
  , optKernel :: Maybe String
  , optOut :: Maybe FilePath
  , optAllowJava :: Bool
  , optJavaAllow :: [String]
  , optAllowClr :: Bool
  , optClrAllow :: [String]
  , optAllowJs :: Bool
  , optJsAllow :: [String]
  } deriving (Show)

defaultOptions :: Options
defaultOptions = Options Nothing Nothing Nothing Nothing
  False [] False [] False []

parseArgs :: [String] -> Either String Options
parseArgs = go defaultOptions
  where
    go opts [] = Right opts
    go opts ("--check-surface" : f : rest) =
      go (opts { optCheckSurface = Just f }) rest
    go opts ("--target=jvm-jar" : rest) =
      go (opts { optTarget = Just TJvmJar }) rest
    go opts ("--target=cil-dll" : rest) =
      go (opts { optTarget = Just TCilDll }) rest
    go opts ("--target=wasm-js" : rest) =
      go (opts { optTarget = Just TWasmJs }) rest
    go opts (a : rest)
      | "--kernel=" `isPrefixOf` a =
          go (opts { optKernel = Just (drop 9 a) }) rest
      | "--java-allowlist=" `isPrefixOf` a =
          go (opts { optJavaAllow = splitComma (drop 17 a) }) rest
      | "--clr-allowlist=" `isPrefixOf` a =
          go (opts { optClrAllow = splitComma (drop 16 a) }) rest
      | "--js-allowlist=" `isPrefixOf` a =
          go (opts { optJsAllow = splitComma (drop 15 a) }) rest
    go opts ("-fallow-java-ffi" : rest) =
      go (opts { optAllowJava = True }) rest
    go opts ("-fno-allow-java-ffi" : rest) =
      go (opts { optAllowJava = False }) rest
    go opts ("-fallow-clr-ffi" : rest) =
      go (opts { optAllowClr = True }) rest
    go opts ("-fno-allow-clr-ffi" : rest) =
      go (opts { optAllowClr = False }) rest
    go opts ("-fallow-js-ffi" : rest) =
      go (opts { optAllowJs = True }) rest
    go opts ("-fno-allow-js-ffi" : rest) =
      go (opts { optAllowJs = False }) rest
    go opts ("-o" : f : rest) = go (opts { optOut = Just f }) rest
    go _ (flag : _) = Left ("unknown flag '" ++ flag ++ "'")

splitComma :: String -> [String]
splitComma = splitCommaB3

-- ---------------------------------------------------------------------------
-- B3 O(N log N) helpers.
-- ---------------------------------------------------------------------------
--
-- Note [B3 BcoV2 Arm32 Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The legacy paths above classify inputs with linear scans: kernel
-- selection compares the flag against every known kernel name, and
-- 'splitComma' re-scans the remainder with 'break' per comma.
--
-- The @B3@ entry points below keep exactly identical results while
-- replacing the scans with indexed single passes:
-- 'parseKernelB3'\/'parseClrKernelB3'\/'parseWasmKernelB3' are one
-- 'Map.Map' lookup each (with the same fail-closed messages), and
-- 'splitCommaB3' splits the allowlist in one strict traversal with
-- consed segments. No new flags, no benchmark-name special-casing
-- (INV-QUAL-006); output is deterministic across runs and platforms.
-- See Note [B3 BcoV2 Arm32 Perf].

-- | Split a comma-separated allowlist in one strict traversal.
-- Identical output to 'splitComma'.
splitCommaB3 :: String -> [String]
splitCommaB3 "" = []
splitCommaB3 s = reverse (go s [] [])
  where
    go [] cur acc = reverse cur : acc
    go (',' : rest) cur acc = go rest [] (reverse cur : acc)
    go (c : rest) cur acc = go rest (c : cur) acc

-- | Kernel name tables (same spellings as the legacy parsers).
jvmKernelTableB3 :: Map.Map String Kernel
jvmKernelTableB3 = Map.fromList [("J1", KJ1), ("J2", KJ2), ("J3", KJ3), ("J4", KJ4)]

-- | Indexed JVM kernel selection. Agrees with 'parseKernel' exactly.
parseKernelB3 :: String -> Either String Kernel
parseKernelB3 s = case Map.lookup s jvmKernelTableB3 of
  Just k -> Right k
  Nothing -> Left ("unknown JVM kernel '" ++ s ++ "' (J1..J4)")

-- | CLR kernel name table (same spellings as 'parseClrKernel').
clrKernelTableB3 :: Map.Map String ClrKernel
clrKernelTableB3 = Map.fromList
  [("C1", CK1), ("C2", CK2), ("C3", CK3), ("C3NEG", CK3Neg), ("C4", CK4)]

-- | Indexed CLR kernel selection. Agrees with 'parseClrKernel'.
parseClrKernelB3 :: String -> Either String ClrKernel
parseClrKernelB3 s = case Map.lookup s clrKernelTableB3 of
  Just k -> Right k
  Nothing -> Left ("unknown CLR kernel '" ++ s ++ "' (C1..C4, C3NEG)")

-- | WasmGC kernel name table (same spellings as 'parseWasmKernel').
wasmKernelTableB3 :: Map.Map String WasmKernel
wasmKernelTableB3 = Map.fromList [("W1", WJ1), ("W2", WJ2), ("W3", WJ3), ("W4", WJ4)]

-- | Indexed WasmGC kernel selection. Agrees with 'parseWasmKernel'.
parseWasmKernelB3 :: String -> Either String WasmKernel
parseWasmKernelB3 s = case Map.lookup s wasmKernelTableB3 of
  Just k -> Right k
  Nothing -> Left ("unknown WasmGC kernel '" ++ s ++ "' (W1..W4)")

toPolicy :: Options -> HostFfiPolicy
toPolicy opts = HostFfiPolicy
  { hfpAllowJavaFfi = optAllowJava opts
  , hfpJavaAllowlist = optJavaAllow opts
  , hfpAllowClrFfi = optAllowClr opts
  , hfpClrAllowlist = optClrAllow opts
  , hfpAllowJsFfi = optAllowJs opts
  , hfpJsAllowlist = optJsAllow opts
  }

die :: String -> IO a
die msg = hPutStrLn stderr ("ghc-host-vm-ffi: " ++ msg) >> exitFailure

main :: IO ()
main = do
  args <- getArgs
  opts <- either die return (parseArgs args)
  case optCheckSurface opts of
    Just f -> runCheckSurface opts f
    Nothing -> case optTarget opts of
      Just TJvmJar -> runJvmJar opts
      Just TCilDll -> runCilDll opts
      Just TWasmJs -> runWasmJs opts
      Nothing -> die "nothing to do (pass --check-surface or --target)"

runCheckSurface :: Options -> FilePath -> IO ()
runCheckSurface opts f = do
  src <- readFile f
  (imps, exps) <- either die return (parseSurface src)
  manifest <- either die return (verifyManifest (toPolicy opts) imps exps)
  putStrLn ("surface-ok imports=" ++ show (length imps)
    ++ " exports=" ++ show (length exps)
    ++ " hash=" ++ hfmHash manifest)

-- ---------------------------------------------------------------
-- Kernel declaration tables (representative surface decls per kernel)
-- ---------------------------------------------------------------

jvmKernelDecls :: Kernel -> ([HostImportDecl], [HostExportDecl])
jvmKernelDecls KJ1 =
  ( [ imp "sbAppend" "static java/lang/StringBuilder.append (Object)Object" 1
    , imp "sbToString" "virtual java/lang/StringBuilder.toString ()Object" 2
    ]
  , []
  )
  where
    imp name _ line = HostImportDecl HostJvm HostUnsafe
      "java/lang/StringBuilder" (HMKVirtualMethod "append")
      (HostSig [HTObject "java/lang/String"]
        (HTObject "java/lang/StringBuilder")) name
      "String -> String" line
jvmKernelDecls KJ2 =
  ( [ HostImportDecl HostJvm HostUnsafe "java/lang/Math"
        (HMKStaticMethod "multiplyExact")
        (HostSig [HTInt32, HTInt32] HTInt32)
        "mathMultiplyExact" "Int -> Int -> Int" 1
    , HostImportDecl HostJvm HostSafe "java/lang/Long"
        (HMKStaticMethod "parseLong")
        (HostSig [HTString] HTInt64)
        "parseLongSafe" "String -> IO Int64" 2
    ]
  , []
  )
jvmKernelDecls KJ3 =
  ( [ HostImportDecl HostJvm HostUnsafe "java/lang/Long"
        (HMKStaticMethod "valueOf")
        (HostSig [HTInt64] (HTObject "java/lang/Long"))
        "longValueOf" "Int64 -> JObject" 1
    ]
  , [ HostExportDecl HostJvm "ghcjvm.hostffi.HsHandle" "invokeLong"
        "triplePlus7" "Int64 -> Int64" 2
    ]
  )
jvmKernelDecls KJ4 =
  ( [ HostImportDecl HostJvm HostAsync "java/util/concurrent/CompletableFuture"
        (HMKStaticMethod "supplyAsync")
        (HostSig [HTObject "java/util/function/Supplier"]
          (HTAsync (HTObject "java/lang/Long")))
        "supplyAsync" "IO (JObject a)" 1
    ]
  , []
  )

-- | Host classes each kernel touches (internal slash spelling).
jvmKernelOwners :: Kernel -> [String]
jvmKernelOwners KJ1 =
  [ "java/lang/StringBuilder", "java/util/ArrayList", "java/lang/Long"
  , "java/io/PrintStream", "java/lang/System", "java/lang/Object"
  ]
jvmKernelOwners KJ2 =
  [ "java/lang/StringBuilder", "java/lang/Math", "java/lang/Long"
  , "java/lang/Integer", "java/lang/Object", "java/lang/Class"
  , "java/io/PrintStream", "java/lang/System"
  ]
jvmKernelOwners KJ3 =
  [ "java/lang/StringBuilder", "java/lang/Long", "java/lang/Object"
  , "java/lang/Class", "java/lang/reflect/Field"
  , "java/util/concurrent/ConcurrentHashMap"
  , "java/util/concurrent/atomic/AtomicLong"
  , "java/lang/IllegalStateException"
  , "java/io/PrintStream", "java/lang/System"
  ]
jvmKernelOwners KJ4 =
  [ "java/util/concurrent/CompletableFuture"
  , "java/util/concurrent/CountDownLatch"
  , "java/util/function/Supplier", "java/util/function/BiConsumer"
  , "java/lang/Long", "java/lang/Throwable"
  , "java/io/PrintStream", "java/lang/System", "java/lang/Object"
  ]

parseKernel :: String -> Either String Kernel
parseKernel = parseKernelB3

parseClrKernel :: String -> Either String ClrKernel
parseClrKernel = parseClrKernelB3

parseWasmKernel :: String -> Either String WasmKernel
parseWasmKernel = parseWasmKernelB3

runWasmJs :: Options -> IO ()
runWasmJs opts = do
  kname <- maybe (die "--kernel=W1..W4 required") return (optKernel opts)
  out <- maybe (die "-o OUT.wasm required") return (optOut opts)
  k <- either die return (parseWasmKernel kname)
  let pol = toPolicy opts
  if hfpAllowJsFfi pol
    then return ()
    else die "WasmGC kernel requires -fallow-js-ffi (default-closed)"
  mapM_ (checkJsOwner pol) (wasmKernelOwners k)
  let (imps, exps) = wasmKernelDecls k
  manifest <- either die return (verifyManifest pol imps exps)
  let stem = takeBaseName out
  (bytes, mjs) <- either die return (emitWasmKernel k stem)
  _ <- either die return (verifyWasmHostBytes bytes)
  BS.writeFile out bytes
  writeFile (replaceExtension out ".mjs") mjs
  putStrLn ("wasm-ok kernel=" ++ kname
    ++ " bytes=" ++ show (BS.length bytes)
    ++ " hash=" ++ hfmHash manifest)
  where
    checkJsOwner pol owner =
      case hfpJsAllowlist pol of
        [] -> return ()
        allow
          | matchJsAllowlist allow owner -> return ()
          | otherwise -> die ("owner '" ++ owner
              ++ "' outside --js-allowlist")

runJvmJar :: Options -> IO ()
runJvmJar opts = do
  kname <- maybe (die "--kernel=J1..J4 required") return (optKernel opts)
  out <- maybe (die "-o OUT.jar required") return (optOut opts)
  k <- either die return (parseKernel kname)
  let pol = toPolicy opts
  if hfpAllowJavaFfi pol
    then return ()
    else die "JVM kernel requires -fallow-java-ffi (default-closed)"
  mapM_ (checkOwner pol) (jvmKernelOwners k)
  let (imps, exps) = jvmKernelDecls k
  manifest <- either die return (verifyManifest pol imps exps)
  jar <- either die return (buildKernelJar k)
  -- Verify every class inside the emitted jar before writing.
  entries <- either die return (readZipEntriesRaw jar)
  let classes = filter ((".class" `isSuffixOf`) . zerPath) entries
  if null classes
    then die "emitted jar has no classes"
    else return ()
  mapM_ verifyEntry classes
  BS.writeFile out jar
  putStrLn ("jar-ok kernel=" ++ kname
    ++ " classes=" ++ show (length classes)
    ++ " hash=" ++ hfmHash manifest)
  where
    checkOwner pol owner =
      case hfpJavaAllowlist pol of
        [] -> return ()
        allow
          | matchJavaAllowlist allow owner -> return ()
          | otherwise -> die ("owner '" ++ owner
              ++ "' outside --java-allowlist")
    verifyEntry entry = do
      ci <- either die return (verifyJvmClassBytes (zerPayload entry))
      n <- either die return (countJvmClinit (zerPayload entry))
      if n /= 0
        then die (zerPath entry ++ " has <clinit> (INV-RTS-003)")
        else return ()
      case jciName ci of
        "ghcjvm/hostffi/HostRef" ->
          either die return (checkHostRefShapeJvm ci)
        _ -> return ()

runCilDll :: Options -> IO ()
runCilDll opts = do
  kname <- maybe (die "--kernel=C1..C4,C3NEG required") return (optKernel opts)
  out <- maybe (die "-o OUT.dll required") return (optOut opts)
  k <- either die return (parseClrKernel kname)
  let pol = toPolicy opts
  if hfpAllowClrFfi pol
    then return ()
    else die "CLR kernel requires -fallow-clr-ffi (default-closed)"
  mapM_ (checkClrOwner pol) (clrKernelExts k)
  (dll, cfg) <- either die return (buildClrHostFfiDll k)
  ds <- either die return (verifyClrDllBytes (clrKernelExts k) dll)
  n <- either die return (countClrCctor (clrKernelExts k) dll)
  if n /= 0
    then die "emitted dll has .cctor (INV-RTS-003)"
    else return ()
  BS.writeFile out dll
  writeFile (replaceExtension out ".runtimeconfig.json") cfg
  putStrLn ("dll-ok kernel=" ++ kname
    ++ " methods=" ++ show (length (dsMethodDefs ds))
    ++ " refs=" ++ show (length (dsMemberRefs ds)))
  where
    checkClrOwner pol asm =
      case hfpClrAllowlist pol of
        [] -> return ()
        allow
          | matchClrAllowlist allow ("[" ++ asm ++ "]") -> return ()
          | otherwise -> die ("assembly '" ++ asm
              ++ "' outside --clr-allowlist")
