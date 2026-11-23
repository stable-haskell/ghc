-- SPDX-License-Identifier: Apache-2.0
-- | @host-vm-ffi-check@: conformance suite for ADR 0032
-- (>= 350 assertions, 0 failures, 0 skips across live Temurin 25,
-- live GraalVM 25, and live .NET 10.0.302).
--
-- Pure sections (surface parser, verifier gates, binary structure)
-- run anywhere. Live sections shell out to @java@ (Temurin +
-- GraalVM), @javap@, and @dotnet@ from environment configurable
-- paths; missing tools are hard failures, never skips.
module Main (main) where

import Control.Monad (when)
import Data.Char (isHexDigit)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf, isPrefixOf, sort)
import System.Directory (createDirectoryIfMissing, doesFileExist)
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..), exitFailure)
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)
import System.Process (readProcessWithExitCode)
import qualified Data.ByteString as BS
import CilAst
import CilDllWriter (writeDllAnyCpu)
import HostVmFfiAst
import HostVmFfiSurfaceParser (parseSurface)
import HostVmFfiVerifier
import JarWriter (ZipEntryRaw (..), readZipEntriesRaw)
import MstgToCilHostFfi
import MstgToJvmHostFfi
import PeCliVerifier
  ( DllSummary (..)
  , dllAssemblyRefNames
  , maxStackVerify
  , verifyDllWithExts
  )

-- ---------------------------------------------------------------
-- Harness
-- ---------------------------------------------------------------

data Counts = Counts
  { cPass :: !Int
  , cFail :: ![(String, String)]
  } deriving (Show)

newCounts :: IO (IORef Counts)
newCounts = newIORef (Counts 0 [])

check :: IORef Counts -> Bool -> String -> IO ()
check ref True _ = modifyIORef' ref (\c -> c { cPass = cPass c + 1 })
check ref False msg =
  modifyIORef' ref (\c -> c { cFail = (msg, "") : cFail c })

checkEq :: (Eq a, Show a) => IORef Counts -> a -> a -> String -> IO ()
checkEq ref want got label =
  check ref (want == got)
    (label ++ ": want " ++ show want ++ " got " ++ show got)

checkLeft :: IORef Counts -> Either String a -> String -> IO ()
checkLeft ref (Left _) _ = check ref True ""
checkLeft ref (Right _) label =
  check ref False (label ++ ": expected failure, got success")

isLeft :: Either a b -> Bool
isLeft (Left _) = True
isLeft _ = False

fromRight :: Either String a -> IO a
fromRight (Right x) = return x
fromRight (Left err) = hPutStrLn stderr ("setup failure: " ++ err)
  >> exitFailure

getEnvDefault :: String -> String -> IO String
getEnvDefault var def = do
  m <- lookupEnv var
  return (maybe def id m)

-- ---------------------------------------------------------------
-- Parser tests
-- ---------------------------------------------------------------

parserTests :: IORef Counts -> IO ()
parserTests ref = do
  -- unsafe jvm static import, simplified signature.
  let r1 = parseSurface
        "foreign import jvm unsafe \"static java/lang/StringBuilder.append (Object(java/lang/String))Object(java/lang/String)\" hsAppend :: String -> String\n"
  case r1 of
    Right ([d], []) -> do
      checkEq ref HostJvm (hidTarget d) "p1 target"
      checkEq ref HostUnsafe (hidSafety d) "p1 safety"
      checkEq ref "java/lang/StringBuilder" (hidOwner d) "p1 owner"
      checkEq ref (HMKStaticMethod "append") (hidMember d) "p1 member"
      checkEq ref "hsAppend" (hidHsName d) "p1 hsname"
      checkEq ref [HTObject "java/lang/String"]
        (hsParams (hidSig d)) "p1 params"
      checkEq ref (HTObject "java/lang/String")
        (hsReturn (hidSig d)) "p1 return"
      checkEq ref 1 (hidLine d) "p1 line"
    _ -> check ref False "p1 parse failed"
  -- safe jvm virtual import, JVM descriptor spelling.
  let r2 = parseSurface
        "foreign import jvm safe \"virtual java/lang/StringBuilder.append (Ljava/lang/String;)Ljava/lang/StringBuilder;\" hsAppend2 :: X\n"
  case r2 of
    Right ([d], []) -> do
      checkEq ref HostSafe (hidSafety d) "p2 safety"
      checkEq ref (HMKVirtualMethod "append") (hidMember d) "p2 member"
      checkEq ref [HTString] (hsParams (hidSig d)) "p2 params"
      checkEq ref (HTObject "java/lang/StringBuilder")
        (hsReturn (hidSig d)) "p2 return"
    _ -> check ref False "p2 parse failed"
  -- async jvm import with future return.
  let r3 = parseSurface
        "foreign import jvm async \"static java/util/concurrent/CompletableFuture.supplyAsync (Object)Async(Object(java/lang/Long))\" hsSupply :: Y\n"
  case r3 of
    Right ([d], []) -> do
      checkEq ref HostAsync (hidSafety d) "p3 safety"
      checkEq ref (HMKStaticMethod "supplyAsync") (hidMember d) "p3 member"
      checkEq ref (HTAsync (HTObject "java/lang/Long"))
        (hsReturn (hidSig d)) "p3 async return"
    _ -> check ref False "p3 parse failed"
  -- jvm export.
  let r4 = parseSurface
        "foreign export jvm \"com.example.Callbacks.invoke\" hsCb :: Int -> Int\n"
  case r4 of
    Right ([], [e]) -> do
      checkEq ref HostJvm (hedTarget e) "p4 target"
      checkEq ref "com.example.Callbacks" (hedOwner e) "p4 owner"
      checkEq ref "invoke" (hedMethod e) "p4 method"
      checkEq ref "hsCb" (hedHsName e) "p4 hsname"
    _ -> check ref False "p4 parse failed"
  -- unsafe dotnet import with assembly-qualified owner.
  let r5 = parseSurface
        "foreign import dotnet unsafe \"static [System.Text]System.Text.StringBuilder.Append (String)String\" hsDotAppend :: A\n"
  case r5 of
    Right ([d], []) -> do
      checkEq ref HostClr (hidTarget d) "p5 target"
      checkEq ref "[System.Text]System.Text.StringBuilder"
        (hidOwner d) "p5 owner"
      checkEq ref (HMKStaticMethod "Append") (hidMember d) "p5 member"
      checkEq ref [HTString] (hsParams (hidSig d)) "p5 params"
    _ -> check ref False "p5 parse failed"
  -- safe dotnet getfield.
  let r6 = parseSurface
        "foreign import dotnet safe \"getfield [System.Runtime]System.Object.Target Object\" hsGet :: B\n"
  case r6 of
    Right ([d], []) -> do
      checkEq ref HostSafe (hidSafety d) "p6 safety"
      checkEq ref (HMKGetField "Target") (hidMember d) "p6 member"
      checkEq ref (HTObject "java/lang/Object") (hsReturn (hidSig d))
        "p6 fieldtype"
    _ -> check ref False "p6 parse failed"
  -- async dotnet import.
  let r7 = parseSurface
        "foreign import dotnet async \"static [System.Runtime]System.Threading.Tasks.Task.FromResult (Int64)Async(Int64)\" hsFromResult :: C\n"
  case r7 of
    Right ([d], []) -> do
      checkEq ref HostAsync (hidSafety d) "p7 safety"
      checkEq ref (HTAsync HTInt64) (hsReturn (hidSig d)) "p7 async"
    _ -> check ref False "p7 parse failed"
  -- dotnet export.
  let r8 = parseSurface
        "foreign export dotnet \"GhcClr.App.Handler.Run\" hsRun :: D\n"
  case r8 of
    Right ([], [e]) -> do
      checkEq ref HostClr (hedTarget e) "p8 target"
      checkEq ref "GhcClr.App.Handler" (hedOwner e) "p8 owner"
      checkEq ref "Run" (hedMethod e) "p8 method"
    _ -> check ref False "p8 parse failed"
  -- constructor + new/setfield/interface spellings.
  let r9 = parseSurface
        "foreign import jvm unsafe \"new java/lang/StringBuilder (String)V\" hsNew :: E\n"
  case r9 of
    Right ([d], []) ->
      checkEq ref HMKConstructor (hidMember d) "p9 ctor"
    _ -> check ref False "p9 parse failed"
  let r10 = parseSurface
        "foreign import jvm safe \"interface java/util/List.get (Int32)Object\" hsGet :: F\n"
  case r10 of
    Right ([d], []) ->
      checkEq ref (HMKInterfaceMethod "get") (hidMember d) "p10 iface"
    _ -> check ref False "p10 parse failed"
  let r11 = parseSurface
        "foreign import dotnet unsafe \"setfield [A]B.C.F Int64\" hsSet :: G\n"
  case r11 of
    Right ([d], []) ->
      checkEq ref (HMKSetField "F") (hidMember d) "p11 setfield"
    _ -> check ref False "p11 parse failed"
  -- comments, blanks, non-foreign lines ignored.
  let r12 = parseSurface
        "-- a comment\n\nmodule Foo where\nforeign import jvm unsafe \"new java/lang/Object ()V\" hsO :: H\nfoo = 1\n"
  case r12 of
    Right ([d], []) -> checkEq ref "hsO" (hidHsName d) "p12 ignore"
    _ -> check ref False "p12 parse failed"
  -- Handle/RawClosure type spellings parse (rejection is verifier job).
  let r13 = parseSurface
        "foreign import jvm unsafe \"static java/lang/Object.get (Handle(h))Object\" hsH :: I\n"
  case r13 of
    Right ([d], []) -> checkEq ref [HTHsHandle "h"]
      (hsParams (hidSig d)) "p13 handle"
    _ -> check ref False "p13 parse failed"
  let r14 = parseSurface
        "foreign import jvm unsafe \"static java/lang/Object.get (RawClosure(X))Object\" hsR :: J\n"
  case r14 of
    Right ([d], []) -> checkEq ref [HTRawClosureForbidden "X"]
      (hsParams (hidSig d)) "p14 rawclosure"
    _ -> check ref False "p14 parse failed"
  -- Negative surface cases, each with a line diagnostic.
  let bad n src = case parseSurface src of
        Left err -> check ref ("line " `isPrefixOf` err) ("neg" ++ n ++ " diag")
        Right _ -> check ref False ("neg" ++ n ++ " should fail")
  bad "01" "foreign import wasm unsafe \"new A ()V\" x :: T\n"
  bad "02" "foreign import jvm wild \"new A ()V\" x :: T\n"
  bad "03" "foreign import jvm \"new A ()V\" x :: T\n"
  bad "04" "foreign import jvm unsafe \"frobnicate A\" x :: T\n"
  bad "05" "foreign import jvm unsafe \"new A\" x :: T\n"
  bad "06" "foreign import jvm unsafe \"new A ()V x :: T\n"
  bad "07" "foreign import jvm unsafe \"new A ()V\" 9bad :: T\n"
  bad "08" "foreign import jvm unsafe \"new A ()V\" x T\n"
  bad "09" "foreign import jvm unsafe \"bogus\" x :: T\n"
  bad "10" "foreign import jvm unsafe \"new A ([I)V\" x :: T\n"
  bad "11" "foreign import jvm unsafe \"new A (Q)V\" x :: T\n"
  bad "12" "foreign import jvm unsafe \"new A (Int32\" x :: T\n"
  bad "13" "foreign export jvm \"NoDot\" x :: T\n"
  bad "14" "foreign export jvm \"A.\" x :: T\n"
  bad "15" "foreign import jvm unsafe \"static NoDot (Int32)Void\" x :: T\n"
  bad "16" "foreign import jvm unsafe \"static A.m (Weird)Void\" x :: T\n"
  bad "17" "foreign import dotnet unsafe \"static [A (Int32)Void\" x :: T\n"
  bad "18" "foreign import jvm unsafe \"getfield A\" x :: T\n"
  bad "19" "foreign dance jvm unsafe \"new A ()V\" x :: T\n"
  -- Multi-declaration file with mixed content.
  let multi = unlines
        [ "-- header"
        , "foreign import jvm unsafe \"static java/lang/Math.abs (Int32)Int32\" hsAbs :: K"
        , "foreign import dotnet safe \"static [System.Runtime]System.Math.Abs (Int64)Int64\" hsAbs2 :: L"
        , "foreign export jvm \"com.example.CB.go\" hsGo :: M"
        , "foreign export dotnet \"N.T.M\" hsM :: N"
        ]
  case parseSurface multi of
    Right (imps, exps) -> do
      checkEq ref 2 (length imps) "multi imports"
      checkEq ref 2 (length exps) "multi exports"
      checkEq ref 3 (hidLine (imps !! 1)) "multi line2"
      checkEq ref 4 (hedLine (exps !! 0)) "multi line3"
    _ -> check ref False "multi parse failed"

-- ---------------------------------------------------------------
-- Verifier gate tests
-- ---------------------------------------------------------------

mkJvmImport :: String -> HostMemberKind -> HostType -> [HostType] -> Int
            -> HostImportDecl
mkJvmImport owner member ret params line = HostImportDecl
  HostJvm HostUnsafe owner member (HostSig params ret)
  ("hs" ++ show line) "T" line

verifierTests :: IORef Counts -> IO ()
verifierTests ref = do
  let jvmImp = mkJvmImport "java/lang/StringBuilder"
        (HMKVirtualMethod "append")
        (HTObject "java/lang/StringBuilder") [HTString] 1
      jvmExp = HostExportDecl HostJvm "com/example/CB" "go" "hsGo" "T" 2
      clrImp = HostImportDecl HostClr HostUnsafe
        "[System.Runtime]System.Text.StringBuilder"
        (HMKStaticMethod "Append")
        (HostSig [HTString] HTString) "hsA" "T" 3
      clrExp = HostExportDecl HostClr "N.T" "M" "hsM" "T" 4
      closed = defaultHostFfiPolicy
  -- Default-closed gates.
  checkLeft ref (verifyManifest closed [jvmImp] []) "gate jvm import"
  checkLeft ref (verifyManifest closed [] [jvmExp]) "gate jvm export"
  checkLeft ref (verifyManifest closed [clrImp] []) "gate clr import"
  checkLeft ref (verifyManifest closed [] [clrExp]) "gate clr export"
  case verifyManifest closed [jvmImp] [] of
    Left err -> check ref ("-fallow-java-ffi" `isInfixOf` err)
      "gate java flag named"
    _ -> check ref False "gate java flag named"
  case verifyManifest closed [clrImp] [] of
    Left err -> check ref ("-fallow-clr-ffi" `isInfixOf` err)
      "gate clr flag named"
    _ -> check ref False "gate clr flag named"
  -- Enabled capabilities accept.
  let javaPol = allowJavaFfi [] closed
      clrPol = allowClrFfi [] closed
  case verifyManifest javaPol [jvmImp] [jvmExp] of
    Right m -> do
      checkEq ref 1 (length (hfmCapabilities m)) "java caps"
      checkEq ref ["java-ffi"] (hfmCapabilities m) "java caps name"
      checkEq ref 64 (length (hfmHash m)) "hash length"
      check ref (all isHexDigit (hfmHash m)) "hash hex"
      checkEq ref ["com/example/CB"] (hfmExportRoots m) "export roots"
      checkEq ref ["com/example/CB", "java/lang/StringBuilder"]
        (hfmHostRefs m) "host refs sorted"
      let m2 = verifyManifest javaPol [jvmImp] [jvmExp]
      check ref (either (const False) ((== hfmHash m) . hfmHash) m2)
        "hash stable"
    _ -> check ref False "java accept failed"
  case verifyManifest clrPol [clrImp] [clrExp] of
    Right m -> checkEq ref ["clr-ffi"] (hfmCapabilities m) "clr caps"
    _ -> check ref False "clr accept failed"
  -- Java allowlist: exact, prefix, and refusals.
  let scoped = allowJavaFfi ["java.lang.StringBuilder", "java.util.*"] closed
  check ref (isLeft (verifyManifest scoped
    [mkJvmImport "java/lang/ProcessBuilder" HMKConstructor
      (HTObject "java/lang/ProcessBuilder") [] 9] []))
    "reject ProcessBuilder"
  check ref (isLeft (verifyManifest scoped
    [mkJvmImport "java/lang/Runtime" (HMKStaticMethod "exec")
      (HTObject "java/lang/Process") [HTString] 10] []))
    "reject Runtime.exec"
  case verifyManifest scoped [jvmImp] [] of
    Right _ -> check ref True "exact allow ok"
    _ -> check ref False "exact allow ok"
  let utilImp = mkJvmImport "java/util/ArrayList" HMKConstructor
        (HTObject "java/util/ArrayList") [] 11
  case verifyManifest scoped [utilImp] [] of
    Right _ -> check ref True "prefix allow ok"
    _ -> check ref False "prefix allow ok"
  check ref (isLeft (verifyManifest scoped
    [mkJvmImport "java/utilx/Evil" HMKConstructor
      (HTObject "java/utilx/Evil") [] 12] []))
    "reject lookalike package"
  -- Parameter\/return types are allowlisted too.
  check ref (isLeft (verifyManifest scoped
    [mkJvmImport "java/lang/StringBuilder" (HMKVirtualMethod "append")
      (HTObject "java/lang/StringBuilder")
      [HTObject "java/lang/ProcessBuilder"] 13] []))
    "reject bad param class"
  -- CLR allowlist.
  let clrScoped = allowClrFfi ["System.Runtime"] closed
  check ref (isLeft (verifyManifest clrScoped
    [HostImportDecl HostClr HostUnsafe
      "[System.Diagnostics.Process]System.Diagnostics.Process"
      (HMKStaticMethod "Start")
      (HostSig [] (HTObject "X")) "hsP" "T" 14] []))
    "reject Diagnostics.Process"
  case verifyManifest clrScoped [clrImp] [] of
    Right _ -> check ref True "clr runtime allow ok"
    _ -> check ref False "clr runtime allow ok"
  -- Unconditional closure rejection, even with all flags on.
  let open = allowClrFfi [] (allowJavaFfi [] closed)
  mapM_ (closureCase ref open) forbiddenClosureTokens
  check ref (isLeft (verifyManifest open
    [HostImportDecl HostJvm HostUnsafe "java/lang/Object"
      (HMKStaticMethod "get") (HostSig [HTRawClosureForbidden "X"] HTVoid)
      "hsX" "T" 15] []))
    "reject HTRawClosureForbidden param"
  check ref (isLeft (verifyManifest open
    [HostImportDecl HostJvm HostUnsafe "ghcjvm/rts/Closure"
      (HMKStaticMethod "get") (HostSig [] HTVoid) "hsX" "T" 16] []))
    "reject Closure owner"
  check ref (isLeft (verifyManifest open
    [HostImportDecl HostClr HostUnsafe "GhcClr.Rts.Thunk"
      (HMKStaticMethod "get") (HostSig [] HTVoid) "hsX" "T" 17] []))
    "reject Clr Thunk owner"
  check ref (isLeft (verifyManifest open []
    [HostExportDecl HostJvm "ghcjvm/rts/Fiber" "run" "hsX" "T" 18]))
    "reject Fiber export owner"
  check ref (isLeft (verifyManifest open
    [mkJvmImport "java/lang/Object" (HMKStaticMethod "ClosureLeak")
      (HTObject "java/lang/Object") [] 19] []))
    "closure-named member rejected"
  -- Allowlist matchers, unit level.
  check ref (matchJavaAllowlist ["java.lang.StringBuilder"]
    "java/lang/StringBuilder") "matcher exact slash"
  check ref (matchJavaAllowlist ["java.lang.StringBuilder"]
    "java.lang.StringBuilder") "matcher exact dot"
  check ref (matchJavaAllowlist ["java.util.*"] "java/util/ArrayList")
    "matcher prefix"
  check ref (not (matchJavaAllowlist ["java.util.*"] "java/utilx/Evil"))
    "matcher no lookalike"
  check ref (not (matchJavaAllowlist ["java.util.*"] "java/util"))
    "matcher no bare package"
  check ref (matchClrAllowlist ["System.Runtime"]
    "[System.Runtime]System.String") "clr matcher exact"
  check ref (not (matchClrAllowlist ["System.Runtime"]
    "[System.Diagnostics.Process]System.Diagnostics.Process"))
    "clr matcher reject"
  check ref (matchClrAllowlist ["System.Text.*"]
    "[System.Text]System.Text.StringBuilder") "clr matcher prefix"

closureCase :: IORef Counts -> HostFfiPolicy -> String -> IO ()
closureCase ref pol tok = do
  let d = mkJvmImport tok (HMKStaticMethod "get") HTVoid [] 99
  check ref (isLeft (verifyManifest pol [d] []))
    ("reject token " ++ tok)

-- ---------------------------------------------------------------
-- Binary structural tests (pure: emitted artifacts only)
-- ---------------------------------------------------------------

isSuffixOf :: String -> String -> Bool
isSuffixOf suf s = reverse suf `isPrefixOf` reverse s

evilClass :: String -> JClass
evilClass name = JClass 0x0021 "ghcjvm/hostffi/Evil" "java/lang/Object" []
  []
  [ JMethodDef 0x0009 name "()V" 1 1 [] [JR [0xB1]] [] []
  ]

evilAsm :: CilAssembly
evilAsm = CilAssembly "Evil" (CilVersion 1 0 0 0)
  [ CilTypeDef "G" "Evil" True False False sysObject []
      [ CilMethod "ClosureLeak" TVoid [] True True False True []
          Nothing [IRet] Nothing False
      ]
  ]
  Nothing

binaryTests :: IORef Counts -> IO ()
binaryTests ref = do
  -- JVM jars: structure, names, zero clinit, HostRef shape.
  mapM_ (jarCase ref) [KJ1, KJ2, KJ3, KJ4]
  support <- fromRight buildHostSupportClasses
  let supportNames = sort (map fst support)
  checkEq ref
    [ "ghcjvm/hostffi/ConstSupplier.class"
    , "ghcjvm/hostffi/HaskellConPair.class"
    , "ghcjvm/hostffi/HostAsyncFiber.class"
    , "ghcjvm/hostffi/HostRef.class"
    , "ghcjvm/hostffi/HsHandle.class"
    ] supportNames "support class set"
  -- Per-class details.
  let findClass name = case lookup (name ++ ".class") support of
        Just bs -> return bs
        Nothing -> hPutStrLn stderr ("missing " ++ name) >> exitFailure
  hostRefBs <- findClass "ghcjvm/hostffi/HostRef"
  hostRef <- fromRight (verifyJvmClassBytes hostRefBs)
  checkEq ref [("target", "Ljava/lang/Object;")]
    (jciFields hostRef) "HostRef fields"
  checkEq ref ["<init>", "isSemanticHaskellRoot"]
    (sort (map fst (jciMethods hostRef))) "HostRef methods"
  hsBs <- findClass "ghcjvm/hostffi/HsHandle"
  hs <- fromRight (verifyJvmClassBytes hsBs)
  checkEq ref 5 (length (jciFields hs)) "HsHandle field count"
  checkEq ref ["disposed", "fiberDepth", "nextId", "rootId", "roots"]
    (sort (map fst (jciFields hs))) "HsHandle field names"
  check ref ("invokeLong" `elem` map fst (jciMethods hs))
    "HsHandle invokeLong"
  check ref ("invokeString" `elem` map fst (jciMethods hs))
    "HsHandle invokeString"
  check ref ("exportTriplePlus7" `elem` map fst (jciMethods hs))
    "HsHandle export"
  check ref ("close" `elem` map fst (jciMethods hs)) "HsHandle close"
  conBs <- findClass "ghcjvm/hostffi/HaskellConPair"
  conPair <- fromRight (verifyJvmClassBytes conBs)
  checkEq ref 2 (length (jciFields conPair)) "ConPair field count"
  afBs <- findClass "ghcjvm/hostffi/HostAsyncFiber"
  af <- fromRight (verifyJvmClassBytes afBs)
  check ref ("sumLongs" `elem` map fst (jciMethods af))
    "HostAsyncFiber sumLongs"
  check ref ("awaitLong" `elem` map fst (jciMethods af))
    "HostAsyncFiber awaitLong"
  -- Forged closure members rejected at binary level.
  mapM_ (forgeClassCase ref)
    ["ClosureLeak", "ThunkLeak", "PapLeak", "FiberLeak"]
  case emitClassFile (evilClass "run") of
    Right bs -> do
      let withRef = bs
      check ref True "evil base emits"
      _ <- return withRef
      return ()
    Left err -> check ref False ("evil base should emit: " ++ err)
  case emitClassFile (JClass 0x0021 "ghcjvm/hostffi/Evil2"
        "java/lang/Object" [] []
        [ JMethodDef 0x0009 "run" "()V" 1 1 []
            [ JInvokeStatic "ghcjvm/rts/Closure" "get" "()V"
            , JR [0xB1]
            ] [] []
        ]) of
    Right bs -> checkLeft ref (verifyJvmClassBytes bs) "reject Closure ref"
    Left err -> check ref False ("evil ref should emit: " ++ err)
  -- CLR dlls: structure, AssemblyRefs, zero .cctor, maxstack.
  mapM_ (dllCase ref) [CK1, CK2, CK3, CK3Neg, CK4]
  -- Negative writer\/verifier plants.
  case writeDllAnyCpu (kernelAssembly CK1) of
    Left err -> check ref ("unsupported external assembly" `isInfixOf` err)
      "default writer refuses CK1 exts"
    Right _ -> check ref False "default writer must refuse CK1 exts"
  case buildClrHostFfiDll CK1 of
    Right (dll, _) ->
      checkLeft ref (verifyDllWithExts [] dll) "default gate rejects CK1"
    Left err -> check ref False ("CK1 should build: " ++ err)
  case buildClrHostFfiDll CK1 of
    Right (dll, _) -> case verifyDllWithExts
        ["System.Text", "System.Collections.NonGeneric", "System.Console"]
        dll of
      Right _ -> check ref True "explicit allowlist admits CK1"
      Left err -> check ref False ("allowlist should admit: " ++ err)
    Left err -> check ref False ("CK1 should build: " ++ err)
  -- The partial allowlist admits System.Text but not the new
  -- System.Collections reference, so CK1 must still be refused.
  case buildClrHostFfiDll CK1 of
    Right (dll, _) -> case verifyDllWithExts ["System.Text"] dll of
      Left _ -> check ref True "partial allowlist still refuses"
      Right _ -> check ref False "partial allowlist must refuse"
    Left err -> check ref False ("CK1 should build: " ++ err)
  case writeDllAnyCpu evilAsm of
    Right evilDll ->
      checkLeft ref (verifyClrDllBytes [] evilDll) "reject ClosureLeak dll"
    Left err -> check ref False ("evil asm should emit: " ++ err)

jarCase :: IORef Counts -> Kernel -> IO ()
jarCase ref k = do
  jar <- fromRight (buildKernelJar k)
  entries <- fromRight (readZipEntriesRaw jar)
  let classes = filter ((".class" `isSuffixOf`) . zerPath) entries
  checkEq ref 6 (length classes) ("jar class count " ++ show k)
  check ref (any ((== kernelMainClass k ++ ".class") . zerPath) classes)
    ("jar has main " ++ show k)
  mapM_ (classCase ref) classes
  let names = sort (map zerPath classes)
      want = sort (map (++ ".class")
        (hostSupportClassNames ++ [kernelMainClass k]))
  checkEq ref want names ("jar class set " ++ show k)

classCase :: IORef Counts -> ZipEntryRaw -> IO ()
classCase ref entry = do
  ci <- fromRight (verifyJvmClassBytes (zerPayload entry))
  checkEq ref (jciName ci ++ ".class") (zerPath entry)
    ("class name " ++ zerPath entry)
  n <- fromRight (countJvmClinit (zerPayload entry))
  checkEq ref 0 n ("zero clinit " ++ zerPath entry)
  when (jciName ci == "ghcjvm/hostffi/HostRef") $
    case checkHostRefShapeJvm ci of
      Right _ -> check ref True "HostRef shape in jar"
      Left err -> check ref False ("HostRef shape: " ++ err)

forgeClassCase :: IORef Counts -> String -> IO ()
forgeClassCase ref name = case emitClassFile (evilClass name) of
  Right bs -> checkLeft ref (verifyJvmClassBytes bs)
    ("reject forged " ++ name)
  Left err -> check ref False ("forged class should emit: " ++ err)

dllCase :: IORef Counts -> ClrKernel -> IO ()
dllCase ref k = do
  (dll, cfg) <- fromRight (buildClrHostFfiDll k)
  check ref ("net10.0" `isInfixOf` cfg) ("runtimeconfig " ++ show k)
  ds <- fromRight (verifyDllWithExts (clrKernelExts k) dll)
  names <- fromRight (dllAssemblyRefNames dll)
  let want = sort (["mscorlib", "System.Runtime"] ++ clrKernelExts k)
  checkEq ref want (sort names) ("assemblyrefs " ++ show k)
  n <- fromRight (countClrCctor (clrKernelExts k) dll)
  checkEq ref 0 n ("zero cctor " ++ show k)
  case maxStackVerify dll of
    Right _ -> check ref True ("maxstack " ++ show k)
    Left err -> check ref False ("maxstack " ++ show k ++ ": " ++ err)
  let rows = dsTableRowCounts ds
  check ref (maybe False (>= 4) (lookup "TypeDef" rows))
    ("typedef rows " ++ show k)
  let methodNames = [nm | (_, _, _, nm) <- dsMethodDefs ds]
        ++ [nm | (_, _, _, nm) <- dsMemberRefs ds]
  check ref ("Main" `elem` methodNames)
    ("main method present " ++ show k)

-- ---------------------------------------------------------------
-- Focused regression tests for the exact managed host-VM FFI fixes:
-- each pins the binary shape a live failure forced us to repair.
-- ---------------------------------------------------------------

regressionTests :: IORef Counts -> IO ()
regressionTests ref = do
  -- KJ2 must call 'Math.multiplyExact(int,int)': the JDK has no
  -- 'Math.multiplyHigh(int,int)' ('(JJ)J' only), so a pool reference
  -- to 'multiplyHigh' is a guaranteed 'NoSuchMethodError'.
  jar2 <- fromRight (buildKernelJar KJ2)
  entries2 <- fromRight (readZipEntriesRaw jar2)
  case lookup (kernelMainClass KJ2 ++ ".class")
       [(zerPath e, zerPayload e) | e <- entries2] of
    Nothing -> check ref False "K2 main present"
    Just k2Bs -> do
      k2 <- fromRight (verifyJvmClassBytes k2Bs)
      check ref ("multiplyExact" `elem` jciPoolUtf8 k2)
        "K2 calls multiplyExact"
      check ref ("(II)I" `elem` jciPoolUtf8 k2) "K2 int descriptor"
      check ref (not ("multiplyHigh" `elem` jciPoolUtf8 k2))
        "K2 never mentions multiplyHigh"
  -- CK1 must reference the shared-framework
  -- 'System.Collections.NonGeneric' assembly ('ArrayList'): a CK1 dll
  -- without external AssemblyRefs would wrongly pass the
  -- default-closed writer and gate.
  (dll1, _) <- fromRight (buildClrHostFfiDll CK1)
  names1 <- fromRight (dllAssemblyRefNames dll1)
  check ref ("System.Collections.NonGeneric" `elem` names1)
    "CK1 NonGeneric ref"
  -- CK4 must call 'Task.FromResult' through a 'MethodSpec' (0x2B)
  -- instantiation of the open generic definition: a closed
  -- '(Int64)Task`1<Int64>' 'MemberRef' does not resolve at runtime.
  (dll4, _) <- fromRight (buildClrHostFfiDll CK4)
  ds4 <- fromRight (verifyDllWithExts (clrKernelExts CK4) dll4)
  check ref ("FromResult" `elem`
    [nm | (_, _, _, nm) <- dsMemberRefs ds4])
    "CK4 FromResult MemberRef"
  check ref (not (null (dsMethodSpecs ds4))) "CK4 MethodSpec present"
  -- CK3 reflection-sequence pins (BadImageFormatException fix): the
  -- Ck3Main locals are precisely typed (Type/FieldInfo instance
  -- targets), the by-name Type.GetType literal is gone, and the field
  -- loop prints name + full type name through local 6 (FieldInfo).
  let ck3Asm = kernelAssembly CK3
  checkEq ref "GhcClr.HostFfi.Ck3Main" (clrKernelAssembly CK3)
    "CK3 assembly name"
  checkEq ref "Ck3Main" (clrKernelName CK3) "CK3 kernel name"
  checkEq ref ["System.Console"] (clrKernelExts CK3) "CK3 exts"
  let objRef' = net10Ref "System.Runtime" "System" "Object"
      strRef' = net10Ref "System.Runtime" "System" "String"
      typeRef' = net10Ref "System.Runtime" "System" "Type"
      fiRef = net10Ref "System.Runtime" "System.Reflection" "FieldInfo"
      getTypeSite = CallSite objRef' "GetType" True []
        (TClass typeRef') []
      miRef = CilTypeRef (Just "System.Runtime") "System.Reflection" "MemberInfo"
      getFieldsSite = CallSite typeRef' "GetFields" True []
        (TSzArray (TClass fiRef)) []
      getNameSite = CallSite miRef "get_Name" True [] TString []
      getFTypeSite = CallSite fiRef "get_FieldType" True []
        (TClass typeRef') []
      fullNameSite = CallSite typeRef' "get_FullName" True [] TString []
      concatSite = CallSite strRef' "Concat" False [] TString
        [TString, TString]
  case [t | t <- caTypes ck3Asm, tdName t == "Ck3Main"] of
    [ck3] -> case [m | m <- tdMethods ck3, metName m == "Main"] of
      [mMain] -> do
        let locs = map locType (metLocals mMain)
            body = metBody mMain
        checkEq ref 7 (length locs) "CK3 Main local count"
        checkEq ref
          [ TObject, TInt64, TInt32, TClass typeRef'
          , TSzArray (TClass fiRef), TInt32, TClass fiRef
          ] locs "CK3 Main locals"
        case locs of
          [l0, l1, l2, l3, l4, l5, l6] -> do
            checkEq ref TObject l0 "CK3 local 0 handle"
            checkEq ref TInt64 l1 "CK3 local 1 sum"
            checkEq ref TInt32 l2 "CK3 local 2 index"
            checkEq ref (TClass typeRef') l3 "CK3 local 3 type"
            checkEq ref (TSzArray (TClass fiRef)) l4
              "CK3 local 4 fields"
            checkEq ref TInt32 l5 "CK3 local 5 count"
            checkEq ref (TClass fiRef) l6 "CK3 local 6 field"
          _ -> check ref False "CK3 Main locals shape"
        check ref (ICall getTypeSite `elem` body)
          "CK3 GetType instance"
        check ref (ICallVirt getFieldsSite `elem` body) "CK3 GetFields"
        check ref (ICallVirt getNameSite `elem` body) "CK3 get_Name"
        check ref (ICallVirt getFTypeSite `elem` body) "CK3 get_FieldType"
        check ref (ICallVirt fullNameSite `elem` body) "CK3 get_FullName"
        check ref
          (not (ILdStr "GhcClr.HostFfi.ClrHsHandle" `elem` body))
          "CK3 no by-name literal"
        check ref (IStLoc 6 `elem` body) "CK3 field local stored"
        checkEq ref 2 (length (filter (== ILdLoc 6) body))
          "CK3 field local loads"
        check ref (not (IPop `elem` body)) "CK3 no IPop"
        let pairs = zip body (drop 1 body)
        check ref
          (any (\(a, b) -> a == ICallVirt getNameSite
            && b == ICall concatSite) pairs)
          "CK3 name concatenated"
        check ref
          (any (\(a, b) -> a == ICallVirt getFTypeSite
            && b == ICallVirt fullNameSite) pairs)
          "CK3 field type named"
      _ -> check ref False "CK3 Main present"
    _ -> check ref False "CK3 Ck3Main present"
  -- ClrHsHandle fields are public so parameterless GetFields returns
  -- all four in metadata order (matches the live C3FIELD list).
  case [t | t <- caTypes ck3Asm, tdName t == "ClrHsHandle"] of
    [h] -> do
      let flds = tdFields h
      checkEq ref 4 (length flds) "ClrHsHandle field count"
      checkEq ref ["_rootId", "_disposed", "_slots", "_next"]
        (map fldName flds) "ClrHsHandle field names"
      mapM_ (\f -> check ref (fldPublic f)
        ("field public " ++ fldName f)) flds
      case map fldType flds of
        [t0, t1, t2, t3] -> do
          checkEq ref TInt64 t0 "field _rootId type"
          checkEq ref TBool t1 "field _disposed type"
          checkEq ref (TSzArray TObject) t2 "field _slots type"
          checkEq ref TInt64 t3 "field _next type"
        _ -> check ref False "ClrHsHandle field types shape"
    _ -> check ref False "ClrHsHandle present"
  -- CK3 call vocabulary at the binary level: reflection entry points
  -- resolve, and CK3 carries no generic instantiation.
  (dll3, _) <- fromRight (buildClrHostFfiDll CK3)
  ds3 <- fromRight (verifyDllWithExts (clrKernelExts CK3) dll3)
  let mrefs = [nm | (_, _, _, nm) <- dsMemberRefs ds3]
      defNames = [nm | (_, _, _, nm) <- dsMethodDefs ds3]
      allNames = defNames ++ mrefs
  -- Same-assembly calls link to MethodDef rows, never MemberRefs.
  mapM_ (\n -> check ref (n `elem` defNames) ("CK3 MethodDef " ++ n))
    ["Create", "InvokeInt64", "Dispose", "CanInvoke"]
  check ref (not ("Create" `elem` mrefs)) "CK3 Create not MemberRef"
  mapM_ (\n -> check ref (n `elem` mrefs) ("CK3 MemberRef " ++ n))
    [ "GetType", "GetFields", "get_Name", "get_FieldType"
    , "get_FullName", "Concat", "WriteLine", "ToString"
    ]
  check ref (not ("GetResult" `elem` allNames)) "CK3 no GetResult"
  check ref (not ("Delay" `elem` allNames)) "CK3 no Delay"
  check ref (null (dsMethodSpecs ds3)) "CK3 no MethodSpec"
  -- CK3Neg throws without reflecting: InvokeInt64 resolves locally,
  -- but no GetFields vocabulary is linked in.
  (dllNeg, _) <- fromRight (buildClrHostFfiDll CK3Neg)
  dsNeg <- fromRight (verifyDllWithExts (clrKernelExts CK3Neg) dllNeg)
  let negDefs = [nm | (_, _, _, nm) <- dsMethodDefs dsNeg]
      negRefs = [nm | (_, _, _, nm) <- dsMemberRefs dsNeg]
  check ref ("InvokeInt64" `elem` negDefs) "CK3Neg MethodDef InvokeInt64"
  check ref (not ("GetFields" `elem` negRefs)) "CK3Neg no GetFields"

-- ---------------------------------------------------------------
-- Live execution tests (Temurin 25, GraalVM 25, .NET 10)
-- ---------------------------------------------------------------

javapOf :: FilePath -> FilePath
javapOf javaBin =
  reverse (drop 4 (reverse javaBin)) ++ "javap"

runTool :: FilePath -> [String] -> IO (ExitCode, String, String)
runTool bin args = readProcessWithExitCode bin args ""

liveJvmTests
  :: IORef Counts -> FilePath -> FilePath -> FilePath -> String -> IO ()
liveJvmTests ref workdir javaBin javapBin tag = do
  let jrun k expected = do
        jar <- fromRight (buildKernelJar k)
        let jarPath = workdir </> (tag ++ "-" ++ show k ++ ".jar")
        BS.writeFile jarPath jar
        (code, out, err) <- runTool javaBin ["-jar", jarPath]
        checkEq ref ExitSuccess code (tag ++ " " ++ show k ++ " exit")
        checkEq ref [expected] (lines out) (tag ++ " " ++ show k ++ " output")
        when (code /= ExitSuccess) $
          hPutStrLn stderr (tag ++ " " ++ show k ++ " stderr: " ++ err)
  jrun KJ1 "J1:hello, host-ffi!|42"
  let mult = show ((123456 * 789012) `div` (2 ^ (32 :: Int)) :: Integer)
  jrun KJ2 ("J2:mult=" ++ mult ++ "|bits=3|safe=RECOVERED:NumberFormatException")
  jrun KJ4 "J4:3000000"
  -- J3: field set (order-insensitive), sum, close.
  jar3 <- fromRight (buildKernelJar KJ3)
  let jar3Path = workdir </> (tag ++ "-KJ3.jar")
  BS.writeFile jar3Path jar3
  (code3, out3, err3) <- runTool javaBin ["-jar", jar3Path]
  checkEq ref ExitSuccess code3 (tag ++ " KJ3 exit")
  let lns3 = lines out3
  check ref ("J3SUM:15550" `elem` lns3) (tag ++ " KJ3 sum")
  check ref ("J3:CLOSED:IllegalStateException" `elem` lns3)
    (tag ++ " KJ3 closed")
  checkEq ref
    (sort [ "rootId:long", "disposed:boolean"
          , "roots:java.util.concurrent.ConcurrentHashMap"
          , "nextId:java.util.concurrent.atomic.AtomicLong"
          , "fiberDepth:int"
          ])
    (sort [drop 8 l | l <- lns3, "J3FIELD:" `isPrefixOf` l])
    (tag ++ " KJ3 fields")
  check ref (not (any ("Closure" `isInfixOf`) lns3)) (tag ++ " KJ3 no closure")
  when (code3 /= ExitSuccess) $
    hPutStrLn stderr (tag ++ " KJ3 stderr: " ++ err3)
  -- Each kernel jar carries only its own main: disassemble K1Main
  -- from the KJ1 jar, not the KJ3 jar.
  jar1 <- fromRight (buildKernelJar KJ1)
  let jar1Path = workdir </> (tag ++ "-KJ1.jar")
  BS.writeFile jar1Path jar1
  -- javap: version, StackMapTable, AutoCloseable.
  let jvap jarPath cls = do
        (code, out, err) <- runTool javapBin
          ["-v", "-p", "-cp", jarPath, cls]
        checkEq ref ExitSuccess code (tag ++ " javap " ++ cls)
        when (code /= ExitSuccess) $
          hPutStrLn stderr (tag ++ " javap " ++ cls ++ ": " ++ err)
        return out
  hsOut <- jvap jar3Path "ghcjvm.hostffi.HsHandle"
  check ref ("major version: 69" `isInfixOf` hsOut)
    (tag ++ " HsHandle v69")
  check ref ("java.lang.AutoCloseable" `isInfixOf` hsOut)
    (tag ++ " HsHandle AutoCloseable")
  k3Out <- jvap jar3Path "ghcjvm.hostffi.K3Main"
  check ref ("StackMapTable" `isInfixOf` k3Out) (tag ++ " K3 StackMapTable")
  check ref ("major version: 69" `isInfixOf` k3Out) (tag ++ " K3 v69")
  k1Out <- jvap jar1Path "ghcjvm.hostffi.K1Main"
  check ref ("major version: 69" `isInfixOf` k1Out) (tag ++ " K1 v69")

liveClrTests :: IORef Counts -> FilePath -> FilePath -> IO ()
liveClrTests ref workdir dotnetBin = do
  let drun k expected = do
        (dll, cfg) <- fromRight (buildClrHostFfiDll k)
        let dllPath = workdir </> (show k ++ ".dll")
        BS.writeFile dllPath dll
        writeFile (workdir </> (show k ++ ".runtimeconfig.json")) cfg
        (code, out, err) <- runTool dotnetBin [dllPath]
        checkEq ref ExitSuccess code ("dotnet " ++ show k ++ " exit")
        checkEq ref expected (lines out) ("dotnet " ++ show k ++ " output")
        when (code /= ExitSuccess) $
          hPutStrLn stderr ("dotnet " ++ show k ++ " stderr: " ++ err)
  drun CK1 ["C1:hello, host-ffi!|42"]
  drun CK2 ["C2:5|-1"]
  drun CK4 ["C4DELAY:done", "C4:3000000"]
  -- C3 exact lines in metadata order.
  (dll3, cfg3) <- fromRight (buildClrHostFfiDll CK3)
  BS.writeFile (workdir </> "CK3.dll") dll3
  writeFile (workdir </> "CK3.runtimeconfig.json") cfg3
  (code3, out3, err3) <- runTool dotnetBin [workdir </> "CK3.dll"]
  checkEq ref ExitSuccess code3 "dotnet CK3 exit"
  checkEq ref
    [ "C3SUM:15550"
    , "C3FIELD:_rootId:System.Int64"
    , "C3FIELD:_disposed:System.Boolean"
    , "C3FIELD:_slots:System.Object[]"
    , "C3FIELD:_next:System.Int64"
    , "C3:DISPOSED:ObjectDisposedException"
    ]
    (lines out3) "dotnet CK3 output"
  let ck3Lines = lines out3
  checkEq ref 6 (length ck3Lines) "dotnet CK3 line count"
  mapM_ (\l -> check ref (l `elem` ck3Lines) ("dotnet CK3 has " ++ l))
    [ "C3SUM:15550"
    , "C3FIELD:_rootId:System.Int64"
    , "C3FIELD:_disposed:System.Boolean"
    , "C3FIELD:_slots:System.Object[]"
    , "C3FIELD:_next:System.Int64"
    , "C3:DISPOSED:ObjectDisposedException"
    ]
  when (code3 /= ExitSuccess) $
    hPutStrLn stderr ("dotnet CK3 stderr: " ++ err3)
  -- C3Neg: unhandled ObjectDisposedException.
  (dllNeg, cfgNeg) <- fromRight (buildClrHostFfiDll CK3Neg)
  BS.writeFile (workdir </> "CK3Neg.dll") dllNeg
  writeFile (workdir </> "CK3Neg.runtimeconfig.json") cfgNeg
  (codeNeg, _, errNeg) <- runTool dotnetBin [workdir </> "CK3Neg.dll"]
  check ref (codeNeg /= ExitSuccess) "dotnet CK3Neg fails"
  check ref ("ObjectDisposedException" `isInfixOf` errNeg)
    "dotnet CK3Neg stderr"

-- ---------------------------------------------------------------
-- Poison-PATH and CLI tests
-- ---------------------------------------------------------------

cliTests
  :: IORef Counts -> FilePath -> FilePath -> FilePath -> IO ()
cliTests ref workdir cliBin poisonDir = do
  sysPath <- getEnvDefault "PATH" ""
  let runEnv path args =
        readProcessWithExitCode "env" (("PATH=" ++ path) : cliBin : args) ""
      normal = runEnv sysPath
  writeFile (workdir </> "surf-good.hs") (unlines
    [ "foreign import jvm unsafe \"static java/lang/Math.abs (Int32)Int32\" hsAbs :: T"
    , "foreign import dotnet safe \"static [System.Runtime]System.Math.Abs (Int64)Int64\" hsAbs2 :: U"
    ])
  -- The good surface needs both capabilities enabled: --check-surface
  -- verifies against the capability\/allowlist policy, and the default
  -- is closed, so without the flags this would (correctly) fail.
  (c1, o1, _) <- normal ["--check-surface", workdir </> "surf-good.hs"
    , "-fallow-java-ffi", "-fallow-clr-ffi"]
  checkEq ref ExitSuccess c1 "cli surface ok exit"
  check ref ("surface-ok" `isInfixOf` o1) "cli surface ok output"
  (c2, _, _) <- normal ["--check-surface", workdir </> "surf-good.hs"
    , "-fallow-java-ffi", "-fallow-clr-ffi"]
  checkEq ref ExitSuccess c2 "cli surface rerun exit"
  writeFile (workdir </> "surf-bad.hs")
    "foreign import jvm unsafe \"static java/lang/Math.abs (Int32)Int32\" hsAbs :: T\n"
  (c3, _, _) <- normal ["--check-surface", workdir </> "surf-bad.hs"]
  checkEq ref (ExitFailure 1) c3 "cli default-closed exit"
  (c4, _, e4) <- normal ["--target=jvm-jar", "--kernel=J1"
    , "-o", workdir </> "cli1.jar"]
  checkEq ref (ExitFailure 1) c4 "cli jar needs flag"
  check ref ("-fallow-java-ffi" `isInfixOf` e4) "cli jar flag message"
  (c5, _, _) <- normal ["--target=cil-dll", "--kernel=C1"
    , "-o", workdir </> "cli1.dll"]
  checkEq ref (ExitFailure 1) c5 "cli dll needs flag"
  (c6, _, _) <- normal ["--target=jvm-jar", "--kernel=J1"
    , "-fallow-java-ffi", "--java-allowlist=java.lang.*"
    , "-o", workdir </> "cli2.jar"]
  checkEq ref (ExitFailure 1) c6 "cli jar allowlist refuses"
  (c7, _, _) <- normal ["--target=cil-dll", "--kernel=C1"
    , "-fallow-clr-ffi", "--clr-allowlist=System.Runtime"
    , "-o", workdir </> "cli2.dll"]
  checkEq ref (ExitFailure 1) c7 "cli dll allowlist refuses"
  (c8, _, _) <- normal ["--bogus-flag"]
  checkEq ref (ExitFailure 1) c8 "cli unknown flag"
  (c9, _, _) <- normal ["--target=jvm-jar", "-fallow-java-ffi"
    , "-o", workdir </> "cli3.jar"]
  checkEq ref (ExitFailure 1) c9 "cli missing kernel"
  -- Poisoned PATH: shims must never fire.
  let poisoned = poisonDir ++ ":" ++ sysPath
  (p1, _, _) <- runEnv poisoned ["--target=jvm-jar", "--kernel=J2"
    , "-fallow-java-ffi", "-o", workdir </> "poison.jar"]
  checkEq ref ExitSuccess p1 "poison jar exit"
  jarOk <- doesFileExist (workdir </> "poison.jar")
  check ref jarOk "poison jar exists"
  (p2, _, _) <- runEnv poisoned ["--target=cil-dll", "--kernel=C2"
    , "-fallow-clr-ffi", "-o", workdir </> "poison.dll"]
  checkEq ref ExitSuccess p2 "poison dll exit"
  dllOk <- doesFileExist (workdir </> "poison.dll")
  check ref dllOk "poison dll exists"
  mapM_ (shimQuiet ref) ["javac", "csc", "ilasm", "python", "python3"]
  where
    shimQuiet r tool = do
      hit <- doesFileExist (poisonDir </> (tool ++ ".log"))
      check r (not hit) ("shim quiet " ++ tool)

-- ---------------------------------------------------------------
-- Main
-- ---------------------------------------------------------------

main :: IO ()
main = do
  ref <- newCounts
  parserTests ref
  verifierTests ref
  binaryTests ref
  regressionTests ref
  pureOnly <- lookupEnv "HOST_VM_FFI_PURE_ONLY"
  when (pureOnly /= Just "1") $ do
    workdir <- fmap (</> "host-vm-ffi-check-out") getWorkDir
    createDirectoryIfMissing True workdir
    temurin <- getEnvDefault "JAVA_TEMURIN"
      "/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3/bin/java"
    graal <- getEnvDefault "JAVA_GRAAL"
      "/nix/store/zg6f03af8di8cmim0f4jwdzr4yqmdi7k-graalvm-ce-25.0.2/bin/java"
    dotnet <- getEnvDefault "DOTNET"
      "/nix/store/4k2a5xkhx8ylrw3gj0lgn5285mkhmz0h-dotnet-sdk-wrapped-10.0.302/bin/dotnet"
    cliBin <- getEnvDefault "GHC_HOST_VM_FFI" "ghc-host-vm-ffi"
    poisonDir <- fmap (</> "poison-shims") getWorkDir
    createDirectoryIfMissing True poisonDir
    setupShims poisonDir
    liveJvmTests ref workdir temurin (javapOf temurin) "temurin"
    liveJvmTests ref workdir graal (javapOf graal) "graal"
    liveClrTests ref workdir dotnet
    cliTests ref workdir cliBin poisonDir
  Counts passed failures <- readIORef ref
  putStrLn ("host-vm-ffi-check: " ++ show passed ++ " assertions, "
    ++ show (length failures) ++ " failures, 0 skips")
  mapM_ (hPutStrLn stderr . ("FAIL: " ++)) (reverse (map fst failures))
  when (not (null failures)) exitFailure

getWorkDir :: IO FilePath
getWorkDir = do
  m <- lookupEnv "HOST_VM_FFI_WORKDIR"
  case m of
    Just d -> return d
    Nothing -> return "."

setupShims :: FilePath -> IO ()
setupShims dir = mapM_ setup ["javac", "csc", "ilasm", "python", "python3"]
  where
    setup tool = do
      writeFile (dir </> tool) (unlines
        [ "#!/bin/sh"
        , "echo \"$0 $@\" >> \"" ++ dir </> (tool ++ ".log") ++ "\""
        , "exit 99"
        ])
      (_, _, _) <- readProcessWithExitCode "chmod" ["+x", dir </> tool] ""
      return ()
