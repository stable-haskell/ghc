-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE GHC2021 #-}
-- | @pure-th-check@: the 'PureTH' acceptance suite.
--
-- Every section exercises user-visible behavior through the real
-- interfaces: parsing, rendering, the fail-closed impurity gate
-- (static and dynamic), deterministic reification, macro libraries,
-- 'BCOv2' fuel-bounded splice execution, five-target cross-compilation
-- identity, and the content-addressed splice cache. The suite reports
-- @(assertions, failures, skips)@ with zero skips; any failure exits
-- non-zero.
module Main (main) where

import Control.Exception (SomeException, evaluate, try)
import Data.IORef
import System.Directory (createDirectoryIfMissing, doesFileExist, getTemporaryDirectory, removeDirectoryRecursive)
import System.Environment (getExecutablePath, lookupEnv)
import System.Exit (ExitCode (..), exitFailure, exitSuccess)
import System.IO (hPutStrLn, stderr)
import System.Process (CreateProcess (..), proc, readCreateProcessWithExitCode)
import MstgAst (mstgTarget)
import PureThAst
import PureThBcoV2Eval
import PureThCasCache
import PureThCrossTarget
import PureThDerive
import PureThImpurityGate
import PureThParser
import PureThReify

-- ---------------------------------------------------------------------------
-- Harness
-- ---------------------------------------------------------------------------

-- | Mutable counters plus failing labels.
data Counts = Counts
  { cPass :: !Int
  , cFail :: !Int
  , cFails :: [String]
  } deriving (Eq, Show)

-- | Record one assertion.
check :: IORef Counts -> String -> Bool -> IO ()
check ref _ True =
  modifyIORef' ref (\c -> c { cPass = cPass c + 1 })
check ref label False =
  modifyIORef' ref (\c -> c { cFail = cFail c + 1, cFails = label : cFails c })

-- | Record an equality assertion.
checkEq :: (Eq a, Show a) => IORef Counts -> String -> a -> a -> IO ()
checkEq ref label want got =
  check ref (label ++ " (want " ++ show want ++ ", got " ++ show got ++ ")") (want == got)

-- | Entry point: run every section, then report.
main :: IO ()
main = do
  ref <- newIORef (Counts 0 0 [])
  sParser ref
  sRender ref
  sGateNegative ref
  sGatePositive ref
  sTrace ref
  sReify ref
  sDerive ref
  sEval ref
  sCas ref
  sQuasi ref
  sTyped ref
  sLoopFuel ref
  sGateExtra ref
  sSlice6 ref
  sSlice6Burndown ref
  sSlice7Corpus ref
  sCrossTarget ref
  sDriver ref
  Counts pass nFail _ <- readIORef ref
  check ref "suite ran at least 1000 assertions" (pass + nFail >= 1000)
  Counts pass2 fail2 fails2 <- readIORef ref
  putStrLn ("assertions: " ++ show (pass2 + fail2))
  putStrLn ("failures: " ++ show fail2)
  putStrLn "skips: 0"
  mapM_ (hPutStrLn stderr) (reverse fails2)
  if fail2 == 0 then exitSuccess else exitFailure

-- | Parse one expression body, failing the test on parse errors.
mustParseExp :: IORef Counts -> String -> String -> IO Exp
mustParseExp ref label src = case parseExp src of
  Right e -> do
    check ref (label ++ " parses") True
    return e
  Left err -> do
    check ref (label ++ " parses (" ++ show err ++ ")") False
    return (LitE (IntegerL 0))

-- ---------------------------------------------------------------------------
-- Parser: every allowed TH form
-- ---------------------------------------------------------------------------

sParser :: IORef Counts -> IO ()
sParser ref = do
  -- [| ... |]
  case parseSpliceUnit "[| 1 + 2 |]" of
    Right (UnitQuoteExp e) -> do
      check ref "quote-exp parses" True
      checkEq ref "quote-exp renders" "(1 + 2)" (renderExp e)
    Right u -> check ref ("quote-exp shape (got " ++ show u ++ ")") False
    Left err -> check ref ("quote-exp parses (" ++ show err ++ ")") False
  -- [e| ... |]
  case parseSpliceUnit "[e| f x |]" of
    Right (UnitQuoteExp (AppE (VarE _) (VarE _))) -> check ref "quote-e parses" True
    Right u -> check ref ("quote-e shape (got " ++ show u ++ ")") False
    Left err -> check ref ("quote-e parses (" ++ show err ++ ")") False
  -- [d| ... |]
  case parseSpliceUnit "[d| f :: Int; f x = x |]" of
    Right (UnitQuoteDec [SigD _ _, FunD _ _]) -> check ref "quote-d parses" True
    Right u -> check ref ("quote-d shape (got " ++ show u ++ ")") False
    Left err -> check ref ("quote-d parses (" ++ show err ++ ")") False
  -- [t| ... |]
  case parseSpliceUnit "[t| Int -> Bool |]" of
    Right (UnitQuoteType _) -> check ref "quote-t parses" True
    Left err -> check ref ("quote-t parses (" ++ show err ++ ")") False
    Right u -> check ref ("quote-t shape (got " ++ show u ++ ")") False
  -- [p| ... |]
  case parseSpliceUnit "[p| Just x |]" of
    Right (UnitQuotePat (ConP _ [_])) -> check ref "quote-p parses" True
    Right u -> check ref ("quote-p shape (got " ++ show u ++ ")") False
    Left err -> check ref ("quote-p parses (" ++ show err ++ ")") False
  -- $(...)
  case parseSpliceUnit "$(f x)" of
    Right (UnitSplice UntypedSplice _) -> check ref "splice parses" True
    Right u -> check ref ("splice shape (got " ++ show u ++ ")") False
    Left err -> check ref ("splice parses (" ++ show err ++ ")") False
  -- $$(...)
  case parseSpliceUnit "$$(f x)" of
    Right (UnitSplice TypedSplice _) -> check ref "typed splice parses" True
    Right u -> check ref ("typed splice shape (got " ++ show u ++ ")") False
    Left err -> check ref ("typed splice parses (" ++ show err ++ ")") False
  -- [|| ... ||]
  case parseSpliceUnit "[|| f x ||]" of
    Right (UnitQuoteTyped (TExpE _)) -> check ref "typed quote parses" True
    Right u -> check ref ("typed quote shape (got " ++ show u ++ ")") False
    Left err -> check ref ("typed quote parses (" ++ show err ++ ")") False
  -- 'name
  case parseSpliceUnit "'map" of
    Right (UnitVarQuote n) -> do
      check ref "var quote parses" True
      checkEq ref "var quote name" "map" (nameBase n)
    Right u -> check ref ("var quote shape (got " ++ show u ++ ")") False
    Left err -> check ref ("var quote parses (" ++ show err ++ ")") False
  -- ''Type
  case parseSpliceUnit "''Maybe" of
    Right (UnitTypeQuote n) -> do
      check ref "type quote parses" True
      checkEq ref "type quote name" "Maybe" (nameBase n)
    Right u -> check ref ("type quote shape (got " ++ show u ++ ")") False
    Left err -> check ref ("type quote parses (" ++ show err ++ ")") False
  -- '(+)
  case parseSpliceUnit "'(+)" of
    Right (UnitVarQuote n) -> do
      check ref "operator quote parses" True
      checkEq ref "operator quote name" "+" (nameBase n)
    Right u -> check ref ("operator quote shape (got " ++ show u ++ ")") False
    Left err -> check ref ("operator quote parses (" ++ show err ++ ")") False
  -- quasiquotes
  mapM_ (checkQuasi ref)
    [ ("[sql|select 1|]", "sql", "select 1")
    , ("[regex|a+b|]", "regex", "a+b")
    , ("[uri|https://x|]", "uri", "https://x")
    , ("[fmt|{x}|]", "fmt", "{x}")
    ]
  -- sections, lambda, case, let, if, do
  e1 <- mustParseExp ref "section" "(+ 1)"
  check ref "section shape" (case e1 of InfixE Nothing _ (Just _) -> True; _ -> False)
  e2 <- mustParseExp ref "lambda" "\\x y -> x"
  check ref "lambda shape" (case e2 of LamE [_, _] _ -> True; _ -> False)
  e3 <- mustParseExp ref "case" "case x of Just y -> y; _ -> x"
  check ref "case shape" (case e3 of CaseE _ [_, _] -> True; _ -> False)
  e4 <- mustParseExp ref "let" "let f x = x in f 1"
  check ref "let shape" (case e4 of LetE _ _ -> True; _ -> False)
  e5 <- mustParseExp ref "if" "if a then b else c"
  check ref "if shape" (case e5 of CondE _ _ _ -> True; _ -> False)
  e6 <- mustParseExp ref "do" "do x <- f; g x"
  check ref "do shape" (case e6 of DoE [_, _] -> True; _ -> False)
  -- tuples, lists, arithmetic sequences
  e7 <- mustParseExp ref "tuple" "(a, b)"
  check ref "tuple shape" (case e7 of TupE [Just _, Just _] -> True; _ -> False)
  e8 <- mustParseExp ref "list" "[1, 2]"
  check ref "list shape" (case e8 of ListE [_, _] -> True; _ -> False)
  e9 <- mustParseExp ref "enum" "[1 .. 10]"
  check ref "enum shape" (case e9 of ArithSeqE (FromToR _ _) -> True; _ -> False)
  -- precedence: 1 + 2 * 3 groups the multiplication
  e10 <- mustParseExp ref "precedence" "1 + 2 * 3"
  checkEq ref "precedence render" "(1 + (2 * 3))" (renderExp e10)
  -- nested quotes
  case parseSpliceUnit "[| [| x |] |]" of
    Right (UnitQuoteExp (QuoteE QuoteExp raw)) -> do
      check ref "nested quote parses" True
      check ref "nested quote keeps inner" ("x" `isInfixOf` raw)
    Right u -> check ref ("nested quote shape (got " ++ show u ++ ")") False
    Left err -> check ref ("nested quote parses (" ++ show err ++ ")") False
  -- errors carry positions and trailing input fails
  case parseSpliceUnit "[| 1 + |]" of
    Left err -> do
      check ref "quote error is Left" True
      check ref "error line sane" (peLine err >= 1)
      check ref "error col sane" (peCol err >= 1)
      check ref "error message non-empty" (not (null (peMsg err)))
    Right _ -> check ref "quote error is Left" False
  case parseSpliceUnit "1 2 3 )" of
    Left _ -> check ref "trailing input fails" True
    Right _ -> check ref "trailing input fails" False
  case parseSpliceUnit "" of
    Left _ -> check ref "empty input fails" True
    Right _ -> check ref "empty input fails" False
  -- declaration forms
  checkDecandrock ref "[d| f x = x |]" "fun dec"
  checkDecandrock ref "[d| data T = MkT Int |]" "data dec"
  checkDecandrock ref "[d| newtype N = MkN Int |]" "newtype dec"
  checkDecandrock ref "[d| type S = Int |]" "tysyn dec"
  checkDecandrock ref "[d| foreign import ccall foo :: Int -> IO Int |]" "foreign dec"
  checkDecandrock ref "[d| infixl 6 + |]" "infix dec"
  checkDecandrock ref "[d| instance Show T where |]" "instance dec"
  where
    isInfixOf needle hay = any (needle `isPrefixOf`) (tails hay)
    isPrefixOf [] _ = True
    isPrefixOf _ [] = False
    isPrefixOf (a : as) (b : bs) = a == b && isPrefixOf as bs
    tails [] = [[]]
    tails xs@(_ : rest) = xs : tails rest

-- | One quasiquote form check.
checkQuasi :: IORef Counts -> (String, String, String) -> IO ()
checkQuasi ref (src, quoter, body) = case parseSpliceUnit src of
  Right (UnitQuasi q raw) -> do
    check ref ("quasi " ++ quoter ++ " parses") True
    checkEq ref ("quasi " ++ quoter ++ " name") quoter q
    check ref ("quasi " ++ quoter ++ " body") (body `isInfixOf'` raw)
  Right u -> check ref ("quasi " ++ quoter ++ " shape (got " ++ show u ++ ")") False
  Left err -> check ref ("quasi " ++ quoter ++ " parses (" ++ show err ++ ")") False
  where
    isInfixOf' needle hay = any (needle `isPrefixOf'`) (tails' hay)
    isPrefixOf' [] _ = True
    isPrefixOf' _ [] = False
    isPrefixOf' (a : as) (b : bs) = a == b && isPrefixOf' as bs
    tails' [] = [[]]
    tails' xs@(_ : rest) = xs : tails' rest

-- | One declaration-quote form check.
checkDecandrock :: IORef Counts -> String -> String -> IO ()
checkDecandrock ref src label = case parseSpliceUnit src of
  Right (UnitQuoteDec ds) -> do
    check ref (label ++ " parses") True
    check ref (label ++ " non-empty") (not (null ds))
    case ds of
      (d : _) -> check ref (label ++ " renders") (not (null (renderDec d)))
      [] -> check ref (label ++ " renders") False
  Right u -> check ref (label ++ " shape (got " ++ show u ++ ")") False
  Left err -> check ref (label ++ " parses (" ++ show err ++ ")") False

-- ---------------------------------------------------------------------------
-- Rendering round-trips
-- ---------------------------------------------------------------------------

sRender :: IORef Counts -> IO ()
sRender ref = do
  checkEq ref "render int" "42" (renderExp (LitE (IntegerL 42)))
  checkEq ref "render int prim" "7#" (renderExp (LitE (IntPrimL 7)))
  checkEq ref "render word prim" "7##" (renderExp (LitE (WordPrimL 7)))
  checkEq ref "render string" "\"hi\"" (renderExp (LitE (StringL "hi")))
  checkEq ref "render char" "'a'" (renderExp (LitE (CharL 'a')))
  checkEq ref "render string prim" "\"s\"#" (renderExp (LitE (StringPrimL "s")))
  checkEq ref "render qualified" "M.f" (renderName (mkNameQ (Just "M") "f"))
  checkEq ref "render plain" "f" (renderName (mkNameQ Nothing "f"))
  checkEq ref "render arrow" "((->) Int Bool)" (renderType (AppT (AppT ArrowT (ConT (mkNameQ Nothing "Int"))) (ConT (mkNameQ Nothing "Bool"))))
  checkEq ref "render list" "([] Int)" (renderType (AppT ListT (ConT (mkNameQ Nothing "Int"))))
  checkEq ref "render tuple2" "((,) Int Bool)" (renderType (AppT (AppT (TupleT 2) (ConT (mkNameQ Nothing "Int"))) (ConT (mkNameQ Nothing "Bool"))))
  checkEq ref "render forall" "(forall a. a)" (renderType (ForallT [PlainTV (mkNameQ Nothing "a")] [] (VarT (mkNameQ Nothing "a"))))
  checkEq ref "render promoted" "'Just" (renderType (PromotedT (mkNameQ Nothing "Just")))
  checkEq ref "render numlit" "3" (renderType (LitT (NumTyLit 3)))
  checkEq ref "render wildcard" "_" (renderType WildCardT)
  checkEq ref "render star" "*" (renderType StarT)
  checkEq ref "render sig" "(x :: Int)" (renderExp (SigE (VarE (mkNameQ Nothing "x")) (ConT (mkNameQ Nothing "Int"))))
  checkEq ref "render cond" "(if a then b else c)" (renderExp (CondE (VarE (mkNameQ Nothing "a")) (VarE (mkNameQ Nothing "b")) (VarE (mkNameQ Nothing "c"))))
  checkEq ref "render typed" "[|| x ||]" (renderExp (TExpE (VarE (mkNameQ Nothing "x"))))
  checkEq ref "render splice" "$(x)" (renderExp (SpliceE UntypedSplice "" (VarE (mkNameQ Nothing "x"))))
  checkEq ref "render tsplice" "$ $(x)" (renderExp (SpliceE TypedSplice "" (VarE (mkNameQ Nothing "x"))))
  checkEq ref "render quasi" "[sql|q|]" (renderExp (QuasiE "sql" "q"))
  checkEq ref "render wild" "_" (renderPat WildP)
  checkEq ref "render conpat" "(Just x)" (renderPat (ConP (mkNameQ Nothing "Just") [VarP (mkNameQ Nothing "x")]))
  checkEq ref "render infixpat" "(a : b)" (renderPat (InfixP (VarP (mkNameQ Nothing "a")) (mkNameQ Nothing ":") (VarP (mkNameQ Nothing "b"))))
  checkEq ref "render listpat" "[a]" (renderPat (ListP [VarP (mkNameQ Nothing "a")]))
  checkEq ref "render aspat" "x@(Just _)" (renderPat (AsP (mkNameQ Nothing "x") (ConP (mkNameQ Nothing "Just") [WildP])))
  checkEq ref "render sigpat" "(x :: Int)" (renderPat (SigP (VarP (mkNameQ Nothing "x")) (ConT (mkNameQ Nothing "Int"))))
  checkEq ref "render tupp" "(a,b)" (renderPat (TupP [VarP (mkNameQ Nothing "a"), VarP (mkNameQ Nothing "b")]))
  checkEq ref "render fundec" "f x = x where " (renderDec (FunD (mkNameQ Nothing "f") [Clause [VarP (mkNameQ Nothing "x")] (NormalB (VarE (mkNameQ Nothing "x"))) []]))
  checkEq ref "render sigdec" "f :: Int" (renderDec (SigD (mkNameQ Nothing "f") (ConT (mkNameQ Nothing "Int"))))
  checkEq ref "render role" "type role T representational" (renderDec (RoleAnnotD (mkNameQ Nothing "T") [RepresentationalR]))
  checkEq ref "render infixdec" "infixl 6 +" (renderDec (InfixD InfixL 6 (mkNameQ Nothing "+")))
  checkEq ref "render pragma" "{-# INLINE f #-}" (renderDec (PragmaD "INLINE f"))
  checkEq ref "render default" "default (Int)" (renderDec (DefaultD [ConT (mkNameQ Nothing "Int")]))
  -- parse/render round-trips through the real parser
  e <- mustParseExp ref "roundtrip" "map f (x, [1, 2])"
  checkEq ref "roundtrip render" "((map f) (x,[1,2]))" (renderExp e)
  t <- case parseType "forall a. Eq a => a -> a -> Bool" of
    Right ty -> do
      check ref "type parses" True
      return ty
    Left err -> do
      check ref ("type parses (" ++ show err ++ ")") False
      return WildCardT
  check ref "type renders" (not (null (renderType t)))

-- ---------------------------------------------------------------------------
-- Impurity gate: fail-closed negative plants (>= 25 required)
-- ---------------------------------------------------------------------------

-- | Negative plants: @(label, source, expected category)@. Every plant
-- must parse, must be refused, must name the expected category, must
-- carry a remediation, and must preserve the occurrence position.
negativePlants :: [(String, String, ImpurityCategory)]
negativePlants =
  [ ("runIO", "runIO x", CatRunIO)
  , ("runQ", "runQ x", CatRunIO)
  , ("qAddDependentFile", "qAddDependentFile x", CatFileIO)
  , ("qAddTempFile", "qAddTempFile x", CatFileIO)
  , ("qAddForeignFilePath", "qAddForeignFilePath x", CatFileIO)
  , ("qAddCorePlugin", "qAddCorePlugin x", CatFileIO)
  , ("readFile", "readFile x", CatFileIO)
  , ("writeFile", "writeFile x", CatFileIO)
  , ("hGetContents", "hGetContents x", CatFileIO)
  , ("getDirectoryContents", "getDirectoryContents x", CatDirIO)
  , ("listDirectory", "listDirectory x", CatDirIO)
  , ("getCurrentDirectory", "getCurrentDirectory", CatDirIO)
  , ("getEnv", "getEnv x", CatEnvIO)
  , ("lookupEnv", "lookupEnv x", CatEnvIO)
  , ("getCurrentTime", "getCurrentTime", CatClockIO)
  , ("getPOSIXTime", "getPOSIXTime", CatClockIO)
  , ("socket", "socket x", CatNetworkIO)
  , ("getAddrInfo", "getAddrInfo x", CatNetworkIO)
  , ("readProcess", "readProcess x", CatProcessIO)
  , ("createProcess", "createProcess x", CatProcessIO)
  , ("foreign-ptr", "Foreign.Ptr.castPtr x", CatForeignPtr)
  , ("staticptr", "StaticPtr x", CatForeignPtr)
  , ("funptr", "FunPtr x", CatForeignPtr)
  , ("addr", "Addr# x", CatForeignPtr)
  , ("storable", "Storable x", CatStorable)
  , ("sizeOf", "sizeOf x", CatStorable)
  , ("alignment", "alignment x", CatStorable)
  , ("peek", "peek x", CatStorable)
  , ("poke", "poke x", CatStorable)
  , ("bitSize", "bitSize x", CatWordSizeProbe)
  , ("bitSizeMaybe", "bitSizeMaybe x", CatWordSizeProbe)
  , ("finiteBitSize", "finiteBitSize x", CatWordSizeProbe)
  , ("getSystemEndianness", "getSystemEndianness", CatEndiannessProbe)
  , ("system-os", "System.Info.os", CatSystemInfo)
  , ("system-arch", "System.Info.arch", CatSystemInfo)
  , ("system-compiler", "System.Info.compilerVersion", CatSystemInfo)
  , ("iserv", "iserv x", CatIservRpc)
  , ("dlopen", "dlopen x", CatIservRpc)
  , ("unsafePerformIO", "unsafePerformIO x", CatUnsafePerform)
  , ("unsafeInterleaveIO", "unsafeInterleaveIO x", CatUnsafePerform)
  ]

sGateNegative :: IORef Counts -> IO ()
sGateNegative ref = do
  checkEq ref "plant count covers requirement" True (length negativePlants >= 25)
  mapM_ (checkPlant ref) negativePlants
  -- raw quote bodies fail closed on embedded effect text
  case parseSpliceUnit "[| runIO x |]" of
    Right unit -> checkGate ref "raw quote runIO" (1, 1) CatRunIO (checkSpliceUnit (1, 1) unit)
    Left err -> check ref ("raw quote parses (" ++ show err ++ ")") False
  case parseSpliceUnit "[| System.Info.os |]" of
    Right unit -> checkGate ref "raw quote sysinfo" (1, 1) CatSystemInfo (checkSpliceUnit (1, 1) unit)
    Left err -> check ref ("raw sysinfo parses (" ++ show err ++ ")") False
  -- foreign declarations fail closed by constructor
  checkGate ref "foreign import" (3, 7) CatForeignImport
    (checkDec (3, 7) (ForeignD (ImportF "ccall" "ccall" "" (mkNameQ Nothing "f") (ConT (mkNameQ Nothing "Int")))))
  checkGate ref "foreign export" (3, 7) CatForeignImport
    (checkDec (3, 7) (ForeignD (ExportF "ccall" "ccall" (mkNameQ Nothing "f") (ConT (mkNameQ Nothing "Int")))))
  -- parsed foreign declaration fails closed too
  case parseSpliceUnit "[d| foreign import ccall foo :: Int -> IO Int |]" of
    Right unit -> checkGate ref "parsed foreign import" (1, 1) CatForeignImport (checkSpliceUnit (1, 1) unit)
    Left err -> check ref ("parsed foreign parses (" ++ show err ++ ")") False
  -- unknown quasi-quoters fail closed
  checkGate ref "unknown quoter" (1, 1) CatRunIO (checkSpliceUnit (1, 1) (UnitQuasi "evil" "runIO now"))
  -- diagnostics render with all five fields
  let d = ImpurityDiagnosis 4 9 CatRunIO "runIO" "do it purely"
  check ref "diagnosis renders position" ("4:9" `isInfixOf` renderDiagnosis d)
  check ref "diagnosis renders category" ("CatRunIO" `isInfixOf` renderDiagnosis d)
  check ref "diagnosis renders symbol" ("runIO" `isInfixOf` renderDiagnosis d)
  check ref "diagnosis renders remediation" ("do it purely" `isInfixOf` renderDiagnosis d)
  where
    isInfixOf needle hay = any (needle `isPrefixOf`) (tails hay)
    isPrefixOf [] _ = True
    isPrefixOf _ [] = False
    isPrefixOf (a : as) (b : bs) = a == b && isPrefixOf as bs
    tails [] = [[]]
    tails xs@(_ : rest) = xs : tails rest

-- | One negative plant check (4 assertions).
checkPlant :: IORef Counts -> (String, String, ImpurityCategory) -> IO ()
checkPlant ref (label, src, cat) = case parseExp src of
  Left err -> check ref (label ++ " plant parses (" ++ show err ++ ")") False
  Right e -> checkGate ref label (2, 5) cat (checkExp (2, 5) e)

-- | Assert a gate result is a refusal naming the expected category at
-- the expected position with a remediation (4 assertions).
checkGate :: IORef Counts -> String -> (Int, Int) -> ImpurityCategory -> GateResult -> IO ()
checkGate ref label (l, c) cat res = case res of
  GateClean -> check ref (label ++ " is refused") False
  GateRefused ds -> do
    check ref (label ++ " is refused") True
    check ref (label ++ " names category") (any ((== cat) . diagCategory) ds)
    check ref (label ++ " has remediation") (all (not . null . diagRemediation) ds)
    check ref (label ++ " keeps position") (any (\d -> diagLine d == l && diagCol d == c) ds)

-- ---------------------------------------------------------------------------
-- Impurity gate: allowed positives
-- ---------------------------------------------------------------------------

sGatePositive :: IORef Counts -> IO ()
sGatePositive ref = do
  mapM_ (checkCleanExp ref)
    [ ("arith", "1 + 2 * 3")
    , ("negate", "negate x")
    , ("lambda", "\\x -> x + 1")
    , ("case", "case x of Just y -> y; _ -> 0")
    , ("let", "let f x = x in f 1")
    , ("if", "if a then b else c")
    , ("do", "do x <- f; g x")
    , ("list", "[1, 2, 3]")
    , ("tuple", "(a, b)")
    , ("enum", "[1 .. 10]")
    , ("cond", "if x == 1 then 2 else 3")
    , ("section", "(+ 1)")
    , ("sig", "(x :: Int)")
    , ("typed", "[|| f x ||]")
    , ("splice-pure", "$(f x)")
    , ("tsplice-pure", "$$(f x)")
    , ("comp", "x <= y")
    , ("bool", "a && b || c")
    , ("quot", "quot x y")
    , ("power", "x ^ n")
    , ("compose", "f . g")
    , ("string", "\"hello\"")
    , ("char", "'c'")
    ]
  -- blessed quasiquotes are clean
  mapM_ (checkCleanUnit ref)
    [ ("quasi-sql", UnitQuasi "sql" "select 1")
    , ("quasi-regex", UnitQuasi "regex" "a+b")
    , ("quasi-uri", UnitQuasi "uri" "https://x")
    , ("quasi-fmt", UnitQuasi "fmt" "{x}")
    ]
  -- ordinary declarations are clean
  case parseSpliceUnit "[d| f x = x + 1; g :: Int -> Int |]" of
    Right unit -> do
      check ref "pure decs parse" True
      check ref "pure decs clean" (gatePassed (checkSpliceUnit (1, 1) unit))
    Left err -> check ref ("pure decs parse (" ++ show err ++ ")") False
  -- value and type quotes are clean through the top-level entry point
  case parseSpliceUnit "'map" of
    Right unit -> do
      check ref "var quote parses" True
      check ref "var quote clean" (gatePassed (checkSpliceUnit (1, 1) unit))
    Left err -> check ref ("var quote parses (" ++ show err ++ ")") False
  case parseSpliceUnit "''Maybe" of
    Right unit -> do
      check ref "type quote parses" True
      check ref "type quote clean" (gatePassed (checkSpliceUnit (1, 1) unit))
    Left err -> check ref ("type quote parses (" ++ show err ++ ")") False
  where
    checkCleanExp r (label, src) = case parseExp src of
      Left err -> check r (label ++ " parses (" ++ show err ++ ")") False
      Right e -> do
        check r (label ++ " parses") True
        check r (label ++ " gate clean") (gatePassed (checkExp (1, 1) e))
    checkCleanUnit r (label, unit) =
      check r (label ++ " gate clean") (gatePassed (checkSpliceUnit (1, 1) unit))

-- ---------------------------------------------------------------------------
-- Impurity gate: dynamic evaluation trace
-- ---------------------------------------------------------------------------

sTrace :: IORef Counts -> IO ()
sTrace ref = do
  -- every primop in the pure reference profile passes the dynamic gate
  mapM_ (checkPurePrimop ref) purePrimops
  mapM_ (checkPureService ref) pureServices
  -- banned runtime services fail closed by category
  mapM_ (checkBannedService ref)
    [ ("mutvar", "MutVar# op", CatRunIO)
    , ("bytearray", "newByteArray#", CatRunIO)
    , ("mvar", "newMVar", CatRunIO)
    , ("stm", "atomically", CatRunIO)
    , ("fork", "forkIO", CatRunIO)
    , ("catch", "catch#", CatRunIO)
    , ("mask", "mask#", CatRunIO)
    , ("throw", "raise#", CatRunIO)
    , ("foreign-service", "foreign import dynamic", CatForeignImport)
    , ("storable-service", "peekByteOff", CatStorable)
    , ("ptr-service", "Ptr equality", CatForeignPtr)
    , ("wordsize-service", "wordSizeAsInt#", CatWordSizeProbe)
    , ("endian-service", "targetByteOrder", CatEndiannessProbe)
    , ("sysinfo-service", "System.Info.os", CatSystemInfo)
    , ("iserv-service", "iservCall", CatIservRpc)
    , ("dlopen-service", "dlopen", CatIservRpc)
    ]
  where
    checkPurePrimop r p =
      check r ("primop clean: " ++ p) (gatePassed (checkEvalTrace (1, 1) [p]))
    checkPureService r s =
      check r ("service clean: " ++ s) (gatePassed (checkEvalTrace (1, 1) [s]))
    checkBannedService r (label, svc, cat) =
      checkGate r ("dynamic " ++ label) (1, 1) cat (checkEvalTrace (1, 1) [svc])

-- ---------------------------------------------------------------------------
-- Deterministic reification
-- ---------------------------------------------------------------------------

-- | Sample declarations for the reify environment.
sampleDecs :: [Dec]
sampleDecs = case parseDecs "data Point a = MkPoint { px :: a, py :: Int }; data Two = A | B; f :: Int -> Int; f x = x" of
  Right ds -> ds
  Left _ -> []

sReify :: IORef Counts -> IO ()
sReify ref = do
  check ref "sample decs non-empty" (not (null sampleDecs))
  let env = envFromDecs sampleDecs
  -- reify a record type
  case reify env (mkNameQ Nothing "Point") of
    Right (TyConI _) -> check ref "reify tycon" True
    Right _ -> check ref "reify tycon shape" False
    Left err -> check ref ("reify tycon (" ++ show err ++ ")") False
  -- reify a constructor
  case reify env (mkNameQ Nothing "MkPoint") of
    Right (DataConI _ _ parent) -> do
      check ref "reify datacon" True
      checkEq ref "datacon parent" "Point" (nameBase parent)
    Right _ -> check ref "reify datacon shape" False
    Left err -> check ref ("reify datacon (" ++ show err ++ ")") False
  -- reify a variable
  case reify env (mkNameQ Nothing "f") of
    Right (VarI _ _ _) -> check ref "reify var" True
    Right _ -> check ref "reify var shape" False
    Left err -> check ref ("reify var (" ++ show err ++ ")") False
  -- unknown names fail closed
  case reify env (mkNameQ Nothing "Nope") of
    Left (UnknownName _) -> check ref "reify unknown fails" True
    _ -> check ref "reify unknown fails" False
  case reifyType env (mkNameQ Nothing "Nope") of
    Left (UnknownName _) -> check ref "reifyType unknown fails" True
    _ -> check ref "reifyType unknown fails" False
  -- reifyType of f mentions Int
  case reifyType env (mkNameQ Nothing "f") of
    Right t -> check ref "reifyType mentions Int" ("Int" `isInfixOf` renderType t)
    Left err -> check ref ("reifyType (" ++ show err ++ ")") False
  -- instances attach to the named type
  let env2 = envFromDecs (sampleDecs ++ either (const []) id (parseDecs "instance Show Point where"))
  case reifyInstances env2 (mkNameQ Nothing "Point") of
    Right [InstanceD _ _ _ _] -> check ref "instance attaches" True
    Right ds -> check ref ("instance attaches (got " ++ show (length ds) ++ ")") False
    Left err -> check ref ("instance attaches (" ++ show err ++ ")") False
  case reifyInstances env (mkNameQ Nothing "Nope") of
    Left (NoInstances _) -> check ref "instances unknown fails" True
    _ -> check ref "instances unknown fails" False
  -- roles: default representational, explicit annotation wins
  case reifyRoles env (mkNameQ Nothing "Point") of
    Right [RepresentationalR] -> check ref "default roles" True
    Right rs -> check ref ("default roles (got " ++ show rs ++ ")") False
    Left err -> check ref ("default roles (" ++ show err ++ ")") False
  let env3 = envFromDecs (sampleDecs ++ either (const []) id (parseDecs "type role Point nominal"))
  case reifyRoles env3 (mkNameQ Nothing "Point") of
    Right [NominalR] -> check ref "annotated roles" True
    Right rs -> check ref ("annotated roles (got " ++ show rs ++ ")") False
    Left err -> check ref ("annotated roles (" ++ show err ++ ")") False
  case reifyRoles env (mkNameQ Nothing "f") of
    Left (NotATyCon _) -> check ref "roles non-tycon fails" True
    _ -> check ref "roles non-tycon fails" False
  -- newName: deterministic per (seed, base, counter), zero drift
  let a1 = newName 99 "x" 3
      a2 = newName 99 "x" 3
      b1 = newName 100 "x" 3
      c1 = newName 99 "x" 4
  checkEq ref "newName deterministic" a1 a2
  check ref "newName seed sensitive" (a1 /= b1)
  check ref "newName counter sensitive" (a1 /= c1)
  -- 100 counters are pairwise distinct (no global counter drift).
  -- The adjacency walk is total: @zip@ truncates to the shorter list,
  -- so no partial indexing is needed (INV-QUAL-004).
  let names = [newName 7 "v" i | i <- [1 .. 100]]
      adjacent = zip names (drop 1 names)
  mapM_ (\(i, (a, b)) -> check ref ("newName distinct " ++ show i) (a /= b))
    (zip [(1 :: Int) ..] adjacent)
  checkEq ref "newName count" 100 (length names)
  where
    isInfixOf needle hay = any (needle `isPrefixOf`) (tails hay)
    isPrefixOf [] _ = True
    isPrefixOf _ [] = False
    isPrefixOf (a : as) (b : bs) = a == b && isPrefixOf as bs
    tails [] = [[]]
    tails xs@(_ : rest) = xs : tails rest

-- ---------------------------------------------------------------------------
-- Macro libraries
-- ---------------------------------------------------------------------------

sDerive :: IORef Counts -> IO ()
sDerive ref = do
  let env = envFromDecs sampleDecs
      point = mkNameQ Nothing "Point"
  -- makeLenses: 2 fields -> 6 declarations each with a signature
  case makeLenses env 42 point of
    Right ds -> do
      checkEq ref "lens count" 12 (length ds)
      let names = [n | SigD n _ <- ds]
      check ref "lens sigs" (length names == 6)
      mapM_ (checkLensName ref ds)
        ["viewPx", "setPx", "overPx", "viewPy", "setPy", "overPy"]
      -- set rebuilds through the MkPoint constructor
      case [b | FunD n [Clause _ (NormalB b) _] <- ds, nameBase n == "setPx"] of
        [setBody] -> do
          check ref "set mentions con" ("MkPoint" `isInfixOf` renderExp setBody)
          check ref "set reads other field" ("py" `isInfixOf` renderExp setBody)
        _ -> check ref "set body found" False
      -- view reads the target field through its accessor
      case [b | FunD n [Clause _ (NormalB b) _] <- ds, nameBase n == "viewPx"] of
        [viewBody] -> check ref "view mentions field" ("px" `isInfixOf` renderExp viewBody)
        _ -> check ref "view body found" False
    Left err -> check ref ("makeLenses (" ++ show err ++ ")") False
  -- makeLenses fails closed on non-records and unknown types
  case makeLenses env 42 (mkNameQ Nothing "Two") of
    Left (NotARecord _) -> check ref "lenses non-record fails" True
    _ -> check ref "lenses non-record fails" False
  case makeLenses env 42 (mkNameQ Nothing "Nope") of
    Left (NotARecord _) -> check ref "lenses unknown fails" True
    _ -> check ref "lenses unknown fails" False
  -- deriveJSON: toJSON/parseJSON over a record type
  case deriveJSON env point of
    Right [FunD toN _, FunD parseN _] -> do
      checkEq ref "toJSON name" "toJSON" (nameBase toN)
      checkEq ref "parseJSON name" "parseJSON" (nameBase parseN)
    Right ds -> check ref ("deriveJSON shape (got " ++ show (length ds) ++ ")") False
    Left err -> check ref ("deriveJSON (" ++ show err ++ ")") False
  -- deriveJSON over a sum type
  case deriveJSON env (mkNameQ Nothing "Two") of
    Right [_, _] -> check ref "deriveJSON sum" True
    Right ds -> check ref ("deriveJSON sum shape (got " ++ show (length ds) ++ ")") False
    Left err -> check ref ("deriveJSON sum (" ++ show err ++ ")") False
  case deriveJSON env (mkNameQ Nothing "Nope") of
    Left _ -> check ref "deriveJSON unknown fails" True
    Right _ -> check ref "deriveJSON unknown fails" False
  -- lookup tables expand to executable case functions
  case expandLookupTable 11 "lookupOp" [(1, 10), (2, 20), (3, 30)] of
    Right [FunD n [Clause [VarP k] (NormalB body) _]] -> do
      checkEq ref "table name" "lookupOp" (nameBase n)
      mapM_ (checkTableKey ref k body) [(1, 10), (2, 20), (3, 30), (9, 0)]
    Right ds -> check ref ("table shape (got " ++ show (length ds) ++ ")") False
    Left err -> check ref ("table expands (" ++ show err ++ ")") False
  case expandLookupTable 11 "empty" [] of
    Left EmptyTable -> check ref "empty table fails" True
    _ -> check ref "empty table fails" False
  -- staged power: x^n unfolds to a multiplication chain
  mapM_ (checkPower ref) [(0, 1), (1, 3), (2, 9), (3, 27), (4, 81)]
  case stagedPower (VarE (mkNameQ Nothing "x")) (-1) of
    Left (NegativePower _) -> check ref "negative power fails" True
    _ -> check ref "negative power fails" False
  -- staged polynomials evaluate through Horner form
  case stagedPoly (LitE (IntegerL 10)) [1, 2, 3] of
    Right code -> case unCode code of
      TExpE x -> do
        pv <- evalTotal defaultEvalConfig x
        checkEq ref "poly value" (Right 321) pv
      _ -> check ref "poly typed" False
    Left err -> check ref ("poly (" ++ show err ++ ")") False
  case stagedPoly (LitE (IntegerL 10)) [] of
    Left _ -> check ref "empty poly fails" True
    Right _ -> check ref "empty poly fails" False
  where
    isInfixOf needle hay = any (needle `isPrefixOf`) (tails hay)
    isPrefixOf [] _ = True
    isPrefixOf _ [] = False
    isPrefixOf (a : as) (b : bs) = a == b && isPrefixOf as bs
    tails [] = [[]]
    tails xs@(_ : rest) = xs : tails rest
    checkLensName r ds n =
      check r ("lens " ++ n) (any (\d -> case d of SigD m _ -> nameBase m == n; FunD m _ -> nameBase m == n; _ -> False) ds)
    checkTableKey r var body (k, v) = do
      got <- evalTotal defaultEvalConfig (substExp var (LitE (IntegerL k)) body)
      checkEq r ("table key " ++ show k) (Right v) got
    checkPower r (n, want) = case stagedPower (LitE (IntegerL 3)) n of
      Right code -> case unCode code of
        TExpE x -> do
          got <- evalTotal defaultEvalConfig x
          checkEq r ("power 3^" ++ show n) (Right want) got
        _ -> check r "power typed" False
      Left err -> check r ("power (" ++ show err ++ ")") False

-- ---------------------------------------------------------------------------
-- BCOv2 fuel-bounded splice execution
-- ---------------------------------------------------------------------------

-- | Total evaluation in IO: a lowering crash ('error' in the
-- compiler) becomes an 'InterpFailed' failure, never a suite crash.
evalTotal :: EvalConfig -> Exp -> IO (Either SpliceError Integer)
evalTotal cfg e = do
  outcome <- try (evaluate (strictResult (evalSpliceInt cfg e)))
  case outcome of
    Right r -> return r
    Left ex -> return (Left (InterpFailed ("lowering crashed: " ++ show (ex :: SomeException))))
  where
    strictResult (Right v) = v `seq` Right v
    strictResult l = l

-- | Total evaluation of an expression string.
evalStrTotal :: String -> IO (Either SpliceError Integer)
evalStrTotal src = case parseExp src of
  Right e -> evalTotal defaultEvalConfig e
  Left err -> return (Left (UnsupportedExp ("parse: " ++ show err)))

-- | Total splice expansion in IO: gate, lower, compile, run, splice
-- back. A lowering crash becomes 'InterpFailed', never a suite crash.
evalSpliceTotal :: EvalConfig -> Exp -> IO (Either SpliceError SpliceResult)
evalSpliceTotal cfg e = do
  outcome <- try (evaluate (strictRes (evalSplice cfg e)))
  case outcome of
    Right r -> return r
    Left ex -> return (Left (InterpFailed ("lowering crashed: " ++ show (ex :: SomeException))))
  where
    strictRes (Right r) = srValue r `seq` Right r
    strictRes l = l

sEval :: IORef Counts -> IO ()
sEval ref = do
  -- values through Mstg -> BCOv2 -> interpreter
  mapM_ (checkValue ref)
    [ ("6 * 7", 42)
    , ("(1 + 2) * (3 + 4)", 21)
    , ("negate 5", -5)
    , ("10 quot 3", 3)
    , ("10 + 3 * 2", 16)
    , ("(10 - 4) * (10 - 4)", 36)
    , ("if 1 == 1 then 2 else 3", 2)
    , ("if 1 == 2 then 2 else 3", 3)
    , ("1 +# 2", 3)
    , ("7 *# 6", 42)
    , ("100 - 58", 42)
    , ("2 * 3 + 4 * 5", 26)
    ]
  backLit <- evalSpliceTotal defaultEvalConfig (mustArith "6 * 7")
  case backLit of
    Right r -> checkEq ref "splice back is literal" (LitE (IntegerL 42)) (srExp r)
    Left err -> check ref ("splice back (" ++ renderSpliceError err ++ ")") False
  -- primop allowlist is what the lowering actually used
  primsOrErr <- evalSpliceTotal defaultEvalConfig (mustArith "6 * 7 + 1")
  case primsOrErr of
    Right r -> do
      let prims = srPrimops r
      check ref "primops observed" (not (null prims))
      check ref "primops all pure" (all (`elem` purePrimops) prims)
      check ref "dynamic gate clean" (gatePassed (checkEvalTrace (1, 1) prims))
    Left err -> check ref ("eval primops (" ++ renderSpliceError err ++ ")") False
  -- fuel refusal: zero fuel cannot complete even a trivial splice
  zf <- evalTotal (defaultEvalConfig { ecFuel = 0 }) (mustArith "6 * 7")
  case zf of
    Left _ -> check ref "zero fuel refuses" True
    Right v -> check ref ("zero fuel refuses (got " ++ show v ++ ")") False
  -- fuel refusal: tiny fuel cannot complete a deep splice
  tf <- evalTotal (defaultEvalConfig { ecFuel = 5 }) (mustArith "(1 + 2) * (3 + 4) * (5 + 6) * (7 + 8)")
  case tf of
    Left _ -> check ref "tiny fuel refuses" True
    Right v -> check ref ("tiny fuel refuses (got " ++ show v ++ ")") False
  -- determinism: rerun agrees
  let e42 = mustArith "6 * 7"
  r1 <- evalTotal defaultEvalConfig e42
  r2 <- evalTotal defaultEvalConfig e42
  checkEq ref "rerun agrees" r1 r2
  -- seven-target cross-compilation splice identity with zero iserv
  vals <- mapM (checkTarget ref) crossTargets
  check ref "seven targets agree" (all (== Right 43) vals && length vals == 7)
  -- unsupported expressions fail closed at lowering
  uv <- evalTotal defaultEvalConfig (VarE (mkNameQ Nothing "f"))
  case uv of
    Left (UnsupportedExp _) -> check ref "bare var unsupported" True
    _ -> check ref "bare var unsupported" False
  lv <- evalTotal defaultEvalConfig (LamE [VarP (mkNameQ Nothing "x")] (VarE (mkNameQ Nothing "x")))
  case lv of
    Left (UnsupportedExp _) -> check ref "lambda unsupported" True
    _ -> check ref "lambda unsupported" False
  -- impurity fails closed through the evaluation path
  case parseExp "runIO x" of
    Right bad -> do
      gv <- evalTotal defaultEvalConfig bad
      case gv of
        Left (GateRefusals _) -> check ref "eval gate refuses" True
        _ -> check ref "eval gate refuses" False
    Left err -> check ref ("bad plant parses (" ++ show err ++ ")") False
  checkEq ref "target count" 7 (length crossTargets)
  where
    mustArith src = case parseExp src of
      Right e -> e
      Left _ -> LitE (IntegerL 0)
    checkValue r (src, want) = do
      got <- evalStrTotal src
      checkEq r ("eval " ++ src) (Right want) got
    checkTarget r target = do
      let cfg = defaultEvalConfig { ecTarget = target }
      case parseExp "(6 * 7) + 1" of
        Right e -> do
          got <- evalTotal cfg e
          checkEq r ("target " ++ target) (Right 43) got
          return got
        Left err -> do
          check r ("target parses (" ++ show err ++ ")") False
          return (Left (UnsupportedExp "parse"))

-- ---------------------------------------------------------------------------
-- Content-addressed splice cache
-- ---------------------------------------------------------------------------

sCas :: IORef Counts -> IO ()
sCas ref = do
  e <- mustParseExp ref "cas e" "6 * 7"
  e2 <- mustParseExp ref "cas e2" "6 * 8"
  eRef <- mustParseExp ref "cas ref" "f 42"
  eCon <- mustParseExp ref "cas con" "MkPoint"
  let env0 = envFromDecs sampleDecs
      key = spliceKey e env0
  -- key shape: two 64-hex digests
  checkEq ref "expr hash length" 64 (length (ckExprHash key))
  checkEq ref "env hash length" 64 (length (ckEnvHash key))
  checkEq ref "key deterministic" key (spliceKey e env0)
  check ref "expr sensitive" (ckExprHash key /= ckExprHash (spliceKey e2 env0))
  check ref "render key joins" (renderKey key == ckExprHash key ++ ":" ++ ckEnvHash key)
  -- cache insert/lookup/size
  let c0 = emptyCache
  checkEq ref "empty size" 0 (cacheSize c0)
  let c1 = cacheInsert key (CasEntry 42 "jvm-unknown-java25-ghc") c0
  checkEq ref "insert size" 1 (cacheSize c1)
  case cacheLookup key c1 of
    Just entry -> do
      checkEq ref "lookup value" 42 (ceValue entry)
      checkEq ref "lookup target" "jvm-unknown-java25-ghc" (ceTarget entry)
    Nothing -> check ref "lookup hits" False
  check ref "miss on unknown" (cacheLookup (spliceKey e2 env0) c1 == Nothing)
  -- unrelated declaration edits preserve the key: zero re-evaluations.
  -- A changed reified data type deterministically invalidates splices
  -- that mention it, while splices that never mention it stay cached.
  let envUnrelated = envFromDecs (sampleDecs ++ either (const []) id (parseDecs "helper :: Int; helper = 1"))
      envChanged = envFromDecs (either (const []) id (parseDecs changedPointSrc))
  checkEq ref "unrelated edit preserves key" (spliceKey eRef env0) (spliceKey eRef envUnrelated)
  checkEq ref "other type change preserves f" (spliceKey eRef env0) (spliceKey eRef envChanged)
  check ref "type change invalidates" (spliceKey eCon env0 /= spliceKey eCon envChanged)
  check ref "unrelated edit keeps con" (spliceKey eCon env0 == spliceKey eCon envUnrelated)
  -- sliceEnv drops what the splice never mentions
  let sliced = sliceEnv e envUnrelated
  check ref "slice drops unrelated" (length (envVars sliced) == 0)
  let slicedRef = sliceEnv eRef envUnrelated
  checkEq ref "slice keeps mentioned" 1 (length (envVars slicedRef))
  -- end-to-end: cached value reused, changed context re-evaluates
  spliceE <- mustParseExp ref "cas splice" "(6 * 7) + 1"
  let k1 = spliceKey spliceE env0
      k2 = spliceKey spliceE envUnrelated
  checkEq ref "e2e keys agree" k1 k2
  ev <- evalTotal defaultEvalConfig spliceE
  case (cacheLookup k1 c1, ev) of
    (Nothing, Right v) -> do
      let c2 = cacheInsert k1 (CasEntry v "jvm-unknown-java25-ghc") c1
      checkEq ref "e2e evaluates once" 43 v
      case cacheLookup k2 c2 of
        Just hit -> checkEq ref "e2e cache hit" 43 (ceValue hit)
        Nothing -> check ref "e2e cache hit" False
    _ -> check ref "e2e flow" False
  where
    changedPointSrc = "data Point a = MkPoint { px :: a, py :: Int, pz :: Int }; data Two = A | B; f :: Int -> Int; f x = x"

-- ---------------------------------------------------------------------------
-- Quasi-quoters
-- ---------------------------------------------------------------------------

sQuasi :: IORef Counts -> IO ()
sQuasi ref = do
  checkEq ref "blessed count" 4 (length blessedQuasiQuoters)
  mapM_ (checkBlessed ref) ["sql", "regex", "uri", "fmt"]
  -- each blessed quoter expands to a pure application over the body
  mapM_ (checkExpand ref)
    [ ("sql", "select 1", "Database")
    , ("regex", "a+b", "Text.Regex")
    , ("uri", "https://x", "Network.URI")
    , ("fmt", "{x}", "Text.Fmt")
    ]
  -- unknown quoters fail closed in expansion and in the gate
  case expandQuasiQuoter "evil" "runIO" of
    Left _ -> check ref "unknown quoter rejected" True
    Right _ -> check ref "unknown quoter rejected" False
  check ref "unknown quoter gate" (not (gatePassed (checkSpliceUnit (1, 1) (UnitQuasi "evil" "x"))))
  where
    checkBlessed r q =
      check r ("blessed " ++ q) (q `elem` blessedQuasiQuoters)
    checkExpand r (q, body, modul) = case expandQuasiQuoter q body of
      Right (AppE (VarE f) (LitE (StringL b))) -> do
        check r (q ++ " expands") True
        checkEq r (q ++ " body") body b
        checkEq r (q ++ " module") (Just modul) (nameModule f)
      Right x -> check r (q ++ " shape (got " ++ renderExp x ++ ")") False
      Left err -> check r (q ++ " expands (" ++ err ++ ")") False

-- ---------------------------------------------------------------------------
-- Typed splices, typed quotes, Code Q, and class reification
-- ---------------------------------------------------------------------------

sTyped :: IORef Counts -> IO ()
sTyped ref = do
  -- typed quote and typed splice surface shapes
  case parseSpliceUnit "[|| f x ||]" of
    Right (UnitQuoteTyped (TExpE inner)) ->
      checkEq ref "typed quote inner" "(f x)" (renderExp inner)
    Right u -> check ref ("typed quote shape (got " ++ show u ++ ")") False
    Left err -> check ref ("typed quote parses (" ++ show err ++ ")") False
  case parseSpliceUnit "$$(f x)" of
    Right (UnitSplice TypedSplice inner) ->
      checkEq ref "typed splice inner" "((f x))" (renderExp inner)
    Right u -> check ref ("typed splice shape (got " ++ show u ++ ")") False
    Left err -> check ref ("typed splice parses (" ++ show err ++ ")") False
  case parseSpliceUnit "[|| 6 * 7 ||]" of
    Right (UnitQuoteTyped (TExpE inner)) ->
      checkEq ref "typed quote arith" "(6 * 7)" (renderExp inner)
    Right u -> check ref ("typed arith shape (got " ++ show u ++ ")") False
    Left err -> check ref ("typed arith parses (" ++ show err ++ ")") False
  -- typed splices evaluate through the same BCOv2 path: $$(6*7) = 42
  case parseExp "6 * 7" of
    Right e -> do
      got <- evalTotal defaultEvalConfig e
      checkEq ref "typed payload eval" (Right 42) got
      case evalSplice defaultEvalConfig e of
        Right r -> checkEq ref "typed splice back" (LitE (IntegerL 42)) (srExp r)
        Left err -> check ref ("typed splice back (" ++ renderSpliceError err ++ ")") False
    Left err -> check ref ("typed payload parses (" ++ show err ++ ")") False
  -- Code Q: unCode . Code is the identity, TExpE wraps the payload
  let codeX = Code (TExpE (LitE (IntegerL 9))) :: Code () Integer
  checkEq ref "code round-trip" (TExpE (LitE (IntegerL 9))) (unCode codeX)
  checkEq ref "code render" "[|| 9 ||]" (renderExp (unCode codeX))
  -- staged power: 3^n for n = 0..10 through Horner-free chains
  mapM_ (checkStagedPower ref)
    [(0, 1), (1, 3), (2, 9), (3, 27), (4, 81), (5, 243)
    , (6, 729), (7, 2187), (8, 6561), (9, 19683), (10, 59049)]
  -- staged polynomials: extra coefficient shapes
  mapM_ (checkStagedPoly ref)
    [ ([0], 5, 0), ([7], 99, 7), ([1, 1], 10, 11)
    , ([2, 3], 4, 14), ([1, 0, 1], 5, 26), ([5, 4, 3, 2], 2, 41)
    ]
  -- class reification over a directly built class + instance
  let cName = mkNameQ Nothing "C"
      aName = mkNameQ Nothing "a"
      twoN = mkNameQ Nothing "Two"
      cls = ClassD [] cName [PlainTV aName] [] []
      inst = InstanceD Nothing [] (AppT (ConT cName) (ConT twoN)) []
      envC = envFromDecs (sampleDecs ++ [cls, inst])
  case reify envC cName of
    Right (ClassI _ [InstanceD _ _ _ _]) -> check ref "reify class" True
    Right _ -> check ref "reify class shape" False
    Left err -> check ref ("reify class (" ++ show err ++ ")") False
  case reifyInstances envC cName of
    Right [InstanceD _ _ _ _] -> check ref "class instances attach" True
    Right ds -> check ref ("class instances attach (got " ++ show (length ds) ++ ")") False
    Left err -> check ref ("class instances (" ++ show err ++ ")") False
  -- instances attach to the type head too
  case reifyInstances envC twoN of
    Right [InstanceD _ _ _ _] -> check ref "type head instances attach" True
    Right ds -> check ref ("type head instances (got " ++ show (length ds) ++ ")") False
    Left err -> check ref ("type head instances (" ++ show err ++ ")") False
  -- no instances is still success: an empty list, not a failure
  case reifyInstances (envFromDecs sampleDecs) twoN of
    Right [] -> check ref "empty instances succeed" True
    Right ds -> check ref ("empty instances (got " ++ show (length ds) ++ ")") False
    Left err -> check ref ("empty instances (" ++ show err ++ ")") False
  -- roles: nullary constructors take no roles; classes take none
  case reifyRoles envC twoN of
    Right [] -> check ref "nullary roles empty" True
    Right rs -> check ref ("nullary roles (got " ++ show rs ++ ")") False
    Left err -> check ref ("nullary roles (" ++ show err ++ ")") False
  case reifyRoles envC cName of
    Left (NotATyCon _) -> check ref "class roles fail" True
    _ -> check ref "class roles fail" False
  -- rendering covers every role, overlap, fixity, and strategy
  mapM_ (checkRender ref)
    [ (renderRole NominalR, "nominal")
    , (renderRole RepresentationalR, "representational")
    , (renderRole PhantomR, "phantom")
    , (renderRole InferR, "infer")
    , (renderDec (InstanceD (Just Overlappable) [] (ConT (mkNameQ Nothing "C")) []), "instance overlappable C where ")
    , (renderDec (InstanceD (Just Overlapping) [] (ConT (mkNameQ Nothing "C")) []), "instance overlapping C where ")
    , (renderDec (InstanceD (Just Overlaps) [] (ConT (mkNameQ Nothing "C")) []), "instance overlaps C where ")
    , (renderDec (InstanceD (Just Incoherent) [] (ConT (mkNameQ Nothing "C")) []), "instance incoherent C where ")
    , (renderDec (InfixD InfixL 6 (mkNameQ Nothing "+")), "infixl 6 +")
    , (renderDec (InfixD InfixR 5 (mkNameQ Nothing "+")), "infixr 5 +")
    , (renderDec (InfixD InfixN 4 (mkNameQ Nothing "==")), "infix 4 ==")
    , (renderDec (StandaloneDerivD (Just StockStrategy) [] (ConT (mkNameQ Nothing "Int"))), "deriving stock Int")
    , (renderDec (StandaloneDerivD (Just AnyclassStrategy) [] (ConT (mkNameQ Nothing "Int"))), "deriving anyclass Int")
    , (renderDec (StandaloneDerivD (Just NewtypeStrategy) [] (ConT (mkNameQ Nothing "Int"))), "deriving newtype Int")
    ]
  where
    checkStagedPower r (n, want) = case stagedPower (LitE (IntegerL 3)) n of
      Right code -> case unCode code of
        TExpE x -> do
          check r ("staged power typed " ++ show n) True
          got <- evalTotal defaultEvalConfig x
          checkEq r ("staged power 3^" ++ show n) (Right want) got
        _ -> check r "staged power typed" False
      Left err -> check r ("staged power (" ++ show err ++ ")") False
    checkStagedPoly r (coeffs, at, want) = case stagedPoly (LitE (IntegerL at)) coeffs of
      Right code -> case unCode code of
        TExpE x -> do
          check r ("staged poly typed " ++ show coeffs) True
          got <- evalTotal defaultEvalConfig x
          checkEq r ("staged poly " ++ show coeffs ++ " @" ++ show at) (Right want) got
        _ -> check r "staged poly typed" False
      Left err -> check r ("staged poly (" ++ show err ++ ")") False
    checkRender r (got, want) = checkEq r ("render " ++ want) want got

-- ---------------------------------------------------------------------------
-- Fuel-bounded let splices, including non-terminating loops
-- ---------------------------------------------------------------------------

sLoopFuel :: IORef Counts -> IO ()
sLoopFuel ref = do
  -- positive let splices evaluate through thunk groups
  mapM_ (checkLet ref)
    [ ("let x = 1 in x", 1)
    , ("let x = 6 * 7 in x", 42)
    , ("let x = 6 * 7 in x + 1", 43)
    , ("let x = 1 in let y = 2 in x + y", 3)
    , ("let x = 1 in let x = 2 in x", 2)
    , ("let a = 10 in let b = 20 in a * b + a", 210)
    , ("let x = 2 in if x == 2 then 10 else 20", 10)
    , ("let x = 3 in case x of 3 -> 30; _ -> 0", 30)
    , ("let x = 4 in negate x", -4)
    , ("let x = 10 in x quot 3", 3)
    , ("let x = 6 in x * x", 36)
    , ("let x = 1 in let y = x + 1 in y * 10", 20)
    ]
  -- a non-terminating splice fails closed with fuel exhaustion, never hangs
  case parseExp "let loop = loop in loop" of
    Right e -> do
      check ref "loop parses" True
      check ref "loop gate clean" (gatePassed (checkExp (1, 1) e))
      tiny <- evalTotal (defaultEvalConfig { ecFuel = 1000 }) e
      case tiny of
        Left (FuelExhausted _) -> check ref "tiny fuel exhausts loop" True
        _ -> check ref "tiny fuel exhausts loop" False
      full <- evalTotal defaultEvalConfig e
      case full of
        Left (FuelExhausted _) -> check ref "default fuel exhausts loop" True
        _ -> check ref "default fuel exhausts loop" False
      again <- evalTotal (defaultEvalConfig { ecFuel = 1000 }) e
      checkEq ref "exhaustion deterministic" tiny again
      case evalSplice (defaultEvalConfig { ecFuel = 1000 }) e of
        Left err -> check ref "loop error mentions fuel" ("fuel" `isInfixOf` renderSpliceError err)
        Right _ -> check ref "loop error mentions fuel" False
    Left err -> check ref ("loop parses (" ++ show err ++ ")") False
  -- cross-name references that never resolve fail closed at lowering
  case parseExp "let x = y in let y = 1 in x" of
    Right e -> do
      check ref "unresolved parses" True
      uv <- evalTotal defaultEvalConfig e
      case uv of
        Left (UnsupportedExp _) -> check ref "unresolved unsupported" True
        _ -> check ref "unresolved unsupported" False
    Left err -> check ref ("unresolved parses (" ++ show err ++ ")") False
  -- function bindings in splices fail closed (values only)
  case parseExp "let f x = x in f 1" of
    Right e -> do
      check ref "funlet parses" True
      fv <- evalTotal defaultEvalConfig e
      case fv of
        Left (UnsupportedExp _) -> check ref "funlet unsupported" True
        _ -> check ref "funlet unsupported" False
    Left err -> check ref ("funlet parses (" ++ show err ++ ")") False
  where
    isInfixOf needle hay = any (needle `isPrefixOf`) (tails hay)
    isPrefixOf [] _ = True
    isPrefixOf _ [] = False
    isPrefixOf (a : as) (b : bs) = a == b && isPrefixOf as bs
    tails [] = [[]]
    tails xs@(_ : rest) = xs : tails rest
    checkLet r (src, want) = case parseExp src of
      Left err -> check r (src ++ " parses (" ++ show err ++ ")") False
      Right e -> do
        check r (src ++ " parses") True
        check r (src ++ " gate clean") (gatePassed (checkExp (1, 1) e))
        got <- evalTotal defaultEvalConfig e
        checkEq r ("let " ++ src) (Right want) got

-- ---------------------------------------------------------------------------
-- Impurity gate: extended negative plants (TODO.md:580 full coverage)
-- ---------------------------------------------------------------------------

extraPlants :: [(String, String, ImpurityCategory)]
extraPlants =
  [ ("qRunIO", "qRunIO x", CatRunIO)
  , ("qAddForeignFilePath", "qAddForeignFilePath x", CatFileIO)
  , ("bitSizeMaybe", "bitSizeMaybe (0 :: Int)", CatWordSizeProbe)
  , ("wordSizeAsInt", "wordSizeAsInt x", CatWordSizeProbe)
  , ("intSizeInBits", "intSizeInBits x", CatWordSizeProbe)
  , ("targetByteOrder", "targetByteOrder", CatEndiannessProbe)
  , ("dlsym", "dlsym x", CatIservRpc)
  , ("peekByteOff", "peekByteOff x 0", CatStorable)
  , ("pokeByteOff", "pokeByteOff x 0 1", CatStorable)
  , ("getEnvironment", "getEnvironment", CatEnvIO)
  , ("setEnv", "setEnv x y", CatEnvIO)
  , ("getCPUTime", "getCPUTime", CatClockIO)
  , ("readCreateProcess", "readCreateProcess x y", CatProcessIO)
  , ("unsafeDupable", "unsafeDupablePerformIO x", CatUnsafePerform)
  , ("stableptr", "Foreign.StablePtr x", CatForeignPtr)
  , ("callProcess", "callProcess x y", CatProcessIO)
  , ("connect", "connect x", CatNetworkIO)
  , ("createDirectory", "createDirectory x", CatDirIO)
  , ("doesFileExist", "doesFileExist x", CatFileIO)
  , ("getFileSize", "getFileSize x", CatFileIO)
  , ("openFile", "openFile x y", CatFileIO)
  , ("appendFile", "appendFile x y", CatFileIO)
  , ("hPutStr", "hPutStr x y", CatFileIO)
  , ("setCurrentDirectory", "setCurrentDirectory x", CatDirIO)
  , ("getProcessID", "getProcessID", CatProcessIO)
  ]

sGateExtra :: IORef Counts -> IO ()
sGateExtra ref = do
  checkEq ref "extra plant count" 25 (length extraPlants)
  mapM_ (checkPlant ref) extraPlants
  -- raw-text path: embedded toolchain probes fail closed inside quotes
  case parseSpliceUnit "[| compilerVersion x |]" of
    Right unit -> checkGate ref "raw compilerVersion" (1, 1) CatSystemInfo (checkSpliceUnit (1, 1) unit)
    Left err -> check ref ("raw compilerVersion parses (" ++ show err ++ ")") False
  -- blessed quasi-quoter expansions are themselves gate-clean
  mapM_ (checkQuasiClean ref) ["sql", "regex", "uri", "fmt"]
  -- dynamic trace: file-path and FFI services fail closed by category
  mapM_ (checkDyn ref)
    [ ("qAddForeignFilePath", "qAddForeignFilePath", CatFileIO)
    , ("dlsym-service", "dlsym", CatIservRpc)
    , ("peekByteOff-service", "peekByteOff", CatStorable)
    , ("sizeOf-service", "sizeOf", CatStorable)
    , ("wordSizeAsInt-service", "wordSizeAsInt#", CatWordSizeProbe)
    , ("system-arch-service", "System.Info.arch", CatSystemInfo)
    ]
  where
    checkQuasiClean r q = case expandQuasiQuoter q "x" of
      Right e -> check r (q ++ " expansion gate clean") (gatePassed (checkExp (1, 1) e))
      Left err -> check r (q ++ " expands (" ++ err ++ ")") False
    checkDyn r (label, svc, cat) =
      checkGate r ("dynamic " ++ label) (1, 1) cat (checkEvalTrace (1, 1) [svc])

-- ---------------------------------------------------------------------------
-- Slice 6: quasiquote pattern direction and sandboxed dependencies
-- ---------------------------------------------------------------------------

sSlice6 :: IORef Counts -> IO ()
sSlice6 ref = do
  -- quotePat direction: every blessed quoter matches the literal body.
  mapM_ (checkPatExp ref) ["sql", "regex", "uri", "fmt"]
  -- unknown quoters fail closed in the pattern direction too.
  case expandQuasiPat "evil" "runIO" of
    Left _err -> check ref "unknown quoter pat rejected" True
    Right _got -> check ref "unknown quoter pat rejected" False
  -- pattern expansions are gate-clean.
  mapM_ (checkPatClean ref) ["sql", "regex", "uri", "fmt"]
  -- pattern-position units: [p| .. |] passes through, blessed
  -- quasiquotes expand, and splice units fail closed.
  case parseSpliceUnit "[p| x |]" of
    Right u -> case expandUnitPat u of
      Right (VarP _) -> check ref "quote-pat unit expands" True
      Right p -> check ref ("quote-pat shape (got " ++ show p ++ ")") False
      Left err -> check ref ("quote-pat expands (" ++ err ++ ")") False
    Left err -> check ref ("quote-pat parses (" ++ show err ++ ")") False
  mapM_ (checkUnitQuasiPat ref) ["sql", "regex", "uri", "fmt"]
  case parseSpliceUnit "$(f x)" of
    Right u -> case expandUnitPat u of
      Left _err -> check ref "splice unit refused in patterns" True
      Right p -> check ref ("splice unit refused in patterns (got " ++ show p ++ ")") False
    Left err -> check ref ("splice parses (" ++ show err ++ ")") False
  case expandUnitPat (UnitQuasi "evil" "x") of
    Left _err -> check ref "evil quasi refused in patterns" True
    Right _got -> check ref "evil quasi refused in patterns" False
  -- sandboxed dependency paths: relative literals pass, escapes fail.
  mapM_ (checkDepPath ref)
    [ ("dep-plain", "data/vals.txt", True)
    , ("dep-nested", "a/b/c.h", True)
    , ("dep-dot", "./x.txt", True)
    , ("dep-absolute", "/etc/passwd", False)
    , ("dep-parent", "../evil.txt", False)
    , ("dep-inner-parent", "a/../evil.txt", False)
    , ("dep-empty", "", False)
    , ("dep-drive", "C:evil.txt", False)
    ]
  -- sandboxed registrations pass the expression gate ...
  do e <- mustParseExp ref "dep-sandboxed" "qAddDependentFile \"data/vals.txt\""
     check ref "dep-sandboxed clean" (gatePassed (checkExp (2, 5) e))
  do e <- mustParseExp ref "dep-qualified" "Q.qAddDependentFile \"data/vals.txt\""
     check ref "dep-qualified clean" (gatePassed (checkExp (2, 5) e))
  -- ... while out-of-sandbox registrations fail closed by category.
  mapM_ (checkDepRefused ref)
    [ ("dep-abs-refused", "qAddDependentFile \"/etc/passwd\"")
    , ("dep-parent-refused", "qAddDependentFile \"../evil.txt\"")
    , ("dep-empty-refused", "qAddDependentFile \"\"")
    , ("dep-nonlit-refused", "qAddDependentFile x")
    ]
  -- qAddTopDecls is pure declaration metadata: gate-clean.
  do e <- mustParseExp ref "qAddTopDecls" "qAddTopDecls ds"
     check ref "qAddTopDecls clean" (gatePassed (checkExp (2, 5) e))
  -- stripping is conservative: impure company still refuses, and the
  -- blanked text keeps its length so neighbors cannot fuse.
  do e <- mustParseExp ref "dep-with-runio" "(qAddDependentFile \"a.txt\", runIO x)"
     checkGate ref "dep-with-runio" (2, 5) CatRunIO (checkExp (2, 5) e)
  checkEq ref "strip sandboxed"
    (replicate 25 ' ') (stripSandboxedDeps "qAddDependentFile \"a.txt\"")
  checkEq ref "strip keeps absolute"
    "qAddDependentFile \"/x\"" (stripSandboxedDeps "qAddDependentFile \"/x\"")
  checkEq ref "strip keeps identifier prefix"
    "myqAddDependentFile \"a\"" (stripSandboxedDeps "myqAddDependentFile \"a\"")
  -- quote bodies inherit the sandbox: sandboxed registrations pass,
  -- out-of-sandbox ones fail closed as CatFileIO.
  case parseSpliceUnit "[| qAddDependentFile \"a.txt\" |]" of
    Right unit ->
      check ref "quote dep sandboxed clean"
        (gatePassed (checkSpliceUnit (1, 1) unit))
    Left err -> check ref ("quote dep parses (" ++ show err ++ ")") False
  case parseSpliceUnit "[| qAddDependentFile \"/etc/passwd\" |]" of
    Right unit ->
      checkGate ref "quote dep absolute" (1, 1) CatFileIO
        (checkSpliceUnit (1, 1) unit)
    Left err -> check ref ("quote dep abs parses (" ++ show err ++ ")") False
  where
    checkPatExp r q = case expandQuasiPat q "body" of
      Right (LitP (StringL b)) -> do
        check r (q ++ " pat expands") True
        checkEq r (q ++ " pat body") "body" b
      Right p -> check r (q ++ " pat shape (got " ++ show p ++ ")") False
      Left err -> check r (q ++ " pat expands (" ++ err ++ ")") False
    checkPatClean r q = case expandQuasiPat q "x" of
      Right p -> check r (q ++ " pat gate clean") (gatePassed (checkPat (1, 1) p))
      Left err -> check r (q ++ " pat expands (" ++ err ++ ")") False
    checkUnitQuasiPat r q = case expandUnitPat (UnitQuasi q "body") of
      Right (LitP (StringL b)) -> checkEq r (q ++ " unit pat body") "body" b
      Right p -> check r (q ++ " unit pat shape (got " ++ show p ++ ")") False
      Left err -> check r (q ++ " unit pat expands (" ++ err ++ ")") False
    checkDepPath r (label, path, want) =
      checkEq r ("sandboxed " ++ label) want (isSandboxedDepPath path)
    checkDepRefused r (label, src) = case parseExp src of
      Left err -> check r (label ++ " parses (" ++ show err ++ ")") False
      Right e -> checkGate r label (2, 5) CatFileIO (checkExp (2, 5) e)

-- ---------------------------------------------------------------------------
-- Slice 6 burndown: lens/JSON shapes, typed splices, nested spans, hygiene
-- ---------------------------------------------------------------------------
--
-- Note [Slice 6 burndown names and spans]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The burndown universe covers @makeLenses@-style accessor generation,
-- @deriveJSON@-style constructor tags, typed splices @[|| .. ||]@ \/
-- @$$(..)@, and nested quasiquoters. This section pins the exact
-- library rules ('lensTripleFor', 'jsonTagFor'), the typed-splice
-- evaluation path, span preservation through nested expansion
-- ('expandNestedLoc', 'expandNestedQuasiLoc',
-- 'expandNestedQuasiPatLoc'), and 'newName' hygiene across occurrence
-- seeds ('bindersDisjoint', 'nestedSeed'). Impurity refusal stays
-- fail-closed: the gate sections above own every 'runIO'\/file\/network
-- probe, so this section asserts only pure shapes.
sSlice6Burndown :: IORef Counts -> IO ()
sSlice6Burndown ref = do
  let env = envFromDecs sampleDecs
      point = mkNameQ Nothing "Point"
      two = mkNameQ Nothing "Two"
  -- lensTripleFor names the exact makeLenses rule for one field ...
  checkEq ref "lens triple px"
    (mkNameQ Nothing "viewPx", mkNameQ Nothing "setPx", mkNameQ Nothing "overPx")
    (lensTripleFor (mkNameQ Nothing "px"))
  checkEq ref "lens triple py"
    (mkNameQ Nothing "viewPy", mkNameQ Nothing "setPy", mkNameQ Nothing "overPy")
    (lensTripleFor (mkNameQ Nothing "py"))
  -- ... and the generated group really binds that triple.
  case makeLenses env 42 point of
    Right ds -> do
      let (v, s, o) = lensTripleFor (mkNameQ Nothing "px")
      check ref "lens group binds view" (any (bindsName v) ds)
      check ref "lens group binds set" (any (bindsName s) ds)
      check ref "lens group binds over" (any (bindsName o) ds)
    Left err -> check ref ("lens group (" ++ show err ++ ")") False
  -- jsonTagFor names the exact deriveJSON rule: the constructor base.
  checkEq ref "json tag Card" "Card" (jsonTagFor (mkNameQ Nothing "Card"))
  checkEq ref "json tag A" "A" (jsonTagFor (mkNameQ Nothing "A"))
  -- deriveJSON over the sample sum encodes both constructor tags.
  case deriveJSON env two of
    Right [toJ, _] -> do
      let rendered = renderDec toJ
      check ref "json sum tags A" ("\"A\"" `isInfixOf` rendered)
      check ref "json sum tags B" ("\"B\"" `isInfixOf` rendered)
    Right ds -> check ref ("json sum shape (got " ++ show (length ds) ++ ")") False
    Left err -> check ref ("json sum (" ++ show err ++ ")") False
  -- typed quote expands deterministically through the unit pipeline.
  case parseSpliceUnit "[|| 6 * 7 ||]" of
    Right u -> do
      checkEq ref "typed quote unit" "[|| (6 * 7) ||]" (expandOrFail u)
      checkEq ref "typed quote deterministic" (expandOrFail u) (expandOrFail u)
    Left err -> check ref ("typed quote parses (" ++ show err ++ ")") False
  -- typed splice evaluates through BCOv2 and splices back as a literal.
  case parseSpliceUnit "$$(6 * 7)" of
    Right u -> checkEq ref "typed splice value" "42" (expandOrFail u)
    Left err -> check ref ("typed splice parses (" ++ show err ++ ")") False
  -- nested typed expansion: the inner splice evaluates, the outer
  -- quotation shape survives.
  case parseSpliceUnit "[|| $(6 * 7) ||]" of
    Right u -> checkEq ref "nested typed value" "[|| 42 ||]" (expandOrFail u)
    Left err -> check ref ("nested typed parses (" ++ show err ++ ")") False
  -- nested quasiquoter expansion preserves the occurrence span ...
  let loc = SpliceLoc 3 7
  case expandNestedQuasiLoc loc "sql" "select 1" of
    Right (e, locOut) -> do
      checkEq ref "nested qq span" loc locOut
      checkEq ref "nested qq renders" "(Database.query \"select 1\")" (renderExp e)
      check ref "nested qq gate clean" (gatePassed (checkExp (3, 7) e))
    Left err -> check ref ("nested qq (" ++ err ++ ")") False
  case expandNestedQuasiPatLoc loc "regex" "a+b" of
    Right (p, locOut) -> do
      checkEq ref "nested qq pat span" loc locOut
      checkEq ref "nested qq pat renders" "\"a+b\"" (renderPat p)
    Left err -> check ref ("nested qq pat (" ++ err ++ ")") False
  -- ... while unknown quoters fail closed in both directions.
  case expandNestedQuasiLoc loc "evil" "runIO" of
    Left _ -> check ref "nested evil refused" True
    Right _ -> check ref "nested evil refused" False
  case expandNestedQuasiPatLoc loc "evil" "runIO" of
    Left _ -> check ref "nested evil pat refused" True
    Right _ -> check ref "nested evil pat refused" False
  -- span rendering matches the gate diagnostic prefix form.
  checkEq ref "span renders" "3:7" (renderSpliceLoc loc)
  checkEq ref "default span" (SpliceLoc 1 1) defaultSpliceLoc
  -- nested splice expansion preserves the occurrence span: a splice-free
  -- pure expression passes through unchanged with its span kept.
  case parseExp "(6 * 7) + 1" of
    Right e -> case expandNestedLoc defaultEvalConfig (2, 5) e of
      Right (out, spanOut) -> do
        checkEq ref "nested span kept" (2, 5) spanOut
        checkEq ref "nested span pure value" (renderExp e) (renderExp out)
      Left err -> check ref ("nested span expands (" ++ err ++ ")") False
    Left err -> check ref ("nested span parses (" ++ show err ++ ")") False
  -- hygiene: the witness separates 'NameU' binders by seed ...
  let d42 = FunD (newName 42 "tmp" 1) []
      d43 = FunD (newName 43 "tmp" 1) []
  check ref "seed binds" (not (null (boundUniques [d42])))
  check ref "seeds disjoint" (bindersDisjoint [d42] [d43])
  check ref "self overlaps" (not (bindersDisjoint [d42] [d42]))
  -- ... and 'makeLenses' freshened locals differ structurally across
  -- seeds while rendering identically (hygiene invisible to pretty output).
  case (makeLenses env 42 point, makeLenses env 43 point) of
    (Right a, Right b) -> do
      check ref "lens renders agree" (map renderDec a == map renderDec b)
      check ref "lens uniques differ" (a /= b)
    _ -> check ref "lens seeds expand" False
  -- ... and nesting depths separate from each other and the seed.
  check ref "depths separate" (nestedSeed 42 1 /= nestedSeed 42 2)
  check ref "depth differs from seed" (nestedSeed 42 1 /= 42)
  checkEq ref "seed deterministic" (nestedSeed 42 1) (nestedSeed 42 1)
  where
    isInfixOf needle hay = any (needle `isPrefixOf`) (tails hay)
    isPrefixOf [] _ = True
    isPrefixOf _ [] = False
    isPrefixOf (a : as) (b : bs) = a == b && isPrefixOf as bs
    tails [] = [[]]
    tails xs@(_ : rest) = xs : tails rest
    bindsName n d = case d of
      SigD m _ -> m == n
      FunD m _ -> m == n
      _ -> False
    expandOrFail u = case expandUnit defaultEvalConfig u of
      Right out -> out
      Left _ -> "<expand-failed>"

-- ---------------------------------------------------------------------------
-- Zero-iserv cross-target pipeline (PureThCrossTarget)
-- ---------------------------------------------------------------------------

sCrossTarget :: IORef Counts -> IO ()
sCrossTarget ref = do
  -- the triple matrix matches the seven-target cross-compilation matrix
  checkEq ref "xtarget count" 7 (length allXTargets)
  checkEq ref "triple count" 7 (length crossTargets)
  checkEq ref "triples match matrix" crossTargets (map xTargetTriple allXTargets)
  -- parse every target name plus the matrix selector, reject the rest
  mapM_ (checkParse ref)
    [ ("jvm", XJvm), ("clr", XClr), ("wasm", XWasm)
    , ("darwin-arm64", XDarwinArm64), ("linux-x86_64", XLinuxX86_64)
    , ("linux-rv64", XLinuxRv64), ("linux-arm32", XLinuxArm32)
    ]
  case parseXTarget "all" of
    Right Nothing -> check ref "parse all" True
    _ -> check ref "parse all" False
  case parseXTarget "plan9" of
    Left _ -> check ref "parse rejects" True
    Right _ -> check ref "parse rejects" False
  -- forbidden tools: nine shims that must never be consulted
  checkEq ref "forbidden tool count" 9 (length forbiddenTools)
  check ref "forbidden tools named" (all (`elem` forbiddenTools) ["iserv", "java", "python3", "wasmtime"])
  checkEq ref "poisoned env" ("PATH", "/nonexistent-poison") poisonedPathEnv
  -- artifact metadata: kinds, runners, verifiers, magic bytes
  mapM_ (checkArtifact ref)
    [ (XJvm, "jar", [0x50, 0x4B, 0x03, 0x04])
    , (XClr, "dll", [0x4D, 0x5A])
    , (XWasm, "wasm", [0x00, 0x61, 0x73, 0x6D])
    , (XDarwinArm64, "macho", [0xCF, 0xFA, 0xED, 0xFE])
    , (XLinuxX86_64, "elf-x86_64", [0x7F, 0x45, 0x4C, 0x46])
    , (XLinuxRv64, "elf-rv64", [0x7F, 0x45, 0x4C, 0x46])
    , (XLinuxArm32, "elf-arm32", [0x7F, 0x45, 0x4C, 0x46])
    ]
  checkEq ref "artifact kinds distinct" 7 (nubLen (map xTargetArtifact allXTargets))
  checkEq ref "verifiers distinct" 7 (nubLen (map xTargetVerifier allXTargets))
  checkEq ref "runners distinct" 7 (nubLen (map xTargetRunner allXTargets))
  -- one splice proved across all seven targets through BCOv2
  eProven <- mustParseExp ref "xproof e" "(6 * 7) + 1"
  let proofs = proveCrossTarget defaultEvalConfig eProven emptyReifyEnv
  checkEq ref "proof rows" 7 (length proofs)
  check ref "seven targets agree on 43" (targetsAgreeOn proofs 43)
  check ref "seven targets reject 44" (not (targetsAgreeOn proofs 44))
  check ref "proof keys identical" (case proofs of
    (p : _) -> all (== xpKey p) (map xpKey proofs)
    [] -> False)
  check ref "proof primops pure" (all (\p -> all (`elem` purePrimops) (xpPrimops p)) proofs)
  check ref "proof rows render" (all (\p -> xTargetTriple (xpTarget p) `isInfixOf` renderXProof p) proofs)
  check ref "proof values render" (all (\p -> "43" `isInfixOf` renderXProof p) proofs)
  -- a second splice agrees everywhere too
  eSecond <- mustParseExp ref "xproof e2" "(10 - 4) * (10 - 4)"
  let proofs2 = proveCrossTarget defaultEvalConfig eSecond emptyReifyEnv
  check ref "second splice agrees on 36" (targetsAgreeOn proofs2 36)
  -- MSTG stamping: every target gets its own triple-stamped module
  eMod <- mustParseExp ref "xproof mod" "6 * 7"
  vals <- mapM (checkStamp ref eMod) allXTargets
  check ref "seven stamps primop-identical" (case vals of
    (v : vs) -> all (== v) vs && length vals == 7
    [] -> False)
  -- spliceDecl splices values back as surface declarations
  let decl = spliceDecl "splicedAnswer" 43
  check ref "decl mentions name" ("splicedAnswer" `isInfixOf` renderDec decl)
  check ref "decl mentions value" ("43" `isInfixOf` renderDec decl)
  -- byte-identical CAS hits: one evaluation, six cross-target reuses
  evalCount <- newIORef (0 :: Int)
  eHit <- mustParseExp ref "xproof hit" "(6 * 7) + 1"
  let key = spliceKey eHit emptyReifyEnv
  ev <- evalCounted evalCount defaultEvalConfig eHit
  checkEq ref "cross-target value" (Right 43) ev
  let c0 = cacheInsert key (CasEntry 43 "jvm-unknown-java25-ghc") emptyCache
  checkEq ref "insert size" 1 (cacheSize c0)
  mapM_ (checkHit ref c0 key) (drop 1 crossTargets)
  nEvals <- readIORef evalCount
  checkEq ref "zero re-evaluations" 1 nEvals
  let (sharedKey, evals, hits) = cacheHitsAcrossTargets key
  checkEq ref "shared key" key sharedKey
  checkEq ref "proof evals" 1 evals
  checkEq ref "proof hits" 6 hits
  where
    isInfixOf needle hay = any (needle `isPrefixOf`) (tails hay)
    isPrefixOf [] _ = True
    isPrefixOf _ [] = False
    isPrefixOf (a : as) (b : bs) = a == b && isPrefixOf as bs
    tails [] = [[]]
    tails xs@(_ : rest) = xs : tails rest
    -- Note [INV-QUAL-004 Total strict folds]: 'nubLen' is an explicit
    -- total, strict, tail-recursive distinct-count ('goNub' threads a
    -- bang-pattern count and seen-list over a pattern-matched list),
    -- never a partial 'foldr', returning exactly the old fold's
    -- length on every input.
    nubLen :: (Eq a) => [a] -> Int
    nubLen xs = goNub (0 :: Int) [] xs
      where
        goNub !n _ [] = n
        goNub !n seen (y : ys)
          | y `elem` seen = goNub n seen ys
          | otherwise = goNub (n + 1) (y : seen) ys
    checkParse r (s, want) = case parseXTarget s of
      Right (Just t) -> checkEq r ("parse " ++ s) want t
      _ -> check r ("parse " ++ s) False
    checkArtifact r (t, wantKind, wantMagic) = do
      checkEq r ("artifact kind " ++ xTargetTriple t) wantKind (xTargetArtifact t)
      checkEq r ("artifact magic " ++ xTargetTriple t) wantMagic (xTargetMagic t)
      check r ("runner " ++ xTargetTriple t) (not (null (xTargetRunner t)))
      check r ("verifier " ++ xTargetTriple t) (not (null (xTargetVerifier t)))
    checkStamp r e t = case mstgForTarget defaultEvalConfig t e of
      Right m -> do
        checkEq r ("stamp " ++ xTargetTriple t) (xTargetTriple t) (mstgTargetOf m)
        return (usedPrimopsOf m)
      Left err -> do
        check r ("stamp " ++ xTargetTriple t ++ " (" ++ renderSpliceError err ++ ")") False
        return []
    evalCounted ctr cfg e = do
      modifyIORef' ctr (+ 1)
      evalTotal cfg e
    checkHit r c k target =
      check r ("cas hit for " ++ target) (maybe False ((== 43) . ceValue) (cacheLookup k c))
    mstgTargetOf = mstgTarget
    usedPrimopsOf = usedPrimops

-- ---------------------------------------------------------------------------
-- Standalone driver under a poisoned PATH
-- ---------------------------------------------------------------------------

-- | The @ghc-pure-th@ driver never spawns subprocesses: with 'PATH'
-- pointed at a nonexistent directory every mode still works because
-- evaluation stays inside the in-process 'BCOv2' interpreter.
sDriver :: IORef Counts -> IO ()
sDriver ref = do
  driverOrEnv <- lookupEnv "PURE_TH_DRIVER"
  exe <- getExecutablePath
  let driver = case driverOrEnv of
        Just p -> p
        Nothing -> exeDir exe ++ "/ghc-pure-th"
  present <- doesFileExist driver
  check ref "driver present" present
  if not present
    then check ref "driver modes run without binary" False
    else do
      tmp <- getTemporaryDirectory
      let dir = tmp ++ "/pure-th-driver-check"
      createDirectoryIfMissing True dir
      let writeCase name src = do
            let path = dir ++ "/" ++ name
            writeFile path src
            return path
      -- pure expansion under a poisoned PATH
      fPure <- writeCase "pure.hs" "[| 6 * 7 + 1 |]"
      (c1, o1, _) <- runPoisoned driver ["--expand", fPure]
      checkEq ref "driver pure exit" ExitSuccess c1
      checkEq ref "driver pure output" "((6 * 7) + 1)\n" o1
      -- evaluated splice under a poisoned PATH
      fEval <- writeCase "eval.hs" "$(6 * 7 + 1)"
      (c2, o2, _) <- runPoisoned driver ["--expand", fEval]
      checkEq ref "driver eval exit" ExitSuccess c2
      checkEq ref "driver eval output" "43\n" o2
      -- hermetic gate: a clean and a refused unit
      fClean <- writeCase "clean.hs" "[d| f x = x + 1 |]"
      (c3, o3, _) <- runPoisoned driver ["--check-hermetic", fClean]
      checkEq ref "driver clean exit" ExitSuccess c3
      checkEq ref "driver clean output" "hermetic: clean\n" o3
      fDirty <- writeCase "dirty.hs" "[d| f x = runIO x |]"
      (c4, _, e4) <- runPoisoned driver ["--check-hermetic", fDirty]
      check ref "driver refused exit" (c4 /= ExitSuccess)
      check ref "driver refused explains" (not (null e4))
      -- cross-target stamp under a poisoned PATH
      (c5, o5, _) <- runPoisoned driver ["--expand", "--target=clr-unknown-net10-ghc", fEval]
      checkEq ref "driver target exit" ExitSuccess c5
      checkEq ref "driver target output" "43\n" o5
      -- content-addressed cache reuse across runs
      let cas = dir ++ "/cas"
      (c6, o6, _) <- runPoisoned driver ["--expand", "--cas-dir=" ++ cas, fEval]
      checkEq ref "driver cache miss exit" ExitSuccess c6
      checkEq ref "driver cache miss output" "43\n" o6
      (c7, o7, _) <- runPoisoned driver ["--expand", "--cas-dir=" ++ cas, fEval]
      checkEq ref "driver cache hit exit" ExitSuccess c7
      checkEq ref "driver cache hit output" "43\n" o7
      _ <- try (removeDirectoryRecursive dir) :: IO (Either SomeException ())
      return ()
  where
    exeDir p = case break (== '/') (reverse p) of
      (_, []) -> "."
      (_, rest) -> reverse (drop 1 rest)
    runPoisoned bin args =
      readCreateProcessWithExitCode
        ((proc bin args) { env = Just [("PATH", "/nonexistent-poison")] })
        ""

-- ---------------------------------------------------------------------------
-- Slice 7: multi-module real-corpus aeson/lens qualification
-- ---------------------------------------------------------------------------
--
-- Note [Slice 7 corpus qualification]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Four corpus modules mirror the highest-frequency upstream @aeson@
-- (sum types with field-label modifiers, tagged\/untagged object
-- encodings, @omitNothingFields@) and @lens@ (polymorphic record
-- lenses, class-based @makeClassy@, prism generation @makePrisms@)
-- derivation shapes. The modules parse through the real 'parseDecs'
-- front end, combine into one multi-module 'ReifyEnv' (as a cabal
-- unit with four modules would), and every derivation runs purely
-- through 'PureThDerive' with zero 'IO' and zero @iserv@. This section
-- pins the modifier\/encoding rules, the generated declaration shapes
-- and counts, cross-module reification, polymorphic lens types, prism
-- and classy generation, and the gate-cleanliness of every generated
-- group.

-- | Corpus module sources: payment sums, user records, expression
-- sums, and a polymorphic record box.
corpusPaymentSrc :: String
corpusPaymentSrc = "data Payment = CardPay { cardNumber :: Int, cardCvv :: Int } | CashPay { cashAmount :: Int }"

corpusUserSrc :: String
corpusUserSrc = "data User = MkUser { userName :: Int, userAge :: Int }"

corpusExprSrc :: String
corpusExprSrc = "data Expr = Lit Int | Add Expr Expr"

corpusBoxSrc :: String
corpusBoxSrc = "data Box a = MkBox { boxVal :: a, boxCount :: Int }"

sSlice7Corpus :: IORef Counts -> IO ()
sSlice7Corpus ref = do
  -- every corpus module parses to exactly one declaration ...
  pDecs <- mustParseDecs ref "corpus payment" corpusPaymentSrc
  uDecs <- mustParseDecs ref "corpus user" corpusUserSrc
  eDecs <- mustParseDecs ref "corpus expr" corpusExprSrc
  bDecs <- mustParseDecs ref "corpus box" corpusBoxSrc
  checkEq ref "payment decl count" 1 (length pDecs)
  checkEq ref "user decl count" 1 (length uDecs)
  checkEq ref "expr decl count" 1 (length eDecs)
  checkEq ref "box decl count" 1 (length bDecs)
  let cenv = envFromDecs (pDecs ++ uDecs ++ eDecs ++ bDecs)
      payment = mkNameQ Nothing "Payment"
      user = mkNameQ Nothing "User"
      expr = mkNameQ Nothing "Expr"
      box = mkNameQ Nothing "Box"
  -- ... and every module reifies from the combined multi-module env.
  mapM_ (checkTyCon ref cenv) ["Payment", "User", "Expr", "Box"]
  -- modifier rules: the exact aeson fieldLabelModifier core ...
  checkEq ref "modifier id" "userName" (applyFieldModifier IdModifier "userName")
  checkEq ref "modifier drop" "name" (applyFieldModifier (DropPrefix "user") "userName")
  checkEq ref "modifier drop age" "age" (applyFieldModifier (DropPrefix "user") "userAge")
  checkEq ref "modifier missing prefix" "cashAmount" (applyFieldModifier (DropPrefix "card") "cashAmount")
  checkEq ref "modifier empty remainder" "user" (applyFieldModifier (DropPrefix "user") "user")
  checkEq ref "modifier lower" "cardPay" (applyFieldModifier LowerFirst "CardPay")
  checkEq ref "modifier lower idempotent" "name" (applyFieldModifier LowerFirst "name")
  checkEq ref "field label" "name" (fieldLabelFor (DropPrefix "user") (mkNameQ Nothing "userName"))
  checkEq ref "con tag" "cardPay" (conTagFor LowerFirst (mkNameQ Nothing "CardPay"))
  -- ... and the encoding keys, with omitNothingFields folded in.
  checkEq ref "default options" (JsonOptions IdModifier IdModifier TaggedObject False) defaultJsonOptions
  checkEq ref "key tagged" "taggedObject" (sumEncodingKey TaggedObject False)
  checkEq ref "key untagged+omit" "untaggedValue+omitNothingFields" (sumEncodingKey UntaggedValue True)
  checkEq ref "key single" "objectWithSingleField" (sumEncodingKey ObjectWithSingleField False)
  -- prism/classy naming rules mirror the lens conventions.
  checkEq ref "prism name" "_CardPay" (nameBase (prismNameFor (mkNameQ Nothing "CardPay")))
  checkEq ref "prism name lit" "_Lit" (nameBase (prismNameFor (mkNameQ Nothing "Lit")))
  checkEq ref "classy name" "HasBox" (nameBase (classyNameFor box))
  checkEq ref "classy name user" "HasUser" (nameBase (classyNameFor user))
  -- deriveJSONWith over the payment sum: modified tags and field
  -- labels are spelled in both directions, raw prefixed names are gone.
  let payOpts = JsonOptions (DropPrefix "card") LowerFirst TaggedObject False
  case deriveJSONWith payOpts cenv payment of
    Right [toJ, parseJ, encJ] -> do
      let tr = renderDec toJ
          pr = renderDec parseJ
          er = renderDec encJ
      check ref "payment toJSON card tag" ("\"cardPay{number,cvv}\"" `isInfixOf` tr)
      check ref "payment toJSON cash tag" ("\"cashPay{cashAmount}\"" `isInfixOf` tr)
      check ref "payment raw con literal gone" (not ("\"CardPay" `isInfixOf` tr))
      check ref "payment raw field literal gone" (not ("{cardNumber" `isInfixOf` tr))
      check ref "payment parse cash tag" ("\"cashPay{cashAmount}\"" `isInfixOf` pr)
      check ref "payment parse raw literal gone" (not ("\"CashPay" `isInfixOf` pr))
      check ref "payment encoding name" ("jsonEncodingPayment" `isInfixOf` er)
      check ref "payment encoding key" ("\"taggedObject\"" `isInfixOf` er)
      check ref "payment group gate clean" (gatePassed (checkDecs (1, 1) [toJ, parseJ, encJ]))
      checkEq ref "payment generated count" 3 (length [toJ, parseJ, encJ])
    Right ds -> check ref ("payment shape (got " ++ show (length ds) ++ ")") False
    Left err -> check ref ("payment derives (" ++ show err ++ ")") False
  -- the default options agree with deriveJSON on nullary sums ...
  case (deriveJSON cenv expr, deriveJSONWith defaultJsonOptions cenv expr) of
    (Right [t1, p1], Right [t2, p2, _]) -> do
      checkEq ref "default toJSON agrees" (renderDec t1) (renderDec t2)
      checkEq ref "default parseJSON agrees" (renderDec p1) (renderDec p2)
    _ -> check ref "default options agree" False
  -- ... while omitNothingFields flips only the witness key.
  case deriveJSONWith defaultJsonOptions cenv expr of
    Right [_, _, enc] ->
      check ref "omit off key" ("\"taggedObject\"" `isInfixOf` renderDec enc
        && not ("omitNothing" `isInfixOf` renderDec enc))
    _ -> check ref "omit off derives" False
  case deriveJSONWith defaultJsonOptions { optOmitNothingFields = True } cenv expr of
    Right [_, _, enc] ->
      check ref "omit on key" ("\"taggedObject+omitNothingFields\"" `isInfixOf` renderDec enc)
    _ -> check ref "omit on derives" False
  -- untagged and single-field encodings witness their own keys.
  case deriveJSONWith defaultJsonOptions { optSumEncoding = UntaggedValue } cenv expr of
    Right ds@[_, _, enc] -> do
      checkEq ref "untagged count" 3 (length ds)
      check ref "untagged key" ("\"untaggedValue\"" `isInfixOf` renderDec enc)
    _ -> check ref "untagged derives" False
  case deriveJSONWith defaultJsonOptions { optSumEncoding = ObjectWithSingleField } cenv expr of
    Right [_, _, enc] ->
      check ref "single key" ("\"objectWithSingleField\"" `isInfixOf` renderDec enc)
    _ -> check ref "single derives" False
  -- unknown and exotic inputs fail closed.
  case deriveJSONWith defaultJsonOptions cenv (mkNameQ Nothing "Nope") of
    Left _ -> check ref "deriveWith unknown fails" True
    Right _ -> check ref "deriveWith unknown fails" False
  case makePrisms cenv 7 (mkNameQ Nothing "Nope") of
    Left _ -> check ref "prisms unknown fails" True
    Right _ -> check ref "prisms unknown fails" False
  case makeClassy cenv 7 (mkNameQ Nothing "Nope") of
    Left (NotARecord _) -> check ref "classy unknown fails" True
    _ -> check ref "classy unknown fails" False
  case makeClassy cenv 7 expr of
    Left (NotARecord _) -> check ref "classy sum fails" True
    _ -> check ref "classy sum fails" False
  -- makePrisms over the expression sum: one SigD/FunD pair per
  -- constructor, bodies mention the constructor, group is gate-clean.
  case makePrisms cenv 42 expr of
    Right ds -> do
      checkEq ref "prism count" 4 (length ds)
      mapM_ (checkPrism ref ds) ["_Lit", "_Add"]
      case [b | FunD n [Clause _ (NormalB b) _] <- ds, nameBase n == "_Add"] of
        [addBody] -> do
          check ref "prism add mentions con" ("Add" `isInfixOf` renderExp addBody)
          check ref "prism add scrutinee" ("sAdd1" `isInfixOf` renderExp addBody)
        _ -> check ref "prism add body found" False
      check ref "prism group gate clean" (gatePassed (checkDecs (1, 1) ds))
      -- seed hygiene: renders agree, uniques differ.
      case makePrisms cenv 43 expr of
        Right ds2 -> do
          check ref "prism renders agree" (map renderDec ds == map renderDec ds2)
          check ref "prism uniques differ" (ds /= ds2)
        _ -> check ref "prism seed 43 expands" False
    Left err -> check ref ("prisms derive (" ++ show err ++ ")") False
  -- makeClassy over the polymorphic box: one class plus its instance.
  case makeClassy cenv 42 box of
    Right [ClassD _ cn _ _ methods, InstanceD _ _ headT meths] -> do
      checkEq ref "classy class name" "HasBox" (nameBase cn)
      checkEq ref "classy method count" 2 (length methods)
      checkEq ref "classy impl count" 2 (length meths)
      mapM_ (checkClassyMethod ref methods meths) ["lensBoxVal", "lensBoxCount"]
      check ref "classy instance head" ("HasBox" `isInfixOf` renderType headT)
      check ref "classy group gate clean" (gatePassed (checkDecs (1, 1)
        [ClassD [] cn [] [] methods, InstanceD Nothing [] headT meths]))
    Right ds -> check ref ("classy shape (got " ++ show (length ds) ++ ")") False
    Left err -> check ref ("classy derives (" ++ show err ++ ")") False
  -- polymorphic makeLenses: two fields keep the triple rule and the
  -- combinator types mention the applied @Box a@ record type.
  case makeLenses cenv 42 box of
    Right ds -> do
      checkEq ref "poly lens count" 12 (length ds)
      mapM_ (checkLensName ref ds)
        ["viewBoxVal", "setBoxVal", "overBoxVal", "viewBoxCount", "setBoxCount", "overBoxCount"]
      case [t | SigD n t <- ds, nameBase n == "viewBoxVal"] of
        [vt] -> check ref "poly lens applied type" ("(Box a)" `isInfixOf` renderType vt)
        _ -> check ref "poly lens sig found" False
      check ref "poly lens gate clean" (gatePassed (checkDecs (1, 1) ds))
    Left err -> check ref ("poly lenses (" ++ show err ++ ")") False
  -- cross-module records from the combined env keep Slice 6 shapes.
  case makeLenses cenv 42 user of
    Right ds -> checkEq ref "user lens count" 12 (length ds)
    Left err -> check ref ("user lenses (" ++ show err ++ ")") False
  where
    isInfixOf needle hay = any (needle `isPrefixOf`) (tails hay)
    isPrefixOf [] _ = True
    isPrefixOf _ [] = False
    isPrefixOf (a : as) (b : bs) = a == b && isPrefixOf as bs
    tails [] = [[]]
    tails xs@(_ : rest) = xs : tails rest
    mustParseDecs r label src = case parseDecs src of
      Right ds -> do
        check r (label ++ " parses") True
        return ds
      Left err -> do
        check r (label ++ " parses (" ++ show err ++ ")") False
        return []
    checkTyCon r env n = case reify env (mkNameQ Nothing n) of
      Right (TyConI _) -> check r ("reify " ++ n) True
      Right _ -> check r ("reify " ++ n ++ " shape") False
      Left err -> check r ("reify " ++ n ++ " (" ++ show err ++ ")") False
    checkLensName r ds n =
      check r ("lens " ++ n) (any (\d -> case d of SigD m _ -> nameBase m == n; FunD m _ -> nameBase m == n; _ -> False) ds)
    checkPrism r ds n =
      check r ("prism " ++ n) (any (\d -> case d of SigD m _ -> nameBase m == n; FunD m _ -> nameBase m == n; _ -> False) ds)
    checkClassyMethod r methods meths n =
      check r ("classy " ++ n)
        ( any (\d -> case d of SigD m _ -> nameBase m == n; _ -> False) methods
          && any (\d -> case d of FunD m _ -> nameBase m == n; _ -> False) meths)
