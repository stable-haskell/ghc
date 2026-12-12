-- SPDX-License-Identifier: Apache-2.0
-- | Regression check for Note [Int64 Machine Model] in
-- 'MstgToJvmClass': @Int#@ rides the 64-bit @J@ lane. Exact
-- reproducers (2147483647+1, 4294967295, 65536*65536) failed on the
-- legacy 32-bit lane at both pipeline extremes; positive cases cover
-- parameters, division, comparisons, and the preserved narrow
-- @Int32#@ wrap; negative cases refuse out-of-range literals and
-- entry arguments. Expected values are the native GHC @Int#
-- (64-bit) results for the same expressions.
module Main (main) where

import Control.Monad (forM, unless)
import Data.Char (isSpace)
import qualified Data.ByteString as BS
import System.Directory (createDirectoryIfMissing, getTemporaryDirectory)
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..), exitFailure)
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)
import System.Process (readProcessWithExitCode)

import qualified Jstg.Ast as JA
import MstgAst
import MstgOpt (defaultOptEnv, defaultPipeline, runMstgPipeline)
import MstgToJvmClass (JvmProgram (..), jvmAssembleJar, jvmCompileModules, mstgToJvmProgram)

g :: String -> MstgIdent
g name = MstgIdent (Just "test") (Just "W") "v" name Nothing Nothing
l :: String -> Integer -> MstgIdent
l name n = localIdent name n
intR, i32R :: MstgRep
intR = MstgRep "int"
i32R = MstgRep "int32"
mkModule :: String -> [MstgItem] -> MstgModule
mkModule name items = MstgModule "test" name "jvm25" "2.2-draft" [] [] [] [] [] items

lit :: String -> Integer -> MstgArg
lit rep n = MLitArg (NumberLit rep (show n))

op :: String -> MstgRep -> [MstgArg] -> MstgExpr
op name rep args = MOp (MPrimOp name) args [rep] Nothing

entry0 :: String -> MstgRep -> MstgExpr -> (MstgIdent, MstgItem)
entry0 name rep body =
  (ident, MBindGroup True [MstgBind (MstgBinder ident [rep] (Just False))
    (MClosure "reentrant" "current" [] [] body (Just [rep]) Nothing)])
  where ident = g name

data Kernel = Kernel String MstgModule String [Integer] Integer
kExact, kPos :: [Kernel]
kExact =
  [ Kernel "p2-plus" (mkModule "P2" [snd e]) (miName (fst e)) [] 2147483648
  , Kernel "p3-lit" (mkModule "P3" [snd e3]) (miName (fst e3)) [] 4294967295
  , Kernel "p4-mul" (mkModule "P4" [snd e4]) (miName (fst e4)) [] 4294967296
  , Kernel "p1-max" (mkModule "P1" [snd e1]) (miName (fst e1)) [] 2147483647
  ]
  where
    e = entry0 "entry" intR (op "+#" intR [lit "int" 2147483647, lit "int" 1])
    e3 = entry0 "entry" intR (MLit (NumberLit "int" "4294967295"))
    e4 = entry0 "entry" intR (op "*#" intR [lit "int" 65536, lit "int" 65536])
    e1 = entry0 "entry" intR (MLit (NumberLit "int" "2147483647"))
kPos =
  [ Kernel "param-plus" (mkModule "PP" [fun, ent]) (miName entId) [2147483647] 2147483648
  , Kernel "quot" (mkModule "PQ" [snd eq]) (miName (fst eq)) [] 1431655765
  , Kernel "sub-neg" (mkModule "PS" [snd es]) (miName (fst es)) [] (-2147483649)
  , Kernel "cmp-eq" (mkModule "PC" [snd ec]) (miName (fst ec)) [] 1
  , Kernel "cmp-lt" (mkModule "PL" [snd el]) (miName (fst el)) [] 0
  , Kernel "narrow32-wrap" (mkModule "PN" [snd en]) (miName (fst en)) [] (-2147483648)
  ]
  where
    xB = MstgBinder (l "x" 0) [intR] Nothing
    funId = g "plus1"
    fun = MBindGroup True [MstgBind (MstgBinder funId [intR] (Just False))
      (MClosure "reentrant" "current" [] [xB]
        (op "+#" intR [MVarArg (binderIdent xB), lit "int" 1]) (Just [intR]) Nothing)]
    entId = g "entry"
    ent = MBindGroup True [MstgBind (MstgBinder entId [intR] (Just False))
      (MClosure "reentrant" "current" [] [xB]
        (MApp funId [MVarArg (binderIdent xB)]) (Just [intR]) Nothing)]
    eq = entry0 "entry" intR (op "quot#" intR [lit "int" 4294967296, lit "int" 3])
    es = entry0 "entry" intR (op "-#" intR [lit "int" (-2147483648), lit "int" 1])
    ec = entry0 "entry" intR (op "==#" intR [lit "int" 2147483648, lit "int" 2147483648])
    el = entry0 "entry" intR (op "<#" intR [lit "int" 4294967295, lit "int" 0])
    en = entry0 "entry" i32R (op "plusInt32#" i32R [lit "int32" 2147483647, lit "int32" 1])

negKernels :: [Kernel]
negKernels =
  [ Kernel "neg-lit" (mkModule "NB" [snd eb]) (miName (fst eb)) [] 0
  , Kernel "neg-arg" (mkModule "NA" [snd ea]) (miName (fst ea)) [9223372036854775808] 0
  , Kernel "neg-text" (mkModule "NT" [snd et]) (miName (fst et)) [] 0
  ]
  where
    eb = entry0 "entry" intR (MLit (NumberLit "int" "9223372036854775808"))
    ea = entry0 "entry" intR (MLit (NumberLit "int" "0"))
    et = entry0 "entry" intR (MLit (NumberLit "int" "abc"))

-- Canonical Num-dict application triad (two-module shape of the
-- pinned -O0 repro: @entry = Lib.val `op` 35@ lowers to
-- @op $fNumInt Lib.val entry_sat@ with @op@ a class-op external).
-- Positives compute the real $fNumInt operation (64-bit); negatives
-- with a non-Int dictionary must never yield the Int result.
data NumKernel = NumKernel String String String [Integer] Integer Bool

numPos, numNeg :: [NumKernel]
numPos =
  [ NumKernel "dict-plus-exact" "+" "$fNumInt" [7, 35] 42 False
  , NumKernel "dict-minus" "-" "$fNumInt" [35, 7] 28 False
  , NumKernel "dict-mul64" "*" "$fNumInt" [65536, 65536] 4294967296 False
  , NumKernel "dict-negate" "negate" "$fNumInt" [-5] 5 False
  , NumKernel "dict-abs" "abs" "$fNumInt" [-4294967296] 4294967296 False
  , NumKernel "dict-signum-neg" "signum" "$fNumInt" [-9] (-1) False
  , NumKernel "dict-signum-zero" "signum" "$fNumInt" [0] 0 False
  ]
numNeg =
  [ NumKernel "dict-integer-plus" "+" "$fNumInteger" [7, 35] 42 True
  , NumKernel "dict-frominteger-op" "fromInteger" "$fNumInt" [7] 7 True
  ]

jgi :: String -> String -> String -> String -> JA.AstIdent
jgi u m ns n = JA.AstIdent JA.BindingEntity (Just u) (Just m) ns n Nothing Nothing
jconIzh, jtyInt :: JA.AstIdent
jconIzh = JA.AstIdent JA.ConstructorEntity (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "I#" (Just "Int") Nothing
jtyInt = JA.AstIdent JA.TyconEntity (Just "ghc-internal") (Just "GHC.Internal.Types") "t" "Int" Nothing Nothing
liftedR :: JA.AstRep
liftedR = JA.AstRep "lifted"

numDocs :: NumKernel -> [JA.AstDoc]
numDocs (NumKernel _ opName dict vals _ _) =
  let opId = jgi "ghc-internal" "GHC.Internal.Num" "v" opName
      dictId = jgi "ghc-internal" "GHC.Internal.Num" "v" dict
      valId = jgi "main" "Lib" "v" "val"
      satId = jgi "main" "Main" "v" "entry_sat"
      entId = jgi "main" "Main" "v" "entry"
      argIds = case vals of
        (_ : _ : _) -> [valId, satId]
        _ -> [valId]
      litArg n = JA.AstLitArg (JA.NumberLiteral "int" (show n))
      conRhs n = JA.AstConRhs "dont-care" jconIzh [litArg n] Nothing
      bind i rhs = JA.AstBindGroup False [JA.AstBind (JA.AstBinder i [liftedR] (Just True)) rhs]
      decls = [JA.AstConstructor jconIzh jtyInt 1 1 (JA.FieldReps [JA.AstRep "int"])]
      tys = [JA.AstTycon jtyInt [(jconIzh, 1)]]
      ext i a k = JA.AstExternal i a "absent" k (Just [liftedR]) Nothing
      mainItems = case vals of
        (_ : y : _) -> [bind satId (conRhs y), entryItem]
        _ -> [entryItem]
      entryItem = bind entId (JA.AstClosure "updatable" "caf" [] []
        (JA.AstApp opId (JA.AstVar dictId : map JA.AstVar argIds)) (Just [liftedR]) Nothing)
      mainDoc = JA.AstDoc "2.2-draft" "main" "Main" [] mainItems decls tys
        [ext opId 1 "class-op", ext dictId 0 "other", ext valId 0 "other"]
      libDoc = JA.AstDoc "2.2-draft" "main" "Lib" [] [bind valId (conRhs (case vals of (v : _) -> v; [] -> 0))] decls tys []
  in [mainDoc, libDoc]

trim :: String -> String
trim = reverse . dropWhile isSpace . reverse . dropWhile isSpace
dotName :: String -> String
dotName = map (\c -> if c == '/' then '.' else c)
main :: IO ()
main = do
  jh <- lookupEnv "JAVA_HOME"
  let javaBin = maybe "java" (</> "bin/java") jh
  tmp <- getTemporaryDirectory
  let dir = tmp </> "mstg-int64-width-check"
  createDirectoryIfMissing True dir
  oks <- mapM (runKernel javaBin dir) (kExact ++ kPos)
  negs <- mapM runNegative negKernels
  numOks <- mapM (runNumKernel javaBin dir False) numPos
  numNegOks <- mapM (runNumKernel javaBin dir True) numNeg
  let allOks = oks ++ negs ++ numOks ++ numNegOks
  unless (and allOks) $ do
    hPutStrLn stderr ("MstgInt64WidthCheck: FAILED (" ++ show (length (filter not allOks))
      ++ "/" ++ show (length allOks) ++ " checks)")
    exitFailure
  putStrLn ("MstgInt64WidthCheck: all " ++ show (length allOks) ++ " checks passed")
  where
    runKernel javaBin dir (Kernel name mm entry args want) = do
      variants <- case runMstgPipeline (defaultOptEnv jvm25Profile) defaultPipeline mm of
        Right opt6 -> return [("0-pass", mm), ("6-pass", opt6)]
        Left errs -> do
          hPutStrLn stderr ("FAIL " ++ name ++ " 6-pass pipeline: " ++ show (take 1 errs))
          return [("0-pass", mm)]
      oks <- forM variants $ \(label, m) ->
        case mstgToJvmProgram m entry args of
          Left err -> do
            hPutStrLn stderr ("FAIL " ++ name ++ " " ++ label ++ ": " ++ take 160 err)
            return False
          Right prog -> case jvmAssembleJar prog of
            Left err -> do
              hPutStrLn stderr ("FAIL " ++ name ++ " " ++ label ++ " jar: " ++ take 160 err)
              return False
            Right jar -> do
              let jarPath = dir </> (name ++ "-" ++ label ++ ".jar")
              BS.writeFile jarPath jar
              (code, out, errOut) <- readProcessWithExitCode javaBin
                ["-cp", jarPath, dotName (jvmMainClass prog)] ""
              case (code, reads (trim out) :: [(Integer, String)]) of
                (ExitSuccess, [(n, "")]) | n == want -> return True
                _ -> do
                  hPutStrLn stderr ("FAIL " ++ name ++ " " ++ label ++ ": want " ++ show want
                    ++ " got rc=" ++ show code ++ " out=" ++ take 120 out ++ " err=" ++ take 160 errOut)
                  return False
      return (and oks)
    runNegative (Kernel name mm entry args _) =
      case mstgToJvmProgram mm entry args of
        Left _ -> return True
        Right _ -> do
          hPutStrLn stderr ("FAIL " ++ name ++ ": expected refusal, compiled")
          return False
    runNumKernel javaBin dir neg k@(NumKernel name _ _ _ want _) =
      case jvmCompileModules (numDocs k) "Main.entry" [] of
        Left err | neg -> do
          _ <- return err
          return True
        Left err -> do
          hPutStrLn stderr ("FAIL " ++ name ++ ": " ++ take 160 err)
          return False
        Right prog -> case jvmAssembleJar prog of
          Left err -> do
            hPutStrLn stderr ("FAIL " ++ name ++ " jar: " ++ take 160 err)
            return False
          Right jar -> do
            let jarPath = dir </> (name ++ ".jar")
            BS.writeFile jarPath jar
            (code, out, errOut) <- readProcessWithExitCode javaBin
              ["-cp", jarPath, dotName (jvmMainClass prog)] ""
            let got = reads (trim out) :: [(Integer, String)]
                isWant = code == ExitSuccess && got == [(want, "")]
            if neg
              then if isWant
                then do
                  hPutStrLn stderr ("FAIL " ++ name ++ ": non-Int dictionary yielded Int result")
                  return False
                else return True
              else if isWant then return True
                else do
                  hPutStrLn stderr ("FAIL " ++ name ++ ": want " ++ show want
                    ++ " got rc=" ++ show code ++ " out=" ++ take 120 out ++ " err=" ++ take 160 errOut)
                  return False
