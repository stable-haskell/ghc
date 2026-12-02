-- SPDX-License-Identifier: Apache-2.0
-- | @mstg-opt@: standalone @MSTG -> MSTG@ Unix pipe filter.
--
-- @mstg-opt [--passes=p1,p2,...] [--target=jvm|clr|llvm|wasmgc]
-- [--in-format=jstg|mstg|bmstg] [--out-format=mstg|bmstg|jstg]
-- [--dmstg-lint] [IN] [-o OUT]@
--
-- Reads one module from @IN@ (or @stdin@), lifts JSTG inputs, runs the
-- requested composable pass pipeline under @-dmstg-lint@ when asked, and
-- writes the result to @OUT@ (or @stdout@). @--passes=@ with an empty list
-- runs zero passes; the default is the full default pipeline.
module Main where

import qualified Data.ByteString as BS
import Data.List (intercalate)
import Jstg.Ast
import Jstg.Json (JVal (..), parseJson)
import MstgAst hiding (DoubleBits, FieldReps, FloatBits, UnboxedLayout, binderExported, binderIdent, binderReps, repSpelling)
import MstgBridge
import MstgCodec
import MstgLint (LintError (..), lintErrors)
import MstgOpt
import MstgTotal (hexDigitChar)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

data Format = FJstg | FMstg | FBmstg
  deriving (Eq, Show)

data Options = Options
  { optPasses :: Maybe [String]
  , optTarget :: String
  , optInFormat :: Format
  , optOutFormat :: Format
  , optLint :: Bool
  , optInput :: Maybe FilePath
  , optOutput :: Maybe FilePath
  }

defaultOptions :: Options
defaultOptions =
  Options
    { optPasses = Nothing
    , optTarget = "jvm25"
    , optInFormat = FMstg
    , optOutFormat = FMstg
    , optLint = False
    , optInput = Nothing
    , optOutput = Nothing
    }

parseFormat :: String -> Either String Format
parseFormat text = case text of
  "jstg" -> Right FJstg
  "mstg" -> Right FMstg
  "bmstg" -> Right FBmstg
  _ -> Left ("unknown format: " ++ text)

splitOn :: Char -> String -> [String]
splitOn _ [] = [""]
splitOn sep (c : rest)
  | c == sep = "" : splitOn sep rest
  | otherwise = case splitOn sep rest of
      (field : fields) -> (c : field) : fields
      [] -> [[c]]

parseArgs :: [String] -> Either String Options
parseArgs = go defaultOptions
  where
    go opts [] = Right opts
    go _ ["-o"] = Left "missing output path after -o"
    go opts ("-o" : path : rest) = go (opts {optOutput = Just path}) rest
    go opts ("--dmstg-lint" : rest) = go (opts {optLint = True}) rest
    go opts (flag : rest) = case break (== '=') flag of
      ("--passes", '=' : names) ->
        go (opts {optPasses = Just (if null names then [] else splitOn ',' names)}) rest
      ("--target", '=' : target) -> go (opts {optTarget = target}) rest
      ("--in-format", '=' : fmt) -> do
        parsed <- parseFormat fmt
        go (opts {optInFormat = parsed}) rest
      ("--out-format", '=' : fmt) -> do
        parsed <- parseFormat fmt
        go (opts {optOutFormat = parsed}) rest
      _ | take 1 flag == "-" && flag /= "-" -> Left ("unknown flag: " ++ flag)
      _ -> case optInput opts of
        Nothing -> go (opts {optInput = Just flag}) rest
        Just _ -> Left "at most one input path"

knownPasses :: [(String, MstgToDo)]
knownPasses =
  [ ("peephole", passPeephole)
  , ("single-entry-selector", passSingleEntrySelector)
  , ("single-entry", passSingleEntrySelector)
  , ("selector", passSingleEntrySelector)
  , ("virtual-con", passVirtualCon)
  , ("tmc", passTmc)
  , ("worker-tier", passWorkerTier)
  , ("lambda-lift", passLambdaLift)
  , ("contify", passContify)
  , ("strict-fusion", passStrictFusion)
  , ("general-worker-tier", passGeneralWorkerTier)
  , ("charge-coalesce", passChargeCoalesce)
  ]

resolvePasses :: Maybe [String] -> Either String [MstgToDo]
resolvePasses Nothing = Right defaultPipeline
resolvePasses (Just names) = fmap concat (mapM expand names)
  where
    expand "all" = Right defaultPipeline
    expand name = case lookup name knownPasses of
      Just pass -> Right [pass]
      Nothing -> Left ("unknown pass: " ++ name ++ " (want: all," ++ intercalate "," (map fst knownPasses) ++ ")")

targetFor :: String -> Either String TargetProfile
targetFor name = case name of
  "jvm" -> Right jvm25Profile
  "jvm25" -> Right jvm25Profile
  "clr" -> Right clr10Profile
  "clr10" -> Right clr10Profile
  "llvm" -> Right llvmPhaseBProfile
  "llvm-phaseB" -> Right llvmPhaseBProfile
  "wasmgc" -> Right wasmGcProfile
  _ -> Left ("unknown target: " ++ name ++ " (want jvm|clr|llvm|wasmgc)")

decodeInput :: Format -> TargetProfile -> BS.ByteString -> Either String MstgModule
decodeInput format profile bytes = case format of
  FBmstg -> thawBinary bytes
  FMstg -> thawText bytes
  FJstg -> do
    text <- utf8ToString bytes
    val <- parseJson text
    doc <- readAstDoc val
    fromJstgDoc profile doc

encodeOutput :: Format -> MstgModule -> Either String BS.ByteString
encodeOutput format mm = case format of
  FBmstg -> Right (freezeBinary mm)
  FMstg -> Right (freezeText mm)
  FJstg -> do
    doc <- toJstgDoc mm
    Right (stringToUtf8 (renderJson (astDocToJVal doc)))

failWith :: String -> IO a
failWith msg = hPutStrLn stderr ("mstg-opt: " ++ msg) >> exitFailure

main :: IO ()
main = do
  args <- getArgs
  opts <- either failWith return (parseArgs args)
  profile <- either failWith return (targetFor (optTarget opts))
  passes <- either failWith return (resolvePasses (optPasses opts))
  input <- case optInput opts of
    Nothing -> BS.getContents
    Just "-" -> BS.getContents
    Just path -> BS.readFile path
  mm <- either failWith return (decodeInput (optInFormat opts) profile input)
  let env = (defaultOptEnv profile) {envLint = optLint opts}
      applied = envModify env passes
  case runMstgPipeline env applied mm of
    Left errs -> failWith ("lint failed:\n" ++ unlines (map showLint errs))
    Right mod2 -> do
      if optLint opts
        then hPutStrLn stderr ("mstg-opt: lint ok (" ++ show (length (lintErrors mod2)) ++ " errors)")
        else return ()
      output <- either failWith return (encodeOutput (optOutFormat opts) mod2)
      case optOutput opts of
        Nothing -> BS.putStr output
        Just path -> BS.writeFile path output
  where
    showLint err = "  [" ++ lintScope err ++ "] " ++ lintMessage err

-- JSTG JSON emission (mirrors Jstg.Ast.readAstDoc exactly).

astDocToJVal :: AstDoc -> JVal
astDocToJVal doc =
  JObj
    ( [ ("module", JObj [("unit", JStr (astUnit doc)), ("name", JStr (astModule doc))])
      , ("bindings", JArr (map (itemToJVal True) (astItems doc)))
      , ("constructors", JArr (map conToJVal (astConstructors doc)))
      , ("tycons", JArr (map tyconToJVal (astTycons doc)))
      , ("externals", JArr (map externalToJVal (astExternals doc)))
      ]
        ++ astHeader doc
    )

entityName :: Entity -> String
entityName BindingEntity = "binding"
entityName ConstructorEntity = "constructor"
entityName TyconEntity = "tycon"

identToJVal :: AstIdent -> JVal
identToJVal ident =
  JObj
    ( [("entity", JStr (entityName (identEntity ident)))]
        ++ optField "unit" (identUnit ident)
        ++ optField "module" (identModule ident)
        ++ [("name", JStr (identName ident)), ("ns", JStr (identNamespace ident))]
        ++ optField "parent" (identParent ident)
        ++ optOrd (identOrdinal ident)
    )
  where
    optField _ Nothing = []
    optField key (Just text) = [(key, JStr text)]
    optOrd Nothing = []
    optOrd (Just n) = [("ord", JNum (show n))]

binderToJVal :: Bool -> AstBinder -> JVal
binderToJVal top binder =
  JObj
    ( [("id", identToJVal (binderIdent binder)), ("reps", JArr (map (JStr . repSpelling) (binderReps binder)))]
        ++ exported
    )
  where
    exported
      | top = [("exported", JBool (maybe False id (binderExported binder)))]
      | otherwise = case binderExported binder of
          Just flag -> [("exported", JBool flag)]
          Nothing -> []

itemToJVal :: Bool -> AstItem -> JVal
itemToJVal _ (AstBindGroup rec binds) =
  JObj [("kind", JStr "bind"), ("rec", JBool rec), ("binds", JArr (map (bindToJVal True) binds))]
itemToJVal _ (AstString binder bytes) =
  JObj [("kind", JStr "string"), ("binder", binderToJVal True binder), ("bytes", JStr bytes)]

bindToJVal :: Bool -> AstBind -> JVal
bindToJVal top (AstBind binder rhs) =
  JObj [("binder", binderToJVal top binder), ("rhs", rhsToJVal rhs)]

rhsToJVal :: AstRhs -> JVal
rhsToJVal rhs = case rhs of
  AstClosure update ccs free args body typeReps deadEnd ->
    JObj
      ( [ ("kind", JStr "closure")
        , ("args", JArr (map (binderToJVal False) args))
        , ("body", exprToJVal body)
        , ("ccs", JStr ccs)
        , ("free", JArr (map identToJVal free))
        , ("update", JStr update)
        ]
          ++ optReps "type_reps" typeReps
          ++ optDeadEnd deadEnd
      )
  AstConRhs ccs con args ticks ->
    JObj
      ( [("kind", JStr "con"), ("args", JArr (map argToJVal args)), ("ccs", JStr ccs), ("con", identToJVal con)]
          ++ optTicks ticks
      )
  where
    optReps _ Nothing = []
    optReps key (Just reps) = [(key, JArr (map (JStr . repSpelling) reps))]
    optDeadEnd Nothing = []
    optDeadEnd (Just True) = [("dead_end", JBool True)]
    optDeadEnd (Just False) = []
    optTicks Nothing = []
    optTicks (Just parts) = [("ticks", JArr (map JStr parts))]

exprToJVal :: AstExpr -> JVal
exprToJVal expr = case expr of
  AstApp fun args -> JObj [("e", JStr "app"), ("fun", identToJVal fun), ("args", JArr (map argToJVal args))]
  AstLit lit -> JObj [("e", JStr "lit"), ("lit", litToJVal lit)]
  AstCon con args _ -> JObj [("e", JStr "con"), ("con", identToJVal con), ("args", JArr (map argToJVal args)), ("arg_reps", JArr [])]
  AstOp op args reps tycon ->
    JObj
      ( [ ("e", JStr "op")
        , ("op", opToJVal op)
        , ("args", JArr (map argToJVal args))
        , ("result_reps", JArr (map (JStr . repSpelling) reps))
        ]
          ++ case tycon of
            Just ty -> [("result_tycon", identToJVal ty)]
            Nothing -> []
      )
  AstCase scrut binder altType alts ->
    JObj
      [ ("e", JStr "case")
      , ("scrut", exprToJVal scrut)
      , ("binder", binderToJVal False binder)
      , ("alt_type", altTypeToJVal altType)
      , ("alts", JArr (map altToJVal alts))
      ]
  AstLet rec binds body ->
    JObj [("e", JStr "let"), ("rec", JBool rec), ("binds", JArr (map (bindToJVal False) binds)), ("body", exprToJVal body)]
  AstLetNoEscape rec binds body ->
    JObj [("e", JStr "let-no-escape"), ("rec", JBool rec), ("binds", JArr (map (bindToJVal False) binds)), ("body", exprToJVal body)]
  AstTick tick body -> JObj [("e", JStr "tick"), ("tick", JStr tick), ("body", exprToJVal body)]

argToJVal :: AstArg -> JVal
argToJVal arg = case arg of
  AstVar ident -> JObj [("var", identToJVal ident)]
  AstLitArg lit -> JObj [("lit", litToJVal lit)]

litToJVal :: AstLiteral -> JVal
litToJVal lit = case lit of
  NumberLiteral typ text -> JObj [("l", JStr "number"), ("type", JStr typ), ("value", JStr text)]
  CharLiteral text -> JObj [("l", JStr "char"), ("value", JStr text)]
  StringLiteral bytes -> JObj [("l", JStr "string"), ("bytes", JStr bytes)]
  NullAddrLiteral -> JObj [("l", JStr "null-addr")]
  FloatBits bits -> JObj [("l", JStr "float"), ("bits", JStr bits)]
  DoubleBits bits -> JObj [("l", JStr "double"), ("bits", JStr bits)]
  RubbishLiteral reps -> JObj [("l", JStr "rubbish"), ("reps", JArr (map (JStr . repSpelling) reps))]
  LabelLiteral name what -> JObj [("l", JStr "label"), ("name", JStr name), ("what", JStr what)]

opToJVal :: AstOperation -> JVal
opToJVal op = case op of
  PrimOp name -> JObj [("k", JStr "primop"), ("name", JStr name)]
  PrimCall label unit -> JObj [("k", JStr "primcall"), ("label", JStr label), ("unit", JStr unit)]
  ForeignDynamic conv safety -> JObj [("k", JStr "foreign"), ("conv", JStr conv), ("safety", JStr safety), ("target", JStr "dynamic")]
  ForeignStatic conv safety label isFunc ->
    JObj
      [ ("k", JStr "foreign")
      , ("conv", JStr conv)
      , ("safety", JStr safety)
      , ("target", JStr "static")
      , ("label", JStr label)
      , ("is_function", JBool isFunc)
      ]

altTypeToJVal :: AstAltType -> JVal
altTypeToJVal altType = case altType of
  PolyAlt -> JObj [("t", JStr "poly")]
  MultiAlt arity -> JObj [("t", JStr "multi"), ("arity", JNum (show arity))]
  AlgAlt tycon -> JObj [("t", JStr "alg"), ("tycon", identToJVal tycon)]
  PrimAlt rep -> JObj [("t", JStr "prim"), ("rep", JStr (repSpelling rep))]

altToJVal :: AstAlt -> JVal
altToJVal (AstAlt con binders rhs) =
  JObj [("con", altConToJVal con), ("binders", JArr (map (binderToJVal False) binders)), ("rhs", exprToJVal rhs)]

altConToJVal :: AstAltCon -> JVal
altConToJVal altCon = case altCon of
  DefaultAlt -> JObj [("c", JStr "default")]
  DataAlt con -> JObj [("c", JStr "data"), ("con", identToJVal con)]
  LitAlt lit -> JObj [("c", JStr "lit"), ("lit", litToJVal lit)]

conToJVal :: AstConstructor -> JVal
conToJVal (AstConstructor ident tycon tag arity layout) =
  JObj
    ( [ ("id", identToJVal ident)
      , ("tycon", identToJVal tycon)
      , ("tag", JNum (show tag))
      , ("rep_arity", JNum (show arity))
      ]
        ++ case layout of
          FieldReps reps -> [("field_reps", JArr (map (JStr . repSpelling) reps))]
          UnboxedLayout kind -> [("unboxed", JStr kind)]
    )

tyconToJVal :: AstTycon -> JVal
tyconToJVal (AstTycon ident ctors) =
  JObj
    [ ("id", identToJVal ident)
    , ("constructors", JArr [JObj [("id", identToJVal con), ("tag", JNum (show tag))] | (con, tag) <- ctors])
    ]

externalToJVal :: AstExternal -> JVal
externalToJVal (AstExternal ident arity lf details reps deadEnd) =
  JObj
    ( [ ("id", identToJVal ident)
      , ("arity", JNum (show arity))
      , ("lf", JStr lf)
      , ("details", JStr details)
      ]
        ++ case reps of
          Just rs -> [("reps", JArr (map (JStr . repSpelling) rs))]
          Nothing -> []
        ++ case deadEnd of
          Just True -> [("dead_end", JBool True)]
          _ -> []
    )

-- Minimal canonical JSON rendering (keys in schema order, no spaces).

renderJson :: JVal -> String
renderJson val = case val of
  JNull -> "null"
  JBool True -> "true"
  JBool False -> "false"
  JNum text -> text
  JStr text -> quoteJson text
  JArr vals -> "[" ++ intercalate "," (map renderJson vals) ++ "]"
  JObj fields -> "{" ++ intercalate "," (map renderField fields) ++ "}"
  where
    renderField (key, fieldVal) = quoteJson key ++ ":" ++ renderJson fieldVal

quoteJson :: String -> String
quoteJson text = '"' : concatMap escape text ++ "\""
  where
    escape '"' = "\\\""
    escape '\\' = "\\\\"
    escape '\n' = "\\n"
    escape '\t' = "\\t"
    escape '\r' = "\\r"
    escape '\b' = "\\b"
    escape '\f' = "\\f"
    escape c
      | c < '\x20' = "\\u" ++ hex4 (fromEnum c)
      | otherwise = [c]
    hex4 n = [hexDigit ((n `div` 4096) `mod` 16), hexDigit ((n `div` 256) `mod` 16), hexDigit ((n `div` 16) `mod` 16), hexDigit (n `mod` 16)]
    -- See Note [Total indexing over guarded lists] in MstgTotal:
    -- every index is a div/mod-16 residue; the fallback is unreachable.
    hexDigit d = case hexDigitChar d of
      Just c -> c
      Nothing -> '?'
