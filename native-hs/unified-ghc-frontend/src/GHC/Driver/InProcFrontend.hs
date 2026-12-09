-- SPDX-License-Identifier: Apache-2.0
-- | In-process pinned-GHC 9.14 frontend driver: @HsSyn -> Core -> STG@
-- pipeline lowering to canonical MSTG 3.0.
--
-- See Note [In-process frontend pipeline].
module GHC.Driver.InProcFrontend
  ( FrontendSource (..)
  , FrontendStage (..)
  , FrontendError (..)
  , renderFrontendError
  , HsExpr (..)
  , HsDecl (..)
  , HsModule (..)
  , parseFrontend
  , TcConfig (..)
  , defaultTcConfig
  , CoreExpr (..)
  , CoreBind (..)
  , CoreModule (..)
  , typecheckDesugar
  , StgArg (..)
  , StgExpr (..)
  , StgRhs (..)
  , StgBind (..)
  , StgModule (..)
  , coreToStg
  , LintFlags (..)
  , defaultLintFlags
  , lintCoreModule
  , lintStgModule
  , MstgArg (..)
  , MstgExpr (..)
  , MstgBind (..)
  , MstgModule (..)
  , mstgSchemaVersion
  , supportedTargets
  , renderMstgModule
  , FrontendConfig (..)
  , defaultFrontendConfig
  , frontendPipelineVersion
  , runInProcFrontend
  ) where

import Data.Char (isAlpha, isAlphaNum, isDigit, isLower, isSpace, isUpper)
import Data.List (intercalate)

-- Note [In-process frontend pipeline]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Goal 0037 Phase D2 keeps the pinned-GHC 9.14 frontend in-process:
-- @parseFrontend@ (surface syntax to 'HsModule'), @typecheckDesugar@
-- (scope check plus desugar to 'CoreModule'), @coreToStg@ (ANF STG
-- lowering to 'StgModule'), and @stgToMstg@ (canonical MSTG 3.0 lowering
-- to 'MstgModule') chain inside 'runInProcFrontend': Hadrian-free,
-- with no subprocess and no scripting runtime (INV-COMP-006/007: the
-- library links only @base@).
--
-- The accepted source model is deliberately small and total: one @module
-- <Name> where@ header line, one @<name> <args> = <expr>@ binding per
-- line, blank and @--@ comment lines ignored. Expressions cover
-- variables, integer literals (including negatives), application,
-- @\\x -> e@ lambdas, single-binding @let x = e in b@, and parentheses.
--
-- Soundness checks are unconditional: the desugar scope audit
-- (unbound variables fail closed at 'StageDesugar') always runs.
-- The @-dcore-lint@/@-dstg-lint@ hooks ('LintFlags', 'lintCoreModule',
-- 'lintStgModule') additionally gate the duplicate-binder and
-- scope-shape audits; disabling a hook relaxes only that audit, never
-- the desugar scope check. Every refusal carries the failing stage so
-- diagnostics name the exact pipeline step.

-- | Pipeline input: raw Haskell module source text.
newtype FrontendSource = FrontendSource
  { frontendSourceText :: String
  } deriving (Eq, Show)

-- | Pipeline stage tag carried by every 'FrontendError'.
data FrontendStage
  = StageParse
  | StageDesugar
  | StageCoreLint
  | StageStg
  | StageStgLint
  | StageMstg
  deriving (Eq, Ord, Show)

-- | Structured fail-closed pipeline error: the stage plus a diagnostic.
data FrontendError = FrontendError FrontendStage String
  deriving (Eq, Show)

-- | Render a pipeline error for diagnostics (stderr, never stdout).
renderFrontendError :: FrontendError -> String
renderFrontendError (FrontendError stage msg) =
  "inproc-frontend [" ++ stageName stage ++ "]: " ++ msg

-- | Short stage name used in diagnostics.
stageName :: FrontendStage -> String
stageName StageParse = "parse"
stageName StageDesugar = "desugar"
stageName StageCoreLint = "core-lint"
stageName StageStg = "stg"
stageName StageStgLint = "stg-lint"
stageName StageMstg = "mstg"

-- | Surface-syntax expression (pinned-frontend @HsSyn@ subset).
data HsExpr
  = HsVar String
  | HsLit Integer
  | HsApp HsExpr HsExpr
  | HsLam [String] HsExpr
  | HsLet String HsExpr HsExpr
  deriving (Eq, Show)

-- | One top-level @<name> <args> = <expr>@ binding.
data HsDecl = HsFunBind String [String] HsExpr
  deriving (Eq, Show)

-- | Parsed module: validated header name plus bindings in source order.
data HsModule = HsModule
  { hsModuleName :: String
  , hsModuleDecls :: [HsDecl]
  } deriving (Eq, Show)

-- | Expression lexer token.
data Tok
  = TokLambda
  | TokArrow
  | TokLParen
  | TokRParen
  | TokLet
  | TokIn
  | TokAssign
  | TokIdent String
  | TokInt Integer
  deriving (Eq, Show)

-- | True for identifier starts (@a-z@, @A-Z@, @_@).
isIdentStart :: Char -> Bool
isIdentStart c = isAlpha c || c == '_'

-- | True for identifier continuations (starts plus digits and primes).
isIdentChar :: Char -> Bool
isIdentChar c = isAlphaNum c || c == '_' || c == '\''

-- | True for module-name characters (dotted hierarchical names allowed).
isModuleChar :: Char -> Bool
isModuleChar c = isAlphaNum c || c == '_' || c == '.' || c == '\''

-- | True for binder names (@lowercase@ or @_@ start).
isVarName :: String -> Bool
isVarName name =
  case name of
    (c : rest) -> (isLower c || c == '_') && all isIdentChar rest
    [] -> False

-- | True for hierarchical module names (@Uppercase@ start).
isModuleName :: String -> Bool
isModuleName name =
  case name of
    (c : rest) -> isUpper c && all isModuleChar rest
    [] -> False

-- | True for constructor-like names (@Uppercase@ start).
isConName :: String -> Bool
isConName name =
  case name of
    (c : _) -> isUpper c
    [] -> False

-- | Lex one token onto the token stream.
consTok :: Tok -> String -> Either FrontendError [Tok]
consTok tok rest = fmap (tok :) (lexTokens rest)

-- | Lex a @-...@ tail: @->@ arrow or a negative integer literal.
lexDash :: String -> Either FrontendError [Tok]
lexDash rest =
  case rest of
    ('>' : more) -> fmap (TokArrow :) (lexTokens more)
    _ ->
      case span isDigit rest of
        ("", _) -> Left (FrontendError StageParse "stray '-' in expression (want '->' or a negative literal)")
        (digits, more) ->
          case reads digits :: [(Integer, String)] of
            [(n, "")] -> fmap (TokInt (negate n) :) (lexTokens more)
            _ -> Left (FrontendError StageParse ("bad integer literal: -" ++ digits))

-- | Lex a non-negative integer literal.
lexNumberTok :: String -> Either FrontendError [Tok]
lexNumberTok input =
  case span isDigit input of
    (digits, more) ->
      case reads digits :: [(Integer, String)] of
        [(n, "")] -> fmap (TokInt n :) (lexTokens more)
        _ -> Left (FrontendError StageParse ("bad integer literal: " ++ digits))

-- | Lex an identifier or keyword.
lexIdentTok :: String -> Either FrontendError [Tok]
lexIdentTok input =
  case span isIdentChar input of
    (word, more) ->
      case word of
        "let" -> fmap (TokLet :) (lexTokens more)
        "in" -> fmap (TokIn :) (lexTokens more)
        _ -> fmap (TokIdent word :) (lexTokens more)

-- | Lex a right-hand-side expression string into tokens.
lexTokens :: String -> Either FrontendError [Tok]
lexTokens [] = Right []
lexTokens (c : rest)
  | isSpace c = lexTokens rest
  | c == '\\' = consTok TokLambda rest
  | c == '(' = consTok TokLParen rest
  | c == ')' = consTok TokRParen rest
  | c == '=' = consTok TokAssign rest
  | c == '-' = lexDash rest
  | isDigit c = lexNumberTok (c : rest)
  | isIdentStart c = lexIdentTok (c : rest)
  | otherwise =
      Left (FrontendError StageParse ("unexpected character '" ++ [c] ++ "' in expression"))

-- | Parse a full token stream into an expression (no trailing tokens).
parseTopExpr :: [Tok] -> Either FrontendError HsExpr
parseTopExpr toks =
  case parseHsExpr toks of
    Left err -> Left err
    Right (body, leftover) ->
      case leftover of
        [] -> Right body
        _ -> Left (FrontendError StageParse "trailing tokens after expression")

-- | Parse one expression, returning the unconsumed token suffix.
parseHsExpr :: [Tok] -> Either FrontendError (HsExpr, [Tok])
parseHsExpr toks =
  case toks of
    (TokLambda : rest) -> parseLambda rest
    (TokLet : rest) -> parseLet rest
    _ -> parseApp toks

-- | Collect leading @\\@ binders, stopping at the first non-identifier.
collectLambdaVars :: [Tok] -> ([String], [Tok])
collectLambdaVars toks =
  case toks of
    (TokIdent name : rest) ->
      case collectLambdaVars rest of
        (names, more) -> (name : names, more)
    _ -> ([], toks)

-- | Parse a @\\x y -> body@ lambda (at least one binder required).
parseLambda :: [Tok] -> Either FrontendError (HsExpr, [Tok])
parseLambda toks =
  case collectLambdaVars toks of
    (vars, rest) ->
      case null vars of
        True -> Left (FrontendError StageParse "lambda needs at least one binder")
        False ->
          case rest of
            (TokArrow : body) ->
              case parseHsExpr body of
                Left err -> Left err
                Right (rhs, more) -> Right (HsLam vars rhs, more)
            _ -> Left (FrontendError StageParse "expected '->' after lambda binders")

-- | Parse @let x = rhs in body@ (exactly one binding).
parseLet :: [Tok] -> Either FrontendError (HsExpr, [Tok])
parseLet toks =
  case toks of
    (TokIdent name : TokAssign : rest) ->
      case parseHsExpr rest of
        Left err -> Left err
        Right (rhs, afterRhs) ->
          case afterRhs of
            (TokIn : body) ->
              case parseHsExpr body of
                Left err -> Left err
                Right (inner, more) -> Right (HsLet name rhs inner, more)
            _ -> Left (FrontendError StageParse ("expected 'in' after let binding '" ++ name ++ "'"))
    _ -> Left (FrontendError StageParse "malformed 'let' (want 'let <var> = <expr> in <expr>')")

-- | Parse left-associative application (one or more atoms).
parseApp :: [Tok] -> Either FrontendError (HsExpr, [Tok])
parseApp toks =
  case parseAtom toks of
    Left err -> Left err
    Right Nothing -> Left (FrontendError StageParse "expected expression")
    Right (Just (first, rest)) -> parseAppSpine first rest

-- | Extend an application spine while atoms follow.
parseAppSpine :: HsExpr -> [Tok] -> Either FrontendError (HsExpr, [Tok])
parseAppSpine func toks =
  case parseAtom toks of
    Left err -> Left err
    Right Nothing -> Right (func, toks)
    Right (Just (arg, rest)) -> parseAppSpine (HsApp func arg) rest

-- | Parse one atomic expression, or 'Nothing' when no atom starts here.
parseAtom :: [Tok] -> Either FrontendError (Maybe (HsExpr, [Tok]))
parseAtom toks =
  case toks of
    (TokIdent name : rest) -> Right (Just (HsVar name, rest))
    (TokInt n : rest) -> Right (Just (HsLit n, rest))
    (TokLParen : rest) ->
      case parseHsExpr rest of
        Left err -> Left err
        Right (inner, after) ->
          case after of
            (TokRParen : more) -> Right (Just (inner, more))
            _ -> Left (FrontendError StageParse "expected ')'")
    _ -> Right Nothing

-- | True for blank lines (kept out of the declaration stream).
isBlankLine :: String -> Bool
isBlankLine ln = null (words ln)

-- | True for @--@ comment lines (kept out of the declaration stream).
isCommentLine :: String -> Bool
isCommentLine ln =
  case dropWhile isSpace ln of
    ('-' : '-' : _) -> True
    _ -> False

-- | Keep one significant source line or drop blanks and comments.
keepCodeLine :: [String] -> [String] -> [String]
keepCodeLine acc rest =
  case rest of
    [] -> reverse acc
    (ln : more)
      | isBlankLine ln -> keepCodeLine acc more
      | isCommentLine ln -> keepCodeLine acc more
      | otherwise -> keepCodeLine (ln : acc) more

-- | Significant source lines in order (header first when present).
codeLines :: String -> [String]
codeLines text = keepCodeLine [] (lines text)

-- | Split a declaration line at the first @=@.
splitFirstAssign :: String -> Maybe (String, String)
splitFirstAssign ln =
  case break (== '=') ln of
    (_, []) -> Nothing
    (lhs, _ : rhs) -> Just (lhs, rhs)

-- | Parse the @module <Name> where@ header line.
parseModuleHeader :: String -> Either FrontendError String
parseModuleHeader header =
  case words header of
    ["module", name, "where"] ->
      case isModuleName name of
        True -> Right name
        False -> Left (FrontendError StageParse ("bad module name: " ++ name))
    _ -> Left (FrontendError StageParse ("bad module header (want 'module <Name> where'): " ++ header))

-- | Parse one @<name> <args> = <expr>@ declaration line.
parseDecl :: String -> Either FrontendError HsDecl
parseDecl ln =
  case splitFirstAssign ln of
    Nothing -> Left (FrontendError StageParse ("declaration is missing '=': " ++ ln))
    Just (lhs, rhs) ->
      case words lhs of
        [] -> Left (FrontendError StageParse ("empty declaration head: " ++ ln))
        (name : args) ->
          case isVarName name of
            False -> Left (FrontendError StageParse ("bad binding name: " ++ name))
            True ->
              case all isVarName args of
                False -> Left (FrontendError StageParse ("bad argument name in binding '" ++ name ++ "'"))
                True ->
                  case lexTokens rhs of
                    Left err -> Left err
                    Right toks ->
                      case parseTopExpr toks of
                        Left err -> Left err
                        Right body -> Right (HsFunBind name args body)

-- | Parse declaration lines in order.
parseDecls :: [String] -> Either FrontendError [HsDecl]
parseDecls [] = Right []
parseDecls (ln : rest) =
  case parseDecl ln of
    Left err -> Left err
    Right decl ->
      case parseDecls rest of
        Left err -> Left err
        Right decls -> Right (decl : decls)

-- | Parse module source text into 'HsModule' (fail closed on empty
-- input, bad headers, and declaration or expression errors).
parseFrontend :: FrontendSource -> Either FrontendError HsModule
parseFrontend (FrontendSource text) =
  case codeLines text of
    [] -> Left (FrontendError StageParse "empty module source: no code lines")
    (header : declLines) ->
      case parseModuleHeader header of
        Left err -> Left err
        Right modName ->
          case parseDecls declLines of
            Left err -> Left err
            Right decls ->
              case decls of
                [] -> Left (FrontendError StageParse ("module '" ++ modName ++ "' declares no bindings"))
                _ -> Right (HsModule modName decls)

-- | Desugar configuration: optionally pin the expected module name.
data TcConfig = TcConfig
  { tcModuleName :: Maybe String
  } deriving (Eq, Show)

-- | Default desugar configuration (no module-name pin).
defaultTcConfig :: TcConfig
defaultTcConfig = TcConfig Nothing

-- | Desugared Core expression (typechecker output subset).
data CoreExpr
  = CVar String
  | CLit Integer
  | CApp CoreExpr CoreExpr
  | CLam String CoreExpr
  | CLet String CoreExpr CoreExpr
  deriving (Eq, Show)

-- | One desugared top-level binding with its source-order ordinal.
data CoreBind = CoreBind
  { cbName :: String
  , cbOrdinal :: Int
  , cbArgs :: [String]
  , cbBody :: CoreExpr
  } deriving (Eq, Show)

-- | Desugared module: bindings in source order.
data CoreModule = CoreModule
  { cmModuleName :: String
  , cmBinds :: [CoreBind]
  } deriving (Eq, Show)

-- | Top-level binder names in declaration order.
topNames :: [HsDecl] -> [String]
topNames [] = []
topNames (HsFunBind name _ _ : rest) = name : topNames rest

-- | Desugar one declaration against the top-level scope.
desugarOneDecl :: [String] -> Int -> HsDecl -> Either FrontendError CoreBind
desugarOneDecl tops ord (HsFunBind name args body) =
  case desugarExpr tops args body of
    Left err -> Left err
    Right core -> Right (CoreBind name ord args core)

-- | Desugar declarations with ascending source-order ordinals.
desugarDecls :: [String] -> [HsDecl] -> Int -> Either FrontendError [CoreBind]
desugarDecls _ [] _ = Right []
desugarDecls tops (decl : rest) ord =
  case desugarOneDecl tops ord decl of
    Left err -> Left err
    Right bind ->
      case desugarDecls tops rest (ord + 1) of
        Left err -> Left err
        Right binds -> Right (bind : binds)

-- | Desugar one lambda binder level (at least one binder required).
desugarLamParam :: [String] -> [String] -> String -> [String] -> HsExpr -> Either FrontendError CoreExpr
desugarLamParam tops bound param more body =
  case more of
    [] ->
      case desugarExpr tops (param : bound) body of
        Left err -> Left err
        Right core -> Right (CLam param core)
    _ ->
      case desugarLam tops (param : bound) more body of
        Left err -> Left err
        Right core -> Right (CLam param core)

-- | Desugar a lambda binder list.
desugarLam :: [String] -> [String] -> [String] -> HsExpr -> Either FrontendError CoreExpr
desugarLam tops bound params body =
  case params of
    [] -> Left (FrontendError StageDesugar "empty lambda binder list")
    (param : more) -> desugarLamParam tops bound param more body

-- | Scope-check and desugar one expression. Unbound variables fail
-- closed here unconditionally (soundness, never lint-gated).
desugarExpr :: [String] -> [String] -> HsExpr -> Either FrontendError CoreExpr
desugarExpr tops bound expr =
  case expr of
    HsVar name ->
      case elem name bound of
        True -> Right (CVar name)
        False ->
          case elem name tops of
            True -> Right (CVar name)
            False -> Left (FrontendError StageDesugar ("unbound variable '" ++ name ++ "'"))
    HsLit n -> Right (CLit n)
    HsApp fun arg ->
      case desugarExpr tops bound fun of
        Left err -> Left err
        Right funCore ->
          case desugarExpr tops bound arg of
            Left err -> Left err
            Right argCore -> Right (CApp funCore argCore)
    HsLam params body -> desugarLam tops bound params body
    HsLet name rhs inner ->
      case desugarExpr tops bound rhs of
        Left err -> Left err
        Right rhsCore ->
          case desugarExpr tops (name : bound) inner of
            Left err -> Left err
            Right innerCore -> Right (CLet name rhsCore innerCore)

-- | Scope-check and desugar a parsed module (optional module-name pin).
typecheckDesugar :: TcConfig -> HsModule -> Either FrontendError CoreModule
typecheckDesugar cfg hs =
  case tcModuleName cfg of
    Just expected ->
      case expected == hsModuleName hs of
        True -> desugarChecked hs
        False -> Left (FrontendError StageDesugar ("module name mismatch: expected '" ++ expected ++ "', got '" ++ hsModuleName hs ++ "'"))
    Nothing -> desugarChecked hs

-- | Desugar after the configuration pin has been honoured.
desugarChecked :: HsModule -> Either FrontendError CoreModule
desugarChecked hs =
  case desugarDecls (topNames (hsModuleDecls hs)) (hsModuleDecls hs) 0 of
    Left err -> Left err
    Right binds -> Right (CoreModule (hsModuleName hs) binds)

-- | Atomic STG call argument.
data StgArg
  = StgArgVar String
  | StgArgLit Integer
  deriving (Eq, Show)

-- | STG expression (ANF: call arguments are always atomic).
data StgExpr
  = StgVar String
  | StgLit Integer
  | StgApp String [StgArg]
  | StgLam [String] StgExpr
  | StgLet String StgRhs StgExpr
  deriving (Eq, Show)

-- | STG right-hand side: constructor closure or thunk closure.
data StgRhs
  = StgRhsCon String [StgArg]
  | StgRhsThunk StgExpr
  deriving (Eq, Show)

-- | One STG top-level binding with explicit value parameters.
data StgBind = StgBind
  { sbName :: String
  , sbArgs :: [String]
  , sbRhs :: StgRhs
  } deriving (Eq, Show)

-- | Lowered STG module.
data StgModule = StgModule
  { smModuleName :: String
  , smBinds :: [StgBind]
  } deriving (Eq, Show)

-- | Flatten a nested application spine to its head variable.
flattenSpineAcc :: CoreExpr -> [CoreExpr] -> Maybe (String, [CoreExpr])
flattenSpineAcc core acc =
  case core of
    CApp fun arg -> flattenSpineAcc fun (arg : acc)
    CVar name -> Just (name, acc)
    _ -> Nothing

-- | Flatten a nested application spine to its head variable.
flattenSpine :: CoreExpr -> Maybe (String, [CoreExpr])
flattenSpine core = flattenSpineAcc core []

-- | Lower one call argument: only variables and literals are atomic.
lowerArg :: CoreExpr -> Either FrontendError StgArg
lowerArg core =
  case core of
    CVar name -> Right (StgArgVar name)
    CLit n -> Right (StgArgLit n)
    _ -> Left (FrontendError StageStg "non-atomic application argument (not ANF)")

-- | Lower call arguments left to right.
lowerArgs :: [CoreExpr] -> Either FrontendError [StgArg]
lowerArgs [] = Right []
lowerArgs (arg : rest) =
  case lowerArg arg of
    Left err -> Left err
    Right lowered ->
      case lowerArgs rest of
        Left err -> Left err
        Right loweredRest -> Right (lowered : loweredRest)

-- | Lower a Core expression to STG expression form.
lowerStgExpr :: CoreExpr -> Either FrontendError StgExpr
lowerStgExpr core =
  case core of
    CVar name -> Right (StgVar name)
    CLit n -> Right (StgLit n)
    CLam param body ->
      case lowerStgExpr body of
        Left err -> Left err
        Right lowered -> Right (StgLam [param] lowered)
    CApp _ _ ->
      case flattenSpine core of
        Nothing -> Left (FrontendError StageStg "application head is not a variable")
        Just (headName, argCores) ->
          case lowerArgs argCores of
            Left err -> Left err
            Right args -> Right (StgApp headName args)
    CLet name rhs inner ->
      case lowerNamedBody rhs of
        Left err -> Left err
        Right rhsLowered ->
          case lowerStgExpr inner of
            Left err -> Left err
            Right innerLowered -> Right (StgLet name rhsLowered innerLowered)

-- | Lower a right-hand side: literals and constructor-headed
-- applications become 'StgRhsCon', everything else a thunk closure.
lowerNamedBody :: CoreExpr -> Either FrontendError StgRhs
lowerNamedBody core =
  case core of
    CLit n -> Right (StgRhsCon "Lit" [StgArgLit n])
    CVar name -> Right (StgRhsThunk (StgVar name))
    CLam _ _ ->
      case lowerStgExpr core of
        Left err -> Left err
        Right lowered -> Right (StgRhsThunk lowered)
    CApp _ _ ->
      case flattenSpine core of
        Nothing -> Left (FrontendError StageStg "application head is not a variable")
        Just (headName, argCores) ->
          case lowerArgs argCores of
            Left err -> Left err
            Right args ->
              case isConName headName of
                True -> Right (StgRhsCon headName args)
                False -> Right (StgRhsThunk (StgApp headName args))
    CLet _ _ _ ->
      case lowerStgExpr core of
        Left err -> Left err
        Right lowered -> Right (StgRhsThunk lowered)

-- | Lower one Core binding, carrying its value parameters.
lowerOneBind :: CoreBind -> Either FrontendError StgBind
lowerOneBind bind =
  case lowerNamedBody (cbBody bind) of
    Left err -> Left err
    Right rhs -> Right (StgBind (cbName bind) (cbArgs bind) rhs)

-- | Lower Core bindings in order.
lowerBinds :: [CoreBind] -> Either FrontendError [StgBind]
lowerBinds [] = Right []
lowerBinds (bind : rest) =
  case lowerOneBind bind of
    Left err -> Left err
    Right lowered ->
      case lowerBinds rest of
        Left err -> Left err
        Right loweredRest -> Right (lowered : loweredRest)

-- | Lower a desugared Core module to STG (fail closed on non-ANF code).
coreToStg :: CoreModule -> Either FrontendError StgModule
coreToStg core =
  case lowerBinds (cmBinds core) of
    Left err -> Left err
    Right binds -> Right (StgModule (cmModuleName core) binds)

-- | Lint hook flags mirroring @-dcore-lint@ and @-dstg-lint@.
data LintFlags = LintFlags
  { lintCore :: Bool
  , lintStg :: Bool
  } deriving (Eq, Show)

-- | Default lint flags: both hooks enabled.
defaultLintFlags :: LintFlags
defaultLintFlags = LintFlags True True

-- | Top-level binder names of a Core module in order.
coreTopNames :: [CoreBind] -> [String]
coreTopNames [] = []
coreTopNames (bind : rest) = cbName bind : coreTopNames rest

-- | Top-level binder names of an STG module in order.
stgTopNames :: [StgBind] -> [String]
stgTopNames [] = []
stgTopNames (bind : rest) = sbName bind : stgTopNames rest

-- | First repeated name, or 'Nothing' when all names are distinct.
findDuplicateIn :: [String] -> [String] -> Maybe String
findDuplicateIn [] _ = Nothing
findDuplicateIn (name : rest) seen =
  case elem name seen of
    True -> Just name
    False -> findDuplicateIn rest (name : seen)

-- | First repeated top-level binder name, if any.
findDuplicate :: [String] -> Maybe String
findDuplicate names = findDuplicateIn names []

-- | Scope-check one Core expression against locals plus top-level scope.
checkCoreExpr :: [String] -> [String] -> CoreExpr -> Either FrontendError ()
checkCoreExpr tops bound core =
  case core of
    CVar name ->
      case elem name bound of
        True -> Right ()
        False ->
          case elem name tops of
            True -> Right ()
            False -> Left (FrontendError StageCoreLint ("unbound variable '" ++ name ++ "'"))
    CLit _ -> Right ()
    CApp fun arg ->
      case checkCoreExpr tops bound fun of
        Left err -> Left err
        Right _ -> checkCoreExpr tops bound arg
    CLam param body -> checkCoreExpr tops (param : bound) body
    CLet name rhs inner ->
      case checkCoreExpr tops bound rhs of
        Left err -> Left err
        Right _ -> checkCoreExpr tops (name : bound) inner

-- | Scope-check Core bindings in order.
checkCoreBinds :: [String] -> [CoreBind] -> Either FrontendError ()
checkCoreBinds _ [] = Right ()
checkCoreBinds tops (bind : rest) =
  case checkCoreExpr tops (cbArgs bind) (cbBody bind) of
    Left err -> Left err
    Right _ -> checkCoreBinds tops rest

-- | @-dcore-lint@: reject empty modules, duplicate binders, and
-- scope violations (fail closed at 'StageCoreLint').
lintCoreModule :: CoreModule -> Either FrontendError ()
lintCoreModule core =
  case findDuplicate (coreTopNames (cmBinds core)) of
    Just dup -> Left (FrontendError StageCoreLint ("duplicate top-level binder '" ++ dup ++ "'"))
    Nothing ->
      case cmBinds core of
        [] -> Left (FrontendError StageCoreLint "empty Core module: no bindings")
        _ -> checkCoreBinds (coreTopNames (cmBinds core)) (cmBinds core)

-- | Scope-check one STG call argument.
checkStgArg :: [String] -> StgArg -> Either FrontendError ()
checkStgArg scope arg =
  case arg of
    StgArgVar name ->
      case elem name scope of
        True -> Right ()
        False -> Left (FrontendError StageStgLint ("unbound variable '" ++ name ++ "'"))
    StgArgLit _ -> Right ()

-- | Scope-check STG call arguments left to right.
checkStgArgs :: [String] -> [StgArg] -> Either FrontendError ()
checkStgArgs _ [] = Right ()
checkStgArgs scope (arg : rest) =
  case checkStgArg scope arg of
    Left err -> Left err
    Right _ -> checkStgArgs scope rest

-- | Scope-check one STG right-hand side.
checkStgRhs :: [String] -> [String] -> StgRhs -> Either FrontendError ()
checkStgRhs tops bound rhs =
  case rhs of
    StgRhsCon _ args -> checkStgArgs (bound ++ tops) args
    StgRhsThunk body -> checkStgExpr tops bound body

-- | Scope-check one STG expression. Call heads resolve to a local,
-- a top-level binding, or a constructor name; anything else fails
-- closed (fail closed here, never silent).
checkStgExpr :: [String] -> [String] -> StgExpr -> Either FrontendError ()
checkStgExpr tops bound expr =
  case expr of
    StgVar name ->
      case elem name (bound ++ tops) of
        True -> Right ()
        False -> Left (FrontendError StageStgLint ("unbound variable '" ++ name ++ "'"))
    StgLit _ -> Right ()
    StgApp headName args ->
      case elem headName (bound ++ tops) of
        True -> checkStgArgs (bound ++ tops) args
        False ->
          case isConName headName of
            True -> checkStgArgs (bound ++ tops) args
            False -> Left (FrontendError StageStgLint ("unbound call head '" ++ headName ++ "'"))
    StgLam params body -> checkStgExpr tops (params ++ bound) body
    StgLet name rhs inner ->
      case checkStgRhs tops bound rhs of
        Left err -> Left err
        Right _ -> checkStgExpr tops (name : bound) inner

-- | Scope-check STG bindings in order.
checkStgBinds :: [String] -> [StgBind] -> Either FrontendError ()
checkStgBinds _ [] = Right ()
checkStgBinds tops (bind : rest) =
  case checkStgRhs tops (sbArgs bind) (sbRhs bind) of
    Left err -> Left err
    Right _ -> checkStgBinds tops rest

-- | @-dstg-lint@: reject empty modules, duplicate binders, and
-- scope violations (fail closed at 'StageStgLint').
lintStgModule :: StgModule -> Either FrontendError ()
lintStgModule stg =
  case findDuplicate (stgTopNames (smBinds stg)) of
    Just dup -> Left (FrontendError StageStgLint ("duplicate top-level binder '" ++ dup ++ "'"))
    Nothing ->
      case smBinds stg of
        [] -> Left (FrontendError StageStgLint "empty STG module: no bindings")
        _ -> checkStgBinds (stgTopNames (smBinds stg)) (smBinds stg)

-- | Canonical MSTG 3.0 call argument.
data MstgArg
  = MstgArgVar String
  | MstgArgLit Integer
  deriving (Eq, Show)

-- | Canonical MSTG 3.0 expression.
data MstgExpr
  = MstgVar String
  | MstgLit Integer
  | MstgCall String [MstgArg]
  | MstgLam [String] MstgExpr
  | MstgLet String MstgExpr MstgExpr
  deriving (Eq, Show)

-- | One canonical MSTG 3.0 binding.
data MstgBind = MstgBind
  { mbName :: String
  , mbArgs :: [String]
  , mbBody :: MstgExpr
  } deriving (Eq, Show)

-- | Canonical MSTG 3.0 module (every managed backend consumes this).
data MstgModule = MstgModule
  { mmVersion :: String
  , mmModuleName :: String
  , mmTarget :: String
  , mmBinds :: [MstgBind]
  } deriving (Eq, Show)

-- | Canonical MSTG schema version carried on every emitted module.
mstgSchemaVersion :: String
mstgSchemaVersion = "3.0"

-- | Managed-backend target profiles accepted by 'stgToMstg'.
supportedTargets :: [String]
supportedTargets = ["jvm25", "clr10", "llvm-phase-b", "wasmgc"]

-- | Lower one STG argument to MSTG.
stgArgToMstg :: StgArg -> MstgArg
stgArgToMstg arg =
  case arg of
    StgArgVar name -> MstgArgVar name
    StgArgLit n -> MstgArgLit n

-- | Lower STG arguments in order.
stgArgsToMstg :: [StgArg] -> [MstgArg]
stgArgsToMstg [] = []
stgArgsToMstg (arg : rest) = stgArgToMstg arg : stgArgsToMstg rest

-- | Lower one STG right-hand side to an MSTG expression.
stgRhsToMstg :: StgRhs -> MstgExpr
stgRhsToMstg rhs =
  case rhs of
    StgRhsCon name args -> MstgCall name (stgArgsToMstg args)
    StgRhsThunk body -> stgExprToMstg body

-- | Lower one STG expression to MSTG.
stgExprToMstg :: StgExpr -> MstgExpr
stgExprToMstg expr =
  case expr of
    StgVar name -> MstgVar name
    StgLit n -> MstgLit n
    StgApp headName args -> MstgCall headName (stgArgsToMstg args)
    StgLam params body -> MstgLam params (stgExprToMstg body)
    StgLet name rhs inner -> MstgLet name (stgRhsToMstg rhs) (stgExprToMstg inner)

-- | Lower one STG binding to MSTG.
stgBindToMstg :: StgBind -> MstgBind
stgBindToMstg bind = MstgBind (sbName bind) (sbArgs bind) (stgRhsToMstg (sbRhs bind))

-- | Lower STG bindings in order.
stgBindsToMstg :: [StgBind] -> [MstgBind]
stgBindsToMstg [] = []
stgBindsToMstg (bind : rest) = stgBindToMstg bind : stgBindsToMstg rest

-- | Lower an STG module to canonical MSTG 3.0 for one managed-backend
-- target profile (unknown targets fail closed at 'StageMstg').
stgToMstg :: String -> StgModule -> Either FrontendError MstgModule
stgToMstg target stg =
  case elem target supportedTargets of
    True -> Right (MstgModule mstgSchemaVersion (smModuleName stg) target (stgBindsToMstg (smBinds stg)))
    False -> Left (FrontendError StageMstg ("unknown target profile '" ++ target ++ "' (want one of: jvm25, clr10, llvm-phase-b, wasmgc)"))

-- | Render one MSTG argument.
renderMstgArg :: MstgArg -> String
renderMstgArg arg =
  case arg of
    MstgArgVar name -> name
    MstgArgLit n -> show n

-- | Render MSTG arguments as a comma-separated list.
renderMstgArgs :: [MstgArg] -> String
renderMstgArgs args = intercalate ", " (map renderMstgArg args)

-- | Render one MSTG expression in canonical prefix form.
renderMstgExpr :: MstgExpr -> String
renderMstgExpr expr =
  case expr of
    MstgVar name -> name
    MstgLit n -> show n
    MstgCall name args -> name ++ "(" ++ renderMstgArgs args ++ ")"
    MstgLam params body -> "\\" ++ unwords params ++ " -> " ++ renderMstgExpr body
    MstgLet name rhs inner ->
      "let " ++ name ++ " = " ++ renderMstgExpr rhs ++ " in " ++ renderMstgExpr inner

-- | Render one MSTG binding with its arity stamp.
renderMstgBind :: MstgBind -> String
renderMstgBind bind =
  case mbArgs bind of
    [] -> "bind " ++ mbName bind ++ "/0 = " ++ renderMstgExpr (mbBody bind)
    params -> "bind " ++ mbName bind ++ "/" ++ show (length params) ++ " = \\" ++ unwords params ++ " -> " ++ renderMstgExpr (mbBody bind)

-- | Render a canonical MSTG 3.0 module document (deterministic: header
-- lines then bindings in source order, one per line).
renderMstgModule :: MstgModule -> String
renderMstgModule mstg =
  unlines
    ( [ "mstg-version: " ++ mmVersion mstg
      , "mstg-target: " ++ mmTarget mstg
      , "mstg-module: " ++ mmModuleName mstg
      , "mstg-binds: " ++ show (length (mmBinds mstg))
      ]
      ++ map renderMstgBind (mmBinds mstg)
    )

-- | In-process frontend driver configuration.
data FrontendConfig = FrontendConfig
  { fcTarget :: String
  , fcModuleName :: Maybe String
  , fcLint :: LintFlags
  } deriving (Eq, Show)

-- | Default driver configuration: @jvm25@ target, no module-name pin,
-- both lint hooks enabled.
defaultFrontendConfig :: FrontendConfig
defaultFrontendConfig = FrontendConfig "jvm25" Nothing defaultLintFlags

-- | Driver library version (pipeline contract identity for receipts).
frontendPipelineVersion :: String
frontendPipelineVersion = "0.1.0.0-w257-09"

-- | Run the lint hook when enabled, skip it when disabled.
runCoreLint :: LintFlags -> CoreModule -> Either FrontendError ()
runCoreLint flags core =
  case lintCore flags of
    True -> lintCoreModule core
    False -> Right ()

-- | Run the lint hook when enabled, skip it when disabled.
runStgLint :: LintFlags -> StgModule -> Either FrontendError ()
runStgLint flags stg =
  case lintStg flags of
    True -> lintStgModule stg
    False -> Right ()

-- | Run the full in-process pipeline: parse, desugar, STG lowering,
-- then canonical MSTG 3.0 lowering. The desugar scope audit always
-- runs; the lint hooks run exactly when enabled in 'fcLint'.
runInProcFrontend :: FrontendConfig -> FrontendSource -> Either FrontendError MstgModule
runInProcFrontend cfg source =
  case parseFrontend source of
    Left err -> Left err
    Right hs ->
      case typecheckDesugar (TcConfig (fcModuleName cfg)) hs of
        Left err -> Left err
        Right core ->
          case runCoreLint (fcLint cfg) core of
            Left err -> Left err
            Right _ ->
              case coreToStg core of
                Left err -> Left err
                Right stg ->
                  case runStgLint (fcLint cfg) stg of
                    Left err -> Left err
                    Right _ -> stgToMstg (fcTarget cfg) stg
