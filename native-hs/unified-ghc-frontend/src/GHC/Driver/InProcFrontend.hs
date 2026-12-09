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
  , IfaceDep (..)
  , MstgIface (..)
  , ifaceMagic
  , maxIfaceFieldBytes
  , maxIfaceEntries
  , mkMstgIface
  , mstgIfaceOf
  , encodeMstgIface
  , decodeMstgIface
  , renderMstgIface
  , ifaceFingerprint
  , verifyIfaceClosure
  , FrontendConfig (..)
  , defaultFrontendConfig
  , frontendPipelineVersion
  , runInProcFrontend
  , CompilationUnit (..)
  , ModuleNode (..)
  , MultiModulePlan (..)
  , isUnitId
  , mkCompilationUnit
  , mkModuleNode
  , parseUnitFlag
  , renderCompilationUnit
  , extractModuleImports
  , moduleNodeFromSource
  , resolveModuleGraph
  , renderModulePlan
  , moduleUnitDeps
  ) where

import Data.Bits (shiftR, xor)
import Data.Char (isAlpha, isAlphaNum, isDigit, isLower, isSpace, isUpper)
import Data.List (intercalate, sort)
import Data.Word (Word64)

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
  | StageGraph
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
stageName StageGraph = "graph"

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

-- | True for @import@ lines: the first word is @import@ and the line
-- carries no @=@ (so a binding named @import@ stays a declaration).
-- See Note [Multi-module topological resolution].
isImportLine :: String -> Bool
isImportLine ln =
  case words ln of
    ("import" : _) -> not (elem '=' ln)
    _ -> False

-- | Validate one @import <Module>@ line, returning the module name.
-- Qualified, aliased, and explicit-list imports fail closed here
-- rather than being silently dropped.  See Note [Multi-module
-- topological resolution].
checkImportLine :: String -> Either FrontendError String
checkImportLine ln =
  case words ln of
    ["import", name] ->
      case isModuleName name of
        True -> Right name
        False -> Left (FrontendError StageParse ("bad import module name: " ++ name))
    _ -> Left (FrontendError StageParse ("bad import line (want 'import <Module>'): " ++ ln))

-- | Split significant lines after the header into validated import
-- module names (source order) and declaration lines (source order).
-- See Note [Multi-module topological resolution].
splitImportLines :: [String] -> Either FrontendError ([String], [String])
splitImportLines [] = Right ([], [])
splitImportLines (ln : rest)
  | isImportLine ln =
      case checkImportLine ln of
        Left err -> Left err
        Right name ->
          case splitImportLines rest of
            Left err -> Left err
            Right (names, decls) -> Right (name : names, decls)
  | otherwise =
      case splitImportLines rest of
        Left err -> Left err
        Right (names, decls) -> Right (names, ln : decls)

-- | Every validated @import@ module named by a source text, in
-- source order.  See Note [Multi-module topological resolution].
extractModuleImports :: FrontendSource -> Either FrontendError [String]
extractModuleImports (FrontendSource text) =
  case splitImportLines (codeLines text) of
    Left err -> Left err
    Right (names, _decls) -> Right names

-- | Parse module source text into 'HsModule' (fail closed on empty
-- input, bad headers, malformed imports, and declaration or
-- expression errors).  Validated @import@ lines are consumed here
-- and recovered for graph building through 'extractModuleImports';
-- the single-module 'HsModule' shape is unchanged.
parseFrontend :: FrontendSource -> Either FrontendError HsModule
parseFrontend (FrontendSource text) =
  case codeLines text of
    [] -> Left (FrontendError StageParse "empty module source: no code lines")
    (header : restLines) ->
      case parseModuleHeader header of
        Left err -> Left err
        Right modName ->
          case splitImportLines restLines of
            Left err -> Left err
            Right (_names, declLines) ->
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

-- ---------------------------------------------------------------------------
-- Binary .hi interface headers (INV-QUAL-002)
-- ---------------------------------------------------------------------------

-- Note [Binary interface headers]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- INV-QUAL-002 binary hygiene for managed-backend interface files:
-- 'encodeMstgIface' serialises one module summary as
--
--   magic(8) schema(4BE+n) module(4BE+n) target(4BE+n)
--   binds(count4BE (name4BE+name arity4BE)*)
--   deps(count4BE (name4BE+name fp16)*)
--
-- 'decodeMstgIface' fails closed on short headers (truncated input),
-- magic mismatches, version drift (only 'mstgSchemaVersion' decodes),
-- corrupt lengths, ill-formed names, non-hex dependency fingerprints,
-- and trailing bytes -- the same header discipline as upstream
-- @GHC.Iface.Binary@.  Length and count caps ('maxIfaceFieldBytes',
-- 'maxIfaceEntries') bound allocation before any buffer is taken.
-- Bytes travel as 'Char' codes @0..255@; anything wider is refused.
-- See Note [Interface fingerprints] for the dependency digests and
-- Note [Interface dependency closure] for closure verification.

-- | Binary interface magic: MSTG 3.0 header generation 1.
-- See Note [Binary interface headers].
ifaceMagic :: String
ifaceMagic = "MSTGHI01"

-- | Maximum bytes accepted for any length-prefixed header field.
-- See Note [Binary interface headers].
maxIfaceFieldBytes :: Int
maxIfaceFieldBytes = 65536

-- | Maximum bind/dep entries (and call arities) accepted by the
-- header codec.  See Note [Binary interface headers].
maxIfaceEntries :: Int
maxIfaceEntries = 100000

-- | One recorded dependency: the module name plus the expected
-- structural fingerprint (see Note [Interface fingerprints]).
data IfaceDep = IfaceDep
  { depModule :: String
  , depFingerprint :: String
  } deriving (Eq, Show)

-- | Binary interface summary for one MSTG 3.0 module: its identity,
-- its top-level binders with arities, and its recorded dependency
-- fingerprints.  See Note [Binary interface headers].
data MstgIface = MstgIface
  { ifaceModule :: String
  , ifaceTarget :: String
  , ifaceBinds :: [(String, Int)]
  , ifaceDeps :: [IfaceDep]
  } deriving (Eq, Show)

-- | True for exactly 16 lowercase hex characters (an
-- 'ifaceFingerprint' in canonical form).
isHexDigest :: String -> Bool
isHexDigest fp = length fp == 16 && all isHexLower16 fp
  where
    isHexLower16 :: Char -> Bool
    isHexLower16 c =
      (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f')

-- | Build an interface summary, validating the module name, the
-- target profile, binder shapes, and dependency fingerprints
-- fail-closed (no summary is returned for ill-formed inputs).
-- See Note [Binary interface headers].
mkMstgIface :: String -> String -> [(String, Int)] -> [(String, String)] -> Either FrontendError MstgIface
mkMstgIface modName target binds deps =
  case isModuleName modName of
    False -> Left (FrontendError StageMstg ("bad interface module name: " ++ modName))
    True ->
      case elem target supportedTargets of
        False -> Left (FrontendError StageMstg ("unknown target profile '" ++ target ++ "' (want one of: jvm25, clr10, llvm-phase-b, wasmgc)"))
        True ->
          case checkIfaceBinds modName binds of
            Left err -> Left err
            Right _ ->
              case checkIfaceDeps modName deps of
                Left err -> Left err
                Right depList -> Right (MstgIface modName target binds depList)

-- | Check binder shapes: well-formed names, in-range arities, and no
-- duplicate binder names.
checkIfaceBinds :: String -> [(String, Int)] -> Either FrontendError ()
checkIfaceBinds modName binds =
  case findDuplicate (map fst binds) of
    Just dup -> Left (FrontendError StageMstg ("duplicate interface binding '" ++ dup ++ "' in module '" ++ modName ++ "'"))
    Nothing -> checkEach binds
  where
    checkEach :: [(String, Int)] -> Either FrontendError ()
    checkEach [] = Right ()
    checkEach ((name, arity) : rest)
      | not (isVarName name) = Left (FrontendError StageMstg ("bad interface binding name '" ++ name ++ "' in module '" ++ modName ++ "'"))
      | arity < 0 || arity > maxIfaceEntries = Left (FrontendError StageMstg ("bad interface arity for '" ++ name ++ "' in module '" ++ modName ++ "'"))
      | otherwise = checkEach rest

-- | Check dependency shapes and build the dependency list: qualified
-- module names, canonical hex fingerprints, no duplicates, and no
-- self-dependency.
checkIfaceDeps :: String -> [(String, String)] -> Either FrontendError [IfaceDep]
checkIfaceDeps modName deps =
  case findDuplicate (map fst deps) of
    Just dup -> Left (FrontendError StageMstg ("duplicate interface dependency '" ++ dup ++ "' in module '" ++ modName ++ "'"))
    Nothing -> buildDeps deps
  where
    buildDeps :: [(String, String)] -> Either FrontendError [IfaceDep]
    buildDeps [] = Right []
    buildDeps ((depMod, depFp) : rest)
      | not (isModuleName depMod) = Left (FrontendError StageMstg ("bad interface dependency name '" ++ depMod ++ "' in module '" ++ modName ++ "'"))
      | depMod == modName = Left (FrontendError StageMstg ("interface depends on itself: '" ++ modName ++ "'"))
      | not (isHexDigest depFp) = Left (FrontendError StageMstg ("bad dependency fingerprint for '" ++ depMod ++ "' in module '" ++ modName ++ "'"))
      | otherwise =
          case buildDeps rest of
            Left err -> Left err
            Right built -> Right (IfaceDep depMod depFp : built)

-- | Summarise a pipeline 'MstgModule' with its recorded dependency
-- fingerprints (the pipeline path into the interface codec).
-- See Note [Binary interface headers].
mstgIfaceOf :: MstgModule -> [(String, String)] -> Either FrontendError MstgIface
mstgIfaceOf mstg deps =
  mkMstgIface (mmModuleName mstg) (mmTarget mstg) (map bindArity (mmBinds mstg)) deps
  where
    bindArity :: MstgBind -> (String, Int)
    bindArity bind = (mbName bind, length (mbArgs bind))

-- | One byte as a 'Char' code (total: masked into @0..255@).
ifaceByte :: Int -> Char
ifaceByte n = toEnum (n `mod` 256)

-- | A 'Char' as a byte value; 'Nothing' outside @0..255@.
ifaceCharByte :: Char -> Maybe Int
ifaceCharByte c = case fromEnum c <= 255 of
  True -> Just (fromEnum c)
  False -> Nothing

-- | True for byte-range 'Char's only.
allIfaceBytes :: String -> Bool
allIfaceBytes chars = case chars of
  [] -> True
  (c : rest) -> case ifaceCharByte c of
    Nothing -> False
    Just _ -> allIfaceBytes rest

-- | Take @n@ bytes ('Nothing' when the input is short).
takeIfaceBytes :: Int -> String -> Maybe (String, String)
takeIfaceBytes n input = case length input >= n of
  True -> Just (take n input, drop n input)
  False -> Nothing

-- | Big-endian 4-byte length prefix.
putBE32 :: Int -> String
putBE32 n =
  [ ifaceByte (n `div` 16777216)
  , ifaceByte (n `div` 65536)
  , ifaceByte (n `div` 256)
  , ifaceByte n
  ]

-- | Read a big-endian 4-byte length ('Nothing' on short or non-byte
-- input; callers check the range).
getBE32 :: String -> Maybe Int
getBE32 bytes = case mapM ifaceCharByte bytes of
  Just [b0, b1, b2, b3] ->
    Just (b0 * 16777216 + b1 * 65536 + b2 * 256 + b3)
  _ -> Nothing

-- | Length-prefixed field framing.
putIfaceField :: String -> String
putIfaceField field = putBE32 (length field) ++ field

-- | Serialise the binder table.
putIfaceBinds :: [(String, Int)] -> String
putIfaceBinds binds = putBE32 (length binds) ++ concatMap putOne binds
  where
    putOne :: (String, Int) -> String
    putOne (name, arity) = putIfaceField name ++ putBE32 arity

-- | Serialise the dependency table.
putIfaceDeps :: [IfaceDep] -> String
putIfaceDeps deps = putBE32 (length deps) ++ concatMap putOne deps
  where
    putOne :: IfaceDep -> String
    putOne dep = putIfaceField (depModule dep) ++ depFingerprint dep

-- | Serialise an interface summary to its binary header form (total:
-- 'mkMstgIface' validates every input this function can observe).
-- See Note [Binary interface headers].
encodeMstgIface :: MstgIface -> String
encodeMstgIface iface =
  ifaceMagic
    ++ putIfaceField mstgSchemaVersion
    ++ putIfaceField (ifaceModule iface)
    ++ putIfaceField (ifaceTarget iface)
    ++ putIfaceBinds (ifaceBinds iface)
    ++ putIfaceDeps (ifaceDeps iface)

-- | Read one length-prefixed header field, failing closed on short,
-- corrupt, over-cap, or non-byte input.
getIfaceField :: String -> Either FrontendError (String, String)
getIfaceField input =
  case takeIfaceBytes 4 input of
    Nothing -> Left (FrontendError StageMstg "truncated interface header")
    Just (lenBytes, rest) ->
      case getBE32 lenBytes of
        Nothing -> Left (FrontendError StageMstg "malformed interface length")
        Just n ->
          case n < 0 || n > maxIfaceFieldBytes of
            True -> Left (FrontendError StageMstg "bad interface field length")
            False ->
              case takeIfaceBytes n rest of
                Nothing -> Left (FrontendError StageMstg "truncated interface header")
                Just (field, restAfter) ->
                  case allIfaceBytes field of
                    False -> Left (FrontendError StageMstg "non-byte in interface header")
                    True -> Right (field, restAfter)

-- | Read one bounded entry count, failing closed on short, corrupt,
-- or over-cap input.
getIfaceCount :: String -> Either FrontendError (Int, String)
getIfaceCount input =
  case takeIfaceBytes 4 input of
    Nothing -> Left (FrontendError StageMstg "truncated interface header")
    Just (lenBytes, rest) ->
      case getBE32 lenBytes of
        Nothing -> Left (FrontendError StageMstg "malformed interface count")
        Just n ->
          case n < 0 || n > maxIfaceEntries of
            True -> Left (FrontendError StageMstg "bad interface entry count")
            False -> Right (n, rest)

-- | Read the binder table.
getIfaceBinds :: String -> Either FrontendError ([(String, Int)], String)
getIfaceBinds input =
  case getIfaceCount input of
    Left err -> Left err
    Right (count, rest) -> readBinds count rest
  where
    readBinds :: Int -> String -> Either FrontendError ([(String, Int)], String)
    readBinds count remaining = case count == 0 of
      True -> Right ([], remaining)
      False ->
        case getIfaceField remaining of
          Left err -> Left err
          Right (name, rest0) ->
            case takeIfaceBytes 4 rest0 of
              Nothing -> Left (FrontendError StageMstg "truncated interface header")
              Just (arityBytes, rest1) ->
                case getBE32 arityBytes of
                  Nothing -> Left (FrontendError StageMstg "malformed interface arity")
                  Just arity ->
                    case arity < 0 || arity > maxIfaceEntries of
                      True -> Left (FrontendError StageMstg "bad interface arity")
                      False ->
                        case readBinds (count - 1) rest1 of
                          Left err -> Left err
                          Right (binds, rest2) ->
                            Right ((name, arity) : binds, rest2)

-- | Read the dependency table (fingerprint shape is validated by
-- 'mkMstgIface' after the full header parses).
getIfaceDeps :: String -> Either FrontendError ([(String, String)], String)
getIfaceDeps input =
  case getIfaceCount input of
    Left err -> Left err
    Right (count, rest) -> readDeps count rest
  where
    readDeps :: Int -> String -> Either FrontendError ([(String, String)], String)
    readDeps count remaining = case count == 0 of
      True -> Right ([], remaining)
      False ->
        case getIfaceField remaining of
          Left err -> Left err
          Right (name, rest0) ->
            case takeIfaceBytes 16 rest0 of
              Nothing -> Left (FrontendError StageMstg "truncated interface header")
              Just (fp, rest1) ->
                case readDeps (count - 1) rest1 of
                  Left err -> Left err
                  Right (deps, rest2) ->
                    Right ((name, fp) : deps, rest2)

-- | Deserialise one binary interface header, failing closed on
-- corrupt, truncated, magic-mismatched, version-drifted, or
-- trailing-garbage input with no partial summary.
-- See Note [Binary interface headers].
decodeMstgIface :: String -> Either FrontendError MstgIface
decodeMstgIface input =
  case takeIfaceBytes 8 input of
    Nothing -> Left (FrontendError StageMstg "truncated interface header")
    Just (magic, rest0) ->
      case magic == ifaceMagic of
        False -> Left (FrontendError StageMstg "bad interface magic (want 'MSTGHI01')")
        True ->
          case getIfaceField rest0 of
            Left err -> Left err
            Right (schema, rest1) ->
              case schema == mstgSchemaVersion of
                False -> Left (FrontendError StageMstg ("unsupported interface version: '" ++ schema ++ "' (want '3.0')"))
                True -> decodeIfaceBody rest1

-- | Read the module, target, binder, and dependency sections after
-- the magic and schema version have been accepted.
decodeIfaceBody :: String -> Either FrontendError MstgIface
decodeIfaceBody rest1 =
  case getIfaceField rest1 of
    Left err -> Left err
    Right (modName, rest2) ->
      case getIfaceField rest2 of
        Left err -> Left err
        Right (target, rest3) ->
          case getIfaceBinds rest3 of
            Left err -> Left err
            Right (binds, rest4) ->
              case getIfaceDeps rest4 of
                Left err -> Left err
                Right (deps, rest5) ->
                  case null rest5 of
                    False -> Left (FrontendError StageMstg "trailing bytes after interface header")
                    True -> mkMstgIface modName target binds deps

-- | Render an interface summary in canonical form (deterministic:
-- header lines then bind lines in order, then dep lines in order).
renderMstgIface :: MstgIface -> String
renderMstgIface iface =
  unlines
    ( [ "iface-module: " ++ ifaceModule iface
      , "iface-target: " ++ ifaceTarget iface
      , "iface-schema: " ++ mstgSchemaVersion
      ]
      ++ map renderIfaceBind (ifaceBinds iface)
      ++ map renderIfaceDep (ifaceDeps iface)
    )

-- | Render one binder line with its arity stamp.
renderIfaceBind :: (String, Int) -> String
renderIfaceBind (name, arity) = "iface-bind: " ++ name ++ " " ++ show arity

-- | Render one dependency line with its expected fingerprint.
renderIfaceDep :: IfaceDep -> String
renderIfaceDep dep = "iface-dep: " ++ depModule dep ++ " " ++ depFingerprint dep

-- Note [Interface fingerprints]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'ifaceFingerprint' is a 64-bit FNV-1a checksum over the canonical
-- 'renderMstgIface' text.  It is deliberately not cryptographic: like
-- GHC's own @Fingerprint@, it is a change-detection checksum compared
-- for equality, so a flipped dependency byte yields a mismatch that
-- fails closed in 'verifyIfaceClosure'.  Canonical rendering is
-- ASCII-only by construction (validated names, decimal arities, hex
-- digests), so the checksum folds one byte per character.  Anything
-- needing cryptographic epoch isolation belongs in the CAS linker
-- (@GHC.Driver.UnifiedCasLinker@), never here.

-- | FNV-1a offset basis (64-bit).
fnvOffsetBasis :: Word64
fnvOffsetBasis = 14695981039346656037

-- | FNV-1a prime (64-bit).
fnvPrime :: Word64
fnvPrime = 1099511628211

-- | FNV-1a over the character codes of canonical interface text.
fnv1a :: String -> Word64
fnv1a text = fnvBytes fnvOffsetBasis text

-- | Fold one byte per character into the FNV-1a accumulator.
fnvBytes :: Word64 -> String -> Word64
fnvBytes acc chars = case chars of
  [] -> acc
  (c : rest) ->
    fnvBytes ((acc `xor` fromIntegral (fromEnum c `mod` 256)) * fnvPrime) rest

-- | Sixteen lowercase hex characters for one 64-bit checksum word.
word64Hex :: Word64 -> String
word64Hex w =
  map hexOf [60, 56, 52, 48, 44, 40, 36, 32, 28, 24, 20, 16, 12, 8, 4, 0]
  where
    hexOf :: Int -> Char
    hexOf s = hexDigit (fromIntegral ((w `shiftR` s) `mod` 16))

-- | One nibble as lowercase hex (total: out-of-range reads yield
-- \'?\' so rendering never throws).
hexDigit :: Int -> Char
hexDigit n = case n of
  0 -> '0'
  1 -> '1'
  2 -> '2'
  3 -> '3'
  4 -> '4'
  5 -> '5'
  6 -> '6'
  7 -> '7'
  8 -> '8'
  9 -> '9'
  10 -> 'a'
  11 -> 'b'
  12 -> 'c'
  13 -> 'd'
  14 -> 'e'
  15 -> 'f'
  _ -> '?'

-- | Structural fingerprint of an interface summary: the FNV-1a
-- checksum of its canonical rendering, in 16 lowercase hex
-- characters.  See Note [Interface fingerprints].
ifaceFingerprint :: MstgIface -> String
ifaceFingerprint iface = word64Hex (fnv1a (renderMstgIface iface))

-- Note [Interface dependency closure]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Each 'IfaceDep' records the expected 'ifaceFingerprint' of a direct
-- dependency; 'verifyIfaceClosure' requires every reachable
-- dependency to be present with a matching recomputed fingerprint.
-- Missing dependencies and fingerprint drift (bit-flips, stale
-- builds) fail closed with no partial acceptance.  Cycles are
-- permitted (mutually recursive modules): visited modules are
-- checked once but every expectation is still compared, so a
-- conflicting fingerprint on a second path still fails closed.  See
-- Note [Interface fingerprints] for what the digests mean.

-- | Verify the dependency closure of an interface summary: every
-- reachable dependency must resolve to a provided summary whose
-- recomputed fingerprint matches the recorded expectation.
-- See Note [Interface dependency closure].
verifyIfaceClosure :: MstgIface -> [MstgIface] -> Either FrontendError ()
verifyIfaceClosure root known =
  visitIfaceDeps [] (map toWanted (ifaceDeps root))
  where
    toWanted :: IfaceDep -> (String, String)
    toWanted dep = (depModule dep, depFingerprint dep)
    visitIfaceDeps :: [String] -> [(String, String)] -> Either FrontendError ()
    visitIfaceDeps _ [] = Right ()
    visitIfaceDeps visited ((name, expected) : rest) =
      case findIface name of
        Nothing -> Left (FrontendError StageMstg ("unknown interface dependency '" ++ name ++ "'"))
        Just found ->
          case ifaceFingerprint found == expected of
            False -> Left (FrontendError StageMstg ("dependency fingerprint mismatch for '" ++ name ++ "'"))
            True ->
              case elem name visited of
                True -> visitIfaceDeps visited rest
                False ->
                  visitIfaceDeps
                    (name : visited)
                    (map toWanted (ifaceDeps found) ++ rest)
    findIface :: String -> Maybe MstgIface
    findIface name =
      case filter matches known of
        (found : _) -> Just found
        _ -> Nothing
      where
        matches :: MstgIface -> Bool
        matches cand = ifaceModule cand == name

-- ---------------------------------------------------------------------------
-- Multi-module topological resolution and multi-home-unit graph (Phase G2)
-- ---------------------------------------------------------------------------

-- Note [Multi-module topological resolution]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A multi-module build is a set of 'ModuleNode's (one per module:
-- its home unit plus the modules it imports) together with the
-- 'CompilationUnit' assignments that place every module in exactly
-- one home unit, mirroring upstream @-unit@ multi-home-unit
-- compilation.  'resolveModuleGraph' checks the whole graph before
-- emitting any order: unit ids are unique, no module is assigned to
-- two units or given two nodes, every node belongs to its declared
-- unit, every declared module has a node, and every import resolves
-- to a node.  Ordering is Kahn's algorithm with the smallest ready
-- module name winning each step, so permuting the inputs cannot
-- change the plan.  When no node is ready but nodes remain, the
-- remaining modules form (or hang below) an import cycle and the
-- whole plan fails closed at 'StageGraph' with the sorted remaining
-- names: a cyclic graph never yields a partial order.  A direct
-- self-import is the one-module case of the same refusal and is
-- rejected at 'mkModuleNode' construction time.
-- See Note [Multi-home-unit compilation graph] for the unit view of
-- the same plan and Note [In-process frontend pipeline] for where
-- per-module compilation plugs in.

-- Note [Multi-home-unit compilation graph]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'CompilationUnit' is one @-unit <unit-id> <modules>@ assignment:
-- 'parseUnitFlag' parses that flag form (modules comma-separated,
-- stored canonically sorted) and 'mkCompilationUnit' builds the same
-- value programmatically.  'MultiModulePlan' carries both views of a
-- resolved graph: 'mpOrderedModules' in dependency order and
-- 'mpOrderedUnits' in order of first appearance in that order.
-- 'moduleUnitDeps' derives the cross-unit edges of a resolved graph
-- (sorted unit ids, sorted dependency lists, self-edges excluded):
-- a module importing a module homed in another unit makes its unit
-- depend on that unit.  The CAS linker re-derives the same edges
-- from its own module records and requires them to match the
-- declared home-unit dependencies exactly (closed world in both
-- directions), so a plan the frontend accepts cannot link against a
-- stale or under-declared unit closure.
-- See Note [Multi-module topological resolution].

-- | One @-unit@ home-unit assignment: a unit id plus the modules
-- homed in it (canonically sorted when built through
-- 'mkCompilationUnit').  See Note [Multi-home-unit compilation graph].
data CompilationUnit = CompilationUnit
  { cuUnitId :: String
  , cuModules :: [String]
  } deriving (Eq, Show)

-- | One module in a multi-module graph: its name, its home unit,
-- and the modules it imports (canonically sorted when built through
-- 'mkModuleNode').  See Note [Multi-module topological resolution].
data ModuleNode = ModuleNode
  { mnModule :: String
  , mnUnit :: String
  , mnImports :: [String]
  } deriving (Eq, Show)

-- | A resolved compilation plan: modules in dependency order and
-- unit ids in order of first appearance in that order.
-- See Note [Multi-home-unit compilation graph].
data MultiModulePlan = MultiModulePlan
  { mpOrderedModules :: [ModuleNode]
  , mpOrderedUnits :: [String]
  } deriving (Eq, Show)

-- | True for well-formed home-unit ids: non-empty, alphanumeric
-- start, then alphanumerics or @-._/@/@ separators (the shape of
-- upstream unit ids such as @base-4.20.0.0-xxxx@).
-- See Note [Multi-home-unit compilation graph].
isUnitId :: String -> Bool
isUnitId uid =
  case uid of
    (c : rest) -> isAlphaNum c && all isUnitChar rest
    [] -> False
  where
    isUnitChar :: Char -> Bool
    isUnitChar c = isAlphaNum c || c == '-' || c == '.' || c == '_' || c == '/' || c == '@'

-- | Validate a unit assignment shape (shared by construction and by
-- 'resolveModuleGraph', which re-checks raw records fail-closed).
checkCompilationUnit :: CompilationUnit -> Either FrontendError ()
checkCompilationUnit unit
  | not (isUnitId (cuUnitId unit)) =
      Left (FrontendError StageGraph ("bad unit id: " ++ cuUnitId unit))
  | null (cuModules unit) =
      Left (FrontendError StageGraph ("unit '" ++ cuUnitId unit ++ "' declares no modules"))
  | otherwise =
      case findDuplicate (cuModules unit) of
        Just dup -> Left (FrontendError StageGraph ("duplicate module '" ++ dup ++ "' in unit '" ++ cuUnitId unit ++ "'"))
        Nothing -> checkUnitModules (cuModules unit)
  where
    checkUnitModules :: [String] -> Either FrontendError ()
    checkUnitModules [] = Right ()
    checkUnitModules (name : rest)
      | not (isModuleName name) =
          Left (FrontendError StageGraph ("bad module name: " ++ name))
      | otherwise = checkUnitModules rest

-- | Bind a home unit to its modules, failing closed on bad unit
-- ids, empty or duplicated module lists, and ill-formed module
-- names.  Modules are stored sorted so rendering is canonical.
-- See Note [Multi-home-unit compilation graph].
mkCompilationUnit :: String -> [String] -> Either FrontendError CompilationUnit
mkCompilationUnit uid mods =
  case checkCompilationUnit (CompilationUnit uid mods) of
    Left err -> Left err
    Right _ -> Right (CompilationUnit uid (sort mods))

-- | Validate one module-node shape (shared by construction and by
-- 'resolveModuleGraph').  A self-import is a one-module import
-- cycle and fails closed with the cycle diagnostic.
checkModuleNode :: ModuleNode -> Either FrontendError ()
checkModuleNode node
  | not (isModuleName (mnModule node)) =
      Left (FrontendError StageGraph ("bad module name: " ++ mnModule node))
  | not (isUnitId (mnUnit node)) =
      Left (FrontendError StageGraph ("bad unit id: " ++ mnUnit node))
  | elem (mnModule node) (mnImports node) =
      Left (FrontendError StageGraph ("module import cycle involving: " ++ mnModule node))
  | otherwise =
      case findDuplicate (mnImports node) of
        Just dup -> Left (FrontendError StageGraph ("duplicate import '" ++ dup ++ "' in module '" ++ mnModule node ++ "'"))
        Nothing -> checkNodeImports (mnImports node)
  where
    checkNodeImports :: [String] -> Either FrontendError ()
    checkNodeImports [] = Right ()
    checkNodeImports (name : rest)
      | not (isModuleName name) =
          Left (FrontendError StageGraph ("bad module name: " ++ name))
      | otherwise = checkNodeImports rest

-- | Build one module node, failing closed on bad shapes, duplicate
-- imports, and self-imports (cycles).  Imports are stored sorted so
-- rendering and resolution are canonical.
-- See Note [Multi-module topological resolution].
mkModuleNode :: String -> String -> [String] -> Either FrontendError ModuleNode
mkModuleNode modName uid imports =
  case checkModuleNode (ModuleNode modName uid imports) of
    Left err -> Left err
    Right _ -> Right (ModuleNode modName uid (sort imports))

-- | Split a comma-separated module list, rejecting empty parts
-- (leading, trailing, or doubled commas fail closed).
splitCommaList :: String -> [String]
splitCommaList text = case break (== ',') text of
  (part, []) -> [part]
  (part, _ : more) -> part : splitCommaList more

-- | Parse one @-unit <unit-id> <mod>[,<mod>...]@ flag value.
-- Trailing junk, missing fields, empty module parts, and every
-- 'mkCompilationUnit' refusal fail closed at 'StageGraph'.
-- See Note [Multi-home-unit compilation graph].
parseUnitFlag :: String -> Either FrontendError CompilationUnit
parseUnitFlag input =
  case words input of
    ["-unit", uid, modsSpec] ->
      case any null (splitCommaList modsSpec) of
        True -> Left (FrontendError StageGraph ("bad -unit module list: " ++ modsSpec))
        False -> mkCompilationUnit uid (splitCommaList modsSpec)
    _ -> Left (FrontendError StageGraph ("bad -unit flag (want '-unit <unit-id> <mod>[,<mod>...]'): " ++ input))

-- | Canonical rendering of one unit assignment.
-- See Note [Multi-home-unit compilation graph].
renderCompilationUnit :: CompilationUnit -> String
renderCompilationUnit unit =
  "unit: " ++ cuUnitId unit ++ " modules: " ++ unwords (cuModules unit) ++ "\n"

-- | Build the graph node for one source text in one home unit:
-- parse the module, recover its validated imports, and validate
-- the node shape.  See Note [Multi-module topological resolution].
moduleNodeFromSource :: String -> FrontendSource -> Either FrontendError ModuleNode
moduleNodeFromSource uid source =
  case parseFrontend source of
    Left err -> Left err
    Right hs ->
      case extractModuleImports source of
        Left err -> Left err
        Right imports -> mkModuleNode (hsModuleName hs) uid imports

-- | Sort module nodes by module name (insertion sort; graphs are
-- build inputs, not hot paths).
sortNodesByModule :: [ModuleNode] -> [ModuleNode]
sortNodesByModule [] = []
sortNodesByModule (node : rest) = insertNode node (sortNodesByModule rest)
  where
    insertNode :: ModuleNode -> [ModuleNode] -> [ModuleNode]
    insertNode cand [] = [cand]
    insertNode cand (headNode : restNodes)
      | mnModule cand <= mnModule headNode = cand : headNode : restNodes
      | otherwise = headNode : insertNode cand restNodes

-- | Unit ids of a node list in first-appearance order.
unitOrderOf :: [ModuleNode] -> [String]
unitOrderOf nodes = go [] nodes
  where
    go :: [String] -> [ModuleNode] -> [String]
    go _ [] = []
    go seen (node : rest) =
      case elem (mnUnit node) seen of
        True -> go seen rest
        False -> mnUnit node : go (mnUnit node : seen) rest

-- | Kahn ordering with the smallest ready module winning each step;
-- a stall with nodes remaining is an import cycle (the remaining
-- modules are reported sorted, since the input here is sorted).
-- See Note [Multi-module topological resolution].
orderByKahn :: [ModuleNode] -> Either FrontendError [ModuleNode]
orderByKahn nodes = go [] (sortNodesByModule nodes)
  where
    go :: [ModuleNode] -> [ModuleNode] -> Either FrontendError [ModuleNode]
    go emitted [] = Right (reverse emitted)
    go emitted remaining =
      case filter (ready emitted) remaining of
        [] -> Left (FrontendError StageGraph ("module import cycle involving: " ++ unwords (map mnModule remaining)))
        (next : _) ->
          go (next : emitted) (filter (not . sameModule next) remaining)
    ready :: [ModuleNode] -> ModuleNode -> Bool
    ready emitted node =
      all (`elem` map mnModule emitted) (mnImports node)
    sameModule :: ModuleNode -> ModuleNode -> Bool
    sameModule a b = mnModule a == mnModule b

-- | Resolve a multi-module, multi-home-unit compilation graph into
-- a deterministic plan, failing closed (no partial plan) on empty
-- or duplicated units/modules, unit-assignment mismatches, unknown
-- imports, and import cycles.  See Note [Multi-module topological
-- resolution] and Note [Multi-home-unit compilation graph].
resolveModuleGraph :: [CompilationUnit] -> [ModuleNode] -> Either FrontendError MultiModulePlan
resolveModuleGraph units nodes = do
  checkNonEmpty
  mapM_ checkCompilationUnit units
  checkDuplicateUnits
  checkDuplicateAssignments
  mapM_ checkModuleNode nodes
  checkDuplicateNodes
  checkAssignments
  checkImportsKnown
  ordered <- orderByKahn nodes
  Right (MultiModulePlan ordered (unitOrderOf ordered))
  where
    checkNonEmpty :: Either FrontendError ()
    checkNonEmpty
      | null units = Left (FrontendError StageGraph "empty unit assignment: no compilation units")
      | null nodes = Left (FrontendError StageGraph "empty module graph: no modules")
      | otherwise = Right ()
    checkDuplicateUnits :: Either FrontendError ()
    checkDuplicateUnits =
      case findDuplicate (map cuUnitId units) of
        Just dup -> Left (FrontendError StageGraph ("duplicate unit id: " ++ dup))
        Nothing -> Right ()
    checkDuplicateAssignments :: Either FrontendError ()
    checkDuplicateAssignments =
      case findDuplicate (concatMap cuModules units) of
        Just dup -> Left (FrontendError StageGraph ("module '" ++ dup ++ "' assigned to multiple units"))
        Nothing -> Right ()
    checkDuplicateNodes :: Either FrontendError ()
    checkDuplicateNodes =
      case findDuplicate (map mnModule nodes) of
        Just dup -> Left (FrontendError StageGraph ("duplicate module node '" ++ dup ++ "'"))
        Nothing -> Right ()
    checkAssignments :: Either FrontendError ()
    checkAssignments = do
      mapM_ checkNodeHasUnit nodes
      mapM_ checkDeclaredHasNode units
    checkNodeHasUnit :: ModuleNode -> Either FrontendError ()
    checkNodeHasUnit node =
      case lookupUnit (mnUnit node) of
        Nothing -> Left (FrontendError StageGraph ("module '" ++ mnModule node ++ "' belongs to unknown unit '" ++ mnUnit node ++ "'"))
        Just declared ->
          case elem (mnModule node) (cuModules declared) of
            True -> Right ()
            False -> Left (FrontendError StageGraph ("module '" ++ mnModule node ++ "' is not declared in unit '" ++ mnUnit node ++ "'"))
    checkDeclaredHasNode :: CompilationUnit -> Either FrontendError ()
    checkDeclaredHasNode unit = checkEach (cuModules unit)
      where
        checkEach :: [String] -> Either FrontendError ()
        checkEach [] = Right ()
        checkEach (name : rest) =
          case any matches nodes of
            True -> checkEach rest
            False -> Left (FrontendError StageGraph ("unit '" ++ cuUnitId unit ++ "' declares module '" ++ name ++ "' with no module node"))
          where
            matches :: ModuleNode -> Bool
            matches cand = mnModule cand == name
    checkImportsKnown :: Either FrontendError ()
    checkImportsKnown = mapM_ checkNodeImports nodes
      where
        checkNodeImports :: ModuleNode -> Either FrontendError ()
        checkNodeImports node = checkEach (mnImports node)
          where
            checkEach :: [String] -> Either FrontendError ()
            checkEach [] = Right ()
            checkEach (imp : rest) =
              case any matches nodes of
                True -> checkEach rest
                False -> Left (FrontendError StageGraph ("module '" ++ mnModule node ++ "' imports unknown module '" ++ imp ++ "'"))
              where
                matches :: ModuleNode -> Bool
                matches cand = mnModule cand == imp
    lookupUnit :: String -> Maybe CompilationUnit
    lookupUnit uid = case filter matches units of
      (found : _) -> Just found
      [] -> Nothing
      where
        matches :: CompilationUnit -> Bool
        matches cand = cuUnitId cand == uid

-- | Cross-unit edges of a resolved graph: for each home unit
-- (sorted), the sorted home units of modules it imports from other
-- units.  Unknown imports contribute nothing here; callers must
-- pass a graph 'resolveModuleGraph' accepted.
-- See Note [Multi-home-unit compilation graph].
moduleUnitDeps :: [ModuleNode] -> [(String, [String])]
moduleUnitDeps nodes = map depsOf (sortedUnique (map mnUnit nodes))
  where
    depsOf :: String -> (String, [String])
    depsOf uid =
      ( uid
      , sortedUnique
          [ unitOf imp
          | node <- nodes
          , mnUnit node == uid
          , imp <- mnImports node
          , not (null (unitOf imp))
          , unitOf imp /= uid
          ]
      )
    unitOf :: String -> String
    unitOf name = case filter matches nodes of
      (found : _) -> mnUnit found
      [] -> ""
      where
        matches :: ModuleNode -> Bool
        matches cand = mnModule cand == name
    sortedUnique :: [String] -> [String]
    sortedUnique [] = []
    sortedUnique (name : rest) =
      insertSorted name (filter (/= name) (sortedUnique rest))
    insertSorted :: String -> [String] -> [String]
    insertSorted cand [] = [cand]
    insertSorted cand (headName : restNames)
      | cand <= headName = cand : headName : restNames
      | otherwise = headName : insertSorted cand restNames

-- | Render a resolved plan canonically: one module-order line per
-- module in plan order, then the unit-order line.
-- See Note [Multi-module topological resolution].
renderModulePlan :: MultiModulePlan -> String
renderModulePlan plan =
  unlines
    ( map renderPlanLine (mpOrderedModules plan)
        ++ ["unit-order: " ++ unwords (mpOrderedUnits plan)]
    )
  where
    renderPlanLine :: ModuleNode -> String
    renderPlanLine node =
      "module-order: " ++ mnModule node
        ++ " unit: " ++ mnUnit node
        ++ " imports: " ++ importsText (mnImports node)
    importsText :: [String] -> String
    importsText [] = "-"
    importsText imps = unwords imps
