{-# LANGUAGE CPP #-}
-- SPDX-License-Identifier: Apache-2.0
-- | Real GHC 'GHC.Parser' \/ 'HsModule' AST extractor for the
-- module-free declaration-SCC frontend.
--
-- The toy 'ParallelUnitParser' understands only a small documented
-- surface subset. This module parses the same units with the REAL GHC
-- 9.14 parser ('GHC.Parser.parseModule' over a 'GHC.Data.StringBuffer',
-- driven by 'GHC.Driver.Config.Parser.initParserOpts' from session
-- 'DynFlags') and extracts the REAL 'HsModule' 'GhcPs' AST down to the
-- shared 'SurfaceSyntax' vocabulary ('Module', 'Decl', 'ImportDecl',
-- 'ExportSpec'), so cyclic multi-file Haskell 2010 \/ GHC2021 programs
-- flow into the existing unit-wide symbol resolution ('UnitSymbolResolver'),
-- Tarjan 'DeclSCC' layering ('DeclSccGraph'), typechecking
-- ('HindleyMilnerTc'), 'H_sem' \/ 'H_mstg' hashing
-- ('DeclSccToMstg', 'CoreSemCache'), and MSTG lowering with zero
-- @.hs-boot@ files.
--
-- Supported real-syntax input (loud 'Left' refusal outside it, mirroring
-- the toy parser's subset policy):
--
-- * @module M (exports) where@ headers with value, datatype
--   (@T(..)@, @T(C1, C2)@), and re-export (@module Other@) specs, or an
--   omitted export list (exports everything).
-- * @import [qualified] [{-# SOURCE #-}] M [as Alias] [(specs)]@
--   @[hiding (specs)]@ declarations. @{-# SOURCE #-}@ is accepted and
--   treated as an ordinary import: cyclic units need no @.hs-boot@.
-- * Top-level @data@ \/ @newtype@ \/ @type@ declarations, @class@
--   headers with method signatures (no superclass contexts, fundeps,
--   associated types, or defaults), and @instance@ implementations.
-- * Explicit top-level type signatures, multi-clause value bindings
--   with simple patterns, and @where@ clauses (nested as recursive
--   'ELet's, exactly like 'HsLet').
-- * The expression subset the toy pipeline lowers: variables,
--   application, explicit type application (types erased), infix
--   operators, lambdas (pattern lambdas desugar through 'ECase' over a
--   fresh binder), @let@, @case@, @if@, type-ascription wrappers,
--   integer\/character\/string literals (including overloaded integral
--   literals and @OverloadedStrings@ strings), parenthesised
--   expressions, and list literals (desugared through the wired-in
--   @(:)@\/@[]@ constructors).
-- * Ignored without effect (documented, no surface meaning):
--   Haddock groups, fixity declarations, @INLINE@\/@SPECIALIZE@
--   pragmas, @SCC@ pragmas, standalone kind signatures, @MINIMAL@
--   pragmas, and type-variable kind annotations (kinds are erased).
--
-- Pinned toolchains: GHC 9.8.4 and GHC 9.14
-- (@-package ghc -package ghc-boot -package containers@).
--
-- Note [GHC version compatibility]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The parsed AST differs between GHC 9.8 (@__GLASGOW_HASKELL__ == 908@)
-- and GHC 9.14 (@__GLASGOW_HASKELL__ == 914@). Every difference is
-- localised behind a CPP guard at the use site, named after the GHC
-- release that introduced (or removed) the newer shape:
--
-- * @>= 910@: unified 'H.HsLam' with 'H.LamSingle'\/'H.LamCase'\/
--   'H.LamCases' (replacing the separate 'H.HsLamCase'), embedded
--   types ('H.HsEmbTy', 'H.EmbTyPat', 'H.InvisPat'), and the
--   token-free 'H.HsPar', 'H.HsLet', 'H.HsAppType', 'H.HsAppKindTy',
--   'H.AsPat', 'H.ParPat', and @IE@ shapes.
-- * @>= 912@: the 'H.HsTyVarBndr' redesign ('H.HsTvb' with
--   'H.HsBndrVar'\/'H.HsBndrWildCard', replacing 'H.UserTyVar'\/
--   'H.KindedTyVar'), expression-level 'H.HsForAll'\/'H.HsQual'\/
--   'H.HsFunArr', 'H.OrPat', 'H.IEDefault', and
--   'H.HsMultilineString' ('H.HsRecSel' was removed).
-- * @>= 913@: the 9.14 series (stable-haskell 9.14.0 reports 913):
--   'H.SpecSigE', 'H.HsHole' (replacing 'H.HsUnboundVar'), 'H.IEData',
--   'H.ideclLevelSpec', 'NonEmpty' match\/guard lists, and the
--   'H.HsConDeclField'\/'H.cdf_type' constructor vocabulary (replacing
--   'H.ConDeclField'\/'H.cd_fld_type' with 'H.HsScaled' wrappers and
--   'H.HsBangTy' inside field types).
--
-- Behaviour on GHC 9.14 is unchanged: the @#if@ branch at every site
-- is the exact code that compiled there before.
module GhcParserExtractor
  ( GhcParseError (..)
  , renderGhcParseError
  , parseHsUnitGhc
  , parseHsModuleText
  , extractGhcModule
  , DeclAbiClass (..)
  , declAbiClassOf
  , moduleExportNames
  ) where

import Control.Monad (join)
import Data.Char (isUpper)
import Data.Maybe (isJust, maybeToList)
import qualified Data.Set as Set
#if __GLASGOW_HASKELL__ >= 913
import qualified Data.List.NonEmpty as NE
#else
import GHC.Data.Bag (bagToList)
#endif

import qualified GHC
import GHC.Driver.Config.Parser (initParserOpts)
import GHC.Driver.Session (DynFlags, xopt_set)
import GHC.LanguageExtensions (Extension (LambdaCase, NamedFieldPuns, RecordWildCards))
import GHC.Parser (parseModule)
import GHC.Parser.Lexer (ParseResult (..), initParserState, unP)
import GHC.Data.FastString (mkFastString, unpackFS)
import GHC.Data.StringBuffer (stringToStringBuffer)
import GHC.Types.Name.Occurrence (occNameString)
import GHC.Types.Name.Reader (RdrName (..))
import qualified GHC.Types.SourceText as Src
import GHC.Types.SrcLoc (GenLocated (..), Located, mkRealSrcLoc, unLoc)
import qualified GHC.Hs as H
import Language.Haskell.Syntax.Module.Name (moduleNameString)

import SurfaceRecords (lowerRecords, recordConExpr, recordFieldsDecl, recordPat, recordUpdExpr)
import SurfaceSyntax

-- | A parse\/extraction failure naming the file and the complaint.
data GhcParseError = GhcParseError
  { gpeFile :: String
  , gpeMsg :: String
  } deriving (Eq, Show)

-- | Render a failure as @file: message@.
renderGhcParseError :: GhcParseError -> String
renderGhcParseError e = gpeFile e ++ ": " ++ gpeMsg e

-- ------------------------------------------------------------ driver

-- | Parse every file of a unit with the REAL GHC 9.14 parser and
-- extract each 'HsModule' to 'SurfaceSyntax'. The optional libdir
-- overrides the GHC session library directory ('Nothing' uses the
-- pinned GHC's own libdir). Files are parsed independently, so cyclic
-- multi-file units need no @.hs-boot@ files at any stage.
parseHsUnitGhc :: Maybe FilePath
               -> [(String, String)]
               -> IO (Either GhcParseError [Module])
parseHsUnitGhc mLibDir files = do
  df <- GHC.runGhc mLibDir GHC.getSessionDynFlags
  return (mapM (uncurry (parseOne df)) files)
  where
    parseOne df fname src = case parseHsModuleText df fname src of
      Left msg -> Left (GhcParseError fname msg)
      Right ghcMod -> case extractGhcModule (takeBaseName fname) ghcMod of
        Left msg -> Left (GhcParseError fname msg)
        Right m -> Right m

-- | Interface-vs-body classification of one extracted surface
-- declaration for the granular declaration cutoff. See Note [Granular
-- Decl-SCC Cutoff] in 'DeclSccGranularCutoff'. An edit to an
-- 'AbiInterface' declaration invalidates its exact transitive dependent
-- cone, while an edit to an 'AbiBody' declaration with an unchanged
-- signature is cut off at the edited SCC and keeps every dependent
-- cached. Types, classes, instances, signatures, and splices are
-- interface: each one shapes the sealed signature environment or the
-- splice fence of its importers. Plain value bindings are body: their
-- callers observe only the (separately hashed) signature.
data DeclAbiClass = AbiInterface | AbiBody
  deriving (Eq, Show)

-- | Classify one surface declaration. Total over 'Decl'.
declAbiClassOf :: Decl -> DeclAbiClass
declAbiClassOf decl = case decl of
  DData _ _ _ -> AbiInterface
  DNewtype _ _ _ -> AbiInterface
  DTypeSyn _ _ _ -> AbiInterface
  DClass _ _ _ -> AbiInterface
  DInst _ _ _ -> AbiInterface
  DSig _ _ -> AbiInterface
  DVal _ _ -> AbiBody
  DSplice _ -> AbiInterface

-- | Exported occurrence names of one extracted module: @Nothing@
-- (export-everything) is reported as @[]@ because an omitted export
-- list constrains nothing, while an explicit list constrains exactly
-- its members. Re-exported modules ('XMod') contribute no occurrence
-- of their own. The granular cutoff treats an export-list removal as
-- an interface edit of the owning SCC.
moduleExportNames :: Module -> [Name]
moduleExportNames m = case modExports m of
  Nothing -> []
  Just specs -> concatMap one specs
  where
    one spec = case spec of
      XVar v -> [v]
      XData t mcs -> t : maybe [] id mcs
      XMod _ -> []

-- | Strip directories and the file extension: @src\/A.hs@ becomes @A@.
takeBaseName :: String -> String
takeBaseName f =
  let noDir = reverse (takeWhile (/= '/') (reverse f))
  in case break (== '.') (reverse noDir) of
    (_, '.' : base) -> reverse base
    _ -> noDir

-- | Parse one source text with the REAL GHC 9.14 parser
-- ('GHC.Parser.parseModule'). Comments and whitespace never reach the
-- AST (the lexer discards them), so comment\/whitespace edits are
-- 'H_sem'-invariant by construction.
parseHsModuleText :: DynFlags
                  -> String
                  -> String
                  -> Either String (Located (H.HsModule H.GhcPs))
parseHsModuleText df fname src =
  -- LambdaCase is always on so the lexer reads @\cases@ as a keyword
  -- (otherwise it is an ordinary variable).
  -- See Note [LambdaCase Desugaring] in 'SurfaceSyntax'.
  -- RecordWildCards and NamedFieldPuns are always on so @C {..}@ and
  -- @C {f}@ parse; both lower through 'SurfaceRecords'.
  -- See Note [Record Syntax Desugaring] in 'SurfaceRecords'.
  let opts = initParserOpts
        (xopt_set (xopt_set (xopt_set df LambdaCase) RecordWildCards) NamedFieldPuns)
      buf = stringToStringBuffer src
      loc = mkRealSrcLoc (mkFastString fname) 1 1
  in case unP parseModule (initParserState opts buf loc) of
    POk _ m -> Right m
    PFailed _ -> Left "GHC.Parser.parseModule failed"

-- ------------------------------------------------------------ modules

-- | Extract a parsed 'HsModule' to 'SurfaceSyntax'. The fallback name
-- feeds headerless modules (@main@-style scripts); every headed module
-- keeps its REAL declared name.
extractGhcModule :: String
                 -> Located (H.HsModule H.GhcPs)
                 -> Either String Module
extractGhcModule fallback lmod = do
  let m = unLoc lmod
  modNameStr <- case H.hsmodName m of
    Nothing -> Right fallback
    Just lmn -> Right (moduleNameString (unLoc lmn))
  exports <- case H.hsmodExports m of
    Nothing -> Right Nothing
    Just lies -> do
      mes <- mapM (extractExport . unLoc) (unLoc lies)
      return (Just (concatMap maybeToList mes))
  imports <- mapM (extractImport . unLoc) (H.hsmodImports m)
  declss <- mapM (extractDecl . unLoc) (H.hsmodDecls m)
  -- See Note [Record Syntax Desugaring] in 'SurfaceRecords'.
  lowerRecords Module
    { modName = modNameStr
    , modExports = exports
    , modImports = imports
    , modDecls = concat declss
    }

-- ------------------------------------------------------------ names

-- | Occurrence text of a parsed binder. Only plain and qualified
-- source names occur in parsed (unrenamed) code; machine-generated
-- 'Exact' names and cross-module 'Orig' names are refused loudly.
rdrOcc :: H.LIdP H.GhcPs -> Either String Name
rdrOcc n = snd <$> rdrVar n

-- | Split a parsed variable into an optional qualifier and an
-- occurrence name, mirroring 'EVar'. 'LIdP' and 'LIdOccP' coincide on
-- 'GhcPs' (both reduce to 'RdrName'), so one helper covers binders,
-- variables, constructors, and type names alike.
rdrVar :: H.LIdP H.GhcPs -> Either String (Maybe ModName, Name)
rdrVar n = rdrNameVar (unLoc n)

-- | Split a bare parsed 'RdrName' (constructor patterns carry the
-- name without location wrapper).
rdrNameVar :: RdrName -> Either String (Maybe ModName, Name)
rdrNameVar n = case n of
  Unqual occ -> Right (Nothing, occNameString occ)
  Qual m occ -> Right (Just (moduleNameString m), occNameString occ)
  Orig _ _ -> Left "unsupported Orig name in parsed source"
  Exact _ -> Left "unsupported Exact (TH-generated) name in parsed source"

-- | Occurrence text of an import\/export wrapped name. All namespaces
-- ('IEName', 'IEData', 'IEType', 'IEPattern', 'IEDefault') collapse to
-- the occurrence, exactly like the toy parser's flat name space.
wrappedOcc :: H.LIEWrappedName H.GhcPs -> Either String Name
wrappedOcc lw = case unLoc lw of
  H.IEName _ n -> rdrOcc n
#if __GLASGOW_HASKELL__ >= 913
  H.IEData _ n -> rdrOcc n
#endif
  H.IEType _ n -> rdrOcc n
  H.IEPattern _ n -> rdrOcc n
#if __GLASGOW_HASKELL__ >= 912
  H.IEDefault _ n -> rdrOcc n
#endif

-- ------------------------------------------------------------ exports

-- | Extract one export item. Haddock groups and documentation are not
-- semantic declarations, so they are skipped (the parser drops them
-- with Haddock disabled anyway).
extractExport :: H.IE H.GhcPs -> Either String (Maybe ExportSpec)
extractExport ie = case ie of
#if __GLASGOW_HASKELL__ >= 910
  H.IEVar _ w _ -> fmap (Just . XVar) (wrappedOcc w)
  H.IEThingAbs _ w _ -> fmap (Just . XVar) (wrappedOcc w)
  H.IEThingAll _ w _ -> fmap (Just . (`XData` Nothing)) (wrappedOcc w)
  H.IEThingWith _ w H.NoIEWildcard subs _ -> do
    t <- wrappedOcc w
    cs <- mapM wrappedOcc subs
    return (Just (XData t (Just cs)))
  H.IEThingWith _ _ (H.IEWildcard _) _ _ ->
    Left "export wildcard `T(C, ..)` is outside the DeclSCC subset"
#else
  H.IEVar _ w -> fmap (Just . XVar) (wrappedOcc w)
  H.IEThingAbs _ w -> fmap (Just . XVar) (wrappedOcc w)
  H.IEThingAll _ w -> fmap (Just . (`XData` Nothing)) (wrappedOcc w)
  H.IEThingWith _ w H.NoIEWildcard subs -> do
    t <- wrappedOcc w
    cs <- mapM wrappedOcc subs
    return (Just (XData t (Just cs)))
  H.IEThingWith _ _ (H.IEWildcard _) _ ->
    Left "export wildcard `T(C, ..)` is outside the DeclSCC subset"
#endif
  H.IEModuleContents _ m -> Right (Just (XMod (moduleNameString (unLoc m))))
  H.IEGroup _ _ _ -> Right Nothing
  H.IEDoc _ _ -> Right Nothing
  H.IEDocNamed _ _ -> Right Nothing

-- ------------------------------------------------------------ imports

-- | Extract one import declaration. @{-# SOURCE #-}@ is accepted and
-- treated as an ordinary import: cyclic units never need @.hs-boot@.
extractImport :: H.ImportDecl H.GhcPs -> Either String ImportDecl
extractImport d = do
  let mname = moduleNameString (unLoc (H.ideclName d))
  src <- case H.ideclSource d of
    H.IsBoot -> Right True
    H.NotBoot -> Right False
#if __GLASGOW_HASKELL__ >= 913
  case H.ideclLevelSpec d of
    H.NotLevelled -> Right ()
    _ -> Left ("import of `" ++ mname
      ++ "`: Template Haskell level imports are outside the DeclSCC subset")
#endif
  let qual = case H.ideclQualified d of
        H.NotQualified -> False
        _ -> True
  alias <- case H.ideclAs d of
    Nothing -> Right Nothing
    Just a -> Right (Just (moduleNameString (unLoc a)))
  specs <- case H.ideclImportList d of
    Nothing -> Right Nothing
    Just (interp, lies) -> do
      ss <- mapM (extractImpSpec . unLoc) (unLoc lies)
      let hiding = case interp of
            H.Exactly -> False
            H.EverythingBut -> True
      return (Just (hiding, ss))
  return ImportDecl
    { impQualified = qual
    , impSource = src
    , impMod = mname
    , impAlias = alias
    , impHiding = maybe False fst specs
    , impSpecs = fmap snd specs
    }

-- | Extract one import-list item. A bare type name imports the type
-- only ('IData' with an empty list mirrors the toy parser); @T(..)@
-- imports every constructor; documentation items cannot occur here.
extractImpSpec :: H.IE H.GhcPs -> Either String ImpSpec
extractImpSpec ie = case ie of
#if __GLASGOW_HASKELL__ >= 910
  H.IEVar _ w _ -> IVar <$> wrappedOcc w
  H.IEThingAbs _ w _ -> (`IData` Just []) <$> wrappedOcc w
  H.IEThingAll _ w _ -> (`IData` Nothing) <$> wrappedOcc w
  H.IEThingWith _ w H.NoIEWildcard subs _ -> do
    t <- wrappedOcc w
    cs <- mapM wrappedOcc subs
    return (IData t (Just cs))
  H.IEThingWith _ _ (H.IEWildcard _) _ _ ->
    Left "import wildcard `T(C, ..)` is outside the DeclSCC subset"
#else
  H.IEVar _ w -> IVar <$> wrappedOcc w
  H.IEThingAbs _ w -> (`IData` Just []) <$> wrappedOcc w
  H.IEThingAll _ w -> (`IData` Nothing) <$> wrappedOcc w
  H.IEThingWith _ w H.NoIEWildcard subs -> do
    t <- wrappedOcc w
    cs <- mapM wrappedOcc subs
    return (IData t (Just cs))
  H.IEThingWith _ _ (H.IEWildcard _) _ ->
    Left "import wildcard `T(C, ..)` is outside the DeclSCC subset"
#endif
  H.IEModuleContents _ _ ->
    Left "module re-export is not a legal import-list item"
  H.IEGroup _ _ _ -> Left "unexpected documentation in import list"
  H.IEDoc _ _ -> Left "unexpected documentation in import list"
  H.IEDocNamed _ _ -> Left "unexpected documentation in import list"

-- ------------------------------------------------------------ declarations

-- | Extract one top-level declaration. Signatures fan out to one
-- 'DSig' per bound name; ignored forms (rewrite rules, fixity and
-- pragma signatures, standalone kind signatures, Haddock docs) carry
-- no DeclSCC meaning and vanish.
extractDecl :: H.HsDecl H.GhcPs -> Either String [Decl]
extractDecl d = case d of
  H.TyClD _ tc -> extractTyCl tc
  H.ValD _ b -> extractBind b
  H.SigD _ s -> extractSigTop s
  H.InstD _ inst -> extractInst inst
  H.DerivD _ _ ->
    Left "standalone deriving is outside the DeclSCC subset"
  H.SpliceD _ sp -> extractSpliceDecl sp
  H.ForD _ _ ->
    Left "foreign imports/exports are outside the DeclSCC subset"
  H.DefD _ _ ->
    Left "default declarations are outside the DeclSCC subset"
  H.RuleD _ _ -> Right []
  H.AnnD _ _ -> Right []
  H.WarningD _ _ -> Right []
  H.RoleAnnotD _ _ -> Right []
  H.KindSigD _ _ -> Right []
  H.DocD _ _ -> Right []

-- | Extract a type\/class declaration. Superclass contexts, fundeps,
-- associated types and defaults, data-type contexts, GADTs, and
-- record constructors are refused loudly: none of them fit the shared
-- surface vocabulary the downstream pipeline lowers. 'deriving'
-- clauses vanish (erased, exactly like the toy parser).
extractTyCl :: H.TyClDecl H.GhcPs -> Either String [Decl]
extractTyCl tc = case tc of
  H.SynDecl{ H.tcdLName = n, H.tcdTyVars = vs, H.tcdRhs = rhs } -> do
    name <- rdrOcc n
    params <- tyVarNames vs
    ty <- cvtType (unLoc rhs)
    return [DTypeSyn name params ty]
  H.DataDecl{ H.tcdLName = n, H.tcdTyVars = vs, H.tcdDataDefn = dd } -> do
    name <- rdrOcc n
    params <- tyVarNames vs
    extractData name params dd
  H.ClassDecl{ H.tcdLName = n, H.tcdTyVars = vs
             , H.tcdSigs = sigs, H.tcdMeths = meths
             , H.tcdCtxt = ctxt, H.tcdFDs = fds
             , H.tcdATs = ats, H.tcdATDefs = atdefs } -> do
    name <- rdrOcc n
    params <- tyVarNames vs
    case ctxt of
      Nothing -> Right ()
      Just _ -> Left ("class `" ++ name
        ++ "`: superclass contexts are outside the DeclSCC subset")
    case fds of
      [] -> Right ()
      _ -> Left ("class `" ++ name
        ++ "`: functional dependencies are outside the DeclSCC subset")
    case ats of
      [] -> Right ()
      _ -> Left ("class `" ++ name
        ++ "`: associated types are outside the DeclSCC subset")
    case atdefs of
      [] -> Right ()
      _ -> Left ("class `" ++ name
        ++ "`: associated type defaults are outside the DeclSCC subset")
    methods <- concat <$> mapM (extractClassSig . unLoc) sigs
#if __GLASGOW_HASKELL__ >= 913
    case meths of
      [] -> return [DClass name params methods]
      _ -> Left ("class `" ++ name
        ++ "`: default method implementations are outside the DeclSCC subset")
#else
    case H.isEmptyLHsBinds meths of
      True -> return [DClass name params methods]
      False -> Left ("class `" ++ name
        ++ "`: default method implementations are outside the DeclSCC subset")
#endif
  H.FamDecl _ _ ->
    Left "type/data families are outside the DeclSCC subset"

-- | Extract a @data@\/@newtype@ body. The newtype\/data split rides on
-- the constructor packet ('NewTypeCon' vs 'DataTypeCons'); newtypes
-- hold exactly one constructor with exactly one argument.
extractData :: Name -> [Name] -> H.HsDataDefn H.GhcPs -> Either String [Decl]
extractData name params dd = case dd of
  H.HsDataDefn{} -> do
    case H.dd_ctxt dd of
      Nothing -> Right ()
      Just _ -> Left ("data/newtype `" ++ name
        ++ "`: datatype contexts are outside the DeclSCC subset")
    -- 'deriving' clauses are erased, exactly like the toy parser's
    -- 'skipDerivingBody': stock strategies generate no surface
    -- declaration, and a use of a derived method fails loudly at
    -- resolution like any other unbound name.
    case H.dd_cons dd of
      H.NewTypeCon lc -> do
        (c, fields) <- cvtCon (unLoc lc)
        case conArgs c of
          [_] -> return (DNewtype name params c
            : [ recordFieldsDecl name (conName c) fields | not (null fields) ])
          _ -> Left ("newtype `" ++ name
            ++ "`: exactly one constructor argument is required")
      H.DataTypeCons _ lcs -> do
        cons <- mapM (cvtCon . unLoc) lcs
        return (DData name params (map fst cons)
          : [ recordFieldsDecl name (conName c) fs
            | (c, fs@(_ : _)) <- cons ])

-- | Extract one data constructor. Explicit foralls, existentials,
-- constructor contexts, and GADTs are refused loudly. A record
-- constructor also returns its field names, one per argument.
-- See Note [Record Syntax Desugaring] in 'SurfaceRecords'.
cvtCon :: H.ConDecl H.GhcPs -> Either String (ConDecl, [Name])
cvtCon cd = case cd of
  H.ConDeclH98{ H.con_name = n, H.con_forall = hasForall
               , H.con_ex_tvs = exs, H.con_mb_cxt = mbCtx
               , H.con_args = args } -> do
    name <- rdrOcc n
    case hasForall of
      False -> Right ()
      True -> Left ("constructor `" ++ name
        ++ "`: explicit foralls are outside the DeclSCC subset")
    case exs of
      [] -> Right ()
      _ -> Left ("constructor `" ++ name
        ++ "`: existentials are outside the DeclSCC subset")
    case mbCtx of
      Nothing -> Right ()
      Just _ -> Left ("constructor `" ++ name
        ++ "`: constructor contexts are outside the DeclSCC subset")
    (argTys, fieldNames) <- case args of
#if __GLASGOW_HASKELL__ >= 913
      H.PrefixCon fs -> do
        tys <- mapM (cvtType . unLoc . H.cdf_type) fs
        return (tys, [])
      H.InfixCon f1 f2 -> do
        tys <- mapM (cvtType . unLoc . H.cdf_type) [f1, f2]
        return (tys, [])
#else
      H.PrefixCon _ fs -> do
        tys <- mapM (cvtType . unLoc . H.hsScaledThing) fs
        return (tys, [])
      H.InfixCon f1 f2 -> do
        tys <- mapM (cvtType . unLoc . H.hsScaledThing) [f1, f2]
        return (tys, [])
#endif
      H.RecCon lfs -> do
        groups <- mapM (recDeclField . unLoc) (unLoc lfs)
        let flat = concat groups
        return (map snd flat, map fst flat)
    return (ConDecl { conName = name, conArgs = argTys }, fieldNames)
  H.ConDeclGADT{} ->
    Left "GADT syntax is outside the DeclSCC subset"

-- | One @f, g :: T@ group of a record constructor: a (name, type) pair
-- per field name.
#if __GLASGOW_HASKELL__ >= 913
recDeclField :: H.HsConDeclRecField H.GhcPs -> Either String [(Name, Ty)]
recDeclField fld = case fld of
  H.HsConDeclRecField{ H.cdrf_names = ns, H.cdrf_spec = spec } -> do
    ty <- cvtType (unLoc (H.cdf_type spec))
    mapM (\n -> (\f -> (f, ty)) <$> fieldName n) ns
#else
recDeclField :: H.ConDeclField H.GhcPs -> Either String [(Name, Ty)]
recDeclField fld = case fld of
  H.ConDeclField{ H.cd_fld_names = ns, H.cd_fld_type = ty } -> do
    t <- cvtType (unLoc ty)
    mapM (\n -> (\f -> (f, t)) <$> fieldName n) ns
#endif

-- | A record field label; qualified labels are outside the subset.
fieldName :: H.LFieldOcc H.GhcPs -> Either String Name
fieldName l = do
  (q, f) <- rdrVar (H.foLabel (unLoc l))
  case q of
    Nothing -> Right f
    Just _ -> Left "qualified record field names are outside the DeclSCC subset"

-- | One @f = v@ binding of a record update (a pun reads @f = f@).
#if __GLASGOW_HASKELL__ >= 913
updBind :: H.HsFieldBind (H.LFieldOcc H.GhcPs) (H.LHsExpr H.GhcPs)
        -> Either String (Name, Expr)
updBind b = do
  f <- fieldName (H.hfbLHS b)
  v <- if H.hfbPun b then Right (EVar Nothing f) else cvtExpr (unLoc (H.hfbRHS b))
  return (f, v)
#else
updBind :: H.HsFieldBind (H.LAmbiguousFieldOcc H.GhcPs) (H.LHsExpr H.GhcPs)
        -> Either String (Name, Expr)
updBind b = do
  f <- updFieldName (unLoc (H.hfbLHS b))
  v <- if H.hfbPun b then Right (EVar Nothing f) else cvtExpr (unLoc (H.hfbRHS b))
  return (f, v)

-- | A record-update field label. A qualified label is outside the subset,
-- exactly like 'fieldName'.
updFieldName :: H.AmbiguousFieldOcc H.GhcPs -> Either String Name
updFieldName occ = case occ of
  H.Unambiguous _ l -> noQual (unLoc l)
  H.Ambiguous _ l -> noQual (unLoc l)
  where
    noQual l = do
      (q, f) <- rdrNameVar l
      case q of
        Nothing -> Right f
        Just _ -> Left "qualified record field names are outside the DeclSCC subset"
#endif

-- | The bindings of a record construction or pattern, with the
-- trailing-@..@ flag. The parser fills a pun's value with a placeholder
-- name, so a pun is rebuilt from its field name (@f@ reads as @f = f@).
recordBinds :: (a -> Either String b) -> (Name -> b) -> H.HsRecFields H.GhcPs a
            -> Either String ([(Name, b)], Bool)
recordBinds conv pun rf = do
  bs <- mapM (one . unLoc) (H.rec_flds rf)
  return (bs, isJust (H.rec_dotdot rf))
  where
    one b = do
      f <- fieldName (H.hfbLHS b)
      v <- if H.hfbPun b then Right (pun f) else conv (H.hfbRHS b)
      return (f, v)

-- | Binder names of a quantified-type-variable telescope. Kind
-- annotations vanish (the surface pipeline is kind-agnostic),
-- exactly like the toy parser's bare-name parameters.
tyVarNames :: H.LHsQTyVars H.GhcPs -> Either String [Name]
tyVarNames tvs = case tvs of
  H.HsQTvs _ bs -> mapM (tyVarBndrName . unLoc) bs

-- | Name of one type-variable binder. Anonymous wildcards have no
-- surface form and are refused loudly.
tyVarBndrName :: H.HsTyVarBndr flag H.GhcPs -> Either String Name
#if __GLASGOW_HASKELL__ >= 912
tyVarBndrName b = case b of
  H.HsTvb _ _ var _ -> case var of
    H.HsBndrVar _ n -> rdrOcc n
    H.HsBndrWildCard _ ->
      Left "anonymous type-variable binders are outside the DeclSCC subset"
#else
tyVarBndrName b = case b of
  H.UserTyVar _ _ n -> rdrOcc n
  H.KindedTyVar _ _ n _ -> rdrOcc n
#endif

-- | Extract a top-level signature. One 'DSig' per bound name; fixity,
-- inline, specialize, minimal, and SCC signatures carry no DeclSCC
-- meaning and vanish; pattern-synonym signatures and COMPLETE pragmas
-- are refused.
extractSigTop :: H.Sig H.GhcPs -> Either String [Decl]
extractSigTop s = case s of
  H.TypeSig _ bndrs ty -> do
    t <- sigBody ty
    ns <- mapM rdrOcc bndrs
    return [DSig n t | n <- ns]
  H.PatSynSig _ _ _ ->
    Left "pattern synonym signatures are outside the DeclSCC subset"
  H.ClassOpSig _ _ _ _ ->
    Left "class operation signature outside a class declaration"
  H.FixSig _ _ -> Right []
  H.InlineSig _ _ _ -> Right []
  H.SpecSig _ _ _ _ -> Right []
#if __GLASGOW_HASKELL__ >= 913
  H.SpecSigE _ _ _ _ -> Right []
#endif
  H.SpecInstSig _ _ -> Right []
  H.MinimalSig _ _ -> Right []
  H.SCCFunSig _ _ _ -> Right []
  H.CompleteMatchSig _ _ _ ->
    Left "COMPLETE pragmas are outside the DeclSCC subset"

-- | Extract the method signatures of a class declaration. Only
-- class-operation signatures declare methods; 'MINIMAL' pragmas and
-- fixity declarations vanish.
extractClassSig :: H.Sig H.GhcPs -> Either String [(Name, Ty)]
extractClassSig s = case s of
  H.ClassOpSig _ _ bndrs ty -> do
    t <- sigTypeBody (unLoc ty)
    ns <- mapM rdrOcc bndrs
    return [(n, t) | n <- ns]
  H.MinimalSig _ _ -> Right []
  H.FixSig _ _ -> Right []
  H.InlineSig _ _ _ -> Right []
  H.SpecSig _ _ _ _ -> Right []
  _ -> Left "only method type signatures are supported in class declarations"

-- | Body of a wildcard-wrapped signature type. Implicit binders vanish
-- (Hindley-Milner generalisation recovers them downstream), exactly
-- like the toy parser's bare signatures.
sigBody :: H.LHsSigWcType H.GhcPs -> Either String Ty
sigBody wc = case wc of
  H.HsWC _ st -> sigTypeBody (unLoc st)

-- | Body of a signature type, dropping its implicit binders.
sigTypeBody :: H.HsSigType H.GhcPs -> Either String Ty
sigTypeBody st = case st of
  H.HsSig _ _ body -> cvtType (unLoc body)

-- | Extract a top-level instance declaration. Family instances and
-- instance signatures are refused loudly; the head must be a class
-- applied to types, mirroring 'DInst'.
extractInst :: H.InstDecl H.GhcPs -> Either String [Decl]
extractInst inst = case inst of
  H.ClsInstD _ ci -> extractClsInst ci
  H.DataFamInstD{} ->
    Left "data family instances are outside the DeclSCC subset"
  H.TyFamInstD{} ->
    Left "type family instances are outside the DeclSCC subset"

-- | Extract one class instance. The head comes from the signature
-- type (implicit binders dropped); only plain function bindings carry
-- method implementations.
extractClsInst :: H.ClsInstDecl H.GhcPs -> Either String [Decl]
extractClsInst ci = case ci of
  H.ClsInstDecl{ H.cid_poly_ty = ht, H.cid_binds = binds
               , H.cid_sigs = sigs, H.cid_tyfam_insts = tfis
               , H.cid_datafam_insts = dfis } -> do
    fullHead <- sigTypeBody (unLoc ht)
    cls <- case typeHead fullHead of
      Just c -> Right c
      Nothing -> Left "instance head must be a class applied to types"
    -- The surface 'DInst' head carries only the class argument
    -- ('Int' for @instance EqC Int@, mirroring the toy parser's
    -- 'parseAppTy'), never the class constructor itself.
    headTy <- case fullHead of
      TApp _ a -> Right a
      _ -> Left ("instance of `" ++ cls
        ++ "`: head must be the class applied to a type")
    case sigs of
      [] -> Right ()
      _ -> Left ("instance of `" ++ cls
        ++ "`: instance signatures are outside the DeclSCC subset")
    case tfis of
      [] -> Right ()
      _ -> Left ("instance of `" ++ cls
        ++ "`: type family instances are outside the DeclSCC subset")
    case dfis of
      [] -> Right ()
      _ -> Left ("instance of `" ++ cls
        ++ "`: data family instances are outside the DeclSCC subset")
#if __GLASGOW_HASKELL__ >= 913
    meths <- mapM (instMethod . unLoc) binds
#else
    meths <- mapM (instMethod . unLoc) (bagToList binds)
#endif
    return [DInst cls headTy meths]

-- | Class name at the head of an applied type spine.
typeHead :: Ty -> Maybe Name
typeHead ty = case ty of
  TCon c -> Just c
  TApp f _ -> typeHead f
  _ -> Nothing

-- | Extract one instance method. Only plain function bindings carry
-- implementations; pattern bindings are refused.
instMethod :: H.HsBindLR H.GhcPs H.GhcPs
           -> Either String (Name, [([Pat], Expr)])
instMethod b = case b of
  H.FunBind{ H.fun_id = n, H.fun_matches = mg } -> do
    name <- rdrOcc n
    cls <- matchClauses mg
    return (name, cls)
  H.PatBind{} ->
    Left "pattern bindings in instances are outside the DeclSCC subset"
  _ -> Left "only function bindings are supported in instances"

-- | Extract a declaration splice @$(name)@: the target must be a
-- plain unqualified variable, mirroring 'DSplice'.
extractSpliceDecl :: H.SpliceDecl H.GhcPs -> Either String [Decl]
extractSpliceDecl sp = case sp of
  H.SpliceDecl _ u _ -> do
    n <- spliceTarget (unLoc u)
    return [DSplice n]

-- | Target of a @$(name)@ splice, declaration or expression.
spliceTarget :: H.HsUntypedSplice H.GhcPs -> Either String Name
spliceTarget u = case u of
  H.HsUntypedSpliceExpr _ e -> case unLoc e of
    H.HsVar _ n -> do
      (mq, name) <- rdrVar n
      case mq of
        Nothing -> Right name
        Just _ -> Left "qualified splices are outside the DeclSCC subset"
    _ -> Left "only simple $(name) splices are supported"
  H.HsQuasiQuote{} ->
    Left "quasi-quotes are outside the DeclSCC subset"

-- ------------------------------------------------------------ bindings

-- | Extract a top-level value binding. A 'FunBind' becomes one 'DVal'
-- with all its clauses; anything else is refused loudly (pattern
-- synonyms and top-level pattern bindings have no 'DVal' form).
extractBind :: H.HsBindLR H.GhcPs H.GhcPs -> Either String [Decl]
extractBind b = case b of
  H.FunBind{ H.fun_id = n, H.fun_matches = mg } -> do
    name <- rdrOcc n
    cls <- matchClauses mg
    return [DVal name cls]
  H.PatBind{} ->
    Left "top-level pattern bindings are outside the DeclSCC subset"
  H.VarBind{} ->
    Left "unexpected VarBind in parsed source"
  H.PatSynBind{} ->
    Left "pattern synonyms are outside the DeclSCC subset"

-- | Clauses of a match group. Each match carries its own @where@
-- clause, nested into its right-hand side before the clause joins
-- the 'DVal' (or instance method, or local binding).
matchClauses :: H.MatchGroup H.GhcPs (H.LHsExpr H.GhcPs)
             -> Either String [([Pat], Expr)]
matchClauses mg = case mg of
  H.MG{ H.mg_alts = alts } -> mapM (matchClause . unLoc) (unLoc alts)

-- | One clause: patterns plus the @where@-nested right-hand side.
matchClause :: H.Match H.GhcPs (H.LHsExpr H.GhcPs)
            -> Either String ([Pat], Expr)
matchClause m = case m of
  H.Match{ H.m_pats = pats, H.m_grhss = g } -> do
#if __GLASGOW_HASKELL__ >= 912
    ps <- mapM (cvtPat . unLoc) (unLoc pats)
#else
    ps <- mapM (cvtPat . unLoc) pats
#endif
    e <- grhssBody g
    return (ps, e)

-- | Right-hand side of an equation group: one unguarded equation, or
-- boolean or pattern guards ending in @otherwise@ (See Note [Boolean
-- Guard Desugaring] and See Note [Pattern Guard Desugaring] in
-- 'SurfaceSyntax'). The @where@ clause nests as one recursive 'ELet' group around the whole guard chain, exactly like
-- 'HsLet'.
grhssBody :: H.GRHSs H.GhcPs (H.LHsExpr H.GhcPs) -> Either String Expr
grhssBody g = case g of
  H.GRHSs{ H.grhssGRHSs = alts, H.grhssLocalBinds = lbs } ->
#if __GLASGOW_HASKELL__ >= 913
    case NE.toList alts of
#else
    case alts of
#endif
      [] -> Left "empty right-hand side"
      [lgrhs] | H.GRHS _ [] rhs <- unLoc lgrhs -> do
        body <- cvtExpr (unLoc rhs)
        nestWhere lbs body
      lgrhss -> do
        pairs <- mapM (guardAlt . unLoc) lgrhss
        body <- guardedRhs pairs
        nestWhere lbs body

-- | One @| guard = rhs@ alternative: exactly one boolean qualifier.
guardAlt :: H.GRHS H.GhcPs (H.LHsExpr H.GhcPs) -> Either String (Guard, Expr)
guardAlt (H.GRHS _ guards rhs) = case guards of
  [lstmt] -> case unLoc lstmt of
    H.BodyStmt _ cond _ _ ->
      (,) <$> (GBool <$> cvtExpr (unLoc cond)) <*> cvtExpr (unLoc rhs)
    H.BindStmt _ pat scrut ->
      (,) <$> (GPat <$> cvtPat (unLoc pat) <*> cvtExpr (unLoc scrut))
          <*> cvtExpr (unLoc rhs)
    _ -> Left "let guards are outside the DeclSCC subset"
  [] -> Left "multiple equations on one left-hand side are outside the DeclSCC subset"
  _ -> Left "multi-qualifier guards are outside the DeclSCC subset"

-- | Nest a @where@ clause as one recursive 'ELet' group. Local type
-- signatures vanish (cut-points are top-level only); local pattern
-- bindings and implicit parameters are refused loudly.
nestWhere :: H.HsLocalBinds H.GhcPs -> Expr -> Either String Expr
nestWhere lbs body = case lbs of
  H.EmptyLocalBinds _ -> Right body
  H.HsValBinds _ vb -> case vb of
    H.ValBinds _ binds _ -> do
      prs <- concat <$> mapM (localBind . unLoc) binds
      case prs of
        [] -> Right body
        _ -> Right (ELet prs body)
    H.XValBindsLR _ -> Left "unsupported GHC value-bindings extension"
  H.HsIPBinds _ _ ->
    Left "implicit parameters are outside the DeclSCC subset"

-- | One local binding to @where@\/@let@ pairs. Multi-clause local
-- functions lower through 'lowerClauses', exactly like top-level
-- clauses do downstream.
localBind :: H.HsBindLR H.GhcPs H.GhcPs -> Either String [(Name, Expr)]
localBind b = case b of
  H.FunBind{ H.fun_id = n, H.fun_matches = mg } -> do
    name <- rdrOcc n
    cls <- matchClauses mg
    case cls of
      [] -> Left "empty match group in local binding"
      -- Empty clause lists fail closed in 'lowerClauses'.
      _ -> do
        lowered <- lowerClauses cls
        -- A variable binding (no arguments) is its right-hand side, as
        -- the toy parser builds it, not a zero-argument lambda.
        return [(name, case lowered of
                         ELam [] body -> body
                         other -> other)]
  H.PatBind{} ->
    Left "pattern bindings in where/let are outside the DeclSCC subset"
  _ -> Left "only function bindings are supported in where/let"

-- ------------------------------------------------------------ expressions

-- | Extract a surface expression. Pattern lambdas and @case@-lambdas
-- desugar through 'ECase' over a fresh binder (chosen apart from
-- every free variable, mirroring 'lowerClauses'); list literals
-- desugar through the wired-in @(:)@\/@[]@ constructors; type
-- ascriptions, ticks, pragmas, and type applications vanish.
cvtExpr :: H.HsExpr H.GhcPs -> Either String Expr
cvtExpr e = case e of
  H.HsVar _ n -> do
    (mq, name) <- rdrVar n
    return (EVar mq name)
  H.HsApp _ f x -> EApp <$> cvtExpr (unLoc f) <*> cvtExpr (unLoc x)
#if __GLASGOW_HASKELL__ >= 910
  H.HsAppType _ f _ -> cvtExpr (unLoc f)
#else
  H.HsAppType _ f _ _ -> cvtExpr (unLoc f)
#endif
  H.OpApp _ l o r -> do
    op <- case unLoc o of
      H.HsVar _ n -> do
        (_, name) <- rdrVar n
        return name
      _ -> Left "only variable operators are supported in infix applications"
    EInfix op <$> cvtExpr (unLoc l) <*> cvtExpr (unLoc r)
  H.NegApp _ _ _ ->
    Left "negation is outside the DeclSCC subset"
#if __GLASGOW_HASKELL__ >= 910
  H.HsPar _ x -> cvtExpr (unLoc x)
#else
  H.HsPar _ _ x _ -> cvtExpr (unLoc x)
#endif
  H.HsLit _ l -> ELit <$> cvtLit l
  H.HsOverLit _ lit -> ELit <$> cvtOverLit (H.ol_val lit)
#if __GLASGOW_HASKELL__ >= 910
  H.HsLam _ H.LamSingle mg -> lamToExpr mg
  -- See Note [LambdaCase Desugaring] in 'SurfaceSyntax'.
  H.HsLam _ H.LamCase mg -> matchClauses mg >>= lowerLamCase
  H.HsLam _ H.LamCases mg -> matchClauses mg >>= lowerLamCase
  H.HsLet _ binds body -> case binds of
#else
  H.HsLam _ mg -> lamToExpr mg
  -- See Note [LambdaCase Desugaring] in 'SurfaceSyntax'.
  H.HsLamCase _ H.LamCase mg -> matchClauses mg >>= lowerLamCase
  H.HsLamCase _ H.LamCases mg -> matchClauses mg >>= lowerLamCase
  H.HsLet _ _ binds _ body -> case binds of
#endif
    H.HsValBinds _ (H.ValBinds _ bnds _) -> do
      prs <- concat <$> mapM (localBind . unLoc) bnds
      rhs <- cvtExpr (unLoc body)
      case prs of
        [] -> Right rhs
        _ -> Right (ELet prs rhs)
    _ -> Left "implicit parameters in let are outside the DeclSCC subset"
  H.HsCase _ scrut mg -> do
    s <- cvtExpr (unLoc scrut)
    alts <- caseAlts mg
    lowerViewCase s alts
  H.HsIf _ c t f ->
    EIf <$> cvtExpr (unLoc c) <*> cvtExpr (unLoc t) <*> cvtExpr (unLoc f)
  -- See Note [MultiWayIf Desugaring] in 'SurfaceSyntax'.
  H.HsMultiIf _ alts -> do
#if __GLASGOW_HASKELL__ >= 913
    pairs <- mapM (guardAlt . unLoc) (NE.toList alts)
#else
    pairs <- mapM (guardAlt . unLoc) alts
#endif
    guardedRhs pairs
  -- See Note [List Comprehension and Arithmetic Sequence Desugaring]
  -- in 'SurfaceSyntax'.
  H.HsDo _ H.ListComp (L _ stmts) -> listCompStmts stmts
  H.HsDo{} -> Left "do-notation is outside the DeclSCC subset"
  H.ExplicitList _ xs -> do
    es <- mapM (cvtExpr . unLoc) xs
    return (foldr (EInfix ":") (EVar Nothing "[]") es)
  H.ExplicitTuple{} ->
    Left "tuples are outside the DeclSCC subset"
  H.ExplicitSum{} ->
    Left "unboxed sums are outside the DeclSCC subset"
  H.HsUntypedSplice _ u -> exprSplice u
  H.HsTypedSplice _ _ ->
    Left "typed splices are outside the DeclSCC subset"
  H.HsTypedBracket _ _ ->
    Left "Template Haskell brackets are outside the DeclSCC subset"
  H.HsUntypedBracket _ _ ->
    Left "Template Haskell brackets are outside the DeclSCC subset"
  -- See Note [Record Syntax Desugaring] in 'SurfaceRecords'.
  H.RecordCon{ H.rcon_con = c, H.rcon_flds = flds } -> do
    (q, occ) <- rdrNameVar (unLoc c)
    case q of
      Nothing -> Right ()
      Just _ -> Left "qualified record constructors are outside the DeclSCC subset"
    (binds, wild) <- recordBinds (cvtExpr . unLoc) (EVar Nothing) flds
    return (recordConExpr occ binds wild)
  H.RecordUpd{ H.rupd_expr = r, H.rupd_flds = upd } -> case upd of
    H.RegularRecUpdFields{ H.recUpdFields = fs } -> do
      r' <- cvtExpr (unLoc r)
      binds <- mapM (updBind . unLoc) fs
      case binds of
        [] -> Left "empty record update"
        _ -> return (recordUpdExpr r' binds)
    H.OverloadedRecUpdFields{} ->
      Left "OverloadedRecordUpdate field paths are outside the DeclSCC subset"

  H.HsGetField{} ->
    Left "field selectors are outside the DeclSCC subset"
  H.HsProjection{} ->
    Left "field projections are outside the DeclSCC subset"
#if __GLASGOW_HASKELL__ < 912
  H.HsRecSel _ _ ->
    Left "record selectors are outside the DeclSCC subset"
#endif
  H.ExprWithTySig _ x _ -> cvtExpr (unLoc x)
  H.HsPragE _ _ x -> cvtExpr (unLoc x)
#if __GLASGOW_HASKELL__ >= 913
  H.HsHole _ ->
    Left "typed holes are outside the DeclSCC subset"
#else
  H.HsUnboundVar _ _ ->
    Left "holes and out-of-scope variables are outside the DeclSCC subset"
#endif
  H.HsProc{} -> Left "arrows are outside the DeclSCC subset"
  H.HsStatic _ _ ->
    Left "static pointers are outside the DeclSCC subset"
#if __GLASGOW_HASKELL__ >= 910
  H.HsEmbTy _ _ -> Left "embedded types are outside the DeclSCC subset"
#endif
#if __GLASGOW_HASKELL__ >= 912
  H.HsForAll _ _ _ ->
    Left "explicit foralls in expressions are outside the DeclSCC subset"
  H.HsQual _ _ _ ->
    Left "qualified constraints in expressions are outside the DeclSCC subset"
  H.HsFunArr _ _ _ _ ->
    Left "function arrows in expressions are outside the DeclSCC subset"
#endif
  H.HsIPVar _ _ ->
    Left "implicit parameters are outside the DeclSCC subset"
#if __GLASGOW_HASKELL__ >= 912
  H.HsOverLabel _ _ ->
    Left "overloaded labels are outside the DeclSCC subset"
#else
  H.HsOverLabel _ _ _ ->
    Left "overloaded labels are outside the DeclSCC subset"
#endif
  H.SectionL{} -> Left "operator sections are outside the DeclSCC subset"
  H.SectionR{} -> Left "operator sections are outside the DeclSCC subset"
  H.ArithSeq _ _ sq -> case sq of
    H.FromTo a b -> join (lowerEnumFromTo <$> cvtExpr (unLoc a) <*> cvtExpr (unLoc b))
    H.FromThenTo a b c -> join
      (lowerEnumFromThenTo <$> cvtExpr (unLoc a) <*> cvtExpr (unLoc b)
        <*> cvtExpr (unLoc c))
    H.From{} -> Left "open-ended arithmetic sequences are outside the DeclSCC subset"
    H.FromThen{} -> Left "open-ended arithmetic sequences are outside the DeclSCC subset"

-- | A list comprehension body: qualifiers followed by the result
-- expression (the final 'H.LastStmt'). Parallel and transform
-- comprehensions are refused.
listCompStmts :: [H.ExprLStmt H.GhcPs] -> Either String Expr
listCompStmts stmts = case reverse stmts of
  L _ (H.LastStmt _ body _ _) : revQs -> do
    e <- cvtExpr (unLoc body)
    qs <- mapM (qual . unLoc) (reverse revQs)
    lowerListComp e qs
  _ -> Left "list comprehension without a result expression"
  where
    qual st = case st of
      H.BindStmt _ pat src -> QGen <$> cvtPat (unLoc pat) <*> cvtExpr (unLoc src)
      H.BodyStmt _ cond _ _ -> QGuard <$> cvtExpr (unLoc cond)
      H.LetStmt _ binds -> case binds of
        H.HsValBinds _ (H.ValBinds _ bnds _) ->
          QLet . concat <$> mapM (localBind . unLoc) bnds
        _ -> Left "unsupported let qualifier in a list comprehension"
      _ -> Left "parallel and transform comprehensions are outside the DeclSCC subset"

-- | Lambda to surface. A single match over only variable\/wildcard
-- patterns is a direct 'ELam' (wildcards take fresh binders, chosen
-- apart from every free variable, mirroring 'lowerClauses'); anything
-- else desugars through 'ECase' over a fresh scrutinee binder.
lamToExpr :: H.MatchGroup H.GhcPs (H.LHsExpr H.GhcPs) -> Either String Expr
lamToExpr mg = do
  cls <- matchClauses mg
  case cls of
    [(ps, body)] | all isVarWild ps -> do
      let usedSet = Set.fromList [n | (_, n) <- exprFreeVars body]
          cands = ["lamWild" ++ show i | i <- [1 :: Int ..]]
          fresh = filter (`Set.notMember` usedSet) cands
      binders <- mapM pickBinder (zip ps fresh)
      return (ELam binders body)
    _ -> case cls of
      [] -> Left "empty lambda"
      (_, body0) : _ -> do
        v <- freshLamBinder body0
        alts <- mapM singlePat cls
        ELam [v] <$> lowerViewCase (EVar Nothing v) alts
  where
    isVarWild PWild = True
    isVarWild (PVar _) = True
    isVarWild _ = False
    pickBinder (PVar v, _) = Right v
    pickBinder (PWild, f) = Right f
    pickBinder _ = Left "lamToExpr: non-variable pattern"
    singlePat ([p], body) = Right (p, body)
    singlePat _ =
      Left "multi-pattern lambda alternatives are outside the DeclSCC subset"

-- | Fresh lambda binder apart from every free variable of the body.
-- See Note [B3 Fresh Binder Perf].
--
-- Note [B3 Fresh Binder Perf]
-- The fresh-binder search filtered an infinite candidate list with a
-- per-candidate linear 'notElem' scan over the body's used names
-- (O(candidates x used)). The used names now form one strict 'Set',
-- so each candidate probe costs O(log U); the first fresh candidate
-- is unchanged, so lowered binders are byte-identical.
freshLamBinder :: Expr -> Either String Name
freshLamBinder body =
  let usedSet = Set.fromList [n | (_, n) <- exprFreeVars body]
      cands = ["lamArg" ++ show i | i <- [1 :: Int ..]]
  in case filter (`Set.notMember` usedSet) cands of
    (v : _) -> Right v
    [] -> Left "exhausted lambda binder names"

-- | Alternatives of a @case@: exactly one pattern per alternative.
caseAlts :: H.MatchGroup H.GhcPs (H.LHsExpr H.GhcPs)
         -> Either String [(Pat, Expr)]
caseAlts mg = do
  cls <- matchClauses mg
  mapM toAlt cls
  where
    toAlt ([p], body) = Right (p, body)
    toAlt _ = Left "case alternatives take exactly one pattern"

-- | Expression splice @$(name)@: the target must be a plain
-- unqualified variable, mirroring 'ESplice'.
exprSplice :: H.HsUntypedSplice H.GhcPs -> Either String Expr
exprSplice u = ESplice <$> spliceTarget u

-- ------------------------------------------------------------ patterns

-- | Extract a surface pattern. Constructor, literal, boolean, and
-- list patterns are supported (lists desugar through the wired-in
-- @(:)@\/@[]@ constructors); lazy, strict, or-, n+k,
-- tuple, sum, and type patterns are refused loudly. A view
-- pattern @(f -> p)@ keeps its function ('PView'). An as-pattern @x\@p@ keeps its binder ('PAs').
cvtPat :: H.Pat H.GhcPs -> Either String Pat
cvtPat p = case p of
  H.VarPat _ n -> PVar <$> rdrOcc n
  H.WildPat _ -> Right PWild
  H.LitPat _ lit -> litPat lit
  H.NPat _ ol _ _ -> nPatOver (unLoc ol)
#if __GLASGOW_HASKELL__ >= 910
  H.ParPat _ p' -> cvtPat (unLoc p')
#else
  H.ParPat _ _ p' _ -> cvtPat (unLoc p')
#endif
  H.ConPat{ H.pat_con = c, H.pat_args = details } -> do
    (_, occ) <- rdrNameVar (unLoc c)
    case details of
#if __GLASGOW_HASKELL__ >= 913
      H.PrefixCon ps -> PCon occ <$> mapM (cvtPat . unLoc) ps
#else
      H.PrefixCon tyargs ps -> case tyargs of
        [] -> PCon occ <$> mapM (cvtPat . unLoc) ps
        _ -> Left "type applications in patterns are outside the DeclSCC subset"
#endif
      H.InfixCon l r -> PCon occ <$> mapM (cvtPat . unLoc) [l, r]
      -- See Note [Record Syntax Desugaring] in 'SurfaceRecords'.
      H.RecCon rf -> do
        (binds, wild) <- recordBinds (cvtPat . unLoc) PVar rf
        return (recordPat occ binds wild)
  H.ListPat _ ps -> do
    qs <- mapM (cvtPat . unLoc) ps
    return (foldr (\h t -> PCon ":" [h, t]) (PCon "[]" []) qs)
  H.TuplePat{} -> Left "tuple patterns are outside the DeclSCC subset"
  H.SumPat{} -> Left "sum patterns are outside the DeclSCC subset"
#if __GLASGOW_HASKELL__ >= 910
  H.AsPat _ n p' -> PAs <$> rdrOcc n <*> cvtPat (unLoc p')
#else
  H.AsPat _ n _ p' -> PAs <$> rdrOcc n <*> cvtPat (unLoc p')
#endif
  H.LazyPat _ _ ->
    Left "lazy patterns are outside the DeclSCC subset"
  H.BangPat _ _ ->
    Left "strict patterns are outside the DeclSCC subset"
#if __GLASGOW_HASKELL__ >= 912
  H.OrPat _ _ ->
    Left "or-patterns are outside the DeclSCC subset"
#endif
  H.NPlusKPat{} ->
    Left "n+k patterns are outside the DeclSCC subset"
  -- See Note [View Pattern Desugaring] in 'SurfaceSyntax'.
  H.ViewPat _ f p' -> PView <$> cvtExpr (unLoc f) <*> cvtPat (unLoc p')
  H.SigPat _ p' _ -> cvtPat (unLoc p')
  H.SplicePat _ _ ->
    Left "splice patterns are outside the DeclSCC subset"
#if __GLASGOW_HASKELL__ >= 910
  H.EmbTyPat _ _ ->
    Left "type patterns are outside the DeclSCC subset"
  H.InvisPat _ _ ->
    Left "invisible patterns are outside the DeclSCC subset"
#endif

-- | Literal pattern: integers and characters only (@True@\/@False@
-- arrive as constructor patterns).
litPat :: H.HsLit H.GhcPs -> Either String Pat
litPat lit = case lit of
  H.HsInt _ il -> Right (PLit (Src.il_value il))
  H.HsChar _ c -> Right (PLit (toInteger (fromEnum c)))
  _ -> Left "only integer and character literal patterns are supported"

-- | Overloaded literal pattern: integral only.
nPatOver :: H.HsOverLit H.GhcPs -> Either String Pat
nPatOver ol = case ol of
  H.OverLit _ v -> nPat v

-- | Overloaded literal value: integral only.
nPat :: H.OverLitVal -> Either String Pat
nPat v = case v of
  H.HsIntegral il -> Right (PLit (Src.il_value il))
  _ -> Left "only integral overloaded literal patterns are supported"

-- ------------------------------------------------------------ types

-- | Extract a surface type. Type constructors and variables split on
-- capitalization, mirroring the toy parser's lexical classes; kinds
-- are erased, and contexts, tuples, sums, literals, and wildcards are
-- refused loudly.
cvtType :: H.HsType H.GhcPs -> Either String Ty
cvtType t = case t of
  H.HsTyVar _ _ n -> do
    occ <- rdrOcc n
    return (if isConOcc occ then TCon occ else TVar occ)
  H.HsAppTy _ f x -> TApp <$> cvtType (unLoc f) <*> cvtType (unLoc x)
  H.HsFunTy _ _ a b -> TFun <$> cvtType (unLoc a) <*> cvtType (unLoc b)
  H.HsListTy _ x -> TList <$> cvtType (unLoc x)
  H.HsTupleTy _ _ _ ->
    Left "tuples are outside the DeclSCC subset"
  H.HsSumTy _ _ ->
    Left "sums are outside the DeclSCC subset"
  H.HsOpTy _ _ a op b -> do
    (_, occ) <- rdrVar op
    l <- cvtType (unLoc a)
    r <- cvtType (unLoc b)
    return (TApp (TApp (TCon occ) l) r)
  H.HsParTy _ x -> cvtType (unLoc x)
  H.HsKindSig _ x _ -> cvtType (unLoc x)
  H.HsForAllTy{ H.hst_tele = tele, H.hst_body = body } -> do
    vs <- teleNames tele
    TForall vs <$> cvtType (unLoc body)
  H.HsQualTy{ H.hst_ctxt = ctx, H.hst_body = body } -> case unLoc ctx of
    [] -> cvtType (unLoc body)
    _ -> Left "type-class contexts are outside the DeclSCC subset"
  H.HsTyLit _ _ -> Left "type-level literals are outside the DeclSCC subset"
#if __GLASGOW_HASKELL__ >= 910
  H.HsAppKindTy _ x _ -> cvtType (unLoc x)
#else
  H.HsAppKindTy _ x _ _ -> cvtType (unLoc x)
#endif
#if __GLASGOW_HASKELL__ < 913
  H.HsBangTy _ _ ty -> cvtType (unLoc ty)
#endif
  H.HsWildCardTy _ ->
    Left "type wildcards are outside the DeclSCC subset"
  H.HsSpliceTy _ _ ->
    Left "type splices are outside the DeclSCC subset"
  H.HsStarTy _ _ ->
    Left "kind `Type`/`Constraint` as a type is outside the DeclSCC subset"
  H.HsIParamTy _ _ _ ->
    Left "implicit parameters are outside the DeclSCC subset"
#if __GLASGOW_HASKELL__ < 913
  H.HsRecTy _ _ ->
    Left "record types are outside the DeclSCC subset"
#endif
  H.HsExplicitListTy _ _ _ ->
    Left "promoted lists are outside the DeclSCC subset"
#if __GLASGOW_HASKELL__ >= 912
  H.HsExplicitTupleTy _ _ _ ->
    Left "promoted tuples are outside the DeclSCC subset"
#else
  H.HsExplicitTupleTy _ _ ->
    Left "promoted tuples are outside the DeclSCC subset"
#endif
  H.HsDocTy _ x _ -> cvtType (unLoc x)
  H.XHsType _ -> Left "unsupported GHC type extension"

-- | Uppercase-headed occurrences are constructors\/types.
isConOcc :: Name -> Bool
isConOcc (c : _) = isUpper c || c == ':' || c == '['
isConOcc [] = False

-- | Binder names of a @forall@ telescope. Visibility flags and kind
-- annotations vanish (the surface 'TForall' is always explicit and
-- the pipeline is kind-agnostic).
teleNames :: H.HsForAllTelescope H.GhcPs -> Either String [Name]
teleNames t = case t of
  H.HsForAllVis _ bs -> mapM (tyVarBndrName . unLoc) bs
  H.HsForAllInvis _ bs -> mapM (tyVarBndrName . unLoc) bs

-- ------------------------------------------------------------ literals

-- | Extract a surface literal. Unboxed, floating-point, and
-- bytestring literals are refused loudly; overloaded strings
-- collapse to 'LString' exactly like plain string literals.
cvtLit :: H.HsLit H.GhcPs -> Either String Lit
cvtLit lit = case lit of
  H.HsChar _ c -> Right (LChar c)
  H.HsString _ s -> Right (LString (unpackFS s))
#if __GLASGOW_HASKELL__ >= 912
  H.HsMultilineString _ s -> Right (LString (unpackFS s))
#endif
  H.HsInt _ il -> Right (LInt (Src.il_value il))
  _ -> Left "only char, string, and integer literals are supported"

-- | Overloaded literal value: integral and string only.
cvtOverLit :: H.OverLitVal -> Either String Lit
cvtOverLit v = case v of
  H.HsIntegral il -> Right (LInt (Src.il_value il))
  H.HsIsString _ s -> Right (LString (unpackFS s))
  _ -> Left "only integral and string overloaded literals are supported"
