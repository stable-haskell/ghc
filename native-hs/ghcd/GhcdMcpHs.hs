-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE CPP #-}
{-# LANGUAGE GHC2021 #-}
-- | Real-GHC 9.14 @.hs@ workspace loading for @ghcd --mcp@.
--
-- Alongside the synthetic @.ws@ fixtures, @ghcd --mcp@ loads REAL
-- Haskell source files through the real GHC 9.14 parser
-- ('GHC.Parser.parseModule' over 'GHC.Data.StringBuffer', driven by
-- 'GHC.Driver.Config.Parser.initParserOpts'), extracts declarations
-- with 'GhcParserExtractor.extractGhcModule', and lowers them to the
-- miniature 'GhcdMcpCore' checking language so every tool
-- (@speculate_patch@, @get_decl_slice@, @inspect_holes@, @fill_hole@,
-- @audit_perf_facts@, @check_equiv@) runs unchanged over real code.
module GhcdMcpHs
  ( HsLoadError (..)
  , renderHsLoadError
  , HsWorkspace (..)
  , HsDeclView (..)
  , loadHsWorkspace
  , hsReparseFile
  , hsHoleSpanAt
  , hsHoleInfoAt
  , hsSpliceLines
  , renderHsExpr
  , hsSccGroups
  , diagnoseHsText
  , sentinelPrefix
  , lowerDeclClauses
  ) where

import Control.Exception (SomeException, try)
import Data.List (intercalate, isInfixOf, sort, sortOn)
import Data.Maybe (mapMaybe)
#if __GLASGOW_HASKELL__ >= 913
import qualified Data.List.NonEmpty as NE
#endif
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import qualified Data.Sequence as Seq
import qualified Data.Set as Set
import qualified GHC
import GHC.Data.Bag (bagToList)
import GHC.Data.FastString (mkFastString, unpackFS)
import GHC.Data.StringBuffer (stringToStringBuffer)
import GHC.Driver.Config.Parser (initParserOpts)
import GHC.Driver.Session (DynFlags, xopt_set)
import GHC.Parser (parseModule)
import GHC.LanguageExtensions (Extension (LambdaCase))
#if __GLASGOW_HASKELL__ >= 913
import GHC.Parser.Annotation (getHasLoc)
#endif
import GHC.Parser.Lexer
import qualified GHC.Types.Error as GErr
import GHC.Types.Name.Occurrence (occNameString)
import GHC.Types.Name.Reader (RdrName (..))
import GHC.Types.SrcLoc
import GHC.Utils.Outputable
import qualified GHC.Hs as H
import GHC.Parser.Errors.Types (PsMessage)
import Language.Haskell.Syntax.Module.Name (moduleNameString)
import GhcDiagnosticsJson (Diagnostic (..), DiagCode (..), QuickFix (..))
import GhcdMcpCore (Expr (..), canonExpr, canonSig, fixityTable, fingerprintDecls, hsigOf, parseSig, sigVarSpan)
import qualified GhcdMcpCore as Core
import GhcdMcpEpoch (DeclRecord (..), WorkspaceFile (..))
import GhcdMcpTypes (Span (..), Severity (..), SymId, nullSpan, symIdOf, NameSpaceTag (..))
import GhcParserExtractor (extractGhcModule)
import SurfaceSyntax (Decl (..), Lit (..), Module (..), Pat (..), Ty (..), exprFreeVars, lowerClauses, tyFreeVars)
import qualified SurfaceSyntax as Surf

#if __GLASGOW_HASKELL__ < 913
-- | 9.8 compatibility: 'getHasLoc' does not exist yet; located AST nodes
-- carry 'EpAnn' ('SrcSpanAnn''), so unwrap with 'getLoc'/'locA'. See
-- Note [GHC version compatibility] in 'GhcParserExtractor'.
getHasLoc :: GenLocated (H.SrcSpanAnn' a) e -> SrcSpan
getHasLoc = H.locA . getLoc
#endif

-- Note [Real-Haskell workspace loading]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Real @.hs@ files enter the epoch through this module (see
-- Note [WorkspaceEpoch DAG] for the epoch side and
-- Note [Diagnostic code GHC-00013] for the error-code side).
--
-- Parsing uses the real GHC 9.14 parser directly ('GHC.Parser.parseModule'
-- over 'GHC.Data.StringBuffer', driven by 'GHC.Driver.Config.Parser'),
-- but unlike 'GhcParserExtractor.parseHsUnitGhc' the 'PFailed' path keeps
-- the full 'GHC.Parser.Lexer.PState': its 'errors'/'warnings' buffers
-- are real @GHC.Types.Error.Messages PsMessage@ values, rendered with
-- GHC's own pretty-printer ('pprDiagnostic'). Parse failures therefore
-- carry GHC's diagnostic text and spans, never a synthesized string.
-- Extraction reuses 'GhcParserExtractor.extractGhcModule', so exactly the
-- documented DeclSCC surface subset loads; anything outside it (GADTs,
-- records, do-notation, ...) is refused loudly with the extractor's
-- message.
--
-- Typed holes @_@ divided the pipeline: the extractor refuses whole
-- modules containing @_@, so this module first walks the real GHC AST
-- for hole spans ('walkModule'), textually replaces each hole with a
-- reserved sentinel variable (@__ghcd_hole_<n>__@, rejected when the
-- source already mentions it), extracts the patched text, lowers the
-- result, and maps sentinels back to 'Hole' nodes in left-to-right
-- source order (the @h0, h1, ...@ order of 'GhcdMcpCore.exprHoles'; see
-- Note [Lowering contract for Real-Haskell bodies]). Holes under
-- @where@/@let@ bindings are found but make the binder opaque (a single
-- 'Hole' marker): inlining could duplicate or drop them, so exact
-- positions are not expressible and 'fillHole' refuses those binders.
--
-- Signatures render from the real extracted types ('renderSurfTy'); types
-- outside the miniature language ('Maybe Int', lists, ...) become @"?"@.
-- Parameters come from real clause patterns ('lowerDeclClauses', with
-- leading lambdas split into parameters), call edges from real free
-- variables ('SurfaceSyntax.exprFreeVars'), and call-graph SCCs
-- ('hsSccGroups') group mutually recursive binders. Evaluation,
-- checking, and fingerprinting reuse the miniature core unchanged.
--
-- Sessions: every load runs 'GHC.runGhc' with a @Nothing@ libdir, which
-- resolves the GHC library directory relative to the executable (see
-- @check-ghcd-mcp.sh@: it symlinks @<bin-dir>/../lib@ at the pinned GHC's
-- @--print-libdir@). One session covers a whole multi-file load; the
-- speculative re-parse ('hsReparseFile') runs one session per damaged
-- @.hs@ file inside the epoch's atomic refresh.
--
-- | A failed @.hs@ load: which file and GHC's own message.
data HsLoadError = HsLoadError
  { hleFile :: !String
  , hleMessage :: !String
  } deriving (Eq, Show)

-- | Render a load failure as @file: message@.
renderHsLoadError :: HsLoadError -> String
renderHsLoadError e = hleFile e ++ ": " ++ hleMessage e

-- | One real GHC diagnostic envelope: span, severity, and GHC's own
-- rendered message text (a real @GErr.Diagnostic@ diagnostic).
data GhcEnvelope = GhcEnvelope
  { geSpan :: !Span
  , geSeverity :: !Severity
  , geMessage :: !String
  } deriving (Eq, Show)

-- | Convert a GHC source span to a workspace 'Span'.
srcSpanToSpan :: String -> SrcSpan -> Span
srcSpanToSpan fallback sp = case sp of
  RealSrcSpan r _ext ->
    Span (unpackFS (srcSpanFile r))
      (srcSpanStartLine r) (srcSpanStartCol r)
      (srcSpanEndLine r) (srcSpanEndCol r)
  UnhelpfulSpan _reason -> nullSpan fallback

-- | Render one real parser message with GHC's own pretty-printer.
renderEnvelopeMessage :: PsMessage -> String
renderEnvelopeMessage psm =
  intercalate "; "
    (map (showSDocOneLine defaultSDocContext)
      (GErr.unDecorated (GErr.diagnosticMessage GErr.NoDiagnosticOpts psm)))

-- | Parse one source text with the real GHC parser, keeping every
-- diagnostic envelope (errors and warnings) alongside the optional AST.
-- See Note [LamCases in GhcdMcpHs].
parseHsText :: DynFlags -> String -> String -> ([GhcEnvelope], Maybe (Located (H.HsModule H.GhcPs)))
parseHsText df fname src =
  let opts = initParserOpts (xopt_set df LambdaCase)
      buf = stringToStringBuffer src
      loc = mkRealSrcLoc (mkFastString fname) 1 1
  in case unP parseModule (initParserState opts buf loc) of
    POk pst m -> (warnEnvs pst, Just m)
    PFailed pst -> (errEnvs pst ++ warnEnvs pst, Nothing)
  where
    errEnvs pst = mapMaybe (toEnv fname) (bagToList (GErr.getMessages (errors pst)))
    warnEnvs pst = mapMaybe (toEnv fname) (bagToList (GErr.getMessages (warnings pst)))
    -- GHC-ignored diagnostics stay ignored: GHC itself suppresses
    -- 'SevIgnore' messages, so they never become workspace envelopes.
    toEnv f env = case GErr.errMsgSeverity env of
      GErr.SevIgnore -> Nothing
      sev -> Just (GhcEnvelope
        (srcSpanToSpan f (GErr.errMsgSpan env))
        (toSeverity sev)
        (renderEnvelopeMessage (GErr.errMsgDiagnostic env)))
    toSeverity GErr.SevWarning = SevWarning
    toSeverity GErr.SevError = SevError
    toSeverity GErr.SevIgnore = SevWarning

-- ---------------------------------------------------------------------------
-- AST walk: binders, signature spans, and hole spans from the real GHC AST
-- ---------------------------------------------------------------------------

-- | Occurrence text of a parsed binder; machine-generated names vanish.
walkOcc :: H.LIdP H.GhcPs -> Maybe String
walkOcc n = case unLoc n of
  Unqual occ -> Just (occNameString occ)
  Qual _mod occ -> Just (occNameString occ)
  Orig _mod _occ -> Nothing
  Exact _name -> Nothing

-- | Top-level facts from one real GHC module: the module name, value
-- binders (name and span), signature spans by name, and holes as
-- @(binder, span, underLet)@ in source order.
walkModule :: String -> Located (H.HsModule H.GhcPs) -> (String, [(String, Span)], [(String, Span)], [(String, Span, Bool)])
walkModule fname lmod = (modName, binders, sigSpans, holes)
  where
    m = unLoc lmod
    modName = case H.hsmodName m of
      Nothing -> "Main"
      Just lmn -> moduleNameString (unLoc lmn)
    triples = map (walkDecl fname) (H.hsmodDecls m)
    binders = concatMap (\(b, _s, _h) -> b) triples
    sigSpans = concatMap (\(_b, s, _h) -> s) triples
    holes = concatMap (\(_b, _s, h) -> h) triples

-- | Facts from one top-level declaration: binders, signature spans,
-- and holes. Non-value declarations contribute nothing (the value
-- surface is documented in the module Note).
walkDecl :: String -> H.LHsDecl H.GhcPs -> ([(String, Span)], [(String, Span)], [(String, Span, Bool)])
walkDecl fname ld = case unLoc ld of
  H.ValD _ext b -> walkBind fname (srcSpanToSpan fname (getHasLoc ld)) b
  H.SigD _ext s -> walkSig fname (srcSpanToSpan fname (getHasLoc ld)) s
  H.TyClD _ext _tc -> ([], [], [])
  H.InstD _ext _inst -> ([], [], [])
  H.DerivD _ext _d -> ([], [], [])
  H.SpliceD _ext _sp -> ([], [], [])
  H.ForD _ext _f -> ([], [], [])
  H.DefD _ext _d -> ([], [], [])
  H.RuleD _ext _r -> ([], [], [])
  H.AnnD _ext _a -> ([], [], [])
  H.WarningD _ext _w -> ([], [], [])
  H.RoleAnnotD _ext _r -> ([], [], [])
  H.KindSigD _ext _k -> ([], [], [])
  H.DocD _ext _d -> ([], [], [])

-- | Facts from one binding: 'FunBind' contributes its name, span, and
-- holes; every other binding form contributes nothing.
walkBind :: String -> Span -> H.HsBindLR H.GhcPs H.GhcPs -> ([(String, Span)], [(String, Span)], [(String, Span, Bool)])
walkBind fname sp b = case b of
  H.FunBind _ext n mg -> case walkOcc n of
    Just name -> ([(name, sp)], [], [(name, hsp, inLet) | (hsp, inLet) <- walkMatches fname False mg])
    Nothing -> ([], [], [])
  H.PatBind{} -> ([], [], [])
  H.VarBind{} -> ([], [], [])
  H.PatSynBind{} -> ([], [], [])

-- | Signature spans by bound name; only plain type signatures declare
-- names, every other signature form contributes nothing.
walkSig :: String -> Span -> H.Sig H.GhcPs -> ([(String, Span)], [(String, Span)], [(String, Span, Bool)])
walkSig _fname sp s = case s of
  H.TypeSig _ext bndrs _ty -> ([], [(n, sp) | Just n <- map walkOcc bndrs], [])
  H.PatSynSig _ext _a _ty -> ([], [], [])
  H.ClassOpSig _ext _a _b _c -> ([], [], [])
  H.FixSig _ext _f -> ([], [], [])
  H.InlineSig _ext _n _s -> ([], [], [])
  H.SpecSig _ext _n _t _i -> ([], [], [])
#if __GLASGOW_HASKELL__ >= 913
  H.SpecSigE _ext _n _t _i -> ([], [], [])
#endif
  H.SpecInstSig _ext _t -> ([], [], [])
  H.MinimalSig _ext _f -> ([], [], [])
  H.SCCFunSig _ext _n _f -> ([], [], [])
  H.CompleteMatchSig _ext _n _cs -> ([], [], [])

-- | Hole spans of a match group in clause order.
walkMatches :: String -> Bool -> H.MatchGroup H.GhcPs (H.LHsExpr H.GhcPs) -> [(Span, Bool)]
walkMatches fname inLet mg = case mg of
  H.MG{ H.mg_alts = alts } -> concatMap (walkMatch fname inLet . unLoc) (unLoc alts)

-- | Hole spans of one clause's right-hand side (patterns bind no holes).
walkMatch :: String -> Bool -> H.Match H.GhcPs (H.LHsExpr H.GhcPs) -> [(Span, Bool)]
walkMatch fname inLet m = case m of
  H.Match{ H.m_grhss = grhss } -> walkGRHSs fname inLet grhss

-- | Hole spans of a guarded right-hand side group. Guards lower
-- through 'SurfaceSyntax.guardedRhs' (See Note [Lowered-form holes in
-- GhcdMcpHs]), so guard statements are walked; @where@ bindings are
-- walked as under-let.
walkGRHSs :: String -> Bool -> H.GRHSs H.GhcPs (H.LHsExpr H.GhcPs) -> [(Span, Bool)]
walkGRHSs fname inLet g = case g of
  H.GRHSs{ H.grhssGRHSs = grhss, H.grhssLocalBinds = lbs } ->
#if __GLASGOW_HASKELL__ >= 913
    concatMap (walkGRHS fname inLet . unLoc) (NE.toList grhss)
#else
    concatMap (walkGRHS fname inLet . unLoc) grhss
#endif
      ++ walkLocalBinds fname lbs

-- | Hole spans of one equation: its guards plus its right-hand side.
-- See Note [Lowered-form holes in GhcdMcpHs].
walkGRHS :: String -> Bool -> H.GRHS H.GhcPs (H.LHsExpr H.GhcPs) -> [(Span, Bool)]
walkGRHS fname inLet gr = case gr of
  H.GRHS _ext guards rhs ->
    concatMap (walkGuardStmt fname inLet . unLoc) guards
      ++ walkLExpr fname inLet rhs

-- | Hole spans of one equation-guard statement, mirroring 'guardAlt'
-- in 'GhcParserExtractor' (which lowers 'H.BodyStmt' conditions and
-- 'H.BindStmt' scrutinees through 'SurfaceSyntax.guardedRhs').
-- Patterns bind no holes. Every other guard statement form is refused
-- downstream, so its holes can never reach lowering.
-- See Note [Lowered-form holes in GhcdMcpHs].
walkGuardStmt :: String -> Bool -> H.Stmt H.GhcPs (H.LHsExpr H.GhcPs) -> [(Span, Bool)]
walkGuardStmt fname inLet st = case st of
  H.BindStmt _ _pat scrut -> walkLExpr fname inLet scrut
  H.BodyStmt _ cond _ _ -> walkLExpr fname inLet cond
#if __GLASGOW_HASKELL__ < 912
  H.ApplicativeStmt{} -> []
#endif
  H.LastStmt{} -> []
  H.LetStmt{} -> []
  H.ParStmt{} -> []
  H.TransStmt{} -> []
  H.RecStmt{} -> []

-- | Hole spans of one list-comprehension statement, mirroring
-- 'listCompStmts' in 'GhcParserExtractor' (which lowers generators,
-- guards, local lets, and the result expression through
-- 'SurfaceSyntax.lowerListComp'). Other statement forms never occur
-- in an accepted comprehension and are refused downstream.
-- See Note [Lowered-form holes in GhcdMcpHs].
walkLcStmt :: String -> Bool -> H.Stmt H.GhcPs (H.LHsExpr H.GhcPs) -> [(Span, Bool)]
walkLcStmt fname inLet st = case st of
  H.LastStmt _ body _ _ -> walkLExpr fname inLet body
  H.BindStmt _ _pat scrut -> walkLExpr fname inLet scrut
  H.BodyStmt _ cond _ _ -> walkLExpr fname inLet cond
  H.LetStmt _ binds -> walkLocalBinds fname binds
#if __GLASGOW_HASKELL__ < 912
  H.ApplicativeStmt{} -> []
#endif
  H.ParStmt{} -> []
  H.TransStmt{} -> []
  H.RecStmt{} -> []

-- | Hole spans of a @where@/@let@ group. Everything beneath is marked:
-- inlining could duplicate or drop these holes.
walkLocalBinds :: String -> H.HsLocalBinds H.GhcPs -> [(Span, Bool)]
walkLocalBinds fname lbs = case lbs of
  H.EmptyLocalBinds _ext -> []
  H.HsValBinds _ext vb -> case vb of
    H.ValBinds _ext2 binds _sigs -> concatMap (walkLBind fname . unLoc) binds
    H.XValBindsLR _ext2 -> []
  H.HsIPBinds _ext _ip -> []

-- | Hole spans of one local binding (always under @where@/@let@).
walkLBind :: String -> H.HsBindLR H.GhcPs H.GhcPs -> [(Span, Bool)]
walkLBind fname lb = case lb of
  H.FunBind _ext _n mg -> walkMatches fname True mg
  H.PatBind{} -> []
  H.VarBind{} -> []
  H.PatSynBind{} -> []

-- Note [LamCases in GhcdMcpHs]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'GhcParserExtractor.parseHsModuleText' parses with @LambdaCase@ forced
-- on so the lexer reads @\cases@ as a keyword, and lowers both @\case@
-- and @\cases@ through 'SurfaceSyntax.lowerLamCase' (See Note
-- [LambdaCase Desugaring] in 'SurfaceSyntax'). This module must agree on
-- both sides: 'parseHsText' forces the same extension (otherwise @\cases@
-- lexes as an ordinary variable and the module fails to parse), and
-- 'walkLExpr' descends into 'H.LamCases' match groups exactly like
-- 'H.LamCase' (otherwise holes under @\cases@ are silently dropped while
-- the extractor lowers them, so @fill_hole@ and hole diagnostics miss
-- them). Multi-pattern alternatives need no special casing: 'walkMatch'
-- walks every right-hand side whatever the arity.
--
-- Note [Lowered-form holes in GhcdMcpHs]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'GhcParserExtractor' lowers boolean and pattern guards through
-- 'SurfaceSyntax.guardedRhs', multi-way if through the same chain (See
-- Note [Boolean Guard Desugaring], See Note [Pattern Guard
-- Desugaring], and See Note [MultiWayIf Desugaring] in
-- 'SurfaceSyntax'), list comprehensions through
-- 'SurfaceSyntax.lowerListComp', and bounded arithmetic sequences
-- through 'lowerEnumFromTo'/'lowerEnumFromThenTo' (See Note [List
-- Comprehension and Arithmetic Sequence Desugaring]). This module must
-- walk every expression those lowerings can carry holes through:
-- 'walkGRHS' descends into guard statements exactly like 'guardAlt'
-- ('H.BodyStmt' conditions and 'H.BindStmt' scrutinees; patterns bind
-- no holes), 'walkLExpr' descends into 'H.HsMultiIf' alternatives via
-- 'walkGRHS', into 'H.HsDo' list-comprehension statements via
-- 'walkLcStmt', and into 'FromTo'/'FromThenTo' bounds. Anything else
-- stays refused downstream ('H.LetStmt' guards, parallel/transform
-- comprehensions, plain @do@-notation, tuples, records, sections,
-- open-ended sequences, ...), so its holes can never reach lowering
-- and are correctly left unwalked. Before this fix, a hole in a walked
-- position was silently dropped from hole diagnostics while the
-- extractor lowered it — worse, the unpatched hole still reached the
-- extractor, which refuses typed holes, so the whole file failed to
-- load while @fill_hole@ and hole spans missed exactly the positions
-- the new lowerings added.
--
-- | Hole spans of one expression with their source spans. Only the
-- subset the extractor supports is descended; anything else is refused
-- downstream, so its holes can never reach lowering.
-- See Note [Lowered-form holes in GhcdMcpHs].
walkLExpr :: String -> Bool -> H.LHsExpr H.GhcPs -> [(Span, Bool)]
walkLExpr fname inLet le = case unLoc le of
#if __GLASGOW_HASKELL__ >= 913
  H.HsHole _ext -> [(srcSpanToSpan fname (getHasLoc le), inLet)]
#else
  -- On GHC 9.8 holes still parse as 'H.HsUnboundVar' (shared with
  -- out-of-scope variables, which the extractor refuses): the walker
  -- records the span so the sentinel pass replaces it before
  -- extraction. See Note [GHC version compatibility] in
  -- 'GhcParserExtractor'.
  H.HsUnboundVar _ext _name -> [(srcSpanToSpan fname (getHasLoc le), inLet)]
#endif
  H.HsVar _ext _n -> []
  H.HsApp _ext f x -> rec f ++ rec x
#if __GLASGOW_HASKELL__ >= 910
  H.HsAppType _ext f _ty -> rec f
#else
  H.HsAppType _ext f _ _ -> rec f
#endif
  H.OpApp _ext l o r -> rec l ++ rec o ++ rec r
  H.NegApp _ext _e _s -> []
#if __GLASGOW_HASKELL__ >= 910
  H.HsPar _ext x -> rec x
#else
  H.HsPar _ext _ x _ -> rec x
#endif
  H.HsLit _ext _l -> []
  H.HsOverLit _ext _o -> []
#if __GLASGOW_HASKELL__ >= 910
  H.HsLam _ext variant mg -> case variant of
    H.LamSingle -> walkMatches fname inLet mg
    H.LamCase -> walkMatches fname inLet mg
    -- See Note [LamCases in GhcdMcpHs].
    H.LamCases -> walkMatches fname inLet mg
  H.HsLet _ext binds body -> walkLocalBinds fname binds ++ walkLExpr fname True body
#else
  H.HsLam _ext mg -> walkMatches fname inLet mg
  H.HsLamCase _ext _variant mg -> walkMatches fname inLet mg
  H.HsLet _ext _ binds _ body -> walkLocalBinds fname binds ++ walkLExpr fname True body
#endif
  H.HsCase _ext scrut mg -> rec scrut ++ walkMatches fname inLet mg
  H.HsIf _ext c t f -> rec c ++ rec t ++ rec f
  H.HsMultiIf _ext alts ->
    -- See Note [Lowered-form holes in GhcdMcpHs].
#if __GLASGOW_HASKELL__ >= 913
    concatMap (walkGRHS fname inLet . unLoc) (NE.toList alts)
#else
    concatMap (walkGRHS fname inLet . unLoc) alts
#endif
  H.HsDo _ext flavour stmts -> case flavour of
    -- See Note [Lowered-form holes in GhcdMcpHs].
    H.ListComp -> concatMap (walkLcStmt fname inLet . unLoc) (unLoc stmts)
    _notListComp -> []
  H.ExplicitList _ext xs -> concatMap rec xs
  H.ExplicitTuple{} -> []
  H.ExplicitSum{} -> []
  H.HsUntypedSplice _ext _u -> []
  H.HsTypedSplice _ext _s -> []
  H.HsTypedBracket _ext _b -> []
  H.HsUntypedBracket _ext _b -> []
  H.RecordCon{} -> []
  H.RecordUpd{} -> []
  H.HsGetField{} -> []
  H.HsProjection{} -> []
  H.ExprWithTySig _ext x _ty -> rec x
  H.HsPragE _ext _p x -> rec x
  H.HsProc{} -> []
  H.HsStatic _ext _se -> []
#if __GLASGOW_HASKELL__ >= 910
  H.HsEmbTy _ext _e -> []
#endif
#if __GLASGOW_HASKELL__ >= 912
  H.HsForAll _ext _t _b -> []
  H.HsQual _ext _c _b -> []
  H.HsFunArr _ext _a _b _c -> []
#endif
#if __GLASGOW_HASKELL__ < 912
  H.HsRecSel _ext _fld -> []
#endif
  H.HsIPVar _ext _v -> []
#if __GLASGOW_HASKELL__ >= 912
  H.HsOverLabel _ext _o -> []
#else
  H.HsOverLabel _ _ _ -> []
#endif
  H.SectionL{} -> []
  H.SectionR{} -> []
  H.ArithSeq _ _ sq -> case sq of
    -- See Note [Lowered-form holes in GhcdMcpHs].
    H.FromTo a b -> rec a ++ rec b
    H.FromThenTo a b c -> rec a ++ rec b ++ rec c
    H.From{} -> []
    H.FromThen{} -> []
  where
    rec = walkLExpr fname inLet

-- ---------------------------------------------------------------------------
-- Sentinel patching: holes become reserved variables for extraction
-- ---------------------------------------------------------------------------

-- | Reserved variable prefix for hole sentinels. Sources mentioning it
-- are refused loudly (a collision would silently corrupt positions).
sentinelPrefix :: String
sentinelPrefix = "__ghcd_hole_"

-- | Sentinel variable for the hole at source order index @i@.
sentinelName :: Int -> String
sentinelName i = sentinelPrefix ++ show i ++ "__"

-- | Parse a sentinel variable back to its source order index.
parseSentinel :: String -> Maybe Int
parseSentinel v =
  case splitSentinel v of
    Just mid -> case reads mid of
      ([(n, "")]) -> Just n
      _rest -> Nothing
    Nothing -> Nothing
  where
    splitSentinel s =
      case stripPrefix sentinelPrefix s of
        Just rest -> case reverse rest of
          ('_' : '_' : rmid) -> Just (reverse rmid)
          _nonSentinel -> Nothing
        Nothing -> Nothing
    stripPrefix [] ys = Just ys
    stripPrefix _xs [] = Nothing
    stripPrefix (x : xs) (y : ys)
      | x == y = stripPrefix xs ys
      | otherwise = Nothing

-- | Absolute offsets of each line start in a source text.
lineStarts :: String -> [Int]
lineStarts src = 0 : [i + 1 | (i, c) <- zip [0 :: Int ..] src, c == '\n']

-- | Total list indexing (the partial @(!!)@ is banned).
atIndex :: [a] -> Int -> Maybe a
atIndex [] _n = Nothing
atIndex (x : _xs) 0 = Just x
atIndex (_x : xs) n = atIndex xs (n - 1)

-- | Absolute offset of a 1-based line/column in a line-start table.
lineOffset :: [Int] -> Int -> Int -> Maybe Int
lineOffset starts ln col = do
  base <- atIndex starts (ln - 1)
  if col >= 1 then Just (base + col - 1) else Nothing

-- | Replace hole spans (source order) with sentinel variables.
-- Returns the patched text with the hole spans in source order.
patchHoles :: String -> String -> [Span] -> Either HsLoadError (String, [Span])
patchHoles fname src holes
  | sentinelPrefix `isInfixOf` src =
      Left (HsLoadError fname ("source mentions reserved sentinel " ++ sentinelPrefix))
  | otherwise = do
      let starts = lineStarts src
          ordered = sortOn (\sp -> (spanStartLine sp, spanStartCol sp, spanEndLine sp, spanEndCol sp)) holes
      offs <- mapM (spanOffsetsE starts) ordered
      let repls = zip offs [0 :: Int ..]
          patched = applyAll src (reverse repls)
      Right (patched, ordered)
  where
    spanOffsetsE starts sp = case spanOffsets starts sp of
      Just off -> Right off
      Nothing -> Left (HsLoadError fname "hole span outside source text")
    spanOffsets starts sp = do
      s <- lineOffset starts (spanStartLine sp) (spanStartCol sp)
      e <- lineOffset starts (spanEndLine sp) (spanEndCol sp)
      if s <= e then Just (s, e) else Nothing
    apply acc ((s, e), i) =
      take s acc ++ sentinelName i ++ drop e acc
    applyAll acc [] = acc
    applyAll acc (r : rest) =
      let acc' = apply acc r
      in acc' `seq` applyAll acc' rest

-- | Map sentinel variables back to typed holes.
restoreHoles :: Expr -> Expr
restoreHoles e = case e of
  Var v -> case parseSentinel v of
    Just _i -> Hole Nothing
    Nothing -> e
  Lit _n -> e
  Hole _h -> e
  Add a b -> Add (rec a) (rec b)
  Sub a b -> Sub (rec a) (rec b)
  Mul a b -> Mul (rec a) (rec b)
  Neg a -> Neg (rec a)
  EqE a b -> EqE (rec a) (rec b)
  If0 c t f -> If0 (rec c) (rec t) (rec f)
  Lam x b -> Lam x (rec b)
  App f as -> App f (map rec as)
  where
    rec = restoreHoles

-- ---------------------------------------------------------------------------
-- Lowering: real surface syntax to the miniature checking language
-- ---------------------------------------------------------------------------

-- | Render a real extracted type to miniature signature text. Returns
-- 'Nothing' for types the miniature language cannot express (applied
-- types, lists, ...); callers fall back to @"?"@.
renderSurfTy :: Ty -> Maybe String
renderSurfTy t = case t of
  Surf.TFun a b -> do
    sa <- renderAtom a
    sb <- renderSurfTy b
    Just (sa ++ " -> " ++ sb)
  _other -> renderAtom t
  where
    renderAtom ty = case ty of
      Surf.TVar v -> Just v
      Surf.TCon c -> Just c
      Surf.TForall _vs b -> renderSurfTy b
      _other -> Nothing

-- | Result type of a miniature signature text (after the last @->@).
sigResultText :: String -> String
sigResultText s = canonSig (sigResultType (parseSig s))
  where
    sigResultType ty = case ty of
      Core.TFun _a r -> sigResultType r
      _other -> ty

-- | Lower one real surface expression to the miniature core. Total:
-- literals project to 'Int' (booleans to 0/1, chars to codes, strings
-- to lengths), unknown operators become call edges, splices become
-- callee references, and @where@/@let@ groups inline by substitution.
lowerSurfExpr :: Surf.Expr -> Expr
lowerSurfExpr e = case e of
  Surf.EVar _mod n -> Var n
  Surf.ELit lit -> lowerLit lit
  Surf.EApp f x -> lowerApp (lowerSurfExpr f) (lowerSurfExpr x)
  Surf.EInfix op l r -> lowerInfix op (lowerSurfExpr l) (lowerSurfExpr r)
  Surf.ELam vs b -> foldr Lam (lowerSurfExpr b) vs
  Surf.ELet binds b -> foldr lowerLet (lowerSurfExpr b) binds
  Surf.ECase s alts -> lowerCase (lowerSurfExpr s) alts
  Surf.EIf c t f -> If0 (lowerSurfExpr c) (lowerSurfExpr t) (lowerSurfExpr f)
  Surf.ESplice n -> Var n
  where
    lowerLit lit = case lit of
      LInt n -> Lit n
      LBool b -> Lit (if b then 1 else 0)
      LChar c -> Lit (toInteger (fromEnum c))
      LString s -> Lit (toInteger (length s))

-- | Lower one application spine: @Var@-headed spines stay exact,
-- lambdas beta-reduce, anything else routes through @$pap@ (a partial
-- application node; filtered from call edges, may surface in slices).
lowerApp :: Expr -> Expr -> Expr
lowerApp f x = case f of
  App g as -> App g (as ++ [x])
  Var g -> App g [x]
  Lam v b -> substCore v x b
  _nonVar -> App papHead [f, x]

-- | Head name for irreducible partial applications.
papHead :: String
papHead = "$pap"

-- | Lower one infix application: the four arithmetic/comparison
-- operators map to core nodes, everything else is a call edge.
lowerInfix :: String -> Expr -> Expr -> Expr
lowerInfix op l r = case op of
  "+" -> Add l r
  "-" -> Sub l r
  "*" -> Mul l r
  "==" -> EqE l r
  _op -> App op [l, r]

-- | Substitute one variable (shadowing-respecting: a 'Lam' rebinding
-- the name stops the substitution).
substCore :: String -> Expr -> Expr -> Expr
substCore v s e = case e of
  Lit _n -> e
  Var x -> if x == v then s else e
  Hole _h -> e
  Add a b -> Add (rec a) (rec b)
  Sub a b -> Sub (rec a) (rec b)
  Mul a b -> Mul (rec a) (rec b)
  Neg a -> Neg (rec a)
  EqE a b -> EqE (rec a) (rec b)
  If0 c t f -> If0 (rec c) (rec t) (rec f)
  Lam x b -> if x == v then e else Lam x (rec b)
  App f as -> App f (map rec as)
  where
    rec = substCore v s

-- | Lower one @let@ binding by substitution.
lowerLet :: (String, Surf.Expr) -> Expr -> Expr
lowerLet (n, se) b = substCore n (lowerSurfExpr se) b

-- | Lower one case expression. Booleans discriminate exactly via
-- 'If0' (with 'True' as 1 and 'False' as 0); integer literals chain
-- through 'EqE'; constructor patterns have no 'Int'-core meaning and
-- keep only the default arm (documented approximation); a missing
-- default is a hole.
lowerCase :: Expr -> [(Pat, Surf.Expr)] -> Expr
lowerCase s alts = foldr litArm base litBs
  where
    lowered = [(p, lowerSurfExpr b) | (p, b) <- alts]
    trueB = firstBranch (\p -> case p of
      PCon c [] -> if c == "True" then Just True else Nothing
      _other -> Nothing) lowered
    falseB = firstBranch (\p -> case p of
      PCon c [] -> if c == "False" then Just True else Nothing
      _other -> Nothing) lowered
    litBs = [(n, b) | (PLit n, b) <- lowered]
    defB = firstDefault lowered
    base = case (trueB, falseB, defB) of
      (Just t, Just f, _d) -> If0 s f t
      (Just t, Nothing, d) -> If0 s (fromMaybeHole d) t
      (Nothing, Just f, d) -> If0 s f (fromMaybeHole d)
      (Nothing, Nothing, Just d) -> d
      (Nothing, Nothing, Nothing) -> Hole Nothing
    litArm (n, b) next = If0 (EqE s (Lit n)) next b
    fromMaybeHole d = case d of
      Just b -> b
      Nothing -> Hole Nothing
    firstBranch _p [] = Nothing
    firstBranch p ((q, b) : _rest)
      | Just _hit <- p q = Just b
      | otherwise = firstBranch p _rest
    firstDefault [] = Nothing
    firstDefault ((PWild, b) : _rest) = Just b
    firstDefault ((PVar v, b) : _rest) = Just (substCore v s b)
    firstDefault (_alt : rest) = firstDefault rest

-- | Clause parameters: real binder names for variable patterns,
-- deterministic fresh names otherwise.
clauseParams :: [Pat] -> [String]
clauseParams pats = zipWith nameOf [0 :: Int ..] pats
  where
    nameOf _i (PVar v) = v
    nameOf i PWild = "wild" ++ show i
    nameOf i (PLit _n) = "pat" ++ show i
    nameOf i (PBool _b) = "pat" ++ show i
    nameOf i (PCon _c _ps) = "pat" ++ show i
    nameOf i (PAs _v _p) = "pat" ++ show i
    -- See Note [PView in GhcdMcpHs].
    nameOf i (PView _view _p) = "pat" ++ show i

-- Note [PView in GhcdMcpHs]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~
-- @SurfaceSyntax.Pat@ carries view patterns (@PView viewExpr pat@, added by
-- DeclSCC view-pattern lowering). Like 'PCon' and 'PAs', a view pattern binds
-- non-trivially so 'isVarWildPat' returns 'False' (routing through
-- 'SurfaceSyntax.lowerClauses') and 'clauseParams' synthesizes a fresh
-- @patN@ parameter name.

-- | True for plain variable/wildcard patterns.
isVarWildPat :: Pat -> Bool
isVarWildPat p = case p of
  PVar _v -> True
  PWild -> True
  PLit _n -> False
  PBool _b -> False
  PCon _c _ps -> False
  PAs _v _p -> False
  -- See Note [PView in GhcdMcpHs].
  PView _view _p -> False

-- Note [Empty-clause refusal]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A value binding with zero clauses carries no right-hand side, so
-- 'SurfaceSyntax.lowerClauses' answers @Left@ on it (and only on it:
-- every non-empty clause list lowers). 'lowerDeclClauses' returns
-- that refusal instead of a body, and 'mergeViews' lifts it into
-- 'HsLoadError' with binder attribution, mirroring the resolver's
-- @ResError@ lifting. Callers never observe a silent hole or a
-- crash for a clause-free binding.
--
-- | Split leading lambdas into parameters (real names for single
-- variable clauses, deterministic @matchArgN@ names from
-- 'lowerClauses' otherwise). See Note [Empty-clause refusal].
lowerDeclClauses :: [([Pat], Surf.Expr)] -> Either String ([String], Expr)
lowerDeclClauses cls = case cls of
  [(pats, body)] | all isVarWildPat pats ->
    let (lamParams, coreBody) = splitLeadingLams (lowerSurfExpr body)
    in Right (clauseParams pats ++ lamParams, coreBody)
  _complex -> case lowerClauses cls of
    Left err -> Left err
    Right surfBody ->
      let (lamParams, coreBody) = splitLeadingLams (lowerSurfExpr surfBody)
      in Right (lamParams, coreBody)
  where
    splitLeadingLams e = case e of
      Lam v b -> let (vs, rest) = splitLeadingLams b in (v : vs, rest)
      _other -> ([], e)

-- ---------------------------------------------------------------------------
-- Views and records
-- ---------------------------------------------------------------------------

-- | One real declaration as the tools see it.
data HsDeclView = HsDeclView
  { hsvName :: !String
  , hsvModule :: !String
  , hsvFile :: !String
  , hsvSig :: !String
  , hsvSigVars :: ![String]
  , hsvSkolems :: ![(String, Span)]
  , hsvParams :: ![String]
  , hsvBody :: !Expr
  , hsvCallees :: ![String]
  , hsvSpan :: !Span
  , hsvHoles :: ![Span]
  , hsvOpaque :: !Bool
  } deriving (Eq, Show)

-- | A loaded @.hs@ workspace: records, file lines, and diagnostics.
data HsWorkspace = HsWorkspace
  { hswDecls :: ![(SymId, DeclRecord)]
  , hswFiles :: ![(FilePath, [String])]
  , hswDiags :: ![Diagnostic]
  }

-- | Merge one module's walk facts with its extracted declarations.
-- A clause-free binding refuses with binder attribution instead of
-- producing a body. See Note [Empty-clause refusal].
mergeViews :: String -> String -> [String] -> [(String, Span)] -> [(String, Span)] -> [(String, Span, Bool)] -> Module -> Either HsLoadError [HsDeclView]
mergeViews fname modName fileLines binders sigSpans holes modul =
  mapM (uncurry viewFor) valGroups
  where
    binderMap = Map.fromList binders
    sigMap = Map.fromList sigSpans
    sigs = Map.fromList [(n, t) | DSig n t <- modDecls modul]
    vals = [(n, c) | DVal n c <- modDecls modul]
    valGroups = Map.toList (Map.fromListWith (\new _old -> new) [(n, c) | (n, c) <- vals])
    holesOf name = [(hsp, inLet) | (bn, hsp, inLet) <- holes, bn == name]
    sigTextOf sp =
      let ls = drop (spanStartLine sp - 1) fileLines
          n = max 1 (spanEndLine sp - spanStartLine sp + 1)
      in unlines (take n ls)
    viewFor name clauses = do
      let bspan = Map.findWithDefault (nullSpan fname) name binderMap
          sspan = Map.findWithDefault bspan name sigMap
          stext = sigTextOf sspan
          (msig, sigVars) = case Map.lookup name sigs of
            Just ty -> (renderSurfTy ty, tyFreeVars ty)
            Nothing -> (Just "?", [])
          sig = case msig of
            Just s -> s
            Nothing -> "?"
          skolems = [(sk, sigVarSpan stext sspan sk) | sk <- sigVars]
      (params, body0) <- case lowerDeclClauses clauses of
        Left err -> Left (HsLoadError fname (name ++ ": " ++ err))
        Right ok -> Right ok
      let ownHoles = holesOf name
          opaque = any (\(_hsp, inLet) -> inLet) ownHoles
          body = if opaque then Hole Nothing else restoreHoles body0
          callees = ordNubHs [n | (_q, n) <- concatMap (exprFreeVars . snd) clauses, n /= papHead]
      Right (HsDeclView name modName fname sig sigVars skolems params body callees bspan
        [hsp | (hsp, _inLet) <- ownHoles] opaque)

-- Note [B3 GHCD LSP MCP Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Output-identical batch-131 replacements in this module:
--
-- * @nub@ becomes 'ordNubHs' (one 'Set'-backed pass, @O(n log n)@,
--   first-occurrence order kept) and @sort (nub xs)@ becomes
--   @dedupSortedHs (sort xs)@ (linear pass over sorted output).
-- * 'viewRecords' builds the shared-name vocabulary 'Set' once per
--   call (@O(n log n)@) instead of an @elem@ scan per callee
--   (@O(views * names)@).
-- * 'hsSccGroups' threads a 'Seq' worklist with a 'Set' visited set:
--   'reach' is computed once per root (not once per @(m, x)@ pair),
--   and adjacency matching is set membership, so grouping is
--   @O(V * (V + E))@ worst-case with no per-step list appends or
--   rescans instead of @O(V^2 * (V + E))@.
--
-- See Note [B3 GHCD LSP MCP Perf] in 'GhcdDapEngine'.
--
-- | Insertion-order duplicate removal via a 'Set' worklist:
-- @O(n log n)@, total. See Note [B3 GHCD LSP MCP Perf].
ordNubHs :: Ord a => [a] -> [a]
ordNubHs = go Set.empty
  where
    go _seen [] = []
    go seen (x : xs)
      | x `Set.member` seen = go seen xs
      | otherwise = x : go (Set.insert x seen) xs

-- | Adjacent-duplicate removal over a sorted list: @O(n)@, total.
-- See Note [B3 GHCD LSP MCP Perf].
dedupSortedHs :: Eq a => [a] -> [a]
dedupSortedHs [] = []
dedupSortedHs [x] = [x]
dedupSortedHs (x : y : rest)
  | x == y = dedupSortedHs (y : rest)
  | otherwise = x : dedupSortedHs (y : rest)

-- | Build epoch records for views, seeding @H_sem@ from previous records.
viewRecords :: [HsDeclView] -> Map SymId DeclRecord -> [(SymId, DeclRecord)]
viewRecords views prev =
  let allNames = Set.fromList ([hsvName v | v <- views] ++ [declName d | d <- Map.elems prev])
      raws =
        [ (hsvName v, hsvSig v, canonExpr (hsvBody v)
          , filter (`Set.member` allNames) (hsvCallees v))
        | v <- views
        ]
      sems = fingerprintDecls raws
        (Map.fromList [(declName d, declHSem d) | d <- Map.elems prev])
  in [ (sym, DeclRecord sym (hsvName v) (hsvSig v) (canonExpr (hsvBody v))
          (hsvFile v) (hsvSpan v) (hsvParams v)
          (hsigOf (hsvSig v) (opsUsed v))
          (Map.findWithDefault 0 (hsvName v) sems))
     | v <- views
     , let sym = symIdOf "hs" (hsvModule v) (hsvName v) NsValue
     ]
  where
    opsUsed v = ordNubHs [op | op <- map fst fixityTable, op `isInfixOf` canonExpr (hsvBody v)]

-- | Naive deterministic SCCs over a call graph (mutual reachability).
-- See Note [B3 GHCD LSP MCP Perf]: 'Seq' worklist plus 'Set' visited
-- and membership sets instead of @('++')@-accumulated lists and per
-- step @elem@ rescans; grouping is output-identical.
hsSccGroups :: [(String, [String])] -> [[String]]
hsSccGroups edges = assign names
  where
    names = dedupSortedHs (sort (map fst edges ++ concatMap snd edges))
    adj = Map.fromListWith (++) [(n, cs) | (n, cs) <- edges]
    reach :: String -> Set.Set String
    reach from = go (Seq.singleton from) Set.empty
      where
        go queue seen = case Seq.viewl queue of
          Seq.EmptyL -> seen
          (x Seq.:< xs)
            | x `Set.member` seen -> go xs seen
            | otherwise ->
                go (xs Seq.>< Seq.fromList (Map.findWithDefault [] x adj))
                   (Set.insert x seen)
    assign [] = []
    assign (x : rest) =
      let rx = reach x
          mates = [m | m <- rest, m `Set.member` rx, x `Set.member` reach m]
          mateSet = Set.fromList mates
          others = [m | m <- rest, not (m `Set.member` mateSet)]
      in sort (x : mates) : assign others

-- ---------------------------------------------------------------------------
-- Loading: files to workspaces, re-parses, hole spans, diagnostics
-- ---------------------------------------------------------------------------

-- | Load one file's declarations and diagnostics. Parse failures are
-- 'Left' with GHC's message; extractor refusals are 'Left' with the
-- extractor's message.
loadOne :: DynFlags -> (FilePath, String) -> Map SymId DeclRecord -> Either HsLoadError ([(SymId, DeclRecord)], [Diagnostic])
loadOne df (fname, src) prev = do
  let (envs, mmod) = parseHsText df fname src
  m <- case mmod of
    Just parsed -> Right parsed
    Nothing -> Left (HsLoadError fname (intercalate "; " (map geMessage envs)))
  views <- extractViews df fname src m
  let diags = map (parseDiag fname) envs ++ holeDiagnostics views
  Right (viewRecords views prev, diags)

-- | Extract views for one parsed module: walk, sentinel-patch when
-- holes are present, extract, lower, and merge.
extractViews :: DynFlags -> String -> String -> Located (H.HsModule H.GhcPs) -> Either HsLoadError [HsDeclView]
extractViews df fname src lmod = do
  let (modName, binders, sigSpans, holes) = walkModule fname lmod
      fileLines = lines src
      plain = [hsp | (_bn, hsp, _inLet) <- holes]
  modul <- if null holes
    then case extractGhcModule (takeBaseName fname) lmod of
      Right m -> Right m
      Left err -> Left (HsLoadError fname err)
    else do
      (patched, _ordered) <- patchHoles fname src plain
      case parseHsText df fname patched of
        (_envs2, Just lmod2) -> case extractGhcModule (takeBaseName fname) lmod2 of
          Right m -> Right m
          Left err -> Left (HsLoadError fname err)
        (envs2, Nothing) ->
          Left (HsLoadError fname (intercalate "; " (map geMessage envs2)))
  mergeViews fname modName fileLines binders sigSpans holes modul

-- | Strip directories and the file extension for module fallback names.
takeBaseName :: String -> String
takeBaseName f =
  let noDir = reverse (takeWhile (/= '/') (reverse f))
  in case break (== '.') (reverse noDir) of
    (_base, '.' : base) -> reverse base
    _other -> noDir

-- | One real parser envelope as a JSONL diagnostic.
parseDiag :: FilePath -> GhcEnvelope -> Diagnostic
parseDiag fname ge = Diagnostic
  { diagCode = GhcParseError
  , diagSeverity = geSeverity ge
  , diagFile = fname
  , diagSpan = geSpan ge
  , diagMessage = geMessage ge
  , diagExpected = Nothing
  , diagActual = Nothing
  , diagSkolems = []
  , diagFixes = []
  }

-- | Typed-hole diagnostics for views: one @GHC-00003@ per hole span
-- with the real expected type, real skolem origins, and a ranked
-- machine-applicable fill-with-0 fix.
holeDiagnostics :: [HsDeclView] -> [Diagnostic]
holeDiagnostics views = concatMap diagsOf views
  where
    diagsOf v = map (holeDiag v) (hsvHoles v)
    holeDiag v hsp = Diagnostic
      { diagCode = GhcHoleFound
      , diagSeverity = SevWarning
      , diagFile = hsvFile v
      , diagSpan = hsp
      , diagMessage = "typed hole in " ++ hsvName v
      , diagExpected = Just (sigResultText (hsvSig v))
      , diagActual = Nothing
      , diagSkolems = hsvSkolems v
      , diagFixes = [FixEdit (hsvFile v) hsp "0" 0]
      }

-- | Open one GHC session and run an action in it, catching session
-- failures as 'HsLoadError' text.
withGhcSession :: Maybe FilePath -> (DynFlags -> IO (Either HsLoadError a)) -> IO (Either HsLoadError a)
withGhcSession mlib act = do
  edf <- try (GHC.runGhc mlib GHC.getSessionDynFlags) :: IO (Either SomeException DynFlags)
  case edf of
    Left ex -> pure (Left (HsLoadError "<ghc-session>" (show ex)))
    Right df -> act df

-- | Load a whole multi-file @.hs@ workspace in one GHC session.
loadHsWorkspace :: Maybe FilePath -> [(FilePath, String)] -> IO (Either HsLoadError HsWorkspace)
loadHsWorkspace mlib files = withGhcSession mlib $ \df ->
  pure (go df files [] [] [])
  where
    go _df [] recs diags fls =
      Right (HsWorkspace recs (reverse fls) diags)
    go df ((fname, src) : rest) recs diags fls =
      case loadOne df (fname, src) (Map.fromList recs) of
        Left err -> Left err
        Right (newRecs, newDiags) ->
          go df rest (recs ++ newRecs) (diags ++ newDiags) ((fname, lines src) : fls)

-- | Re-parse one damaged @.hs@ file's post-edit text (speculation
-- refresh path; See Note [WorkspaceEpoch DAG]). Parse failures are
-- 'Left': the caller drops the file's records and reports the message
-- in the declaration verdicts.
hsReparseFile :: WorkspaceFile -> Map SymId DeclRecord -> IO (Either HsLoadError [(SymId, DeclRecord)])
hsReparseFile wf prev = withGhcSession Nothing $ \df ->
  pure (case loadOne df (wfPath wf, unlines (wfLines wf)) prev of
    Left err -> Left err
    Right (recs, _diags) -> Right recs)

-- | Source span of a binder's @n@-th hole (source order) for @fill_hole@
-- splicing. 'Nothing' when the file, binder, or hole index is unknown.
hsHoleSpanAt :: FilePath -> String -> String -> Int -> IO (Maybe Span)
hsHoleSpanAt fname src binder n =
  fmap (fmap fst) (hsHoleInfoAt fname src binder n)

-- | Span plus under-@where@/@let@ flag of a binder's @n@-th hole
-- (source order). Powers 'hsHoleSpanAt' and @fill_hole@ refusal.
-- Spans carry the caller's file name (never a placeholder), so
-- diagnostics and splices agree on the source file.
hsHoleInfoAt :: FilePath -> String -> String -> Int -> IO (Maybe (Span, Bool))
hsHoleInfoAt fname src binder n = do
  er <- withGhcSession Nothing $ \df ->
    pure (Right (case parseHsText df fname src of
      (_envs, Just lmod) ->
        let (_modName, _binders, _sigs, holes) = walkModule fname lmod
            mine = [(hsp, inLet) | (bn, hsp, inLet) <- holes, bn == binder]
        in atIndex mine n
      (_envs, Nothing) -> Nothing))
  pure (either (const Nothing) id er)

-- | Splice a replacement source string over a span's lines. Keeps the
-- text outside the span's columns, supports multi-line replacements.
hsSpliceLines :: [String] -> Span -> String -> [String]
hsSpliceLines fileLines sp src =
  let sl = max 1 (spanStartLine sp)
      el = max sl (spanEndLine sp)
      sc = max 1 (spanStartCol sp)
      ec = max 1 (spanEndCol sp)
      pre = take (sl - 1) fileLines
      mid = take (el - sl + 1) (drop (sl - 1) fileLines)
      post = drop el fileLines
      firstLine = case mid of
        (l : _rest) -> l
        [] -> ""
      lastLine = case mid of
        [] -> ""
        _nonEmpty -> lastOf mid
      keptPre = take (sc - 1) firstLine
      keptPost = drop (ec - 1) lastLine
      spliced = case lines src of
        [] -> [keptPre ++ keptPost]
        (s1 : srest) -> case unsnoc srest of
          Nothing -> [keptPre ++ s1 ++ keptPost]
          Just (smid, slast) -> (keptPre ++ s1) : smid ++ [slast ++ keptPost]
  in pre ++ spliced ++ post
  where
    lastOf [] = ""
    lastOf [x] = x
    lastOf (_x : xs) = lastOf xs
    unsnoc [] = Nothing
    unsnoc [x] = Just ([], x)
    unsnoc (x : xs) = case unsnoc xs of
      Just (mid, l) -> Just (x : mid, l)
      Nothing -> Nothing

-- | Render a miniature core expression back to Haskell source (for
-- @fill_hole@ splicing into @.hs@ files). The output stays inside the
-- DeclSCC surface subset: negation becomes subtraction from zero and
-- holes become @_@.
renderHsExpr :: Expr -> String
renderHsExpr e = case e of
  Lit n -> show n
  Var x -> x
  Hole _h -> "_"
  Add a b -> "(" ++ rec a ++ " + " ++ rec b ++ ")"
  Sub a b -> "(" ++ rec a ++ " - " ++ rec b ++ ")"
  Mul a b -> "(" ++ rec a ++ " * " ++ rec b ++ ")"
  Neg a -> "(0 - " ++ rec a ++ ")"
  EqE a b -> "(" ++ rec a ++ " == " ++ rec b ++ ")"
  If0 c t f -> "(if " ++ rec c ++ " == 0 then " ++ rec t ++ " else " ++ rec f ++ ")"
  Lam x b -> "(\\" ++ x ++ " -> " ++ rec b ++ ")"
  App f as -> "(" ++ unwords (f : map recParen as) ++ ")"
  where
    rec = renderHsExpr
    recParen s = case s of
      Lit _n -> rec s
      Var _x -> rec s
      Hole _h -> rec s
      _other -> "(" ++ rec s ++ ")"

-- | Batch-diagnose one @.hs@ source text (the @--diagnostics-json@
-- path for Haskell files): real parser envelopes plus typed holes.
diagnoseHsText :: FilePath -> String -> IO [Diagnostic]
diagnoseHsText fname src = do
  er <- withGhcSession Nothing $ \df ->
    pure (Right (case parseHsText df fname src of
      (envs, Just lmod) ->
        let perr = map (parseDiag fname) envs
        in case extractViews df fname src lmod of
          Right views -> perr ++ holeDiagnostics views
          Left err -> perr ++ [Diagnostic
            { diagCode = GhcParseError
            , diagSeverity = SevError
            , diagFile = fname
            , diagSpan = nullSpan fname
            , diagMessage = renderHsLoadError err
            , diagExpected = Nothing
            , diagActual = Nothing
            , diagSkolems = []
            , diagFixes = []
            }]
      (envs, Nothing) -> map (parseDiag fname) envs))
  pure (either sessionDiag id er)
  where
    sessionDiag err = [Diagnostic
      { diagCode = GhcParseError
      , diagSeverity = SevError
      , diagFile = fname
      , diagSpan = nullSpan fname
      , diagMessage = renderHsLoadError err
      , diagExpected = Nothing
      , diagActual = Nothing
      , diagSkolems = []
      , diagFixes = []
      }]
