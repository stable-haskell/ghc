{-# LANGUAGE BangPatterns #-}
-- SPDX-License-Identifier: Apache-2.0
-- | Record syntax lowering for the DeclSCC frontend.
--
-- Both front ends ('ParallelUnitParser' and 'GhcParserExtractor') accept
-- full Haskell record syntax -- record declarations, construction,
-- patterns and updates, including 'NamedFieldPuns' (@C {f}@ reads as
-- @C {f = f}@) and 'RecordWildCards' (@C {..}@ fills the missing
-- fields from the variables in scope) -- and lower it here, at parse
-- time, to the existing positional 'SurfaceSyntax' vocabulary
-- (constructor application, 'PCon', 'ECase'). The resolver,
-- typechecker and MSTG lowering therefore see no new construct, and
-- every downstream pattern match stays exhaustive.
--
-- Markers never escape this module's 'lowerRecords': it runs inside
-- both front ends before resolution, and fails the whole parse when a
-- marker cannot be eliminated.
--
-- See Note [Record Syntax Desugaring].
module SurfaceRecords
  ( lowerRecords
  , recordConExpr
  , recordFieldsDecl
  , recordPat
  , recordUpdExpr
  ) where

import qualified Data.Map.Strict as Map
import qualified Data.Set as Set

import SurfaceSyntax

-- Note [Record Syntax Desugaring]
-- Record syntax is eliminated at parse time, before resolution, so the
-- shared vocabulary ('SurfaceSyntax') stays closed: no new 'Expr',
-- 'Pat' or 'Decl' constructor, no new resolver, typechecker or
-- lowering rule, and no new exhaustiveness obligation downstream.
--
-- The front ends cannot lower eagerly: the declaration order of a
-- constructor's fields is known only once the whole module is parsed,
-- while record construction, patterns and updates appear in source
-- order (and may name a subset of the fields). Each front end
-- therefore builds a marker from the source-order bindings, and
-- 'lowerRecords' rewrites every marker once the module is assembled:
--
-- * A record declaration @C {f, g :: T}@ keeps its positional argument
--   types in the 'DData'\/'DNewtype' constructor and additionally
--   contributes a field table ('recordFieldsDecl'), mapping the
--   constructor to its fields in declaration order. The table is a
--   'DSig' whose name carries the whole entry
--   (@$recFields$\<ty\>$\<con\>$\<f\>$\<g\>@); 'lowerRecords' strips
--   every such declaration after loading it.
-- * @C {f = e, g}@ builds @let f = e; g = g in $recCon$\<C\>$\<w\>@,
--   where @w@ records the trailing-@..@ flag ('recordConExpr'). The
--   pun @g@ already reads as @g = g@, so both front ends agree.
-- * @e {f = v, g}@ builds @let f = v; g = g in ($recUpd e)@
--   ('recordUpdExpr').
-- * @C {f = p, g}@ builds @PCon "$recPat$\<C\>$\<w\>$\<f\>$\<g\>"@
--   over the source-order subpatterns ('recordPat').
--
-- Marker names start with @$@, which is neither lexable as an
-- identifier by 'ParallelUnitParser' nor producible as an occurrence
-- name by 'GhcParserExtractor' (Haskell identifiers never contain
-- @$@, and qualified, 'Orig' and 'Exact' names are refused). A marker
-- therefore cannot collide with user code, and a leaked marker fails
-- closed downstream as an unknown constructor or signature.
--
-- Lowering, given the constructor's declared field order:
--
-- * Construction becomes the positional application @C a1 .. an@ in
--   declaration order. With @..@, a missing field @f@ reads the
--   variable @f@ from scope (as in GHC); without @..@ a missing field
--   is refused loudly (GHC would default it with a warning, which the
--   subset does not model).
-- * A pattern becomes @PCon C [p1 .. pn]@ in declaration order.
--   Missing fields match anything (@PWild@), or bind the field name
--   (@PVar f@) under @..@, exactly like GHC.
-- * An update @e {f = v}@ becomes @case e of C x1 .. xn -> C a1 .. an@
--   over the single constructor declaring every updated field, where
--   the match binders are fresh (never a field name: an updated
--   right-hand side sees the outer scope, as in GHC, so reusing a
--   field name as a binder would capture it). Updates need the
--   constructor's declaration in the same module; zero or several
--   candidate constructors are refused loudly, as are duplicate or
--   unknown fields, empty updates, and @..@ in an update.
--
-- Subset restrictions (all fail closed with a parse error): the
-- constructor's record declaration must be in the same module
-- (imported constructors carry no field table); a @C {}@-style brace
-- on a non-record constructor is refused; field selectors (@r.f@) and
-- projections stay refused upstream. A @..@ filler @f@ that is not in
-- scope fails later as an ordinary unbound variable.
--
-- Eager lowerings that run during extraction ('lowerClauses',
-- 'lowerViewCase', 'lowerLamCase', 'elimPat'-style view lifting) treat
-- a marker 'PCon' as an ordinary constructor pattern: its shape is
-- preserved and only inner view patterns are lifted, with the
-- left-to-right scope check ('matchPat') running in source order, as
-- in GHC. 'lowerRecords' then reorders the fields without moving a
-- lifted binder away from its value.

-- | Constructor field tables: each record constructor maps to its
-- defining type and its fields in declaration order.
newtype Tables = Tables
  { tabFields :: Map.Map Name (Name, [Name])
  } deriving (Show)

-- | Marker name of one field-table entry.
fieldsSigName :: Name -> Name -> [Name] -> Name
fieldsSigName ty con fs =
  "$recFields$" ++ ty ++ "$" ++ con ++ concatMap ("$" ++) fs

-- | Marker of a record construction with its trailing-@..@ flag.
recConMarker :: Name -> Bool -> Name
recConMarker con wild = "$recCon$" ++ con ++ "$" ++ (if wild then "1" else "0")

-- | Marker of a record pattern over its source-order field names.
recPatMarker :: Name -> Bool -> [Name] -> Name
recPatMarker con wild fs =
  "$recPat$" ++ con ++ "$" ++ (if wild then "1" else "0") ++ concatMap ("$" ++) fs

-- | Marker of a record update scrutinee.
recUpdMarker :: Name
recUpdMarker = "$recUpd"

-- | Split a marker name on @$@. Every component of a marker is
-- @$@-free (no source occurrence name contains @$@), so the split is
-- unambiguous.
splitMarker :: String -> [String]
splitMarker s = case break (== '$') s of
  (pre, []) -> [pre]
  (pre, _ : rest) -> pre : splitMarker rest

-- | One @f, g :: T@ group of a record declaration contributes a field
-- table mapping the constructor to its fields. Never a real
-- signature: 'lowerRecords' strips it after loading the table.
recordFieldsDecl :: Name -> Name -> [Name] -> Decl
recordFieldsDecl ty con fs =
  DSig (fieldsSigName ty con fs) (TCon "$recFields")

-- | A record construction in source-order bindings with its
-- trailing-@..@ flag. Lowered by 'lowerRecords'.
recordConExpr :: Name -> [(Name, Expr)] -> Bool -> Expr
recordConExpr con binds wild =
  ELet binds (EVar Nothing (recConMarker con wild))

-- | A record update in source-order bindings. Lowered by
-- 'lowerRecords'.
recordUpdExpr :: Expr -> [(Name, Expr)] -> Expr
recordUpdExpr rec binds = ELet binds (EApp (EVar Nothing recUpdMarker) rec)

-- | A record pattern in source-order bindings with its trailing-@..@
-- flag. Lowered by 'lowerRecords'.
recordPat :: Name -> [(Name, Pat)] -> Bool -> Pat
recordPat con binds wild =
  PCon (recPatMarker con wild (map fst binds)) (map snd binds)

-- | Parse a field-table signature name.
parseFieldsSig :: Name -> Maybe (Name, Name, [Name])
parseFieldsSig n = case splitMarker n of
  "" : "recFields" : ty : con : fs -> Just (ty, con, fs)
  _ -> Nothing

-- | Parse a record construction marker.
parseRecCon :: Name -> Maybe (Name, Bool)
parseRecCon n = case splitMarker n of
  "" : "recCon" : con : [w] -> case w of
    "0" -> Just (con, False)
    "1" -> Just (con, True)
    _ -> Nothing
  _ -> Nothing

-- | Parse a record pattern marker.
parseRecPatMarker :: Name -> Maybe (Name, Bool, [Name])
parseRecPatMarker n = case splitMarker n of
  "" : "recPat" : con : w : fs -> case w of
    "0" -> Just (con, False, fs)
    "1" -> Just (con, True, fs)
    _ -> Nothing
  _ -> Nothing

-- | Duplicate names of one binding list, each reported once.
dupNames :: [Name] -> [Name]
dupNames xs =
  Map.keys (Map.filter (> (1 :: Int)) (Map.fromListWith (+) [(x, 1) | x <- xs]))

-- | Eliminate every record marker of one module: load the constructor
-- field tables, strip them, and rewrite every construction, pattern
-- and update to its positional form.
lowerRecords :: Module -> Either String Module
lowerRecords m = do
  (tables, decls) <- collectTables (modDecls m)
  decls' <- mapM (lowerDecl tables) decls
  return (Module (modName m) (modExports m) (modImports m) decls')

-- | Load the field tables of one module and strip their declarations.
-- Every table entry is checked against the module's @data@\/@newtype@
-- declarations: the constructor must exist, its arity must match the
-- declared field count, and no field may repeat.
collectTables :: [Decl] -> Either String (Tables, [Decl])
collectTables decls = do
  let conArity = Map.fromList (dataCons ++ newtypeCons)
      dataCons =
        [ (conName cd, length (conArgs cd))
        | DData _ _ cs <- decls
        , cd <- cs
        ]
      newtypeCons =
        [ (conName cd, length (conArgs cd))
        | DNewtype _ _ cd <- decls
        ]
  (tables, keptRev) <- go Map.empty [] decls
  mapM_ (checkEntry conArity) (Map.toList tables)
  return (Tables tables, reverse keptRev)
  where
    go acc kept [] = Right (acc, kept)
    go acc kept (d : ds) = case d of
      DSig n _ | Just (_ty, con, fs) <- parseFieldsSig n ->
        case Map.lookup con acc of
          Just _ ->
            Left ("duplicate record field table for constructor `" ++ con ++ "`")
          Nothing -> go (Map.insert con (_ty, fs) acc) kept ds
      _ -> go acc (d : kept) ds
    checkEntry conArity (con, (_ty, fs)) = do
      case dupNames fs of
        [] -> Right ()
        (dup : _) ->
          Left ("record declaration of `" ++ con
            ++ "`: duplicate field `" ++ dup ++ "`")
      case Map.lookup con conArity of
        Nothing ->
          Left ("record field table for unknown constructor `" ++ con ++ "`")
        Just n
          | n == length fs -> Right ()
          | otherwise ->
              Left ("record field table for `" ++ con
                ++ "` declares " ++ show (length fs)
                ++ " fields but the constructor takes " ++ show n
                ++ " arguments")

-- | Declared fields of a record constructor, failing closed when the
-- constructor has no record declaration in this module.
lookupFields :: Tables -> Name -> Either String [Name]
lookupFields tables con = case Map.lookup con (tabFields tables) of
  Just (_ty, fs) -> Right fs
  Nothing ->
    Left ("record syntax uses constructor `" ++ con
      ++ "`, whose record declaration is not in this module")

-- | Rewrite the record markers of one declaration.
lowerDecl :: Tables -> Decl -> Either String Decl
lowerDecl tables d = case d of
  DVal n cls -> DVal n <$> mapM lowerClause cls
  DInst cls ty meths -> DInst cls ty <$> mapM lowerMeth meths
  _ -> Right d
  where
    lowerClause (ps, body) =
      (,) <$> mapM (lowerPat tables) ps <*> lowerExpr tables body
    lowerMeth (n, cls) = (,) n <$> mapM lowerClause cls

-- | Rewrite the record markers of one expression, innermost first, so
-- a nested record inside a field value or a scrutinee is eliminated
-- before its outer marker.
lowerExpr :: Tables -> Expr -> Either String Expr
lowerExpr tables e = case e of
  EVar _ _ -> Right e
  ELit _ -> Right e
  EApp f x -> EApp <$> lowerExpr tables f <*> lowerExpr tables x
  EInfix op x y -> EInfix op <$> lowerExpr tables x <*> lowerExpr tables y
  ELam vs body -> ELam vs <$> lowerExpr tables body
  ELet binds body -> do
    binds' <- mapM lowerBind binds
    body' <- lowerExpr tables body
    case body' of
      EVar Nothing m | Just (con, wild) <- parseRecCon m ->
        lowerCon tables con wild binds'
      EApp (EVar Nothing m) rec | m == recUpdMarker ->
        lowerUpd tables binds' rec
      _ -> Right (ELet binds' body')
  ECase s alts -> ECase <$> lowerExpr tables s <*> mapM lowerAlt alts
  EIf c t f ->
    EIf <$> lowerExpr tables c <*> lowerExpr tables t <*> lowerExpr tables f
  ESplice _ -> Right e
  where
    lowerBind (n, x) = (,) n <$> lowerExpr tables x
    lowerAlt (p, b) = (,) <$> lowerPat tables p <*> lowerExpr tables b

-- | Rewrite the record markers of one pattern, innermost first.
lowerPat :: Tables -> Pat -> Either String Pat
lowerPat tables p = case p of
  PVar _ -> Right p
  PWild -> Right p
  PLit _ -> Right p
  PBool _ -> Right p
  PCon m ps -> do
    ps' <- mapM (lowerPat tables) ps
    case parseRecPatMarker m of
      Nothing -> Right (PCon m ps')
      Just (con, wild, srcFs) -> lowerRecPat tables con wild srcFs ps'
  PAs n q -> PAs n <$> lowerPat tables q
  PView f q -> PView <$> lowerExpr tables f <*> lowerPat tables q

-- | Left-nested application spine over positional arguments.
-- Total: explicit strict recursion (no bare 'foldl').
applyArgs :: Expr -> [Expr] -> Expr
applyArgs !f [] = f
applyArgs !f (a : rest) = applyArgs (EApp f a) rest

-- | Lower one record construction to the positional application in
-- declaration order.
lowerCon :: Tables -> Name -> Bool -> [(Name, Expr)] -> Either String Expr
lowerCon tables con wild binds = do
  declFs <- lookupFields tables con
  case dupNames (map fst binds) of
    [] -> Right ()
    (dup : _) ->
      Left ("record construction of `" ++ con
        ++ "`: duplicate field `" ++ dup ++ "`")
  mapM_ (checkField con declFs) (map fst binds)
  args <- mapM (fieldArg binds) declFs
  return (applyArgs (EVar Nothing con) args)
  where
    fieldArg bound f = case lookup f bound of
      Just x -> Right x
      Nothing
        | wild -> Right (EVar Nothing f)
        | otherwise ->
            Left ("record construction of `" ++ con
              ++ "`: field `" ++ f
              ++ "` is missing (use `..` to fill it from scope)")

-- | Lower one record update to a case over the single constructor
-- declaring every updated field. The match binders are fresh so an
-- updated right-hand side keeps seeing the outer scope.
lowerUpd :: Tables -> [(Name, Expr)] -> Expr -> Either String Expr
lowerUpd tables binds rec = do
  case binds of
    [] -> Left "empty record update"
    _ -> Right ()
  case dupNames (map fst binds) of
    [] -> Right ()
    (dup : _) -> Left ("record update: duplicate field `" ++ dup ++ "`")
  let want = map fst binds
      cands =
        [ (con, fs)
        | (con, (_ty, fs)) <- Map.toList (tabFields tables)
        , all (`elem` fs) want
        ]
  (con, fs) <- case cands of
    [] ->
      Left ("record update: no constructor in this module declares fields "
        ++ show want)
    [one] -> Right one
    _ ->
      Left ("record update: fields " ++ show want
        ++ " are ambiguous across constructors "
        ++ show (map fst cands))
  let used = Set.fromList
        (fs ++ want ++ concatMap freeOf (rec : map snd binds))
      fresh = take (length fs) [ "recUpd" ++ show i
                               | i <- [(0 :: Int) ..]
                               , ("recUpd" ++ show i) `Set.notMember` used
                               ]
      at f fi = case lookup f binds of
        Just x -> x
        Nothing -> EVar Nothing fi
  return (ECase rec
    [(PCon con (map PVar fresh),
      applyArgs (EVar Nothing con) (zipWith at fs fresh))])
  where
    freeOf x = [ n | (_, n) <- exprFreeVars x ]

-- | Lower one record pattern to the positional 'PCon' in declaration
-- order: missing fields match anything, or bind the field name under
-- @..@.
lowerRecPat :: Tables -> Name -> Bool -> [Name] -> [Pat]
            -> Either String Pat
lowerRecPat tables con wild srcFs ps = do
  declFs <- lookupFields tables con
  case length ps == length srcFs of
    False -> Left ("record pattern for `" ++ con ++ "`: internal field mismatch")
    True -> Right ()
  case dupNames srcFs of
    [] -> Right ()
    (dup : _) ->
      Left ("record pattern for `" ++ con
        ++ "`: duplicate field `" ++ dup ++ "`")
  mapM_ (checkField con declFs) srcFs
  let assoc = zip srcFs ps
  pats <- mapM (fieldPat assoc) declFs
  return (PCon con pats)
  where
    fieldPat assoc f = case lookup f assoc of
      Just q -> Right q
      Nothing
        | wild -> Right (PVar f)
        | otherwise -> Right PWild

-- | Refuse a field outside the constructor's declaration.
checkField :: Name -> [Name] -> Name -> Either String ()
checkField con declFs f = case f `elem` declFs of
  True -> Right ()
  False ->
    Left ("constructor `" ++ con ++ "`: unknown field `" ++ f ++ "`")
