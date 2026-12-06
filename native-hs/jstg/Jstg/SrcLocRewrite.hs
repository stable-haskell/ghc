-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | @SrcLoc@ file-position normalization shared by every native
-- envelope producer: the pinned Hello join and the general
-- module-envelope producer normalize through this one function, so
-- compiling any module through either native path treats @SrcLoc@
-- file strings identically.
--
-- String bytes in 'AstDoc' are even-length lowercase hex (as
-- 'readAstDoc' validates @bytes@ fields); the rewrite decodes them
-- for the path comparison and re-encodes every replacement, so
-- emitted artifacts stay hex. Strings that do not hex-decode are
-- left untouched.
module Jstg.SrcLocRewrite
  ( normalizeNixStoreLibraryPath
  , rewriteSrcLocFileArgs
  ) where

import Data.Bits ((.&.), shiftR)
import Data.Char (chr, isDigit, isHexDigit, ord)
import Data.List (intercalate, isPrefixOf)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Jstg.Ast

-- ------------------------------------------------------------ SrcLoc file rewrite

-- | Absolute Nix store build paths in @SrcLoc@ file bytes back to the
-- relative @libraries/...@ form, mirroring
-- @Codegen.normalizeNixStoreLibraryPath@: a @/nix/store/...@ string
-- carrying @/libraries/@ is rewritten to @libraries/<rest>@; every
-- other input is returned untouched. Callers pass only strings whose
-- @StaticString@ identity is a @SrcLoc@ file literal; ordinary strings
-- keep their exact bytes.
normalizeNixStoreLibraryPath :: String -> String
normalizeNixStoreLibraryPath raw
  | storePrefix `isPrefixOf` raw
  , Just at <- findMarker (length storePrefix) raw =
      drop (at + 1) raw
  | otherwise = raw
  where
    storePrefix = "/nix/store/"
    libsMarker = "/libraries/"
    findMarker from text = seek (drop from text) from
      where
        seek rest i
          | libsMarker `isPrefixOf` rest = Just i
          | otherwise = case rest of
              [] -> Nothing
              (_ : more) -> seek more (i + 1)

-- | Hex digit value. 'Data.Char.digitToInt' lowers to a base worker
-- that is not in the self-hosted program, so this mirrors the proven
-- 'Jstg.Json.hexDigit' shape using only 'isDigit', 'ord' and 'Char'
-- comparisons, which all link in the self-hosted closure.
hexNibble :: Char -> Int
hexNibble c
  | isDigit c = ord c - ord '0'
  | c >= 'a' && c <= 'f' = ord c - ord 'a' + 10
  | otherwise = ord c - ord 'A' + 10

-- | Decode even-length hex text (as 'readAstDoc' validates @bytes@
-- fields) to the raw string. 'Nothing' for anything else; such
-- strings are left untouched by the rewrite. The length check is
-- structural (a trailing lone nibble fails) rather than 'even', to
-- keep the only arithmetic on proven 'Int' operations.
hexDecodeBytes :: String -> Maybe String
hexDecodeBytes text
  | all isHexDigit text = go text
  | otherwise = Nothing
  where
    go [] = Just []
    go (hi : lo : rest) = case go rest of
      Nothing -> Nothing
      Just decoded -> Just (chr (hexNibble hi * 16 + hexNibble lo) : decoded)
    go [_] = Nothing

-- | Encode a raw string as even-length lowercase hex. Every decoded
-- byte re-encodes to exactly two digits, so this roundtrips
-- 'hexDecodeBytes' on its whole range. Nibbles come from 'Data.Bits'
-- shifts and masks ('div'/'mod' have no proven self-hosted use).
hexEncodeBytes :: String -> String
hexEncodeBytes = concatMap encodeChar
  where
    encodeChar c = [hexDigit (w `shiftR` 4), hexDigit (w .&. 15)]
      where w = ord c
    hexDigit d
      | d < 10 = chr (ord '0' + d)
      | otherwise = chr (ord 'a' + d - 10)

-- | Canonical key of one identifier for the file-sharing account.
srcLocIdentKey :: AstIdent -> String
srcLocIdentKey ident =
  intercalate "\0"
    [ entitySpelling (identEntity ident)
    , fieldText (identUnit ident)
    , fieldText (identModule ident)
    , identNamespace ident
    , identName ident
    , fieldText (identParent ident)
    , maybe "" show (identOrdinal ident)
    ]
  where
    entitySpelling BindingEntity = "binding"
    entitySpelling ConstructorEntity = "constructor"
    entitySpelling TyconEntity = "tycon"
    fieldText Nothing = ""
    fieldText (Just text) = text

-- | The @SrcLoc@ constructor application of
-- @ghc-internal:GHC.Internal.Stack.Types@: 7 arguments with the file
-- in 3rd position. The namespace check is exact; the entity is left
-- unchecked exactly like the Java original.
isSrcLocCon :: AstIdent -> Bool
isSrcLocCon con =
  identUnit con == Just "ghc-internal"
  && identModule con == Just "GHC.Internal.Stack.Types"
  && identName con == "SrcLoc"
  && identNamespace con == "d"

-- | Either @unpackCString#@ spelling, matched by bare name exactly
-- like the Java original.
isUnpackCStringName :: String -> Bool
isUnpackCStringName name =
  name == "unpackCString#" || name == "unpackCStringUtf8#"

isExportedBinder :: AstBinder -> Bool
isExportedBinder binder = binderExported binder == Just True

-- | Whole-document account of @SrcLoc@ file sharing.
data SrcLocIndex = SrcLocIndex
  { sliBinds :: Map.Map String AstBind
  , sliStrings :: Map.Map String (AstBinder, String)
  , sliTotalUses :: Map.Map String Int
  , sliArg2Uses :: Map.Map String Int
  , sliUnpackTargets :: Map.Map String [String]
  , sliUnpackUsers :: Map.Map String [String]
  }

putIfAbsent :: String -> a -> Map.Map String a -> Map.Map String a
putIfAbsent key val acc = case Map.lookup key acc of
  Just _ -> acc
  Nothing -> Map.insert key val acc

bumpBy :: Int -> String -> Map.Map String Int -> Map.Map String Int
bumpBy n key counts =
  Map.insert key (n + Map.findWithDefault 0 key counts) counts

bumpRef :: AstArg -> Map.Map String Int -> Map.Map String Int
bumpRef (AstVar var) counts = bumpBy 1 (srcLocIdentKey var) counts
bumpRef (AstLitArg _) counts = counts

countArgsTotal :: [AstArg] -> Map.Map String Int -> Map.Map String Int
countArgsTotal args counts = foldr bumpRef counts args

countBindTotal :: AstBind -> Map.Map String Int -> Map.Map String Int
countBindTotal (AstBind _ rhs) counts = case rhs of
  AstConRhs _ _ args _ -> countArgsTotal args counts
  AstClosure _ _ _ _ body _ _ -> countExprTotal body counts

-- | Every @VarArg@ and call-target reference in the document.
countExprTotal :: AstExpr -> Map.Map String Int -> Map.Map String Int
countExprTotal expr counts = case expr of
  AstApp fun args ->
    countArgsTotal args (bumpBy 1 (srcLocIdentKey fun) counts)
  AstLit _ -> counts
  AstCon _ args _ -> countArgsTotal args counts
  AstOp _ args _ _ -> countArgsTotal args counts
  AstCase scrut _ _ alts ->
    foldr (\(AstAlt _ _ rhs) acc -> countExprTotal rhs acc)
      (countExprTotal scrut counts) alts
  AstLet _ binds body ->
    countExprTotal body (foldr countBindTotal counts binds)
  AstLetNoEscape _ binds body ->
    countExprTotal body (foldr countBindTotal counts binds)
  AstTick _ body -> countExprTotal body counts

-- | References in @SrcLoc@ 3rd-argument position.
countSrcLocArg2 :: AstIdent -> [AstArg] -> Map.Map String Int -> Map.Map String Int
countSrcLocArg2 con args counts = case args of
  [_, _, AstVar var, _, _, _, _]
    | isSrcLocCon con -> bumpBy 1 (srcLocIdentKey var) counts
  _ -> counts

countNestedArg2 :: AstBind -> Map.Map String Int -> Map.Map String Int
countNestedArg2 (AstBind _ rhs) counts = case rhs of
  AstConRhs _ con args _ -> countSrcLocArg2 con args counts
  AstClosure _ _ _ _ body _ _ -> countSrcLocExpr body counts

countSrcLocExpr :: AstExpr -> Map.Map String Int -> Map.Map String Int
countSrcLocExpr expr counts = case expr of
  AstCon con args _ -> countSrcLocArg2 con args counts
  AstApp _ _ -> counts
  AstLit _ -> counts
  AstOp _ _ _ _ -> counts
  AstCase scrut _ _ alts ->
    foldr (\(AstAlt _ _ rhs) acc -> countSrcLocExpr rhs acc)
      (countSrcLocExpr scrut counts) alts
  AstLet _ binds body ->
    countSrcLocExpr body (foldr countNestedArg2 counts binds)
  AstLetNoEscape _ binds body ->
    countSrcLocExpr body (foldr countNestedArg2 counts binds)
  AstTick _ body -> countSrcLocExpr body counts

-- | @StaticString@ keys unpacked anywhere in the body.
collectUnpackTargets :: (String -> Bool) -> AstExpr -> [String]
collectUnpackTargets isString expr = case expr of
  AstApp fun args
    | isUnpackCStringName (identName fun) ->
        [key | AstVar var <- args
             , let key = srcLocIdentKey var
             , isString key]
    | otherwise -> []
  AstOp (PrimOp name) args _ _
    | isUnpackCStringName name ->
        [key | AstVar var <- args
             , let key = srcLocIdentKey var
             , isString key]
  AstOp _ _ _ _ -> []
  AstLit _ -> []
  AstCon _ _ _ -> []
  AstCase scrut _ _ alts ->
    collectUnpackTargets isString scrut
      ++ concat [collectUnpackTargets isString rhs | AstAlt _ _ rhs <- alts]
  AstLet _ binds body ->
    concatMap collectNested binds ++ collectUnpackTargets isString body
  AstLetNoEscape _ binds body ->
    concatMap collectNested binds ++ collectUnpackTargets isString body
  AstTick _ body -> collectUnpackTargets isString body
  where
    collectNested (AstBind _ rhs) = case rhs of
      AstClosure _ _ _ _ nested _ _ -> collectUnpackTargets isString nested
      _ -> []

buildSrcLocIndex :: AstDoc -> SrcLocIndex
buildSrcLocIndex doc = SrcLocIndex binds strings total arg2 targets users
  where
    items = astItems doc
    topBinds = [bind | AstBindGroup _ group <- items, bind <- group]
    binds = foldr insertBind Map.empty topBinds
      where
        insertBind bind@(AstBind binder _) acc =
          putIfAbsent (srcLocIdentKey (binderIdent binder)) bind acc
    strings = foldr insertString Map.empty items
      where
        insertString (AstString binder bytes) acc =
          putIfAbsent (srcLocIdentKey (binderIdent binder)) (binder, bytes) acc
        insertString _ acc = acc
    total = foldr countBindTotal Map.empty topBinds
    arg2 = foldr countTopArg2 Map.empty topBinds
      where
        countTopArg2 (AstBind _ rhs) acc = case rhs of
          AstConRhs _ con args _ -> countSrcLocArg2 con args acc
          AstClosure _ _ _ _ body _ _ -> countSrcLocExpr body acc
    targets = foldr collectTargets Map.empty topBinds
      where
        collectTargets (AstBind binder rhs) acc = case rhs of
          AstClosure _ _ _ _ body _ _ ->
            case ordNub (collectUnpackTargets (`Map.member` strings) body) of
              [] -> acc
              found -> Map.insert (srcLocIdentKey (binderIdent binder)) found acc
          _ -> acc
    users = foldr invert Map.empty (Map.toList targets)
      where
        invert (thunk, strs) acc =
          foldr (\string a -> Map.insert string (thunk : Map.findWithDefault [] string a) a) acc strs

-- | The @StaticString@ key feeding a @SrcLoc@ file argument: the id
-- itself for a direct reference, or the unique unpacked string for a
-- thunk reference. Anything else is left untouched.
resolveSrcLocFile :: SrcLocIndex -> String -> Maybe String
resolveSrcLocFile idx fileKey
  | Map.member fileKey (sliStrings idx) = Just fileKey
  | otherwise = case Map.lookup fileKey (sliBinds idx) of
      Just (AstBind _ (AstClosure {})) ->
        case Map.lookup fileKey (sliUnpackTargets idx) of
          Just [target] -> Just target
          _ -> Nothing
      _ -> Nothing

-- | Whether the string's decoded bytes carry a store path needing
-- normalization. Strings that do not hex-decode never need it.
needsSrcLocNormalization :: SrcLocIndex -> String -> Bool
needsSrcLocNormalization idx stringKey =
  case Map.lookup stringKey (sliStrings idx) of
    Just (_, bytes) -> case hexDecodeBytes bytes of
      Just raw -> normalizeNixStoreLibraryPath raw /= raw
      Nothing -> False
    Nothing -> False

-- | Whether normalizing the string is provably private to @SrcLoc@
-- file positions: every reference in the whole document is either
-- directly a @SrcLoc@ 3rd argument or the unpack payload of a thunk
-- used only as a @SrcLoc@ 3rd argument, at least one such reference
-- exists, and neither the string nor any such thunk is exported.
exclusivePrivateSrcLocUse :: SrcLocIndex -> String -> Bool
exclusivePrivateSrcLocUse idx stringKey =
  case Map.lookup stringKey (sliStrings idx) of
    Nothing -> False
    Just (binder, _)
      | isExportedBinder binder -> False
      | otherwise ->
          all thunkPrivate users
          && accounted > 0
          && Map.findWithDefault 0 stringKey (sliTotalUses idx) == accounted
      where
        direct = Map.findWithDefault 0 stringKey (sliArg2Uses idx)
        users = ordNub (Map.findWithDefault [] stringKey (sliUnpackUsers idx))
        thunkPrivate thunk = case Map.lookup thunk (sliBinds idx) of
          Just (AstBind thunkBinder (AstClosure _ _ _ _ _ _ _)) ->
            not (isExportedBinder thunkBinder)
            && Map.findWithDefault 0 thunk (sliTotalUses idx)
                 == Map.findWithDefault 0 thunk (sliArg2Uses idx)
            && Map.findWithDefault 0 thunk (sliArg2Uses idx) > 0
          _ -> False
        accounted =
          direct
          + sum [ countVarRefs body stringKey
                | thunk <- users
                , Just (AstBind _ (AstClosure _ _ _ _ body _ _))
                    <- [Map.lookup thunk (sliBinds idx)]
                ]

-- | Occurrences of one variable in an expression, ignoring @ConE@
-- arguments exactly like the Java original: a string used as a
-- constructor argument (including @SrcLoc@ positions 0/1) never
-- counts as a private file use.
countVarRefs :: AstExpr -> String -> Int
countVarRefs expr key = case expr of
  AstApp _ args -> countArgs args
  AstOp _ args _ _ -> countArgs args
  AstLit _ -> 0
  AstCon _ _ _ -> 0
  AstCase scrut _ _ alts ->
    countVarRefs scrut key
      + sum [countVarRefs rhs key | AstAlt _ _ rhs <- alts]
  AstLet _ binds body ->
    countVarRefs body key + sum (map countNested binds)
  AstLetNoEscape _ binds body ->
    countVarRefs body key + sum (map countNested binds)
  AstTick _ body -> countVarRefs body key
  where
    countArgs args =
      length [() | AstVar var <- args, srcLocIdentKey var == key]
    countNested (AstBind _ rhs) = case rhs of
      AstClosure _ _ _ _ nested _ _ -> countVarRefs nested key
      _ -> 0

unpackFunOf :: AstExpr -> Maybe AstIdent
unpackFunOf expr = case expr of
  AstApp fun _
    | isUnpackCStringName (identName fun) -> Just fun
  AstApp _ _ -> Nothing
  AstOp _ _ _ _ -> Nothing
  AstLit _ -> Nothing
  AstCon _ _ _ -> Nothing
  AstCase scrut _ _ alts ->
    firstJust (map unpackFunOf (scrut : [rhs | AstAlt _ _ rhs <- alts]))
  AstLet _ binds body ->
    firstJust (map unpackNested binds ++ [unpackFunOf body])
  AstLetNoEscape _ binds body ->
    firstJust (map unpackNested binds ++ [unpackFunOf body])
  AstTick _ body -> unpackFunOf body
  where
    unpackNested (AstBind _ rhs) = case rhs of
      AstClosure _ _ _ _ nested _ _ -> unpackFunOf nested
      _ -> Nothing
    firstJust = foldr keepFirst Nothing
      where
        keepFirst (Just found) _ = Just found
        keepFirst Nothing acc = acc

replaceVarInExpr :: String -> AstIdent -> AstExpr -> AstExpr
replaceVarInExpr from to expr = case expr of
  AstApp fun args -> AstApp fun (map repArg args)
  AstOp op args reps ty -> AstOp op (map repArg args) reps ty
  AstLit _ -> expr
  AstCon con args reps -> AstCon con (map repArg args) reps
  AstCase scrut binder ty alts ->
    AstCase (go scrut) binder ty [AstAlt c bs (go rhs) | AstAlt c bs rhs <- alts]
  AstLet noEscape binds body -> AstLet noEscape (map goBind binds) (go body)
  AstLetNoEscape noEscape binds body ->
    AstLetNoEscape noEscape (map goBind binds) (go body)
  AstTick tick body -> AstTick tick (go body)
  where
    go = replaceVarInExpr from to
    repArg (AstVar var)
      | srcLocIdentKey var == from = AstVar to
    repArg other = other
    goBind (AstBind binder rhs) = case rhs of
      AstClosure update ccs free args body typeReps deadEnd ->
        AstBind binder (AstClosure update ccs free args (go body) typeReps deadEnd)
      _ -> AstBind binder rhs

-- | Rewrite shared @SrcLoc@ file positions to dedicated synthetic
-- bindings. A @SrcLoc@ 3rd argument whose @StaticString@ needs
-- normalization keeps its binding when the string is provably
-- private to file positions (normalized in place); otherwise the
-- occurrence is repointed at a fresh non-exported synthetic
-- @StaticString@ (normalized bytes), unpacked through a fresh
-- synthetic thunk when the original position went through an
-- @unpackCString#@ thunk. Original bindings are never modified.
-- The rewrite is idempotent: synthetic bytes never need
-- normalization and rewritten positions no longer reference the
-- originals.
--
-- String bytes are even-length lowercase hex (see the module
-- header): every comparison decodes, every replacement re-encodes.
rewriteSrcLocFileArgs :: AstDoc -> AstDoc
rewriteSrcLocFileArgs doc
  | finalItems == astItems doc = doc
  | otherwise = doc { astItems = finalItems }
  where
    idx = buildSrcLocIndex doc
    privateNorms = Map.fromList
      [ (key, hexEncodeBytes norm)
      | (key, (_, bytes)) <- Map.toList (sliStrings idx)
      , Just raw <- [hexDecodeBytes bytes]
      , let norm = normalizeNixStoreLibraryPath raw
      , norm /= raw
      , exclusivePrivateSrcLocUse idx key
      ]
    applyPrivate item = case item of
      AstString binder _ ->
        case Map.lookup (srcLocIdentKey (binderIdent binder)) privateNorms of
          Just bytes' -> AstString binder bytes'
          Nothing -> item
      _ -> item
    docItems = map applyPrivate (astItems doc)
    needs = ordNub (concatMap needOfBind (topBindsOf docItems))
    topBindsOf items = [bind | AstBindGroup _ group <- items, bind <- group]
    needOfBind (AstBind _ rhs) = case rhs of
      AstConRhs _ con args _ -> needOfArgs con args
      AstClosure _ _ _ _ body _ _ -> needOfExpr body
    needOfArgs con args = case args of
      [_, _, AstVar var, _, _, _, _]
        | isSrcLocCon con -> needOfFile (srcLocIdentKey var)
      _ -> []
    needOfFile fileKey = case resolveSrcLocFile idx fileKey of
      Just target
        | needsSrcLocNormalization idx target
        , not (exclusivePrivateSrcLocUse idx target) ->
            [(fileKey, target, Map.member fileKey (sliStrings idx)
              && not (Map.member fileKey (sliBinds idx)))]
      _ -> []
    needOfExpr expr = case expr of
      AstCon con args _ -> needOfArgs con args
      AstApp _ _ -> []
      AstLit _ -> []
      AstOp _ _ _ _ -> []
      AstCase scrut _ _ alts ->
        needOfExpr scrut ++ concat [needOfExpr rhs | AstAlt _ _ rhs <- alts]
      AstLet _ binds body ->
        concatMap needOfBind binds ++ needOfExpr body
      AstLetNoEscape _ binds body ->
        concatMap needOfBind binds ++ needOfExpr body
      AstTick _ body -> needOfExpr body
    taken0 = Set.fromList
      ([srcLocIdentKey (binderIdent binder)
       | AstBindGroup _ group <- docItems
       , AstBind binder _ <- group]
      ++ [srcLocIdentKey (binderIdent binder)
         | AstString binder _ <- docItems])
    addrTargets = ordNub [target | (_, target, _) <- needs]
    (addrItems, addrIds, taken1) = mintAddrs taken0 addrTargets
    rewritten = map rewriteItem docItems
    rewriteItem item = case item of
      AstBindGroup rec group -> AstBindGroup rec (map rewriteBind group)
      _ -> item
    rewriteBind (AstBind binder rhs) = case rhs of
      AstConRhs ccs con args ticks ->
        AstBind binder (AstConRhs ccs con (rewriteArgs con args) ticks)
      AstClosure update ccs free args body typeReps deadEnd ->
        AstBind binder (AstClosure update ccs free args (rewriteExpr body) typeReps deadEnd)
    rewriteArgs con args = case args of
      [a0, a1, AstVar var, a3, a4, a5, a6]
        | isSrcLocCon con ->
            case Map.lookup (srcLocIdentKey var) replMap of
              Just ident -> [a0, a1, AstVar ident, a3, a4, a5, a6]
              Nothing -> args
      _ -> args
    rewriteExpr expr = case expr of
      AstCon con args reps -> AstCon con (rewriteArgs con args) reps
      AstCase scrut binder ty alts ->
        AstCase (rewriteExpr scrut) binder ty
          [AstAlt c bs (rewriteExpr rhs) | AstAlt c bs rhs <- alts]
      AstLet noEscape binds body ->
        AstLet noEscape (map rewriteBind binds) (rewriteExpr body)
      AstLetNoEscape noEscape binds body ->
        AstLetNoEscape noEscape (map rewriteBind binds) (rewriteExpr body)
      AstTick tick body -> AstTick tick (rewriteExpr body)
      _ -> expr
    finalItems
      | null needs = docItems
      | otherwise =
          rewritten ++ addrItems
            ++ [AstBindGroup False thunkBinds | not (null thunkBinds)]
    mintAddrs taken [] = ([], Map.empty, taken)
    mintAddrs taken (target : rest) =
      case Map.lookup target (sliStrings idx) of
        Nothing -> mintAddrs taken rest
        Just (binder, bytes) -> case hexDecodeBytes bytes of
          Nothing -> mintAddrs taken rest
          Just raw ->
            let base = identName (binderIdent binder) ++ "$srclocFile"
                (name, taken') =
                  mintName taken (identUnit (binderIdent binder))
                    (identModule (binderIdent binder)) base
                ident = AstIdent BindingEntity (identUnit (binderIdent binder))
                  (identModule (binderIdent binder)) "v" name Nothing Nothing
                item = AstString
                  (AstBinder ident [AstRep "addr"] (Just False))
                  (hexEncodeBytes (normalizeNixStoreLibraryPath raw))
                (restItems, restIds, taken'') = mintAddrs taken' rest
            in (item : restItems, Map.insert target ident restIds, taken'')
    mintName taken unit modul base = (freshName, Set.insert freshKey taken)
      where
        nameOf n = if n == (0 :: Int) then base else base ++ show n
        keyOf n = srcLocIdentKey
          (AstIdent BindingEntity unit modul "v" (nameOf n) Nothing Nothing)
        firstFree n
          | keyOf n `Set.member` taken = firstFree (n + 1)
          | otherwise = n
        fresh = firstFree 0
        freshName = nameOf fresh
        freshKey = keyOf fresh
    (thunkBinds, replMap) = mintThunks taken1 needs
    mintThunks taken0' requests = go taken0' requests [] Map.empty
      where
        go _takenNow [] bindsAcc replAcc = (reverse bindsAcc, replAcc)
        go takenNow ((fileKey, target, isDirect) : rest) bindsAcc replAcc
          | Map.member fileKey replAcc = go takenNow rest bindsAcc replAcc
          | isDirect = case Map.lookup target addrIds of
              Just ident -> go takenNow rest bindsAcc (Map.insert fileKey ident replAcc)
              Nothing -> go takenNow rest bindsAcc replAcc
          | otherwise = case mintThunk takenNow target fileKey of
              Just (bind@(AstBind binder _), taken') ->
                go taken' rest (bind : bindsAcc)
                  (Map.insert fileKey (binderIdent binder) replAcc)
              Nothing -> go takenNow rest bindsAcc replAcc
    mintThunk taken target fileKey =
      case Map.lookup fileKey (sliBinds idx) of
        Just (AstBind thunkBinder (AstClosure update ccs free args body typeReps deadEnd))
          | null free
          , null args
          , Just _ <- unpackFunOf body
          , Just addrIdent <- Map.lookup target addrIds ->
              let replaced = replaceVarInExpr target addrIdent body
              in if replaced == body
                then Nothing
                else
                  let base = identName (binderIdent thunkBinder) ++ "$srclocThunk"
                      (name, taken') =
                        mintName taken (identUnit (binderIdent thunkBinder))
                          (identModule (binderIdent thunkBinder)) base
                      ident = AstIdent BindingEntity
                        (identUnit (binderIdent thunkBinder))
                        (identModule (binderIdent thunkBinder)) "v" name Nothing Nothing
                      synth = AstBind
                        (AstBinder ident (binderReps thunkBinder) (Just False))
                        (AstClosure update ccs [] [] replaced typeReps deadEnd)
                  in Just (synth, taken')
        _ -> Nothing


-- Note [W179 order-preserving nub and taken-key set]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'Data.List.nub' compares every element against every kept element
-- (O(n^2)) and the minted-name 'taken' list was probed with 'elem' once
-- per candidate suffix, so a document with many SrcLoc uses or many
-- top-level bindings paid O(needs * bindings).  'ordNub' keeps the first
-- occurrence of each element in input order (exactly what 'nub' returns)
-- through a 'Set' of seen keys (O(n log n)), and 'taken' is a 'Set' whose
-- membership answers are identical to the list's.  Output order and
-- minted names are therefore unchanged; only CPU time moves.

-- | 'nub' in O(n log n); first occurrences, input order.
-- See Note [W179 order-preserving nub and taken-key set].
ordNub :: Ord a => [a] -> [a]
ordNub = go Set.empty
  where
    go _ [] = []
    go seen (x : xs)
      | x `Set.member` seen = go seen xs
      | otherwise = x : go (Set.insert x seen) xs
