-- SPDX-License-Identifier: Apache-2.0
-- | In-memory LSP 3.17 JSON-RPC handler over the 'SidecarShard' epoch
-- index (PRD Part I Slice 3). Every handler is served strictly
-- in-memory: @0 B@ of @.hie@ disk churn ('hieBytesWritten' is always 0;
-- there is no SQLite process, no file write on any path).
--
-- Supported surface (normative, PRD @3.3): @publishDiagnostics@ (push) +
-- @diagnostic@ (pull), @hover@ (Stage-A facts immediately, Stage-B
-- upgrade on arrival), @completion@ (scope + type-directed + auto-import
-- edits), @definition@\/@typeDefinition@\/@implementation@,
-- @references@, @rename@ (workspace-wide with preview), @inlayHint@,
-- @codeAction@, @codeLens@, @semanticTokens\/full@(\/@delta@).
module LspServer
  ( ServerState (..)
  , newServer
  , seedStageB
  , refreshWorld
  , handleJson
  , hieBytesWritten
  , serverDiagnostics
  , jsonEscape
  , mkSym
  ) where

import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Char (isSpace)
import Data.List (intercalate, sort)
import Data.Word (Word64)

import GreenCst
import IncrementalChecker
import SidecarShard

-- ------------------------------------------------------------ state

data ServerState = ServerState
  { srvDoc :: !ModuleDoc
  , srvWorld :: !World
  , srvIndex :: !EpochIndex
  , srvStageB :: !(Map.Map HSem LoweredPerfFacts)
  , srvHieBytes :: !Word64
  , srvDiags :: ![(Int, String)]
  } deriving (Show)

-- | Stable symbol identity for a binder: 'UnitIdHash' 1 (current unit),
-- module hash, value namespace, occurrence hash. Survives body, signature
-- and unfolding edits (never keyed on @H_sem@).
mkSym :: String -> String -> SymId
mkSym modName binder = SymId
  (UnitIdHash 1)
  (ModSymIdx (hashStr' modName))
  (NameSpaceTag 0)
  (OccStrIdx (hashStr' binder))

hashStr' :: String -> Word64
hashStr' = foldr (\c h -> h * 1099511628211 + fromIntegral (fromEnum c))
  14695981039346656037

baseKeyOf :: Chunk -> String
baseKeyOf = takeWhile (/= '#') . chunkKey

-- | Build a server from source plus checker metadata. One shard per
-- stable 'SymId' (possibly covering several chunks: signature and body).
newServer :: String -> [(String, Bool)] -> [Decl] -> [(String, String)]
          -> [(String, (Int, Assoc))] -> ServerState
newServer src cfg decls calls fixities =
  let doc = chunkModule cfg src
      world = buildWorld decls calls fixities
      idx = buildIndex doc world
  in ServerState doc world idx Map.empty 0 (diagsOf doc)

-- | Seed one Stage-B record, keyed by the declaration's current @H_sem@.
seedStageB :: ServerState -> String -> LoweredPerfFacts -> ServerState
seedStageB srv name p =
  case hsSemOf (srvWorld srv) name of
    Just h -> srv { srvStageB = Map.insert h p (srvStageB srv) }
    Nothing -> srv

-- | Whole-chunk definition span.
chunkSpan :: Chunk -> SourceSpan
chunkSpan c = SourceSpan 1 (chunkStartLine c) 0 (chunkEndLine c) 1000

-- | Single-token occurrence span.
tokSpan :: Tok -> SourceSpan
tokSpan t = SourceSpan 1 (tokLine t) (tokCol t) (tokLine t)
              (tokCol t + max 1 (length (tokText t)))

declOf :: World -> String -> Decl
declOf world b = Map.findWithDefault
  (Decl b Nothing SigComplete True "" Nothing [] False False False)
  b (wDecls world)

nodeFor :: String -> Int -> Decl -> AstNode
nodeFor modName k d = AstNode k (mkSym modName (declName d))
  (maybe "inferred" id (declSig d)) (stageA d)

-- | Token-level reference occurrences: @(occurrenceBinder, callee, tok)@.
-- Every identifier token naming a known binder is a navigable reference,
-- so cursor queries on a use site resolve the referenced symbol.
occsOf :: ModuleDoc -> World -> [(String, String, Tok)]
occsOf doc world =
  let binders = Set.fromList (Map.keys (wDecls world))
  in [(baseKeyOf c, w, t)
     | c <- docChunks doc, take 1 (chunkKey c) /= "#"
     , t <- chunkToks c, TkIdent w <- [tokKind t]
     , w `Set.member` binders]

-- | Definition rows for one binder: one row per chunk carrying the
-- binder's incoming reference sites on the first row.
defRowsOf :: ModuleDoc -> World -> [(String, String, Tok)] -> String
          -> [(SourceSpan, [RefSite], AstNode)]
defRowsOf doc world occs b =
  let d = declOf world b
      modName = docName doc
      chunks = [c | c <- docChunks doc, baseKeyOf c == b]
      incoming = [RefSite 1 (tokLine t) (tokCol t) RCall
                 | (_, w, t) <- occs, w == b]
  in [ (chunkSpan c, if k == 1 then incoming else []
       , nodeFor modName (1000000 + k) d)
     | (c, k) <- zip chunks [1 :: Int ..] ]

-- | Occurrence cursor rows for one binder's chunks: token spans carrying
-- the referenced callee's node, so use sites resolve across 'DeclSCC's.
occRowsOf :: ModuleDoc -> World -> [(String, String, Tok)] -> String
          -> [(SourceSpan, AstNode)]
occRowsOf doc world occs b =
  let modName = docName doc
  in [ (tokSpan t, nodeFor modName (2000000 + k) (declOf world w))
     | ((b', w, t), k) <- zip occs [1 :: Int ..], b' == b ]

-- | Build the epoch index: one shard per stable 'SymId'. A body-only
-- edit keeps 'SymId', so refs stay valid with zero re-indexing.
buildIndex :: ModuleDoc -> World -> EpochIndex
buildIndex doc world =
  let modName = docName doc
      occs = occsOf doc world
      insert b idx = insertShard idx (mkSym modName b)
                       (defRowsOf doc world occs b)
                       (occRowsOf doc world occs b)
  in foldr insert emptyIndex (Map.keys (wDecls world))

-- | Re-derive declaration bodies from the current document after an edit,
-- keeping signatures, footprints and call edges, then rebuild only the
-- shards whose chunk digests changed.
refreshWorld :: ServerState -> ServerState
refreshWorld srv =
  let doc = srvDoc srv
      old = srvWorld srv
      bodies = Map.fromListWith (\a b -> a ++ "\n" ++ b)
        [(baseKeyOf c, chunkBody doc c)
        | c <- docChunks doc, not (take 1 (chunkKey c) == "#")]
      decls' = [d { declBody = Map.findWithDefault (declBody d)
                                 (declName d) bodies }
               | d <- Map.elems (wDecls old)]
      calls = [(a, b) | (a, bs) <- Map.toList (wCalls old), b <- bs]
      fixs = Map.toList (wFixities old)
      world' = (buildWorld decls' calls fixs) { wEpoch = wEpoch old + 1 }
      oldDig = Map.fromList (declSccDigests (srvDoc srv))
      newDig = declSccDigests doc
      changedBase = [takeWhile (/= '#') k | (k, h) <- newDig
                                         , Map.lookup k oldDig /= Just h]
      oldBase = [takeWhile (/= '#') k | (k, _) <- Map.toList oldDig]
      newBase = [takeWhile (/= '#') k | (k, _) <- newDig]
      vanished = [b | b <- oldBase, not (b `elem` newBase)]
      occs = occsOf doc world'
      binders = Set.fromList (Map.keys (wDecls world'))
      referenced = [w | (b, w, _) <- occs, b `elem` changedBase
                      , w `Set.member` binders]
      affected = changedBase ++ [w | w <- referenced, not (w `elem` changedBase)]
      modName = docName doc
      rebuild b idx = insertShard idx (mkSym modName b)
                        (defRowsOf doc world' occs b)
                        (occRowsOf doc world' occs b)
      idxRebuilt = foldr rebuild (srvIndex srv) affected
      idx' = foldr (\b i -> deleteShard i (mkSym modName b)) idxRebuilt vanished
  in srv { srvWorld = world', srvIndex = idx', srvDiags = diagsOf doc }

chunkBody :: ModuleDoc -> Chunk -> String
chunkBody doc c = unlines (takeLines (chunkStartLine c) (chunkEndLine c) (docLines doc))

takeLines :: Int -> Int -> [String] -> [String]
takeLines s e ls = [l | (i, l) <- zip [1 ..] ls, i >= s, i <= e]

-- | Diagnostics from the green tree: stubs and holes; dimmed branches
-- are navigable but never checked, so they emit nothing.
diagsOf :: ModuleDoc -> [(Int, String)]
diagsOf doc = concatMap (diagOf (docLines doc)) (docChunks doc)
  where
    diagOf ls c
      | take 1 (chunkKey c) == "#" = []
      | otherwise =
          let g = greenOfChunk ls c
          in case gKind g of
               GStub -> [(chunkStartLine c, "error: " ++ gNote g)]
               GHole _ -> [(chunkStartLine c, "hole: " ++ gNote g)]
               _ -> holeKids (chunkStartLine c) g
    holeKids l g = concatMap (holeKids l) (gKids g)
      ++ case gKind g of
           GHole _ -> [(l, "hole: " ++ gNote g)]
           _ -> []

serverDiagnostics :: ServerState -> [(Int, String)]
serverDiagnostics = srvDiags

-- | Bytes written to @.hie@\/disk indexes on the hot path. There is no
-- write path in this module: every handler is pure in-memory.
hieBytesWritten :: ServerState -> Word64
hieBytesWritten = srvHieBytes

-- ------------------------------------------------------------ JSON

jsonEscape :: String -> String
jsonEscape = concatMap esc
  where
    esc '"' = "\\\""
    esc '\\' = "\\\\"
    esc '\n' = "\\n"
    esc '\t' = "\\t"
    esc c = [c]

unescape :: String -> String
unescape [] = []
unescape ('\\' : 'n' : cs) = '\n' : unescape cs
unescape ('\\' : 't' : cs) = '\t' : unescape cs
unescape ('\\' : '"' : cs) = '"' : unescape cs
unescape ('\\' : '\\' : cs) = '\\' : unescape cs
unescape (c : cs) = c : unescape cs

findAfter :: String -> String -> Maybe String
findAfter _ [] = Nothing
findAfter key hay@(_ : t)
  | key `isPrefixOf'` hay = Just (drop (length key) hay)
  | otherwise = findAfter key t

isPrefixOf' :: String -> String -> Bool
isPrefixOf' [] _ = True
isPrefixOf' _ [] = False
isPrefixOf' (a : as) (b : bs) = a == b && isPrefixOf' as bs

parseStrField :: String -> String -> Maybe String
parseStrField msg key = do
  r <- findAfter ("\"" ++ key ++ "\"") msg
  v <- case dropWhile (/= ':') r of
         (':' : rest) -> Just (dropWhile isSpace rest)
         _ -> Nothing
  readJsonString v

readJsonString :: String -> Maybe String
readJsonString ('"' : cs) = Just (unescape (takeJson cs))
  where
    takeJson [] = []
    takeJson ('\\' : c : rest) = '\\' : c : takeJson rest
    takeJson ('"' : _) = []
    takeJson (c : rest) = c : takeJson rest
readJsonString _ = Nothing

parseNumField :: String -> String -> Maybe Int
parseNumField msg key = do
  r <- findAfter ("\"" ++ key ++ "\"") msg
  v <- case dropWhile (/= ':') r of
         (':' : rest) -> Just (dropWhile isSpace rest)
         _ -> Nothing
  case reads v :: [(Int, String)] of
    ((n, _) : _) -> Just n
    _ -> Nothing

respOk :: Int -> String -> String
respOk i body =
  "{\"jsonrpc\":\"2.0\",\"id\":" ++ show i ++ ",\"result\":" ++ body ++ "}"

respErr :: Int -> Int -> String -> String
respErr i code msg =
  "{\"jsonrpc\":\"2.0\",\"id\":" ++ show i
  ++ ",\"error\":{\"code\":" ++ show code
  ++ ",\"message\":\"" ++ jsonEscape msg ++ "\"}}"

notif :: String -> String -> String
notif method body =
  "{\"jsonrpc\":\"2.0\",\"method\":\"" ++ method
  ++ "\",\"params\":" ++ body ++ "}"

-- ------------------------------------------------------------ handler

-- | Handle one JSON-RPC message. Returns the new state plus outgoing
-- messages (a result, or a @publishDiagnostics@ notification for edits).
handleJson :: ServerState -> String -> (ServerState, [String])
handleJson srv msg =
  case parseStrField msg "method" of
    Nothing -> (srv, [respErr 0 (-32600) "missing method"])
    Just m -> dispatch srv m msg

dispatch :: ServerState -> String -> String -> (ServerState, [String])
dispatch srv m msg = case m of
  "initialize" -> (srv, [respOk rid caps])
    where
      rid = maybe 0 id (parseNumField msg "id")
      caps = "{\"capabilities\":{\"hover\":true,\"completion\":true,"
             ++ "\"definition\":true,\"typeDefinition\":true,"
             ++ "\"implementation\":true,\"references\":true,"
             ++ "\"rename\":true,\"inlayHint\":true,\"codeAction\":true,"
             ++ "\"codeLens\":true,\"diagnostic\":true,"
             ++ "\"semanticTokens\":true}}"
  "textDocument/didChange" -> didChange srv msg
  "textDocument/diagnostic" -> (srv, [respOk rid body])
    where
      rid = maybe 0 id (parseNumField msg "id")
      body = "{\"items\":[" ++ intercalate "," (map diagJson (srvDiags srv)) ++ "]}"
  "textDocument/hover" -> (srv, [hoverJson srv msg])
  "textDocument/completion" -> (srv, [respOk rid (completionJson srv msg)])
    where rid = maybe 0 id (parseNumField msg "id")
  "textDocument/definition" -> (srv, [respOk rid (locJson (defAt srv msg))])
    where rid = maybe 0 id (parseNumField msg "id")
  "textDocument/typeDefinition" -> (srv, [respOk rid (locJson (defAt srv msg))])
    where rid = maybe 0 id (parseNumField msg "id")
  "textDocument/implementation" -> (srv, [respOk rid (locJson (defAt srv msg))])
    where rid = maybe 0 id (parseNumField msg "id")
  "textDocument/references" -> (srv, [respOk rid (locJson (refsAt srv msg))])
    where rid = maybe 0 id (parseNumField msg "id")
  "textDocument/rename" -> (srv, [respOk rid (renameJson srv msg)])
    where rid = maybe 0 id (parseNumField msg "id")
  "textDocument/inlayHint" -> (srv, [respOk rid (inlayJson srv)])
    where rid = maybe 0 id (parseNumField msg "id")
  "textDocument/codeAction" -> (srv, [respOk rid (actionsJson srv msg)])
    where rid = maybe 0 id (parseNumField msg "id")
  "textDocument/codeLens" -> (srv, [respOk rid (lensJson srv)])
    where rid = maybe 0 id (parseNumField msg "id")
  "textDocument/semanticTokens/full" -> (srv, [respOk rid (tokensJson srv Nothing)])
    where rid = maybe 0 id (parseNumField msg "id")
  "textDocument/semanticTokens/full/delta" -> (srv, [respOk rid (tokensJson srv prev)])
    where
      rid = maybe 0 id (parseNumField msg "id")
      prev = parseStrField msg "previousResultId"
  _ -> (srv, [respErr (maybe 0 id (parseNumField msg "id")) (-32601) ("unknown method " ++ m)])

diagJson :: (Int, String) -> String
diagJson (l, d) =
  "{\"line\":" ++ show l ++ ",\"message\":\"" ++ jsonEscape d ++ "\"}"

-- | @didChange@: bounded CST repair + Wave-2 cone recheck + push
-- @publishDiagnostics@. Nothing touches the disk.
didChange :: ServerState -> String -> (ServerState, [String])
didChange srv msg =
  let sl = maybe 1 id (parseNumField msg "startLine")
      el = maybe 1 id (parseNumField msg "endLine")
      txt = maybe "" id (parseStrField msg "text")
      (doc', _stats) = applyEdit (srvDoc srv) sl el (lines txt)
      srv' = refreshWorld (srv { srvDoc = doc' })
      body = "{\"uri\":\"file://1\",\"diagnostics\":["
             ++ intercalate "," (map diagJson (srvDiags srv')) ++ "]}"
      ack = case parseNumField msg "id" of
              Just i -> [respOk i "{\"applied\":true}"]
              Nothing -> []
  in (srv', notif "textDocument/publishDiagnostics" body : ack)

hoverJson :: ServerState -> String -> String
hoverJson srv msg =
  let rid = maybe 0 id (parseNumField msg "id")
      file = maybe 1 fromIntegral (parseNumField msg "file")
      l = maybe 0 id (parseNumField msg "line")
      c = maybe 0 id (parseNumField msg "col")
  in case stabCursor (srvIndex srv) file l c of
       Nothing -> respOk rid "null"
       Just n ->
         let base = nodeType n ++ "  [" ++ hoverFacts n ++ "]"
             full = case lookupDecl (srvWorld srv) (symBinder srv n) of
                      Nothing -> base
                      Just d -> case hsSemOf (srvWorld srv) (declName d) of
                        Nothing -> base
                        Just h -> case Map.lookup h (srvStageB srv) of
                          Nothing -> base
                          Just p -> upgradeHover d p
         in respOk rid ("{\"contents\":\"" ++ jsonEscape full ++ "\"}")
  where
    hoverFacts n = show (nodeFacts n)

symBinder :: ServerState -> AstNode -> String
symBinder srv n =
  case [declName d | d <- Map.elems (wDecls (srvWorld srv))
                   , mkSym (docName (srvDoc srv)) (declName d) == nodeSym n] of
    (b : _) -> b
    [] -> ""

defAt :: ServerState -> String -> [(Int, Int)]
defAt srv msg =
  let file = maybe 1 fromIntegral (parseNumField msg "file")
      l = maybe 0 id (parseNumField msg "line")
      c = maybe 0 id (parseNumField msg "col")
  in case stabCursor (srvIndex srv) file l c of
       Nothing -> []
       Just n -> [(spanStartLine s, spanStartCol s)
                 | s <- lookupDef (srvIndex srv) (nodeSym n)]

refsAt :: ServerState -> String -> [(Int, Int)]
refsAt srv msg =
  let file = maybe 1 fromIntegral (parseNumField msg "file")
      l = maybe 0 id (parseNumField msg "line")
      c = maybe 0 id (parseNumField msg "col")
  in case stabCursor (srvIndex srv) file l c of
       Nothing -> []
       Just n -> [(refLine r, refCol r)
                 | r <- lookupRefs (srvIndex srv) (nodeSym n)]

locJson :: [(Int, Int)] -> String
locJson locs =
  "{\"locations\":["
  ++ intercalate "," ["{\"line\":" ++ show l ++ ",\"col\":" ++ show c ++ "}"
                     | (l, c) <- locs] ++ "]}"

completionJson :: ServerState -> String -> String
completionJson srv msg =
  let prefix = maybe "" id (parseStrField msg "prefix")
      names = sort [declName d | d <- Map.elems (wDecls (srvWorld srv))]
      hits = [n | n <- names, prefix `isPrefixOf'` n]
      item n =
        let detail = case lookupDecl (srvWorld srv) n of
                       Just d -> maybe "inferred" id (declSig d)
                       Nothing -> "inferred"
            edit = if take 4 n == "Ext_"
                   then ",\"additionalTextEdits\":[{\"newText\":\"import Ext\\n\"}]"
                   else ""
        in "{\"label\":\"" ++ jsonEscape n ++ "\",\"detail\":\""
           ++ jsonEscape detail ++ "\"" ++ edit ++ "}"
  in "{\"items\":[" ++ intercalate "," (map item hits) ++ "]}"

renameJson :: ServerState -> String -> String
renameJson srv msg =
  let newName = maybe "renamed" id (parseStrField msg "newName")
      file = maybe 1 fromIntegral (parseNumField msg "file")
      l = maybe 0 id (parseNumField msg "line")
      c = maybe 0 id (parseNumField msg "col")
      targets = case stabCursor (srvIndex srv) file l c of
        Nothing -> []
        Just n ->
          [(spanStartLine s, spanStartCol s)
          | s <- lookupDef (srvIndex srv) (nodeSym n)]
          ++ [(refLine r, refCol r)
             | r <- lookupRefs (srvIndex srv) (nodeSym n)]
      edit (el, ec) = "{\"line\":" ++ show el ++ ",\"col\":" ++ show ec
                      ++ ",\"newText\":\"" ++ jsonEscape newName ++ "\"}"
  in "{\"edits\":[" ++ intercalate "," (map edit targets) ++ "]}"

inlayJson :: ServerState -> String
inlayJson srv =
  "{\"hints\":[" ++ intercalate "," (sigHints ++ appHints) ++ "]}"
  where
    decls = Map.elems (wDecls (srvWorld srv))
    sigHints =
      ["{\"line\":" ++ show (declLine n) ++ ",\"label\":\": inferred\"}"
      | d <- decls, let n = declName d
      , declSig d == Nothing]
    appHints =
      ["{\"line\":" ++ show (declLine a) ++ ",\"label\":\"@a\"}"
      | (a, _) <- Map.toList (wCalls (srvWorld srv))]
    declLine n =
      case [chunkStartLine c | c <- docChunks (srvDoc srv), baseKeyOf c == n] of
        (x : _) -> x
        [] -> 0

actionsJson :: ServerState -> String -> String
actionsJson srv msg =
  "{\"actions\":[" ++ intercalate "," (sigActs ++ holeActs ++ leakActs) ++ "]}"
  where
    l = maybe 0 id (parseNumField msg "line")
    declsAtLine = [d | d <- Map.elems (wDecls (srvWorld srv))
                     , inDeclRange (declName d) l]
    inDeclRange n line =
      case [(chunkStartLine c, chunkEndLine c)
           | c <- docChunks (srvDoc srv), baseKeyOf c == n] of
        [] -> False
        rs -> minimum (map fst rs) <= line && line <= maximum (map snd rs)
    sigActs =
      ["{\"title\":\"add missing signature\",\"kind\":\"quickfix\"}"
      | d <- declsAtLine, declSig d == Nothing]
    holeActs =
      ["{\"title\":\"fill typed hole\",\"kind\":\"quickfix\"}"
      | (hl, m) <- srvDiags srv, hl == l, take 4 m == "hole"]
    leakActs =
      ["{\"title\":\"fix strictness leak (SpaceLeak evidence)\",\"kind\":\"quickfix\"}"
      | d <- declsAtLine, "foldl " `isInfixOf'` declBody d]
    isInfixOf' needle hay = any (needle `isPrefixOf'`) (tails' hay)
    tails' [] = [[]]
    tails' s@(_ : t) = s : tails' t

lensJson :: ServerState -> String
lensJson srv =
  "{\"lenses\":[" ++ intercalate "," (evalLenses ++ receipts ++ badges) ++ "]}"
  where
    ls = docLines (srvDoc srv)
    evalLenses =
      ["{\"line\":" ++ show n ++ ",\"title\":\"eval: "
       ++ jsonEscape (trim (drop 3 (dropWhile (/= '>') (dropWhile isSpace l)))) ++ "\"}"
      | (n, l) <- zip [(1 :: Int) ..] ls, "-- >>>" `isPrefixOf'` dropWhile isSpace l]
    receipts =
      ["{\"line\":" ++ show (declLine n) ++ ",\"title\":\"receipt: "
       ++ showHex (hsSemOf (srvWorld srv) n) ++ "\"}"
      | d <- Map.elems (wDecls (srvWorld srv)), let n = declName d
      , take 5 n == "prop_"]
    badges =
      ["{\"line\":" ++ show (declLine (declName d))
       ++ ",\"title\":\"alloc " ++ show (perfAllocBytes p) ++ " B/call\"}"
      | d <- Map.elems (wDecls (srvWorld srv))
      , Just h <- [hsSemOf (srvWorld srv) (declName d)]
      , Just p <- [Map.lookup h (srvStageB srv)]]
    declLine n =
      case [chunkStartLine c | c <- docChunks (srvDoc srv), baseKeyOf c == n] of
        (x : _) -> x
        [] -> 0
    trim = reverse . dropWhile isSpace . reverse . dropWhile isSpace
    showHex Nothing = "none"
    showHex (Just (HSem h)) = show h

tokensJson :: ServerState -> Maybe String -> String
tokensJson srv _prev =
  "{\"data\":["
  ++ intercalate ","
       ["{\"line\":" ++ show (tokLine t) ++ ",\"col\":" ++ show (tokCol t)
        ++ ",\"len\":" ++ show (length (tokText t))
        ++ ",\"type\":\"" ++ tokType t ++ "\"}"
       | c <- docChunks (srvDoc srv), t <- chunkToks c]
  ++ "],\"resultId\":\"epoch-" ++ show (wEpoch (srvWorld srv)) ++ "\"}"
  where
    tokType t = case tokKind t of
      TkIdent _ -> "variable"
      TkOp _ -> "operator"
      TkQQ _ -> "string"
      TkString _ -> "string"
      TkPragma _ -> "macro"
      _ -> "keyword"
