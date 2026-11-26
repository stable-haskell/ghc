-- SPDX-License-Identifier: Apache-2.0
-- | In-memory LSP 3.17 JSON-RPC handler over the 'SidecarShard' epoch
-- index (PRD Part I Slice 3). Every handler is served strictly
-- in-memory: @0 B@ of @.hie@ disk churn ('hieBytesWritten' is always 0;
-- there is no SQLite process, no file write on any path).
--
-- Requests are decoded by a total 'JVal' recursive-descent parser (see
-- Note [JSON-RPC parsing]); malformed input is answered with @-32700@
-- and never crashes the handler. Responses use LSP 3.17 shapes,
-- including delta-encoded semantic tokens (see
-- Note [Semantic tokens delta encoding]).
--
-- Supported surface (normative, PRD @3.3): @publishDiagnostics@ (push) +
-- @diagnostic@ (pull), @hover@ (Stage-A facts immediately, Stage-B
-- upgrade on arrival), @completion@ (scope names with signature detail
-- plus qualifier-driven auto-import edits only), @definition@\/
-- @typeDefinition@\/@implementation@, @references@, @rename@
-- (workspace-wide with preview), @inlayHint@, @codeAction@ (hole fill,
-- missing signature, and data-driven strictness rewrites only),
-- @codeLens@, @semanticTokens\/full@(\/@delta@).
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
import qualified Data.Sequence as Seq
import qualified Data.Set as Set
import Data.Char (chr, isDigit, isSpace, ord)
import Data.List (intercalate, isPrefixOf, sort, sortBy)
import Data.Maybe (fromMaybe)
import Data.Ord (comparing)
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
  (fromMaybe "inferred" (declSig d)) (stageA d)

-- Note [Occurrence grouping]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'buildIndex' and 'refreshWorld' group token occurrences once with
-- 'Map.fromListWith' (by chunk binder for use-site rows, by callee for
-- incoming reference sites; per-key insertion order is restored with
-- 'reverse') instead of rescanning the occurrence list per binder
-- (@O(B*O)@). Membership tests over changed\/vanished\/referenced sets
-- use 'Set' rather than 'elem'. Chunk bodies slice a 'Data.Sequence'
-- line lookup built once per 'refreshWorld' call (see 'chunkBody'), not
-- a per-chunk rescan of 'docLines'.
--
-- See Note [Occurrence grouping] at 'buildIndex' and 'refreshWorld'.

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
-- binder's incoming reference sites on the first row. Incoming sites are
-- passed in pre-grouped by callee (see Note [Occurrence grouping]).
defRowsOf :: ModuleDoc -> World -> Map.Map String [(String, Tok)] -> String
          -> [(SourceSpan, [RefSite], AstNode)]
defRowsOf doc world byCallee b =
  let d = declOf world b
      modName = docName doc
      chunks = [c | c <- docChunks doc, baseKeyOf c == b]
      incoming = [RefSite 1 (tokLine t) (tokCol t) RCall
                 | (_, t) <- Map.findWithDefault [] b byCallee]
  in [ (chunkSpan c, if k == 1 then incoming else []
       , nodeFor modName (1000000 + k) d)
     | (c, k) <- zip chunks [(1 :: Int) ..] ]

-- | Occurrence cursor rows for one binder's chunks: token spans carrying
-- the referenced callee's node, so use sites resolve across 'DeclSCC's.
-- Chunk occurrences are passed in pre-grouped (see
-- Note [Occurrence grouping]); row numbers restart per binder and are
-- internal only.
occRowsOf :: ModuleDoc -> World -> [(String, Tok)]
          -> [(SourceSpan, AstNode)]
occRowsOf doc world chunkOccs =
  let modName = docName doc
  in [ (tokSpan t, nodeFor modName (2000000 + k) (declOf world w))
     | ((w, t), k) <- zip chunkOccs [(1 :: Int) ..] ]

-- | Build the epoch index: one shard per stable 'SymId'. A body-only
-- edit keeps 'SymId', so refs stay valid with zero re-indexing.
-- See Note [Occurrence grouping].
buildIndex :: ModuleDoc -> World -> EpochIndex
buildIndex doc world =
  let modName = docName doc
      occs = occsOf doc world
      byChunk = Map.map reverse
        (Map.fromListWith (++) [(b, [(w, t)]) | (b, w, t) <- occs])
      byCallee = Map.map reverse
        (Map.fromListWith (++) [(w, [(b, t)]) | (b, w, t) <- occs])
      insert b idx = insertShard idx (mkSym modName b)
                       (defRowsOf doc world byCallee b)
                       (occRowsOf doc world
                         (Map.findWithDefault [] b byChunk))
  in foldr insert emptyIndex (Map.keys (wDecls world))

-- | Re-derive declaration bodies from the current document after an edit,
-- keeping signatures, footprints and call edges, then rebuild only the
-- shards whose chunk digests changed.
-- See Note [Occurrence grouping].
refreshWorld :: ServerState -> ServerState
refreshWorld srv =
  let doc = srvDoc srv
      old = srvWorld srv
      lineSeq = Seq.fromList (docLines doc)
      bodies = Map.fromListWith (\a b -> a ++ "\n" ++ b)
        [(baseKeyOf c, chunkBody lineSeq c)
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
      newBaseSet = Set.fromList [takeWhile (/= '#') k | (k, _) <- newDig]
      changedSet = Set.fromList changedBase
      vanished = [b | b <- oldBase, not (b `Set.member` newBaseSet)]
      occs = occsOf doc world'
      byChunk = Map.map reverse
        (Map.fromListWith (++) [(b, [(w, t)]) | (b, w, t) <- occs])
      byCallee = Map.map reverse
        (Map.fromListWith (++) [(w, [(b, t)]) | (b, w, t) <- occs])
      binders = Set.fromList (Map.keys (wDecls world'))
      referenced = orderedNub
        [w | (b, w, _) <- occs
           , b `Set.member` changedSet
           , w `Set.member` binders]
      affected = changedBase
        ++ [w | w <- referenced, not (w `Set.member` changedSet)]
      modName = docName doc
      rebuild b idx = insertShard idx (mkSym modName b)
                        (defRowsOf doc world' byCallee b)
                        (occRowsOf doc world'
                          (Map.findWithDefault [] b byChunk))
      idxRebuilt = foldr rebuild (srvIndex srv) affected
      idx' = foldr (\b i -> deleteShard i (mkSym modName b)) idxRebuilt vanished
  in srv { srvWorld = world', srvIndex = idx', srvDiags = diagsOf doc }

-- | Order-preserving duplicate removal via a 'Set' worklist.
orderedNub :: Ord a => [a] -> [a]
orderedNub = go Set.empty
  where
    go _ [] = []
    go seen (x : xs)
      | x `Set.member` seen = go seen xs
      | otherwise = x : go (Set.insert x seen) xs

-- | Slice one chunk's body out of the per-refresh line lookup (see
-- Note [Occurrence grouping]).
chunkBody :: Seq.Seq String -> Chunk -> String
chunkBody sq c = unlines (takeLines sq (chunkStartLine c) (chunkEndLine c))

-- | Fetch lines @[s..e]@ (1-based, inclusive) from the line lookup;
-- out-of-range lines decode as empty, so slicing is total.
takeLines :: Seq.Seq String -> Int -> Int -> [String]
takeLines sq s e = [lineAt sq i | i <- [s .. e]]

lineAt :: Seq.Seq String -> Int -> String
lineAt sq i = case Seq.lookup (i - 1) sq of
  Just l -> l
  Nothing -> ""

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
-- See Note [Zero HIE churn] in 'SidecarShard'.
hieBytesWritten :: ServerState -> Word64
hieBytesWritten = srvHieBytes

-- ------------------------------------------------------------ JSON

-- Note [JSON-RPC parsing]
-- ~~~~~~~~~~~~~~~~~~~~~~~
-- 'JVal' is a total recursive-descent JSON value parser over 'String':
-- objects, arrays, strings (including @\"@, @\\@, @\/@, @\b@, @\f@,
-- @\n@, @\r@, @\t@ and @\uXXXX@ escapes with surrogate-pair combination;
-- lone surrogates and raw control characters are refused), numbers (the
-- lexeme is preserved as text for 'jInt'), and @true@\/@false@\/@null@.
-- Every entry point returns 'Maybe': corrupt, truncated, or
-- trailing-garbage input yields 'Nothing' -- never a partial-function
-- crash. 'handleJson' parses the whole message and answers 'Nothing'
-- with @-32700@ (parse error), a missing or non-string @method@ with
-- @-32600@, and an unknown @method@ with @-32601@. Field lookup reads
-- @params@ first and falls back to the top level (see 'scopeOf'), so
-- handlers stay total on absent fields via 'fromMaybe' defaults.
-- 'renderJson' is the matching total renderer; 'jsonEscape' keeps its
-- historical escaping for the hand-built response strings below.
--
-- See Note [JSON-RPC parsing] at 'handleJson', 'dispatch', 'parseJson'
-- and 'renderJson'.

-- | Total JSON values: numbers keep their source lexeme for 'jInt'.
data JVal
  = JNull
  | JBool !Bool
  | JNum !String
  | JStr !String
  | JArr ![JVal]
  | JObj ![(String, JVal)]
  deriving (Eq, Show)

-- | Parse a whole message; trailing garbage is a parse failure.
-- See Note [JSON-RPC parsing].
parseJson :: String -> Maybe JVal
parseJson s = case parseValue (dropWhile isSpace s) of
  Just (v, rest) | all isSpace rest -> Just v
  _ -> Nothing

parseValue :: String -> Maybe (JVal, String)
parseValue s = case s of
  ('{' : cs) -> case parseMembers cs of
    Just (fs, rest) -> Just (JObj fs, rest)
    Nothing -> Nothing
  ('[' : cs) -> case parseElems cs of
    Just (vs, rest) -> Just (JArr vs, rest)
    Nothing -> Nothing
  ('"' : _) -> parseStrVal s
  ('t' : _) -> parseLit "true" (JBool True) s
  ('f' : _) -> parseLit "false" (JBool False) s
  ('n' : _) -> parseLit "null" JNull s
  ('-' : _) -> parseNum s
  (c : _) | isDigit c -> parseNum s
  _ -> Nothing

-- | Fixed literals demand a value delimiter (end of input, whitespace,
-- @,@, @]@, @}@ or @:@) after the keyword, so @trueX@ is refused.
parseLit :: String -> JVal -> String -> Maybe (JVal, String)
parseLit lit v s = case splitAt (length lit) s of
  (pre, rest)
    | pre == lit && delimOk rest -> Just (v, rest)
    | otherwise -> Nothing
  where
    delimOk :: String -> Bool
    delimOk [] = True
    delimOk (d : _) =
      d == ',' || d == ']' || d == '}' || d == ':' || isSpace d

parseNum :: String -> Maybe (JVal, String)
parseNum ('-' : cs) = parseUnsigned "-" cs
parseNum s@(c : _) | isDigit c = parseUnsigned "" s
parseNum _ = Nothing

parseUnsigned :: String -> String -> Maybe (JVal, String)
parseUnsigned sign s1 =
  let (ip, r1) = span isDigit s1
  in if null ip
     then Nothing
     else case parseFrac r1 of
       Nothing -> Nothing
       Just (fp, r2) -> case parseExpo r2 of
         Nothing -> Nothing
         Just (ep, r3) -> Just (JNum (sign ++ ip ++ fp ++ ep), r3)
  where
    parseFrac :: String -> Maybe (String, String)
    parseFrac ('.' : cs) =
      let (ds, r) = span isDigit cs
      in if null ds then Nothing else Just ('.' : ds, r)
    parseFrac r = Just ("", r)
    parseExpo :: String -> Maybe (String, String)
    parseExpo (e : cs) | e == 'e' || e == 'E' =
      let (sg, ds0) = case cs of
            ('+' : t) -> ("+", t)
            ('-' : t) -> ("-", t)
            _ -> ("", cs)
          (ds, r) = span isDigit ds0
      in if null ds then Nothing else Just (e : sg ++ ds, r)
    parseExpo r = Just ("", r)

parseStrVal :: String -> Maybe (JVal, String)
parseStrVal ('"' : cs) = case parseChars cs of
  Just (ch, rest) -> Just (JStr ch, rest)
  Nothing -> Nothing
parseStrVal _ = Nothing

-- | String body accumulator: characters are consed reversed and fixed up
-- once at the closing quote. Raw control characters are refused.
parseChars :: String -> Maybe (String, String)
parseChars = go []
  where
    go :: String -> String -> Maybe (String, String)
    go _ [] = Nothing
    go acc ('"' : cs) = Just (reverse acc, cs)
    go acc ('\\' : cs) = case parseEscape cs of
      Just (c, rest) -> go (c : acc) rest
      Nothing -> Nothing
    go acc (c : cs)
      | ord c < 0x20 = Nothing
      | otherwise = go (c : acc) cs

parseEscape :: String -> Maybe (Char, String)
parseEscape [] = Nothing
parseEscape ('"' : cs) = Just ('"', cs)
parseEscape ('\\' : cs) = Just ('\\', cs)
parseEscape ('/' : cs) = Just ('/', cs)
parseEscape ('b' : cs) = Just ('\b', cs)
parseEscape ('f' : cs) = Just ('\f', cs)
parseEscape ('n' : cs) = Just ('\n', cs)
parseEscape ('r' : cs) = Just ('\r', cs)
parseEscape ('t' : cs) = Just ('\t', cs)
parseEscape ('u' : cs) = parseUnicode cs
parseEscape _ = Nothing

-- | @\uXXXX@ escapes with surrogate-pair combination. Lone surrogates
-- are refused; every accepted code point is a valid 'Char'.
parseUnicode :: String -> Maybe (Char, String)
parseUnicode s = case splitHex 4 s of
  Just (w, rest)
    | w >= 0xD800 && w <= 0xDBFF -> case rest of
        ('\\' : 'u' : cs) -> case splitHex 4 cs of
          Just (w2, rest2) | w2 >= 0xDC00 && w2 <= 0xDFFF ->
            Just (chr (0x10000 + (w - 0xD800) * 0x400 + (w2 - 0xDC00)), rest2)
          _ -> Nothing
        _ -> Nothing
    | w >= 0xDC00 && w <= 0xDFFF -> Nothing
    | otherwise -> Just (chr w, rest)
  _ -> Nothing

-- | Exactly @n@ hex digits; anything else is a parse failure.
splitHex :: Int -> String -> Maybe (Int, String)
splitHex 0 s = Just (0, s)
splitHex n (c : cs) = case hexVal c of
  Just d -> case splitHex (n - 1) cs of
    Just (v, rest) -> Just (d * 16 ^ (n - 1) + v, rest)
    Nothing -> Nothing
  Nothing -> Nothing
splitHex _ [] = Nothing

hexVal :: Char -> Maybe Int
hexVal c
  | isDigit c = Just (ord c - ord '0')
  | c >= 'a' && c <= 'f' = Just (ord c - ord 'a' + 10)
  | c >= 'A' && c <= 'F' = Just (ord c - ord 'A' + 10)
  | otherwise = Nothing

parseMembers :: String -> Maybe ([(String, JVal)], String)
parseMembers s0 = case dropWhile isSpace s0 of
  ('}' : cs) -> Just ([], cs)
  s1 -> case parseStrVal s1 of
    Just (JStr k, r1) -> case dropWhile isSpace r1 of
      (':' : r2) -> case parseValue (dropWhile isSpace r2) of
        Just (v, r3) -> case dropWhile isSpace r3 of
          (',' : r4) -> case parseMembers r4 of
            Just (fs, r5) -> Just ((k, v) : fs, r5)
            Nothing -> Nothing
          ('}' : r4) -> Just ([(k, v)], r4)
          _ -> Nothing
        Nothing -> Nothing
      _ -> Nothing
    _ -> Nothing

parseElems :: String -> Maybe ([JVal], String)
parseElems s0 = case dropWhile isSpace s0 of
  (']' : cs) -> Just ([], cs)
  s1 -> case parseValue s1 of
    Just (v, r1) -> case dropWhile isSpace r1 of
      (',' : r2) -> case parseElems r2 of
        Just (vs, r3) -> Just (v : vs, r3)
        Nothing -> Nothing
      (']' : r2) -> Just ([v], r2)
      _ -> Nothing
    Nothing -> Nothing

-- | Total renderer matching the parser above (see
-- Note [JSON-RPC parsing]); control characters escape as @\u00XX@.
renderJson :: JVal -> String
renderJson JNull = "null"
renderJson (JBool True) = "true"
renderJson (JBool False) = "false"
renderJson (JNum s) = s
renderJson (JStr s) = renderStr s
renderJson (JArr vs) = "[" ++ intercalate "," (map renderJson vs) ++ "]"
renderJson (JObj fs) =
  "{" ++ intercalate "," [renderStr k ++ ":" ++ renderJson v | (k, v) <- fs]
  ++ "}"

renderStr :: String -> String
renderStr s = '"' : go s
  where
    go [] = "\""
    go (c : cs) = renderChar c ++ go cs

renderChar :: Char -> String
renderChar '"' = "\\\""
renderChar '\\' = "\\\\"
renderChar '\n' = "\\n"
renderChar '\r' = "\\r"
renderChar '\t' = "\\t"
renderChar '\b' = "\\b"
renderChar '\f' = "\\f"
renderChar c
  | ord c < 0x20 = "\\u" ++ hex4 (ord c)
  | otherwise = [c]

hex4 :: Int -> String
hex4 w =
  [ hexDig ((w `div` 4096) `mod` 16)
  , hexDig ((w `div` 256) `mod` 16)
  , hexDig ((w `div` 16) `mod` 16)
  , hexDig (w `mod` 16)
  ]

hexDig :: Int -> Char
hexDig d
  | d >= 0 && d <= 9 = chr (ord '0' + d)
  | d >= 10 && d <= 15 = chr (ord 'a' + d - 10)
  | otherwise = '0'

jField :: JVal -> String -> Maybe JVal
jField (JObj fs) k = lookup k fs
jField _ _ = Nothing

jStr :: JVal -> Maybe String
jStr (JStr s) = Just s
jStr _ = Nothing

jInt :: JVal -> Maybe Int
jInt (JNum s) = case reads s of
  ((n, _) : _) -> Just n
  _ -> Nothing
jInt _ = Nothing

-- | Handler scope: @params@ when present, else the top level, so field
-- reads stay total on either framing.
scopeOf :: JVal -> JVal
scopeOf v = case jField v "params" of
  Just p@(JObj _) -> p
  _ -> v

optInt :: JVal -> String -> Maybe Int
optInt v k = case jField (scopeOf v) k of
  Just x -> jInt x
  Nothing -> Nothing

optStr :: JVal -> String -> Maybe String
optStr v k = case jField (scopeOf v) k of
  Just x -> jStr x
  Nothing -> Nothing

reqId :: JVal -> Int
reqId v = case jField v "id" of
  Just x -> fromMaybe 0 (jInt x)
  Nothing -> 0

jsonEscape :: String -> String
jsonEscape = concatMap esc
  where
    esc '"' = "\\\""
    esc '\\' = "\\\\"
    esc '\n' = "\\n"
    esc '\t' = "\\t"
    esc c = [c]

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
-- See Note [JSON-RPC parsing].
handleJson :: ServerState -> String -> (ServerState, [String])
handleJson srv msg = case parseJson msg of
  Nothing -> (srv, [respErr 0 (-32700) "parse error"])
  Just v -> case jField v "method" of
    Just m -> case jStr m of
      Just name -> dispatch srv name v
      Nothing -> (srv, [respErr (reqId v) (-32600) "missing method"])
    Nothing -> (srv, [respErr (reqId v) (-32600) "missing method"])

-- See Note [JSON-RPC parsing].
dispatch :: ServerState -> String -> JVal -> (ServerState, [String])
dispatch srv m msg = case m of
  "initialize" -> (srv, [respOk rid caps])
    where
      rid = reqId msg
      caps = "{\"capabilities\":{\"hover\":true,\"completion\":true,"
             ++ "\"definition\":true,\"typeDefinition\":true,"
             ++ "\"implementation\":true,\"references\":true,"
             ++ "\"rename\":true,\"inlayHint\":true,\"codeAction\":true,"
             ++ "\"codeLens\":true,\"diagnostic\":true,"
             ++ "\"semanticTokens\":{\"legend\":{\"tokenTypes\":"
             ++ "[\"keyword\",\"variable\",\"operator\",\"string\","
             ++ "\"macro\",\"comment\"],\"tokenModifiers\":"
             ++ "[\"declaration\"]},\"full\":true,\"delta\":true}}}"
  "textDocument/didChange" -> didChange srv msg
  "textDocument/diagnostic" -> (srv, [respOk rid body])
    where
      rid = reqId msg
      body = "{\"items\":[" ++ intercalate "," (map diagJson (srvDiags srv)) ++ "]}"
  "textDocument/hover" -> (srv, [hoverJson srv msg])
  "textDocument/completion" -> (srv, [respOk rid (completionJson srv msg)])
    where rid = reqId msg
  "textDocument/definition" -> (srv, [respOk rid (locJson (defAt srv msg))])
    where rid = reqId msg
  "textDocument/typeDefinition" -> (srv, [respOk rid (locJson (defAt srv msg))])
    where rid = reqId msg
  "textDocument/implementation" -> (srv, [respOk rid (locJson (defAt srv msg))])
    where rid = reqId msg
  "textDocument/references" -> (srv, [respOk rid (locJson (refsAt srv msg))])
    where rid = reqId msg
  "textDocument/rename" -> (srv, [respOk rid (renameJson srv msg)])
    where rid = reqId msg
  "textDocument/inlayHint" -> (srv, [respOk (reqId msg) (inlayJson srv)])
  "textDocument/codeAction" -> (srv, [respOk rid (actionsJson srv msg)])
    where rid = reqId msg
  "textDocument/codeLens" -> (srv, [respOk (reqId msg) (lensJson srv)])
  "textDocument/semanticTokens/full" ->
    (srv, [respOk (reqId msg) (tokensJson srv Nothing)])
  "textDocument/semanticTokens/full/delta" ->
    (srv, [respOk (reqId msg) (tokensJson srv prev)])
    where prev = optStr msg "previousResultId"
  _ -> (srv, [respErr (reqId msg) (-32601) ("unknown method " ++ m)])

diagJson :: (Int, String) -> String
diagJson (l, d) =
  "{\"line\":" ++ show l ++ ",\"message\":\"" ++ jsonEscape d ++ "\"}"

-- | @didChange@: bounded CST repair + Wave-2 cone recheck + push
-- @publishDiagnostics@. Nothing touches the disk.
didChange :: ServerState -> JVal -> (ServerState, [String])
didChange srv msg =
  let sl = fromMaybe 1 (optInt msg "startLine")
      el = fromMaybe 1 (optInt msg "endLine")
      txt = fromMaybe "" (optStr msg "text")
      (doc', _stats) = applyEdit (srvDoc srv) sl el (lines txt)
      srv' = refreshWorld (srv { srvDoc = doc' })
      body = "{\"uri\":\"file://1\",\"diagnostics\":["
             ++ intercalate "," (map diagJson (srvDiags srv')) ++ "]}"
      ack = case jField msg "id" of
              Just v -> case jInt v of
                Just i -> [respOk i "{\"applied\":true}"]
                Nothing -> []
              Nothing -> []
  in (srv', notif "textDocument/publishDiagnostics" body : ack)

hoverJson :: ServerState -> JVal -> String
hoverJson srv msg =
  let rid = reqId msg
      file = fromIntegral (fromMaybe 1 (optInt msg "file"))
      l = fromMaybe 0 (optInt msg "line")
      c = fromMaybe 0 (optInt msg "col")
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

defAt :: ServerState -> JVal -> [(Int, Int)]
defAt srv msg =
  let file = fromIntegral (fromMaybe 1 (optInt msg "file"))
      l = fromMaybe 0 (optInt msg "line")
      c = fromMaybe 0 (optInt msg "col")
  in case stabCursor (srvIndex srv) file l c of
       Nothing -> []
       Just n -> [(spanStartLine s, spanStartCol s)
                 | s <- lookupDef (srvIndex srv) (nodeSym n)]

refsAt :: ServerState -> JVal -> [(Int, Int)]
refsAt srv msg =
  let file = fromIntegral (fromMaybe 1 (optInt msg "file"))
      l = fromMaybe 0 (optInt msg "line")
      c = fromMaybe 0 (optInt msg "col")
  in case stabCursor (srvIndex srv) file l c of
       Nothing -> []
       Just n -> [(refLine r, refCol r)
                 | r <- lookupRefs (srvIndex srv) (nodeSym n)]

locJson :: [(Int, Int)] -> String
locJson locs =
  "{\"locations\":["
  ++ intercalate "," ["{\"line\":" ++ show l ++ ",\"col\":" ++ show c ++ "}"
                     | (l, c) <- locs] ++ "]}"

-- Note [Qualifier-driven auto-import]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'completionJson' never invents imports from binder-name spellings.
-- @additionalTextEdits@ appears only when the completion prefix contains
-- a @.@ (see 'qualifierOf'): the qualifier @Q@ (the prefix up to the
-- last @.@) yields exactly one edit @{"newText":"import Q\n"}@. A bare
-- prefix such as @"fo"@ completes in-scope names with signature detail
-- and no edits.
--
-- See Note [Qualifier-driven auto-import] at 'completionJson' and
-- 'qualifierOf'.

-- See Note [Qualifier-driven auto-import].
completionJson :: ServerState -> JVal -> String
completionJson srv msg =
  let prefix = fromMaybe "" (optStr msg "prefix")
      names = sort [declName d | d <- Map.elems (wDecls (srvWorld srv))]
      hits = [n | n <- names, prefix `isPrefixOf` n]
      item n =
        let detail = case lookupDecl (srvWorld srv) n of
                       Just d -> fromMaybe "inferred" (declSig d)
                       Nothing -> "inferred"
            edit = case qualifierOf prefix of
                     Just q -> ",\"additionalTextEdits\":[{\"newText\":\"import "
                               ++ jsonEscape q ++ "\\n\"}]"
                     Nothing -> ""
        in "{\"label\":\"" ++ jsonEscape n ++ "\",\"detail\":\""
           ++ jsonEscape detail ++ "\"" ++ edit ++ "}"
      -- A qualified prefix with no in-scope hit still offers the
      -- qualifier import exactly once: completing @Q.foo@ with no known
      -- @Q.foo@ proposes importing @Q@.
      items = case (qualifierOf prefix, hits) of
        (Just q, []) ->
          ["{\"label\":\"" ++ jsonEscape prefix ++ "\",\"detail\":\"import "
           ++ jsonEscape q ++ "\",\"additionalTextEdits\":[{\"newText\":\"import "
           ++ jsonEscape q ++ "\\n\"}]}"]
        _ -> map item hits
  in "{\"items\":[" ++ intercalate "," items ++ "]}"

-- | Qualifier of a dotted completion prefix: the text up to the last
-- @.@, or 'Nothing' for a bare (import-free) prefix.
-- See Note [Qualifier-driven auto-import].
qualifierOf :: String -> Maybe String
qualifierOf prefix =
  case dropWhile (/= '.') (reverse prefix) of
    ('.' : rest) -> case reverse rest of
      "" -> Nothing
      q -> Just q
    _ -> Nothing

renameJson :: ServerState -> JVal -> String
renameJson srv msg =
  let newName = fromMaybe "renamed" (optStr msg "newName")
      file = fromIntegral (fromMaybe 1 (optInt msg "file"))
      l = fromMaybe 0 (optInt msg "line")
      c = fromMaybe 0 (optInt msg "col")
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

-- | Unannotated binders keep @: inferred@ hints; every binder gains an
-- @arity N@ hint reporting its Stage-A manifest arity (including @0@:
-- the arity is measured data, not a threshold). No per-application
-- hints are fabricated.
inlayJson :: ServerState -> String
inlayJson srv =
  "{\"hints\":[" ++ intercalate "," (sigHints ++ arityHints) ++ "]}"
  where
    decls = Map.elems (wDecls (srvWorld srv))
    sigHints =
      ["{\"line\":" ++ show (declLine n) ++ ",\"label\":\": inferred\"}"
      | d <- decls, let n = declName d
      , declSig d == Nothing]
    arityHints =
      ["{\"line\":" ++ show (declLine (declName d)) ++ ",\"label\":\"arity "
       ++ show (factArity (stageA d)) ++ "\"}"
      | d <- decls]
    declLine n =
      case [chunkStartLine c | c <- docChunks (srvDoc srv), baseKeyOf c == n] of
        (x : _) -> x
        [] -> 0

-- Note [Data-driven strictness actions]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The strictness 'codeAction' is emitted only for a declaration covering
-- the requested line whose Stage-B 'LoweredPerfFacts' has 'perfRefusal'
-- @\/= Nothing@, looked up by the declaration's current 'HSem' in
-- 'srvStageB'. No syntactic heuristic (such as scanning a body for a
-- strictness keyword) is used: without Stage-B evidence no action is
-- offered. Hole-fill and missing-signature actions are unchanged.
--
-- See Note [Data-driven strictness actions] at 'actionsJson'.

-- See Note [Data-driven strictness actions].
actionsJson :: ServerState -> JVal -> String
actionsJson srv msg =
  "{\"actions\":[" ++ intercalate "," (sigActs ++ holeActs ++ leakActs) ++ "]}"
  where
    l = fromMaybe 0 (optInt msg "line")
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
      ["{\"title\":\"fix strictness leak (Stage-B perf refusal)\",\"kind\":\"quickfix\"}"
      | d <- declsAtLine
      , Just h <- [hsSemOf (srvWorld srv) (declName d)]
      , Just p <- [Map.lookup h (srvStageB srv)]
      , perfRefusal p /= Nothing]

lensJson :: ServerState -> String
lensJson srv =
  "{\"lenses\":[" ++ intercalate "," (evalLenses ++ receipts ++ badges) ++ "]}"
  where
    ls = docLines (srvDoc srv)
    evalLenses =
      ["{\"line\":" ++ show n ++ ",\"title\":\"eval: "
       ++ jsonEscape (trim (drop 3 (dropWhile (/= '>') (dropWhile isSpace l)))) ++ "\"}"
      | (n, l) <- zip [(1 :: Int) ..] ls, isPrefixOf "-- >>>" (dropWhile isSpace l)]
    receipts =
      ["{\"line\":" ++ show (declLine (declName d))
       ++ ",\"title\":\"receipt: "
       ++ showHex (hsSemOf (srvWorld srv) (declName d)) ++ "\"}"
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
    showHex (Just h) = hsemHex h

-- Note [Semantic tokens delta encoding]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Semantic tokens follow LSP 3.17: @result.data@ is a flat @uinteger[]@
-- of 5-tuples @(deltaLine, deltaStart, length, tokenType,
-- tokenModifiers)@ with @deltaLine@ relative to the previous token's
-- line (absolute for the first token) and @deltaStart@ relative to the
-- previous token's start when on the same line, else absolute;
-- @resultId@ is @"epoch-N"@ from 'wEpoch'. Only non-trivia tokens are
-- encoded (see 'isTriviaTok': every 'TkTrivia' token is skipped --
-- 'TkTrivia' carries the trivia text, so its payload is matched
-- explicitly) and rows are sorted by @(line, col)@ before encoding (see
-- 'tokRows'). The initialize capabilities advertise the
-- @semanticTokensProvider@ legend @tokenTypes [keyword, variable,
-- operator, string, macro, comment]@ with @tokenModifiers
-- [declaration]@; the token mapping (see 'tokTypeNum') is: keywords and
-- any unlisted structural token @0@, 'TkIdent' @1@, operator-ish
-- ('TkOp', 'TkArrow', 'TkLArrow', 'TkEq', 'TkPipe', 'TkLambda') @2@,
-- strings ('TkString', 'TkQQ', 'TkCharLit') @3@, 'TkPragma' @4@.
-- 'tokenModifiers' bit 0 is @1@ iff the token is the first non-trivia
-- token of a non-directive chunk (chunk keys starting with @#@ are
-- directives). A @full\/delta@ request whose @previousResultId@ equals
-- the current @resultId@ answers @{"edits":[]}@; otherwise it answers
-- the full data.
--
-- See Note [Semantic tokens delta encoding] at 'tokensJson',
-- 'tokRows', 'tokTypeNum' and 'isTriviaTok'.

-- See Note [Semantic tokens delta encoding].
tokensJson :: ServerState -> Maybe String -> String
tokensJson srv prev =
  let cur = "epoch-" ++ show (wEpoch (srvWorld srv))
  in case prev of
       Just p | p == cur -> renderJson (JObj [("edits", JArr [])])
       _ -> renderJson (JObj [("data", JArr (map (JNum . show) (tokenData srv)))
                             , ("resultId", JStr cur)])
-- | Delta-encoded token integers for the whole document.
tokenData :: ServerState -> [Int]
tokenData srv = encodeDeltas Nothing (tokRows srv)
  where
    encodeDeltas :: Maybe (Int, Int) -> [(Int, Int, Int, Int, Int)] -> [Int]
    encodeDeltas _ [] = []
    encodeDeltas prior ((l, c, len, ty, mo) : rs) =
      let (dl, ds) = case prior of
            Nothing -> (l, c)
            Just (pl, pc) -> (l - pl, if l == pl then c - pc else c)
      in dl : ds : len : ty : mo : encodeDeltas (Just (l, c)) rs

-- | One row per non-trivia token: @(line, col, length, type, modifiers)@,
-- sorted by @(line, col)@. The modifier bit marks the first non-trivia
-- token of each non-directive chunk. See Note [Semantic tokens delta
-- encoding].
tokRows :: ServerState -> [(Int, Int, Int, Int, Int)]
tokRows srv =
  sortBy (comparing (\(l, c, _, _, _) -> (l, c)))
  [ (tokLine t, tokCol t, max 1 (length (tokText t)), tokTypeNum (tokKind t), m)
  | c <- docChunks (srvDoc srv)
  , (t, m) <- markChunk c ]
  where
    markChunk ch = case dropWhile isTriviaTok (chunkToks ch) of
      [] -> []
      (t0 : _) ->
        let bit = if take 1 (chunkKey ch) == "#" then 0 else 1
        in [(t, if tokLine t == tokLine t0 && tokCol t == tokCol t0
                then bit else 0)
           | t <- chunkToks ch, not (isTriviaTok t)]

-- See Note [Semantic tokens delta encoding].
tokTypeNum :: TokKind -> Int
tokTypeNum k = case k of
  TkIdent _ -> 1
  TkOp _ -> 2
  TkArrow -> 2
  TkLArrow -> 2
  TkEq -> 2
  TkPipe -> 2
  TkLambda -> 2
  TkString _ -> 3
  TkQQ _ -> 3
  TkCharLit -> 3
  TkPragma _ -> 4
  _ -> 0

-- | Trivia tokens (whitespace, comments) carry no semantic token.
-- 'TkTrivia' carries the trivia text, hence the explicit payload match.
-- See Note [Semantic tokens delta encoding].
isTriviaTok :: Tok -> Bool
isTriviaTok t = case tokKind t of
  TkTrivia _ -> True
  _ -> False
