-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE GHC2021 #-}
-- | JSON-RPC 2.0 dispatcher for the six @ghcd --mcp@ tools.
--
-- Methods are the normative PRD §5 names; transports (stdio, TCP
-- loopback, UDS) frame newline-delimited JSON-RPC objects and share this
-- dispatcher. Error codes follow JSON-RPC 2.0 (-32700/-32600/-32601/
-- -32602) with server errors -32000 (unknown epoch/decl) and -32010
-- (fail-closed impurity-gate refusal, carrying span/category/symbol).
--
-- Note [JSON-RPC framing]
-- ~~~~~~~~~~~~~~~~~~~~~~~
-- Every transport speaks newline-delimited JSON-RPC 2.0: one object per
-- line, a response (or nothing, for notifications) per line. There is no
-- @Content-Length@ framing — header-looking bytes are payload and fail
-- closed as @-32700@ parse errors (see the corrupt-input fuzzer in
-- @GhcdMcpCheck@). Haskell 'String's carry the decoded characters, so
-- lone surrogates, noncharacters, and out-of-range scalars are ordinary
-- characters here: the parser either accepts them or rejects them
-- loudly, and the printer escapes every non-ASCII character — the layer
-- can neither crash nor emit invalid JSON, whatever bytes the transport
-- hands it (see 'GhcdMcpTransport.recvLine').
module GhcdMcpJsonRpc
  ( dispatch
  , dispatchOne
  , symIdFromString
  , isValidId
  , idOrNull
  , RpcEnv (..)
  ) where

import Control.Concurrent.MVar (MVar)
import Data.List (isPrefixOf)
import qualified Data.Map.Strict as Map
import Data.Word (Word32, Word64)
import GhcDiagnosticsJson (diagnosticToJson)
import GhcdDapEngine (HotSwapDiff (..))
import GhcdMcpEpoch
import GhcdMcpJson
import GhcdMcpTools
import GhcdMcpTypes hiding (symIdOf)
import SidecarShard (slice12MaxDepth)

-- | Server environment: the resident epoch store.
data RpcEnv = RpcEnv
  { rpcStore :: !(MVar EpochStore)
  }

-- Note [W292-g07 strict MCP framing]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Two parsers read the canonical @unit.mod.ns.occ@ 'SymId' rendering:
-- the strict diagnostics decoder in "GhcDiagnosticsJson" and this
-- dispatcher parser. They must agree exactly, or a symbol one surface
-- refuses resolves differently on another. The old @reads@-based
-- parser accepted hex, signed and space-padded components, mapped any
-- out-of-range namespace tag (99, -1) to 'NsValue', reduced the module
-- index modulo @4294967291@ and wrapped unit/occ overflow into
-- 'Word64'/'Word32' — silent aliasing of distinct symbols. This parser
-- mirrors the diagnostics decoder field-for-field: exactly four
-- dot-separated components, digits only, unit within 'Word64', mod/occ
-- within 'Word32', namespace tag exactly @0..2@. Likewise 'isValidId'
-- is now the single strict predicate ('GhcdMcpTools.validRpcId')
-- instead of a lax local twin: the unified @GhcdMain@ path gates id
-- validity on 'isValidId' alone before dispatch, so empty, control-
-- bearing, oversized or negative/over-wide ids echoed success
-- envelopes there while the standalone entry refused them.
-- See Note [W292-g07 strict MCP framing] at 'symIdFromString' and
-- 'GhcdMcpTools.validateMcpRequest'.

ep :: Integer -> EpochId
ep = fromInteger

-- | Strict unsigned decimal for one 'SymId' component: non-empty,
-- digits only, within the target word range. Mirrors the diagnostics
-- decoder in "GhcDiagnosticsJson". See Note [W292-g07 strict MCP
-- framing].
--
-- The fold refuses the moment the accumulator passes @maxV@ instead
-- of building an unbounded 'Integer' first: a frame-sized digit
-- flood (tens of thousands of digits) otherwise costs quadratic
-- big-integer time before the range check can refuse it (W295-g02).
-- The accumulator stays below @10 * maxV@ throughout, so every step
-- is bounded-width arithmetic.
wordField :: Integer -> String -> Maybe Integer
wordField maxV s
  | null s || any (\c -> c < '0' || c > '9') s = Nothing
  | otherwise = goDigits 0 s
  where
    goDigits acc [] = Just acc
    goDigits acc (c : cs) =
      let acc' = acc * 10 + toInteger (fromEnum c - fromEnum '0')
      in acc' `seq` if acc' > maxV then Nothing else goDigits acc' cs

-- | Parse the canonical @unit.mod.ns.occ@ 'SymId' rendering; any
-- other shape (signs, hex, spaces, overflow, namespace outside
-- @0..2@, wrong component count) refuses. See Note [W292-g07 strict
-- MCP framing].
symIdFromString :: String -> Maybe SymId
symIdFromString s = case splitDots s of
  [a, b, c, d] -> case (wordField (toInteger (maxBound :: Word64)) a
                   , wordField (toInteger (maxBound :: Word32)) b
                   , wordField 2 c
                   , wordField (toInteger (maxBound :: Word32)) d) of
    (Just u, Just m, Just ns, Just o) ->
      Just (SymId (fromInteger u) (fromInteger m) (nsOf ns) (fromInteger o))
    _bad -> Nothing
  _parts -> Nothing
  where
    splitDots str = case break (== '.') str of
      (chunk, []) -> [chunk]
      (chunk, _dot : rest) -> chunk : splitDots rest
    nsOf :: Integer -> NameSpaceTag
    nsOf 0 = NsValue
    nsOf 1 = NsType
    nsOf _other = NsDataCon

-- | Dispatch one parsed request object. Returns 'Nothing' for
-- notifications (no @id@). Framing is validated fail-closed (See Note
-- [Strict JSON-RPC framing]): the @jsonrpc@ member must be exactly
-- @"2.0"@, @params@ must be an object when present, and @id@ must be a
-- string, number, or null when present; violations answer @-32600@ (or
-- @-32602@ for a non-object @params@) and never dispatch.
dispatchOne :: RpcEnv -> JVal -> IO (Maybe JVal)
dispatchOne env req = case validateMcpRequest req of
  Left e -> pure (rpcErrorJVal e)
  Right _valid -> case mcpCancelTargetId req of
    -- Clean cancellation: acknowledge, never dispatch the cancel as a
    -- rebuild and never mutate resident state (INV-COMP-008). The
    -- tombstone registry lives in the standalone entry; here the
    -- synchronous dispatcher simply drops the cancelled call.
    -- See Note [W282-s7c MCP artifact edits and epoch check].
    Just _target -> pure (cancelAck req)
    Nothing -> do
      -- Epoch/fingerprint gate inside the dispatcher itself, so the
      -- unified @exe:ghc --mcp@ path (tools/call, ghcd.*) cannot bypass
      -- the standalone entry's W280 checks by calling dispatchOne.
      chk <- checkMcpRequestEpoch (rpcStore env) req
      case chk of
        Left e -> pure (rpcErrorJVal e)
        Right () -> dispatchParsed env req
  where
    cancelAck r = case r of
      JObject kvs -> case lookup "id" kvs of
        Nothing -> Nothing
        Just i -> Just (envelope i (Right JNull))
      _nonObject -> Nothing
    rpcErrorJVal e = case parseJson (renderMcpRpcError e) of
      Right v -> Just v
      Left _parseErr -> mkErr JNull (mreCode e) (mreMessage e) Nothing

dispatchParsed :: RpcEnv -> JVal -> IO (Maybe JVal)
dispatchParsed env req = case req of
  JObject kvs -> case lookup "jsonrpc" kvs of
    Just (JString v2) | v2 == "2.0" -> dispatchVersioned env kvs
    _badVersion ->
      pure (mkErr (idOrNull kvs) (-32600) "invalid request: bad jsonrpc version" Nothing)
  JArray _xs -> pure (mkErr JNull (-32600) "invalid request: not an object" Nothing)
  JString _s -> pure (mkErr JNull (-32600) "invalid request: not an object" Nothing)
  JNumber _n -> pure (mkErr JNull (-32600) "invalid request: not an object" Nothing)
  JBool _b -> pure (mkErr JNull (-32600) "invalid request: not an object" Nothing)
  JNull -> pure (mkErr JNull (-32600) "invalid request: not an object" Nothing)

-- Note [Strict JSON-RPC framing]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Every transport speaks newline-delimited JSON-RPC 2.0 with one object
-- per line (See Note [JSON-RPC framing] above), and 'dispatchOne'
-- validates the envelope before any method runs: @jsonrpc@ must be
-- exactly @"2.0"@ (a missing or foreign version is @-32600@, never a
-- silent dispatch), @params@ must be an object when present (@-32602@
-- otherwise), @method@ must be a string (@-32600@ otherwise), and @id@
-- must be a string, number, or null when present (a boolean, array, or
-- object id is @-32600@ with a null id, per §5.1). Error envelopes echo
-- a valid id and use null otherwise. Responses stay single-line via
-- 'renderJson', so one input line always yields at most one output line.

-- | Version-checked envelope dispatch (See Note [Strict JSON-RPC framing]).
dispatchVersioned :: RpcEnv -> [(String, JVal)] -> IO (Maybe JVal)
dispatchVersioned env kvs = case lookup "params" kvs of
  Just p | not (isObj p) ->
    pure (mkErr (idOrNull kvs) (-32602) "invalid params: params must be an object" Nothing)
  _okParams ->
    let params = case lookup "params" kvs of
          Just p@(JObject _) -> p
          Just _nonObject -> JObject []
          Nothing -> JObject []
    in case lookup "method" kvs of
      Just (JString m) -> do
        res <- callMethod env m params
        case lookup "id" kvs of
          Nothing -> pure Nothing
          Just i | isValidId i -> pure (Just (envelope i res))
          Just _badId ->
            pure (mkErr JNull (-32600) "invalid request: bad id" Nothing)
      Just _nonString ->
        pure (mkErr (idOrNull kvs) (-32600) "invalid request: missing method" Nothing)
      Nothing ->
        pure (mkErr (idOrNull kvs) (-32600) "invalid request: missing method" Nothing)

-- | A valid JSON-RPC id under the single strict predicate
-- ('GhcdMcpTools.validRpcId'): a non-empty, control-free string id
-- within the byte budget, a 'Word64'-range number, or null. See Note
-- [W292-g07 strict MCP framing].
isValidId :: JVal -> Bool
isValidId = validRpcId

-- | An object-typed value.
isObj :: JVal -> Bool
isObj v = case v of
  JObject _kvs -> True
  JArray _xs -> False
  JString _s -> False
  JNumber _n -> False
  JBool _b -> False
  JNull -> False

-- | Echo a valid id, else null (a bad id cannot be echoed).
idOrNull :: [(String, JVal)] -> JVal
idOrNull kvs = case lookup "id" kvs of
  Just i | isValidId i -> i
  Just _badId -> JNull
  Nothing -> JNull

envelope :: JVal -> Either (Integer, String, Maybe JVal) JVal -> JVal
envelope i res = case res of
  Right v -> jObj [("jsonrpc", jStr "2.0"), ("id", i), ("result", v)]
  Left (code, msg, mdata) -> mkErrObj i code msg mdata

mkErrObj :: JVal -> Integer -> String -> Maybe JVal -> JVal
mkErrObj i code msg mdata = jObj
  [ ("jsonrpc", jStr "2.0")
  , ("id", i)
  , ("error", jObj
      [ ("code", jNum code)
      , ("message", jStr msg)
      , ("data", maybe jNull id mdata)
      ])
  ]

mkErr :: JVal -> Integer -> String -> Maybe JVal -> Maybe JVal
mkErr i code msg mdata = Just (mkErrObj i code msg mdata)

type RpcResult = Either (Integer, String, Maybe JVal) JVal

srvErr :: String -> RpcResult
srvErr msg = Left (-32000, msg, Nothing)

-- | Method table: the ten tools + the position/shadow queries below +
-- the Slice 10 rename/token queries + the Slice 11 symbol and call
-- queries + the Slice 16 shadow inspection and hot-swap status +
-- the Slice 17 cross references, watchpoint and symbol search +
-- the Slice 18 rename-by-symbol and hot-swap epoch diff +
-- commit_overlay + status.
callMethod :: RpcEnv -> String -> JVal -> IO RpcResult
callMethod env m params = case m of
  "ghcd.speculate_patch" -> doSpeculate env params
  "ghcd.get_decl_slice" -> doSlice env params
  "ghcd.inspect_holes" -> doInspect env params
  "ghcd.fill_hole" -> doFill env params
  "ghcd.audit_perf_facts" -> doAudit env params
  "ghcd.check_equiv" -> doEquiv env params
  "ghcd.diagnostics" -> doDiagnostics env params
  "ghcd.definition" -> doDefinition env params
  "ghcd.references" -> doReferences env params
  "ghcd.dap_inspect" -> doDapInspect params
  "ghcd.type_at" -> doTypeAt env params
  "ghcd.eval_shadow" -> doEvalShadow env params
  "ghcd.rename_plan" -> doRenamePlan env params
  "ghcd.tokens_full" -> doTokensFull env params
  "ghcd.workspace_symbol" -> doWorkspaceSymbol env params
  "ghcd.document_symbols" -> doDocumentSymbols env params
  "ghcd.call_prepare" -> doCallPrepare env params
  "ghcd.call_incoming" -> doCallIncoming env params
  "ghcd.call_outgoing" -> doCallOutgoing env params
  "ghcd.call_hierarchy" -> doCallHierarchy env params
  "ghcd_call_hierarchy" -> doCallHierarchy env params
  "ghcd.scc_impact" -> doSccImpact env params
  "ghcd_scc_impact" -> doSccImpact env params
  "ghcd.type_hole_candidates" -> doHoleCandidates env params
  "ghcd_type_hole_candidates" -> doHoleCandidates env params
  "ghcd.shadow_inspect" -> doShadowInspect env params
  "ghcd.hotswap_status" -> doHotSwapStatus env params
  "ghcd.rename_symbol" -> doRenameSymbol env params
  "ghcd_rename_symbol" -> doRenameSymbol env params
  "ghcd.hot_swap_diff" -> doHotSwapDiff env params
  "ghcd_hot_swap_diff" -> doHotSwapDiff env params
  "ghcd.cross_refs" -> doCrossRefs env params
  "ghcd.watchpoint" -> doWatchpoint params
  "ghcd.symbol_search" -> doSymbolSearch env params
  "ghcd.commit_overlay" -> doCommit env params
  "ghcd.status" -> doStatus env
  _unknown -> pure (Left (-32601, "method not found: " ++ m, Nothing))

getNum :: String -> JVal -> Maybe Integer
getNum k (JObject kvs) = case lookup k kvs of
  Just (JNumber n) -> Just n
  Just _nonNumber -> Nothing
  Nothing -> Nothing
getNum _k _nonObject = Nothing

getStr :: String -> JVal -> Maybe String
getStr k (JObject kvs) = case lookup k kvs of
  Just (JString s) -> Just s
  Just _nonString -> Nothing
  Nothing -> Nothing
getStr _k _nonObject = Nothing

doSpeculate :: RpcEnv -> JVal -> IO RpcResult
doSpeculate env params = case (getNum "base_epoch" params, lookupField "edits" params) of
  (Just base, Just (JArray edits)) ->
    case mapM parseEdit edits of
      Nothing -> pure (Left (-32602, "invalid edits array", Nothing))
      Just es -> case validateSpeculateArgs es of
        Left msg -> pure (Left (-32602, msg, Nothing))
        Right _ok -> doSpeculateEdits env params base es
  (_base, _edits) -> pure (Left (-32602, "speculate_patch needs base_epoch + edits", Nothing))
  where
    parseEdit (JObject kvs) = do
      f <- case lookup "file" kvs of Just (JString sf) -> Just sf; _other -> Nothing
      sln <- case lookup "start_line" kvs of Just (JNumber n) -> Just n; _other -> Nothing
      eln <- case lookup "end_line" kvs of Just (JNumber n) -> Just n; _other -> Nothing
      rep <- case lookup "replacement" kvs of
        Just (JArray ls) -> mapM (\x -> case x of JString sx -> Just sx; _other -> Nothing) ls
        _other -> Nothing
      if 0 <= sln && sln <= 2147483647 && 0 <= eln && eln <= 2147483647
        then Just (TextEdit f (fromInteger sln) (fromInteger eln) rep)
        else Nothing
    parseEdit _nonObject = Nothing

-- | Validated speculate body. See Note [W282-s7c MCP artifact edits and
-- epoch check]: the dispatcher re-validates edits (artifact names, line
-- bounds) so direct dispatchOne callers cannot bypass the schema gate.
doSpeculateEdits :: RpcEnv -> JVal -> Integer -> [TextEdit] -> IO RpcResult
doSpeculateEdits env params base es = do
  let props = RunProps
        { rpAllowForeign = lookupField "run_props" params == Just (JObject [("allow_foreign", JBool True)])
        , rpBudget = maybe 1000 fromInteger (getNum "budget" params)
        }
  r <- speculateTool (rpcStore env) (fromInteger base) es props
  case r of
    Left (UnknownBaseEpoch e) -> pure (srvErr ("unknown base epoch " ++ show e))
    Left (ImpureEdit rej) -> pure (Left (-32010, "impurity gate refusal",
      Just (jObj [ ("span", jStr (spanToString (rejSpan rej)))
                 , ("category", jStr (show (rejCategory rej)))
                 , ("symbol", jStr (rejSymbol rej)) ])))
    Right (eid, verdicts) -> pure (Right (jObj
      [ ("epoch", jNum (toInteger eid))
      , ("verdicts", jArr (map verdictJson verdicts))
      ]))

verdictJson :: DeclVerdict -> JVal
verdictJson v = case v of
  VerdictSigEqual s -> jObj [("decl", jStr (symIdToString s)), ("verdict", jStr "sig_equal")]
  VerdictSigChanged s -> jObj [("decl", jStr (symIdToString s)), ("verdict", jStr "sig_changed")]
  VerdictNewErrors s es -> jObj [("decl", jStr (symIdToString s)), ("verdict", jStr "new_errors"), ("errors", jArr (map jStr es))]
  VerdictNewDecl s -> jObj [("decl", jStr (symIdToString s)), ("verdict", jStr "new_decl")]

doSlice :: RpcEnv -> JVal -> IO RpcResult
doSlice env params = case getStr "symbol" params of
  Nothing -> pure (Left (-32602, "get_decl_slice needs symbol", Nothing))
  Just symS ->
    case symIdFromString symS of
      Nothing -> pure (Left (-32602, "unparseable symbol: " ++ symS, Nothing))
      Just sym -> do
        let depth = maybe 4 fromInteger (getNum "depth" params)
            eid = maybe 0 fromInteger (getNum "epoch" params)
        r <- getDeclSlice (rpcStore env) (ep eid) sym depth
        case r of
          Nothing -> pure (srvErr "unknown epoch or symbol")
          Just sl -> pure (Right (renderSlice sl))

doInspect :: RpcEnv -> JVal -> IO RpcResult
doInspect env params = do
  let eid = maybe 0 fromInteger (getNum "epoch" params)
      mfile = getStr "file" params
  r <- inspectHoles (rpcStore env) (ep eid) mfile
  case r of
    Left e -> pure (srvErr e)
    Right holes -> pure (Right (jArr (map holeJson holes)))
  where
    holeJson h = jObj
      [ ("id", jStr (holeId h))
      , ("expected", jStr (holeExpected h))
      , ("skolems", jArr [jObj [("name", jStr n), ("origin", jStr (spanToString s))] | (n, s) <- holeSkolems h])
      , ("locals", jArr [jObj [("name", jStr n), ("type", jStr t)] | (n, t) <- holeLocals h])
      , ("wanted", jArr (map jStr (holeWanted h)))
      , ("candidates", jArr (map jStr (holeCandidates h)))
      ]

doFill :: RpcEnv -> JVal -> IO RpcResult
doFill env params = case (getNum "epoch" params, getStr "decl" params, getStr "hole" params, getStr "candidate" params) of
  (Just e, Just decl, Just hole, Just cand) -> do
    r <- fillHole (rpcStore env) (ep e) decl hole cand
    case r of
      Left err -> pure (srvErr err)
      Right (FillAccepted hs hg) -> pure (Right (jObj
        [ ("status", jStr "accepted")
        , ("new_h_sig", jStr (show hs))
        , ("new_h_sem", jStr (show hg))
        ]))
      Right (FillRejected expT actT spans) -> pure (Right (jObj
        [ ("status", jStr "rejected")
        , ("expected", jStr expT)
        , ("actual", jStr actT)
        , ("skolem_spans", jArr (map (jStr . spanToString) spans))
        ]))
  (Nothing, _decl, _hole, _cand) -> pure (Left (-32602, "fill_hole needs epoch/decl/hole/candidate", Nothing))
  (Just _e, Nothing, _hole, _cand) -> pure (Left (-32602, "fill_hole needs epoch/decl/hole/candidate", Nothing))
  (Just _e, Just _decl, Nothing, _cand) -> pure (Left (-32602, "fill_hole needs epoch/decl/hole/candidate", Nothing))
  (Just _e, Just _decl, Just _hole, Nothing) -> pure (Left (-32602, "fill_hole needs epoch/decl/hole/candidate", Nothing))

doAudit :: RpcEnv -> JVal -> IO RpcResult
doAudit env params = case (getNum "epoch" params, getStr "symbol" params) of
  (Just e, Just symS) -> case symIdFromString symS of
    Nothing -> pure (Left (-32602, "unparseable symbol: " ++ symS, Nothing))
    Just sym -> do
      r <- auditPerfFacts (rpcStore env) (ep e) sym
      case r of
        Nothing -> pure (srvErr "unknown epoch or symbol")
        Just pf -> pure (Right (jObj
          [ ("demand", jArr (map jStr (pfDemand pf)))
          , ("cpr", jStr (pfCpr pf))
          , ("tag", jStr (pfTag pf))
          , ("tier", jStr (pfTier pf))
          , ("refusals", jArr [jObj [("code", jStr c), ("count", jNum (toInteger n))] | (c, n) <- pfRefusals pf])
          , ("alloc_bytes_per_call", jNum (pfAllocBytes pf))
          , ("space_leak", maybe jNull (\(p, c) -> jObj [("producer", jStr (spanToString p)), ("consumer", jStr (spanToString c))]) (pfLeak pf))
          ]))
  (Nothing, _sym) -> pure (Left (-32602, "audit_perf_facts needs epoch/symbol", Nothing))
  (Just _e, Nothing) -> pure (Left (-32602, "audit_perf_facts needs epoch/symbol", Nothing))

doEquiv :: RpcEnv -> JVal -> IO RpcResult
doEquiv env params = case (getNum "old_epoch" params, getNum "new_epoch" params, getStr "symbol" params) of
  (Just o, Just n, Just sym) -> do
    let tests = maybe 100 fromInteger (getNum "num_tests" params)
        seed64 = maybe 42 fromInteger (getNum "seed" params) :: Word64
    mname <- resolveDeclName (rpcStore env) (ep o) sym
    case mname of
      Nothing -> pure (srvErr "unknown declaration")
      Just name -> do
        r <- checkEquiv (rpcStore env) (ep o) (ep n) name tests seed64
        case r of
          Left err -> pure (srvErr err)
          Right (EquivEquivalent delta) -> pure (Right (jObj
            [ ("status", jStr "equivalent")
            , ("allocation_delta_bytes", jNum delta)
            ]))
          Right (EquivDiverged inp x y sp) -> pure (Right (jObj
            [ ("status", jStr "diverged")
            , ("input", jArr (map (jNum . toInteger) inp))
            , ("old_output", jNum (toInteger x))
            , ("new_output", jNum (toInteger y))
            , ("span", jStr (spanToString sp))
            ]))
  (Nothing, _new, _sym) -> pure (Left (-32602, "check_equiv needs old_epoch/new_epoch/symbol", Nothing))
  (Just _old, Nothing, _sym) -> pure (Left (-32602, "check_equiv needs old_epoch/new_epoch/symbol", Nothing))
  (Just _old, Just _new, Nothing) -> pure (Left (-32602, "check_equiv needs old_epoch/new_epoch/symbol", Nothing))

-- | Resolve a @check_equiv@ symbol to the declaration name 'checkEquiv'
-- matches on. Plain names keep working (as in the miniature-language
-- tests); 'SymId' strings resolve through the epoch like every other
-- tool's @symbol@ parameter.
resolveDeclName :: MVar EpochStore -> EpochId -> String -> IO (Maybe String)
resolveDeclName mv eid sym = do
  mep <- lookupEpoch mv eid
  pure (mep >>= go . Map.elems . epDecls)
  where
    go decls = case filter ((== sym) . declName) decls of
      (d : _) -> Just (declName d)
      [] -> case symIdFromString sym of
        Nothing -> Nothing
        Just sid -> case filter ((== sid) . declSym) decls of
          (d : _) -> Just (declName d)
          [] -> Nothing

-- | Resolve a definition symbol: a plain declaration name first, then a
-- stable 'SymId' string (the same order as 'resolveDeclName').
resolveDeclRecordByString :: WorkspaceEpoch -> String -> Maybe DeclRecord
resolveDeclRecordByString wep symS = case lookupDeclByName wep symS of
  Just d -> Just d
  Nothing -> case symIdFromString symS of
    Just sid -> lookupDeclRecord wep sid
    Nothing -> Nothing

-- | @ghcd.diagnostics@: in-process typecheck replay over the resident
-- epoch (See Note [W276 MCP in-process diagnostics and epoch refusal]
-- in 'GhcdMcpTools'). An optional string @daemon_epoch@ param binds
-- the call to the store fingerprint (INV-COMP-008); a present but
-- non-string @daemon_epoch@, a negative epoch, or a missing epoch is
-- @-32602@, while stale/unknown epochs and fingerprint drift refuse
-- as @-32000@ with the epoch-token message and no diagnostics.
doDiagnostics :: RpcEnv -> JVal -> IO RpcResult
doDiagnostics env params = case getNum "epoch" params of
  Just e | e < 0 ->
    pure (Left (-32602, "diagnostics needs epoch", Nothing))
  Just e -> case lookupField "daemon_epoch" params of
    Just (JString fp) -> do
      r <- mcpDiagnosticsBound (rpcStore env) fp (ep e) (getStr "file" params)
      case r of
        Left err -> pure (srvErr err)
        Right ds -> pure (Right (jArr (map diagnosticToJson ds)))
    Just _badFp ->
      pure (Left (-32602, "diagnostics needs string daemon_epoch", Nothing))
    Nothing -> do
      r <- mcpDiagnostics (rpcStore env) (ep e) (getStr "file" params)
      case r of
        Left err -> pure (srvErr err)
        Right ds -> pure (Right (jArr (map diagnosticToJson ds)))
  Nothing -> pure (Left (-32602, "diagnostics needs epoch", Nothing))

doDefinition :: RpcEnv -> JVal -> IO RpcResult
doDefinition env params = case (getNum "epoch" params, getStr "symbol" params) of
  (Just e, Just symS) -> do
    mep <- lookupEpoch (rpcStore env) (ep e)
    case mep of
      Nothing -> pure (srvErr "unknown epoch")
      Just wep -> case resolveDeclRecordByString wep symS of
        Nothing -> pure (srvErr "unknown symbol")
        Just d -> pure (Right (jObj
          [ ("file", jStr (declFile d))
          , ("span", jStr (spanToString (declSpan d)))
          ]))
  (Nothing, _sym) -> pure (Left (-32602, "definition needs epoch/symbol", Nothing))
  (Just _e, Nothing) -> pure (Left (-32602, "definition needs epoch/symbol", Nothing))

doReferences :: RpcEnv -> JVal -> IO RpcResult
doReferences env params = case getNum "epoch" params of
  Just e -> case getStr "symbol" params of
    Just symS -> do
      mep <- lookupEpoch (rpcStore env) (ep e)
      case mep of
        Nothing -> pure (srvErr "unknown epoch")
        Just wep -> case resolveDeclRecordByString wep symS of
          Nothing -> pure (srvErr "unknown symbol")
          Just d ->
            let depth = maybe 4 fromInteger (getNum "depth" params)
            in case mcpReferences wep (declSym d) depth of
              Nothing -> pure (srvErr "unknown symbol")
              Just (callers, callees) -> pure (Right (jObj
                [ ("symbol", jStr symS)
                , ("callers", jArr (map refJson callers))
                , ("callees", jArr (map refJson callees))
                ]))
    Nothing -> case (getStr "file" params, getNum "line" params,
                     getNum "col" params) of
      (Just f, Just l, Just c)
        | l >= 1 && c >= 0 -> do
            mep <- lookupEpoch (rpcStore env) (ep e)
            case mep of
              Nothing -> pure (srvErr "unknown epoch")
              Just wep ->
                let depth = maybe 4 fromInteger (getNum "depth" params)
                in case mcpSymbolReferencesAt wep f (fromInteger l)
                                              (fromInteger c) depth of
                  Nothing -> pure (srvErr
                    ("no symbol at " ++ f ++ ":" ++ show l ++ ":" ++ show c))
                  Just (name, callers, callees) -> pure (Right (jObj
                    [ ("symbol", jStr name)
                    , ("callers", jArr (map refJson callers))
                    , ("callees", jArr (map refJson callees))
                    ]))
      (Just _f, Just _l, Just _c) -> pure (Left
        (-32602, "references needs a positive line and non-negative col"
        , Nothing))
      _missing -> pure (Left
        (-32602, "references needs symbol or file/line/col", Nothing))
  Nothing -> pure (Left (-32602, "references needs epoch/symbol", Nothing))
  where
    refJson (n2, sp) = jObj [ ("name", jStr n2)
                            , ("file", jStr (spanFile sp))
                            , ("span", jStr (spanToString sp))
                            ]

doDapInspect :: JVal -> IO RpcResult
doDapInspect params = case dapInspectSnapshot params of
  Left err -> pure (Left (-32602, err, Nothing))
  Right j -> pure (Right j)

-- Note [Slice 10 MCP rename and token methods]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- @ghcd.rename_plan@ and @ghcd.tokens_full@ are dispatcher methods
-- over the same resident epoch store as the ten listed tools,
-- additionally reachable through @tools/call@ (see 'extraCallTools'
-- in 'GhcdMcpTools'); @tools/list@ keeps reporting exactly the ten
-- normative tools. Both are pure epoch queries: a refused plan
-- mutates nothing. @rename_plan@ takes
-- @epoch\/file\/line\/col\/new_name@: unknown files, invalid
-- positions and refused targets are @-32602@, unknown epochs or
-- unresolvable symbols keep the dispatcher code (@-32000@), and a
-- missing parameter is @-32602@. @tokens_full@ takes @epoch\/file@
-- and serves the file's @semanticTokens/full@ stream; an unknown
-- file is @-32602@.
--
-- See Note [Slice 10 MCP rename plan and semantic tokens] in
-- 'GhcdMcpTools'.
doRenamePlan :: RpcEnv -> JVal -> IO RpcResult
doRenamePlan env params =
  case (getNum "epoch" params, getStr "file" params, getNum "line" params,
        getNum "col" params, getStr "new_name" params) of
    (Just e, Just f, Just l, Just c, Just newN) -> do
      mep <- lookupEpoch (rpcStore env) (ep e)
      case mep of
        Nothing -> pure (srvErr "unknown epoch")
        Just wep ->
          case mcpRenamePlan wep f (fromInteger l)
                               (fromInteger c) newN of
            Left err
              | "rename-reserved-name" `isPrefixOf` err ->
                  pure (Left (-32602, err, Nothing))
              | "rename-collision" `isPrefixOf` err ->
                  pure (Left (-32602, err, Nothing))
              | "rename-foreign-symbol" `isPrefixOf` err ->
                  pure (Left (-32602, err, Nothing))
              | "rename-bad-module" `isPrefixOf` err ->
                  pure (Left (-32602, err, Nothing))
              | "rename-bad-position" `isPrefixOf` err ->
                  pure (Left (-32602, err, Nothing))
              | "rename-unknown-file" `isPrefixOf` err ->
                  pure (Left (-32602, err, Nothing))
              | "rename-no-symbol" `isPrefixOf` err ->
                  pure (srvErr err)
              | otherwise -> pure (srvErr err)
            Right plan -> pure (Right (jObj
              [ ("file", jStr (mrpFile plan))
              , ("symbol", jStr (mrpSymbol plan))
              , ("new_name", jStr (mrpNewName plan))
              , ("sites", jArr
                  [ jObj [ ("name", jStr n)
                         , ("file", jStr (spanFile sp))
                         , ("span", jStr (spanToString sp)) ]
                  | (n, sp) <- mrpSites plan ])
              ]))
    _otherwise ->
      pure (Left (-32602, "rename_plan needs epoch/file/line/col/new_name"
                 , Nothing))

doTokensFull :: RpcEnv -> JVal -> IO RpcResult
doTokensFull env params = case (getNum "epoch" params, getStr "file" params) of
  (Just e, Just f) -> do
    mep <- lookupEpoch (rpcStore env) (ep e)
    case mep of
      Nothing -> pure (srvErr "unknown epoch")
      Just wep -> case mcpTokensFull wep f of
        Nothing -> pure (Left (-32602, "unknown file: " ++ f, Nothing))
        Just body -> case parseJson body of
          Right v -> pure (Right v)
          Left _badTokens -> pure (srvErr "tokens encode failed")
  _otherwise ->
    pure (Left (-32602, "tokens_full needs epoch/file", Nothing))

-- Note [Slice 11 MCP symbol search, document symbols and call hierarchy methods]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- @ghcd.workspace_symbol@, @ghcd.document_symbols@, @ghcd.call_prepare@,
-- @ghcd.call_incoming@ and @ghcd.call_outgoing@ are dispatcher methods
-- over the same resident epoch store as the ten listed tools,
-- additionally reachable through @tools/call@ (see 'extraCallTools'
-- in 'GhcdMcpTools'); @tools/list@ keeps reporting exactly the ten
-- normative tools. All five are pure epoch queries: a refused lookup
-- mutates nothing. @workspace_symbol@ takes @epoch\/query\/limit@:
-- a missing or empty query is @-32602@, an unknown epoch keeps the
-- dispatcher code (@-32000@). @document_symbols@ takes @epoch\/file@:
-- an unknown file is @-32602@. @call_prepare@ takes
-- @epoch\/file\/line\/col@: unknown files, invalid positions and span
-- misses are @-32602@, unknown epochs keep @-32000@.
-- @call_incoming@\/@call_outgoing@ take @epoch\/symbol@: a missing or
-- empty symbol is @-32602@, an unknown epoch or unresolvable symbol
-- keeps @-32000@. A missing parameter is @-32602@.
--
-- See Note [Slice 11 MCP symbol search, document symbols and call
-- hierarchy] in 'GhcdMcpTools'.
doWorkspaceSymbol :: RpcEnv -> JVal -> IO RpcResult
doWorkspaceSymbol env params =
  case (getNum "epoch" params, getStr "query" params) of
    (Just e, Just q) -> do
      mep <- lookupEpoch (rpcStore env) (ep e)
      case mep of
        Nothing -> pure (srvErr "unknown epoch")
        Just wep ->
          let limit = maybe 100 fromInteger (getNum "limit" params)
          in case mcpWorkspaceSymbol wep q limit of
            Left err -> pure (Left (-32602, err, Nothing))
            Right hits -> pure (Right (jObj
              [ ("symbols", jArr [jObj [("name", jStr n)
                                      , ("file", jStr (spanFile sp))
                                      , ("span", jStr (spanToString sp))]
                                 | (n, sp) <- hits]) ]))
    (Just _e, Nothing) ->
      pure (Left (-32602, "workspace_symbol needs epoch/query", Nothing))
    (Nothing, _q) ->
      pure (Left (-32602, "workspace_symbol needs epoch/query", Nothing))

doDocumentSymbols :: RpcEnv -> JVal -> IO RpcResult
doDocumentSymbols env params =
  case (getNum "epoch" params, getStr "file" params) of
    (Just e, Just f) -> do
      mep <- lookupEpoch (rpcStore env) (ep e)
      case mep of
        Nothing -> pure (srvErr "unknown epoch")
        Just wep -> case mcpDocumentSymbols wep f of
          Nothing -> pure (Left (-32602, "unknown file: " ++ f, Nothing))
          Just syms -> pure (Right (jObj
            [ ("symbols", jArr [jObj [("name", jStr n)
                                    , ("file", jStr (spanFile sp))
                                    , ("span", jStr (spanToString sp))]
                               | (n, sp) <- syms]) ]))
    _otherwise ->
      pure (Left (-32602, "document_symbols needs epoch/file", Nothing))

doCallPrepare :: RpcEnv -> JVal -> IO RpcResult
doCallPrepare env params =
  case (getNum "epoch" params, getStr "file" params,
        getNum "line" params, getNum "col" params) of
    (Just e, Just f, Just l, Just c) -> do
      mep <- lookupEpoch (rpcStore env) (ep e)
      case mep of
        Nothing -> pure (srvErr "unknown epoch")
        Just wep -> case mcpCallPrepare wep f (fromInteger l)
                                           (fromInteger c) of
          Left err
            | "symbol-bad-position" `isPrefixOf` err
              || "symbol-unknown-file" `isPrefixOf` err
              || "symbol-no-symbol" `isPrefixOf` err ->
                pure (Left (-32602, err, Nothing))
            | otherwise -> pure (srvErr err)
          Right (name, sp) -> pure (Right (jObj
            [ ("name", jStr name)
            , ("file", jStr (spanFile sp))
            , ("span", jStr (spanToString sp)) ]))
    _otherwise ->
      pure (Left (-32602, "call_prepare needs epoch/file/line/col"
                 , Nothing))

doCallIncoming :: RpcEnv -> JVal -> IO RpcResult
doCallIncoming env params =
  case (getNum "epoch" params, getStr "symbol" params) of
    (Just e, Just sym)
      | not (null sym) -> do
          mep <- lookupEpoch (rpcStore env) (ep e)
          case mep of
            Nothing -> pure (srvErr "unknown epoch")
            Just wep -> case mcpCallIncoming wep sym of
              Left err
                | "symbol-bad-query" `isPrefixOf` err ->
                    pure (Left (-32602, err, Nothing))
                | otherwise -> pure (srvErr err)
              Right callers -> pure (Right (jObj
                [ ("symbol", jStr sym)
                , ("callers", jArr [jObj [("name", jStr n)
                                         , ("file", jStr (spanFile sp))
                                         , ("span", jStr (spanToString sp))]
                                    | (n, sp) <- callers]) ]))
    (Just _e, Just _sym) ->
      pure (Left (-32602, "call_incoming needs a non-empty symbol"
                 , Nothing))
    _otherwise ->
      pure (Left (-32602, "call_incoming needs epoch/symbol", Nothing))

doCallOutgoing :: RpcEnv -> JVal -> IO RpcResult
doCallOutgoing env params =
  case (getNum "epoch" params, getStr "symbol" params) of
    (Just e, Just sym)
      | not (null sym) -> do
          mep <- lookupEpoch (rpcStore env) (ep e)
          case mep of
            Nothing -> pure (srvErr "unknown epoch")
            Just wep -> case mcpCallOutgoing wep sym of
              Left err
                | "symbol-bad-query" `isPrefixOf` err ->
                    pure (Left (-32602, err, Nothing))
                | otherwise -> pure (srvErr err)
              Right callees -> pure (Right (jObj
                [ ("symbol", jStr sym)
                , ("callees", jArr [jObj [("name", jStr n)
                                         , ("file", jStr (spanFile sp))
                                         , ("span", jStr (spanToString sp))]
                                    | (n, sp) <- callees]) ]))
    (Just _e, Just _sym) ->
      pure (Left (-32602, "call_outgoing needs a non-empty symbol"
                 , Nothing))
    _otherwise ->
      pure (Left (-32602, "call_outgoing needs epoch/symbol", Nothing))

-- Note [Slice 19 unified MCP call hierarchy method]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- @ghcd.call_hierarchy@ (and the @ghcd_call_hierarchy@ spelling)
-- is a dispatcher method over the same resident epoch store as the
-- ten listed tools, additionally reachable through @tools/call@
-- (see 'extraCallTools' in 'GhcdMcpTools'); @tools/list@ keeps
-- reporting exactly the ten normative tools. It takes
-- @epoch\/file\/line\/col@ and answers the prepared symbol with
-- its incoming and outgoing calls in one response, through the
-- exact 'mcpCallHierarchy' engine (which shares the Slice 11
-- prepare/incoming/outgoing core, see Note [Slice 19 unified MCP
-- call hierarchy] in 'GhcdMcpTools'). A refused lookup mutates
-- nothing: unknown files, invalid positions and span misses are
-- @-32602@, unknown epochs keep @-32000@, and a missing parameter
-- is @-32602@.
--
-- See Note [Slice 19 unified MCP call hierarchy method] at
-- 'doCallHierarchy'.
doCallHierarchy :: RpcEnv -> JVal -> IO RpcResult
doCallHierarchy env params =
  case (getNum "epoch" params, getStr "file" params,
        getNum "line" params, getNum "col" params) of
    (Just e, Just f, Just l, Just c) -> do
      mep <- lookupEpoch (rpcStore env) (ep e)
      case mep of
        Nothing -> pure (srvErr "unknown epoch")
        Just wep -> case mcpCallHierarchy wep f (fromInteger l)
                                              (fromInteger c) of
          Left err
            | "symbol-" `isPrefixOf` err ->
                pure (Left (-32602, err, Nothing))
            | otherwise -> pure (srvErr err)
          Right (name, sp, callers, callees) ->
            pure (Right (jObj
              [ ("name", jStr name)
              , ("file", jStr f)
              , ("span", jStr (spanToString sp))
              , ("callers", jArr [jObj [("name", jStr n)
                                       , ("file", jStr (spanFile sp2))
                                       , ("span", jStr (spanToString sp2))]
                                  | (n, sp2) <- callers])
              , ("callees", jArr [jObj [("name", jStr n)
                                       , ("file", jStr (spanFile sp3))
                                       , ("span", jStr (spanToString sp3))]
                                  | (n, sp3) <- callees]) ]))
    _otherwise ->
      pure (Left (-32602, "call_hierarchy needs epoch/file/line/col"
                 , Nothing))

-- Note [Slice 20 MCP dependency-graph impact method]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- @ghcd.scc_impact@ (and the @ghcd_scc_impact@ spelling) is a
-- dispatcher method over the same resident epoch store as the ten
-- listed tools, additionally reachable through @tools/call@ (see
-- 'extraCallTools' in 'GhcdMcpTools'); @tools/list@ keeps reporting
-- exactly the ten normative tools. It takes @epoch\/symbol@ (the
-- symbol key names one declaration or one epoch file, see Note
-- [Slice 20 MCP dependency-graph impact scope] in 'GhcdMcpTools')
-- and answers the changed declarations, their transitive
-- dependents, the invalidation scope and the owning files in one
-- response through the exact 'mcpSccImpact' engine. A refused lookup
-- mutates nothing: an empty key or an unresolvable symbol is
-- @-32602@, unknown epochs keep @-32000@, and a missing parameter is
-- @-32602@.
--
-- See Note [Slice 20 MCP dependency-graph impact method] at
-- 'doSccImpact'.
doSccImpact :: RpcEnv -> JVal -> IO RpcResult
doSccImpact env params =
  case (getNum "epoch" params, getStr "symbol" params) of
    (Just e, Just sym)
      | not (null sym) -> do
          mep <- lookupEpoch (rpcStore env) (ep e)
          case mep of
            Nothing -> pure (srvErr "unknown epoch")
            Just wep -> case mcpSccImpact wep sym of
              Left err
                | "symbol-" `isPrefixOf` err ->
                    pure (Left (-32602, err, Nothing))
                | otherwise -> pure (srvErr err)
              Right impact -> pure (Right (renderSccImpact impact))
    (Just _e, Just _sym) ->
      pure (Left (-32602, "scc_impact needs a non-empty symbol"
                 , Nothing))
    _otherwise ->
      pure (Left (-32602, "scc_impact needs epoch/symbol", Nothing))

-- Note [Slice 21 MCP typed-hole candidates method]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- @ghcd.type_hole_candidates@ (and the
-- @ghcd_type_hole_candidates@ spelling) is a dispatcher method
-- over the same resident epoch store as the ten listed tools,
-- additionally reachable through @tools/call@ (see
-- 'extraCallTools' in 'GhcdMcpTools'); @tools/list@ keeps
-- reporting exactly the ten normative tools. It takes
-- @epoch\/symbol@ (the symbol names one declaration, see Note
-- [Slice 21 MCP typed-hole candidates] in 'GhcdMcpTools') and
-- answers the declaration plus its deterministic sorted candidate
-- list through the exact 'mcpHoleCandidates' engine. A refused
-- lookup mutates nothing: an empty key, an unresolvable symbol, a
-- declaration with no holes and an unparsable body are @-32602@,
-- unknown epochs keep @-32000@, and a missing parameter is
-- @-32602@.
--
-- See Note [Slice 21 MCP typed-hole candidates method] at
-- 'doHoleCandidates'.
doHoleCandidates :: RpcEnv -> JVal -> IO RpcResult
doHoleCandidates env params =
  case (getNum "epoch" params, getStr "symbol" params) of
    (Just e, Just sym)
      | not (null sym) -> do
          mep <- lookupEpoch (rpcStore env) (ep e)
          case mep of
            Nothing -> pure (srvErr "unknown epoch")
            Just wep -> case mcpHoleCandidates wep sym of
              Left err
                | "hole-" `isPrefixOf` err ->
                    pure (Left (-32602, err, Nothing))
                | otherwise -> pure (srvErr err)
              Right rep -> pure (Right (renderHoleCandidates rep))
    (Just _e, Just _sym) ->
      pure (Left (-32602, "type_hole_candidates needs a non-empty symbol"
                 , Nothing))
    _otherwise ->
      pure (Left (-32602, "type_hole_candidates needs epoch/symbol"
                 , Nothing))

-- Note [Position and shadow evaluation methods]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- @ghcd.type_at@ and @ghcd.eval_shadow@ are dispatcher methods over the
-- same resident epoch store as the ten listed tools, additionally
-- reachable through @tools/call@ (see 'extraCallTools' in
-- 'GhcdMcpTools'); @tools/list@ keeps reporting exactly the ten
-- normative tools. Both read the shadow epoch only: no thunk is ever
-- forced and no code is executed. @type_at@ resolves @(file, line,
-- col)@ at an enclosing-scope @depth@ (@0@ is innermost; both default
-- to @0@ when absent) through 'GhcdMcpTools.mcpTypeAt', with the
-- signature deterministically truncated; @eval_shadow@ resolves the
-- head symbol of an expression (module-qualified @Mod.name@ included)
-- through 'GhcdMcpTools.mcpEvalShadow' and describes it (the same
-- peek-without-forcing contract as DAP @evaluate@ outside a @repl@
-- context), refusing over-long, too-deep and unsafe expressions
-- before any resolution. Unknown epochs, span misses and unresolvable
-- symbols keep the dispatcher code (@-32000@); unknown files, invalid
-- positions, malformed depths and unsafe shadows are @-32602@, and a
-- missing parameter is @-32602@.
doTypeAt :: RpcEnv -> JVal -> IO RpcResult
doTypeAt env params = case (getNum "epoch" params, getStr "file" params, getNum "line" params) of
  (Just e, Just f, Just l) -> do
    mep <- lookupEpoch (rpcStore env) (ep e)
    case mep of
      Nothing -> pure (srvErr "unknown epoch")
      Just wep ->
        let c = maybe 0 fromInteger (getNum "col" params)
            depth = maybe 0 fromInteger (getNum "depth" params)
        in case mcpTypeAt wep f (fromInteger l) c depth of
          Left err
            | "type-bad-position" `isPrefixOf` err
              || "type-bad-depth" `isPrefixOf` err
              || "type-unknown-file" `isPrefixOf` err ->
                pure (Left (-32602, err, Nothing))
            | otherwise -> pure (srvErr err)
          Right (name, sig, sp) -> pure (Right (jObj
            [ ("symbol", jStr name)
            , ("signature", jStr sig)
            , ("file", jStr f)
            , ("span", jStr (spanToString sp))
            ]))
  _otherwise -> pure (Left (-32602, "type_at needs epoch/file/line", Nothing))

doEvalShadow :: RpcEnv -> JVal -> IO RpcResult
doEvalShadow env params = case (getNum "epoch" params, getStr "expression" params) of
  (Just e, Just expr) -> do
    mep <- lookupEpoch (rpcStore env) (ep e)
    case mep of
      Nothing -> pure (srvErr "unknown epoch")
      Just wep ->
        let depth = maybe slice12MaxDepth fromInteger (getNum "depth" params)
        in case mcpEvalShadow wep expr depth of
          Left err
            | "shadow-unknown-symbol" `isPrefixOf` err ->
                pure (srvErr err)
            | "shadow-" `isPrefixOf` err ->
                pure (Left (-32602, err, Nothing))
            | otherwise -> pure (srvErr err)
          Right (name, sig, forced) -> pure (Right (jObj
            [ ("expression", jStr expr)
            , ("symbol", jStr name)
            , ("signature", jStr sig)
            , ("span", jStr (spanToString (mcpShadowSpan wep name)))
            , ("forced", jBool forced)
            ]))
  _otherwise -> pure (Left (-32602, "eval_shadow needs epoch/expression", Nothing))

-- Note [Slice 16 shadow inspection and hot-swap status methods]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- @ghcd.shadow_inspect@ and @ghcd.hotswap_status@ are dispatcher
-- methods over the same resident epoch store as the ten listed tools,
-- additionally reachable through @tools/call@ (see 'extraCallTools'
-- in 'GhcdMcpTools'); @tools/list@ keeps reporting exactly the ten
-- normative tools. Both are pure epoch queries: a refused lookup
-- mutates nothing. @shadow_inspect@ takes
-- @epoch\/symbol\/fuel?\/blackholes?@: a missing or empty symbol is
-- @-32602@, an out-of-range fuel and a malformed @blackholes@ list
-- are @-32602@, an unknown epoch or unresolvable symbol keeps the
-- dispatcher code (@-32000@). @hotswap_status@ takes @epoch@ and
-- reports the generation, file count and declaration count; a missing
-- epoch is @-32602@, an unknown epoch keeps @-32000@.
--
-- See Note [Slice 16 MCP shadow inspection and hot-swap status] in
-- 'GhcdMcpTools'.
doShadowInspect :: RpcEnv -> JVal -> IO RpcResult
doShadowInspect env params = case (getNum "epoch" params, getStr "symbol" params) of
  (Just e, Just sym) -> do
    mep <- lookupEpoch (rpcStore env) (ep e)
    case mep of
      Nothing -> pure (srvErr "unknown epoch")
      Just wep ->
        let fuel = maybe mcpShadowFuelMax fromInteger (getNum "fuel" params)
        in case blackholesOf params of
          Left err -> pure (Left (-32602, err, Nothing))
          Right bhs -> case mcpShadowInspect wep sym bhs fuel of
            Left err
              | "shadow-unknown-symbol" `isPrefixOf` err ->
                  pure (srvErr err)
              | "shadow-" `isPrefixOf` err ->
                  pure (Left (-32602, err, Nothing))
              | otherwise -> pure (srvErr err)
            Right b -> pure (Right (jObj
              [ ("symbol", jStr (sbName b))
              , ("signature", jStr (sbSig b))
              , ("state", jStr (sbState b))
              , ("rendered", jStr (sbRendered b))
              , ("references", jArr (map jStr (sbRefs b)))
              , ("span", jStr (spanToString (mcpShadowSpan wep (sbName b))))
              , ("forced", jBool (sbForced b))
              ]))
  (Nothing, _sym) ->
    pure (Left (-32602, "shadow_inspect needs epoch/symbol", Nothing))
  (Just _e, Nothing) ->
    pure (Left (-32602, "shadow_inspect needs epoch/symbol", Nothing))
  where
    blackholesOf :: JVal -> Either String [String]
    blackholesOf (JObject kvs) = case lookup "blackholes" kvs of
      Nothing -> Right []
      Just (JArray xs) -> mapM holeOf xs
      Just _nonArray ->
        Left "shadow-bad-blackholes: blackholes must be a string array"
    blackholesOf _nonObject = Right []
    holeOf :: JVal -> Either String String
    holeOf (JString s) = Right s
    holeOf _nonString =
      Left "shadow-bad-blackholes: blackholes must be a string array"

doHotSwapStatus :: RpcEnv -> JVal -> IO RpcResult
doHotSwapStatus env params = case getNum "epoch" params of
  Just e -> do
    mep <- lookupEpoch (rpcStore env) (ep e)
    case mep of
      Nothing -> pure (srvErr "unknown epoch")
      Just wep ->
        let (gen, files, decls) = mcpHotSwapStatus wep
        in pure (Right (jObj
          [ ("generation", jNum (toInteger gen))
          , ("files", jNum (toInteger files))
          , ("declarations", jNum (toInteger decls))
          ]))
  Nothing ->
    pure (Left (-32602, "hotswap_status needs epoch", Nothing))

-- Note [Slice 18 MCP rename-by-symbol and hot-swap diff methods]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- @ghcd.rename_symbol@ (@ghcd_rename_symbol@ alias) and
-- @ghcd.hot_swap_diff@ (@ghcd_hot_swap_diff@ alias) are dispatcher
-- methods over the same resident epoch store as the ten listed
-- tools, additionally reachable through @tools/call@ (see
-- 'extraCallTools' in 'GhcdMcpTools'); @tools/list@ keeps reporting
-- exactly the ten normative tools. Both are pure epoch queries: a
-- refused call mutates nothing. @rename_symbol@ takes
-- @epoch\\/symbol\\/new_name@: an empty symbol, reserved, colliding,
-- foreign or invalid-module target is @-32602@, an unknown epoch or
-- unresolvable symbol keeps the dispatcher code (@-32000@), and a
-- missing parameter is @-32602@. @hot_swap_diff@ takes
-- @epoch\\/other_epoch\\/breakpoints@ (@{file, line}@ rows) and
-- reports the exact changed, added and removed functions plus the
-- affected breakpoints; unknown epochs are @-32000@, a missing
-- parameter or a mistyped breakpoint table is @-32602@.
--
-- See Note [Slice 18 MCP rename-by-symbol and hot-swap epoch diff]
-- in 'GhcdMcpTools'.
doRenameSymbol :: RpcEnv -> JVal -> IO RpcResult
doRenameSymbol env params =
  case (getNum "epoch" params, getStr "symbol" params,
        getStr "new_name" params) of
    (Just e, Just sym, Just newN) -> do
      mep <- lookupEpoch (rpcStore env) (ep e)
      case mep of
        Nothing -> pure (srvErr "unknown epoch")
        Just wep ->
          case mcpRenameSymbol wep sym newN of
            Left err
              | "rename-bad-symbol" `isPrefixOf` err ->
                  pure (Left (-32602, err, Nothing))
              | "rename-reserved-name" `isPrefixOf` err ->
                  pure (Left (-32602, err, Nothing))
              | "rename-collision" `isPrefixOf` err ->
                  pure (Left (-32602, err, Nothing))
              | "rename-foreign-symbol" `isPrefixOf` err ->
                  pure (Left (-32602, err, Nothing))
              | "rename-bad-module" `isPrefixOf` err ->
                  pure (Left (-32602, err, Nothing))
              | otherwise -> pure (srvErr err)
            Right plan -> pure (Right (jObj
              [ ("file", jStr (mrpFile plan))
              , ("symbol", jStr (mrpSymbol plan))
              , ("new_name", jStr (mrpNewName plan))
              , ("sites", jArr
                  [ jObj [ ("name", jStr n)
                         , ("file", jStr (spanFile sp))
                         , ("span", jStr (spanToString sp)) ]
                  | (n, sp) <- mrpSites plan ])
              ]))
    _otherwise ->
      pure (Left (-32602, "rename_symbol needs epoch/symbol/new_name"
                 , Nothing))

doHotSwapDiff :: RpcEnv -> JVal -> IO RpcResult
doHotSwapDiff env params =
  case (getNum "epoch" params, getNum "other_epoch" params) of
    (Just e, Just o) -> do
      mold <- lookupEpoch (rpcStore env) (ep e)
      mnew <- lookupEpoch (rpcStore env) (ep o)
      case (mold, mnew) of
        (Just oldEp, Just newEp) -> case bpsOf params of
          Left err -> pure (Left (-32602, err, Nothing))
          Right bps ->
            let d = mcpHotSwapDiff oldEp newEp bps
            in pure (Right (jObj
              [ ("generation", jNum (toInteger (epId newEp)))
              , ("changed", jArr (map jStr (hsdChanged d)))
              , ("added", jArr (map jStr (hsdAdded d)))
              , ("removed", jArr (map jStr (hsdRemoved d)))
              , ("affectedBreakpoints", jArr
                  [ jObj [ ("file", jStr f)
                         , ("line", jNum (toInteger l)) ]
                  | (f, l) <- hsdAffected d ])
              ]))
        _missing -> pure (srvErr "unknown epoch")
    _otherwise ->
      pure (Left (-32602
                 , "hot_swap_diff needs epoch/other_epoch/breakpoints"
                 , Nothing))
  where
    bpsOf :: JVal -> Either String [(String, [Int])]
    bpsOf (JObject kvs) = case lookup "breakpoints" kvs of
      Just (JArray xs) -> Right (concatMap one xs)
      Just _nonArray ->
        Left "hot_swap_diff breakpoints must be an array"
      Nothing -> Right []
    bpsOf _nonObject =
      Left "hot_swap_diff breakpoints must be an array"
    one :: JVal -> [(String, [Int])]
    one (JObject fs) = case (lookup "file" fs, lookup "line" fs) of
      (Just (JString f), Just (JNumber l))
        | not (null f) && l >= 1 -> [(f, [fromInteger l])]
      _otherwise -> []
    one _nonObject = []

-- Note [Slice 17 MCP cross references, watchpoint and symbol search methods]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- @ghcd.cross_refs@, @ghcd.watchpoint@ and @ghcd.symbol_search@ are
-- dispatcher methods over the same resident epoch store as the ten
-- listed tools, additionally reachable through @tools/call@ (see
-- 'extraCallTools' in 'GhcdMcpTools'); @tools/list@ keeps reporting
-- exactly the ten normative tools. All three are pure queries: a
-- refused call mutates nothing. @cross_refs@ takes
-- @epoch\/symbol\/limit?\/includeDeclaration?@: a missing or empty
-- symbol, a non-positive limit and an unknown symbol are @-32602@,
-- an unknown epoch keeps the dispatcher code (@-32000@).
-- @watchpoint@ takes @known_refs\/reference\/access@: unknown
-- references and access types are @-32602@ with the exact DAP
-- messages (shared vocabulary, zero duplicated logic). Missing
-- parameters are @-32602@. @symbol_search@ takes
-- @epoch\/query\/limit?@: a missing or empty query and a
-- non-positive limit are @-32602@, an unknown epoch keeps @-32000@.
--
-- See Note [Slice 17 MCP cross references, watchpoints and symbol
-- search] in 'GhcdMcpTools'.
doCrossRefs :: RpcEnv -> JVal -> IO RpcResult
doCrossRefs env params =
  case (getNum "epoch" params, getStr "symbol" params) of
    (Just e, Just sym) -> do
      mep <- lookupEpoch (rpcStore env) (ep e)
      case mep of
        Nothing -> pure (srvErr "unknown epoch")
        Just wep ->
          let limit = maybe mcpSlice17Cap fromInteger (getNum "limit" params)
              includeDecl = maybe True id (getBool "includeDeclaration" params)
          in case mcpCrossRefs wep sym limit includeDecl of
            Left err -> pure (Left (-32602, err, Nothing))
            Right rows -> pure (Right (jObj
              [ ("symbols", jArr
                  [ jObj [ ("name", jStr n)
                         , ("file", jStr (spanFile sp))
                         , ("span", jStr (spanToString sp))
                         , ("role", jStr r) ]
                  | (n, sp, r) <- rows ]) ]))
    (Nothing, _sym) ->
      pure (Left (-32602, "cross_refs needs epoch/symbol", Nothing))
    (Just _e, Nothing) ->
      pure (Left (-32602, "cross_refs needs epoch/symbol", Nothing))

doWatchpoint :: JVal -> IO RpcResult
doWatchpoint params =
  case (knownRefsOf params, getNum "reference" params, getStr "access" params) of
    (Just known, Just ref, Just access) ->
      case mcpWatchpoint (map fromInteger known) (fromInteger ref) access of
        Left err -> pure (Left (-32602, err, Nothing))
        Right (r, a) -> pure (Right (jObj
          [ ("reference", jNum (toInteger r))
          , ("accessType", jStr a)
          , ("verified", jBool True)
          ]))
    _otherwise ->
      pure (Left (-32602, "watchpoint needs known_refs/reference/access", Nothing))
  where
    knownRefsOf :: JVal -> Maybe [Integer]
    knownRefsOf (JObject kvs) = case lookup "known_refs" kvs of
      Just (JArray xs) -> mapM refOf xs
      _otherwise -> Nothing
    knownRefsOf _nonObject = Nothing
    refOf :: JVal -> Maybe Integer
    refOf (JNumber n) = Just n
    refOf _nonNumber = Nothing

doSymbolSearch :: RpcEnv -> JVal -> IO RpcResult
doSymbolSearch env params =
  case (getNum "epoch" params, getStr "query" params) of
    (Just e, Just q) -> do
      mep <- lookupEpoch (rpcStore env) (ep e)
      case mep of
        Nothing -> pure (srvErr "unknown epoch")
        Just wep ->
          let limit = maybe mcpSlice17Cap fromInteger (getNum "limit" params)
          in case mcpSymbolSearch wep q limit of
            Left err -> pure (Left (-32602, err, Nothing))
            Right hits -> pure (Right (jObj
              [ ("symbols", jArr
                  [ jObj [ ("name", jStr n)
                         , ("file", jStr (spanFile sp))
                         , ("span", jStr (spanToString sp))
                         , ("kind", jNum (toInteger k))
                         , ("containerName", jStr c) ]
                  | (n, sp, k, c) <- hits ]) ]))
    (Nothing, _q) ->
      pure (Left (-32602, "symbol_search needs epoch/query", Nothing))
    (Just _e, Nothing) ->
      pure (Left (-32602, "symbol_search needs epoch/query", Nothing))

getBool :: String -> JVal -> Maybe Bool
getBool k (JObject kvs) = case lookup k kvs of
  Just (JBool b) -> Just b
  Just _nonBool -> Nothing
  Nothing -> Nothing
getBool _k _nonObject = Nothing

doCommit :: RpcEnv -> JVal -> IO RpcResult
doCommit env params = case getNum "epoch" params of
  Just e -> do
    ok <- commitOverlay (rpcStore env) (ep e)
    if ok then pure (Right (jObj [("committed", jBool True)]))
          else pure (srvErr ("unknown epoch " ++ show e))
  Nothing -> pure (Left (-32602, "commit_overlay needs epoch", Nothing))

doStatus :: RpcEnv -> IO RpcResult
doStatus env = do
  st <- readStore (rpcStore env)
  pure (Right (jObj
    [ ("tools", jArr (map jStr toolNames))
    , ("live_branches", jNum (toInteger (stBranchesN st)))
    , ("disk_bytes", jNum (stDisk st))
    ]))

-- | Total request dispatcher over one newline-delimited frame.
dispatch :: RpcEnv -> String -> IO (Maybe String)
dispatch env frame = case parseJson frame of
  Left _parseErr -> pure (renderErr JNull (-32700) "parse error" Nothing)
  Right req -> do
    r <- dispatchOne env req
    pure (fmap renderJson r)
  where
    renderErr i code msg mdata = Just (renderJson (jObj
      [ ("jsonrpc", jStr "2.0")
      , ("id", i)
      , ("error", jObj [("code", jNum code), ("message", jStr msg), ("data", maybe jNull id mdata)])
      ]))

-- Internal: re-read store counters without importing internals twice.
readStore :: MVar EpochStore -> IO (Int, Integer)
readStore mv = do
  b <- storeLiveBranches mv
  w <- storeDiskWrites mv
  pure (b, w)

stBranchesN :: (Int, Integer) -> Int
stBranchesN = fst

stDisk :: (Int, Integer) -> Integer
stDisk = snd

