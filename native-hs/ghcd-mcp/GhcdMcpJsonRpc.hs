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
  , RpcEnv (..)
  ) where

import Control.Concurrent.MVar (MVar)
import qualified Data.Map.Strict as Map
import Data.Word (Word64)
import GhcdMcpEpoch
import GhcdMcpJson
import GhcdMcpTools
import GhcdMcpTypes hiding (symIdOf)

-- | Server environment: the resident epoch store.
data RpcEnv = RpcEnv
  { rpcStore :: !(MVar EpochStore)
  }

-- | Parse @"unit.mod.ns.occ"@ back to a 'SymId' (module may contain dots:
-- split from the right for ns/occ, from the left for unit... unit hash is
-- opaque, so we parse @occ@, @ns@ from the right and hash the rest).
-- | Field parser shared by unit/mod/occ components.
readDec :: String -> Maybe Integer
readDec s = case reads s of
  [(n, "")] -> Just n
  _nonNumber -> Nothing

ep :: Integer -> EpochId
ep = fromInteger

symIdFromString :: String -> Maybe SymId
symIdFromString s = case reverse (splitDot s) of
  (occS : nsS : rest) | length rest >= 2 ->
    case (readDec occS, readDec nsS, rest) of
      (Just o, Just n, _) ->
        let r = reverse rest
            u = case r of
              (x : _) -> readDec x
              [] -> Nothing
            m = case reverse r of
              (y : _) -> readDec y
              [] -> Nothing
        in case (u, m) of
          (Just uu, Just mm) ->
            Just (SymId (fromInteger uu) (fromInteger (mm `mod` 4294967291)) (toNs (fromInteger n)) (fromInteger o))
          (Nothing, _mod) -> Nothing
          (Just _unit, Nothing) -> Nothing
      (Just _o, Nothing, _rest) -> Nothing
      (Nothing, _ns, _rest) -> Nothing
  _malformed -> Nothing
  where
    splitDot [] = [[]]
    splitDot ('.' : rest) = [] : splitDot rest
    splitDot (c : rest) = case splitDot rest of
      (w : ws) -> (c : w) : ws
      [] -> [[c]]
    toNs :: Integer -> NameSpaceTag
    toNs 1 = NsType
    toNs 2 = NsDataCon
    toNs _ = NsValue

-- | Dispatch one parsed request object. Returns 'Nothing' for
-- notifications (no @id@).
dispatchOne :: RpcEnv -> JVal -> IO (Maybe JVal)
dispatchOne env req = case req of
  JObject kvs -> case lookup "method" kvs of
    Just (JString m) -> do
      let params = maybe (JObject []) id (lookup "params" kvs)
          mid = lookup "id" kvs
      res <- callMethod env m params
      case mid of
        Nothing -> pure Nothing
        Just i -> pure (Just (envelope i res))
    Just _nonString -> pure (mkErr JNull (-32600) "invalid request: missing method" Nothing)
    Nothing -> pure (mkErr JNull (-32600) "invalid request: missing method" Nothing)
  JArray _xs -> pure (mkErr JNull (-32600) "invalid request: not an object" Nothing)
  JString _s -> pure (mkErr JNull (-32600) "invalid request: not an object" Nothing)
  JNumber _n -> pure (mkErr JNull (-32600) "invalid request: not an object" Nothing)
  JBool _b -> pure (mkErr JNull (-32600) "invalid request: not an object" Nothing)
  JNull -> pure (mkErr JNull (-32600) "invalid request: not an object" Nothing)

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

-- | Method table: the six tools + commit_overlay + status.
callMethod :: RpcEnv -> String -> JVal -> IO RpcResult
callMethod env m params = case m of
  "ghcd.speculate_patch" -> doSpeculate env params
  "ghcd.get_decl_slice" -> doSlice env params
  "ghcd.inspect_holes" -> doInspect env params
  "ghcd.fill_hole" -> doFill env params
  "ghcd.audit_perf_facts" -> doAudit env params
  "ghcd.check_equiv" -> doEquiv env params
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
      Just es -> do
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
  (Just _base, Just _nonArray) -> pure (Left (-32602, "speculate_patch needs base_epoch + edits", Nothing))
  (Just _base, Nothing) -> pure (Left (-32602, "speculate_patch needs base_epoch + edits", Nothing))
  (Nothing, _edits) -> pure (Left (-32602, "speculate_patch needs base_epoch + edits", Nothing))
  where
    parseEdit (JObject kvs) = do
      f <- case lookup "file" kvs of Just (JString s) -> Just s; _other -> Nothing
      sl <- case lookup "start_line" kvs of Just (JNumber n) -> Just (fromInteger n); _other -> Nothing
      el <- case lookup "end_line" kvs of Just (JNumber n) -> Just (fromInteger n); _other -> Nothing
      rep <- case lookup "replacement" kvs of
        Just (JArray ls) -> mapM (\x -> case x of JString s -> Just s; _other -> Nothing) ls
        _other -> Nothing
      Just (TextEdit f sl el rep)
    parseEdit _nonObject = Nothing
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

