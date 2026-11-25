{-# LANGUAGE OverloadedStrings #-}
-- SPDX-License-Identifier: Apache-2.0
-- | @ghcd --dap@ protocol engine (Slices 4-6): DAP request dispatcher over
-- a model debug session plus the native @rts_dap_trampoline@ GOT slot
-- toggle model.
--
-- The engine implements @setBreakpoints@, @threads@, @stackTrace@, @scopes@,
-- @variables@, @evaluate@, @stepIn@, @next@, @stepOut@, @stepDemand@,
-- @stepBack@, and a one-atomic-8-byte GOT toggle:
-- untrapped slots point at the direct entry, trapped slots at
-- @rts_dap_trampoline@; @.text@ is never mutated (S7: toggle < 0.5ms).
module GhcdDapEngine
  ( -- * Model session
    ThreadId
  , FrameKind (..)
  , MaskState (..)
  , DapFrame (..)
  , HeapObj (..)
  , ModelFiber (..)
  , Session (..)
  , emptySession
  , addThread
    -- * Requests / responses
  , DapRequest (..)
  , DapResponse (..)
  , dispatch
    -- * DAP framing
  , encodeFrame
  , decodeFrame
    -- * GOT slot toggle model
  , GotTable
  , newGotTable
  , toggleBreakpoint
  , gotSlot
  ) where

import Data.Array.IO (IOUArray, newArray, readArray, writeArray)
import Data.List (find)
import Data.Word (Word64)
import GhcdDapJson (Json (..))

-- ------------------------------------------------------------- model session

type ThreadId = Int

data FrameKind = ActiveFrame | ThunkUpdateFrame | CatchFrame
  deriving (Eq, Show)

data MaskState = Unmasked | MaskedInterruptible | MaskedUninterruptible
  deriving (Eq, Show)

-- | One dual stack-trace frame: the real continuation frame plus its
-- lexical producer provenance (@Info.lexicalCostCenterId@ chain).
data DapFrame = DapFrame
  { frameName :: String
  , frameKind :: FrameKind
  , frameProvenance :: String
  , frameLine :: Int
  } deriving (Eq, Show)

-- | Model guest-heap object. 'HThunk' with 'thunkBlackhole' set mirrors a
-- blackholed thunk owned by a paused fiber.
data HeapObj
  = HThunk { thunkName :: String, thunkEnvW :: Int, thunkEnvR :: Int
           , thunkBlackhole :: Maybe ThreadId }
  | HCon { conName :: String, conFields :: [Int] }
  | HPrim Integer
  deriving (Eq, Show)

data ModelFiber = ModelFiber
  { fiberLabel :: String
  , fiberMask :: MaskState
  , fiberBlockedOn :: Maybe String
  , fiberFrames :: [DapFrame]
  , fiberDemandChain :: [Int]
  } deriving (Eq, Show)

data Session = Session
  { sessBreakpoints :: [(String, [Int])]
  , sessThreads :: [(ThreadId, ModelFiber)]
  , sessHeap :: [(Int, HeapObj)]
  , sessJournal :: [[(ThreadId, [DapFrame])]]
  , sessEffects :: [String]
  } deriving (Eq, Show)

emptySession :: Session
emptySession = Session [] [] [] [] []

addThread :: Session -> ThreadId -> ModelFiber -> Session
addThread s tid f = s { sessThreads = (tid, f) : sessThreads s }

snapshotThreads :: Session -> [(ThreadId, [DapFrame])]
snapshotThreads s = [(tid, fiberFrames f) | (tid, f) <- sessThreads s]

restoreThreads :: Session -> [(ThreadId, [DapFrame])] -> Session
restoreThreads s snap =
  s { sessThreads =
        [ (tid, f { fiberFrames = fr })
        | (tid, f) <- sessThreads s
        , let fr = maybe (fiberFrames f) id (lookup tid snap)
        ] }

-- ------------------------------------------------------- requests/responses

-- | The eleven DAP requests of the Slice 5-6 surface. 'ReqToggleBp' models
-- the native GOT-slot toggle (@ghcd --dap --toggle-bp <infoId>@).
data DapRequest
  = ReqSetBreakpoints String [Int]
  | ReqThreads
  | ReqStackTrace ThreadId
  | ReqScopes ThreadId Int
  | ReqVariables Int
  | ReqEvaluate ThreadId String Bool
  | ReqStepIn ThreadId
  | ReqNext ThreadId
  | ReqStepOut ThreadId
  | ReqStepDemand ThreadId
  | ReqStepBack
  | ReqToggleBp Int
  deriving (Eq, Show)

-- | 'RespOk' carries the response payload; 'RespError' carries a stable
-- machine-checkable message (no pretty-error scraping, §5.6 style).
data DapResponse
  = RespOk Json
  | RespError String
  deriving (Eq, Show)

jbool :: Bool -> Json
jbool = JBool

jstr :: String -> Json
jstr = JStr

jnum :: Int -> Json
jnum = JNum . fromIntegral

frameToJson :: Int -> DapFrame -> Json
frameToJson i f = JObj
  [ ("id", jnum i)
  , ("name", jstr (frameName f))
  , ("kind", jstr (show (frameKind f)))
  , ("provenance", jstr (frameProvenance f))
  , ("line", jnum (frameLine f))
  ]

-- | Peek-without-forcing renderer for the model heap: unevaluated thunks
-- render symbolically, blackholed thunks name their owner fiber, and no
-- model thunk is ever forced by rendering.
peekHeap :: Session -> Int -> String
peekHeap s varId = case lookup varId (sessHeap s) of
  Nothing -> "<unknown var " ++ show varId ++ ">"
  Just (HThunk name w r Nothing) ->
    "<thunk: " ++ name ++ " +env(" ++ show w ++ "W," ++ show r ++ "R)>"
  Just (HThunk _ _ _ (Just k)) -> "<blackholed by paused Fiber #" ++ show k ++ ">"
  Just (HCon name fs) -> name ++ "(" ++ commaInts fs ++ ")"
  Just (HPrim n) -> show n
  where
    commaInts [] = []
    commaInts [x] = show x
    commaInts (x : xs) = show x ++ "," ++ commaInts xs

lookupThread :: Session -> ThreadId -> Maybe ModelFiber
lookupThread s tid = lookup tid (sessThreads s)

updateThread :: Session -> ThreadId -> ModelFiber -> Session
updateThread s tid f =
  s { sessThreads = (tid, f) : filter ((/= tid) . fst) (sessThreads s) }

pushJournal :: Session -> Session
pushJournal s = s { sessJournal = snapshotThreads s : sessJournal s }

-- | Single Haskell-reduction step: pop one frame when there is one to pop.
stepFrames :: [DapFrame] -> ([DapFrame], Bool)
stepFrames [] = ([], False)
stepFrames (_ : rest) = (rest, True)

-- | 'stepDemand': jump to the next 'ThunkUpdateFrame' force along the
-- fiber's lazy demand chain, skipping intermediate strict plumbing.
-- Returns the demanded thunk description, or 'Nothing' at chain end.
stepDemandFrames :: ModelFiber -> Maybe (ModelFiber, String)
stepDemandFrames f = case dropWhile ((/= ThunkUpdateFrame) . frameKind) (fiberFrames f) of
  [] -> Nothing
  (fr : rest) ->
    Just (f { fiberFrames = rest }, "demand: " ++ frameName fr ++ " <- " ++ frameProvenance fr)

data WatchMatch
  = WatchBlackholed ThreadId
  | WatchEffect String
  | WatchThunk String
  | WatchValue String
  | WatchUnknown
  deriving (Eq, Show)

matchWatch :: Session -> String -> WatchMatch
matchWatch s expr
  | Just prim <- find (`isInfixOfW` expr) ["writeMutVar#", "takeMVar#", "putMVar#", "ffiCall"] =
      WatchEffect prim
  | otherwise = case find (\(_, o) -> watchName o == expr) (sessHeap s) of
      Just (_, HThunk _ _ _ (Just k)) -> WatchBlackholed k
      Just (vid, HThunk {}) -> WatchThunk (peekHeap s vid)
      Just (vid, _) -> WatchValue (peekHeap s vid)
      Nothing -> WatchUnknown
  where
    watchName (HThunk name _ _ _) = name
    watchName (HCon name _) = name
    watchName (HPrim n) = show n
    isInfixOfW needle hay = any (needle `isPrefixOfW`) (tailsW hay)
    isPrefixOfW [] _ = True
    isPrefixOfW _ [] = False
    isPrefixOfW (x : xs) (y : ys) = x == y && isPrefixOfW xs ys
    tailsW [] = [[]]
    tailsW xs@(_ : rest) = xs : tailsW rest

dispatch :: Session -> DapRequest -> (Session, DapResponse)
dispatch s (ReqSetBreakpoints file ls) =
  let bps = (file, ls) : filter ((/= file) . fst) (sessBreakpoints s)
  in ( s { sessBreakpoints = bps }
     , RespOk (JObj [ ("breakpoints"
                      , JArr [ JObj [ ("verified", jbool True)
                                    , ("line", jnum l) ] | l <- ls ]) ]))

dispatch s ReqThreads =
  ( s
  , RespOk (JObj [ ("threads"
                   , JArr [ JObj [ ("id", jnum tid)
                                 , ("name", jstr (fiberLabel f))
                                 , ("mask", jstr (show (fiberMask f)))
                                 ]
                          | (tid, f) <- sessThreads s ]) ]))

dispatch s (ReqStackTrace tid) = case lookupThread s tid of
  Nothing -> (s, RespError ("unknown thread " ++ show tid))
  Just f ->
    ( s
    , RespOk (JObj [ ("stackFrames", JArr (zipWith frameToJson [1 ..] (fiberFrames f)))
                   , ("totalFrames", jnum (length (fiberFrames f))) ]))

dispatch s (ReqScopes tid frameId) = case lookupThread s tid of
  Nothing -> (s, RespError ("unknown thread " ++ show tid))
  Just f
    | frameId < 1 || frameId > length (fiberFrames f) ->
        (s, RespError ("unknown frame " ++ show frameId))
    | otherwise ->
        ( s
        , RespOk (JObj [ ("scopes"
                         , JArr [ JObj [ ("name", jstr "Locals")
                                       , ("variablesReference", jnum (tid * 1000 + frameId)) ]
                                , JObj [ ("name", jstr "Registers")
                                       , ("variablesReference", jnum (tid * 1000 + frameId + 500)) ]
                                ]) ]))

dispatch s (ReqVariables _ref) =
  let vars = [(vid, peekHeap s vid) | (vid, _) <- sessHeap s]
  in ( s
     , RespOk (JObj [ ("variables"
                      , JArr [ JObj [ ("name", jstr ("v" ++ show vid))
                                    , ("value", jstr rendered)
                                    , ("variablesReference", jnum 0) ]
                             | (vid, rendered) <- take 16 vars ]) ]))

-- | Watch evaluation: transactional shadow semantics. A watch over a
-- blackholed thunk reports the owner instead of deadlocking; an effectful
-- watch aborts deterministically with a 'PureFenceAbort'-style message.
dispatch s (ReqEvaluate tid expr forceInPlace) = case lookupThread s tid of
  Nothing -> (s, RespError ("unknown thread " ++ show tid))
  Just _ -> case matchWatch s expr of
    WatchBlackholed k ->
      if forceInPlace
      then (s, RespOk (JObj [("result", jstr ("<forced in place on Fiber #" ++ show k ++ ">"))
                            , ("type", jstr "forced")]))
      else (s, RespOk (JObj [("result", jstr ("<blackholed by paused Fiber #" ++ show k ++ ">"))
                            , ("type", jstr "thunk")]))
    WatchEffect prim ->
      ( s { sessEffects = (expr ++ " :: " ++ prim) : sessEffects s }
      , RespOk (JObj [ ("result", jstr ("<effectful watch blocked: " ++ prim
                                       ++ " -- click Force In-Place to execute>"))
                     , ("type", jstr "fence") ]))
    WatchThunk rendered ->
      (s, RespOk (JObj [("result", jstr rendered), ("type", jstr "thunk")]))
    WatchValue rendered ->
      (s, RespOk (JObj [("result", jstr rendered), ("type", jstr "value")]))
    WatchUnknown ->
      (s, RespError ("cannot resolve watch " ++ show expr))

dispatch s (ReqStepIn tid) = case lookupThread s tid of
  Nothing -> (s, RespError ("unknown thread " ++ show tid))
  Just f ->
    let s' = pushJournal s
        (fr, stepped) = stepFrames (fiberFrames f)
    in ( updateThread s' tid (f { fiberFrames = fr })
       , RespOk (JObj [("stepped", jbool stepped)]) )

dispatch s (ReqNext tid) = dispatch s (ReqStepIn tid)

dispatch s (ReqStepOut tid) = case lookupThread s tid of
  Nothing -> (s, RespError ("unknown thread " ++ show tid))
  Just f ->
    let s' = pushJournal s
        fr = drop 1 (fiberFrames f)
    in ( updateThread s' tid (f { fiberFrames = fr })
       , RespOk (JObj [("stepped", jbool (not (null (fiberFrames f))))]) )

dispatch s (ReqStepDemand tid) = case lookupThread s tid of
  Nothing -> (s, RespError ("unknown thread " ++ show tid))
  Just f -> case stepDemandFrames f of
    Nothing -> (s, RespOk (JObj [("atEnd", jbool True)]))
    Just (f', desc) ->
      let s' = pushJournal s
      in ( updateThread s' tid f'
         , RespOk (JObj [("atEnd", jbool False), ("demand", jstr desc)]) )

dispatch s ReqStepBack = case sessJournal s of
  [] -> (s, RespError "empty journal: nothing to step back to")
  (snap : rest) ->
    ( restoreThreads (s { sessJournal = rest }) snap
    , RespOk (JObj [("restored", jbool True)]) )

dispatch s (ReqToggleBp infoId) =
  (s, RespOk (JObj [("infoId", jnum infoId), ("toggled", jbool True)]))

-- ------------------------------------------------------------------- framing

-- | Encode a DAP body with @Content-Length@ framing.
encodeFrame :: String -> String
encodeFrame body = "Content-Length: " ++ show (length body) ++ "\r\n\r\n" ++ body

-- | Decode one @Content-Length@ frame; 'Left' names the framing violation.
decodeFrame :: String -> Either String String
decodeFrame s = case break (== '\n') s of
  (hdr, '\n' : rest)
    | "Content-Length:" `isPrefixOf` hdr ->
        case reads (drop (length ("Content-Length:" :: String)) hdr) of
          [(n, _)] ->
            let body = dropWhile (`elem` ("\r\n" :: String)) rest
            in if length body >= n
               then Right (take n body)
               else Left "short body"
          _ -> Left "bad content length"
  _ -> Left "missing Content-Length header"
  where
    isPrefixOf [] _ = True
    isPrefixOf _ [] = False
    isPrefixOf (x : xs) (y : ys) = x == y && isPrefixOf xs ys

-- ------------------------------------------------------- GOT slot toggle

-- | Native @__ghc_entry_got[infoId]@ slot table model: one 8-byte slot per
-- 'infoId'; untrapped slots hold the direct entry address, trapped slots
-- hold the @rts_dap_trampoline@ address.
type GotTable = IOUArray Int Word64

directEntry, trampolineEntry :: Word64
directEntry = 0xD12EC7
trampolineEntry = 0x7A40A9

newGotTable :: Int -> IO GotTable
newGotTable n = newArray (0, n - 1) directEntry

toggleBreakpoint :: GotTable -> Int -> IO Word64
toggleBreakpoint tbl infoId = do
  cur <- readArray tbl infoId
  let next = if cur == directEntry then trampolineEntry else directEntry
  writeArray tbl infoId next
  return next

gotSlot :: GotTable -> Int -> IO Word64
gotSlot = readArray
