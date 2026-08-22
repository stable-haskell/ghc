-- SPDX-License-Identifier: Apache-2.0
-- Excerpt: 2c2ebfa8 compiler/GHC/Driver/CmdLine.hs
 139|runEwM :: EwM m a -> m (Errs, Warns, a)
 140|runEwM action = unEwM action (panic "processArgs: no arg yet") emptyBag mempty
 141|
 142|setArg :: Located String -> EwM m () -> EwM m ()
 143|setArg l (EwM f) = EwM (\_ es ws -> f l es ws)
 144|
 145|addErr :: Monad m => String -> EwM m ()
 146|addErr e = EwM (\(L loc _) es ws -> return (es `snocBag` Err (L loc e), ws, ()))
 147|
 148|addWarn :: Monad m => String -> EwM m ()
 149|addWarn msg = addFlagWarn $ DriverUnknownMessage $ mkSimpleUnknownDiagnostic $
 150|  mkPlainDiagnostic WarningWithoutFlag noHints $ text msg
 151|
 152|addFlagWarn :: Monad m => DriverMessage -> EwM m ()
 153|addFlagWarn msg = EwM
 154|  (\(L loc _) es ws -> return (es, L loc msg : ws, ()))
 155|
 156|getArg :: Monad m => EwM m String
 157|getArg = EwM (\(L _ arg) es ws -> return (es, ws, arg))
 158|
 159|getCurLoc :: Monad m => EwM m SrcSpan
 160|getCurLoc = EwM (\(L loc _) es ws -> return (es, ws, loc))
 161|
 162|liftEwM :: Monad m => m a -> EwM m a
 163|liftEwM action = EwM (\_ es ws -> do { r <- action; return (es, ws, r) })
 164|
 165|warnsToMessages :: DiagOpts -> [Warn] -> Messages DriverMessage
 166|warnsToMessages diag_opts = foldr
 167|  (\(L loc w) ws -> addMessage (mkPlainMsgEnvelope diag_opts loc w) ws)
 168|  emptyMessages
 169|
 170|--------------------------------------------------------
 171|--         Processing arguments
 172|--------------------------------------------------------
 173|
 174|processArgs :: Monad m
 175|            => [Flag m]               -- ^ cmdline parser spec
 176|            -> [Located String]       -- ^ args
 177|            -> (FilePath -> EwM m [Located String]) -- ^ response file handler
 178|            -> m ( [Located String],  -- spare args
 179|                   [Err],  -- errors
 180|                   Warns ) -- warnings
 181|processArgs spec args handleRespFile = do
 182|    (errs, warns, spare) <- runEwM action
 183|    return (spare, bagToList errs, warns)
 184|  where
 185|    action = process args []
 186|
 187|    -- process :: [Located String] -> [Located String] -> EwM m [Located String]
 188|    process [] spare = return (reverse spare)
 189|
 190|    process (L _ ('@' : resp_file) : args) spare = do
 191|        resp_args <- handleRespFile resp_file
 192|        process (resp_args ++ args) spare
 193|
 194|    process (locArg@(L _ ('-' : arg)) : args) spare =
 195|        case findArg spec arg of
 196|            Just (rest, opt_kind) ->
 197|                case processOneArg opt_kind rest arg args of
 198|                    Left err ->
 199|                        let b = process args spare
 200|                        in (setArg locArg $ addErr err) >> b
 201|
 202|                    Right (action,rest) ->
 203|                        let b = process rest spare
 204|                        in (setArg locArg $ action) >> b
 205|
 206|            Nothing -> process args (locArg : spare)
 207|
 208|    process (arg : args) spare = process args (arg : spare)
 209|
 210|

 313|-- | Parse a response file into arguments.
 314|parseResponseFile :: MonadIO m => FilePath -> EwM m [Located String]
 315|parseResponseFile path = do
 316|  res <- liftIO $ fmap Right (readFile path) `catch`
 317|    \(e :: IOException) -> pure (Left e)
 318|  case res of
 319|    Left _err -> addErr "Could not open response file" >> return []
 320|    Right resp_file -> return $ map (mkGeneralLocated path) (unescapeArgs resp_file)
 321|
