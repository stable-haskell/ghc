-- excerpt lines 659-702 runGHCWithResponseFile ghc.rsp
runGHCWithResponseFile
  :: FilePath
  -> Maybe TextEncoding
  -> TempFileOptions
  -> Verbosity
  -> ConfiguredProgram
  -> Compiler
  -> Platform
  -> Maybe (SymbolicPath CWD (Dir Pkg))
  -> GhcOptions
  -> IO ()
runGHCWithResponseFile fileNameTemplate encoding tempFileOptions verbosity ghcProg comp platform maybeWorkDir opts = do
  invocation <- ghcInvocation verbosity ghcProg comp platform maybeWorkDir opts

  let compilerSupportsResponseFiles =
        case compilerCompatVersion GHC comp of
          -- GHC 9.4 is the first version which supports response files.
          Just version -> version >= mkVersion [9, 4]
          Nothing -> False

      args = progInvokeArgs invocation

  if not compilerSupportsResponseFiles
    then runProgramInvocation verbosity invocation
    else do
      let (rtsArgs, otherArgs) = splitRTSArgs args

      withResponseFile
        verbosity
        tempFileOptions
        fileNameTemplate
        encoding
        otherArgs
        $ \responseFile -> do
          let newInvocation =
                invocation{progInvokeArgs = ('@' : responseFile) : rtsArgs}

          infoNoWrap verbosity $
            "GHC response file arguments: "
              <> case otherArgs of
                [] -> ""
                arg : args' -> Process.showCommandForUser arg args'

          runProgramInvocation verbosity newInvocation
