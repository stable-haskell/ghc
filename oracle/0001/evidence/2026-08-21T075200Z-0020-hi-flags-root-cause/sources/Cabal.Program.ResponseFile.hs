-- excerpt /nix/store/capwlpxvcr7gn2c19sdwbs56hmjyxw55-source/Cabal/src/Distribution/Simple/Program/ResponseFile.hs lines 26-46
-- withTempFileEx response file; contents are argv lines
withResponseFile
  :: Verbosity
  -> TempFileOptions
  -> String
  -- ^ Template for response file name.
  -> Maybe TextEncoding
  -- ^ Encoding to use for response file contents.
  -> [String]
  -- ^ Arguments to put into response file.
  -> (FilePath -> IO a)
  -> IO a
withResponseFile _verbosity tmpFileOpts fileNameTemplate encoding arguments f =
  withTempFileEx tmpFileOpts fileNameTemplate $ \responsePath hf -> do
    let responseFileName = getSymbolicPath responsePath
    traverse_ (hSetEncoding hf) encoding
    let responseContents =
          unlines $
            map escapeResponseFileArg arguments
    hPutStr hf responseContents
    hClose hf
    f responseFileName
