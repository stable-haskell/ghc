-- SPDX-License-Identifier: BSD-3-Clause
-- excerpt /nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source/compiler/GHC/SysTools/Cpp.hs lines 267-292
-- stable-ghc-9.14 2c2ebfa8a18a017f023d3681efc98e6731281abd
getGhcVersionIncludeFlags :: DynFlags -> UnitEnv -> IO [String]
getGhcVersionIncludeFlags dflags unit_env =
  getGhcVersionPathName dflags unit_env >>= \case
    Nothing -> pure []
    Just path -> pure [ "-include", path ]

-- | Find out path to @ghcversion.h@ file
getGhcVersionPathName :: DynFlags -> UnitEnv -> IO (Maybe FilePath)
getGhcVersionPathName dflags unit_env = case ghcVersionFile dflags of
  -- the user has provided an explicit `ghcversion.h` file to use.
  Just path -> doesFileExist path >>= \case
    True -> return (Just path)
    False -> throwGhcExceptionIO (InstallationError ("ghcversion.h not found in: " ++ path))
  -- otherwise, try to find it in the rts' include-dirs.
  -- Note: only in the RTS include-dirs! not all preload units less we may
  -- use a wrong file. See #25106 where a globally installed
  -- /usr/include/ghcversion.h file was used instead of the one provided
  -- by the rts.
  Nothing -> case lookupUnitId (ue_homeUnitState unit_env) rtsUnitId of
    Nothing   -> pure Nothing
    Just info -> do
      let candidates = (</> "ghcversion.h") <$> collectIncludeDirs [info]
      found <- filterM doesFileExist candidates
      case found of
        [] -> pure Nothing
        (x:_) -> pure (Just x)
