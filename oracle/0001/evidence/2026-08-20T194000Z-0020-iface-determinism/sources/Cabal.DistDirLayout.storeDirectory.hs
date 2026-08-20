defaultStoreDirLayout :: FilePath -> StoreDirLayout
defaultStoreDirLayout storeRoot =
  StoreDirLayout{..}
  where
    storeDirectory :: Stage -> Toolchain -> FilePath
    storeDirectory stage toolchain =
      storeRoot </> prettyShow stage </> betterPlatform toolchain

    storePackageDirectory :: Stage -> Toolchain -> UnitId -> FilePath
    storePackageDirectory stage toolchain ipkgid =
      storeDirectory stage toolchain </> prettyShow ipkgid

    storePackageDBPath :: Stage -> Toolchain -> FilePath
    storePackageDBPath stage toolchain =
      storeDirectory stage toolchain </> "package.conf.d"
