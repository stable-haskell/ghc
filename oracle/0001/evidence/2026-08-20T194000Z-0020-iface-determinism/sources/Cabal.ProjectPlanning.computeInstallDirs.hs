simplePackageInstallDirs
  :: FilePath
  -> UnitId
  -> InstallDirs.InstallDirTemplates
simplePackageInstallDirs pkgroot libname =
  InstallDirs.toPathTemplate <$> InstallDirs.InstallDirs{..}
    where
      prefix = pkgroot
      bindir = pkgroot </> "bin"
      libdir = pkgroot </> "lib" </> prettyShow libname
      libsubdir = ""
      dynlibdir = pkgroot </> "lib"
      bytecodelibdir = pkgroot </> "lib"
      flibdir = pkgroot </> "lib"
      libexecdir = pkgroot </> "lib" </> prettyShow libname </> "libexec"
      libexecsubdir = ""
      includedir = pkgroot </> "lib" </> prettyShow libname </> "include"
      datadir = pkgroot </> "lib" </> prettyShow libname </> "share"
      datasubdir = ""
      docdir = pkgroot </> "lib" </> prettyShow libname </> "share/doc"
      mandir = pkgroot </> "lib" </> prettyShow libname </> "share/man"
      htmldir = pkgroot </> "lib" </> prettyShow libname </> "share/doc/html"
      haddockdir = pkgroot </> "lib" </> prettyShow libname </> "share/doc/html"
      sysconfdir = pkgroot </> "etc"

computeInstallDirs
  :: StoreDirLayout
  -> ElaboratedConfiguredPackage
  -> InstallDirs.InstallDirTemplates
computeInstallDirs storeDirLayout elab =
  simplePackageInstallDirs pkgroot (elabUnitId elab)
  where
    pkgroot = takeDirectory (storePackageDBPath storeDirLayout (elabStage elab) (elabToolchain elab))
