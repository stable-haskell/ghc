-- excerpt /nix/store/capwlpxvcr7gn2c19sdwbs56hmjyxw55-source/Cabal/src/Distribution/Simple/BuildPaths.hs lines 156-177
-- autogen under buildDir
autogenPackageModulesDir :: LocalBuildInfo -> SymbolicPath Pkg (Dir Source)
autogenPackageModulesDir lbi = buildDir lbi </> makeRelativePathEx "global-autogen"

-- | The directory in which we put auto-generated modules for a
-- particular component.
autogenComponentModulesDir :: LocalBuildInfo -> ComponentLocalBuildInfo -> SymbolicPath Pkg (Dir Source)
autogenComponentModulesDir lbi clbi = componentBuildDir lbi clbi </> makeRelativePathEx "autogen"

-- | The path to the pre-build rules cache file for a component, used to
-- compute rule staleness across runs.
preBuildRulesCacheFile
  :: LocalBuildInfo
  -> ComponentLocalBuildInfo
  -> SymbolicPath Pkg File
preBuildRulesCacheFile lbi clbi =
  componentBuildDir lbi clbi </> makeRelativePathEx "setup-hooks-rules.cache"

-- NB: Look at 'checkForeignDeps' for where a simplified version of this
-- has been copy-pasted.

cppHeaderName :: String
cppHeaderName = "cabal_macros.h"
