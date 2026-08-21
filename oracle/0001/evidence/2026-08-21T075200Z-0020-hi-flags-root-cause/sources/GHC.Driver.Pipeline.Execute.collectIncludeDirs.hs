-- excerpt /nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source/compiler/GHC/Driver/Pipeline/Execute.hs lines 307-316
-- package include-dirs are CC/asm -I, not DynFlags
        -- add package include paths
        all_includes <- if not with_cpp
          then pure []
          else do
            pkg_include_dirs <- mayThrowUnitErr (collectIncludeDirs <$> preloadUnitsInfo unit_env)
            let global_includes = [ GHC.SysTools.Option ("-I" ++ p)
                                  | p <- includePathsGlobal cmdline_include_paths ++ pkg_include_dirs]
            let local_includes = [ GHC.SysTools.Option ("-iquote" ++ p)
                                 | p <- includePathsQuote cmdline_include_paths ++ includePathsQuoteImplicit cmdline_include_paths]
            pure (local_includes ++ global_includes)
