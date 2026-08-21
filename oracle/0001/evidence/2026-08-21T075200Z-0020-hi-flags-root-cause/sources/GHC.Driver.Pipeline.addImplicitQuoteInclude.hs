-- excerpt /nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source/compiler/GHC/Driver/Pipeline.hs lines 288-293
-- source dir added as implicit quote include then stripped from fingerprint
         | otherwise
         = (backend dflags, lcl_dflags)
       -- See Note [Filepaths and Multiple Home Units]
       dflags  = dflags3 { includePaths = offsetIncludePaths dflags3 $ addImplicitQuoteInclude old_paths [current_dir] }
       upd_summary = summary { ms_hspp_opts = dflags }
       hsc_env = hscSetFlags dflags hsc_env0
