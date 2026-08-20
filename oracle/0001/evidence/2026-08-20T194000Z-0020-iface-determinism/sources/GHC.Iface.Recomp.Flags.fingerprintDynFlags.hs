-- | Produce a fingerprint of a @DynFlags@ value. We only base
-- the finger print on important fields in @DynFlags@ so that
-- the recompilation checker can use this fingerprint.
--
-- NB: The 'Module' parameter is the 'Module' recorded by the *interface*
-- file, not the actual 'Module' according to our 'DynFlags'.
fingerprintDynFlags :: HscEnv -> Module
                    -> (WriteBinHandle -> Name -> IO ())
                    -> (Fingerprint, IfaceDynFlags)

fingerprintDynFlags hsc_env this_mod nameio =
    let dflags@DynFlags{..} = hsc_dflags hsc_env
        mainis   = if mainModIs (hsc_HUE hsc_env) == this_mod then Just mainFunIs else Nothing
                      -- see #5878
        -- pkgopts  = (homeUnit home_unit, sort $ packageFlags dflags)
        safeHs   = setSafeMode safeHaskell
        -- oflags   = sort $ filter filterOFlags $ flags dflags

        -- all the extension flags and the language
        lang = fmap IfaceLanguage language
        exts = map IfaceExtension $ EnumSet.toList extensionFlags

        -- avoid fingerprinting the absolute path to the directory of the source file
        -- see Note [Implicit include paths]
        includePathsMinusImplicit = includePaths { includePathsQuoteImplicit = [] }

        -- -I, -D and -U flags affect Haskell C/CPP Preprocessor
        cpp = IfaceCppOptions
                { ifaceCppIncludes = map normalise $ flattenIncludes includePathsMinusImplicit
                -- normalise: eliminate spurious differences due to "./foo" vs "foo"
                , ifaceCppOpts = picPOpts dflags
                , ifaceCppSig =  opt_P_signature dflags
                }
            -- See Note [Repeated -optP hashing]


        -- -I, -D and -U flags affect JavaScript C/CPP Preprocessor
        js = IfaceCppOptions
              { ifaceCppIncludes =  map normalise $ flattenIncludes includePathsMinusImplicit
            -- normalise: eliminate spurious differences due to "./foo" vs "foo"
              , ifaceCppOpts = picPOpts dflags
              , ifaceCppSig = opt_JSP_signature dflags
              }
            -- See Note [Repeated -optP hashing]

        -- -I, -D and -U flags affect C-- CPP Preprocessor
        cmm = IfaceCppOptions {
              ifaceCppIncludes =  map normalise $ flattenIncludes includePathsMinusImplicit
            -- normalise: eliminate spurious differences due to "./foo" vs "foo"
              , ifaceCppOpts = picPOpts dflags
              , ifaceCppSig = ([], opt_CmmP_signature dflags)
              }

        -- Note [path flags and recompilation]
        paths = [ hcSuf ]

        -- -fprof-auto etc.
        prof = if sccProfilingEnabled dflags then Just (IfaceProfAuto profAuto) else Nothing

        -- Ticky
        ticky =
          mapMaybe (\f -> (if f `gopt` dflags then Just (IfaceGeneralFlag f) else Nothing)) [Opt_Ticky, Opt_Ticky_Allocd, Opt_Ticky_LNE, Opt_Ticky_Dyn_Thunk, Opt_Ticky_Tag]

        -- Other flags which affect code generation
        codegen = mapMaybe (\f -> (if f `gopt` dflags then Just (IfaceGeneralFlag f) else Nothing)) (EnumSet.toList codeGenFlags)

        -- Did we include core for all bindings?
        fat_iface = gopt Opt_WriteIfSimplifiedCore dflags

        f = IfaceDynFlags mainis safeHs lang exts cpp js cmm paths prof ticky codegen fat_iface debugLevel callerCcFilters

    in (computeFingerprint nameio f, f)
