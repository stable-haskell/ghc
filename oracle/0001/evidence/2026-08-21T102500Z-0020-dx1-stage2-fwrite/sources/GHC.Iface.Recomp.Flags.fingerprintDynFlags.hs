-- SPDX-License-Identifier: BSD-3-Clause
-- excerpt github:stable-haskell/ghc stable-ghc-9.14 2c2ebfa8a18a017f023d3681efc98e6731281abd
-- compiler/GHC/Iface/Recomp/Flags.hs
-- IfaceDynFlags hashed fields
fingerprintDynFlags :: HscEnv -> Module
                    -> (WriteBinHandle -> Name -> IO ())
                    -> (Fingerprint, IfaceDynFlags)

fingerprintDynFlags hsc_env this_mod nameio =
    let dflags@DynFlags{..} = hsc_dflags hsc_env
        mainis   = if mainModIs (hsc_HUE hsc_env) == this_mod then Just mainFunIs else Nothing
        safeHs   = setSafeMode safeHaskell
        lang = fmap IfaceLanguage language
        exts = map IfaceExtension $ EnumSet.toList extensionFlags
        includePathsMinusImplicit = includePaths { includePathsQuoteImplicit = [] }
        cpp = IfaceCppOptions
                { ifaceCppIncludes = map normalise $ flattenIncludes includePathsMinusImplicit
                , ifaceCppOpts = picPOpts dflags
                , ifaceCppSig =  opt_P_signature dflags
                }
        js = IfaceCppOptions
              { ifaceCppIncludes =  map normalise $ flattenIncludes includePathsMinusImplicit
              , ifaceCppOpts = picPOpts dflags
              , ifaceCppSig = opt_JSP_signature dflags
              }
        cmm = IfaceCppOptions {
              ifaceCppIncludes =  map normalise $ flattenIncludes includePathsMinusImplicit
              , ifaceCppOpts = picPOpts dflags
              , ifaceCppSig = ([], opt_CmmP_signature dflags)
              }
        paths = [ hcSuf ]
        prof = if sccProfilingEnabled dflags then Just (IfaceProfAuto profAuto) else Nothing
        ticky =
          mapMaybe (\f -> (if f `gopt` dflags then Just (IfaceGeneralFlag f) else Nothing)) [Opt_Ticky, Opt_Ticky_Allocd, Opt_Ticky_LNE, Opt_Ticky_Dyn_Thunk, Opt_Ticky_Tag]
        codegen = mapMaybe (\f -> (if f `gopt` dflags then Just (IfaceGeneralFlag f) else Nothing)) (EnumSet.toList codeGenFlags)
        fat_iface = gopt Opt_WriteIfSimplifiedCore dflags
        f = IfaceDynFlags mainis safeHs lang exts cpp js cmm paths prof ticky codegen fat_iface debugLevel callerCcFilters
    in (computeFingerprint nameio f, f)
