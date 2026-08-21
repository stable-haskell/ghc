-- SPDX-License-Identifier: BSD-3-Clause
-- excerpt /nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source/compiler/GHC/Iface/Recomp/Flags.hs lines 56-82
-- stable-ghc-9.14 2c2ebfa8a18a017f023d3681efc98e6731281abd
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

