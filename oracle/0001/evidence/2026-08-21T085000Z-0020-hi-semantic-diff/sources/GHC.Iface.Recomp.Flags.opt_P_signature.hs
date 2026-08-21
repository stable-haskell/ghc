-- excerpt Flags.hs lines 54-72
-- ifaceCppSig = opt_P_signature; picPOpts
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
