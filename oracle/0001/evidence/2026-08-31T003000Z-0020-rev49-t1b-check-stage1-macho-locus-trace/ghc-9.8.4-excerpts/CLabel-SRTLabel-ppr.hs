-- SPDX-License-Identifier: BSD-3-Clause
-- Excerpt ghc-9.8.4 CLabel SRTLabel ppr; evidence only.
-- start_line≈1525

                      internalNamePrefix =
                         if isRandomGenerated
                            then asmTempLabelPrefix platform
                            else empty
      CStyle   -> pprName name <> ppIdFlavor flavor

   SRTLabel u
      -> maybe_underscore $ tempLabelPrefixOrUnderscore <> pprUniqueAlways u <> pp_cSEP <> text "srt"

   RtsLabel (RtsApFast (NonDetFastString str))
      -> maybe_underscore $ ftext str <> text "_fast"

   RtsLabel (RtsSelectorInfoTable upd_reqd offset)
      -> maybe_underscore $ hcat [ text "stg_sel_", int offset
                                 , if upd_reqd
                                    then text "_upd_info"
