-- SPDX-License-Identifier: BSD-3-Clause
-- excerpt github:stable-haskell/ghc stable-ghc-9.14 2c2ebfa8a18a017f023d3681efc98e6731281abd
-- compiler/GHC/Iface/Load.hs lines 1133-1177
-- pprModIface prints ABI then interface hash then Self-Recomp
-- | Show a ModIface
--
-- The UnitState is used to pretty-print units
pprModIface :: UnitState -> ModIface -> SDoc
pprModIface unit_state iface
 = vcat $ [ text "interface"
                <+> ppr (mi_module iface) <+> pp_hsc_src (mi_hsc_src iface)
                <+> (withSelfRecomp iface empty $ \_ -> text "[self-recomp]")
                <+> (if mi_orphan iface then text "[orphan module]" else Outputable.empty)
                <+> (if mi_finsts iface then text "[family instance module]" else Outputable.empty)
                <+> integer hiVersion
        , nest 2 (text "ABI hash:" <+> ppr (mi_mod_hash iface))
        , nest 2 (text "interface hash:" <+> ppr (mi_iface_hash iface))
        , nest 2 (text "export avails hash:" <+> ppr (mi_export_avails_hash iface))
        , nest 2 (text "orphan-like hash:" <+> ppr (mi_orphan_like_hash iface))
        , withSelfRecomp iface empty ppr
        , nest 2 (text "orphan hash:" <+> ppr (mi_orphan_hash iface))
        , nest 2 (text "sig of:" <+> ppr (mi_sig_of iface))
        , nest 2 (text "where")
        , text "exports:"
        , nest 2 (vcat (map pprExport (mi_exports iface)))
        , text "defaults:"
        , nest 2 (vcat (map ppr (mi_defaults iface)))
        , pprDeps unit_state (mi_deps iface)
        , vcat (map pprIfaceAnnotation (mi_anns iface))
        , pprFixities (mi_fixities iface)
        , vcat [ppr ver $$ nest 2 (ppr decl) | (ver,decl) <- mi_decls iface]
        , case mi_simplified_core iface of
            Nothing -> empty
            Just (IfaceSimplifiedCore eds fs) ->
              vcat [ text "extra decls:"
                           $$ nest 2 (vcat ([ppr bs | bs <- eds]))
                   , text "foreign stubs:"
                           $$ nest 2 (ppr fs)
                   ]
        , vcat (map ppr (mi_insts iface))
        , vcat (map ppr (mi_fam_insts iface))
        , vcat (map ppr (mi_rules iface))
        , ppr (mi_warns iface)
        , pprTrustInfo (mi_trust iface)
        , pprTrustPkg (mi_trust_pkg iface)
        , vcat (map ppr (mi_complete_matches iface))
        , text "docs:" $$ nest 2 (ppr (mi_docs iface))
        , text "extensible fields:" $$ nest 2 (pprExtensibleFields (mi_ext_fields iface))
        ]
