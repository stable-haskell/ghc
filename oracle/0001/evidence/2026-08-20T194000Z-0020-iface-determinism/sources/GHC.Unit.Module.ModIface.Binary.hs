-- See Note [Strictness in ModIface] about where we use lazyPut vs put
instance Binary ModIface where
   put_ bh (PrivateModIface
                { mi_hi_bytes_  = _hi_bytes, -- We don't serialise the 'mi_hi_bytes_', as it itself
                                            -- may contain an in-memory byte array buffer for this
                                            -- 'ModIface'. If we used 'put_' on this 'ModIface', then
                                            -- we likely have a good reason, and do not want to reuse
                                            -- the byte array.
                                            -- See Note [Private fields in ModIface]
                 mi_mod_info_    = mod_info,
                 mi_iface_hash_ = iface_hash,
                 mi_deps_      = deps,
                 mi_public_    = public,
                 mi_top_env_    = top_env,
                 mi_docs_      = docs,
                 mi_ext_fields_ = _ext_fields, -- Don't `put_` this in the instance so we
                                              -- can deal with it's pointer in the header
                                              -- when we write the actual file
                 mi_self_recomp_ = self_recomp,
                 mi_simplified_core_ = simplified_core
                 }) = do
        put_ bh mod_info
        put_ bh iface_hash
        lazyPut bh deps
        lazyPut bh public
        lazyPut bh top_env
        lazyPutMaybe bh docs
        lazyPutMaybe bh self_recomp
        lazyPutMaybe bh simplified_core
