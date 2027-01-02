{-# LANGUAGE ScopedTypeVariables, FlexibleContexts, TypeFamilies #-}
-- mhs Stage 1 stub (bootstrap/mhs/stage1-stubs): shadows compiler/GHC/Stg/Lint.hs.
-- -dstg-lint is a no-op here.
module GHC.Stg.Lint ( lintStgTopBindings ) where

import GHC.Prelude

import GHC.Stg.Syntax
import GHC.Types.Id
import GHC.Types.Var (Var)
import GHC.Unit.Module (Module)
import GHC.Utils.Logger
import GHC.Utils.Outputable
import GHC.Utils.Error (DiagOpts)
import GHC.Platform (Platform)

lintStgTopBindings :: forall a . (OutputablePass a, BinderP a ~ Id)
                   => Platform
                   -> Logger
                   -> DiagOpts
                   -> StgPprOpts
                   -> [Var]  -- ^ extra vars in scope from GHCi
                   -> Module -- ^ module being compiled
                   -> Bool   -- ^ have we run Unarise yet?
                   -> String -- ^ who produced the STG?
                   -> [GenStgTopBinding a]
                   -> IO ()
lintStgTopBindings _ _ _ _ _ _ _ _ _ = return ()
