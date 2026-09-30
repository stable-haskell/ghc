-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}
-- XF-1 Q18: D's half of a genuine cross-module constructor cycle.
-- xs reaches across the module edge into E.ys, so D/E form one SCC
-- with a cross-module edge (SCC-D3): refused at link, while intra-module
-- cycles (Q04/Q06/Q07/Q10/Q11) link under XS-OD-2.
module D (C(..), xs) where
import GHC.Exts
import {-# SOURCE #-} E
xs :: C
xs = C 1# ys
{-# NOINLINE xs #-}
