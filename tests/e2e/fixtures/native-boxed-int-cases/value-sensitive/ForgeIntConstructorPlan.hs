-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- This negative compile control must stay rejected: consumers may inspect a
-- source-validated plan, but cannot forge its request constructor position.
module ForgeIntConstructorPlan where

import ModuleIntConstructorLetLower
  ( IntConstructorLet
  , iclConstructorIndex
  )

forgeIndex :: IntConstructorLet -> IntConstructorLet
forgeIndex plan = plan { iclConstructorIndex = iclConstructorIndex plan + 1 }
