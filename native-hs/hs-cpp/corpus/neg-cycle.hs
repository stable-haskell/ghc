-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE CPP #-}
-- NEGATIVE- refusal case: include cycle (a <-> b).  Both sides refuse
-- without hanging; the reference tool hits its nesting limit, the
-- in-process implementation reports the cycle directly.
#include "neg-cycle-a.h"
x = 1
