-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE CPP #-}
-- NEGATIVE- refusal case: missing include file.
#include "does-not-exist-zz.h"
x = 1
