-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE CPP #-}
-- Parity fixture: includes (quoted, angle, nested, pragma once,
-- #import), #line directives, and __LINE__/__FILE__.  POSITIVE+ case.
-- Angle search uses -I include (see manifest.txt).
#include "include/hdr.h"
#include <angled.h>
#include "include/mid.h"
#include "include/once.h"
#include "include/once.h"
#import "include/hdr.h"
after_includes = 1
#line 100 "relined.hs"
relined = __LINE__
refile = __FILE__
# 200 "marked.hs"
marked = 1
# 300
plain_after = 1
