-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE CPP #-}
-- Parity fixture: @#line@ directives (both spellings), GNU @# N@ markers
-- and @__LINE__@\/@__FILE__@ progression.  POSITIVE+ corpus case.
before = __LINE__
here_file = __FILE__
#line 100 "relined.hs"
relined = __LINE__
refile = __FILE__
next_line = __LINE__
#line 50 "back.hs"
back = __LINE__
# 200 "marked.hs"
marked = 1
after_mark = __LINE__
after_file = __FILE__
# 300
plain_after = 1
