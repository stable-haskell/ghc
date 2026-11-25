{-# LANGUAGE CPP #-}
-- NEGATIVE- refusal case: missing include file.
#include "does-not-exist-zz.h"
x = 1
