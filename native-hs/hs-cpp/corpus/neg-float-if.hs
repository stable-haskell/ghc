{-# LANGUAGE CPP #-}
-- NEGATIVE- refusal case: floating point literal in #if.
#if 1.5 > 1
x = 1
#endif
