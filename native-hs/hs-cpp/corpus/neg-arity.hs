{-# LANGUAGE CPP #-}
-- NEGATIVE- refusal case: wrong number of macro arguments.
#define NEEDS2(a,b) [a][b]
x = NEEDS2(1)
