-- Minimal worker/wrapper-loop reproducer for the temurin-jar
-- 'GhostRow (WorkerIdent ... "$wc" ...)' automatic-selection wave.
--
-- GHC's worker/wrapper split compiles the strict local loop 'c' into
-- a nested worker binding ('$wc', unboxed loop state) closed over by
-- 'main'. The frontend therefore emits '$wc' nested -- never as a
-- top-level binder. The JSTG optimizer ('opt', LambdaLiftPass) floats
-- that closed local loop to top level under the same spelling, where
-- it is admitted, emitted, and recorded as an ordinary plan-target
-- row. The pre-fix 'NativePlanAuto' row check demands exact top-level
-- membership and refuses the whole build with
-- 'BadRecord (GhostRow ...)'.
module Main (main) where

main :: IO ()
main = print (c 0)
  where
    -- Strict counting loop: GHC makes this a worker/wrapper pair,
    -- with the worker named '$wc', nested inside 'main'.
    c :: Int -> Int
    c n
      | n >= 100 = n
      | otherwise = c (n + 1)
