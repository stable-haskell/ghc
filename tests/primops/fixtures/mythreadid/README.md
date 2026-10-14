# mythreadid fixtures (Goal 0024 fork slice)

`Main.hs` (module Main) is the Thread2 --io differential: `myThreadId#`
twice plus `threadStatus#` on both holders. The explicitly exported
NOINLINE `probeAction` is the stable --io entry (never a GHC-generated
wrapper binder); native runs `Main.main`.

Observation is by control flow: both triples must be exactly
(status 0, cap 0, unlocked 0) to write the pinned bytes `0,0,0`,
anything else writes FAIL (the H1 capi-write shim accepts STATIC
literals only). The single foreign import keeps the allowlisted label
`ghczuwrapperZC0ZCmainZCMainZCwrite` byte-identical to H1.

Oracle (pinned GHC 9.14 rev 2c2ebfa8): `0,0,0` at -O0 and -O1,
deterministic. JVM must match byte-identically at both levels with
both primops present x2 in the emitted JSTG (see
tests/e2e/test_mythreadid_io.py).
