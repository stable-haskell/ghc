# Original combined Float edge failure

`float/Main.hs` preserves the exact combined source used for the failed native
run (SHA-256 `e574a418cab0a99ca55f9bdbd41d2fb8395c1a5f5251d17b3a0c3023e06b5025`).
The retained evidence is under
`/private/tmp/jvm-ghc-0029-admitted/shell-tmp/nix-shell.l9qK31/demo-e2e-1fpe94gb/NativeStaticFpEdgeAcceptance.test_static_float_edge_payloads`.
Native GHC compiled and exited successfully with empty stderr, but emitted
`0\n1\n8388608\n2139095039\n`; the independent IEEE expectation begins
`2147483648\n`. This source and evidence record the original failure and are not
used as a passing acceptance case.
