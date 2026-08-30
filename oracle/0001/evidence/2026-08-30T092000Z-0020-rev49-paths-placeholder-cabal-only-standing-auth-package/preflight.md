# Preflight — Option A Cabal-scoped first realization

- [x] HEAD 71911af allowlists Paths_Cabal / Paths_Cabal_syntax only
- [x] 090000Z FAIL recorded (Paths_alex eeee broke alex datadir)
- [x] make check / make ready green on Cabal-scope commit
- [x] drv ayvy7g61 (new; out jnl0d7i6 absent)
- [x] supervise argv: nix build .#native-ghc (no --check/--rebuild)
- [x] durable supervision via Cursor background job
- [x] caps: max-jobs 1, cores 4, substitute false, wall 14400, no-output 3600
- [x] AC6 false; wire20 false; no push
