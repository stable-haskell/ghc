# Preflight — Option A -i/module-token discovery first realization

- [x] HEAD f796144 extends Paths discovery via -i dirs and bare Paths_* modules
- [x] 053000Z sibling build OK but harvest negative (argv discovery gap)
- [x] make check / make ready green on discovery commit
- [x] drv q1hwm13h (new; out x9f9pxfd absent after accidental-build cleanup)
- [x] supervise argv: nix build .#native-ghc (no --check/--rebuild)
- [x] durable supervision via Cursor background job (not nohup-only)
- [x] caps: max-jobs 1, cores 4, substitute false, wall 14400, no-output 3600
- [x] AC6 false; wire20 false; no push
