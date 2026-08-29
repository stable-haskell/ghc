# Preflight — Option A sibling-install first realization

- [x] HEAD `d1712d4` installs paths_out_placeholder.py beside optp in e4 farms
- [x] 051000Z showed build OK but placeholder content absent (sibling missing)
- [x] make check 064614Z exit 0; make ready 065658Z exit 0
- [x] drv `cwd3zgsb…` (new; out `njahz9aa…` absent)
- [x] supervise argv: `nix build .#native-ghc` (no --check/--rebuild)
- [x] durable supervision via Cursor background job (not nohup-only)
- [x] caps: max-jobs 1, cores 4, substitute false, wall 14400, no-output 3600
- [x] AC6 false; wire20 false; no push
