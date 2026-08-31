# C3 bootstrap -j1 first realization harvest

exit 0; out `hm27f8b1gcd3ssbbxmrxyr649ypbh4qx-ghc-jvm-native-oracle-9.14` / drv `r85x55a0…`.

## C3 facts
- `e4-bootstrap-ghc/bin/ghc` passes `--no-object-determinism` and invokes store `optp_out_stable.py`
- Store `optp_out_stable.py` defines `coerce_bootstrap_serial_jobs` (appends `-j1`)
- Nix argv used `--max-jobs 1`; stderr has no literal `-j1` echo (expected — coercion is in-helper)

## Guards
- Option A: sampled `Paths_Cabal*.hs` retain `eeee…` placeholder only
- T1b: `Paths_haddock_api.hs` uses declared-out paths (not scratch)

## Limits
- `validation_ok` = exit0 + valid out + C3 helper present
- **ac6=false** — single realization; same-drv `--check` not started
