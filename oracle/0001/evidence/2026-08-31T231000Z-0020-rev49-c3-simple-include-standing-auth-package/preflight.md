# Preflight — C3 simple-include first realization (231000Z)

- HEAD: `ccb655165d6bf59bdeb97162966cded3839b242d`
- NEW drv: `/nix/store/rjvmwlzf7cmcp0vkvjpvmmf03v25k644-ghc-jvm-native-oracle-9.14.drv`
- expected out (absent): `/nix/store/6i4sqadhsr8vp0w68kw8asaxqbmrw863-ghc-jvm-native-oracle-9.14`
- OLD drv `r85x55a0…` / out `hm27f8b1…` not this attempt (does not embed fix)
- argv: `nix build .#native-ghc -L --max-jobs 1 --cores 4 --option substitute false --out-link .cache/native-ghc-standing-auth-rev49-c3-simple-include-first-realization`
- wall 14400; no-output 3600; no --rebuild; no --check; no concurrent native builds
- clearance: 230000Z ACCEPT-WITH-ERRATA (`build_permitted`/`retry_permitted`/`rule14_permitted` true)
- post-commit gates: `/tmp/ghc-jvm-post-ccb6551-gates/` (green)
- AC6 false; push false; package-db residual open (clearance E1)
