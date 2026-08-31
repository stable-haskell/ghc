# Preflight — C3 simple-include same-drv --check (241000Z) REQUIRED

- HEAD: `c27a3f5a712caf70057e02932c973543e3c693b8`
- authorizing_impl: `ccb6551`
- drv: `/nix/store/rjvmwlzf7cmcp0vkvjpvmmf03v25k644-ghc-jvm-native-oracle-9.14.drv`
- baseline: `/nix/store/6i4sqadhsr8vp0w68kw8asaxqbmrw863-ghc-jvm-native-oracle-9.14` (must exist with bin/ghc)
- argv: nix-build /nix/store/rjvmwlzf7cmcp0vkvjpvmmf03v25k644-ghc-jvm-native-oracle-9.14.drv --check --max-jobs 1 --cores 4 --option substitute false -o .cache/native-ghc-standing-auth-rev49-c3-simple-include-nix-build-check
- wall 14400; no-output 3600; no --rebuild; offline substitute=false
- launch_review: 2026-08-31T240000Z (ACCEPT-WITH-ERRATA)
- prior first realization: 231000Z SUCCESS; AUTHORIZED.consumed
- Goal 0020: same-drv --check is REQUIRED (not optional)
- AC6 false until full comparison + final review; no push
