# Preflight — T1b same-drv --check (211000Z)

- HEAD: `c0a833ddb050ad01fdf2279ce866810a564bff3d`
- drv: `/nix/store/amgpg9ijrzhq09glqb9wbrih4r93vi51-ghc-jvm-native-oracle-9.14.drv`
- baseline: `/nix/store/w83jjgvypphqld50ansn57lb6jmv5xx4-ghc-jvm-native-oracle-9.14` (present)
- expected scratch: `/nix/store/rrg5ni7qihhjb7n1mhc1k7bmvsrk2jj3-ghc-jvm-native-oracle-9.14`
- argv: nix-build DRV --check --max-jobs 1 --cores 4 --option substitute false
- wall 14400; no-output 3600; no --rebuild
- Option A / L1 untouched; AC6 false until match
