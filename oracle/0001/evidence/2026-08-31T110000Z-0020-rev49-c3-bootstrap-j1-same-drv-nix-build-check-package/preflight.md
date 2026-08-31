# Preflight — C3 same-drv --check (110000Z)

- HEAD: `913840252e764147158a4c0158c9561159da8770`
- drv: `/nix/store/r85x55a0w4f1gi8w5rhrz05yj0ggsrj5-ghc-jvm-native-oracle-9.14.drv`
- baseline: `/nix/store/hm27f8b1gcd3ssbbxmrxyr649ypbh4qx-ghc-jvm-native-oracle-9.14` (must exist before launch)
- expected scratch: unknown (`null` in retry-package.json until check)
- argv: nix-build DRV --check --max-jobs 1 --cores 4 --option substitute false -o .cache/native-ghc-standing-auth-rev49-c3-bootstrap-j1-nix-build-check
- wall 14400; no-output 3600; no --rebuild; no concurrent native builds
- locus: C3_bootstrap_force_j1; prior first realization: 2026-08-31T100000Z package
- Option A / T1b / L1 untouched; AC6 false until separately proven
- launch_permitted false; AUTHORIZED absent until independent launch review

