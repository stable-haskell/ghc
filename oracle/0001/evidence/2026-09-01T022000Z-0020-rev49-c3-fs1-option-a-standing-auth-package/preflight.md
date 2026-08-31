# Preflight — FS1 option-(a) first realization (022000Z)

- Implementation HEAD (bound): `ebb506b21854e05ca5be740df942e87d9ef9885a`
- Tip at package create: `cd64f9cae215fe5b6ec965652c7d33b8d89af3b5` (clearance evidence only; nix unchanged)
- NEW drv: `/nix/store/4hy3njfyiqsi882nn0rw0acf3l81gna6-ghc-jvm-native-oracle-9.14.drv`
- expected out (absent): `/nix/store/mvc4kpfz739hfk4n5jzyklgbzrc1p3q6-ghc-jvm-native-oracle-9.14`
- Prior outs `6i4sqadh…` / `s2cc547l…` not this attempt
- argv: `nix build .#native-ghc -L --max-jobs 1 --cores 4 --option substitute false --out-link .cache/native-ghc-standing-auth-rev49-c3-fs1-option-a-first-realization`
- wall 14400; no-output 3600; no --rebuild; no --check; no concurrent native builds
- clearance: 021000Z ACCEPT-WITH-ERRATA (`build_permitted`/`rule14_permitted` true; attempt_count=1)
- helper SHA256: `e4110479771feb5855eec7612e8a4403df0ee1937b6c6ad40d5398f5c5d44715`
- AC6 false; push false
