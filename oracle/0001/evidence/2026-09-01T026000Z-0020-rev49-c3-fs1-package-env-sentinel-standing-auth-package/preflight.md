# Preflight — package-env sentinel first realization (026000Z)

- Implementation HEAD (bound): `1deac54e61665212094a204a8cb135f6f0adcc0e`
- Tip at package create: `f54b48feb6cfb73671a18f291c57cf528fe8e843` (clearance/docs only; nix helper matches 1deac54)
- NEW drv: `/nix/store/zklf16vq11rgmbfc8xvbyrymzji0p8v9-ghc-jvm-native-oracle-9.14.drv`
- expected out (absent): `/nix/store/4qhwl8n8h6w5lnykply10nqvgas1sin5-ghc-jvm-native-oracle-9.14`
- Prior outs `6i4sqadh…` / `s2cc547l…` / incomplete `mvc4kpfz…` not this attempt
- argv: `nix build .#native-ghc -L --max-jobs 1 --cores 4 --option substitute false --out-link .cache/native-ghc-standing-auth-rev49-c3-fs1-package-env-sentinel-first-realization`
- wall 14400; no-output 3600; no --rebuild; no --check; no concurrent native-ghc builds
- clearance: 025000Z ACCEPT-WITH-ERRATA (`build_permitted`/`rule14_permitted` true; attempt_count=1)
- helper SHA256: `695b915cdb79384b7e704579c003b688744cfed20f3f4a85e2be615bbecca4a1`
- AC6 false; push false
- preflight_utc: 2026-08-31T18:56:35Z
