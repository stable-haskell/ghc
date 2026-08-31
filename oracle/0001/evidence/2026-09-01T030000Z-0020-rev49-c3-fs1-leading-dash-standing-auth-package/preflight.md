# Preflight — leading-dash first realization (030000Z)

- Implementation HEAD (bound): `f940e27a0cbea46574c0e1b01389cb7d8c17b1f4`
- Tip at package create: `0b81ba67bc68b76b7b122f1262fa9fe6655b489f` (clearance/docs only; helper matches f940e27)
- NEW drv: `/nix/store/lpz9ppivz7af4k0gc0rvmw6awmsmjisn-ghc-jvm-native-oracle-9.14.drv`
- expected out (absent): `/nix/store/6zcyg977wp2g2rqlvni597wsssl3s0i9-ghc-jvm-native-oracle-9.14`
- Prior outs / incomplete residues not this attempt
- argv: `nix build .#native-ghc -L --max-jobs 1 --cores 4 --option substitute false --out-link .cache/native-ghc-standing-auth-rev49-c3-fs1-leading-dash-first-realization`
- wall 14400; no-output 3600; no --rebuild; no --check; durable supervisor; no concurrent native-ghc builds
- clearance: 029000Z ACCEPT-WITH-ERRATA
- helper SHA256: `245a6cf981992ab8fcfd543199d28e49157bc0ad19d46a79d66b81fcf78d9bc4`
- success criteria: nix exit 0 AND out-link → expected_out AND nix path-info valid AND bin/ghc present
- AC6 false; push false
- preflight_utc: 2026-08-31T20:10:00Z
