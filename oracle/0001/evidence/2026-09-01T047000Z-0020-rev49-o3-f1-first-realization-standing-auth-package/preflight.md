<!-- SPDX-License-Identifier: Apache-2.0 -->
# Preflight — O3+F1 first realization launch (047000Z)

- Clearance: 046000Z ACCEPT-WITH-ERRATA (`rule14`/`build`/`first_realization`/`launch` true; `attempts_permitted=1`; retry/ac6/push/same-drv-check false)
- Semantic HEAD: `7edd4e1539e4e0ba8bbdab315b6901287f23a4a1`
- Tip at launch: `9db0494b493d80e045efb64c1d7903bed0f9dcfd` (docs-only after 46766ee; helper/drv identity hold)
- Helper SHA-256: `92511ff42793d579e9008a29a246be9974c9ac39e440a4812a752932f5b34302`
- NEW drv exists: `/nix/store/q4gx04npz6l03s8vjag90m3z4ni1vh26-ghc-jvm-native-oracle-9.14.drv`
- NEW out absent: `/nix/store/frvy7jwa85z98nyr8hn28nzqxpbchf39-ghc-jvm-native-oracle-9.14`
- Out-link absent
- No competing native-oracle nix-build
- Alive supervise.pid of this attempt: none yet
- Hung host ghc-9.8.4 pid 15311 is not this attempt; do not signal pgid 15295
- argv: `nix build .#native-ghc -L --max-jobs 1 --cores 4 --offline --option substitute false --out-link .cache/native-ghc-standing-auth-rev49-o3-f1-first-realization`
- wall 14400; no-output 3600; no --rebuild; no --check; durable supervisor
- strict success: nix exit 0 + completed + out-link → expected + path-info + bin/ghc
- AC6 false; push false; 34+88 uncovered
