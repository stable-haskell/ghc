# Native expected-output capture transcript (I2-5 / I2-6)

- date_utc: 2026-09-21T09:28:25Z
- tip_at_capture_start: 5f45716e6b115df5f62efa4b5cbb6611be6de904
- oracle_binary: `/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc`
- oracle_binary_sha256: `4239868a66604cbcc4ee3d7e080fbd3a26d6a2afa0a864873ee7911d4e6cb483`
- note: compile from the corpus directory so Main.hs finds the entry module

## RecMutCapture
### -O0
```
command: (cd /Users/angerman/Projects/zw3rk/jvm-ghc-wt-review-1334-infra2/oracle/0000/evidence/2026-09-21-review-1334-infra2-cg1/corpus/RecMutCapture && /nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc --make -O0 -outputdir /tmp/nix-shell.FPWPcB/tmp.ESRcv9mfSE/out -o /tmp/nix-shell.FPWPcB/tmp.ESRcv9mfSE/prog Main.hs && /tmp/nix-shell.FPWPcB/tmp.ESRcv9mfSE/prog $(cat ARGS))
make_exit: 0
[1 of 3] Compiling RecMutCapture    ( RecMutCapture.hs, /tmp/nix-shell.FPWPcB/tmp.ESRcv9mfSE/out/RecMutCapture.o )
[2 of 3] Compiling Main             ( Main.hs, /tmp/nix-shell.FPWPcB/tmp.ESRcv9mfSE/out/Main.o )
[3 of 3] Linking /tmp/nix-shell.FPWPcB/tmp.ESRcv9mfSE/prog
run_argv: /tmp/nix-shell.FPWPcB/tmp.ESRcv9mfSE/prog 3
run_exit: 0
stdout:
22
```
### -O1
```
command: (cd /Users/angerman/Projects/zw3rk/jvm-ghc-wt-review-1334-infra2/oracle/0000/evidence/2026-09-21-review-1334-infra2-cg1/corpus/RecMutCapture && /nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc --make -O1 -outputdir /tmp/nix-shell.FPWPcB/tmp.ESRcv9mfSE/out -o /tmp/nix-shell.FPWPcB/tmp.ESRcv9mfSE/prog Main.hs && /tmp/nix-shell.FPWPcB/tmp.ESRcv9mfSE/prog $(cat ARGS))
make_exit: 0
[1 of 3] Compiling RecMutCapture    ( RecMutCapture.hs, /tmp/nix-shell.FPWPcB/tmp.ESRcv9mfSE/out/RecMutCapture.o )
[2 of 3] Compiling Main             ( Main.hs, /tmp/nix-shell.FPWPcB/tmp.ESRcv9mfSE/out/Main.o )
[3 of 3] Linking /tmp/nix-shell.FPWPcB/tmp.ESRcv9mfSE/prog
run_argv: /tmp/nix-shell.FPWPcB/tmp.ESRcv9mfSE/prog 3
run_exit: 0
stdout:
22
```
## R3RecFun
### -O0
```
command: (cd /Users/angerman/Projects/zw3rk/jvm-ghc-wt-review-1334-infra2/oracle/0000/evidence/2026-09-21-review-1334-infra2-cg1/corpus/R3RecFun && /nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc --make -O0 -outputdir /tmp/nix-shell.FPWPcB/tmp.2tf4IBlPjc/out -o /tmp/nix-shell.FPWPcB/tmp.2tf4IBlPjc/prog Main.hs && /tmp/nix-shell.FPWPcB/tmp.2tf4IBlPjc/prog $(cat ARGS))
make_exit: 0
[1 of 3] Compiling R3RecFun         ( R3RecFun.hs, /tmp/nix-shell.FPWPcB/tmp.2tf4IBlPjc/out/R3RecFun.o )
[2 of 3] Compiling Main             ( Main.hs, /tmp/nix-shell.FPWPcB/tmp.2tf4IBlPjc/out/Main.o )
[3 of 3] Linking /tmp/nix-shell.FPWPcB/tmp.2tf4IBlPjc/prog
run_argv: /tmp/nix-shell.FPWPcB/tmp.2tf4IBlPjc/prog 3
run_exit: 0
stdout:
35
```
### -O1
```
command: (cd /Users/angerman/Projects/zw3rk/jvm-ghc-wt-review-1334-infra2/oracle/0000/evidence/2026-09-21-review-1334-infra2-cg1/corpus/R3RecFun && /nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc --make -O1 -outputdir /tmp/nix-shell.FPWPcB/tmp.2tf4IBlPjc/out -o /tmp/nix-shell.FPWPcB/tmp.2tf4IBlPjc/prog Main.hs && /tmp/nix-shell.FPWPcB/tmp.2tf4IBlPjc/prog $(cat ARGS))
make_exit: 0
[1 of 3] Compiling R3RecFun         ( R3RecFun.hs, /tmp/nix-shell.FPWPcB/tmp.2tf4IBlPjc/out/R3RecFun.o )
[2 of 3] Compiling Main             ( Main.hs, /tmp/nix-shell.FPWPcB/tmp.2tf4IBlPjc/out/Main.o )
[3 of 3] Linking /tmp/nix-shell.FPWPcB/tmp.2tf4IBlPjc/prog
run_argv: /tmp/nix-shell.FPWPcB/tmp.2tf4IBlPjc/prog 3
run_exit: 0
stdout:
35
```
