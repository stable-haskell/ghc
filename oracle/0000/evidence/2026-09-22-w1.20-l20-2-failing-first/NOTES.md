<!-- SPDX-License-Identifier: Apache-2.0 -->
# L20-2 failing-first

Parent tip: `9cc7ae93` (Loader/Main without superclass gate or link-path
`LinkageError` catch). Tests added first; RTS not yet fixed.

Command:

```
nix develop --command java -Xmx1g -cp .build/jvm/rts:.build/jvm/rts-test ghcjvm.rts.SelfCheck
```

Observed (see `SelfCheck-before-fix.txt`):

- `FAIL linker: final java.lang.String superclass is rejected (L20-2): linkage: java.lang.IncompatibleClassChangeError: ...`
- `FAIL linker: absent own-namespace superclass is rejected (L20-2): linkage: java.lang.NoClassDefFoundError: hs/main/A$Base`
- `Main.run` then threw uncaught `IncompatibleClassChangeError` from
  `Loader.defineClass` (exit 1), aborting the harness before the exit-5 checks.
