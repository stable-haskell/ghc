# The tracked oracle provenance names a build that is not the pinned oracle

Found while preparing Goal 0004's freeze inventory, which required measuring
every input rather than copying recorded values. Measured, not inferred:

    ORACLE_SHA256, pinned in patches/ghc/sentinel/observe.py:32
        4239868a66604cbcc4ee3d7e080fbd3a26d6a2afa0a864873ee7911d4e6cb483

    /nix/store/fwm0rr1n…-ghc-jvm-native-oracle-9.14/bin/ghc   sha256 7152296f…   MISMATCH
    /nix/store/yvg3dxx4…-ghc-jvm-native-oracle-9.14/bin/ghc   sha256 4239868a…   MATCH

Both store paths exist. They carry DIFFERENT binaries.

- `patches/ghc/sentinel/Makefile:8` defaults `ORACLE_GHC` to **yvg3dxx4…**,
  whose binary matches the pin. The sentinel therefore verifies and compiles
  with the intended oracle; nothing in the corpus is wrong.
- `artifacts/native-ghc/manifest.json` and
  `artifacts/native-ghc/runtime-closure.json` both name **fwm0rr1n…**, whose
  binary does NOT match the pin.

So the tracked provenance — the artifact whose entire purpose is recording
which compiler produced the evidence — names a superseded build.

## Why nothing catches it

`observe.verify_oracle` hashes whatever path it is handed and compares to
`ORACLE_SHA256`. It is always handed the Makefile default, so it always
passes. `ORACLE_SHA256` occurs in exactly one file and is cross-checked against
nothing. `grep -rn ORACLE_SHA256 --include=*.py` returns three hits, all in
observe.py: the constant, its use, and its error message. The two sources of
truth about which compiler is authoritative have never been compared.

## Not fixed here, and why

Both files are lease-protected and are Goal 0020's surface
(`goals/0020-native-ghc-reproducible-oracle-provenance.md:59` freezes
`artifacts/native-ghc/` ownership). Deciding which build is authoritative —
update the provenance to yvg3dxx4…, or repoint the pin and Makefile to
fwm0rr1n… and re-derive whatever the corpus depends on — is a governor decision
about Goal 0020's frozen surface, not a validator patch.

The check that should exist either way: assert that the store path named in
`runtime-closure.json` contains a `bin/ghc` whose sha256 equals
`ORACLE_SHA256`. That test would fail today, which is the point; it cannot be
added until the disagreement is settled, or it would be a committed red.

## Scope

No Goal 0002 or 0003 verdict depends on this. The compiles that produced the
corpus used the Makefile default, which matches the pin, and the sentinel's
`verify-oracle` gate is genuine. What is wrong is the RECORD of which compiler
that was.
