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

## CORRECTION, measured after this finding was filed

The finding above is accurate about the RECORD and overstated about its
consequence. Both oracle builds were used to recompile the pinned corpus
source and their output compared byte-for-byte:

    fwm0rr1n (named in provenance)  rc=0  1215 bytes  sha a70a78571464
    yvg3dxx4 (Makefile default)     rc=0  1215 bytes  sha a70a78571464
    identical: True

The two builds have different BINARY hashes and produce IDENTICAL STG for the
corpus. So the provenance names a different build, not a build that produced
different evidence.

A second correction, structural: the committed `*-stg.txt` are OVERLAY output
-- they carry the `GHC-JVM-ADAPTER-STG:` banner from Goal 0002's patched
compiler. The ORACLE dumps are `*-stg-initial.txt` (`Initial STG:`) and
`*-post.txt` (`Unarised STG:`). Comparing an oracle against `*-stg.txt` would
compare the wrong tool, and the first framing of this experiment did exactly
that.

**Revised severity: a record-keeping defect with no measured evidential
consequence.** The provenance should still be reconciled -- an artifact whose
purpose is naming the compiler should name the one in use, and nothing
cross-checks the two -- but no verdict, hash or dump in the corpus is affected,
and the decision is not urgent.

## Scope

No Goal 0002 or 0003 verdict depends on this. The compiles that produced the
corpus used the Makefile default, which matches the pin, and the sentinel's
`verify-oracle` gate is genuine. What is wrong is the RECORD of which compiler
that was.
