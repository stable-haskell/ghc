<!-- SPDX-License-Identifier: Apache-2.0 -->
# Goal 0002 AC8 — Core plugin fixture

Worktree reset to master `1102242ef84a46f767ee1b14fe80e491f14645b6`
before this work. Overlay compiler not rebuilt:

```text
sha256=3587d340aaf2989c196a5ab3ff140c8e3dc697b90128fd4be8b38e68a6087acc
mtime_ns=1788626380475970565
size=170974128
```

Lease `patches/ghc/` only. Classifier files unmodified. No commit, no
push, no `make ready`. Corpus Make was not run.

## Step 1 — feasibility is a compiler invocation, not an inference

Overlay `ghc --info` (this binary, `{SCRATCH}/ghc-info.txt`):

```text
("Use interpreter","YES")
("Have interpreter","YES")
("RTS ways","v thr debug thr_debug")
("Support dynamic-too","YES")
("GHC Dynamic","NO")
```

`GHC Dynamic=NO` was **not** treated as “cannot load plugins.”
Load was tried.

**Compile plugin** (exit 0):

```text
ghc -O0 -c -fforce-recomp -package ghc -outputdir <odir> LoadProbe.hs
plugin_compile_exit=0
```

**Load with `-fplugin`** (exit 0), `{SCRATCH}/plugin-load.log`:

```text
ghc -O0 -c -fforce-recomp -package ghc -fplugin=LoadProbe \
  -i<odir> -outputdir <odir> LoadTarget.hs
LOAD-PROBE-PLUGIN-RAN
fplugin_exit=0
```

`LoadProbe` is a Core plugin (`installCoreToDos` / `CoreDoPluginPass`).
The line `LOAD-PROBE-PLUGIN-RAN` is `putMsgS` from that pass. This is
a plugin load, not a preprocessor, TH, or the adapter hook.

**Verdict: feasible.** Continue to the fixture.

## Step 2 — rewrite visible in exported STG; control without plugin

Plugin: `patches/ghc/plugin/Ac8Marker.hs`. After other Core-to-Dos it
replaces the RHS of top-level `ac8Marker` with `mkUncheckedIntExpr 424242`.

Target: `patches/ghc/plugin/Ac8Target.hs`:

```haskell
ac8Marker :: Int
ac8Marker = 0
```

Token `424242#` does not occur in the source.

### With `-fplugin=Ac8Marker -ddump-adapter-stg`

Compile exit 0. `{SCRATCH}/with-plugin.log` lines 12–14:

```text
Ac8Target.ac8Marker :: GHC.Internal.Types.Int
[GblId, Unf=OtherCon []] =
    GHC.Internal.Types.I#! [424242#];
```

Header `GHC-JVM-ADAPTER-STG:` is present. Line 1 is `AC8-MARKER-PLUGIN`.

### Without `-fplugin` (mandatory control)

Same module, same `-O0 -c -ddump-adapter-stg`. Compile exit 0.
`{SCRATCH}/without-plugin.log` lines 11–13:

```text
Ac8Target.ac8Marker :: GHC.Internal.Types.Int
[GblId, Unf=OtherCon []] =
    GHC.Internal.Types.I#! [0#];
```

`424242#` is absent. `{SCRATCH}/control-diff.txt`.

## Rerun script

`patches/ghc/ac8_plugin_rerun.py` is not `ac8_rerun.py` (AC1 hook).

| exit | meaning |
|---:|---|
| 0 | token in with-plugin adapter STG, absent without |
| 2 | compiler present, demonstration failed |
| 3 | overlay compiler missing; NOTHING MEASURED (not a pass) |

```text
python3 patches/ghc/ac8_plugin_rerun.py
exit=0
with-plugin token '424242#' present=True
without-plugin token '424242#' present=False
```

`{SCRATCH}/ac8-plugin-rerun.log`, `{SCRATCH}/ac8-plugin-rerun.exit`.

Missing-compiler probe: exit 3, `NOTHING MEASURED`.
`{SCRATCH}/ac8-plugin-rerun-exit3.log`.

## UNRESOLVED

None for the load question. This slice does not edit
`oracle/0002/AC-STATUS.md`.
