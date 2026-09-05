<!-- SPDX-License-Identifier: Apache-2.0 -->
# Goal 0002 AC8 — typechecker and frontend plugin kinds

Worktree reset to master `37f4c42397f07c4b16bc5199e245fbd69525a795`
before this work. Overlay compiler not rebuilt:

```text
sha256=3587d340aaf2989c196a5ab3ff140c8e3dc697b90128fd4be8b38e68a6087acc
mtime_ns=1788626380475970565
```

Lease `patches/ghc/` only. Did not edit `refuse.py`, `bundle.py`,
`identity.py`, `observe.py`, or `rerun_criteria.py`. No commit, no
push, no GHC rebuild, no `make ready`. Corpus Make was not run.

Core plugin (`Ac8Marker` / `424242#`) is already landed; not re-done.

## Typechecker plugin — demonstrated

`patches/ghc/plugin/Ac8TcPlugin.hs` sets `tcPlugin` on `defaultPlugin`.
It rewrites the nullary type family `Ac8Fam` (`Ac8TcDefs.hs`) to the
Nat literal 434343. The family instance is `0`, so the same target
compiles without the plugin.

Target `Ac8TcTarget.hs`:

```haskell
ac8TcMarker = fromIntegral (natVal (Proxy @Ac8Fam))
```

**Load** is a real `-fplugin` compile, exit 0
(`{SCRATCH}/tc-plugin-load.log` / `{SCRATCH}/tc-with-plugin.log`).

**With `-fplugin=Ac8TcPlugin -ddump-adapter-stg`** (exit 0),
`tc-with-plugin.log` lines 27–29:

```text
ac8TcMarker_sat [Occ=Once1] :: GHC.Internal.TypeNats.SNat 434343
[LclId, Unf=OtherCon []] =
    GHC.Internal.Bignum.Natural.NS! [434343##];
```

**Without `-fplugin`** (exit 0), `tc-without-plugin.log` lines 27–29:

```text
ac8TcMarker_sat [Occ=Once1] :: GHC.Internal.TypeNats.SNat 0
[LclId, Unf=OtherCon []] =
    GHC.Internal.Bignum.Natural.NS! [0##];
```

Token `434343##` is present with the plugin and absent without.
`{SCRATCH}/tc-control-diff.txt`. The control fires.

## Frontend plugin — UNRESOLVED-BY-CONSTRUCTION

`patches/ghc/plugin/Ac8Frontend.hs` exports `frontendPlugin`.
`--frontend` is `DoFrontend` in `ghc/Main.hs:323`, which calls
`doFrontend` (`Main.hs:498-502`): load the plugin and run
`frontend frontend_plugin …`. It does **not** call `oneShot` /
`doMake` unless the plugin does.

This plugin does not call `GHC.load`. It prints `AC8-FRONTEND-RAN`
and returns.

**Invocation** (exit 0), `{SCRATCH}/frontend-plugin.log` verbatim:

```text
AC8-FRONTEND-RAN
opts=[]
srcs=["Ac8FrontendTarget.hs"]
```

`GHC-JVM-ADAPTER-STG:` count in that log: **0**.
`Ac8FrontendTarget` was not compiled (no `.hi` / `.o`).

**Control without `--frontend`:** same module, `-O0 -c -ddump-adapter-stg`,
exit 0. `{SCRATCH}/frontend-without-plugin.log` line 2:

```text
==================== GHC-JVM-ADAPTER-STG: ====================
```

and line 13 `I#! [1#]`. Header is present. The control fires:
the missing dump is caused by `--frontend`, not by a broken target.

AC8 says plugin transformations “appear correctly in exported
post-plugin JSTG.” A frontend plugin **replaces** that pipeline, so
that sentence is not meaningful for this kind. Inventing a
`frontend` action that reimplements `doMake` would only re-measure
ordinary compilation. **UNRESOLVED-BY-CONSTRUCTION.** The governor
may reword AC8.

## Rerun driver

`patches/ghc/ac8_more_plugins_rerun.py` (sibling of the Core
`ac8_plugin_rerun.py`).

| exit | meaning |
|---:|---|
| 0 | tc token present/absent as required, and frontend replacement measured |
| 2 | compiler present, demonstration failed |
| 3 | overlay compiler missing; NOTHING MEASURED |

```text
python3 patches/ghc/ac8_more_plugins_rerun.py
exit=0
```

`{SCRATCH}/ac8-more-plugins-rerun.log`,
`{SCRATCH}/ac8-more-plugins-rerun.exit`.

Missing-compiler probe: exit 3, `NOTHING MEASURED`.
`{SCRATCH}/ac8-more-plugins-exit3.log`.

## Per kind

| kind | observable | with | without | verdict |
|---|---|---|---|---|
| Core (landed) | `424242#` | present | absent | demonstrated (not this slice) |
| Typechecker | `434343##` / `SNat 434343` | present | `SNat 0` / `0##` | **demonstrated** |
| Frontend | adapter STG after `--frontend` | plugin ran; **no** adapter header | adapter header present | **UNRESOLVED-BY-CONSTRUCTION** |
