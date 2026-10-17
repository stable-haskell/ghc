<!-- SPDX-License-Identifier: Apache-2.0 -->
# Native plan-MVP fixture (Haskell accept lane)

Status: source-only preparation. All installed-compile, JAR-execution,
plan-route, and plan-receipt claims are **UNRUN** from the preparing
lane: a skip is not acceptance (skip-is-not-acceptance). Runtime
evidence is owed to exactly one integration leased batch after the
parent wires the plan route.

`Main.hs` is the SINGLE supplied source file: it defines its own
`NOINLINE` two-`Int` worker `planWorker :: Int -> Int -> Int` in
`module Main` with a real surviving branch and several primops —

```haskell
planWorker x y = if x < y then x * 3 - y else (x + y) * 2
```

— and `main` prints four legs: taken branch (`3 10` → `-1`),
fall-through (`10 3` → `26`), overflow (`maxBound 2` → `2`), and a
negative branch leg (`minBound (-5)` → `-9223372036854775803`).
Pinned-oracle interpreted run (`ghc --run`, oracle `9.14`
`yvg3dxx4…`) prints exactly
`-1\n26\n2\n-9223372036854775803\n`. There is deliberately NO
`import Worker` here (no lifted-wrapper import): the single-source
lane binds a sidecar ONLY to the exact supplied source file, and the
legacy `+1` T1 lane (imported-`Worker`, `native-worker-single`,
frozen 7-key `lowering-receipt.json`) is preserved untouched — this
fixture never edits, renames, or re-binds it.

Worker identity: RECORDED from the real pinned-GHC `-O1 -ddump-stg`
export of the committed bytes (scratch dir, no link), never guessed:

```stg
$wplanWorker =
    \r [ww ww1]
        case <# [ww ww1] of {
          __DEFAULT -> ... +# ... *# ... ;
          1# -> ... *# ... -# ... ;
        };
```

The raw worker is `$w`-prefixed (`$wplanWorker`, two unboxed
`Int#` formals, real `<#` branch, `*#`/`-#`/`+#` bodies,
reentrant); the wrapper `planWorker` only boxes. Recorded identity:
`main:Main:$wplanWorker:v` (`unit` `main`, `module` `Main`,
`name` `$wplanWorker`, `ns` `v`).

## Provenance and license (honest record)

- `Main.hs` follows the fresh originals discipline: it is a new
  single-file original written for this fixture (Apache-2.0, same as
  the surrounding `source-to-jar-demo` fixtures). No bytes were
  copied from oracle outputs, captured JSTG documents, or any other
  fixture; only the *concept* (NOINLINE scalar worker, exact-output
  `main`) mirrors the existing `native-worker-single` lane.
- The plan contract is
  `docs/adr/0026-whole-method-plan-v1.md` (ADOPTED) plus the plan
  section of `goals/0029-minimal-jdk-haskell-backend.md`: exact
  wire-shape table (no extra keys), `(Fiber)I` ABI with reserved
  `0/1`, definite-init label states, forward DAG, decoupled protocol
  receipt (`META-INF/ghcjvm/method-plan-receipt.json`, 6 keys, NO
  `t1` field), legacy T1 + frozen 7-key receipt untouched.
- The interpreted oracle output above is behavior evidence for the
  Haskell source only, explicitly NOT plan-route evidence: acceptance
  is only the leased installed-command JAR run through the wired
  plan route with the hash-bound plan receipt, asserting exact
  output bytes, empty stderr, and exit 0.

## Route ownership

The Haskell plan producer (types/layout/lowering) and the Java
decoder/replay/verifier are integrator-owned and shared. This lane
owns ONLY this fixture and `tests/e2e/test_native_plan_mvp.py`,
consuming the route read-only via the installed command in the
leased batch (single source, ONLY the jar copied elsewhere,
deny-profile sandboxed `java -jar`). If the plan-route wiring or
the protocol receipt the bridge must emit is absent, the behavior
legs record explicit `BLOCKED-ON-SHARED` naming the missing
integrator-owned piece — never presenting plain run output, or a
receipt with missing/extra keys or unbound hashes, as plan
evidence.
