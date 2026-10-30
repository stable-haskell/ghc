# native-algebraic-next: renamed Tree/height probe

Renamed variant of `tests/e2e/fixtures/upstream-cgrun007/cgrun007.hs`
(same shape, different names): `Tree`/`Leaf`/`Branch`/`height` become
`Grove`/`Tip`/`Fork`/`depth`. Closed tree and `print` driver are
structurally identical, so the native-GHC golden stays `5`
(see `TreeHeightRenamed.stdout`).

Purpose: prove the bounded algebraic family is compiler-recorded by
identity, not by spelling. After spelling generalization, the native
producer (`native-hs/plan-model/ModuleAlgebraic*`), the shared verifier
(`FinishedMethod.hs` dispatch tag), and the Java consumer
(`jvm/compiler/src/ghcjvm/compiler/finished/AlgebraicFinishedChecks.java`
`constructorPair`: exactly one single-`lifted`-field and one
double-`lifted`-field row for the source owner, distinct identities and
tags) all derive constructor/function identity, tags, and reps from the
source tables. A `Tip`/`Fork`/`depth` capture with the same 1-field/2-field
+ recursive-match shape is therefore expected to be ACCEPTED end to end
(native golden `5`, same as `cgrun007.stdout`). That acceptance is a
*prediction*, not an observed result: nothing here has been compiled or
run (capture/envelope/JAR owed to the heavy owner). Malformed
ownership/tags/geometry (missing/duplicated/colliding constructor rows,
foreign owners, moved pops, wrong dispatch long) must still be refused
exactly as before, per the retained refusal checks.

## 1. Frontend capture (`--jstg-out -O0`)

Mirrors the flags recorded in
`tests/e2e/fixtures/upstream-cgrun007/capture.json`. Run from a copy of
the source in owned work (do not run inside the fixture dir):

```sh
cp tests/e2e/fixtures/native-algebraic-next/TreeHeightRenamed.hs \
  "<owned work>/source/TreeHeightRenamed.hs"
cd "<owned work>/source"
"<pinned GHC>" --jstg-out -O0 -no-link -no-user-package-db \
  -package-env - -outputdir "<owned work>/ghc" \
  -i"<owned work>/source" TreeHeightRenamed.hs
```

This produces `Main.jstg.json` (producer entry `Main.main_sat`).

## 2. Native module envelope (Root runner)

Prerequisite (single heavy job, lease-guarded):

```sh
make native-module-envelope-build
```

Then, from the repository root:

```sh
timeout -k 5 60 "$(BUILD_ROOT)/native-cli/bin/ghc-jvm-module-envelope" \
  +RTS -M384m -RTS \
  --doc "<owned work>/ghc/Main.jstg.json" \
  --source tests/e2e/fixtures/native-algebraic-next/TreeHeightRenamed.hs \
  --out "$(BUILD_ROOT)/native-cli/algebraic-next-envelope.json" \
  --sha256sum "$(command -v sha256sum)"
```

Recipe mirrors `native-list-constructor-envelope-check` in `Makefile`.
No JAR, execution check, or compatibility claim is attached: the
expected first outcome is successful envelope admission of the renamed
shape through the identity-derived gates (refusals reserved for
malformed tables/geometry, covered by the retained checks).
