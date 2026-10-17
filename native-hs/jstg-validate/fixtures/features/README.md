# Exact feature vectors (V2.5 only)

`FeatureValidate.validateFeatures :: JVal -> Verdict` requires complete schema
and header admission by its caller. `Pass` covers only V2.5; known feature
mismatches are `Fail`, while walk-critical malformed or unsupported syntax is
`Uncovered`. No full validator or producer qualification is implied.

Run the independent check from the repository root:

```
python3 native-hs/jstg-validate/fixtures/features/check_oracle.py --actual /PATH/TO/ae554/Main.jstg.json
```

The script binds the exact actual document, protected Python/schema/spec bytes,
and the four real pinned captures listed in `sources.json`. F1/F3/F4 have
nonempty features; F2 deliberately has none. It never rewrites expectations.
`build_vectors.py` is the authoring-only reconstruction tool for this owned
corpus, not the independent normal check.

The 154 vectors cover all seven features and their declaration mutants;
string/top/local/case/alternative binders, closure argument/type reps,
constructor argument/field reps, op result reps, primitive alternative types,
external reps, literals in expressions/arguments/alternatives, both foreign
operation targets, primcalls, singleton CCS on both RHS kinds, all tick kinds,
case and recursive/nonrecursive let/let-no-escape traversal. Lookalike names,
foreign external details, scalar literals, repeated occurrences, all seven
features together and vector grammar boundaries are controls.

`oracle.tsv` records only the V2.5 verdict/count. Some structurally valid
vectors intentionally violate another semantic rule (notably nonempty con
`arg_reps`, V6.2); they must still have their V2.5 reachability checked. The
18 `uncovered` vectors violate schema/header/walk prerequisites and are not
claimed as V2.5-positive documents.

Compile with the pinned GHC, `-Wall -Werror`, both `native-hs/jstg-reader` and
`native-hs/jstg-validate` import directories, and owned output directories.
`FeatureValidateCheck ACTUAL CORPUS` checks 162 predicates. `check_oracle.py`
also accepts `--native /PATH/TO/feature-check` to run that checker through the
existing filesystem/network/CPU/wall-bound sandbox (60 CPU / 120 wall seconds).
