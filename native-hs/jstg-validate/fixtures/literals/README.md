# Literal range vectors (V7.2 semantic slice)

`LiteralValidate.validateLiterals :: JVal -> Verdict` requires complete schema
and header admission. `Pass` covers only the protected Python `_Semantics.lit`
numeric/character range rule. Known range mismatches give `Fail V7.2`;
walk-critical malformed/unsupported forms give `Uncovered`. This does not
replace the schema, feature checker, other semantic checks or producer proof.

The 147 vectors include every signed/unsigned width's inclusive min/max/zero
and adjacent failures; 20/21-digit positive/negative number guards; 7/8-digit
character guards; U+10FFFF and the next code point; admitted surrogate code
points; and 10,000-digit number/char/bignat controls. `bignat` has no V7.2 sign
or size limit. Float/double bits, labels and rubbish gain no new range rule.

Traversal vectors cover literals in app/con/op arguments, constructor RHS
arguments, literal expressions, scrutinees and alternative literals/RHSs,
recursive/nonrecursive let/let-no-escape closures and constructor RHSs, and
ticks. String items are not reinterpreted as numeric literals. The corpus
retains byte-identical real F2 literal and F1 FFI documents plus six in-place
F2 boundary mutants. `sources.json` binds their protected source paths/hashes.

```
python3 native-hs/jstg-validate/fixtures/literals/check_oracle.py --actual /PATH/TO/ae554/Main.jstg.json
```

This non-writing independent check binds Python/schema/spec bytes, checks
schema/header prerequisites, and verifies the recorded V7.2 counts. Other
semantic findings are outside the slice. `build_vectors.py` is only the
owned-corpus authoring tool. The 16 malformed `uncovered` vectors are not
claimed as schema-admitted V7.2 documents.

Compile `LiteralValidateCheck.hs` with pinned GHC 9.14, `-Wall -Werror
-hide-all-packages -package base`, both reader/validator import paths, and
owned outputs. Its arguments are the actual ae554 document and this corpus;
it checks 154 predicates (actual + six actual boundary mutants + 147 vectors).
The oracle script accepts `--native /PATH/TO/check` for the same check through
the existing network/fork-denied 60 CPU / 120 wall-second sandbox.
