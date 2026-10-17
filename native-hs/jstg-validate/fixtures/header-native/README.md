# Native header-function corpus

`HeaderValidate.validateHeader :: JVal -> Verdict` ports exactly the protected
`jstg2/header.py` functions. It checks V1.2 closed top-level keys, format and
accepted versions; V2.6 profile shape/types/ABI/machine/word width; V2.7
interface and import shapes/hashes/name ordering; and V2.3/V2.4 sorted/unique
string arrays. Profile/source identifiers are arbitrary strings, including
empty strings. Missing top-level fields retain the reference's additional
section rule ids, including V2.1/V2.2; producer/module contents are not checked.

Phase order matters. Public Python `validate()` checks canonical bytes/V1.3,
then `top_level` and stops on any findings. It next checks `profile`,
`interface`, and full `_Structure`; only with no findings does semantic
`header()` check the sorted arrays. This standalone function applies owned
profile/interface findings before considering the array-of-strings schema
prerequisites. It does not replace `_Structure`. Malformed array containers or
items, non-object input and duplicate keys are `Uncovered`; owned top/profile/
interface/order violations are `Fail`. `Pass` means these header functions
only. Vocabulary membership in `requires`, producer/module/opt contents and
unknown nested program syntax remain outside this slice.

The 171 vectors compare verdict classes and owned-rule counts against the
unchanged Python functions. They cover every missing top/profile key,
closed envelopes, exact types including boolean versus integer versus 64.0,
all accepted versions and ABI coupling, hashes, import shape/order/duplicates,
Unicode BMP/astral code-point order, flags/requires ordering, arbitrary
profile strings, phase precedence, duplicate root keys and object key order.
Three real pinned captures remain byte-identical (`sources.json`).

```
python3 native-hs/jstg-validate/fixtures/header-native/check_oracle.py --actual /PATH/TO/ae554/Main.jstg.json
```

The non-writing independent check binds protected reference/spec bytes and
the actual producer document. `build_vectors.py` is the owned authoring tool.
These are function-level inputs: some intentionally fail canonical-byte or
full-schema prerequisites, so the full `validate()` is not substituted as an
oracle for these narrower header functions.

Compile `HeaderValidateCheck.hs` with pinned GHC 9.14, `-Wall -Werror
-hide-all-packages -package base`, both reader/validator import paths and owned
outputs. Its actual/corpus arguments check 172 predicates. The oracle script
accepts `--native /PATH/TO/check` for the existing network/fork-denied sandbox,
with 60 CPU / 120 wall seconds. No full validator/producer qualification.
