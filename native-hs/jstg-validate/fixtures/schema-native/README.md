# Closed native schema checker

`validateSchema :: JVal -> JVal -> Verdict` takes the schema first, then the
document. The production caller must bind the exact read-only
`schemas/jstg-v2.schema.json` bytes, SHA256
`28acda00391db9e195c5201fa640b32a423f1b4690c31374768de2cac6cffb11`.
The checker uses the existing JSON AST and `Validate.Verdict`, with base only.
Canonical JSON decoding and the independent header/profile and semantic
contracts remain separate admission requirements. No full native admission or
installed compiler qualification follows from this checker alone.

The closed keyword set is `$defs`, `$ref`, `type`, `properties`, `required`,
`additionalProperties` (boolean), `items`, `minItems`, `uniqueItems`, `minLength`,
`pattern`, `minimum`, `maximum`, `const`, `enum`, `allOf`, `oneOf`, `not`, `if`,
`then`, and `else`. Only the schema's object/array/string/integer/boolean types
and seven distinct patterns are supported. The four string annotations
`$schema`, `$id`, `title`, `description` are permitted. Unknown keywords,
patterns, reference forms, or malformed schemas produce `Uncovered`, including
in unused definitions. `anyOf` is absent from this pinned schema and refuses.
Schema-invalid documents produce `Fail`; successful structural evaluation
produces `Pass`. Duplicate JSON keys and uncombined surrogate code units require
the independent canonical reader and produce `Uncovered` here.

Both preflight and evaluation use explicit worklists. Input limits are 200,000
nodes, depth 4,096, string/key length 1,048,576, numeric text length 512 and
absolute decimal exponent 4,096. Schema preflight admits at most 20,000 schema
nodes; evaluation has 2,000,000 steps and depth 8,192. Exceeding a bound produces
`Uncovered`. Integer tokens retain arbitrary precision. Decimal/exponent tokens match the
protected Python json.loads binary64 model, including rounding and underflow;
nonfinite results refuse. Resulting values use exact rational comparison. Object equality ignores key order, numeric equality is
mathematical, and booleans stay distinct from numbers. The seven explicit
pattern recognizers preserve the protected Python oracle's single final LF
behavior for `$`; stronger canonical or semantic rules are outside this API.

`oracle.tsv` records 657 protected Draft 2020-12 whole-schema/projected-schema
results (313 pass, 344 fail). Every one of the pinned schema's 287 schema nodes,
including all 39 `oneOf` branches, has an independently validated witness in
`coverage.json`. Mutations cover each applicable local type, required field,
closed object, const/enum, nonempty array, and nonempty string constraint.
Additional cases discriminate all seven patterns, numeric bounds and types,
field-parent conditionals, constructor XOR fields, Unicode, uniqueness, and
root fields. Projections retain the exact pinned `$defs` and selected fragment;
production admission supplies the full schema.

`existing.tsv` binds 208 existing repository fixtures and their independent
whole-schema results (122 pass, 86 fail); semantic-negative fixtures may be
structurally valid. JSON fixtures with duplicate keys are excluded from that
comparison because the canonical reader owns their rejection. The checker also
requires the actual producer Main document (`ae55452f...4a69e248c`) plus pinned
C4Rec, touch and IO documents. Fifteen native boundaries include actual key
reordering, an actual nested identity mutant, unknown schema constructs,
exactly-one overlap, object/numeric equality, and resource refusals.

Run the protected pure oracle with the pinned Python interpreter:

```
python3 -B native-hs/jstg-validate/fixtures/schema-native/check_oracle.py \
  --actual /absolute/path/to/producer/jstg/Main.jstg.json
```

After a leased `ghc --make -Wall -Werror -O0 -hide-all-packages -package base`
build of `SchemaValidateCheck.hs`, append `--native /absolute/path/to/binary`.
The existing maintained native sandbox denies network and child processes,
allows only exact inputs/runtime libraries, and applies 120s wall/60s CPU caps.
Expectations and source/schema bindings are checked, never rewritten.
