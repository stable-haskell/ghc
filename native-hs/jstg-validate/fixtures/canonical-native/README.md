# Native canonical text validation

`validateCanonical :: String -> Verdict` implements V1.1 of
`docs/spec/JSTG-V2.md` over raw, strictly UTF-8-decoded text. The caller must
bound the input bytes, decode strictly without replacement or BOM stripping,
and preserve the resulting text. This API does not decode bytes and makes no
invalid-UTF-8-byte handling claim. A caller byte cap of at most 4,194,304 bytes
is sufficient for the checker's 1,048,576 Unicode-character text cap. Header,
full-schema and semantic rules remain separate admission requirements.

The checker imports the existing `Jstg.Json` parser and `Validate.Verdict`
read-only and uses base only. A bounded lexical walk runs before the existing
recursive parser: at most 1,048,576 characters, 128 nested containers, 2,048
commas per container (2,049 entries), and 65,536 container openings plus commas.
Quotes and canonical string escapes shield string contents from structural
counts. Exceeding a resource bound returns `Uncovered`; the parser never sees
that input. Ordinary V1.1 violations return `Fail` with a `V1.1:` prefix.

After parsing, an explicit worklist renders canonical JSON and compares it with
the original text. Numbers are ASCII decimal integers from 0 through 2^31-1,
without leading zero, sign, fraction or exponent. Null has no canonical form.
Object keys must be strictly increasing by Unicode code point, preventing both
duplicates and unsorted keys. Quote and backslash use their two-character
escapes; controls U+0000 through U+001F use lowercase `\u00xx`; every other
Unicode scalar, including astral characters and an interior BOM, is literal.
Surrogate code units refuse. No Haskell `Show` output is used as JSON.

`oracle.tsv` binds 168 raw-byte fixtures: 52 native pass, 104 native fail,
seven native resource refusals, and five invalid-UTF-8 byte-only cases. Every
row retains its separate protected Python byte-oracle result and SHA256.
`existing.tsv` binds 211 unmodified repository fixtures: 201 native pass, nine
native fail and one byte-only case. The six byte-only cases are explicitly
skipped by the native String checker; their protected byte-oracle failures do
not qualify native byte decoding. Two additional native String-only surrogate
probes have no valid UTF-8 byte encoding.

Cases cover all 32 controls in canonical and raw form, forbidden and malformed
escapes, quote/backslash, literal BMP/astral/maximal scalars, Unicode code-point
versus UTF-16 key order, decoded control-key order, duplicate keys, number
boundaries and spellings, null, BOM, whitespace, delimiters, syntax errors,
quoted structural characters, depth/width/token/text limits and their accepted
boundaries. The original actual Main producer document plus pinned C4Rec,
touch and IO documents are mandatory; three actual byte mutants add a newline,
BOM or space without changing the independent originals.

The pure checker uses unchanged `jstg2/canonical.py`, SHA256
`9721cde84dfc74187e789bab2de1fe3778f1018b8a34fe74eee5f61445322974`,
and binds the V1.1 spec bytes, SHA256
`12a21e7920deb8ac007784e755b82560679b92a1c82184c50378e3adb7e2d030`.
It reads raw bytes with the protected oracle, never Python's permissive JSON
reader, and never rewrites expectations.

```
python3 -B native-hs/jstg-validate/fixtures/canonical-native/check_oracle.py \
  --actual /absolute/path/to/producer/jstg/Main.jstg.json
```

After a leased base-only GHC 9.14 build of `CanonicalValidateCheck.hs` using
`-Wall -Werror -O0`, append `--native /absolute/path/to/binary`. The existing
native sandbox denies network and child processes, permits exact read-only
inputs/runtime libraries, and bounds wall time to 120s and CPU to 60s.
