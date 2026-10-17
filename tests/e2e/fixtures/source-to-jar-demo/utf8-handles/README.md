# SPDX-License-Identifier: Apache-2.0

# utf8-handles fixture (RED-UNVERIFIED until leased qualification)

`Main.hs` exercises the UTF-8 codec path on both handles: it sets
`stdin` to UTF-8 explicitly, reads one newline-terminated line,
verifies its codepoints exactly, then roundtrips the same line
through explicitly UTF-8 `stdout` with `hFlush`.

## Codepoints under test

| Glyph | Codepoint | UTF-8 bytes |
|-------|-----------|-------------|
| é     | U+00E9 (233) | C3 A9 |
| λ     | U+03BB (955) | CE BB |
| 😀    | U+1F600 (128512) | F0 9F 98 80 |

The source names codepoints numerically (`[233, 955, 128512]`) so the
check is independent of the fixture file's own text encoding.

## Expected run bytes

- stdin: `C3 A9 CE BB F0 9F 98 80 0A` (9 bytes: the three
  characters above plus newline)
- stdout: the identical 9 bytes (full byte equality native-vs-JVM)
- stderr: empty
- exit: 0

Any other input line fails with `utf8:codepoint-mismatch` on stderr
and a nonzero exit. Consumed by
`tests/e2e/test_packaged_haskell_utf8_handles.py`; see its docstring
for the leg structure. No general iconv claim: only this exact
decode-verify-encode roundtrip is covered.
