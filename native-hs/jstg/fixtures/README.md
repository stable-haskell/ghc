<!-- SPDX-License-Identifier: Apache-2.0 -->

The new literals, TSV and check script are Apache-2.0 test fixtures. They do not
replace or edit a protected validator/oracle. `check_vectors.py` uses the
provisioned Python 3.12 standard strict UTF-8 decoder independently and checks
that the TSV exactly matches the Haskell test's explicit octet/code-point
literals. It adds no production dependency or handwritten codec.

Production dependencies are already provisioned by pinned native GHC 9.14:
base-4.22.0.0, bytestring-0.12.2.0 (BSD-3-Clause), text-2.1.3 (BSD-2-Clause).
The check also uses provisioned unix-2.8.8.0 for owned filesystem fixtures.
No package is fetched. Build flags: `-Wall -Werror -threaded -rtsopts
-hide-all-packages -package base -package unix -package bytestring -package text`.
The caller supplies a trusted cap within its memory budget (the current
pipeline uses 64 MiB) and an owned producer regular file. This reader does not
establish path ownership, disallow symlinks, authenticate content, or prove
stability under concurrent writes. No stat is used to promise a later read size.

`readBoundedInput :: Integer -> FilePath -> IO (Either InputFailure BoundedInput)`
returns the exact strict ByteString, a strictly validated UTF-8 String and the
number of bytes observed. Cap zero admits empty input only. Negative caps and
caps whose +1 cannot fit Int refuse before opening a path. Representable caps
remain the caller's allocation-budget obligation. Overflow wins before UTF-8
decoding and records at most cap+1 observed bytes. Typed IOException and
UnicodeException failures remain distinct; genuine AsyncException propagates.
`withBinaryFile` closes the handle on success, refusal, and cancellation.

Forty fixed vectors cover empty input, zero/exact/overflow byte caps, ASCII,
astral text, NUL, CR/LF, preserved BOM, UTF-8 boundary code points, lone and bad
continuations, overlong sequences, surrogates, above-Unicode values, truncated
sequences, and overflow-before-decoding. Seven more native cases cover three
invalid caps, missing-file IO, a 1 MiB file under a seven-byte cap (exactly eight
bytes observed), immutable production JSTG (`ae554`, 21467 ASCII bytes), and
asynchronous cancellation. The FIFO is test-only: a private writer end holds
the read open, the check observes the reader fd before delivering ThreadKilled,
then checks the exception type and exact fd baseline. Nested brackets close
owned handles and remove fixture files even on ordinary check failures. The
bounded fd census covers 0..511; it does not claim arbitrary ambient fd numbers.

The native check takes a fresh owned directory and the read-only actual JSTG
path. Run in the existing strict no-network/no-fork sandbox, with 120 seconds
wall, 60 seconds CPU, 24 processes, 32 MiB log and `+RTS -M384m -RTS`.
The helper alone provides no frontend, schema, semantic admission, pipeline
wiring or installed-driver completion claim.
