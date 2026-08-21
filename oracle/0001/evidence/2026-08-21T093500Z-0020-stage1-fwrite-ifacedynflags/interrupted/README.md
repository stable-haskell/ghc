<!-- SPDX-License-Identifier: Apache-2.0 -->
# Interrupted stage1 probe leftovers (not a comparison pair)

These files were found under `/tmp` and `.cache/quarantine/…084600…`
from the interrupted CI-topology slice. They are **not** the orig/copy
IfaceDynFlags pair. Do not treat leftover Empty.hi as a flags match.

## What they show (FACT, limited)

- `Dummy-orig-stage1.iface.txt` / `/tmp/s1-flags-orig.iface.txt`: orig
  stage1 Dummy with `-fwrite-if-self-recomp-flags`. `cpp-options.signature`
  is `(00000000000000000000000000000000) []`. includes `/tmp/s1-flags-shared`.
  src hash `a0ab9e4268aa5e2cdb9ebff5488d04c5`.
- `/tmp/s1-flags.IcKX/*.err`: compile without the orig global package-db
  failed with missing Prelude / GHC.Internal.Bignum.Integer (GHC-87110).
- `/tmp/s1-flags.E9Cn/emptyseq-*.err`: Empty.hs without ghc-internal unit
  (GHC-51294). dummy-c.err and dummy-o.err are empty (0 bytes).
- No leftover file records copy-stage1 compile stdout/stderr. The
  previous session summary mentioned SIGKILL; this slice **reproduced**
  copy Dummy/Empty compile signal 9 with empty stdio. `--version` and
  `--info` of copy stage1 succeed.

Unverified Dummy.hi bytes under `/tmp` are hashed here and not used as
the E5 pair.
