<!-- SPDX-License-Identifier: Apache-2.0 -->
# Round 18's R1.6 HIGHs, re-tested against the A′ instruments

Invalidating revision 1 requires that rounds 15–18's R1.6 HIGHs be re-graded,
each citing the stated dimension it falls in. I started to do that by argument
and stopped: the honest way is to re-run them.

## What changed while doing it

Round 18's **H2** — a codec in `jstg/wire.codec`, a non-`.py` name loaded by
`SourceFileLoader(...).load_module()` — **passed the import audit** on the first
attempt. Measured why:

```
events raised by SourceFileLoader(...).load_module():
  open     wire.codec
  compile  b'def blob(parts): ...'
  exec     <code object <module> …, file "wire.codec", …>
  import   — NEVER RAISED
```

A name-only hook misses it entirely. But `exec` carries a **code object whose
`co_filename` is the real source**, so recording that filename catches any load
that ends in executing code from a file, whatever machinery got it there. The
audit now records both.

## Result: two of round 18's HIGHs are closed, by name

Both **SURVIVED 17/17** when round 18 filed them.

| round 18 | evasion | now |
|---|---|---|
| **H1** | `test_`-named module, exempt from `ADAPTER_MODULES` and every predicate scan, imported by `cli.py` as product code | **CAUGHT** — `patches/ghc/jstg/test_h1_probe.py` |
| **H2** | `rglob("*.py")` is an extension enumeration of size one; codec in `wire.codec` via `SourceFileLoader` | **CAUGHT** — `patches/ghc/jstg/wire.codec` |

The syntactic scan remains blind to both, as it was in round 18.

## Why this is a class, not another enumeration

Neither is caught because its spelling was added to a list. Both are caught
because **code that runs must be executed from somewhere**, and the audit
records the filename of every code object executed inside the repository. The
extension, the module name, the loader and the import machinery are all
irrelevant to it. That is the property rounds 11–18 never had, and the reason
reading this instrument does not tell an attacker what to spell differently.

## What this does NOT close

`ADAPTER_MODULES`'s `test_` exemption in the **syntactic** scan is untouched —
that is decision 19d, and it remains the right fix for a different reason (a
`test_`-named file still gets no AST scrutiny even when it is never imported).

Round 18's H3 (code outside every scanned root) and H4 (`_Buf = bytearray` in
`scripts/`) are not re-tested here; H3 in particular needs care, because code
whose resolved path lies **outside the repository** is outside this audit's
reach by construction, and that is an uncovered dimension the revision should
name if it proves real.
