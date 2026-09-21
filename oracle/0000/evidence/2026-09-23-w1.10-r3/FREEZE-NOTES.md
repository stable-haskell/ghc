<!-- SPDX-License-Identifier: Apache-2.0 -->
# W1.10-r3 freeze / saturation / honesty notes

Base tip kept: `7f5007ec` (r2 DNI keep-list). This tip adds the X10R fixes only.
**Does not** re-pin `docs/architecture/GOAL-0024-COMPILER-ABI-FREEZE.md` / NORMATIVE
digest — governor still re-pins on integrate (X10-3).

## Saturation rule (X10R-1)

Defined once in `scripts/generate_primops.py:stg_call_arity`:

- table rows store *declared type* arity from `primops.txt.pp`;
- when the sole result is a function `State# s -> R`, STG saturates with one
  `State#`: call arity = type arity + 1; call results = flattened `R`
  (unboxed-tuple explode);
- `scripts/check_primops.py` and `CompilerAbiCheck.exceptionFamilyMatchesTable`
  compare Spec to **table + rule**, not raw type arity and not hard-coded
  `(2,2)` literals.

Control mutation (X10R-2): rewrite `maskAsyncExceptions#` `operand_reps` to
length 5 → `make primops-check` / `--mapping-only` goes **RED**
(`table+rule=(6,2)` vs Spec `(2,2)`). Command recorded in
`MUTATION-X10R-2.md`.

## X10R-4 — native vs JVM different sources, one expected

Each `conformance/exception/*` case compiles **two different Haskell sources**
that share one `expected/*.out` value:

- **Native:** `Main.hs` using real `Control.Exception` / `base`.
- **JVM:** everything except `Main.hs` (see `conformance_lib.Case.jvm_hs_sources`),
  entering the `jvm_entry` `Int#` primop bridge (e.g. `catch#` / `raise#`).

They agree by construction on the printed `Int` while there is no `base` on the
JVM. This is an honest bridge, not a same-source native-GHC differential. A
semantic change on one side alone is not caught by the other.

## X10R-5 — handler-runs-masked divergence (until W1.6)

GHC (`stg_raisezh`) enters a catch handler with async exceptions masked
(`MaskedInterruptible`). This RTS restores the pre-catch `Fiber.mask` on
`CatchFrame.unwind` and does **not** force handler-masked. Stated divergence
until W1.6 (`throwTo`, masks, async unwind / CC-9/RC-8).

## X10R-6 — `catch#` around BLOCK-capable calls: refused

A `catch#` whose `io` performs a BLOCK-capable RTS transition (MVar/STM/NIO
park, etc.) is **out of scope and refused** for W1.10: there is no proven
`ResumePoint` × `CatchFrame` interleaving on the emission path (W0.7 residual).
Corpus cases do not block under `catch#`. W1.11+ must not assume a blocking
call under `catch#` is admitted until that interplay is specified and tested.

## D6

See `D6-STATUS.md`: method-count pre-check live; code-length calls use
constants only; pool pre-check **not done**.
