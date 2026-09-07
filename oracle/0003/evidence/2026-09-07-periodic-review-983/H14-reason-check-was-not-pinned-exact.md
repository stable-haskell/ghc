<!-- SPDX-License-Identifier: Apache-2.0 -->
# H14 — the reason check's exactness was unpinned, and its control could not see it

Reported by review 983's validator reviewer; **verified here** in an isolated
mirror.

## The gap

R5.1 and R4.1 each name exactly one reason string. Arm 3 of the R5.1 block
tests membership:

```python
elif kv["reason"] not in (REFUSAL_REASON, UNCLASSIFIED_REASON):
```

Widening that to a prefix match —

```python
elif not kv["reason"].startswith(("info-table", "unclassified")):
```

— **survives the entire adapter suite**, and these validate clean:

```
unclassified-foreign-call    -> CLEAN
unclassified-anything        -> CLEAN
unclassified-                -> CLEAN
info-table-nonsense          -> CLEAN
```

## Why the existing control missed it

`test_an_UNNAMED_reason_is_still_refused` calls itself *"The control"* in its
own docstring, and uses `reason=because`. That string shares no prefix with
either named reason, so it is refused under both the exact and the widened
form. A control is only a control against the mutations it can distinguish.

This is the same shape as H13 one file over: a guard that tests one member of a
class and is named for the class.

## Fixed

`test_the_reason_check_is_EXACT_not_a_prefix` drives five near-miss reasons,
including a bare `unclassified-` and a named reason with a suffix appended.

```
prefix widening applied  ->  FAILED (failures=5)
exact membership         ->  Ran 67 tests  OK
```

## Noted, not fixed: the emitter can produce a reason the reader refuses

`unclassified-foreign-call` is not an invented string — the same reviewer
reports `refuse.classify_text` emits it for any `ccall`/`prim` head that is not
`stg_unpackClosurezh`, since `ALLOW_FOREIGN` is empty by design. So the adapter
can publish a refusal its own reader rejects under R5.1.

That is latent on the pinned corpus and has no fixture. It is **not** closed
here, because deciding whether v1 should accept a foreign-call refusal is a
spec question — §6 reserves `ffi` — and not a validator patch. Recorded so the
next round does not rediscover it as new.
