<!-- SPDX-License-Identifier: Apache-2.0 -->
# A′ instrument 1: exact-bytes goldens over stdout AND stderr

Second of the three instruments the Fable review of §11 recommended landing
before any criteria revision.

## What it replaces

`test_cli_surface` asks whether stdout is UTF-8 with no control bytes. Review
983's H5 showed that is not enough on two counts: a base64-armoured encoding is
pure ASCII and passes, and the check never reads stderr at all.

This pins the **bytes** rather than a property of the bytes. Any second
encoding leaving the process on either stream changes a digest, armoured or
not — there is nothing to spell around, so the instrument costs no enumeration.

## Both of H5's gaps, closed and demonstrated

Isolated `git clone --local --no-hardlinks` mirror.

**Control A — base64-armoured pickle on `pretty`'s stdout.** Constructed with
the split-name spelling that defeats the syntactic scan
(`__import__("pi"+"ckle")`, `"b64en"+"code"`), emitting pure ASCII with no
control byte:

```
test_cli_surface   OK        <- blind, exactly as H5 predicted
test_cli_golden    FAILED    <- caught (cmd='pretty')
```

**Control B — pickled document on `feature-inventory`'s stderr:**

```
test_cli_surface   OK        <- blind; it reads r.stdout only
test_cli_golden    FAILED    <- caught (cmd='feature-inventory')
```

## Determinism, measured before pinning

Pinning bytes that vary would be a flaky test, so this was measured first:

```
validate  pretty  canonicalize  hash  feature-inventory  fuzz  diff
        1 distinct digest over 8 draws, each
```

Per the standing rule that bounds variation at ~3/8 and **does not establish
zero**. If this test ever flakes, that bound is the reason — and the golden is
the instrument that would find it.

## Bound, stated rather than implied

These inputs (the frozen corpus bundle) and **default options only**. An
encoding reachable only under other arguments is outside it. That residual is
instrument 3, the per-subcommand option pin, which is the remaining piece.

Updating a golden when output deliberately changes is legitimate, and it is a
visible diff in `CLI-GOLDEN.json`. That is the point of a golden.
