<!-- SPDX-License-Identifier: Apache-2.0 -->
# H12 — a live-launch authorization marker the guard cannot see

Highest-severity finding of review 983. It concerns the gate that authorizes a
**real nix realization**, not a test property.

## The guard's claim

`tests/provenance/test_no_live_authorized_markers.py` walks
`oracle/0001/evidence/` for files named `AUTHORIZED`. Its docstring says:

> The scope is CORRECT, not merely narrower: the consumer is bounded the same
> way … So **there is no gap**, only a sentence that promised one guard and
> described another. If the consumer's scope ever widens, this walk must widen
> with it.

That is true of the consumer it names. `d9c_live_attribution_probe.py` defines
`ORACLE_0001_EVIDENCE_ROOT` and resolves markers beneath it (`:30`, `:2111`).

## There are two consumers

`scripts/supervise_nix_realization.py` is the second, and it is **gate
machinery** — `supervise-realization-check` appears in `CHECKS`. It applies no
confinement whatever:

```python
evidence_dir = Path(args.evidence_dir)          # :340  any path
evidence_dir.mkdir(parents=True, exist_ok=True) # :341  created if absent
gate = Path(args.gate) if args.gate else evidence_dir / "AUTHORIZED"   # :343
if not gate.is_file():
    print(f"refused: no AUTHORIZED marker at {gate}"); return 2        # :344
```

## Demonstrated, and a marker already exists

A real `AUTHORIZED` file sits in the tree **outside** the walk's scope:

```
./agent-scratch/2026-09-02-second-realization/AUTHORIZED
```

Ordering in `main()` is: gate check, **then** drv check. So the two `--dry-run`
outcomes below distinguish exactly what is wanted, and nothing was launched:

```
--evidence-dir agent-scratch/2026-09-02-second-realization
  -> refused: drv missing /tmp/nonexistent.drv            <- GATE PASSED

--evidence-dir <a scratch dir with no marker>             (the control)
  -> refused: no AUTHORIZED marker at …/no-marker/AUTHORIZED
```

The authorization gate accepted a marker the guard cannot see.

## Severity

The walk exists so that a live realization cannot be authorized silently. For
the second consumer it does not provide that property, and the docstring
asserts it does. The marker in `agent-scratch/` is untracked, so it will not
reach another clone — but it is live on this machine, and nothing in the gate
reports it.

## Why this is filed, not fixed

Both repairs have a policy component, which is why I did not choose one:

* **Confine the consumer** to the walked root. Note its default is
  `--evidence-dir` = the script's own directory (`scripts/`), which is *already*
  outside `oracle/0001/evidence/`, so a strict confinement changes the default
  behaviour and needs a decision about what the legitimate root is.
* **Widen the walk** to the repository. That is a test change, and it would go
  **red immediately** on the `agent-scratch/` marker above — which may be the
  correct outcome, but deleting or exempting a live authorization marker is
  the operator's call, not mine.

Filed as decision **20**.
