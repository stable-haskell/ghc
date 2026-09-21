<!-- SPDX-License-Identifier: Apache-2.0 -->
# Protected reference model (INV-TEST-001)

**Label:** FACT — this directory is the Goal 0023 wait/wake reference model.
It is coordinator-owned.

**Prohibition:** Implementation work packages (W1.1-r2, W1.2 onward) must not
edit files under `oracle/0010/model/`. Trace comparison is inclusion against
this model (protocol note r3 / Goal 0023 freeze §4). The Python model is the
ORACLE; the system under test is the real RTS.

**Enforcement:** listed in `scripts/agent_leases.py` `PROTECTED_PREFIXES` and
`docs/roadmap/FILE-OWNERSHIP.md`; digest + mixed-commit guard in
`tests/foundation/test_wait_wake_model_protected.py` (H1-12).

**Authority:** `docs/testing/GOAL-0023-FREEZE.md`, Goal 0023 protected surfaces,
`coord/verdicts/W1.1-8f887eeb.md`.
