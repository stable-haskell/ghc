# 034500Z one-shot clearance (attempt consumed)

Fresh ID after candidate-identity abort fix ACCEPT.

- Independent package review: adversarial-review-ACCEPT-2026-08-29T034800Z.json (0 P0/P1)
- Grant: e6e72d0 (one-attempt live clearance)
- One rule-14 attempt consumed (supervised-capture-20260829T035334Z): soft-continue held;
  zero_daemon_candidates_while_alive / token_association_failure; pid_reuse_detected false;
  client ~45.7s / 169 polls; stimulus .drv^out build completed; store out was present after then
  deleted to restore output-absent baseline for gates.
- Deny restored; AUTHORIZED removed; attempt-consumed.json + supervised-capture-outcome.json.
- Serial post-capture gates: check 040024Z EXIT 0; ready 040351Z EXIT 0 (numeric harness).
  Stimulus-output-present check 035724Z invalidated.
- 023500Z capture remains immutable; same-package retry on 034500Z forbidden.
