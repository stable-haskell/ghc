# Token-budget evidence record: E002 final reviewer invocation

- Scope: ONLY reviewer invocation `01a12db0` (pane badge 478.1k). No broad
  historical rerun. Evidence: child `model_completed` usage records
  (14 model calls), `docs/operations/RESOURCE-BUDGETS.md` line 25.
- Badge meaning (measured, not inferred): badge 478.1k == SUM over the
  invocation's 14 model calls of (input_tokens + output_tokens) = 463777 +
  14336 = 478113. Exact match; badge counts cumulative input+output per
  subagent invocation. Reasoning (8058) and cache splits are NOT in the
  badge number.
- Cap (verbatim): "Per subagent invocation ... Model tokens, when
  measurable | 200k | 400k" (soft incident / hard stop).
- Finding: REAL HARD-CAP BREACH. 478113 > 400000. Soft 200k crossed during
  call 8 (cumulative 223778); hard 400k crossed during call 13 (cumulative
  430493); run ended after call 14 at 478113. No enforcement exists in the
  subagent loop; the dispatch mandate stated wall/output/heap caps but no
  token budget (coordinator dispatch gap, recorded, not an excuse).
- Context (not exoneration): max single-call total 48743 (44961 in / 2659
  out / 1123 reasoning) — no model-context overflow; inputs ~90%+ cached;
  novel-token measure ~= 66k would not breach. The doc's instrumented
  measure is cumulative and the cap was NOT reinterpreted or raised.
- Action per hard-cap rule: STOP + investigate. Investigation = this
  bounded read. Stop = no further metered subagent work from this turn;
  the already-produced read-only review artifact stands as evidence (no
  rerun, no suppression). No source execution. Root disposition pending;
  Root considers findings + resource compliance.
- Per-call (input, output, cached, reasoning): (19836,1153,0,653),
  (24295,1008,19825,640), (26230,285,24177,38), (27397,826,26225,252),
  (29321,298,27377,50), (29938,326,29297,27), (30619,310,29937,20),
  (31425,511,30577,169), (33606,3769,33521,3140), (39719,723,33521,262),
  (41332,372,39665,205), (42078,371,41329,64), (43020,1725,41969,1415),
  (44961,2659,42993,1123). Sums: in 463777, out 14336, reasoning 8058.
