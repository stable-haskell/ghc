# 041500Z — 034500Z zero_daemon_candidates_while_alive diagnosis

Immutable capture `034500Z` (`78784d49…`): soft-continue 169 polls; no-token
UNAVAILABLE discarded args rows → empty process-shape.

Fix (`e7dca8d`): retain args-queried rows on that UNAVAILABLE; association
fail-closed; token-bearer REFUSED unchanged. Sampler `52dd666c…`.

Serial gates: check `042221Z` / ready `042555Z` EXIT 0.
Independent review: `adversarial-review-ACCEPT-2026-08-29T043000Z.json` (0 P0/P1).

034500Z capture remains immutable/consumed. Live remains prohibited until a
later grant on a fresh deny-only ID. No same-package retry. No push.
