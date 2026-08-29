<!-- SPDX-License-Identifier: Apache-2.0 -->
# Rev49 host CG argv same-drv --check package (015500Z)

One Rule-14 supervised `nix-build cqdyhxrj… --check` harvested a second
host ComponentsGraph post-rewrite argv. Capture already baked into drv.
No flake flip. Not AC6. Not wire 20. No `--rebuild`.

## Outcome (030500Z)

- `done exit=1` wall=2926.9s; baseline `3h1j8bps…` preserved; alternate
  out `yw2v17c…`.
- Host D12 tokens + ComponentsGraph flag hash `e1be0f64` equal.
- Exact member unnamed. Gap:
  `same_drv_nondeterminism_outside_host_componentsgraph_d12_tokens`.
