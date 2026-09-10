# SPDX-License-Identifier: Apache-2.0
import subprocess, drv

class R:
    def __init__(s, rc, out, err): s.returncode, s.stdout, s.stderr = rc, out, err

cases = [
  ("rc0 with pids",            R(0, "123\n456\n", ""),  drv.MEMBERS),
  ("rc0 but no pids",          R(0, "", ""),            drv.UNKNOWN),
  ("rc1 clean = truly empty",  R(1, "", ""),            drv.EMPTY),
  ("rc1 with stderr",          R(1, "", "ps: bad -g"),  drv.UNKNOWN),
  ("rc0 malformed token",      R(0, "123\ngarbage\n", ""), drv.UNKNOWN),
  ("rc0 all malformed",        R(0, "???\n", ""),       drv.UNKNOWN),
  ("rc2 unexpected",           R(2, "", ""),            drv.UNKNOWN),
]
bad = 0
for name, r, want in cases:
    drv.subprocess.run = lambda *a, **k: r
    got, _ = drv.census(4242)
    ok = got == want
    bad += not ok
    print(f"  {'PASS' if ok else 'FAIL'}  {name:26s} -> {got}" + ("" if ok else f" (want {want})"))

def boom(*a, **k): raise subprocess.TimeoutExpired("ps", 1)
drv.subprocess.run = boom
got, _ = drv.census(4242)
ok = got == drv.UNKNOWN; bad += not ok
print(f"  {'PASS' if ok else 'FAIL'}  {'ps times out':26s} -> {got}")
print(f"\n{len(cases)+1-bad}/{len(cases)+1} census cases correct; no input maps a failure to EMPTY")
raise SystemExit(1 if bad else 0)
