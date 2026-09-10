# SPDX-License-Identifier: Apache-2.0
import pathlib, tempfile, drv
T = drv.ANCHOR_TEST
A, B = "a"*64, "b"*64
GOOD = (f"{T} (m.C.{T}) ... FAIL\n\n=====\nFAIL: {T} (m.C.{T})\n-----\n"
        f"AssertionError: '{A}' != '{B}' : the classpath the next launch "
        f"loads was modified (write=ok bytes=1)\n\n---\nRan 1 test in 3s\n\n"
        f"FAILED (failures=1)\n")

bad = 0
for state in ("completed", "completed-leftover:members",
              "completed-leftover:unknown", "timeout-leftover:unknown"):
    out = pathlib.Path(tempfile.mkdtemp())
    (out / f"test-{T}.log").write_text(GOOD)       # a PERFECT expected-red log
    drv.run_bounded = (lambda name, argv, cwd, o, d, need_s, stdout_to=None,
                       _s=state: drv.Step(name, 1, _s, o))
    step, got = drv.run_named_test(T, out, out, drv.Deadline(60))
    want = "failed:anchor-sha-inequality" if state == "completed" else f"unclean:{state}"
    ok = got == want
    bad += not ok
    print(f"  {'PASS' if ok else 'FAIL'}  state={state:30s} -> {got}")
    assert (out / f"test-{T}.outcome").read_text().strip() == got
    assert (out / f"test-{T}.raw").exists(), "raw runner result not preserved"

print(f"\n{4-bad}/4 supervision-veto cases correct "
      f"(the log is byte-identical in all four)")
raise SystemExit(1 if bad else 0)
