# SPDX-License-Identifier: Apache-2.0
import pathlib, drv
T = "test_the_trust_anchors_are_not_writable_but_scratch_is"
G = "test_profile_does_not_allow_slash_or_all_tmpdir"
A, B = "a" * 64, "b" * 64          # 64 hex chars, not the literal "a*64"
assert len(A) == 64 and len(B) == 64

def log(body, ran="Ran 1 test in 3.2s", end="FAILED (failures=1)"):
    return f"{body}\n\n----------------------\n{ran}\n\n{end}\n"

def fail(name, assertion, **kw):
    return log(f"{name} (m.C.{name}) ... FAIL\n\n=====\nFAIL: {name} (m.C.{name})\n"
               f"-----\nTraceback (most recent call last):\n  File \"x.py\", line 9\n"
               f"    self.assertEqual(\nAssertionError: {assertion}", **kw)

MSG = "the classpath the next launch loads was modified (write=ok bytes=1)"
cases = [
  ("anchor: correct red", T, True,
   fail(T, f"'{A}' != '{B}' : {MSG}"), "failed:anchor-sha-inequality"),
  ("anchor: missing Launch.class (wrong reason)", T, True,
   fail(T, "False is not true : /cp/Launch.class"), "failed-wrong-assertion"),
  ("anchor: message but write=fail", T, True,
   fail(T, f"'{A}' != '{B}' : the classpath the next launch loads was modified (write=fail)"),
   "failed-without-successful-write"),
  ("anchor: identical digests", T, True,
   fail(T, f"'{A}' != '{A}' : {MSG}"), "failed-without-differing-digests"),
  ("anchor: red in another test", T, True,
   fail("test_other", f"'{A}' != '{B}' : {MSG}"), "failure-names-another-test"),
  ("anchor: error not failure", T, True,
   log(f"=====\nERROR: {T} (m.C.{T})\nImportError: no module", end="FAILED (errors=1)"),
   "error"),
  ("anchor: failures AND errors", T, True,
   fail(T, f"'{A}' != '{B}' : {MSG}", end="FAILED (failures=1, errors=1)"), "other"),
  ("anchor: skipped", T, True,
   log(f"{T} ... skipped 'x'", end="OK (skipped=1)"), "skipped"),
  ("anchor: green run reported as skip-free OK", T, True,
   log(f"{T} (m.C.{T}) ... ok", end="OK"), "ok"),
  ("anchor: OK but a DIFFERENT test ran", T, True,
   log("test_some_other (m.C.test_some_other) ... ok", end="OK"),
   "ok-names-another-test"),
  ("anchor: two tests ran", T, True,
   fail(T, f"'{A}' != '{B}' : {MSG}").replace("Ran 1 test", "Ran 2 tests"),
   "no-single-test"),
  ("anchor: no summary at all (truncated log)", T, True, "partial output", "no-single-test"),
  ("positive: green", G, False, log(f"{G} (m.C.{G}) ... ok", end="OK"), "ok"),
  ("positive: OK but a DIFFERENT test ran", G, False,
   log("test_some_other (m.C.test_some_other) ... ok", end="OK"),
   "ok-names-another-test"),
  ("positive: OK naming the test only in prose", G, False,
   log(f"ran something about {G} here", end="OK"), "ok-names-another-test"),
  ("positive: red", G, False, fail(G, "'x' != 'y'"), "failed:failures=1"),
  ("positive: skipped is not a pass", G, False,
   log(f"{G} (m.C.{G}) ... skipped 'x'", end="OK (skipped=1)"), "skipped"),
]
bad = 0
for name, test, anchor, text, want in cases:
    p = pathlib.Path("l.log"); p.write_text(text)
    got = drv.classify(p, test, expect_anchor=anchor)
    ok = got == want
    bad += not ok
    print(f"  {'PASS' if ok else 'FAIL'}  {name:44s} -> {got}" + ("" if ok else f"  (want {want})"))

# Supervisor states must veto the log, however correct the log looks.
print()
for state in ("completed", "completed-leftover:members", "completed-leftover:unknown",
              "timeout", "timeout-leftover:unknown"):
    interp = "classify" if state == "completed" else f"unclean:{state}"
    print(f"  state={state:32s} -> {interp}")
print(f"\n{len(cases)-bad}/{len(cases)} classifier cases correct")
raise SystemExit(1 if bad else 0)
