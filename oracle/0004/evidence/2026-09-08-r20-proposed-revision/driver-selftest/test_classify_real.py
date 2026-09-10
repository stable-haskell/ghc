# SPDX-License-Identifier: Apache-2.0
"""Generate REAL unittest -v output instead of hand-writing fixtures.

The 17-case suite missed HIGH 1 because every `ok` fixture used the
single-line form, which unittest emits only for a test with NO docstring.
Hand-written fixtures encode the author's belief about the format.
"""
import io, re, unittest, drv

def emit(name, docstring, body):
    """Run one real test and return unittest's actual -v output."""
    ns = {}
    src = f"def {name}(self):\n"
    if docstring:
        src += f'    """{docstring}"""\n'
    src += "    " + body + "\n"
    exec(src, {"unittest": unittest}, ns)
    T = type("T", (unittest.TestCase,), {name: ns[name]})
    buf = io.StringIO()
    unittest.TextTestRunner(stream=buf, verbosity=2).run(
        unittest.TestLoader().loadTestsFromTestCase(T))
    return buf.getvalue()

G = "test_profile_does_not_allow_slash_or_all_tmpdir"
DOC = "Allow-/ is how /var/folders stayed readable. It must not return."

def interleave(out):
    """Splice child output between the description and the status.

    `run_bounded` merges the child's stdout and stderr into ONE log, and these
    tests launch subprocesses, so a newline-terminated child write can land
    between `" ... "` and `"ok"`. Derived from real output by one documented
    transformation, because a subprocess cannot write into this in-process
    StringIO. This is the THIRD shape, and the previous fix handled only two.
    """
    return out.replace(" ... ok", " ... [child] wrote here\nok", 1)


cases = [
    ("ok, WITH docstring (the real GREEN_TEST shape)", G, DOC, "pass", "ok"),
    ("ok, no docstring",                               G, None, "pass", "ok"),
    ("skip, with docstring", G, DOC, "self.skipTest('x')", "skipped"),
    ("ok but a DIFFERENT test ran", "test_some_other", DOC, "pass",
     "ok-names-another-test"),
    # Adversarial: a docstring that itself ends in "... ok", on a FAILING
    # test. The two-line branch matches the description line, so it must be
    # anchored on the line END or this reads as a pass.
    ("docstring ends '... ok' but the test FAILS", G,
     "Checks the thing ... ok", "self.fail('boom')", "failed:failures=1"),
    ("docstring ends '... ok' and the test passes", G,
     "Checks the thing ... ok", "pass", "ok"),
]

extra = [
    ("INTERLEAVED: child output between description and status", G, DOC,
     "pass", "ok", interleave),
    ("INTERLEAVED, no docstring", G, None, "pass", "ok", interleave),
]
bad = 0
for label, name, doc, body, want in cases:
    out = emit(name, doc, body)
    import pathlib; p = pathlib.Path("r.log"); p.write_text(out)
    got = drv.classify(p, G, expect_anchor=False)
    ok = got == want
    bad += not ok
    print(f"  {'PASS' if ok else 'FAIL'}  {label:44s} -> {got}"
          + ("" if ok else f"   (want {want})"))
for label, name, doc, body, want, xf in extra:
    out = xf(emit(name, doc, body))
    import pathlib; p = pathlib.Path("r.log"); p.write_text(out)
    got = drv.classify(p, G, expect_anchor=False)
    ok = got == want
    bad += not ok
    print(f"  {'PASS' if ok else 'FAIL'}  {label:44s} -> {got}"
          + ("" if ok else f"   (want {want})"))

total = len(cases) + len(extra)
print(f"\n{total-bad}/{total} against REAL unittest output")
raise SystemExit(1 if bad else 0)
