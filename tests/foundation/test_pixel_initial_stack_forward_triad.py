# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad: production JarMain forwarding of ``+RTS -k<size>``.

Live failures: ``stack002`` (``+RTS -K32m -k4m -RTS``) and ``T5993``
(``+RTS -k8 -RTS``) died in the wrapper with ``effective -k... control
is unsupported``. The packaged JarMain ``RtsFlags`` parser owns the
initial-stack grammar (digits plus one unit suffix) and the
[8, 16 MiB] byte range; scheduled fibers consume the parsed value.
The wrapper therefore forwards a well-shaped ``-k<size>`` /
``-ki<size>`` token verbatim as a closed bracket on the production
packaged route only, performs no range conversion of its own, and
keeps refusing ``-k`` on every legacy/stand-alone route.

* regression: the exact stack002 / T5993 brackets exec on production,
  with ``-K32m`` still mapped to its slot property and each ``-k``
  bracket reaching JarMain ahead of the jar's program arguments;
* positive (+): ``-ki`` and unit suffixes forward in token order,
  EOF brackets gain a synthetic close, ``--RTS`` stays terminal (a
  later literal ``+RTS -k`` remains a program argument), markers
  after ``--`` are untouched, GHCRTS ``-k`` rides the inherited env
  lane JarMain parses (command line still wins by JarMain's
  env-before-argv order), and ``-K0`` forwarding is preserved
  alongside ``-k``;
* negative (-): legacy routes refuse ``-k``/``-ki`` including via
  GHCRTS, and malformed or unsupported shapes (bare ``-k``/``-ki``,
  ``-kc``/``-kb`` chunk controls, junk suffixes, negatives,
  fractions) refuse fail-closed on production too, cmdline or
  inherited.
"""
import unittest

from tests.foundation.test_pixel_w304_target_wrapper_triad import (
    LinkedHarness,
)


class InitialStackForwardTriad(unittest.TestCase):
    def harness(self):
        h = LinkedHarness(())
        self.addCleanup(h.cleanup)
        return h

    # --- regression: the exact live-failure brackets ---

    def test_regression_stack002_k32m_k4m(self):
        h = self.harness()
        rc, err, seen, _ = h.run_main(
            ["+RTS", "-K32m", "-k4m", "-RTS"], h.prod_env)
        self.assertEqual(rc, "exec", err)
        self.assertEqual(h.rts_props(seen),
                         ["-Dghcjvm.rts.stackLimit=4194304"])
        self.assertEqual(h.after_jar(seen), ["+RTS", "-k4m", "-RTS"])

    def test_regression_t5993_k8(self):
        h = self.harness()
        rc, err, seen, _ = h.run_main(
            ["+RTS", "-k8", "-RTS"], h.prod_env)
        self.assertEqual(rc, "exec", err)
        self.assertEqual(h.rts_props(seen), [])
        self.assertEqual(h.after_jar(seen), ["+RTS", "-k8", "-RTS"])

    # --- positive: shapes, ordering, inherited lane ---

    def test_positive_ki_and_units_forward_in_token_order(self):
        h = self.harness()
        rc, err, seen, _ = h.run_main(
            ["arg", "+RTS", "-ki2m", "-k8", "-RTS", "tail"], h.prod_env)
        self.assertEqual(rc, "exec", err)
        self.assertEqual(h.after_jar(seen),
                         ["arg", "+RTS", "-ki2m", "-RTS",
                          "+RTS", "-k8", "-RTS", "tail"])

    def test_positive_eof_bracket_is_closed_for_jarmain(self):
        h = self.harness()
        rc, err, seen, _ = h.run_main(["+RTS", "-k8"], h.prod_env)
        self.assertEqual(rc, "exec", err)
        self.assertEqual(h.after_jar(seen), ["+RTS", "-k8", "-RTS"])

    def test_positive_dashdash_rts_stays_terminal(self):
        # The forwarded bracket closes before the retained --RTS, so
        # the later literal +RTS -k stays a program argument and can
        # never reopen RTS parsing inside JarMain.
        h = self.harness()
        rc, err, seen, _ = h.run_main(
            ["+RTS", "-k8", "--RTS", "+RTS", "-k4m"], h.prod_env)
        self.assertEqual(rc, "exec", err)
        self.assertEqual(h.after_jar(seen),
                         ["+RTS", "-k8", "-RTS", "--RTS", "+RTS", "-k4m"])

    def test_positive_markers_after_dashdash_untouched(self):
        h = self.harness()
        args = ["--", "+RTS", "-k8", "-RTS"]
        rc, err, seen, _ = h.run_main(args, h.prod_env)
        self.assertEqual(rc, "exec", err)
        self.assertEqual(h.rts_props(seen), [])
        self.assertEqual(h.after_jar(seen), args)

    def test_positive_ghcrts_rides_inherited_env_lane(self):
        # Wrapper emits no property and strips nothing: GHCRTS reaches
        # JarMain in the child env, where it is parsed before argv,
        # so a command-line -k still overrides an inherited one.
        h = self.harness()
        rc, err, seen, _ = h.run_main([], {**h.prod_env, "GHCRTS": "-k8"})
        self.assertEqual(rc, "exec", err)
        self.assertEqual(h.rts_props(seen), [])
        self.assertEqual(h.after_jar(seen), [])
        self.assertEqual(seen["env"]["GHCRTS"], "-k8")
        rc, err, seen, _ = h.run_main(
            ["+RTS", "-k4m", "-RTS"], {**h.prod_env, "GHCRTS": "-k8"})
        self.assertEqual(rc, "exec", err)
        self.assertEqual(seen["env"]["GHCRTS"], "-k8")
        self.assertEqual(h.after_jar(seen), ["+RTS", "-k4m", "-RTS"])

    def test_positive_k0_forwarding_preserved_alongside_k(self):
        h = self.harness()
        rc, err, seen, _ = h.run_main(
            ["+RTS", "-K0", "-k8", "-RTS"], h.prod_env)
        self.assertEqual(rc, "exec", err)
        self.assertEqual(h.rts_props(seen), ["-Dghcjvm.rts.stackLimit="])
        self.assertEqual(h.after_jar(seen),
                         ["+RTS", "-K0", "-RTS", "+RTS", "-k8", "-RTS"])

    # --- negative: legacy refusal and malformed shapes ---

    def test_negative_legacy_route_refuses_k_family(self):
        h = self.harness()
        for env, args in (
                (h.legacy_env, ["+RTS", "-k8", "-RTS"]),
                (h.legacy_env, ["+RTS", "-ki8", "-RTS"]),
                ({**h.legacy_env, "GHCRTS": "-k8"}, [])):
            with self.subTest(args=args, ghcrts=env.get("GHCRTS")):
                rc, err, seen, _ = h.run_main(args, env)
                self.assertEqual(rc, 2, err)
                self.assertEqual(seen, {})

    def test_negative_malformed_cmdline_refused_on_production(self):
        h = self.harness()
        for tok in ("-k", "-ki", "-kc8k", "-kb8k", "-kfoo", "-k8x",
                    "-k-1", "-k1.5m", "-k8t", "-ki-1"):
            with self.subTest(tok=tok):
                rc, err, seen, _ = h.run_main(
                    ["+RTS", tok, "-RTS"], h.prod_env)
                self.assertEqual(rc, 2, err)
                self.assertEqual(seen, {})

    def test_negative_malformed_ghcrts_refused_on_production(self):
        h = self.harness()
        for ghcrts in ("-kc8k", "-kfoo", "-k"):
            with self.subTest(ghcrts=ghcrts):
                rc, err, seen, _ = h.run_main(
                    [], {**h.prod_env, "GHCRTS": ghcrts})
                self.assertEqual(rc, 2, err)
                self.assertEqual(seen, {})


if __name__ == "__main__":
    unittest.main()
