// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;

/**
 * Pragma-leveled cotune contract (see Note [Pragma-leveled modules opt
 * out of additive frontend tuning] in {@link SourceDriver}): a
 * module-level explicit {@code -O} pragma withholds the additive
 * co-tuning passes unless the operator explicitly opts in or out.
 *
 * <p>Exits nonzero on any failure.
 */
public final class PragmaLevelCotuneCheck {
  private PragmaLevelCotuneCheck() {}

  static final List<String> FAILURES = new ArrayList<>();

  static void check(String name, boolean ok, String detail) {
    if (ok) {
      System.out.println("ok pragma-cotune: " + name);
    } else {
      System.out.println("FAIL pragma-cotune: " + name + " :: " + detail);
      FAILURES.add(name);
    }
  }

  /** Callable from a harness; returns failure count. */
  public static int run() throws Exception {
    FAILURES.clear();
    partResolver(envMode());
    partScanner();
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n;
    try {
      n = run();
    } catch (Throwable t) {
      check("check runs", false, String.valueOf(t));
      n = FAILURES.size();
    }
    if (n != 0) {
      System.out.println("PragmaLevelCotuneCheck: " + n + " failures: " + FAILURES);
      System.exit(1);
    }
    System.out.println("PragmaLevelCotuneCheck: all checks passed");
  }

  /** Ambient operator override mode: -1 unset, 0 disable, 1 enable. */
  private static int envMode() {
    String env = System.getenv(SourceDriver.FRONTEND_COTUNE_ENV);
    if ("1".equals(env)) {
      return 1;
    }
    if ("0".equals(env)) {
      return 0;
    }
    return -1;
  }

  private static void partResolver(int mode) {
    // Explicit operator choice always wins, in every ambient mode.
    check("explicit-true-wins",
        SourceDriver.resolveFrontendCotune(Boolean.TRUE, "-O0", true)
        && SourceDriver.resolveFrontendCotune(Boolean.TRUE, "-O2", false),
        "explicit --frontend-cotune must force tuning on");
    check("explicit-false-wins",
        !SourceDriver.resolveFrontendCotune(Boolean.FALSE, "-O1", false)
        && !SourceDriver.resolveFrontendCotune(Boolean.FALSE, "-O2", true),
        "explicit --no-frontend-cotune must force tuning off");
    if (mode == 1) {
      check("env-enable-wins-over-pragma",
          SourceDriver.resolveFrontendCotune(null, "-O0", true)
          && SourceDriver.resolveFrontendCotune(null, "-O1", true),
          "env =1 must enable tuning even for pragma-leveled modules");
      check("env-enable-wins-over-level",
          SourceDriver.resolveFrontendCotune(null, "-O0", false),
          "env =1 must enable tuning even at -O0");
      return;
    }
    if (mode == 0) {
      check("env-disable-wins-over-nopragma",
          !SourceDriver.resolveFrontendCotune(null, "-O1", false)
          && !SourceDriver.resolveFrontendCotune(null, "-O2", false),
          "env =0 must disable tuning even without a pragma");
      check("env-disable-keeps-pragma-off",
          !SourceDriver.resolveFrontendCotune(null, "-O1", true),
          "env =0 must keep pragma-leveled modules untuned");
      return;
    }
    // No operator override: the pragma settles the default.
    check("pragma-withholds-at-O1",
        !SourceDriver.resolveFrontendCotune(null, "-O1", true),
        "pragma-leveled module must skip tuning at -O1");
    check("pragma-withholds-at-O2",
        !SourceDriver.resolveFrontendCotune(null, "-O2", true),
        "pragma-leveled module must skip tuning at -O2");
    check("pragma-withholds-at-O0",
        !SourceDriver.resolveFrontendCotune(null, "-O0", true),
        "pragma-leveled module must skip tuning at -O0");
    check("default-on-at-O1-without-pragma",
        SourceDriver.resolveFrontendCotune(null, "-O1", false),
        "unpragmaed -O1 keeps the co-tuned default");
    check("default-on-at-O2-without-pragma",
        SourceDriver.resolveFrontendCotune(null, "-O2", false),
        "unpragmaed -O2 keeps the co-tuned default");
    check("default-off-at-O0-without-pragma",
        !SourceDriver.resolveFrontendCotune(null, "-O0", false),
        "unpragmaed -O0 keeps the plain default");
    check("legacy-overload-is-pragma-free",
        SourceDriver.resolveFrontendCotune(null, "-O1")
        && !SourceDriver.resolveFrontendCotune(null, "-O0"),
        "two-arg overload must preserve the pre-pragma default");
  }

  private static void partScanner() throws Exception {
    Path work = Files.createTempDirectory("pragma-cotune");
    try {
      check("level-O0", scan(work, "{-# OPTIONS_GHC -O0 #-}\nmodule M where\n"), "-O0");
      check("level-Onot", scan(work, "{-# OPTIONS_GHC -Onot #-}\nmodule M where\n"), "-Onot");
      check("level-O", scan(work, "module M where\n{-# OPTIONS_GHC -O #-}\n"), "bare -O");
      check("level-O1", scan(work, "{-# OPTIONS_GHC -O1 -fno-cse #-}\n"), "-O1 among flags");
      check("level-O2", scan(work, "{-# OPTIONS_GHC -ddump-simpl -O2 #-}\n"), "-O2 among flags");
      check("level-O9-digits", scan(work, "{-# OPTIONS_GHC -O9 #-}\n"), "-O9 digits");
      check("level-indented", scan(work, "   {-# OPTIONS_GHC -O0 #-}\n"), "indented");
      check("level-tabbed", scan(work, "{-#\tOPTIONS_GHC\t-O2\t#-}\n"), "tabs");
      check("level-trailing-comment",
          scan(work, "{-# OPTIONS_GHC -O2 #-} -- keep fast\n"), "trailing --");
      check("level-after-code",
          scan(work, "module M where\nf = 1\n{-# OPTIONS_GHC -O1 #-}\n"), "late pragma");
      check("multi-file-hit",
          scanMulti(work, "module A where\n", "{-# OPTIONS_GHC -O0 #-}\n"),
          "second file carries the level");
      check("no-pragma", !scan(work, "module M where\nf = 1\n"), "plain module");
      check("language-only", !scan(work, "{-# LANGUAGE OverloadedStrings #-}\n"), "LANGUAGE");
      check("dump-only",
          !scan(work, "{-# OPTIONS_GHC -ddump-simpl -dsuppress-all #-}\n"), "-d only");
      check("f-only",
          !scan(work, "{-# OPTIONS_GHC -fno-worker-wrapper #-}\n"), "-f only");
      check("lowercase-o", !scan(work, "{-# OPTIONS_GHC -o #-}\n"), "-o is output");
      check("Ofoo", !scan(work, "{-# OPTIONS_GHC -Ofoo #-}\n"), "-Ofoo");
      check("Optics", !scan(work, "{-# OPTIONS_GHC -Optics #-}\n"), "-Optics");
      check("lowercase-keyword",
          !scan(work, "{-# options_ghc -O2 #-}\n"), "keyword case");
      check("keyword-suffix",
          !scan(work, "{-# OPTIONS_GHC_EXTRA -O2 #-}\n"), "keyword suffix");
      check("no-space-after-keyword",
          !scan(work, "{-# OPTIONS_GHC-O2 #-}\n"), "missing space");
      check("unterminated", !scan(work, "{-# OPTIONS_GHC -O2\n"), "no closer");
      check("line-commented",
          !scan(work, "-- {-# OPTIONS_GHC -O2 #-}\n"), "-- comment");
      check("line-commented-trailing",
          !scan(work, "module M where -- {-# OPTIONS_GHC -O2 #-}\n"), "trailing doc");
      check("block-commented-single",
          !scan(work, "{- {-# OPTIONS_GHC -O2 #-} -}\n"), "{- -} single line");
      check("block-hidden-multiline",
          !scan(work, "{-\n{-# OPTIONS_GHC -O2 #-}\n-}\nmodule M where\n"),
          "pragma inside {- -}");
      check("block-closed-then-pragma",
          scan(work, "{- doc -}\n{-# OPTIONS_GHC -O1 #-}\n"), "pragma after block");
      check("nested-blocks-hide",
          !scan(work, "{- outer {- inner -} {-# OPTIONS_GHC -O2 #-} -}\n"), "nesting");
      check("multiline-pragma-ignored",
          !scan(work, "{-# OPTIONS_GHC\n-O2 #-}\n"), "multiline bound");
      check("empty-file", !scan(work, ""), "empty");
      check("unterminated-block-keeps-default",
          !scan(work, "{- doc\n{-# OPTIONS_GHC -O2 #-}\n"), "unclosed block");
    } finally {
      deleteRecursively(work);
    }
    check("missing-file", !SourceDriver.hasExplicitOptLevelPragma(
        List.of(Path.of("/nonexistent/pragma-cotune/M.hs"))), "missing");
    check("null-list", !SourceDriver.hasExplicitOptLevelPragma(null), "null");
    List<Path> withNull = new ArrayList<>();
    withNull.add(null);
    check("null-entry", !SourceDriver.hasExplicitOptLevelPragma(withNull), "null entry");
    check("empty-list", !SourceDriver.hasExplicitOptLevelPragma(List.of()), "empty");
  }

  private static boolean scan(Path work, String content) throws Exception {
    Path file = Files.createTempFile(work, "Mod", ".hs");
    Files.writeString(file, content, StandardCharsets.UTF_8);
    return SourceDriver.hasExplicitOptLevelPragma(List.of(file));
  }

  private static boolean scanMulti(Path work, String first, String second) throws Exception {
    Path a = Files.createTempFile(work, "A", ".hs");
    Path b = Files.createTempFile(work, "B", ".hs");
    Files.writeString(a, first, StandardCharsets.UTF_8);
    Files.writeString(b, second, StandardCharsets.UTF_8);
    return SourceDriver.hasExplicitOptLevelPragma(List.of(a, b));
  }

  private static void deleteRecursively(Path root) throws Exception {
    if (Files.isDirectory(root)) {
      try (var stream = Files.list(root)) {
        for (Path child : stream.toList()) {
          deleteRecursively(child);
        }
      }
    }
    Files.deleteIfExists(root);
  }
}
