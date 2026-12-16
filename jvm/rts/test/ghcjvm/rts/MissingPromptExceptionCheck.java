// SPDX-License-Identifier: Apache-2.0
// Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
package ghcjvm.rts;

/** Regression for cont_missing_prompt_err through the compiled catch boundary. */
public final class MissingPromptExceptionCheck {
  private MissingPromptExceptionCheck() {}

  private static final String KEY =
      "GHC.Internal.Control.Exception.Base.{\"entity\":\"binding\",\"module\":\"GHC.Internal.Control.Exception.Base\",\"name\":\"noMatchingContinuationPrompt\",\"ns\":\"v\",\"unit\":\"ghc-internal\"}";

  private static void require(boolean condition, String message) {
    if (!condition) {
      throw new AssertionError(message);
    }
  }

  private static final class Handler extends Code {
    final Info entry = Info.blockWithFormal(this, 0, Abi.FUNCTION, "handler", 0, 1, 2, 0, 0);
    @Override public int run(int label, Fiber f) {
      throw new AssertionError("unmatched handler ran");
    }
    @Override public Info info(int label) {
      return entry;
    }
  }

  private static Con missing() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 128, true);
    f.pushInfo(Stop.frame(0, 1));
    int rc = PromptTagOps.control0(f, PromptTag.fresh(), new Handler().entry);
    require(rc == Abi.RAISE && f.faultMessage() == null && f.raised != null,
        "missing prompt did not raise");
    require("user".equals(f.raised.tag()), "wrong exception kind");
    return (Con) f.raised.payload();
  }

  public static void main(String[] args) {
    CafRegistry.resetForTests();
    try {
      Con marker = missing();
      require(CatchFrame.resolveRtsExceptionCaf(marker) == null,
          "standalone session invented a Haskell exception");
      Object cell = new Object();
      CafRegistry.register(KEY, cell);
      require(CatchFrame.resolveRtsExceptionCaf(marker) == cell,
          "compiled catch would unwrap the zero-field prompt marker as SomeException");
      require(CatchFrame.resolveRtsExceptionCaf(missing()) == cell,
          "repeated raise lost the registered cell");
      require(CatchFrame.resolveRtsExceptionCaf(new Con.C0(marker.info)) == null,
          "a copy of the info table claimed the exception");
      require(CatchFrame.resolveRtsExceptionCaf(RtsExceptions.nonTermination()) == null,
          "unrelated marker resolved to the prompt exception");
      CafRegistry.resetForTests();
      require(CatchFrame.resolveRtsExceptionCaf(marker) == null,
          "stale exception leaked across sessions");
    } finally {
      CafRegistry.resetForTests();
    }
    System.out.println("MissingPromptExceptionCheck passed");
  }
}
