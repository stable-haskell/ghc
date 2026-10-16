// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/** Direct helper identity checks; does not qualify tracing or continuations. */
public final class PromptTagCheck {
  private PromptTagCheck() {}

  private static void require(boolean condition, String message) {
    if (!condition) {
      throw new AssertionError(message);
    }
  }

  public static void main(String[] args) {
    if (args.length != 0) {
      throw new IllegalArgumentException("usage: PromptTagCheck");
    }
    PromptTag[] retained = new PromptTag[128];
    for (int i = 0; i < retained.length; i++) {
      PromptTag tag = PromptTag.fresh();
      require(tag != null && tag.getClass() == PromptTag.class, "exact non-null tag brand");
      PromptTag alias = tag;
      require(alias == tag, "alias preserves identity");
      for (int j = 0; j < i; j++) {
        require(tag != retained[j] && retained[j] != tag,
            "fresh allocation reused identity at " + i + "/" + j);
      }
      retained[i] = tag;
    }
    require(retained[0] == retained[0] && retained[1] == retained[1], "self identity");
    require(retained[0] != retained[1] && retained[1] != retained[0], "two fresh identities");
    System.out.println("PromptTagCheck PASS 128 retained distinct tags");
  }
}
