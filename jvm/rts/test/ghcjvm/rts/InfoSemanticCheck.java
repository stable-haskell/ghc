// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Focused pins for the additive constructor semantic-tags seam: exact
 * manifest strings retained, closure classification, defensive copies,
 * legacy unavailability (even when empty), length checks, and unchanged
 * lane geometry.
 */
public final class InfoSemanticCheck {
  private InfoSemanticCheck() {}

  public static void main(String[] args) {
    if (args.length != 0) {
      throw new IllegalArgumentException("usage: InfoSemanticCheck");
    }
    exactStrings();
    closureClasses();
    defensiveCopies();
    legacyUnavailable();
    lengthChecked();
    laneGeometry();
    System.out.println("infosemantic-cases 6");
  }

  private static void exactStrings() {
    byte[] lanes = {Abi.REP_REF, Abi.REP_REF, Abi.REP_REF, Abi.REP_REF, Abi.REP_WORD8, Abi.REP_INT};
    String[] tags = {"lifted", "unlifted", "boxed", "addr", "word8", "int"};
    Info info = Info.constructor("T.C", 3, lanes, tags);
    require(info.hasSemanticFieldReps(), "explicit overload must carry tags");
    for (int i = 0; i < tags.length; i++) {
      require(tags[i].equals(info.fieldSemanticRep(i)), "tag moved at " + i);
    }
  }

  private static void closureClasses() {
    byte[] lanes = {Abi.REP_REF, Abi.REP_REF, Abi.REP_REF, Abi.REP_REF, Abi.REP_WORD8};
    String[] tags = {"lifted", "unlifted", "boxed", "addr", "word8"};
    Info info = Info.constructor("T.C", 1, lanes, tags);
    require(info.fieldIsClosure(0) && info.fieldIsClosure(1) && info.fieldIsClosure(2),
        "lifted/unlifted/boxed must be closures");
    require(!info.fieldIsClosure(3) && !info.fieldIsClosure(4),
        "addr/numeric must not be closures");
  }

  private static void defensiveCopies() {
    byte[] lanes = {Abi.REP_REF};
    String[] tags = {"lifted"};
    Info info = Info.constructor("T.C", 1, lanes, tags);
    lanes[0] = Abi.REP_WORD8;
    tags[0] = "addr";
    require(info.fieldRep(0) == Abi.REP_REF, "lane array not copied");
    require("lifted".equals(info.fieldSemanticRep(0)), "tag array not copied");
    require(info.fieldIsClosure(0), "copied tag misclassified");
  }

  private static void legacyUnavailable() {
    Info nonempty = Info.constructor("T.Old", 2, new byte[] {Abi.REP_REF});
    require(!nonempty.hasSemanticFieldReps(), "legacy nonempty must lack tags");
    refuseSemantic(nonempty, "legacy nonempty");
    Info empty = Info.constructor("T.Nil", 1, new byte[0]);
    require(!empty.hasSemanticFieldReps(), "legacy must lack tags even when empty");
    refuseSemantic(empty, "legacy empty");
  }

  private static void refuseSemantic(Info info, String what) {
    try {
      info.fieldSemanticRep(0);
      throw new AssertionError(what + " fieldSemanticRep admitted");
    } catch (IllegalStateException expected) {
      // Required refusal.
    }
    try {
      info.fieldIsClosure(0);
      throw new AssertionError(what + " fieldIsClosure admitted");
    } catch (IllegalStateException expected) {
      // Required refusal.
    }
  }

  private static void lengthChecked() {
    try {
      Info.constructor("T.Bad", 1, new byte[] {Abi.REP_REF}, new String[] {"lifted", "addr"});
      throw new AssertionError("mismatched tags admitted");
    } catch (IllegalArgumentException expected) {
      // Required refusal.
    }
    Info empty = Info.constructor("T.Nil", 1, new byte[0], new String[0]);
    require(empty.hasSemanticFieldReps(), "explicit empty overload must carry (empty) tags");
    require(empty.fieldCount() == 0, "empty field count moved");
  }

  private static void laneGeometry() {
    byte[] lanes = {Abi.REP_REF, Abi.REP_WORD8};
    Info tagged = Info.constructor("T.C", 5, lanes, new String[] {"boxed", "word8"});
    Info legacy = Info.constructor("T.C", 5, new byte[] {Abi.REP_REF, Abi.REP_WORD8});
    require(tagged.fieldCount() == 2 && legacy.fieldCount() == 2, "field count moved");
    require(tagged.fieldRep(0) == legacy.fieldRep(0)
        && tagged.fieldRep(1) == legacy.fieldRep(1), "lane bytes moved");
    require(tagged.tag == 5 && "T.C".equals(tagged.name), "tag/name moved");
  }

  private static void require(boolean condition, String message) {
    if (!condition) {
      throw new AssertionError("InfoSemanticCheck: " + message);
    }
  }
}
