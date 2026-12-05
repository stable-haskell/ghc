// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.plan.PlanCollection;
import ghcjvm.compiler.plan.PlanDecode;
import ghcjvm.compiler.plan.PlanRefused;
import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.LinkOption;
import java.nio.file.NoSuchFileException;
import java.nio.file.Path;
import java.nio.file.attribute.BasicFileAttributes;
import java.util.ArrayList;
import java.util.List;

/**
 * The additive two-method sidecar boundary. Collection parsing validates the
 * transport; the unchanged per-member bridge binds each plan to the original
 * document. Final method resolution and complete consumption belong to Codegen.
 * No JSTG body lowering or instruction selection occurs here.
 */
public final class PlanCollectionBridge {
  public static final String PLAN_PATH = "META-INF/ghcjvm/method-plan-collection.json";
  public static final String RECEIPT_PATH = "META-INF/ghcjvm/method-plan-collection-receipt.json";

  public record Selected(PlanCollection.Pair collection, List<PlanBridge.Selected> members) {
    public Selected {
      members = List.copyOf(members);
      if (members.size() != 2) {
        throw new IllegalArgumentException("a collection must select exactly two members");
      }
    }
  }

  private PlanCollectionBridge() {}

    /*
   * Note [B3 bridge admission allocation]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The sidecar suffixes are static constants, and the per-member
   * projection proof scans the document bindings once into an
   * identity-count index instead of re-walking every binding per member
   * (linear, not quadratic in members times binders). Refusal identities
   * are unchanged; only the counting moved.
   */

  /*
   * Note [B3 Compiler Support Perf]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * Hot-path allocation discipline for the compiler support lane
   * (FrameBridge / PlanBridge / PlanCollectionBridge / Primops /
   * LocalFunctions / Wave9Region / Main driver helpers /
   * SourceDriver / SelfHostedBootstrapDriver / RefusalHistogram):
   * the index and member lists below are pre-sized (two members,
   * one entry per binding) so the valid path grows no buffer, and
   * the member scan stays an indexed loop. Refusal identities,
   * messages, and verdicts are unchanged.
   */
  private static final String JSTG_SUFFIX = ".jstg.json";
  private static final String PLANS_SUFFIX = ".plans.json";

  /** Identity key shared by the index build and the per-member lookup. */
  private static String identityKey(String unit, String module, String name, String ns) {
    return unit + "\0" + module + "\0" + name + "\0" + ns;
  }

  public static Path sidecarFor(Path doc) {
    String name = String.valueOf(doc.getFileName());
    String side = name.endsWith(JSTG_SUFFIX)
        ? name.substring(0, name.length() - JSTG_SUFFIX.length()) + PLANS_SUFFIX
        : name + PLANS_SUFFIX;
    Path parent = doc.toAbsolutePath().getParent();
    return parent == null ? Path.of(side) : parent.resolve(side);
  }

  /** Only confirmed absence returns null; every present failure refuses. */
  public static Selected select(Path doc, byte[] originalBytes) throws Codegen.Failure {
    Path side = sidecarFor(doc);
    try {
      BasicFileAttributes attrs = Files.readAttributes(
          side, BasicFileAttributes.class, LinkOption.NOFOLLOW_LINKS);
      if (!attrs.isRegularFile()) {
        throw failure(side, "not a regular file");
      }
      if (attrs.size() > PlanDecode.MAX_BYTES) {
        throw failure(side, "collection exceeds " + PlanDecode.MAX_BYTES + " bytes");
      }
    } catch (NoSuchFileException absent) {
      return null;
    } catch (IOException error) {
      throw failure(side, "unreadable (" + error.getMessage() + ")");
    }

    byte[] raw;
    try (var input = Files.newInputStream(side, LinkOption.NOFOLLOW_LINKS)) {
      // Bound the actual read even if the file grows after the attribute check.
      raw = input.readNBytes(PlanDecode.MAX_BYTES + 1);
      if (raw.length > PlanDecode.MAX_BYTES) {
        throw failure(side, "collection exceeds " + PlanDecode.MAX_BYTES + " bytes");
      }
    } catch (IOException error) {
      throw failure(side, "unreadable (" + error.getMessage() + ")");
    }
    requireSingleAbsent(doc);
    PlanCollection.Pair pair;
    try {
      pair = PlanCollection.decode(raw);
    } catch (PlanRefused refused) {
      throw failure(side, refused.getMessage());
    }
    Jstg.Doc document;
    try {
      document = Reader.read(originalBytes);
    } catch (ghcjvm.rts.Json.Refused refused) {
      throw failure(side, "document does not parse (" + refused.getMessage() + ")");
    }
    // B3: one linear index build serves every member lookup below.
    // B3 Compiler Support Perf: pre-sized to the binding count so the
    // valid path grows no buffer while counting.
    java.util.Map<String, Integer> projections =
        new java.util.HashMap<>(Math.max(16, document.bindings().size() * 2));
    for (Jstg.Item item : document.bindings()) {
      if (item instanceof Jstg.BindGroup group) {
        for (Jstg.Bind binding : group.binds()) {
          Jstg.Ident id = binding.binder().id();
          projections.merge(identityKey(id.unit(), id.module(), id.name(), id.ns()), 1, Integer::sum);
        }
      } else if (item instanceof Jstg.StringItem string) {
        Jstg.Ident id = string.binder().id();
        projections.merge(identityKey(id.unit(), id.module(), id.name(), id.ns()), 1, Integer::sum);
      }
    }
    List<PlanBridge.Selected> members = new ArrayList<>(pair.planBytes().size());
    for (byte[] member : pair.planBytes()) {
      PlanBridge.Selected selected = PlanBridge.validateBytes(side, member, originalBytes);
      String key = identityKey(
          selected.plan().worker().unit(),
          selected.plan().worker().module(),
          selected.plan().worker().name(),
          selected.plan().worker().ns());
      if (projections.getOrDefault(key, 0) != 1) {
        throw failure(side, "ambiguous projection across all top-level binders");
      }
      members.add(selected);
    }
    return new Selected(pair, members);
  }

  /** Fail closed on ANY single-sidecar object, including a dangling symlink. */
  static void requireSingleAbsent(Path doc) throws Codegen.Failure {
    Path single = PlanBridge.sidecarFor(doc);
    try {
      Files.readAttributes(single, BasicFileAttributes.class, LinkOption.NOFOLLOW_LINKS);
    } catch (NoSuchFileException absent) {
      return;
    } catch (IOException error) {
      throw failure(single, "cannot confirm single-sidecar absence (" + error.getMessage() + ")");
    }
    throw failure(single, "single and collection sidecars cannot coexist");
  }

  static PlanBridge.Selected memberFor(Selected selection, Jstg.Ident id) {
    if (selection != null) {
      // B3 Compiler Support Perf: indexed loop, no per-call iterator.
      List<PlanBridge.Selected> members = selection.members();
      for (int i = 0, n = members.size(); i < n; i++) {
        PlanBridge.Selected member = members.get(i);
        if (PlanBridge.matches(member, id)) {
          return member;
        }
      }
    }
    return null;
  }

  private static Codegen.Failure failure(Path side, String reason) {
    return new Codegen.Failure("method plan collection " + side + " refused: " + reason);
  }
}
