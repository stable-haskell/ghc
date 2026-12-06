// SPDX-License-Identifier: Apache-2.0
// Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
package ghcjvm.compiler.finished;

import java.util.ArrayList;
import java.util.HashMap;
import java.util.HashSet;
import java.util.List;
import java.util.LinkedHashMap;
import java.util.Map;
import java.util.Set;

/** Joins typed local-function rows to the source-produced module Info inventory. */
final class LocalFunctionFinishedChecks {
  private LocalFunctionFinishedChecks() {}

  static Set<Integer> validate(List<FinishedModuleReplay.FinishedMethod> methods,
      List<LocalFunctionInfoContext> contexts, List<LexicalInfoContext> lexicalInfos) {
    if (contexts.isEmpty()) return Set.of();
    Set<Integer> allIndices = new HashSet<>(methods.size() * 2 + 1);
    for (FinishedModuleReplay.FinishedMethod method : methods) {
      for (FinishedModuleReplay.MethodInfo info : method.infos()) {
        if (!allIndices.add(info.index())) throw refused("module Info indices are duplicated");
      }
    }

    Map<FinishedModuleReplay.Binding, Integer> publicEntries = publicEntries(methods, contexts, lexicalInfos);
    Set<Integer> labels = new HashSet<>(contexts.size() * 2 + 1);
    Set<OwnerLocal> localIds = new HashSet<>(contexts.size() * 2 + 1);
    Set<OwnerPath> paths = new HashSet<>(contexts.size() * 2 + 1);
    int previousOwnerLabel = -1;
    int previousLocalLabel = -1;
    for (LocalFunctionInfoContext context : contexts) {
      if (!labels.add(context.label()) || !localIds.add(new OwnerLocal(context.owner(), context.id()))
          || !paths.add(new OwnerPath(context.owner(), context.path()))) {
        throw refused("local Function rows repeat a label, source identity, or source path");
      }
      Integer ownerLabel = publicEntries.get(context.owner());
      if (ownerLabel == null || ownerLabel < previousOwnerLabel
          || ownerLabel == previousOwnerLabel && context.label() <= previousLocalLabel) {
        throw refused("local Function rows are not in public-owner and source-label order");
      }
      if (ownerLabel != previousOwnerLabel) previousLocalLabel = -1;
      previousOwnerLabel = ownerLabel;
      previousLocalLabel = context.label();
    }
    Map<FinishedModuleReplay.Binding, List<LocalFunctionInfoContext>> byOwner =
        new LinkedHashMap<>(contexts.size() * 2 + 1);
    for (LocalFunctionInfoContext context : contexts) {
      byOwner.computeIfAbsent(context.owner(), ignored -> new ArrayList<>(4)).add(context);
    }
    if (byOwner.values().stream().anyMatch(rows -> rows.size() > 256)) {
      throw refused("local Function owner exceeds 256 source rows");
    }
    Set<Integer> positions = new HashSet<>(contexts.size() * 2 + 1);
    for (Map.Entry<FinishedModuleReplay.Binding, List<LocalFunctionInfoContext>> entry : byOwner.entrySet()) {
      int base = publicEntries.get(entry.getKey());
      for (LexicalInfoContext lexical : lexicalInfos) {
        if (lexical.functionId() == null && lexical.owner().equals(entry.getKey())) {
          base = Math.max(base, lexical.label());
        }
      }
      List<LocalFunctionInfoContext> rows = entry.getValue();
      for (int i = 0; i < rows.size(); i++) {
        LocalFunctionInfoContext context = rows.get(i);
        if (context.isParkedPrivate()) {
          // A parked private sat action sits after its owner's
          // suspension resumes, not dense after the entry: the label
          // must clear the entry while findMethod below pins the
          // exact method and Info.
          if (context.infoIndex() != context.label() || context.label() <= base) {
            throw refused("parked private Function label/index is not after its entry");
          }
        } else if (context.label() != base + i + 1 || context.infoIndex() != context.label()) {
          throw refused("local Function Info labels are not dense after the owner's lexical Info range");
        }
        if (!allIndices.contains(context.infoIndex())) {
          throw refused("local Function Info index is absent from the module methods");
        }
        int position = findMethod(methods, context);
        if (!positions.add(position)) throw refused("local Function Info method is claimed more than once");
      }
    }
    checkLexicalAnchors(byOwner, lexicalInfos);
    return Set.copyOf(positions);
  }

  private static Map<FinishedModuleReplay.Binding, Integer> publicEntries(
      List<FinishedModuleReplay.FinishedMethod> methods,
      List<LocalFunctionInfoContext> contexts,
      List<LexicalInfoContext> lexicalInfos) {
    Map<FinishedModuleReplay.Binding, Set<Integer>> nonpublic =
        new HashMap<>(contexts.size() + lexicalInfos.size() * 2 + 1);
    for (LocalFunctionInfoContext context : contexts) {
      nonpublic.computeIfAbsent(context.owner(), ignored -> new HashSet<>(4)).add(context.label());
    }
    for (LexicalInfoContext context : lexicalInfos) {
      nonpublic.computeIfAbsent(context.owner(), ignored -> new HashSet<>(4)).add(context.label());
    }
    // Note [Single-pass method index]: the old per-owner scan filtered
    // the whole method list for every owner. One owner-to-infos index
    // below serves all owners in the same candidate order; the
    // one-candidate gate is unchanged.
    Map<FinishedModuleReplay.Binding, List<FinishedModuleReplay.MethodInfo>> infosByOwner =
        new LinkedHashMap<>(methods.size() * 2 + 1);
    for (FinishedModuleReplay.FinishedMethod method : methods) {
      infosByOwner.computeIfAbsent(method.binding(), ignored -> new ArrayList<>(2))
          .addAll(method.infos());
    }
    Map<FinishedModuleReplay.Binding, Integer> entries =
        new HashMap<>(nonpublic.size() * 2 + 1);
    for (FinishedModuleReplay.Binding owner : nonpublic.keySet()) {
      // The owning public binding is unique, but its profile is the actual
      // source carrier: cgrun008-style lexical owners are a public THUNK0
      // entry, not a FUNCTION. Local rows themselves stay FUNCTION.
      List<FinishedModuleReplay.MethodInfo> candidates = infosByOwner
          .getOrDefault(owner, List.of()).stream()
          .filter(info -> !nonpublic.get(owner).contains(info.index()))
          .filter(info -> info.kind() == FinishedModuleReplay.InfoKind.FUNCTION
              || (info.kind() == FinishedModuleReplay.InfoKind.THUNK && info.formalArity() == 0))
          .toList();
      if (candidates.size() != 1) {
        throw refused("local Function owner needs exactly one public FUNCTION or THUNK0 entry Info");
      }
      entries.put(owner, candidates.getFirst().index());
    }
    return Map.copyOf(entries);
  }

  private static int findMethod(List<FinishedModuleReplay.FinishedMethod> methods,
      LocalFunctionInfoContext context) {
    int found = -1;
    for (int i = 0; i < methods.size(); i++) {
      FinishedModuleReplay.FinishedMethod method = methods.get(i);
      if (!method.binding().equals(context.owner()) || !method.name().equals("b" + context.label())
          || method.infos().size() != 1) continue;
      FinishedModuleReplay.MethodInfo info = method.infos().getFirst();
      if (info.index() != context.infoIndex() || !info.name().equals("b" + context.label())) continue;
      if (info.kind() != FinishedModuleReplay.InfoKind.FUNCTION
          || info.formalArity() != context.formalArity()
          || info.incomingW() != context.incomingW() || info.incomingR() != context.incomingR()
          || info.savedW() != 0 || info.savedR() != 0 || info.captureWordsFullWidth()) {
        throw refused("local Function method Info disagrees with its source formals and capture banks");
      }
      if (found >= 0) throw refused("local Function method is ambiguous");
      found = i;
    }
    if (found < 0) throw refused("local Function method binding/label/Info is missing");
    return found;
  }

  /**
   * Every lexical function_id must name a same-owner local function, and an
   * anchored resume must resolve to a same-anchor thunk or its function entry.
   */
  private static void checkLexicalAnchors(
      Map<FinishedModuleReplay.Binding, List<LocalFunctionInfoContext>> byOwner,
      List<LexicalInfoContext> lexicalInfos) {
    for (LexicalInfoContext lexical : lexicalInfos) {
      if (lexical.functionId() == null) continue;
      List<LocalFunctionInfoContext> rows = byOwner.get(lexical.owner());
      LocalFunctionInfoContext anchor = null;
      if (rows != null) {
        for (LocalFunctionInfoContext row : rows) {
          if (row.id().equals(lexical.functionId())) anchor = row;
        }
      }
      if (anchor == null) {
        throw refused("lexical function_id is outside the owner's local functions");
      }
      if (lexical.role() instanceof LexicalInfoContext.Resume resume) {
        boolean resolved = resume.entryLabel() == anchor.label();
        for (LexicalInfoContext candidate : lexicalInfos) {
          if (candidate.role() instanceof LexicalInfoContext.Thunk
              && candidate.owner().equals(lexical.owner())
              && candidate.functionId() != null
              && candidate.functionId().equals(lexical.functionId())
              && candidate.path().size() < lexical.path().size()
              && lexical.path().subList(0, candidate.path().size() + 1)
                  .equals(appendZero(candidate.path()))
              && candidate.label() == resume.entryLabel()) {
            resolved = true;
          }
        }
        if (!resolved) {
          throw refused(
              "anchored lexical resume does not name its function body or entry thunk");
        }
      }
    }
  }

  private static List<Integer> appendZero(List<Integer> path) {
    List<Integer> out = new ArrayList<>(path);
    out.add(0);
    return List.copyOf(out);
  }

  private static FinishedModuleReplay.FinishedRefused refused(String message) {
    return new FinishedModuleReplay.FinishedRefused(message);
  }

  private record OwnerLocal(FinishedModuleReplay.Binding owner, PrivateInfoContext.LocalKey local) {}
  private record OwnerPath(FinishedModuleReplay.Binding owner, List<LocalFunctionInfoContext.PathStep> path) {}
}
