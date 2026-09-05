// SPDX-License-Identifier: Apache-2.0
// Copyright (c) Moritz Angermann <moritz@zw3rk.com>, zw3rk pte. ltd.
package jvmghc.spike.stack;

import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.regex.Matcher;
import java.util.regex.Pattern;

/**
 * Frozen thresholds. These are NOT chosen by the spike: they are read out of
 * the governor-owned {@code oracle/0001/contract.json} at startup and compared
 * against the values pinned in
 * {@code docs/testing/GOAL-0001-EXPERIMENT-CONTRACT.md}. Any mismatch aborts
 * the run rather than letting the spike calibrate itself.
 */
public final class Thresholds {
    private Thresholds() {}

    /** Pinned in the frozen experiment contract. Never derived, never tuned. */
    public static final int DIRECT_CALL_FUEL = 64;
    public static final int JAVA_ACCEL_MAX_FRAMES = 256;
    public static final int HASKELL_LOGICAL_STACK_LIMIT = 10000;

    public static Path repoRoot() {
        Path p = Path.of("").toAbsolutePath();
        while (p != null && !Files.isDirectory(p.resolve(".git")) && !Files.isRegularFile(p.resolve(".git"))) {
            p = p.getParent();
        }
        if (p == null) throw new IllegalStateException("repository root not found");
        return p;
    }

    private static int readInt(String json, String key) {
        Matcher m = Pattern.compile("\"" + Pattern.quote(key) + "\"\\s*:\\s*(-?\\d+)").matcher(json);
        if (!m.find()) throw new IllegalStateException("threshold not in contract.json: " + key);
        return Integer.parseInt(m.group(1));
    }

    /** Verify the pinned constants against the frozen contract; abort on drift. */
    public static String verifyAgainstContract() throws IOException {
        Path contract = repoRoot().resolve("oracle/0001/contract.json");
        String json = Files.readString(contract);
        int fuel = readInt(json, "direct_call_fuel");
        int frames = readInt(json, "java_accelerator_max_frames");
        int limit = readInt(json, "haskell_logical_stack_limit");
        if (fuel != DIRECT_CALL_FUEL || frames != JAVA_ACCEL_MAX_FRAMES
                || limit != HASKELL_LOGICAL_STACK_LIMIT) {
            throw new IllegalStateException(
                "frozen threshold drift: contract says fuel=" + fuel + " frames=" + frames
                + " limit=" + limit + " but the spike pins " + DIRECT_CALL_FUEL + "/"
                + JAVA_ACCEL_MAX_FRAMES + "/" + HASKELL_LOGICAL_STACK_LIMIT);
        }
        // Repo-RELATIVE in the artifact. 2026-09-05: this was the absolute path,
        // so running the spike from another checkout rewrote a tracked file and
        // the completion ritual could not bind it by SHA-256. This removes one
        // known cause of that variation and claims nothing further: the rest of
        // stack-cases.txt still varies with the host environment, which is what
        // HostEnv now measures and records.
        Path root = repoRoot();
        String where = contract.startsWith(root)
                ? root.relativize(contract).toString().replace(java.io.File.separatorChar, '/')
                : contract.toString();
        return "direct_call_fuel=" + fuel + " java_accelerator_max_frames=" + frames
             + " haskell_logical_stack_limit=" + limit + " (read from " + where + ")";
    }
}
