// SPDX-License-Identifier: Apache-2.0
// NOFIB_INNER_NS stderr-marker timing agent for scripts/run_nofib.py.
//
// A zero-dependency ``Premain-Class`` javaagent: ``premain`` stamps
// ``System.nanoTime()`` in-process (after JVM bootstrap, before program
// main), and a shutdown hook prints the elapsed nanoseconds to stderr as
// ``NOFIB_INNER_NS=<u64>`` when the JVM exits normally. Program stdout is
// never touched, so the byte-identical stdout oracle is unaffected; runs
// that time out or are killed run no hook and degrade to the external
// wall-clock fallback (``inner_ms`` None).
//
// The agent performs no retransformation and registers no
// ``ClassFileTransformer``: it only reads the clock and writes one stderr
// line, so a mapped Leyden ``-XX:AOTCache`` stays valid.
public class NofibInnerTimer {
    private static volatile long startNs = 0L;

    public static void premain(String args, java.lang.instrument.Instrumentation inst) {
        // `inst` is intentionally unused: no transformation is requested.
        startNs = System.nanoTime();
        Runtime.getRuntime().addShutdownHook(new Thread(() -> {
            long elapsedNs = System.nanoTime() - startNs;
            // stderr only: stdout stays byte-identical for the oracle.
            System.err.println("NOFIB_INNER_NS=" + elapsedNs);
            System.err.flush();
        }));
    }
}
