#!/bin/bash
# HELLO-VOID-APPLY cont-5 AC15 re-run: same method as the AC15 census note
# (164-set combine + Main merge + --link-only) plus the 203-set (with
# GHC.Internal.IO.Handle.Internals) to name the deeper next refusal.
# Read-only w.r.t. the worktree: all outputs under /tmp/ac15-void-c5-build.
set -u
JH=/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3
WT=/Users/angerman/Projects/zw3rk/jvm-ghc-wt-hello-void-apply
CP=$WT/.build/jvm/ghc-jvm-compiler.jar:$WT/.build/jvm/ghc-jvm-rts.jar
RTS=$WT/.build/jvm/ghc-jvm-rts.jar
OUT=/tmp/ac15-void-c5-build
MAINJSTG=/tmp/ac15-build/x0b-export/hello/Main.jstg.json
mkdir -p "$OUT"

run_set() {
  SETNAME=$1
  SETFILE=$2
  LOGC=$OUT/combine-$SETNAME.log
  LOGL=$OUT/link-$SETNAME.log
  {
    echo "=== TREE === $(git -C "$WT" rev-parse HEAD) ($(git -C "$WT" rev-parse --short HEAD))"
    echo "=== TREE-CLEAN === $(git -C "$WT" status --short | wc -l) dirty paths"
    echo "=== SET === $SETNAME ($(grep -c '' "$SETFILE") docs, census corpus)"
    echo "=== START === $(date -u +%FT%TZ)"
    # shellcheck disable=SC2046
    timeout 600 "$JH/bin/java" -Xmx1g -cp "$CP" ghcjvm.compiler.Main --jar "$OUT/combine-$SETNAME.jar" $(cat "$SETFILE")
    echo "=== COMBINE RC === $?"
    ls -la "$OUT/combine-$SETNAME.jar" 2>&1
    echo "=== END === $(date -u +%FT%TZ)"
  } > "$LOGC" 2>&1
  {
    echo "=== TREE === $(git -C "$WT" rev-parse --short HEAD)"
    echo "=== START === $(date -u +%FT%TZ)"
    echo "--- step 1: Main jar (census Main.jstg.json) ---"
    timeout 120 "$JH/bin/java" -Xmx1g -cp "$CP" ghcjvm.compiler.Main --jar "$OUT/main-$SETNAME.jar" "$MAINJSTG"
    echo "=== MAIN RC === $?"
    ls -la "$OUT/main-$SETNAME.jar"
    echo "--- step 2: merge combine-$SETNAME.jar + main jar into program jar ---"
    python3 - "$OUT/combine-$SETNAME.jar" "$OUT/main-$SETNAME.jar" "$OUT/program-$SETNAME.jar" <<'EOF'
import sys, zipfile
outs, seen, collisions = {}, [], []
for jp in sys.argv[1:3]:
    with zipfile.ZipFile(jp) as z:
        for info in z.infolist():
            data = z.read(info.filename)
            if info.filename in seen:
                collisions.append(info.filename)
                continue
            seen.append(info.filename)
            outs[info.filename] = (info, data)
with zipfile.ZipFile(sys.argv[3], "w", zipfile.ZIP_DEFLATED) as z:
    for name in seen:
        info, data = outs[name]
        z.writestr(info, data)
print(f"entries={len(seen)} collisions={collisions}")
EOF
    ls -la "$OUT/program-$SETNAME.jar"
    echo "--- step 3: --link-only Main.main ---"
    timeout 600 "$JH/bin/java" -Xmx1g -cp "$RTS" ghcjvm.rts.Main --link-only --io "$OUT/program-$SETNAME.jar" Main.main
    echo "=== LINK RC === $?"
    echo "=== END === $(date -u +%FT%TZ)"
  } > "$LOGL" 2>&1
  echo "set=$SETNAME combine_rc=$(grep '=== COMBINE RC ===' "$LOGC") link_rc=$(grep '=== LINK RC ===' "$LOGL")"
  grep -E 'entries=' "$LOGL"
}

run_set 164 /tmp/ac15-set164-paths.txt
run_set 203 /tmp/ac15-set203-paths.txt
