#!/bin/sh
# SPDX-License-Identifier: Apache-2.0
# Clean up child groups the controller could not.
#
# An external timeout kills the controller; it does NOT own the child
# sessions, which are separate process groups by construction. The
# controller publishes their pgids to registered-groups.json as it
# registers them, so this script can finish the job afterwards.
#
#   sh reap_leftovers.sh <attempt-dir>
#
# Bounded by construction: one TERM pass, a fixed wait, one KILL pass.
set -eu
DIR="${1:?usage: reap_leftovers.sh <attempt-dir>}"
F="$DIR/registered-groups.json"
[ -f "$F" ] || { echo "no $F; nothing registered"; exit 0; }

# Parse the JSON properly. A sed line-match silently drops every entry but
# the last, because JSON puts a comma after all the others -- which would
# leave those groups alive while reporting success.
PGIDS=$(python3 -c 'import json,sys
print(" ".join(json.load(open(sys.argv[1]))["live_groups"]))' "$F")
[ -n "$PGIDS" ] || { echo "no live groups recorded"; exit 0; }

for pg in $PGIDS; do
  echo "TERM -$pg"; kill -TERM "-$pg" 2>/dev/null || true
done
sleep 30
for pg in $PGIDS; do
  if ps -o pid= -g "$pg" >/dev/null 2>&1; then
    echo "KILL -$pg"; kill -KILL "-$pg" 2>/dev/null || true
  fi
done
sleep 5
rc=0
for pg in $PGIDS; do
  if ps -o pid= -g "$pg" 2>/dev/null | grep -q '[0-9]'; then
    echo "LEFTOVER pgid=$pg"; rc=1
  fi
done
exit $rc
