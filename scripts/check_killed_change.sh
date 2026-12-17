#!/usr/bin/env bash
# A program killed while it changes a file, at 100 moments drawn at random: the file must read, with h5py, as it was after
# the last step the program finished (its flush done and the step printed), or one step later, never less nor half a step.
# The file changed is a copy of a reference file of the library (src/tests/files/superblock3.h5): its objects must stay
# as they were.
#
# Usage: bash scripts/check_killed_change.sh      (KILLS=100, COMPILER=gnu: the fobis mode tools-$COMPILER)
set -euo pipefail
cd "$(dirname "${BASH_SOURCE[0]}")/.."
work=build/killed_change
mkdir -p "$work"
fobis build --mode "tools-${COMPILER:-gnu}" > "$work/build.log" 2>&1 || { cat "$work/build.log"; exit 1; }
python=build/judges/h5py-3.16/bin/python
failures=0
for kill in $(seq "${KILLS:-100}"); do
  cp src/tests/files/superblock3.h5 "$work/changed.h5"
  delay=$(awk -v seed="$kill" 'BEGIN { srand(seed); printf "%.3f", 0.02 + rand() * 1.5 }')
  exe-tools/hdfor_tool_change_killed "$work/changed.h5" > "$work/printed.txt" 2>&1 &
  pid=$!
  sleep "$delay"
  kill -9 "$pid" 2> /dev/null || true
  wait "$pid" 2> /dev/null || true
  last=$(grep -E '^[0-9]+$' "$work/printed.txt" | tail -n 1 || true)
  if ! "$python" scripts/check_killed_change.py "$work/changed.h5" src/tests/files/superblock3.h5 "${last:-0}" \
       > "$work/check.txt" 2>&1; then
    failures=$((failures + 1))
    echo "kill $kill after ${delay} s, last step printed ${last:-0}: $(tail -n 1 "$work/check.txt")"
  fi
done
echo "check_killed_change: $(( ${KILLS:-100} - failures )) of ${KILLS:-100} files read as after the last step, or one later"
[ "$failures" -eq 0 ]
