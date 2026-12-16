#!/usr/bin/env bash
# A program killed while it writes a file: the judges (scripts/judge.py) must refuse the file, or, if the program called
# flush, find in it what was written before, and nothing else.
#
# Usage: bash scripts/check_killed.sh      (COMPILERS="gnu nvf intel")
set -euo pipefail
cd "$(dirname "${BASH_SOURCE[0]}")/.."
mkdir -p build/killed
kill_after_ready() { # FILE [flush]: run the program, wait until it is ready, kill it
  local fifo=build/killed/fifo log=build/killed/log pid
  rm -f "$fifo" "$log" "$1"
  mkfifo "$fifo"
  exe-tools/hdfor_tool_killed "$@" < "$fifo" > "$log" &
  pid=$!
  exec 9> "$fifo"
  for _ in $(seq 100); do grep -q ready "$log" && break; sleep 0.1; done
  kill -9 "$pid"
  wait "$pid" 2> /dev/null || true
  exec 9>&-
  grep -q ready "$log"
}
for family in ${COMPILERS:-gnu nvf intel}; do
  rm -rf exe-tools
  fobis build --mode "tools-$family" > build/killed/build.log 2>&1 || { cat build/killed/build.log; exit 1; }
  echo "$family:"
  kill_after_ready build/killed/killed.h5
  for judge in h5py-3.11 h5py-3.16 pyfive; do
    python3 scripts/judge.py --expect-refused=$judge build/killed/killed.h5 | head -n 1
  done
  kill_after_ready build/killed/flushed.h5 flush
  python3 scripts/judge.py build/killed/flushed.h5 | head -n 1
  objects=$(build/judges/pyfive/bin/python -c '
import pyfive
f = pyfive.File("build/killed/flushed.h5")
names = [f"d{i:02d}" for i in range(1, 21)]
assert list(f) == ["before"] and sorted(f["before"]) == names, list(f)
assert all((f["before"][n][()] == i + 1).all() for i, n in enumerate(names))
print("the 20 datasets written before flush, and no other")')
  echo "     $objects"
done
