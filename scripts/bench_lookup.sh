#!/usr/bin/env bash
# Names found in a group of 100,000 links, by HDFor and by h5py, in the two styles of groups.
#
# Usage: bash scripts/bench_lookup.sh        (gfortran; 10,000 names; h5py's environment is made by scripts/judge.py)
set -euo pipefail
cd "$(dirname "${BASH_SOURCE[0]}")/.."
python=build/judges/h5py-3.16/bin/python
rm -rf exe-tools
fobis build --mode tools-gnu > build/bench_lookup.log 2>&1 || { cat build/bench_lookup.log; exit 1; }
trap 'rm -f build/lookup_*.h5' EXIT
status=0
for bound in earliest v108; do
  "$python" - "$bound" << 'PYTHON'
import sys
import h5py
with h5py.File(f"build/lookup_{sys.argv[1]}.h5", "w", libver=(sys.argv[1], "v108")) as f:
    f["target"] = 1.0
    g = f.create_group("group")
    for i in range(100000):
        g[f"l{i:07d}"] = f["target"]
PYTHON
  ours=$(for _ in 1 2 3 4 5; do exe-tools/hdfor_tool_lookup build/lookup_$bound.h5 100000 10000; done | sort -n | sed -n 3p)
  theirs=$("$python" - "$bound" << 'PYTHON'
import sys, time
import h5py
times = []
for _ in range(5):
    with h5py.File(f"build/lookup_{sys.argv[1]}.h5") as f:
        start = time.perf_counter()
        found = sum(f"/group/l{i * 7919 % 100000:07d}" in f for i in range(10000))
        times.append(time.perf_counter() - start)
        assert found == 10000
print(f"{sorted(times)[2]:.4f}")
PYTHON
)
  echo "$bound: HDFor $ours s, h5py $theirs s (medians of 5)"
  awk -v a="$ours" -v b="$theirs" 'BEGIN { exit !(a <= 2 * b) }' || { echo "more than twice h5py's time"; status=1; }
done
exit $status
