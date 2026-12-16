#!/usr/bin/env bash
# Files above 4 GB and transfers above 2 GB, which the tests leave out: they take 9 GB of memory and 8 GB of disk (the
# files are sparse where nothing is written).
#
# Usage: bash scripts/check_large.sh [DIR]      (DIR: where the files go, default build; COMPILERS="gnu nvf intel")
set -euo pipefail
root=$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)
cd "$root"
dir=${1:-build}
mkdir -p "$dir"
trap 'rm -f "$dir"/hdfor_large.*' EXIT
for family in ${COMPILERS:-gnu nvf intel}; do
  rm -rf exe-tools
  fobis build --mode "tools-$family" > build/check_large.log 2>&1 || { cat build/check_large.log; exit 1; }
  echo "$family:"
  exe-tools/hdfor_tool_large "$dir/hdfor_large.h5"
  exe-tools/hdfor_tool_large_file "$dir/hdfor_large.h5"
  python3 scripts/walk.py "$dir/hdfor_large.h5" | tail -n 1
  for judge in h5py-3.11 h5py-3.16 pyfive; do # made by scripts/judge.py
    build/judges/$judge/bin/python - "$dir/hdfor_large.h5" << 'PYTHON'
import sys
try:
    import h5py as M
except ImportError:
    import pyfive as M
f = M.File(sys.argv[1])
d = f["large"]
assert d.shape == (550000000,) and d[549999990:].tolist() == [549999991.0 + i for i in range(10)] and f["after"][()] == 0.5
print(f"{M.__name__} {M.__version__}: ok")
PYTHON
  done
done
