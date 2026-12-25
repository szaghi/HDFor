#!/usr/bin/env bash
# The files that the tests write, read by the judges (scripts/judge.py), walked against the contract and its Written column
# (scripts/walk.py --written), and
# their dimension scales checked as the HDF5 library sees them (scripts/check_attached.py).
#
# Usage: fobis build --mode tests-gnu && bash scripts/judge_written.sh      (whatever tests-* mode built exe/)
set -euo pipefail
cd "$(dirname "${BASH_SOURCE[0]}")/.."
out=build/written
rm -rf "$out"
mkdir -p "$out"
for test in exe/hdfor_test_write*; do HDFOR_TEST_OUTPUT=$out "$test"; done
# h5py 3.11 (HDF5 1.14) has no wheel for Python 3.13 and later: there, the judges without it
judges="h5py-3.11 h5py-3.16"
without=()
if python3 -c 'import sys; sys.exit(sys.version_info < (3, 13))'; then
  echo "judge_written: Python $(python3 -c 'import sys; print(*sys.version_info[:2], sep=".")'): h5py 3.11 (HDF5 1.14) left out"
  judges="h5py-3.16"
  without=(--without h5py-3.11)
fi
python3 scripts/judge.py "${without[@]}" "$out"/*.h5
python3 scripts/walk.py --contract docs/guide/contract.md --written "$out"/*.h5 | tail -n 1 # no structure the contract says HDFor does not write
# the dimension scales as the HDF5 library sees them (H5DSis_attached, REFERENCE_LIST), by the judges made above
for judge in $judges; do build/judges/$judge/bin/python scripts/check_attached.py "$out"/*.h5 | tail -n 1; done
