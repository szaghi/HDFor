#!/usr/bin/env bash
# The files that the tests write, read by the judges (scripts/judge.py), walked against the contract (scripts/walk.py), and
# their dimension scales checked as the HDF5 library sees them (scripts/check_attached.py).
#
# Usage: fobis build --mode tests-gnu && bash scripts/judge_written.sh      (whatever tests-* mode built exe/)
set -euo pipefail
cd "$(dirname "${BASH_SOURCE[0]}")/.."
out=build/written
rm -rf "$out"
mkdir -p "$out"
for test in exe/hdfor_test_write*; do HDFOR_TEST_OUTPUT=$out "$test"; done
python3 scripts/judge.py "$out"/*.h5
python3 scripts/walk.py --contract docs/guide/contract.md "$out"/*.h5 | tail -n 1
# the dimension scales as the HDF5 library sees them (H5DSis_attached, REFERENCE_LIST), by the judges made above
for judge in h5py-3.11 h5py-3.16; do build/judges/$judge/bin/python scripts/check_attached.py "$out"/*.h5 | tail -n 1; done
