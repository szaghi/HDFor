#!/usr/bin/env bash
# The files that the tests write, read by the judges (scripts/judge.py) and walked against the contract (scripts/walk.py).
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
