#!/usr/bin/env bash
# One writer, many readers (szaghi/HDFor#4 6.2): hdfor_tool_swmr_write grows a series with swmr=.true., flushing at each step,
# while three readers poll it 1000 times each: HDFor (hdfor_tool_swmr_read, refresh), and h5py in SWMR mode with HDF5 1.14 and
# 2.0 (scripts/check_swmr_h5py.py). Every poll must read the series as written, at some step: none sees a state it cannot
# read; each must see it grow (more than 10 sizes).
#
# Usage: bash scripts/check_swmr.sh      (fobis build --mode tools-gnu first; the judges' venvs of scripts/judge.py)
#   STEPS=400 POLLS=1000: the steps of the writer and the polls of each reader; PYTHONS: the pythons of h5py that read
#   (the judges' h5py 3.11 and 3.16 by default).
set -uo pipefail
cd "$(dirname "${BASH_SOURCE[0]}")/.."
steps=${STEPS:-400}
polls=${POLLS:-1000}
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
file=$work/swmr.h5
./exe-tools/hdfor_tool_swmr_write "$file" "$steps" 5 > "$work/writer.log" 2>&1 &
writer=$!
./exe-tools/hdfor_tool_swmr_read "$file" "$polls" 2 > "$work/hdfor.log" 2>&1 &
reader=$!
pythons=${PYTHONS:-build/judges/h5py-3.11/bin/python build/judges/h5py-3.16/bin/python}
pids="$writer $reader"
logs="hdfor"
k=0
for python in $pythons; do
  k=$((k + 1))
  "$python" scripts/check_swmr_h5py.py "$file" "$polls" > "$work/h5py-$k.log" 2>&1 &
  pids="$pids $!"
  logs="$logs h5py-$k"
done
status=0
for pid in $pids; do wait "$pid" || status=1; done
for log in writer $logs; do tail -n 1 "$work/$log.log"; done
for log in $logs; do grep -m 5 "^poll" "$work/$log.log"; done
for log in $logs; do
  sizes=$(tail -n 1 "$work/$log.log" | sed -n 's/.*distinct sizes \([0-9]*\).*/\1/p')
  if [ -z "$sizes" ] || [ "$sizes" -le 10 ]; then echo "check_swmr: $log saw the series grow $sizes times only"; status=1; fi
done
echo "check_swmr: status $status"
exit $status
