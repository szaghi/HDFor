#!/usr/bin/env bash
# The files HDFor writes against those the HDF5 library writes from the same values, by h5diff: each dataset of
# hdfor_written_kinds.h5 (scripts/judge_written.sh) with its twin of src/tests/files/superblock2.h5, written by h5py.
#
# Usage: bash scripts/check_h5diff.sh [H5DIFF]      (the h5diff program, default that on PATH: any version of HDF5)
set -euo pipefail
cd "$(dirname "${BASH_SOURCE[0]}")/.."
h5diff=${1:-h5diff}
same=0
for kind in R8P R4P I8P I4P I2P I1P; do
  for rank in 1 2 3 4 5 6 7; do # those of rank 0 have attributes, which their twins have not
    "$h5diff" build/written/hdfor_written_kinds.h5 src/tests/files/superblock2.h5 /${kind}_$rank /kinds/le/${kind}_$rank
    same=$((same + 1))
  done
done
echo "$("$h5diff" --version): $same datasets without a difference"
