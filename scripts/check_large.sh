#!/usr/bin/env bash
# Files above 4 GB and transfers above 2 GB, which the tests leave out: they take 6 GB of memory and 8 GB of disk (the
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
  for tool in exe-tools/hdfor_tool_large*; do "$tool" "$dir/hdfor_large.h5"; done
done
