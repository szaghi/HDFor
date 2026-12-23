#!/usr/bin/env bash
# The files that the tests write, read by the tools of an older HDF5 library (szaghi/HDFor#4 4.5): h5dump of each, whole.
#
# Usage: fobis build --mode tests-gnu && OLD_HDF5=/path/to/hdf5-1.8/bin bash scripts/check_old_readers.sh
#
#   OLD_HDF5   the bin/ of an HDF5 library to check against, with h5dump: HDF5 1.8.20, for one, from conda-forge:
#              mamba create -p ~/hdf5-1.8 -c conda-forge "hdf5=1.8"   then OLD_HDF5=~/hdf5-1.8/bin
#
# Every file of the tests that write (exe/hdfor_test_write*) must be dumped, its data too, without an error. HDFor writes the
# structures of the format of HDF5 1.8 (superblock 2, object headers 2, links, fractal heaps): the library 1.8 and later read
# them; those before 1.8 do not (they need superblock 0 and symbol tables, which HDFor does not write).
set -euo pipefail
cd "$(dirname "${BASH_SOURCE[0]}")/.."
: "${OLD_HDF5:?set OLD_HDF5 to the bin/ of an older HDF5 library}"
out=build/old_readers
rm -rf "$out"
mkdir -p "$out"
for test in exe/hdfor_test_write*; do HDFOR_TEST_OUTPUT=$out "$test" > /dev/null; done
version=$("$OLD_HDF5/h5dump" --version | awk '{print $NF}')
read=0
refused=0
for file in "$out"/*.h5; do
  if "$OLD_HDF5/h5dump" "$file" > /dev/null 2> "$out/error.txt"; then
    read=$((read + 1))
  else
    refused=$((refused + 1))
    echo "FAIL $file: $(grep -m 1 -iE 'error|unable' "$out/error.txt")"
  fi
done
echo "check_old_readers: h5dump $version read $read files whole, $refused not"
[ "$refused" = 0 ]
