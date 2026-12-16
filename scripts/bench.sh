#!/usr/bin/env bash
# HDFor against the HDF5 library on the same arrays, in the same program (src/bench/hdfor_bench.F90).
#
# Usage: HDF5_ROOT=/opt/hdf5 bash scripts/bench.sh read|write [DIRECTORY...]
#
#   HDF5_ROOT     an HDF5 with its Fortran modules, built by the same compiler (the fortran-toolchains images: /opt/hdf5)
#   FAMILY        gnu (default), nvf or intel
#   MPIFC         the MPI compiler wrapper, when that HDF5 is parallel (default mpif90; FC to use the compiler alone)
#   SIZES         blocks of the files (default "32 256 1000": 70, 562 and 2195 MB)
#   CELLS         cells of a block, each way (default 38); 1 for datasets of one number
#   REPETITIONS   default 21
#   LIMIT         largest median above the library's, per cent (default 5); exit status 1 above it
#   DIRECTORY     where the files go (default /dev/shm and build)
set -euo pipefail
cd "$(dirname "${BASH_SOURCE[0]}")/.."
what=${1:?read or write}
shift
: "${HDF5_ROOT:?set HDF5_ROOT}"
family=${FAMILY:-gnu}
fc=${MPIFC:-mpif90}
case $family in
  gnu) flags="-O3" ;;
  nvf) flags="-fast" ;;
  intel) flags="-O3" ;;
  *) echo "unknown FAMILY $family" >&2; exit 2 ;;
esac
mkdir -p build/bench
fobis build --mode "static-$family" > build/bench/library.log 2>&1 || { cat build/bench/library.log; exit 1; }
libs="$HDF5_ROOT/lib/libhdf5_fortran.a $HDF5_ROOT/lib/libhdf5_f90cstub.a $HDF5_ROOT/lib/libhdf5.a -lz -ldl -lm"
# shellcheck disable=SC2086
"$fc" $flags -I"lib/$family/static/mod" -I"$HDF5_ROOT/include" -o build/bench/hdfor_bench src/bench/hdfor_bench.F90 \
      "lib/$family/static/libhdfor.a" $libs
[[ $# -gt 0 ]] || set -- /dev/shm build/bench
status=0
for directory in "$@"; do
  echo "$family, $directory:"
  for blocks in ${SIZES:-32 256 1000}; do
    line=$(build/bench/hdfor_bench "$what" "$directory" "$blocks" "${REPETITIONS:-21}" "${CELLS:-38}")
    echo "  $line"
    awk -v limit="${LIMIT:-5}" '{ exit !($(NF-1) <= limit) }' <<< "$line" || status=1
  done
  rm -f "$directory"/bench.h5 "$directory"/bench_library.h5
done
exit $status
