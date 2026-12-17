#!/usr/bin/env bash
# HDFor against parallel HDF5: one file written by all the ranks, the same datasets, in the same program
# (src/bench_mpi/hdfor_bench_mpi.F90).
#
# Usage: HDF5_ROOT=/path/to/parallel/hdf5 bash scripts/bench_mpi.sh [DIRECTORY...]
#
#   HDF5_ROOT     a parallel HDF5 with its Fortran modules, built by the same compiler and MPI
#   FAMILY        gnu (default), nvf or intel
#   MPIFC         the MPI compiler wrapper (default mpif90)
#   NP            ranks (default 7)
#   SIZES         blocks of the files (default "35 280 1050": about 77, 614 and 2304 MB)
#   CELLS         cells of a block, each way (default 38)
#   REPETITIONS   default 21
#   LIMIT         largest median above the library's, per cent (default 10, szaghi/HDFor#4 G1); exit status 1 above it
#   DIRECTORY     where the files go (default build/bench_mpi)
set -euo pipefail
cd "$(dirname "${BASH_SOURCE[0]}")/.."
: "${HDF5_ROOT:?set HDF5_ROOT}"
family=${FAMILY:-gnu}
fc=${MPIFC:-mpif90}
case $family in
  gnu) flags="-O3" ;;
  nvf) flags="-fast" ;;
  intel) flags="-O3 -assume nostd_mod_proc_name" ;;
  *) echo "unknown FAMILY $family" >&2; exit 2 ;;
esac
out=build/bench_mpi
mkdir -p "$out"
fobis build --mode "static-$family" > "$out/library.log" 2>&1 || { cat "$out/library.log"; exit 1; }
libs="$HDF5_ROOT/lib/libhdf5_fortran.a $HDF5_ROOT/lib/libhdf5_f90cstub.a $HDF5_ROOT/lib/libhdf5.a"
for extra in zlib szip; do [[ -d "$HDF5_ROOT/$extra/lib" ]] && libs="$libs -L$HDF5_ROOT/$extra/lib"; done
libs="$libs -lz -ldl -lm"
# shellcheck disable=SC2086
"$fc" $flags -c -Isrc/mpi -I"lib/$family/static/mod" -J"$out" -o "$out/hdfor_mpi.o" src/mpi/hdfor_mpi.F90
# shellcheck disable=SC2086
"$fc" $flags -I"$out" -I"lib/$family/static/mod" -I"$HDF5_ROOT/include" -J"$out" -o "$out/hdfor_bench_mpi" \
      src/bench_mpi/hdfor_bench_mpi.F90 "$out/hdfor_mpi.o" "lib/$family/static/libhdfor.a" $libs
[[ $# -gt 0 ]] || set -- "$out"
status=0
for directory in "$@"; do
  echo "$family, $directory:"
  for blocks in ${SIZES:-35 280 1050}; do
    line=$(mpirun -np "${NP:-7}" "$out/hdfor_bench_mpi" "$directory" "$blocks" "${REPETITIONS:-21}" "${CELLS:-38}")
    echo "  $line"
    awk -v limit="${LIMIT:-10}" '{ exit !($(NF-1) <= limit) }' <<< "$line" || status=1
  done
  rm -f "$directory"/bench_mpi.h5 "$directory"/bench_mpi_library.h5
done
exit $status
