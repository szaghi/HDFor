#!/usr/bin/env bash
# HDFor against parallel HDF5: a time series of a grid shared by the ranks, the same datasets and chunks, in the same program
# (src/bench_mpi/hdfor_bench_series.F90): every rank appends its slab of 5 fields at every step (szaghi/HDFor#4 G2).
#
# Usage: HDF5_ROOT=/path/to/parallel/hdf5 bash scripts/bench_series.sh [DIRECTORY...]
#
#   HDF5_ROOT     a parallel HDF5 with its Fortran modules, built by the same compiler and MPI
#   FAMILY        gnu (default), nvf or intel
#   MPIFC         the MPI compiler wrapper (default mpif90)
#   NP            ranks (default 7)
#   SIZES         steps of the series (default "8 64 240": about 84, 671 and 2517 MB)
#   CELLS         cells of the grid, each way (default 64)
#   FLUSH         1: the file flushed after each step (default 0)
#   CHUNK_BYTES   bytes of a chunk at most, whole planes of a step, as VTKFortran makes them (default 1048576, its own
#                 default); 0: the chunks HDFor makes by itself
#   REPETITIONS   default 21
#   LIMIT         largest median above the library's, per cent (default 10, szaghi/HDFor#4 G2); exit status 1 above it
#   DIRECTORY     where the files go (default build/bench_series)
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
out=build/bench_series
mkdir -p "$out"
fobis build --mode "static-$family" > "$out/library.log" 2>&1 || { cat "$out/library.log"; exit 1; }
libs="$HDF5_ROOT/lib/libhdf5_fortran.a $HDF5_ROOT/lib/libhdf5_f90cstub.a $HDF5_ROOT/lib/libhdf5.a"
for extra in zlib szip; do [[ -d "$HDF5_ROOT/$extra/lib" ]] && libs="$libs -L$HDF5_ROOT/$extra/lib"; done
libs="$libs -lz -ldl -lm"
# shellcheck disable=SC2086
"$fc" $flags -c -Isrc/mpi -I"lib/$family/static/mod" -J"$out" -o "$out/hdfor_mpi.o" src/mpi/hdfor_mpi.F90
# shellcheck disable=SC2086
"$fc" $flags -I"$out" -I"lib/$family/static/mod" -I"$HDF5_ROOT/include" -J"$out" -o "$out/hdfor_bench_series" \
      src/bench_mpi/hdfor_bench_series.F90 "$out/hdfor_mpi.o" "lib/$family/static/libhdfor.a" $libs
[[ $# -gt 0 ]] || set -- "$out"
status=0
for directory in "$@"; do
  echo "$family, $directory:"
  for steps in ${SIZES:-8 64 240}; do
    line=$(mpirun -np "${NP:-7}" "$out/hdfor_bench_series" "$directory" "$steps" "${REPETITIONS:-21}" "${CELLS:-64}" "${FLUSH:-0}" "${CHUNK_BYTES:-1048576}")
    echo "  $line"
    awk -v limit="${LIMIT:-10}" '{ exit !($(NF-1) <= limit) }' <<< "$line" || status=1
  done
  rm -f "$directory"/bench_series.h5 "$directory"/bench_series_library.h5
done
exit $status
