#!/usr/bin/env bash
# The file of hdfor_bench_mpi written by MPI-IO alone, in the ways of each writer (src/bench_mpi/hdfor_bench_replica.F90,
# szaghi/HDFor#5): which difference between HDFor and the HDF5 library costs on a file system. A Slurm job, as
# scripts/bench_mpi.slurm, with its settings (TOOLCHAIN, LOCKING, SHAREDFP).
#
# Usage, from the root of a copy of HDFor whose src/third_party is filled (fobis fetch):
#   sbatch [-N NODES --ntasks-per-node=N] scripts/bench_replica.slurm DIRECTORY
#
#   VARIANTS      "CREATE:META:SIZE:ORDER ..." (default: HDFor's delete:end:grow:all, the library's
#                 truncate:spread:grow:in-turn, and each of their four differences alone)
#   BLOCKS, CELLS, REPETITIONS: the file (defaults 64, 38: 140 MB; 5)
#   SRUN_ARGS     what the launcher takes, as "-N 2 --ntasks-per-node=4": part of the job (default: all of it)
#
#SBATCH -J hdfor-bench-replica
#SBATCH -A iacroma
#SBATCH -p prod-gn
#SBATCH -N 2
#SBATCH --ntasks-per-node=32
#SBATCH --mem=64G
#SBATCH -t 02:00:00
#SBATCH -o bench_replica-%j.out
set -uo pipefail
: "${TOOLCHAIN:=/ifs/hpc/home/szaghi/gnu/gnu.sh}"
# shellcheck disable=SC1090
source "$TOOLCHAIN"
export OMPI_MCA_coll_hcoll_enable=0 OMPI_MCA_fs_ufs_lock_algorithm=${LOCKING:-1} OMPI_MCA_sharedfp=${SHAREDFP:-individual}
: "${VARIANTS:=delete:end:grow:all truncate:spread:grow:in-turn truncate:end:grow:all delete:spread:grow:all delete:end:grow:in-turn delete:end:first:all}"
directory=${1:-build/bench_replica}
mkdir -p "$directory" build/bench_mpi
fobis build --mode static-gnu > build/bench_mpi/library.log 2>&1 || { cat build/bench_mpi/library.log; exit 1; }
mpif90 -O3 -Ilib/gnu/static/mod -Jbuild/bench_mpi -o build/bench_mpi/hdfor_bench_replica \
       src/bench_mpi/hdfor_bench_replica.F90 lib/gnu/static/libhdfor.a || exit 1
echo "job ${SLURM_JOB_ID:-}: ${SLURM_JOB_NUM_NODES:-1} nodes, ${SLURM_NTASKS:-?} ranks; $(df -T "$directory" | awk 'NR==2 { print $2 }')"
for variant in $VARIANTS; do
  # shellcheck disable=SC2086
  srun --mpi=pmix ${SRUN_ARGS:-} build/bench_mpi/hdfor_bench_replica "$directory" "${BLOCKS:-64}" "${REPETITIONS:-5}" ${variant//:/ } \
       "${CELLS:-38}"
done
rm -f "$directory"/bench_replica.h5
echo "REPLICA-DONE"
