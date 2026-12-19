#!/usr/bin/env bash
# HDFor against parallel HDF5 on a cluster: scripts/bench_mpi.sh in a Slurm job, with and without the file system's
# options (szaghi/HDFor#4 step 5.3): hints, alignment, both. The build is done in the job, on the compute node.
#
# Usage, from the root of a copy of HDFor whose src/third_party is filled (fobis fetch):
#   sbatch [-p PARTITION] [-N NODES --ntasks-per-node=N] scripts/bench_mpi.slurm DIRECTORY
#
#   DIRECTORY     where the files go: on the file system to measure (default: build/bench_mpi_slurm)
#   TOOLCHAIN     a script to source for the compiler and MPI (default: medooza's gfortran 16.2 and Open MPI 5.0.11)
#   HDF5_ROOT     parallel HDF5 built by them (default: medooza's, for ADAM)
#   VARIANTS      "ALIGN:THRESHOLD:HINTS:GATHER ..." (default: none; hints; 1 MiB from 64 kB; both; both and 4 MiB gathered)
#   SIZES, CELLS, REPETITIONS, LIMIT, FAMILY: as for scripts/bench_mpi.sh (defaults here: "64 256", 38, 11, 10)
#   LOCKING       Open MPI's OMPIO on NFS: how it locks the file (fs_ufs_lock_algorithm; default here 1, never). Its
#                 default (0) locks every write on NFS: on medooza's NFS 4, 64 ranks of two nodes wrote 1.1 GB in more than
#                 14 minutes so, both writers alike (job 1374325). Without the locks the files are for timing only: across
#                 nodes NFS clients write back pages that other nodes' ranks wrote bytes of, and a file read back wrong at the
#                 boundaries of the nodes (MOTIOn's G4, job 1374802, 2026-12-19). Never 1 for files to keep.
#   SRUN_ARGS     what the launcher takes, as "-N 2 --ntasks-per-node=4": part of the job (default: all of it)
#   TRACE         1: the system calls of every rank on the files timed (scripts/posix_trace.c, preloaded in the runs only),
#                 summed per file and opening by scripts/trace_summary.py after each variant (szaghi/HDFor#5)
#   SHAREDFP      Open MPI's component of the shared file pointer (default individual). Neither writer uses a shared
#                 pointer, but OMPIO opens one at every MPI_File_open: on ranks of several nodes it takes `lockedfile`,
#                 whose NFS locks can wait for minutes: 64 ranks of two nodes on medooza's NFS 4 stalled once more than
#                 13 minutes, rank 0 in a lock of it (job 1374335), and ran another time (job 1374384); individual never
#                 locks.
#
#SBATCH -J hdfor-bench-mpi
#SBATCH -A iacroma
#SBATCH -p prod-gn
#SBATCH -N 2
#SBATCH --ntasks-per-node=32
#SBATCH --mem=64G
#SBATCH -t 04:00:00
#SBATCH -o bench_mpi-%j.out
set -uo pipefail
: "${TOOLCHAIN:=/ifs/hpc/home/szaghi/gnu/gnu.sh}"
: "${HDF5_ROOT:=/home/szaghi/adam/lib/hdf5/develop/iac/gnu/16.2.0/openmpi-5.0.11}"
# shellcheck disable=SC1090
source "$TOOLCHAIN"
export HDF5_ROOT
export OMPI_MCA_coll_hcoll_enable=0 # the user-space Open MPI of medooza loads hcoll, which fails at MPI_Finalize there
export OMPI_MCA_fs_ufs_lock_algorithm=${LOCKING:-1} OMPI_MCA_sharedfp=${SHAREDFP:-individual}
hints=cb_buffer_size=16777216,cb_nodes=${SLURM_JOB_NUM_NODES:-1},romio_cb_write=enable,striping_unit=1048576
: "${VARIANTS:=0:1:-:0 0:1:$hints:0 1048576:65536:-:0 1048576:65536:$hints:0 1048576:65536:$hints:4194304}"
export SIZES=${SIZES:-64 256} CELLS=${CELLS:-38} REPETITIONS=${REPETITIONS:-11} LIMIT=${LIMIT:-10}
export LAUNCH="srun --mpi=pmix ${SRUN_ARGS:-}"
if [[ "${TRACE:-0}" == 1 ]]; then
  mkdir -p build && cc -O2 -shared -fPIC -o build/libposix_trace.so scripts/posix_trace.c -ldl || exit 1
fi
directory=${1:-build/bench_mpi_slurm}
mkdir -p "$directory"
echo "job ${SLURM_JOB_ID:-}: $(hostname), ${SLURM_JOB_NUM_NODES:-1} nodes, ${SLURM_NTASKS:-?} ranks; $(git describe --always --dirty 2>/dev/null)"
echo "file system of $directory: $(df -T "$directory" | awk 'NR==2 { print $2 }'); OMPIO locking $OMPI_MCA_fs_ufs_lock_algorithm, sharedfp $OMPI_MCA_sharedfp"
status=0
for variant in $VARIANTS; do
  IFS=: read -r ALIGN THRESHOLD HINTS GATHER <<< "$variant"
  export ALIGN THRESHOLD HINTS GATHER
  if [[ "${TRACE:-0}" == 1 ]]; then
    trace="$directory/trace-${SLURM_JOB_ID:-0}-${variant//[^0-9A-Za-z]/_}"
    rm -rf "$trace" && mkdir -p "$trace"
    LAUNCH="srun --mpi=pmix ${SRUN_ARGS:-} --export=ALL,LD_PRELOAD=$PWD/build/libposix_trace.so,HDFOR_TRACE_DIR=$trace" \
      bash scripts/bench_mpi.sh "$directory" || status=1
    python3 scripts/trace_summary.py "$trace"
  else
    bash scripts/bench_mpi.sh "$directory" || status=1
  fi
done
echo "BENCH-DONE status $status"
exit $status
