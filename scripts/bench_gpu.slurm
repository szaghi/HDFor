#!/usr/bin/env bash
# scripts/bench_gpu.sh in a Slurm job on GPU nodes (szaghi/HDFor#4 5.6, D20): the build is done in the job, on the compute node.
#
# Usage, from the root of a copy of HDFor whose src/third_party is filled (fobis fetch):
#   sbatch scripts/bench_gpu.slurm [DIRECTORY]                                 one rank, one GPU
#   sbatch --ntasks-per-node=2 --gres=gpu:2 scripts/bench_gpu.slurm [DIRECTORY]  two ranks, a GPU each
#
#   DIRECTORY     where the files go: on the file system to measure (default: build/bench_gpu)
#   TOOLCHAIN     a script to source for nvfortran and its MPI (default: medooza's NVHPC 26.9, HPC-X Open MPI 5)
#   NX, MB, REPETITIONS: as for scripts/bench_gpu.sh
#
#SBATCH -J hdfor-bench-gpu
#SBATCH -A iacroma
#SBATCH -p prod-gn
#SBATCH -N 1
#SBATCH --ntasks-per-node=1
#SBATCH --gres=gpu:1
#SBATCH --cpus-per-task=8
#SBATCH --mem=64G
#SBATCH -t 01:00:00
#SBATCH -o bench_gpu-%j.out
set -uo pipefail
directory=${1:-build/bench_gpu}
set -- # the toolchain script reads its own arguments (nvhpc.sh: the MPI flavour), not this script's
: "${TOOLCHAIN:=/ifs/hpc/home/szaghi/nvidia/nvhpc.sh}"
# shellcheck disable=SC1090
source "$TOOLCHAIN" || exit 1
export OMPI_MCA_coll_hcoll_enable=0 # the user-space Open MPI of medooza loads hcoll, which fails at MPI_Finalize there
export OMPI_MCA_coll_ucc_enable=0 # HPC-X's UCC needs an NVML newer than medooza's driver (545): symbol lookup error at 2 ranks
export OMPI_MCA_fs_ufs_lock_algorithm=${LOCKING:-1} OMPI_MCA_sharedfp=${SHAREDFP:-individual} # one node: no lock needed
export NP=${SLURM_NTASKS:-1} LAUNCH="srun --mpi=pmix"
mkdir -p "$directory"
echo "job ${SLURM_JOB_ID:-}: $(hostname), ${SLURM_NTASKS:-1} ranks, GPUs ${CUDA_VISIBLE_DEVICES:-?}; $(git describe --always --dirty 2>/dev/null)"
echo "file system of $directory: $(df -T "$directory" | awk 'NR==2 { print $2 }')"
bash scripts/bench_gpu.sh "$directory"
