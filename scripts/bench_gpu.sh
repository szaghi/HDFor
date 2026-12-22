#!/usr/bin/env bash
# A GPU code's checkpoint written while the GPU computes (szaghi/HDFor#4 5.6, D19 B), and an array written by MPI-IO straight
# from the GPU against copied to the host first (D20). nvfortran and its MPI only (OpenACC).
#
# Usage: bash scripts/bench_gpu.sh [DIRECTORY]
#
#   MPIFC         the MPI compiler wrapper (default mpifort)
#   GPU_FLAGS     nvfortran's target (default $NVHPC_GPU_FLAGS, as medooza's nvhpc.sh sets it, else -gpu=ccnative)
#   NP            ranks (default 1); one GPU each, in turn among a node's
#   NX            cells of a block of the checkpoint, each way (default 192: 4 blocks, 229 MB a rank)
#   MB            MB a rank of the D20 array (default 256)
#   REPETITIONS   default 21
#   LAUNCH        the launcher (default "mpirun -np $NP"; in a Slurm job "srun --mpi=pmix")
#   DIRECTORY     where the files go (default build/bench_gpu)
#
# The checkpoint is src/tests_mpi/hdfor_test_mpi_gpu.F90, run REPETITIONS times: the medians of its ratios (the checkpoint and
# the steps against the steps alone; writes started then steps queued, and steps queued then writes started) are printed, and
# 5.6's gate (the better below 1.3) sets the exit status. Then src/bench_mpi/hdfor_bench_gpu_direct.F90 once (it repeats
# itself): the medians of its two ways.
set -euo pipefail
cd "$(dirname "${BASH_SOURCE[0]}")/.."
fc=${MPIFC:-mpifort}
gpu=${GPU_FLAGS:-${NVHPC_GPU_FLAGS:--gpu=ccnative}}
np=${NP:-1}
launch=${LAUNCH:-mpirun -np $np}
repetitions=${REPETITIONS:-21}
out=build/bench_gpu
directory=${1:-$out}
mkdir -p "$out" "$directory"
fobis build --mode static-nvf > "$out/library.log" 2>&1 || { cat "$out/library.log"; exit 1; }
lib=lib/nvf/static
# shellcheck disable=SC2086
"$fc" -fast -c -Isrc/mpi -I"$lib/mod" -module "$out" -o "$out/hdfor_mpi.o" src/mpi/hdfor_mpi.F90
# shellcheck disable=SC2086
"$fc" -fast -acc=gpu $gpu -I"$out" -I"$lib/mod" -module "$out" -o "$out/hdfor_test_mpi_gpu" src/tests_mpi/hdfor_test_mpi_gpu.F90 \
      "$out/hdfor_mpi.o" "$lib/libhdfor.a"
# shellcheck disable=SC2086
"$fc" -fast -acc=gpu $gpu -I"$lib/mod" -module "$out" -o "$out/hdfor_bench_gpu_direct" src/bench_mpi/hdfor_bench_gpu_direct.F90 \
      "$lib/libhdfor.a"
echo "bench_gpu: $np ranks, blocks of ${NX:-192}**3 cells, $repetitions runs; $(nvfortran --version | sed -n 2p | cut -d' ' -f1-2)"
nvidia-smi --query-gpu=name,driver_version --format=csv,noheader 2>/dev/null | sort | uniq -c | sed 's/^/  GPU: /' || true
log=$out/checkpoint.log
: > "$log"
for ((k = 1; k <= repetitions; k++)); do
  # shellcheck disable=SC2086
  (cd "$directory" && HDFOR_TEST_GPU_NX=${NX:-192} $launch "$OLDPWD/$out/hdfor_test_mpi_gpu") >> "$log" 2>&1 || {
    tail -20 "$log"; echo "bench_gpu: run $k failed" >&2; exit 1; }
done
grep -m1 'field on the' "$log" | sed 's/^/  /'
median() { sort -g | awk '{ a[NR] = $1 } END { if (NR == 0) { print "-"; exit } m = (NR % 2) ? a[(NR + 1) / 2] : (a[NR / 2] + a[NR / 2 + 1]) / 2; print m }'; }
started=$(grep 'started then queued' "$log" | awk '{ print $NF }' | median)
queued=$(grep 'queued then started' "$log" | awk '{ print $NF }' | median)
alone=$(grep 'steps alone' "$log" | awk '{ print $(NF-1) }' | median)
at_once=$(grep 'writes at once' "$log" | awk '{ print $7 }' | median)
echo "  medians of $repetitions runs: writes at once $at_once s, steps alone $alone s"
echo "  ratio, writes started then steps queued: $started"
echo "  ratio, steps queued then writes started: $queued"
echo "  checks: $(grep -c ': ok (' "$log") of $repetitions runs ok"
status=0
best=$(printf '%s\n%s\n' "$started" "$queued" | grep -v '^-$' | sort -g | head -1)
awk -v r="$best" 'BEGIN { exit !(r < 1.3) }' || status=1
echo "  5.6's gate (the better ratio below 1.3): $([ $status = 0 ] && echo met || echo NOT met)"
# shellcheck disable=SC2086
$launch "$out/hdfor_bench_gpu_direct" "$directory" "${MB:-256}" "$repetitions" | sed 's/^/  /' || status=1
exit $status
