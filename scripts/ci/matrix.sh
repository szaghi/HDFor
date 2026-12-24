#!/usr/bin/env bash
# The project's pipeline on one toolchain, run by .github/workflows/matrix.yml on each toolchain of the fobos
# [scaffold] matrix, with the fortran-toolchains environment contract: FC, CC, CXX, TOOLCHAIN, TOOLCHAIN_OS and
# TOOLCHAIN_FAMILY (gnu, nvf, intel, lfortran: the mode tests-<family>). Created once by fobis scaffold, then the
# project's: edit it freely. The same script runs locally, in `docker run <image>` and in CI.
#
# Every family is blocking, LFortran included.
set -euo pipefail

echo "toolchain: $TOOLCHAIN ($TOOLCHAIN_OS, $TOOLCHAIN_FAMILY), FC=$FC"
fobis fetch
fobis build --mode "tests-$TOOLCHAIN_FAMILY"
bash scripts/run_tests.sh

# the files the tests write, read by the HDF5 library (h5py) and pyfive, as each compiler writes them: built by nvfortran,
# HDFor once wrote the REFERENCE_LIST of dimension scales one byte further on, and read it back as it wrote it
# (szaghi/HDFor#3, B22). LFortran's are judged by judges.yml
if [[ "$TOOLCHAIN_FAMILY" != lfortran ]]; then
  bash scripts/judge_written.sh
fi

# one file written by all the ranks (src/mpi/): the MPI modes, where the image has an MPI; LFortran is left out of them
# (szaghi/HDFor#4, D4)
if [[ "$TOOLCHAIN_FAMILY" != lfortran ]] && command -v mpirun > /dev/null; then
  fobis build --mode "tests-$TOOLCHAIN_FAMILY-mpi"
  bash scripts/run_tests.sh --exe-dir exe-mpi --np 2
fi
