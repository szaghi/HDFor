---
title: Parallel files
---

# One file written by all the ranks

The ranks of an MPI program can write one file together: every rank declares every dataset, and the rank that owns a
dataset writes its data. It is the module `hdfor_mpi`, compiled only by the MPI modes of the build; without it the
library needs no MPI.

```fortran
use hdfor
use hdfor_mpi, only : mpi_store
...
call f%create('run.h5', error, store=mpi_store(comm))      ! every rank
do r = 0, ranks - 1                                         ! every rank declares every block
   call f%declare(name_of(r), 0._R8P, dims_of(r), error, owner=r)
enddo
call f%write(name_of(me), block, error)                    ! each rank its own, when it likes
call f%close(error)                                         ! every rank
```

`comm` is an `integer`, as the module `mpi` gives it; with `mpi_f08`, give `comm%MPI_VAL`.

## The rules

- **Every rank declares everything, in the same order, with the same arguments**: datasets (`declare`), groups
  (`create_group`) and attributes (`write(..., attribute=)`, the same values on every rank). Then every rank knows where
  every dataset goes, without asking the others.
- **The owner alone writes the data of a dataset**, once, when it likes, by MPI-IO, with no copy kept. A rank that owns
  nothing writes nothing. A dataset that is not declared cannot be written in a file of several ranks.
- **`create`, `flush` and `close` are collective**: every rank calls them. There the ranks agree first.
- **Rank 0 writes the metadata**, at `flush` and `close`.

## Errors

An error on one rank, a write by a rank that does not own the dataset for one, is returned to that rank at once. At the
next `flush` or `close` every rank gets an error, and the file is not finished: no rank waits for another. The same
happens when the ranks have not declared the same: the ranks compare a hash of what they declared before anything is
written. A file that is not finished has no superblock, and no HDF5 tool takes it for a good one.

## What is checked

`src/tests_mpi/hdfor_test_mpi_owned.F90`, on 1, 2 and 7 ranks with gfortran and Open MPI, nvfortran and its MPI, ifx and
Intel MPI:

- the file of all the ranks holds, value by value and bit by bit, what each rank writes in a file of its own, and every
  judge reads it (h5py with HDF5 1.14 and 2.0, pyfive);
- a rank with nothing to write is accepted;
- a write by a rank that does not own the dataset, and a declaration that differs on one rank, are an error on every
  rank, in 20 runs of 20, the slowest in 1.5 s;
- with `HDFOR_TEST_LARGE=1`, a file of 4.8 GB, 18 datasets of 256 MiB: every value read back, and the peak memory of a
  rank below two datasets, its array and the MPI library: no copy.

## Building

```bash
fobis build --mode tests-gnu-mpi          # gfortran and its MPI (mpif90)
fobis build --mode tests-nvf-mpi          # nvfortran and the MPI of the HPC SDK
fobis build --mode tests-intel-mpi        # ifx and Intel MPI
bash scripts/run_tests.sh --exe-dir exe-mpi --np 7
```

LFortran is left out of the MPI modes. With ifx the MPI mode compiles with `-assume nostd_mod_proc_name`: the
`-standard-semantics` of the other modes names module procedures as Intel MPI's `mpi_f08` was not compiled.

## Not yet

Datasets shared by the ranks, each writing its part, and reading in parallel come in the next phases of the
[plan](https://github.com/szaghi/HDFor/issues/4).
