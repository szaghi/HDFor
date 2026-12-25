---
title: One file from many ranks
---

# 9. One file from many ranks

The plate is now computed by an MPI program, each rank holding a strip of its columns. The ranks write one file together:
the temperature as one dataset, each rank its strip, and a small dataset of each rank's own, its residual.

<<< @/examples/snippets/hdfor_example_mpi_first-write.F90{fortran}

Four rules make it work:

- `create`, `declare`, `flush` and `close` are called by **every rank, in the same order, with the same arguments**: every
  rank then knows where everything goes, without asking the others.
- A **shared** dataset (`shared=.true.`) is written by every rank together, each its box: `start` is where its strip
  begins, the shape of its array the rest. A rank with nothing to write joins with `count=0`.
- An **owned** dataset (`owner=r`) is written by its owner alone, when it likes.
- `mpi_store(comm)` is the only difference from a program of one process: the module `hdfor_mpi`, built by the MPI modes.

The file is an HDF5 file as any other; one rank, or any program, reads it back:

<<< @/examples/snippets/hdfor_example_mpi_first-read.F90{fortran}

```text
$ mpirun -np 7 hdfor_example_mpi_first
the plate: 40 42 from 7 ranks
hdfor_example_mpi_first: ok
```

The same calls with 1, 2 or 256 ranks give the same file, byte for byte, as one process writes with the same `write`s.

To build and run it, with the MPI of your compiler:

```bash
fobis build --mode tests-gnu-mpi        # builds docs/examples/mpi/ with the tests
mpirun -np 7 exe-mpi/hdfor_example_mpi_first
```

Where to go from here: datasets that grow from all the ranks, compression, writing while computing, data on the GPU and the
file systems of clusters are in [Parallel files](/guide/parallel) and [MPI-IO and file systems](/guide/mpi-io).

The program: `docs/examples/mpi/hdfor_example_mpi_first.F90`, run by the MPI tests at 2 and 7 ranks.
