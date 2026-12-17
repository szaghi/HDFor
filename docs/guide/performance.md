---
title: Performance
---

# Performance

HDFor against the HDF5 library (2.3.0), in one program that does the same with each in turn, `src/bench/hdfor_bench.F90`. A file
holds blocks of 5 datasets of 38 x 38 x 38 reals of 8 bytes, contiguous. Times are from the opening of the file to its closing,
medians of 21 repetitions, one process, on a workstation in use (16 threads, WSL2, 2026-12-15).

## Writing

| Compiler | Where | 70 MB | 562 MB | 2,195 MB |
|---|---|---|---|---|
| gfortran 16.2 | memory | 0.021 s, -16 % | 0.162 s, -11 % | 0.603 s, -8 % |
| gfortran 16.2 | disk | 0.020 s, -6 % | 0.138 s, -15 % | 0.499 s, -8 % |
| nvfortran 26.9 | memory | 0.019 s, -16 % | 0.159 s, -13 % | 0.582 s, -7 % |
| nvfortran 26.9 | disk | 0.020 s, -8 % | 0.141 s, -16 % | 0.538 s, -11 % |

The time of HDFor, and its difference from that of the library. The files are written without waiting for the disk, which is given
the time to finish before each one. Without that wait the times on disk double and change from run to run, because one file pays
for the one before; the differences then go from -31 % to +10 %, and say nothing about either library.

## Reading

562 MB, 1,280 datasets, the file in the page cache:

| Compiler | Where | HDFor | HDF5 library | Difference |
|---|---|---|---|---|
| gfortran 16.2 | memory | 0.114 s | 0.124 s | -8 % |
| gfortran 16.2 | disk | 0.075 s | 0.081 s | -7 % |
| nvfortran 26.9 | memory | 0.130 s | 0.136 s | -4 % |
| nvfortran 26.9 | disk | 0.079 s | 0.084 s | -7 % |

## Many small datasets

100,000 datasets of one number, where the time is all in the metadata:

| Compiler | | HDFor | HDF5 library |
|---|---|---|---|
| gfortran 16.2 | write | 0.23 s | 0.77 s |
| gfortran 16.2 | read | 0.24 s | 0.84 s |
| nvfortran 26.9 | write | 0.41 s | 0.83 s |
| nvfortran 26.9 | read | 0.29 s | 0.90 s |

HDFor writes the metadata of a whole file at once, when it is closed; the library keeps its B-trees and heaps up to date at each
dataset.

## Finding names

10,000 names in a group of 100,000, with h5py for comparison (medians of 5):

| Group | HDFor | h5py 3.16 |
|---|---|---|
| symbol table, the older layout | 0.027 s | 1.75 s |
| fractal heap, the newer one | 0.027 s | 0.24 s |

## Parallel files

One file written by 7 ranks, each block owned by one rank in turn: HDFor (`mpi_store`, [Parallel files](./parallel)) against
parallel HDF5 2.3.0, the same datasets in the same program, `src/bench_mpi/hdfor_bench_mpi.F90`. Both create every dataset
on every rank and write it from its owner, by independent MPI-IO. gfortran 16.2 and Open MPI 5.0.11, medians of 21
repetitions, from a barrier to the barrier after `close`, 2026-12-16.

| Where | 77 MB | 615 MB | 2,305 MB |
|---|---|---|---|
| memory | 0.026 s, +1.3 % | 0.206 s, +1.6 % | 0.728 s, +4.2 % |
| disk | 0.019 s, -16.4 % | 0.155 s, -19.5 % | 0.590 s, -12.1 % |

The first version took three times as long as the library: `close` asked MPI-IO to put every byte on the disk twice
(`MPI_File_sync`), which the library does not do before closing a file. Not measured: more ranks than one machine has, a
parallel file system.

## Do it again

```bash
HDF5_ROOT=/opt/hdf5 bash scripts/bench.sh write                # gfortran; FAMILY=nvf for nvfortran
HDF5_ROOT=/opt/hdf5 bash scripts/bench.sh read
CELLS=1 SIZES=20000 HDF5_ROOT=/opt/hdf5 bash scripts/bench.sh write
bash scripts/bench_lookup.sh
HDF5_ROOT=/path/to/parallel/hdf5 bash scripts/bench_mpi.sh /dev/shm build/bench_mpi   # NP=7 ranks
```

`HDF5_ROOT` is an HDF5 with its Fortran modules, built by the same compiler: the images of
[fortran-toolchains](https://github.com/szaghi/fortran-toolchains) have one.
