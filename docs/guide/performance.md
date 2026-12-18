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

### A time series of a shared grid

As VTKFortran writes in parallel: a grid of 64³ cells cut among 7 ranks along its last dimension, 5 fields, each a dataset
that grows by a step, every rank appending its slab of every field at every step (`declare` with `shared=.true.` and
`max_dims`, then `append` through the handle). Parallel HDF5 2.3.0 writes the same datasets with the same chunks (VTKFortran's,
1 MiB: whole planes of a step), `h5dset_extent_f` and a collective hyperslab at each step, in the same program,
`src/bench_mpi/hdfor_bench_series.F90`; with a flush after each step (`flush`, `h5fflush_f`) or only `close`. gfortran 16.2
and Open MPI 5.0.11, medians of 21 repetitions, 2026-12-18; the times of HDFor, and how much it is slower (+) or faster (-)
than the library.

| Where | 84 MB, 8 steps | 671 MB, 64 steps | 2,517 MB, 240 steps |
|---|---|---|---|
| memory | 0.043 s, -26.0 % | 0.503 s, -32.1 % | 1.840 s, -30.8 % |
| disk | 0.036 s, -22.9 % | 0.433 s, -35.5 % | 1.118 s, -28.6 % |
| memory, a flush a step | 0.046 s, -17.2 % | 0.460 s, -30.2 % | 1.157 s, -20.6 % |
| disk, a flush a step | 0.108 s, -10.5 % | 1.321 s, -8.3 % | 4.984 s, -13.0 % |

Two changes came from it. A shared dataset that grows took the chunks of 64 kB of one that a single rank writes; its index,
written again at each flush, then grew with the square of the steps: 276 MB of indexes for 240 steps, and +47 % on disk. It
now takes 1 MB, as VTKFortran asks. And a flush synced the file twice, before and after the superblock; once, before it,
keeps the superblock from leading to metadata not yet on the disk ([Parallel files](./parallel#flush-and-close)), and took
the smallest series from +24 % to -10 %. Without `chunk_dims`, as VTKFortran gives them, HDFor chooses the same chunks.

### Parallel file systems

The same blocks with the options of the file system ([Parallel files](./parallel#the-file-system-hints-and-alignment)),
given to both writers alike but gathering, which the library has not: MPI-IO hints (`cb_buffer_size=16777216`, `cb_nodes`,
`romio_cb_write=enable`, `striping_unit=1048576`), the data of 64 kB or more aligned to 1 MiB, and HDFor gathering a rank's
writes that follow one another up to 4 MiB. On the disk of one machine (ext4), 7 ranks, medians of 11, 2026-12-18; the times
of HDFor, and how much it is slower (+) or faster (-) than the library with the same hints and alignment.

| Options | 77 MB | 615 MB |
|---|---|---|
| none | 0.022 s, -12.7 % | 0.162 s, -23.8 % |
| hints | 0.021 s, -21.6 % | 0.176 s, -12.5 % |
| aligned | 0.023 s, -20.3 % | 0.163 s, -28.9 % |
| aligned, hints | 0.023 s, -25.3 % | 0.176 s, -22.4 % |
| aligned, hints, gathered | 0.021 s, -32.3 % | 0.144 s, -35.7 % |
| gathered | 0.021 s, -22.4 % | 0.147 s, -26.9 % |

On one disk, alignment and hints change little: the page cache takes the writes as they come. Gathering takes 9 % off
HDFor's time at 615 MB: 5 writes of a block become one. `scripts/bench_mpi.slurm` runs the same on a cluster, in a Slurm
job.

On a cluster, 64 ranks of two nodes writing on NFS 4 (medooza's `/ifs`, an Isilon), Open MPI 5.0.11 (OMPIO), 140 and 560 MB
with the same blocks, medians of 11, 2026-12-18 (job 1374386); HDFor is **slower** than the library:

| Options | 140 MB | 560 MB |
|---|---|---|
| none | 3.57 s, +103 % | 30.2 s, +521 % |
| hints | 3.43 s, +102 % | 11.5 s, +96 % |
| aligned | 3.63 s, +36 % | 10.6 s, +126 % |
| aligned, hints | 3.19 s, +114 % | 10.2 s, +135 % |
| aligned, hints, gathered | 3.26 s, +170 % | 10.4 s, +141 % |

The options do not move HDFor's time there. The writes take as long as the library's (they go to the nodes' memory); the
difference is in `MPI_File_close`, which on NFS sends to the server what each node holds: 1.6 to 4.1 s for HDFor, against
about 1.2 s for the library's whole `close`. With 32 ranks of one node, or one rank on each of two, HDFor is level with the
library or faster (+4 %, -62 %, 140 MB, 3 repetitions). Why the close of HDFor's file costs more on two NFS clients is not
known yet: not the small writes of rank 0, not pages shared by the two nodes (aligned, the same), not the number of writes
(gathered, the same), not their order. The investigation goes on in [szaghi/HDFor#4](https://github.com/szaghi/HDFor/issues/4).

## Do it again

```bash
HDF5_ROOT=/opt/hdf5 bash scripts/bench.sh write                # gfortran; FAMILY=nvf for nvfortran
HDF5_ROOT=/opt/hdf5 FLUSH=1 bash scripts/bench_series.sh       # the time series of a shared grid, a flush a step
HDF5_ROOT=/opt/hdf5 bash scripts/bench.sh read
CELLS=1 SIZES=20000 HDF5_ROOT=/opt/hdf5 bash scripts/bench.sh write
bash scripts/bench_lookup.sh
HDF5_ROOT=/path/to/parallel/hdf5 bash scripts/bench_mpi.sh /dev/shm build/bench_mpi   # NP=7 ranks
ALIGN=1048576 THRESHOLD=65536 GATHER=4194304 HINTS=cb_buffer_size=16777216 \
  HDF5_ROOT=/path/to/parallel/hdf5 bash scripts/bench_mpi.sh build/bench_mpi            # the file system's options
sbatch scripts/bench_mpi.slurm /path/on/the/parallel/file/system                       # on a cluster, 2 x 32 ranks
```

`HDF5_ROOT` is an HDF5 with its Fortran modules, built by the same compiler: the images of
[fortran-toolchains](https://github.com/szaghi/fortran-toolchains) have one.
