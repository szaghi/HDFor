---
title: Performance
---

# Performance

In short: written and read in one program by both, the same datasets take HDFor 86 to 97 % of the time of the HDF5 library
2.3.0 when they are large, 36 to 70 % when they are 100,000 small ones (HDFor writes the metadata of a file at once), and 65
to 93 % from 7 MPI ranks into one file; on clusters the file system decides more than either library
([MPI-IO and file systems](./mpi-io)). The figure is drawn by `scripts/figures.py` from the tables below, with gfortran.

<div class="hdfor-figure">

![The time of HDFor against the HDF5 library 2.3.0 in the same program: 0.92 to 0.95 for large datasets, 0.36 and 0.39 for 100,000 small ones, 0.65 and 0.93 for one file from 7 MPI ranks](/figures/speed.svg){.light-only}
![The time of HDFor against the HDF5 library 2.3.0 in the same program: 0.92 to 0.95 for large datasets, 0.36 and 0.39 for 100,000 small ones, 0.65 and 0.93 for one file from 7 MPI ranks](/figures/speed-dark.svg){.dark-only}

</div>

HDFor against the HDF5 library (2.3.0), in one program that does the same with each in turn, `src/bench/hdfor_bench.F90`. A file
holds blocks of 5 datasets of 38 x 38 x 38 reals of 8 bytes, contiguous. Times are from the opening of the file to its closing,
medians of 21 repetitions, one process, on a workstation (16 threads, WSL2), in the images of
[fortran-toolchains](https://github.com/szaghi/fortran-toolchains) `gnu-16.2` and `nvhpc-26.9` (HDF5 2.3.0 built by the same
compiler), the branch `main` of 2026-12-25. Memory is `/dev/shm`, disk the file system of WSL2 (ext4) through a bind mount.

## Writing

| Compiler | Where | 70 MB | 562 MB | 2,195 MB |
|---|---|---|---|---|
| gfortran 16.2 | memory | 0.018 s, -14 % | 0.152 s, -13 % | 0.618 s, -9 % |
| gfortran 16.2 | disk | 0.024 s, -8 % | 0.194 s, -5 % | 1.167 s, -7 % |
| nvfortran 26.9 | memory | 0.023 s, -11 % | 0.197 s, -5 % | 0.692 s, -12 % |
| nvfortran 26.9 | disk | 0.031 s, -4 % | 0.256 s, -3 % | 1.376 s, -4 % |

The time of HDFor, and its difference from that of the library. The files are written without waiting for the disk, which is given
the time to finish before each one. Without that wait the times on disk double and change from run to run, because one file pays
for the one before; the differences then go from -31 % to +10 %, and say nothing about either library.

## Reading

562 MB, 1,280 datasets, the file in the page cache:

| Compiler | Where | HDFor | HDF5 library | Difference |
|---|---|---|---|---|
| gfortran 16.2 | memory | 0.118 s | 0.129 s | -8 % |
| gfortran 16.2 | disk | 0.081 s | 0.085 s | -6 % |
| nvfortran 26.9 | memory | 0.121 s | 0.125 s | -3 % |
| nvfortran 26.9 | disk | 0.089 s | 0.093 s | -4 % |

## Many small datasets

100,000 datasets of one number, where the time is all in the metadata:

| Compiler | | HDFor | HDF5 library |
|---|---|---|---|
| gfortran 16.2 | write | 0.32 s | 0.82 s |
| gfortran 16.2 | read | 0.31 s | 0.86 s |
| nvfortran 26.9 | write | 0.67 s | 0.96 s |
| nvfortran 26.9 | read | 0.48 s | 1.26 s |

HDFor writes the metadata of a whole file at once, when it is closed; the library keeps its B-trees and heaps up to date at each
dataset. In memory; these times move with the machine from one run to the next, the library's as much as HDFor's: with
gfortran, the releases 0.8, 0.9, 1.0 and `main` took 0.26 to 0.40 s against the library's 0.70 to 1.16 s, in the same runs,
HDFor 30 to 43 % of the library at every one.

## Finding names

10,000 names in a group of 100,000, with h5py for comparison (medians of 5):

| Group | HDFor | h5py 3.16 |
|---|---|---|
| symbol table, the older layout | 0.027 s | 1.75 s |
| fractal heap, the newer one | 0.027 s | 0.24 s |

## Parallel files

One file written by 7 ranks, each block owned by one rank in turn: HDFor (`mpi_store`, [Parallel files](./parallel)) against
parallel HDF5 2.3.0, the same datasets in the same program, `src/bench_mpi/hdfor_bench_mpi.F90`. Both create every dataset
on every rank and write it from its owner, by independent MPI-IO. gfortran 16.2 and Open MPI 5.0.11, in the image
`gnu-16.2` (parallel HDF5 2.3.0), the branch `main` of 2026-12-25, medians of 21 repetitions, from a barrier to the barrier
after `close`.

| Where | 77 MB | 615 MB | 2,305 MB |
|---|---|---|---|
| memory | 0.023 s, -7.9 % | 0.160 s, -5.6 % | 0.603 s, -5.9 % |
| disk | 0.020 s, -27.6 % | 0.144 s, -35.0 % | 0.616 s, -50.6 % |

On disk the library's times spread more than HDFor's: at 2,305 MB its median is 1.25 s and its fastest run 0.70 s, HDFor's
0.62 and 0.49 s; compared by their fastest runs, HDFor is 31 % faster there. The run of 2026-12-16 gave +1 to +4 % in memory
and -12 to -20 % on disk.

The first version took three times as long as the library: `close` asked MPI-IO to put every byte on the disk twice
(`MPI_File_sync`), which the library does not do before closing a file. Not measured: more ranks than one machine has, a
parallel file system.

### A time series of a shared grid

As VTKFortran writes in parallel: a grid of 64³ cells cut among 7 ranks along its last dimension, 5 fields, each a dataset
that grows by a step, every rank appending its slab of every field at every step (`declare` with `shared=.true.` and
`max_dims`, then `append` through the handle). Parallel HDF5 2.3.0 writes the same datasets with the same chunks (VTKFortran's,
1 MiB: whole planes of a step), `h5dset_extent_f` and a collective hyperslab at each step, in the same program,
`src/bench_mpi/hdfor_bench_series.F90`; with a flush after each step (`flush`, `h5fflush_f`) or only `close`. gfortran 16.2
and Open MPI 5.0.11, the same image and branch, medians of 21 repetitions, 2026-12-25; the times of HDFor, and how much it
is slower (+) or faster (-) than the library.

| Where | 84 MB, 8 steps | 671 MB, 64 steps | 2,517 MB, 240 steps |
|---|---|---|---|
| memory | 0.054 s, -30.9 % | 0.399 s, -27.3 % | 1.507 s, -27.9 % |
| disk | 0.033 s, -9.8 % | 0.243 s, -7.3 % | 1.429 s, -63.3 % |
| memory, a flush a step | 0.035 s, -10.3 % | 0.403 s, -25.1 % | 1.476 s, -27.1 % |
| disk, a flush a step | 0.089 s, -13.9 % | 1.179 s, -11.8 % | 4.791 s, -11.4 % |

The -63.3 % is the library's spread again: its median 3.89 s, its fastest run 1.96 s, HDFor's 1.43 and 1.36 s (-30 % by the
fastest runs). The run of 2026-12-18 gave -23 to -36 % on disk without flushes, -8 to -13 % with.

Two changes came from it. A shared dataset that grows took the chunks of 64 kB of one that a single rank writes; its index,
written again at each flush, then grew with the square of the steps: 276 MB of indexes for 240 steps, and +47 % on disk. It
now takes 1 MB, as VTKFortran asks. And a flush synced the file twice, before and after the superblock; once, before it,
keeps the superblock from leading to metadata not yet on the disk ([Parallel files](./parallel#flush-and-close)), and took
the smallest series from +24 % to -10 %. Without `chunk_dims`, as VTKFortran gives them, HDFor chooses the same chunks.

### Parallel file systems

The same blocks with the options of the file system ([Parallel files](./parallel#the-file-system-hints-and-alignment)),
given to both writers alike but gathering, which the library has not: MPI-IO hints (`cb_buffer_size=16777216`,
`romio_cb_write=enable`, `striping_unit=1048576`), the data of 64 kB or more aligned to 1 MiB, and HDFor gathering a rank's
writes that follow one another up to 4 MiB. On the disk of one machine (ext4), 7 ranks, medians of 11, 2026-12-25; the times
of HDFor, and how much it is slower (+) or faster (-) than the library with the same hints and alignment.

| Options | 77 MB | 615 MB |
|---|---|---|
| none | 0.023 s, -18.3 % | 0.163 s, -23.6 % |
| hints | 0.022 s, -19.9 % | 0.160 s, -23.9 % |
| aligned | 0.023 s, -26.5 % | 0.164 s, -32.9 % |
| aligned, hints | 0.022 s, -31.6 % | 0.158 s, -32.9 % |
| aligned, hints, gathered | 0.018 s, -37.8 % | 0.126 s, -42.7 % |
| gathered | 0.018 s, -28.0 % | 0.118 s, -37.5 % |

On one disk, alignment and hints change little: the page cache takes the writes as they come. Gathering takes 28 % off
HDFor's time at 615 MB (0.163 to 0.118 s): 5 writes of a block become one. `scripts/bench_mpi.slurm` runs the same on a cluster, in a Slurm
job.

On a cluster, 64 ranks of two nodes writing on NFS 4 (medooza's `/ifs`, an Isilon), Open MPI 5.0.11 (OMPIO), 140 and 560 MB
with the same blocks, medians of 11, 2026-12-18, both writers without OMPIO's locks (`fs_ufs_lock_algorithm=1`): times, not
files to keep, since without the locks a file written from several nodes can be wrong where their ranks' bytes share a page
([MPI-IO and file systems](./mpi-io#locks-on-nfs)). HDFor was **twice as slow** as the library, whatever the options (job
1374386), until it set the size of the file before closing it, as the library does ([szaghi/HDFor#5](https://github.com/szaghi/HDFor/issues/5);
now: job 1374408):

| Options | 140 MB, before | 560 MB, before | 140 MB, now | 560 MB, now |
|---|---|---|---|---|
| none | 3.57 s, +103 % | 30.2 s, +521 % | 1.17 s, -21 % | 1.90 s, -61 % |
| hints | 3.43 s, +102 % | 11.5 s, +96 % | 1.28 s, -18 % | 1.87 s, -63 % |
| aligned | 3.63 s, +36 % | 10.6 s, +126 % | 1.01 s, -5 % | 2.34 s, -20 % |
| aligned, hints | 3.19 s, +114 % | 10.2 s, +135 % | 1.05 s, -6 % | 2.37 s, -24 % |
| aligned, hints, gathered | 3.26 s, +170 % | 10.4 s, +141 % | 1.09 s, -3 % | 2.20 s, -28 % |

The writes take as long as the library's: they go to the nodes' memory. On NFS what a node holds goes to the server when the
file is closed, or before, when its size changes. The library sets the size (`MPI_File_set_size`) before it closes, and the
nodes send their data at once; HDFor closed without it, and the 64 closes sent the data rank after rank: 3 to 4.5 s against
0.004 s for the library's closes (the system calls of both traced, job 1374406). A program of MPI-IO alone in the same
calls is as slow, whatever the order, the layout or the start of the file. Now HDFor sets the size to the end of the file
before `MPI_File_close`: its closes take less than a second. It costs on a node's own disk: there the size set is an
`ftruncate` on every rank (Open MPI's OMPIO), ~0.55 s a close with 64 ranks on xfs, and HDFor went from 0.08 to 0.63 s at
140 MB (the library 0.42 s, as it always sets it; job 1374448). `mpi_store(comm, size_at_close=.false.)` leaves it out, for
files on a local disk. On one node both take as long (+0.5 %, 32 ranks, before);
with one rank on each of two nodes HDFor was already faster (-66 %). Both writers see a rare stall of one rank's close
there, 15 to 127 s, outside the medians.

### Metadata at scale

The metadata of many datasets: 400 datasets a rank (80 blocks of 5), on 4 nodes of medooza, 32 ranks (8 a node, 12,800
datasets) and 256 (64 a node, 102,400 datasets), NFS 4, HDFor alone: parallel HDF5 2.3 failed there, its creates refused
with "incorrect metadata checksum after all read attempts" in the B-tree of the names of a group (job 1374614), metadata
read back stale through NFS. The ranks wait for each other before `close` (a barrier in the bench), so that `close` is the
close alone.

Every rank used to lay out the whole metadata at `close`, though rank 0 alone writes it: 64 ranks of a node doing the same
work at once. Now rank 0 lays it out alone and sends every rank the address of each object (102,401 numbers at 102,400
datasets). On one machine, 102,400 datasets of 8 bytes: `close` took 0.083 s with 1 rank, 0.160 s with 8 and 0.609 s
with 16 (its 16 threads); with rank 0 alone, 16 ranks take 0.180 s against 0.247 s before (both with the barrier).

On medooza, 102,400 datasets of 8 bytes at 256 ranks against 12,800 at 32, `close` of the slowest rank in seconds, 11
repetitions (jobs 1374721 and 1374833, 2026-12-19):

| | 32 ranks, median | 32, least | 256, median | 256, least | 256 against 32, least |
|---|---|---|---|---|---|
| every rank lays out | 0.094 | 0.088 | 58.2 | 1.63 | x18.5 |
| rank 0 alone | 0.095 | 0.088 | 2.1 | 1.56 | x17.7 |

The layout was not what grows: one rank closes 102,400 datasets in 0.083 s, layout included. What grows is Open MPI setting the
size of the file before the close (`MPI_File_set_size`, an `ftruncate` on every rank, each a call to the NFS server): its
slowest rank waits 0.85 to 1.2 s there at 256 ranks, 0.03 s at 32 (the system calls traced, job 1374697). Without it the
ranks' closes send their pages one after the other, slower still
([szaghi/HDFor#5](https://github.com/szaghi/HDFor/issues/5)). The first goal of the plan, a `close` that grows less than 8
times from 32 ranks to 256 with the datasets, was not met on medooza's NFS; it was then restated, against the time of one rank
([D11](./decisions#d11-5-7-s-gate-what-rank-0-is-no-bottleneck-means) to [D16](./decisions#d16-5-7-closed-on-what-part-2-gives)),
and step 5.7 closed on the times the end of this page gives.

On NFS one rank's `close` stalls now and then: its POSIX `close()` waits for the server 15 to 266 s, at 32 ranks and at 256,
with the size of the file set before closing it or not, with 0.8 MB of data or 419 MB (jobs 1374668, 1374697, 1374721);
the other ranks' take 0.0001 s. At 256 ranks it hit 3 runs of 5: the medians there are the stalls', and the minima the
writer's. With data, `close` is what NFS takes to receive it: at 256 ranks and 419 MB in 102,400 pieces of 4 kB, 1.3 s at
the least, 30 s and more at the median.

On Lustre the same: ESA SpaceHPC, 4 nodes, 32 ranks (8 a node) and 256 (64 a node), 400 datasets a rank (`CELLS=8`), Open
MPI 5.0.11 over TCP, `close` of the slowest rank, medians of 11 (PBS jobs 200649, 200659, 200663, 2026-12-20):

| | 32 ranks | 256 ranks | 256 against 32 |
|---|---|---|---|
| close, the size set before it | 0.075 to 0.088 s | 1.21 to 1.55 s | x15 to x18 |
| close, without it (`size_at_close=.false.`) | 0.044 s | 0.90 s | x20 |
| close, 32 ranks a node at both (1 node, 8 nodes) | 0.096 s | 1.06 s | x11 |
| declare | 0.069 s | 1.92 s (1.22 at 32 a node) | x28 (x18) |

The gate is not met there either, and not because of NFS: the system's `close()` takes 0.01 s at most on every rank
(the system calls traced, job 200660). One rank on one machine runs 7.7 times the instructions for 8 times the datasets
(callgrind), and its `close` and `declare` take 10.6 times as long. Where the time of `close` goes is measured below.
Parallel HDF5 2.3 in the same job (built there: ADAM's copy needs a newer glibc) wrote the 102,400 datasets in 76.3 s
against HDFor's 6.3 s, its collective creates in its writes, but closed in 0.36 s against HDFor's 1.59 s; at 32 ranks HDFor
took 1.06 s, the library 1.85 s. The gate of 5.4 was then split: 5.4 is met (not slower than the library), and building
the metadata in parts became step 5.7 of [szaghi/HDFor#4](https://github.com/szaghi/HDFor/issues/4), done since: below.

### Where the time of `close` goes

Each phase of `close` timed on every rank, by timers added for the purpose and not kept (the patch is in szaghi/HDFor#4's
report of 2026-12-21); the phases add up to the bench's own time of `close`. The same bench on the same Lustre, 32 ranks a
node, `close` of the slowest rank, medians of 11 (PBS jobs 200864, 200865, 200866, 2026-12-21):

| | 32 ranks, 12,800 datasets | 256 ranks, 102,400 | 32 ranks, 102,400 (one node) | 1 rank, 102,400 |
|---|---|---|---|---|
| `close` | 0.058 s | 1.104 s | 0.582 s | 0.230 s |
| `close`, `size_at_close=.false.` | 0.042 s | 0.588 s | 0.535 s | |
| rank 0 lays out the metadata | 0.020 s | 0.212 s | 0.199 s | 0.191 s |
| `MPI_File_set_size` | 0.016 s | 0.517 s | 0.030 s | 0.002 s |
| the records of the datasets freed | 0.007 s | 0.306 s | 0.304 s | 0.030 s |
| `MPI_File_close` | 0.012 s | 0.016 s | 0.012 s | 0.002 s |

Three costs, and none is the messages: the broadcast of the addresses adds 0.03 s at 256 ranks.

- **The size set before closing grows with the ranks.** Open MPI runs `MPI_File_set_size` as an `ftruncate` of the same
  file on every rank (`ompi/mca/fs/base/fs_base_file_set_size.c`), about 2 ms a rank here. On Lustre it buys nothing (it
  is for NFS, [#5](https://github.com/szaghi/HDFor/issues/5)): `size_at_close=.false.` halves `close` at 256 ranks, and
  the file is the same, byte for byte (`hdfor_test_mpi_align`).
- **Rank 0's layout grows with the datasets, whatever the ranks:** 0.19 to 0.21 s for 102,400 datasets on 1, 32 or 256
  ranks, while the others wait for it in the broadcast.
- **The records freed grow with the datasets, and ten times more on a node of 32 ranks than on one rank alone.** Every
  rank holds the record of every dataset of the file, about ten allocated pieces each, and 32 ranks free 102,400 each at
  once.

Without the size set, `close` at 256 ranks takes 0.05 s more than 32 ranks holding as many datasets: the ranks no longer
count, the datasets do. Step 5.7 took it from there: the layout made in parts, and each rank holding the full records of its own
datasets only.

The headers of the datasets are now encoded by their owners, and sent to rank 0, which copies them where they go and writes
the metadata in one block: the file is the same, byte for byte. Measured the same way (PBS jobs 201010 and 201017),
`close` with `size_at_close=.false.` takes 0.038 s at 32 ranks (0.042 before) and 0.595 s at 256 (0.588): the gather of
about 20 MB to rank 0 over TCP costs what the encoding cost it. Written each by its owner, in one collective write, the
headers took longer still (0.672 s at 256 ranks): 102,400 small pieces from 256 ranks. Rank 0 is left with the index of
the links of the group, 0.08 s for 102,400 links, and every rank with the records of all the datasets to free.

Each of those records was 1,064 bytes, 360 of them for the chunks, which a dataset in one piece does not have: they are now
held apart, in an array of the file, and the record of a dataset in one piece is about 700 bytes. One rank writing 102,400
datasets of one cell needs 215 MB at most instead of 273. On one node of the same cluster, the same 102,400 datasets
(`size_at_close=.false.`, medians of 11, both versions in PBS job 201100):

| | before | records lighter |
|---|---|---|
| 1 rank, `declare` | 0.554 s | 0.477 s |
| 1 rank, `close` | 0.233 s | 0.210 s |
| 32 ranks, `declare` | 1.003 s | 0.748 s |
| 32 ranks, `close` | 0.372 s | 0.306 s |

The 32 ranks of a node still take longer than one rank alone, 1.57 times for `declare` and 1.46 for `close` (1.81 and
1.60 before): each still keeps, and frees, a record of every dataset of the file. On 8 nodes, 32 ranks a node (PBS job
201030, both versions): 256 ranks `declare` 1.292 -> 0.986 s and `close` 0.600 -> 0.496 s, one rank 0.543 -> 0.462 s and
0.230 -> 0.207 s; 256 ranks take 2.13 and 2.40 times one rank (2.38 and 2.61 before).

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
qsub -l select=8:ncpus=96:mpiprocs=32 -l place=scatter:excl -v DIRECTORY=/lustre/...,HDF5_ROOT=/path/to/parallel/hdf5 \
  scripts/bench_mpi.pbs                          # a PBS cluster: 32 and 256 ranks, 32 a node, 400 datasets a rank
```

`HDF5_ROOT` is an HDF5 with its Fortran modules, built by the same compiler: the images of
[fortran-toolchains](https://github.com/szaghi/fortran-toolchains) have one.
