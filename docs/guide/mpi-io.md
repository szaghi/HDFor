---
title: MPI-IO and file systems
---

# MPI-IO and file systems

A file of all the ranks ([Parallel files](./parallel)) is written through MPI-IO, and the same program can be safe or
not, fast or very slow, depending on the file system under it and on how the MPI library is set. This page says what HDFor
asks of MPI-IO, what each setting changes, what was measured on which file system, and what to choose. Every number has
the job or test it comes from; what was not measured is said so.

## Best practice

Answer two questions: do the ranks of the file run on **one node or several**, and **which file system** holds the file?

| Ranks | File system | Do | Never |
|---|---|---|---|
| one node | any | one file, any setting of this page; on a node's own disk, `size_at_close=.false.` | |
| several nodes | Lustre | one file, no lock needed; `align=` for compressed datasets; `size_at_close=.false.` | |
| several nodes | NFS | a file for each node, written by the ranks of that node (its own communicator), or for each rank: right, and the fastest by far | `lock_algorithm=1` without the alignment below |
| several nodes | NFS, one file, datasets owned by one rank each | `mpi_store(comm, align=4096, threshold=1)` with `OMPI_MCA_fs_ufs_lock_algorithm=1`: right, but on 4 nodes 14 to 200 times slower than a file for each rank | shared datasets in that file; `lock_algorithm=3` |
| several nodes | NFS, one file with shared datasets | Open MPI's default lock (right, but slow), or a parallel file system | `lock_algorithm=1` |
| several nodes | GPFS, BeeGFS, any other | check it first: [How to check a machine](#how-to-check-a-machine) | |

On several nodes always `export OMPI_MCA_sharedfp=individual` ([Open MPI's settings](#open-mpi-s-settings)).

With Open MPI, on any file system and any number of nodes, `export OMPI_MCA_fbtl_posix_write_datasieving=0`. Open MPI's
data sieving on writes is wrong: it can fill the bytes between the runs of a collective write with other bytes
([open-mpi/ompi#15039](https://github.com/open-mpi/ompi/issues/15039)). HDFor works around the case it meets
([#7](https://github.com/szaghi/HDFor/issues/7)), but not the case of a write over more than 64 MB. With the setting the
suite passes and writes the same bytes; what it costs in time was not measured.

What is behind each row:

- **One node.** Every file of the tests and benchmarks written by the ranks of one node was right, with any setting, on
  NFS and on local disks (MOTIOn's G4, 32 ranks, 21 runs of 21; the suite at 1, 2 and 7 ranks). The ranks share the
  node's page cache, so no rank can write back another's page as it was.
- **NFS, several nodes, no lock.** NFS clients cache pages, not bytes. Without a lock, a node writing part of a page reads
  the whole page, changes its part and writes the page back, with the other node's part as it was. HDFor's ranks write
  bytes of their own, but two ranks of two nodes can write parts of one page: the file reads back wrong at the boundaries
  of the nodes ([#6](https://github.com/szaghi/HDFor/issues/6)): 256 ranks of 4 nodes, values wrong on the ranks next to
  the boundaries (MOTIOn's G4, job 1374802); 2 nodes x 32, 141 to 2,007 datasets wrong in each of 3 runs (job 1375672).
  The HDF5 library fails the same way there (jobs 1375251, 1375349).
- **NFS, aligned.** With `align=4096, threshold=1` every piece a rank writes (data, each chunk, each chunk index, and the
  start of the metadata, which rank 0 writes) begins on a page of its own, so no page holds the bytes of two ranks. From
  2 nodes x 32, without the lock, plain and compressed files were right in 6 runs of 6 (jobs 1375690, 1375723). A
  shared dataset is not covered: its ranks write their parts side by side, in the same pages.
- **What the alignment costs.** Little in time, some room in compressed files: from 2 nodes x 32, without the lock, the
  aligned file was written as fast as the unaligned one, or faster, uncompressed, and up to 30 % slower compressed, by
  the median of 5 runs; the compressed file takes 22 % more room ([The alignment on NFS](#the-alignment-on-nfs)). The
  unaligned files, at those times, were damaged in every run. Against a file for each rank the cost is one file's, not
  the alignment's: on 4 nodes x 64 one file, aligned or not, waits on the server for tens of seconds in most runs, a file
  for each rank never did ([One file against a file for each rank](#one-file-against-a-file-for-each-rank)).
- **NFS, the default lock.** Right, as far as it was measured, and slow: it locks the whole file for every write, so the
  writes of all the ranks go one at a time ([Locks](#locks-on-nfs)).
- **Lustre.** Lustre keeps the caches of its clients coherent: one file from 2 nodes x 96 of ESA's SpaceHPC, without
  locks, was right in the three cases run: plain, compressed, and compressed aligned (PBS job 200000, one run each).
  There the size set before closing only costs: an `ftruncate` on every rank, half of `close` at 256 ranks with 102,400
  datasets (0.52 s of 1.10 s; [Performance](./performance#where-the-time-of-close-goes)).

## What HDFor asks of MPI-IO

| Call of HDFor | MPI-IO | Who |
|---|---|---|
| `create`, `open` | `MPI_File_open` (`create` deletes the file first, on rank 0) | every rank |
| `write` of an owned dataset | `MPI_File_write_at`, independent; held up to `gather=` bytes | its owner |
| `write(..., nonblocking=.true.)` of an owned dataset | `MPI_File_iwrite_at`, completed by `wait`, `flush` or `close` ([Writing while computing](./parallel#writing-while-computing)) | its owner |
| `write` of a shared dataset | `MPI_File_write_all` through an indexed view of the rank's elements | every rank |
| `write` of a shared dataset compressed | the parts of chunks sent to one rank (`MPI_Alltoallv`), then `MPI_File_write_at` of each chunk | its holder |
| metadata, at `flush` and `close` | `MPI_File_write_at` | rank 0 |
| `flush` | `MPI_File_sync`, then the superblock | every rank |
| `close` | `MPI_File_set_size` (unless `size_at_close=.false.`), `MPI_File_close` | every rank |
| `read` | rank 0 reads the metadata once and sends it; every rank reads its data by `MPI_File_read_at` | each rank |

Only shared datasets that are not compressed use a collective write. The collective reads and writes of MPI-IO gained
nothing on NFS ([#5](https://github.com/szaghi/HDFor/issues/5), T7), and a restart reads blocks a rank owns, which the
other ranks do not read.

## The store's options

`mpi_store(comm, info, align, threshold, gather, size_at_close)`, all but `comm` optional. Every rank gives the same
values, `align` and `threshold` 0 or more, or `create` and `open` fail on every rank.

| Option | Default | What it does | The file's bytes |
|---|---|---|---|
| `info=` | none | an MPI info object, its hints given to `MPI_File_open` (as `h5pset_fapl_mpio_f`); free it after `close` | the same |
| `align=` | none | bytes: every piece of at least `threshold` bytes starts at a multiple of them (as `h5pset_alignment_f`): the data of a dataset of one piece, each chunk, each chunk index, the start of the metadata | changed: empty space before each aligned piece, up to `align` bytes |
| `threshold=` | 1 | bytes: the smallest piece aligned; `1` aligns every piece, as NFS needs | with `align=` |
| `gather=` | none | bytes: the writes of a rank that follow one another in the file are held and go as one; written before any read, collective write, `flush` or `close`; a rank holds `gather` bytes more, and a write as large goes as it is | the same |
| `size_at_close=` | `.true.` | the size of the file set before `MPI_File_close`, as the HDF5 library does | the same |

Which hints count depends on the MPI-IO of the machine: ROMIO reads `cb_*`, `romio_*`, `striping_*`; Open MPI's OMPIO reads
some of them. Hints, gathering and their timings against the library: [Performance](./performance#parallel-files).

`size_at_close`: on NFS a change of size makes each node send what it holds of the file at once; without it the closes of
the ranks sent their pages one after the other, twice as long from two nodes on
([#5](https://github.com/szaghi/HDFor/issues/5)). On a node's own disk it costs: Open MPI sets the size by an `ftruncate`
on every rank, about 0.5 s a close with 64 ranks on xfs (job 1374448), and on Lustre about 2 ms a rank, 0.52 s at 256
ranks (job 200864). There give `size_at_close=.false.`: the file is the same.

## Open MPI's settings

Open MPI's MPI-IO (OMPIO) is set through environment variables. Those that matter for HDFor's files:

| Variable | Values | What it changes |
|---|---|---|
| `OMPI_MCA_fs_ufs_lock_algorithm` | `0` (default), `1`, `2`, `3` | how OMPIO locks a file on a file system that is not parallel (NFS): `0` decides by the file system, and on NFS locks as `2`; `1` never locks; `2` locks the whole file for each write; `3` locks the bytes written. [Locks on NFS](#locks-on-nfs) |
| `OMPI_MCA_sharedfp` | `individual` | OMPIO opens a shared file pointer at every `MPI_File_open`, which HDFor never uses. On ranks of several nodes it takes `lockedfile`, whose locks on NFS once waited 13 minutes (job 1374335); `individual` takes no lock. |
| `OMPI_MCA_fcoll` | `vulcan`, `individual`, `dynamic`, `dynamic_gen2` | how a collective write is split among the ranks; unless told, OMPIO picks one by the write: `vulcan` from 4 ranks on, on a local disk. `vulcan` writes through the data sieving below, `individual` does not. |
| `OMPI_MCA_fbtl_posix_write_datasieving` | `1` (default), `0` | a collective write whose runs are separated by small gaps (4096 bytes on average at most) is done as one read and one write of the whole range. The read stops at the end of the file, and the rest of the buffer is written uninitialised: the gaps past the end of the file get process memory, such as the padding of the edge chunks of a shared dataset and its elements no rank writes. HDFor extends the file over such a write before it, so those gaps are zeros with this setting either way ([#7](https://github.com/szaghi/HDFor/issues/7)). A range of more than `fbtl_posix_max_tmpbuf_size` (64 MB) is done in pieces, and every piece after the first skips its read: its gaps get the previous piece's bytes, **over data already in the file**. HDFor does not cover that case. It was reproduced with the limit lowered to 8 KiB, not at 64 MB. `0` turns data sieving off: the suite passes and writes the same files. Reported, with a patch: [open-mpi/ompi#15039](https://github.com/open-mpi/ompi/issues/15039). |
| `OMPI_MCA_io` | `ompio` (default), `romio341` | ROMIO instead of OMPIO. On NFS ROMIO locks around its writes: 140 MB did not finish in 20 minutes. |

The jobs on medooza also set `OMPI_MCA_coll_hcoll_enable=0` (the cluster's template); what it does to the files was not
measured. Intel MPI (ROMIO) is tested by the suite on one machine only; there its `MPI_File_iwrite_at` (2021.19) returns
only when the write is done, so a non-blocking write overlaps nothing: the files are right, the time is that of the writes
and then of the computation ([Writing while computing](/guide/parallel#writing-while-computing)). Open MPI's OMPIO returns
at once; its ROMIO (`OMPI_MCA_io=romio341`) was not measured. MPICH is not tested.

### Locks on NFS

Measured on medooza's NFS 4 (an Isilon), Open MPI 5.0.11, MOTIOn's checkpoint (blocks of 6 compressed fields of 24³
reals), every rank's system calls timed by `scripts/posix_trace.c` ([#6](https://github.com/szaghi/HDFor/issues/6) T3,
jobs 1375762, 1375807, 1375867, 1375875):

| Lock | 1 node x 64, 1 block a rank | 4 nodes x 64 | The file |
|---|---|---|---|
| `0` (default) | 487 s: 898 writes in 0.16 s, up to 336 s waiting for the lock | 852 s; twice the blocks not done in 40 minutes | right |
| `1` (never) | 216 s, of which one close waited 210 s for the server | 146 s | **damaged** on several nodes |
| `2` (whole file) | 307 s, 236 s in locks | | right |
| `3` (bytes written) | 3.5 s | 12.5 s | right when it ended; **hung** in 2 of 4 runs of 10 blocks a rank, with no error |

Larger files with the default lock: 1.1 GB from 2 nodes x 32 took more than 14 minutes (job 1374325), 1.7 GB from 4
nodes did not finish in 65 minutes (job 1374817). The time follows the number of writes, not the bytes. `3` would be the setting to use, if it did not hang.

### The alignment on NFS

What `align=4096, threshold=1` costs, and gives, on medooza's NFS: 2 nodes x 32, without the lock
(`lock_algorithm=1`), `hdfor_bench_nodes` at `5d85945` (MOTIOn's checkpoint: per block 2 small datasets and 6 fields of
24³ reals, one chunk each), the four cases in turn, 5 runs each (job 1376450, 2026-12-20). The time of the write, from a
barrier to the barrier after `close`, in seconds:

| Blocks a rank | Data | Unaligned: median (least) | Aligned: median (least) | Datasets wrong, unaligned | Aligned | Size, unaligned → aligned |
|---|---|---|---|---|---|---|
| 10 | plain | 2.23 (1.89) | 1.56 (1.51) | 140 to 229 of 5,120, every run | 0, every run | 425.5 → 430.7 MB |
| 10 | compressed | 2.09 (1.76) | 2.72 (2.26) | 2,007 to 2,137 of 5,120, every run | 0, every run | 43.8 → 53.4 MB |
| 40 | plain | 6.06 (4.97) | 4.90 (3.96) | 14 to 182 of 20,480, every run | 0, every run | 1,702 → 1,723 MB |
| 40 | compressed | 6.96 (6.47) | 7.86 (6.71) | 6,185 to 7,678 of 20,480, every run | 0, every run | 175.3 → 213.6 MB |

Some runs stalled on the server, aligned or not (in 5 of the 8 cases, 12 to 142 s, against 2 to 8 s for the others): the
medians are hardly moved by them. MOTIOn's G4 (job 1374818, 4 nodes x 64, `threshold=1`, the version before
[#6](https://github.com/szaghi/HDFor/issues/6) F3) measured the aligned file in 93 and 137 s against 1.4 to 3.2 s for a file
of each rank: two runs, which stalls such as these explain as well as a cost of the alignment.
The default lock was not run in this job: its times are in [Locks on NFS](#locks-on-nfs).

On 4 nodes x 64, the same bench at `0ba675e`, 10 blocks a rank (20,480 datasets), 7 runs a case (job 1376560,
2026-12-20):

| Data | Unaligned: median (least) | Aligned: median (least) | Datasets wrong, unaligned | Aligned | Size, unaligned → aligned |
|---|---|---|---|---|---|
| plain | 108.2 (5.68) | 5.55 (4.95) | 193 to 368, every run | 0, every run | 1,702 → 1,723 MB |
| compressed | 8.01 (6.92) | 14.21 (10.31) | 8,087 to 11,695, every run | 0, every run | 175.3 → 213.6 MB |

The aligned file was right in 14 runs of 14 and the unaligned one damaged in 14 of 14. The server stalled more often than
on 2 nodes: 11 runs of 28 took 45 to 231 s, aligned or not (the plain unaligned file in 5 of its 7: its median is a
stall's). Without them the aligned compressed file took 10 to 15 s (5 runs of 7), and the plain one 5 to 6 s (4 of 7); G4's 93 and 137 s
are among the stalls. The waits are not the alignment's: the unaligned file has them as often.

### One file against a file for each rank

MOTIOn's G4 compared one file with a file for each rank. `hdfor_bench_nodes` with `ALIGN -1` writes the same datasets to a
file for each rank, by HDFor alone (no MPI-IO). 4 nodes x 64 of medooza's NFS, `lock_algorithm=1`, 10 blocks a rank, the
four cases in turn, 7 runs each (job 1376940, 2026-12-20); the write, from a barrier to the barrier after `close`, in
seconds:

| Data | A file for each rank: median (least, most) | One file aligned: median (least, most) | Datasets wrong |
|---|---|---|---|
| plain | 1.07 (1.06, 1.49) | 15.5 (9.99, 231) | 0 in every run of both |
| compressed | 0.42 (0.38, 0.57) | 85.6 (15.6, 274) | 0 in every run of both |

No run of the files of the ranks waited: 14 of 14 took 1.5 s or less. The one file did in 9 of its 14 runs, 41 to 274 s,
and even its quickest runs took 10 to 16 s. So the long waits seen on several nodes of NFS come with
one file shared by the nodes, aligned or not, and G4's verdict stands: on medooza's NFS, from 4 nodes, one file costs 14 to
200 times a file for each rank. Where the time goes (the closes of the ranks, the size set before them, the server
reconciling the pages of 4 clients) was not traced. In this job the aligned compressed file waited more often (6 runs of
7) than in job 1376560 (2 of 7), where it did not follow a run of the files of the ranks; two jobs cannot tell whether the
order or the load of the server made the difference.

## The file systems measured

| File system | Where | One node | Several nodes |
|---|---|---|---|
| local disk (xfs, tmpfs) | WSL box, medooza's nodes | right; `size_at_close=.false.` saves ~0.5 s a close at 64 ranks | — |
| NFS 4 (Isilon) | medooza, `/ifs` | right with any lock | default lock: right, slow; no lock: damaged, but right with `align=4096, threshold=1` and no shared dataset, though 14 to 200 times slower than a file for each rank on 4 nodes; a file for each rank: right and fastest |
| Lustre | ESA SpaceHPC | — | no lock: right in every case; compressed and aligned (`align=4096`) 5 times faster than unaligned (10.1 s against 53.3 s, 4 blocks a rank, one run) |
| GPFS, BeeGFS, others | — | not measured | not measured |

On NFS one rank's `close` stalls now and then: its POSIX `close()` waits for the server 15 to 266 s, whatever the settings
(jobs 1374668, 1374697, 1374721). It is the server, not the program: the other ranks' closes take 0.0001 s.

## How to check a machine

Before trusting one file from several nodes on a file system not in the table, write it and read it back:

```bash
fobis build --mode tests-gnu-mpi
HDFOR_TEST_NODES_BLOCKS=10 HDFOR_TEST_OUTPUT=/path/on/the/file/system/ \
  srun -N 2 --ntasks-per-node=32 exe-mpi/hdfor_test_mpi_nodes
```

`hdfor_test_mpi_nodes` writes MOTIOn's checkpoint to one file in four forms (plain and compressed, with and without
`align=4096, threshold=1`), then every rank reads its datasets back, bit by bit. It prints the nodes it ran on; it fails
if one dataset differs. `HDFOR_TEST_NODES_ALIGNED=1` writes only the aligned forms. Run it three times at least: the
damage depends on timing. On medooza's NFS without the lock the unaligned forms failed in 3 runs of 3.

The tools of the diagnosis, in `scripts/`:

- `map_damage.py REFERENCE DAMAGED`: the pages where a file differs from the same file written on one node, each laid
  against the structures of the file and the rank and node that wrote them. `--ranks-per-node N` says how ranks map
  to nodes.
- `map_damage.py --pages FILE`: the pages that hold the bytes of two nodes, from the map of a file alone, with no race to
  wait for. A file with none is safe on NFS without the lock.
- `posix_trace.c`: preloaded (`LD_PRELOAD`), it times every rank's system calls on the files whose name matches
  `HDFOR_TRACE_MATCH`, one table a rank in `HDFOR_TRACE_DIR`; `trace_summary.py` sums them per file and opening. It is how
  the lock and the close were seen waiting.
- `src/bench_mpi/hdfor_bench_nodes.F90`: the same checkpoint, timed: `hdfor_bench_nodes FILE BLOCKS [ALIGN [LEVEL]]`;
  `hdfor_bench_nodes_h5.F90` writes it with parallel HDF5.

## Known issues

- Fixed: [#7](https://github.com/szaghi/HDFor/issues/7). Open MPI's data sieving on writes (under `fcoll=vulcan`) left
  uninitialised memory in the padding of the edge chunks of a shared dataset, and in its elements no rank wrote. Such
  elements read back wrong, and the file differed from run to run. HDFor now extends the file before a collective write
  that leaves gaps past its end (`hdfor_test_mpi_holes`).
- Open, in Open MPI: [open-mpi/ompi#15039](https://github.com/open-mpi/ompi/issues/15039). The same data sieving, over a
  range of more than 64 MB, writes stale bytes into the gaps inside the file. Set
  `OMPI_MCA_fbtl_posix_write_datasieving=0` ([Open MPI's settings](#open-mpi-s-settings)).
