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
  nothing writes nothing. A dataset that is not declared cannot be written in a file of several ranks, text included:
  text is declared with a text as model, whose length is that of every text of the dataset
  (`declare('/names', repeat(' ', 32), [n], error, owner=r)`). With nvfortran 26.9 a model of a length known only at run
  time goes as a variable: `mold = repeat(' ', length)`, then `declare(..., mold, ...)`; `repeat(' ', length)` given
  directly arrives with length 1, and the writes that follow are refused (szaghi/HDFor#3).
- **`create`, `flush` and `close` are collective**: every rank calls them. There the ranks agree first.
- **Rank 0 lays out and writes the metadata**, at `flush` and `close`, and gives every rank where each object went.

## Shared datasets

A dataset of every rank, each writing its part, as a grid cut among the ranks: it is declared shared, by every rank, and
written through its handle, by every rank together. Each rank writes its box (`start`, the shape of its array or `count`);
a rank with nothing to write calls the same write with `count=0`. The boxes go to the file in one collective write
(`MPI_File_write_all`), each rank's elements where they belong, however the grid is cut: the file is the one a single
process writes with the same calls, byte by byte.

```fortran
call f%declare('/pressure', 0._R8P, [nx, ny, nz], error, shared=.true.)   ! every rank
d = f%dataset('/pressure', error)
call f%write(d, block, error, start=[i0, j0, k0])                          ! every rank, its block, together
```

A shared dataset grows as an owned one, declared with `max_dims`: every rank appends a step, its part of it, with `start`
for its place in the dimensions that do not grow; the step is added once, every rank's part written in it together. Its
chunks are placed when it is declared and when it grows, the same on every rank, and its index is written at `flush` and
`close`: a time series of a grid cut among the ranks, as VTKHDF writes it.

```fortran
call f%declare('/steps/pressure', 0._R8P, [nx, ny, nz, 0_I8P], error, shared=.true., &
               max_dims=[nx, ny, nz, HDF5_UNLIMITED])
d = f%dataset('/steps/pressure', error)
do step = 1, steps
   call f%append(d, block, error, start=[i0, j0, k0])   ! every rank, its block of the step
   call f%flush(error)                                    ! every rank: the steps so far, readable
enddo
```

The rules of declaration hold: every rank declares it, with the same arguments, no `owner`. Every write is collective:
every rank makes the same writes of a shared dataset, in the same order. A rank whose box is refused (outside the dataset,
another kind) still joins the write, with nothing, and gets its error; the others write theirs, and the file stays sound.
Shared datasets are not of text, nor written whole, and do not grow if compressed: each is refused by name.

A shared dataset is compressed when it is declared with `compression=`, as an owned one. Then its writes are not
collective: each rank writes its boxes when it likes, as many as it likes, and a rank with none writes nothing. Each rank
keeps the chunks its boxes reach, as an owner keeps those of its datasets; a chunk it fills whole is compressed at once.
At `flush` and `close` the parts of a chunk that several ranks hold go to the first of them (`MPI_Alltoallv`), which
compresses it; the sizes go round the ranks, every rank places every chunk the same way, the rank that holds a chunk writes
it, and rank 0 writes the index. A box that cuts chunks costs what the ranks send each other then: the parts of those
chunks, uncompressed. Boxes aligned to the chunks send nothing.

```fortran
call f%declare('/pressure', 0._R8P, [nx, ny, nz], error, shared=.true., compression=6)   ! every rank
d = f%dataset('/pressure', error)
call f%write(d, block, error, start=[i0, j0, k0])   ! each rank, its blocks, when it likes
call f%close(error)                                 ! every rank: the chunks gathered, compressed, written
```

A chunk complete at a `flush` is final: a box that reaches it later is refused on its rank. One that is not complete is
written as it is, zeros where no rank wrote, and stays open: the boxes that come after the `flush` complete it, and the next
`flush` or `close` writes it again, elsewhere. If boxes of two ranks overlap, a chunk one of them wrote whole wins, else
one rank's elements do; which one is not said. A compressed shared dataset does not grow: its chunks would move at every
`flush`.

## Compression

A dataset declared with `compression=` is compressed by its owner when it writes it. Its size is not known before, so the
owner keeps the chunks, compressed, each in its own allocation and no more, until `flush` or `close`. There the sizes go
round the ranks, every rank places every chunk the same way, the owner writes its chunks and rank 0 their index with the
metadata. A compressed dataset must be written by the `flush` or `close` that follows its declaration: if it is not, that
`flush` or `close` is an error on every rank.

## Errors

An error is returned at once to the rank that made it. What it does to the file depends on what failed, not on the
number of ranks:

- a write refused before any byte is written (a rank that does not own the dataset, another kind or shape) leaves the
  file sound: the rank has the error, and may write again; a dataset never written reads as zeros;
- a write that fails while writing (the disk full), and a declaration refused or different on one rank (the ranks compare a
  hash of what they declared before anything is written), leave the file not finished: at the next `flush` or `close`
  every rank gets an error, and no rank waits for another.

A file that is not finished has no superblock, and no HDF5 tool takes it for a good one.

The writes of rank 0 at `flush` and `close` can fail too, the disk full: the ranks agree again once the metadata are
written, once they are in the file, and after the superblock, so that every rank gets the error and the superblock is
written only after what it leads to (`hdfor_test_mpi_unfinished`).

A failure that HDFor cannot see, in the program's own work, is told with `abandon`: any rank may call it, alone, and the
next `flush` or `close` fails on every rank, the file left without its superblock.

```fortran
if (failed) call f%abandon(error)  ! this rank only
call f%close(error)                ! every rank: an error on every rank
```

## `flush` and `close`

`flush` writes the metadata, asks MPI-IO to put every byte on the file system (`MPI_File_sync`), then writes the
superblock: after it, the file is whole even if the program dies, and other programs read it. One sync a flush, before the
superblock, keeps the order: the superblock never leads to metadata not yet on the disk; the superblock itself reaches the
disk with the next sync, so a crash of the machine leaves the file whole, as at this flush or at the one before. `close` does
the same without the sync, as the MPI-IO driver of the HDF5 library (`H5FD__mpio_flush`: it does not sync a file that is
closed right after): the sync costs as much as writing the file again, and `MPI_File_close` follows.

## The file system: hints and alignment

`mpi_store` takes what the HDF5 library's file access list gives for the file system:

```fortran
type(MPI_Info) :: info
call MPI_Info_create(info)
call MPI_Info_set(info, 'cb_buffer_size', '16777216')   ! hints, for the MPI-IO of the machine
call f%create('run.h5', error, store=mpi_store(comm, info=info%MPI_VAL, align=1048576, threshold=65536))
```

- `info=`: an MPI info object, its hints given to `MPI_File_open` (`h5pset_fapl_mpio_f`). Which hints count depends on
  the MPI-IO of the machine (ROMIO's `cb_*`, `romio_*`, `striping_*`; Open MPI's OMPIO reads some of them). The store
  keeps the object: free it after the file is closed. Hints change no byte of the file.
- `align=`: bytes; the data of a dataset of one piece, and each chunk, of at least `threshold=` bytes (1 unless told)
  start at a multiple of them (`h5pset_alignment_f`), so that a rank's write begins on a stripe of the file system, or a
  block of its server, and no two ranks share one. So do the chunk index of each dataset in chunks, which rank 0 writes
  after the chunks of their owner, and the start of the metadata, which rank 0 writes after the data of all: with
  `threshold=1` no page of the file holds the bytes of two ranks, but in a shared dataset, whose parts the ranks write
  side by side. The space before an aligned piece is left empty: with
  pieces just above `threshold` the file grows by up to `align` bytes each.

- `gather=`: bytes; the writes of a rank that follow one another in the file are held, up to that many bytes, and go to
  the file system as one: a block of a few datasets owned by a rank becomes one large write instead of one per dataset.
  What is held is written before any read, collective write, `flush` or `close`; the file is the same, byte for byte,
  and a rank holds `gather` bytes more. A write as large as `gather` or larger goes as it is.

Every rank gives the same alignment; an alignment below 0, or one that differs on a rank, is an error on every rank at
`create` or `open`. Without the options the file is the same, byte for byte.

### One file from several nodes: where it is safe

The ranks of a file of HDFor write bytes of their own. But a file system may cache pages, not bytes: then two nodes that
write parts of one page can each send the other's part back as it was ([szaghi/HDFor#6](https://github.com/szaghi/HDFor/issues/6)).
Measured, 2026-12-19:

| Where | One file from the ranks of several nodes | Measured on |
|---|---|---|
| One node, any file system | right | MOTIOn's G4, 32 ranks, 21 runs of 21; this suite |
| Lustre, no lock in MPI-IO | right; compressed data aligned with `align=4096` written 5 times faster | ESA SpaceHPC, 2 nodes x 96, 3 cases (PBS job 200000) |
| NFS, a file for each rank | right | every job of #6 |
| NFS, OMPIO's lock (its default there) | right, as far as it went; too slow: 1.7 GB not done in 65 minutes on 4 nodes | medooza, job 1374817 |
| NFS, no lock (`OMPI_MCA_fs_ufs_lock_algorithm=1`) | **damaged**, at the pages two nodes write | medooza, 4 nodes x 64 (jobs 1374802, 1375117) |
| NFS, no lock, `align=4096, threshold=1` | right, uncompressed and compressed, since #6 F3 aligns the chunk indexes and the metadata (before it, compressed **damaged**) | medooza, 2 nodes x 32, 3 runs of 3 (job 1375690; before: 1374818, 1375117, 1375672) |

Parallel HDF5 is no safer on NFS without the lock: in the same case its contiguous file read back wrong in every dataset,
and its chunked file could not be written or hung (jobs 1375251, 1375349). HDFor chooses nothing here: it does not know the
file system or the nodes of its ranks. Open MPI locks on NFS unless told not to. So on NFS, from several nodes, write a
file for each rank, keep the lock, or align every piece to the pages: `mpi_store(comm, align=4096, threshold=1)`, with
`OMPI_MCA_fs_ufs_lock_algorithm=1`, if no dataset is shared; never that setting without the alignment.

### On NFS

NFS is not a parallel file system, and Open MPI's MPI-IO (OMPIO) is careful with it, for HDFor and the HDF5 library alike.
Measured on an NFS 4 server (Isilon), 64 ranks of two nodes, Open MPI 5.0.11:

- OMPIO locks every write on NFS (`fs_ufs_lock_algorithm` 0): 1.1 GB took more than 14 minutes. **Keep the locks across
  nodes**: `OMPI_MCA_fs_ufs_lock_algorithm=1` (never lock) is fast, and it is not safe there. The ranks of a file of HDFor
  write bytes of their own, but NFS clients cache pages, and two ranks on different nodes can write bytes of the same page:
  without the locks, 256 ranks of four nodes wrote a file read back with wrong values on the ranks at the boundaries of the
  nodes (127, 128, 191, 255), and a compressed one with a chunk whose checksum did not match (MOTIOn's G4, job 1374802,
  2026-12-19); the same program on one node was right in 21 runs of 21. On one node, and for files of one rank each, it
  is safe. Aligning every rank's data to the pages makes it safe when nothing else shares a page: with `align=4096` the
  uncompressed file was right in 2 runs of 2, the compressed one damaged in both, its chunk index and its chunks read back
  wrong on the ranks of the second node (job 1374818): the chunk index of each dataset was written by rank 0 right after
  the chunks, on the page of the last one (#6 T2, jobs 1375117 and 1375183: every damaged page holds the bytes of two
  nodes). Since #6 F3 the index and the start of the metadata are aligned too: with `align=4096, threshold=1` no page holds
  the bytes of two ranks, and both files were right in 3 runs of 3 from 2 nodes x 32 (job 1375690). With the locks, the
  same 1.7 GB did not finish in 65 minutes (job 1374817). On medooza's NFS, write one file from the ranks of one node, a
  file for each rank, or one file aligned to the pages with `threshold=1`.
- Why the lock is so slow ([#6](https://github.com/szaghi/HDFor/issues/6) T3, every rank's system calls timed by
  `scripts/posix_trace.c`, MOTIOn's checkpoint of 1 block a rank, compressed): OMPIO's default (0) on NFS locks the
  whole file for each write, as `lock_algorithm=2` does, so the writes of all the ranks go one at a time. 64 ranks of one
  node made 898 writes (4.4 MB) in 487 s: 0.16 s writing, up to 336 s waiting for the lock (`2`: 307 s); 256 ranks of four
  nodes, 3,586 writes in 852 s, and twice the blocks did not end in 40 minutes. The time follows the writes, not the
  bytes. Locking only the bytes written (`lock_algorithm=3`) made the same calls in 3.5 s and 12.5 s, and every file that
  it finished was right, from 2 and 4 nodes; but 2 of its 4 runs of 10 blocks a rank hung, with no error (jobs
  1375762, 1375807, 1375867, 1375875). It is not a setting to use.
- Every `MPI_File_open` opens a shared file pointer, which neither writer uses; on ranks of several nodes it locks a file
  next to the data (`sharedfp/lockedfile`), and once waited 13 minutes there. `export OMPI_MCA_sharedfp=individual` takes
  no lock.
- ROMIO (`OMPI_MCA_io=romio341`) locks around its writes on NFS: 140 MB did not finish in 20 minutes.
- `close` sets the size of a file written to its end before `MPI_File_close`, as the library does: on NFS a change of size
  makes each node send what it holds of the file at once; without it the closes of the ranks sent it one after the other,
  twice as long from two nodes on ([szaghi/HDFor#5](https://github.com/szaghi/HDFor/issues/5)). It costs on a node's own
  disk (Open MPI sets the size by an `ftruncate` on every rank: ~0.5 s a close with 64 ranks on xfs): a program that knows
  its files are local gives `mpi_store(comm, size_at_close=.false.)`. The file is the same, byte for byte, either way;
  every rank gives the same value, or `create` fails on every rank.

## What is checked

`src/tests_mpi/hdfor_test_mpi_owned.F90`, on 1, 2 and 7 ranks with gfortran and Open MPI, nvfortran and its MPI, ifx and
Intel MPI:

- the file of all the ranks holds, value by value and bit by bit, what each rank writes in a file of its own, and every
  judge reads it (h5py with HDF5 1.14 and 2.0, pyfive);
- a rank with nothing to write is accepted;
- a write by a rank that does not own the dataset is refused on that rank and leaves the file sound; a declaration that
  differs on one rank is an error on every rank, in 20 runs of 20, the slowest in 1.5 s;
- with `HDFOR_TEST_LARGE=1`, a file of 4.8 GB, 18 datasets of 256 MiB: every value read back, and the peak memory of a
  rank below two datasets, its array and the MPI library: no copy.

`src/tests_mpi/hdfor_test_mpi_deflate.F90`, on the same ranks and compilers:

- the compressed file reads, bit by bit, as the same datasets written without compression, through a `flush` between them,
  and every judge reads it;
- it is the size of the compressed files of the ranks put together, within 1 %;
- a compressed dataset that its owner never writes is an error on every rank at `close`;
- with `HDFOR_TEST_LARGE=1`, 6 compressed datasets of 256 MiB: the memory of a rank grows by less than 1.25 datasets,
  its array and its chunks compressed: no copy of the data.

`src/tests_mpi/hdfor_test_mpi_align.F90`, on the same ranks and compilers: with hints and an alignment of 4096 bytes
from 1024, every value of owned, shared, growing and compressed datasets read back; every piece and chunk of 1024 bytes or
more at a multiple of 4096, the smaller ones where they fall; the file with hints alone that without, byte by byte; an
alignment below 0, or different on a rank, refused on every rank; gathered by 64 kB, by less than a block and by 1 MiB with
alignment, the files those of the same calls without gathering, byte by byte, and a block read back by its rank while held
is the one it wrote.

`src/tests_mpi/hdfor_test_mpi_restart.F90`, on 1, 2 and 7 ranks with the same compilers: a file written by 3 ranks
(blocks owned by them, some compressed, attributes, a group of 21 groups, a shared dataset) read by all the ranks, each its own
blocks and its box of the shared dataset, every value as written; the bytes every rank but 0 reads from the system while it
opens the file and reads its blocks are those of its data, within 512 bytes (without the metadata sent by rank 0 each
read 140 kB more), while rank 0 reads the metadata; a file that is not an HDF5 one, and no file, are an error on every rank.

`src/tests_mpi/hdfor_test_mpi_shared_deflate.F90`, on the same ranks and compilers: shared datasets compressed, written by
boxes that are whole chunks, that cut chunks (a chunk then holds the elements of several ranks), one chunk for the whole
dataset, chunks across the boxes along another dimension, two boxes a rank, the boxes of the first and last ranks only, and
a `flush` between the halves of every box: each reads equal, bit by bit, to the same boxes written uncompressed, and every
rank reads its boxes back; a compressed shared dataset that grows, and a box that reaches a chunk complete at a `flush`,
are refused.

`src/tests_mpi/hdfor_test_mpi_nodes.F90`, on the same ranks and compilers, and on the nodes of a cluster: every rank
writes MOTIOn's checkpoint (blocks of 6 fields of 24³ reals, each with its origin and spacing, owned by their rank) to one
file, plain and compressed, without alignment and with `align=4096`; then each rank opens each file alone and reads its
datasets back, bit by bit. It prints the nodes it ran on, and keeps the files with `HDFOR_TEST_OUTPUT`;
`HDFOR_TEST_NODES_BLOCKS` sets the blocks of a rank (2 unless told). On one node every file is right. On 2 nodes x 32 of
medooza's NFS, without OMPIO's lock and 10 blocks a rank, the version before the fix of
[#6](https://github.com/szaghi/HDFor/issues/6) F3 failed in 3 runs of 3 (job 1375672): 141 to 229 datasets of the plain
file read back wrong, at the ranks next to the boundary of the nodes, and 2,007 of the compressed file and 1,872 to 1,920 of
the compressed file aligned, on every rank of the second node; the plain file aligned was right. Every page that differed
from the file written on one node held the bytes of both nodes. `scripts/map_damage.py --pages FILE` lists those pages from
the map of a file alone, with no race to wait for: in the compressed file aligned it found 1,920 of them, the 1,920 pages
that differed in two of the runs.

## Building

```bash
fobis build --mode tests-gnu-mpi          # gfortran and its MPI (mpif90)
fobis build --mode tests-nvf-mpi          # nvfortran and the MPI of the HPC SDK
fobis build --mode tests-intel-mpi        # ifx and Intel MPI
bash scripts/run_tests.sh --exe-dir exe-mpi --np 7
```

`scripts/bench_mpi.sh` writes the same datasets with HDFor and with parallel HDF5, in the same program
(`HDF5_ROOT=/path/to/parallel/hdf5 bash scripts/bench_mpi.sh`); the numbers are in [Performance](./performance#parallel-files).

LFortran is left out of the MPI modes. With ifx the MPI mode compiles with `-assume nostd_mod_proc_name`: the
`-standard-semantics` of the other modes names module procedures as Intel MPI's `mpi_f08` was not compiled.

## Restarts: reading together

A file is read by the ranks together with the same store: `open(name, error, store=mpi_store(comm))` on every rank. Then
each rank reads what it wants, its own blocks or its own box of a shared dataset, as a restart does after the blocks were
distributed again: the file may have been written by another number of ranks, or by one.

```fortran
call f%open('run.h5', error, store=mpi_store(comm))   ! every rank
do b = 1, blocks
   if (owner_of(b) == me) call f%read(name_of(b), block(b), error)
enddo
d = f%dataset('/field', error)                         ! a shared dataset: each rank its box
call f%read(d, box, error, start=first_of(me))
call f%close(error)                                    ! every rank
```

Rank 0 alone reads the metadata of the file, once: `open` walks it all there, the groups, the headers, the indexes of the
chunks and the attributes, and sends what it read to every rank, which reads it from memory after, until `close`. The other
ranks read only their data, by independent MPI-IO: no two ranks read the same metadata from the file system, and no rank
waits for another after `open`. The ranks need not read the same objects, nor in the same order, nor as many.

What it costs: rank 0 reads all the metadata of the file, even of objects no rank will read, and every rank holds it in
memory while the file is open, up to 1 GiB (past that, the ranks that need the rest read it themselves). Collective reads
are not used: they would need the same calls on every rank, which a restart of blocks owned by ranks does not make, and
collective writes gained nothing on NFS ([szaghi/HDFor#5](https://github.com/szaghi/HDFor/issues/5), T7). A file that is
not an HDF5 one is an error on every rank.

## Changing a file together

A file that exists is changed by the ranks together, as one written by them: `open(name, error, action='readwrite',
store=mpi_store(comm))` on every rank. What is added follows the rules above; a dataset there before that grows is shared by
the ranks (its chunks stay where they are, the new ones are placed by every rank alike), so each rank extends it and writes
its part, together, as VTKFortran continues a time series written by its ranks. A compressed one does not grow so (a shared
dataset that grows is not compressed). What a rank reads while the file is changed is what it wrote, and what was there.

```fortran
call f%open('series.h5', error, action='readwrite', store=mpi_store(comm))
d = f%dataset('/columns', error)                      ! there before: shared by the ranks
call f%extend(d, [4_I8P, columns + ranks], error)
call f%write(d, my_column, error, start=[1_I8P, columns + me + 1])
call f%close(error)
```

## Not yet

Compressed shared datasets that grow, and writing while computing, come in the next steps of the
[plan](https://github.com/szaghi/HDFor/issues/4).
