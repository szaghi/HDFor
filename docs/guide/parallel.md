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
process writes with the same calls, byte by byte. What no rank writes, the padding of a chunk past the end of the dataset
and the elements no box reaches, is zeros: a collective write that leaves such gaps past the end of the file first extends
the file to its end, since Open MPI's collective write filled them with bytes of its own buffer
([#7](https://github.com/szaghi/HDFor/issues/7), [MPI-IO and file systems](./mpi-io#open-mpi-s-settings)).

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

## Writing while computing

The write of a declared dataset of one rank, in one piece, can be started and left to go on while the rank computes. The
program `docs/examples/mpi/hdfor_example_mpi_overlap.F90`, built and run by the MPI tests at every commit, writes a
checkpoint so. Every rank declares the blocks of every rank:

<<< @/examples/snippets/hdfor_example_mpi_overlap-declare.F90{fortran}

then starts the writes of its own blocks, computes from the field while MPI writes it, waits, and only then changes the
field:

<<< @/examples/snippets/hdfor_example_mpi_overlap-field.F90{fortran}

<<< @/examples/snippets/hdfor_example_mpi_overlap-overlap.F90{fortran}

By default HDFor does not copy the array (D18 of the [plan](https://github.com/szaghi/HDFor/issues/4)): MPI reads it
where it is, and it is the program's again only when `wait`, `flush` or `close` returns. Until then the rank must not
change it, free it, reallocate it or let it go out of scope. A change before `wait` is not detected: the file gets some of
the old values and some of the new.

Declare the array `asynchronous` and `target`:

- `asynchronous`, as MPI asks of the buffers of its non-blocking calls: the compiler keeps the reads and the stores of the
  array where the program puts them. A procedure that reads the array while the writes go on declares its dummy argument
  `asynchronous` too: the Fortran standard asks it of every scoping unit that refers to a variable while an asynchronous
  communication of it is pending.

  <<< @/examples/snippets/hdfor_example_mpi_overlap-fluxes.F90{fortran}

- `target`: HDFor keeps the address of the array after `write` returns, and the Fortran standard keeps it valid only for
  an actual argument that is a target. The compiler then also knows that `wait` may read the array, and moves no store of
  it before the wait.

::: warning A variable, not an expression
An expression given to `write` (`real(q, R4P)`, `2 * q(:,:,b)`, the result of a function) is a temporary of the compiler,
freed when `write` returns while MPI still reads it: the file gets whatever that memory holds by then, and no error says
so. HDFor cannot tell a temporary from a variable. Give an expression with `copy=.true.`, or put it in a variable first.
nvfortran 26.9 copies every array (see below), so the mistake goes unseen with it, and shows with gfortran or ifx.
:::

With `copy=.true.` HDFor copies the array when the call starts the write: the rank may change or free it at once, and
holds as much memory more as the bytes not yet written. The array then needs neither `asynchronous` nor `target`:

```fortran
call f%write(path_of(me, b), q(:,:,b), error, nonblocking=.true., copy=.true.) ! q may change at once
q = q + 0.1_R8P * flux
call f%wait(error)
```

A section that is not contiguous (`q(1,:,:,b)`), and every array on a big-endian machine, is copied whatever is asked:
its bytes are not those of the file as they lie in memory. Built with nvfortran 26.9, every array is copied, as with
`copy=.true.`: nvfortran hands on a section that is not contiguous as a temporary of its own, which looks contiguous and
is gone when the call returns, and the one declaration that would stop it breaks the arrays given as expressions (bugs B15
and B16 of [szaghi/HDFor#3](https://github.com/szaghi/HDFor/issues/3)). gfortran and ifx read the array in place.

The write goes by `MPI_File_iwrite_at`; `wait` completes the writes of this rank (each rank its own: it is not
collective), and `flush` and `close` do it too, before anything else. A write that failed is an error at `wait`, or at
`flush` and `close`, and the file is not finished, as when a write fails at once. Every other write is done before the
call returns, `nonblocking` or not: an attribute, a shared dataset (its writes are collective), a compressed dataset (its
chunks wait until `flush` or `close` anyway), a dataset not declared. The file is the same, byte for byte, as when the
writes are done at once.

The data of a declared dataset are written once: a second write of a dataset whose write is started is refused with
`HDF5_ERROR_EXISTS`, before any byte, as when its write is complete, and so is a box written through its handle. Two
writes of the same bytes both pending would not be ordered by MPI. A read of the file being written (`read`, and the calls
that look into what was written so far) completes first the writes this rank started, as `wait` does, and ends their
overlap; `hdfor_test_mpi_rewrite` checks both.

In a file of one process, written without `mpi_store`, `nonblocking=.true.` and `copy=.true.` are accepted and change
nothing: the write is done before the call returns, and `wait` has nothing to complete. The same program runs with MPI
and without it; only with `mpi_store` do the writes overlap the computation.

What it gains is measured by `hdfor_test_mpi_overlap`: each rank writes 64 MB, then computes as long as the writes at once
took, then waits; the ratio is that time over the computation alone, 1 when the writes are hidden entirely.

| Where | Ranks | Writes at once | In place (default): ratio | Copied (`copy=.true.`): ratio |
|---|---|---|---|---|
| one machine (WSL, the page cache), Open MPI 5.0.11 | 1 / 2 / 7 | 0.01 / 0.03 / 0.1 s | 1.02 / 1.04 / 1.06 (median of 10; 0.89 to 1.33, one run of 2.8) | 4.4 to 4.7 / 3.7 to 3.8 / 1.5 to 2.1 |
| SpaceHPC, Lustre, Open MPI 5.0.11 (PBS 201430) | 32 (1 node) | 1.8 to 2.6 s | 0.995, 1.004, 0.998 | 1.12, 1.19, 1.11 |
| SpaceHPC, Lustre, Open MPI 5.0.11 (PBS 201430) | 64 (2 nodes) | 2.0 to 2.6 s | 0.996, 1.007, 1.004 | 1.23, 1.14, 1.87 |

Two earlier runs of the same test (PBS 201428 and 201429) gave 0.998 to 1.079 in place, but for one run of 1.295, where
Lustre took 0.7 s more than the computation, and one whose computation alone was slowed (7.5 s for 2.8 s of writes): a
ratio is one measurement against another, on a machine shared with others.

In place, starting the writes takes 0.1 to 2 ms and the wait 0 to 24 ms: the writes are hidden. On one machine the runs
are short (10 to 100 ms) and the machine is shared: one run in ten is off.

The copy is the cost of `copy=.true.`: copying 64 MB into memory never used before (each page taken from the system)
takes 0.07 to 0.09 s on one machine, where the writes at once took 0.01 to 0.1 s; on SpaceHPC the copied writes took 0.3 to
1.8 s more than the computation (0.8 to 1.0 s in an earlier run, PBS 201260, on other nodes). The overlap needs an MPI library
whose `MPI_File_iwrite_at` returns before the write is done: Open MPI's (OMPIO) returns in 0.1 ms; Intel MPI 2021.19's,
on one machine, returns when the write is done, so nothing is hidden (ratio 2.0, the writes and then the computation).

## Data on the GPU

HDFor reads and writes memory of the host. A field on the GPU is copied to the host first, `!$acc update self` with
OpenACC: the codes HDFor serves keep that copy anyway (ADAM keeps its field on the host for its mesh refinement, and turns
it on the GPU into the layout of the file before copying it). The copy is small against the write: what a checkpoint
costs a GPU code is the time the GPU waits for the write, and with non-blocking writes it need not wait. The program
`docs/examples/mpi/hdfor_example_mpi_gpu.F90`, built and run by the MPI tests at every commit (on the GPU with nvfortran,
`-acc=gpu,host`, on the host otherwise), writes a checkpoint so. Its field has a ghost cell around each block, and is on
the GPU with its copy here:

<<< @/examples/snippets/hdfor_example_mpi_gpu-field.F90{fortran}

The steps change the field on the GPU, queued (`async`): the host goes on at once.

<<< @/examples/snippets/hdfor_example_mpi_gpu-relax.F90{fortran}

At the checkpoint the field is copied to the host, the next steps are queued, and only then the writes of the blocks are
started; `wait` for the writes, and for the GPU:

<<< @/examples/snippets/hdfor_example_mpi_gpu-checkpoint.F90{fortran}

The order matters. The interior of a block, without its ghost cells, is not contiguous: HDFor copies it when the write
starts (and nvfortran 26.9 copies every array, see above), and the copy is work of the host. Queued first, the steps run
while the host copies and MPI writes; started first, the GPU waits for the copies. This needs the steps to change the
field on the GPU only, not its copy on the host: so it is with OpenACC on a GPU of its own memory. On the host (no GPU, or
a compiler that reads the directives as comments) there is one field, and the steps come after the writes start, which
copied the blocks; so too with memory shared by the host and the GPU (nvfortran's `-gpu=mem:managed` or `mem:unified`),
where the steps would change the array that MPI reads. An array that is contiguous and not copied (with gfortran or ifx,
`nonblocking=.true.` reads it in place) is the program's again only after `wait`, as in [Writing while
computing](#writing-while-computing).

What it gains is measured by `hdfor_test_mpi_gpu` (`scripts/bench_gpu.sh`, `scripts/bench_gpu.slurm` on a cluster): each
rank owns 4 blocks; it writes them at once, then the steps are as many as last as long as those writes, timed alone; then
the checkpoint with the steps, both ways. The ratio is the time of the checkpoint with the steps over the steps alone, 1
when the checkpoint is hidden entirely.

| Where | Ranks | Writes at once | Writes started, then steps queued: ratio | Steps queued, then writes started: ratio |
|---|---|---|---|---|
| medooza, an A30 a rank, NFS 4, HPC-X Open MPI 5 (Slurm 1377424) | 1 | 0.150 s | 1.56 | 0.975 |
| medooza, an A30 a rank, NFS 4, HPC-X Open MPI 5 (Slurm 1377426) | 2 | 0.193 s | 1.39 | 1.09 |
| one machine, an RTX 4070 a rank, WSL (the page cache) | 1 | 0.056 s | 2.03 | 1.19 |
| one machine, an RTX 4070 a rank, WSL (the page cache) | 2 | 0.072 s | 1.90 | 1.20 |

Medians of 21 runs, nvfortran 26.9; on medooza 4 blocks of 192³ reals a rank (227 MB), on one machine of 160³ (131 MB).
Queued first, the checkpoint is hidden on medooza (0.975 with one rank, where the file system takes the writes into the
memory of the node: HDFor does not sync at `close`); on one machine the writes go to the page cache as fast as HDFor's
copies of the blocks, and the 0.2 above 1 is the copy to the host and those copies. Started first, the GPU waits for both:
1.4 to 2.0.

An array on the GPU can also be handed to MPI as it is (`!$acc host_data use_device`), with an MPI built for the GPU, as
NVIDIA's HPC-X is: Open MPI copies it to the host itself, by pieces. `src/bench_mpi/hdfor_bench_gpu_direct.F90` measures it
against `update self` and a write from the host (D20 of the [plan](https://github.com/szaghi/HDFor/issues/4)):

| Where | Ranks | From the host: `update self` and the write (of which `update self`) | From the GPU | GPU over host |
|---|---|---|---|---|
| medooza, an A30 a rank, NFS 4 (Slurm 1377424) | 1 | 0.113 s (0.029 s) | 0.071 s | 0.63 |
| medooza, an A30 a rank, NFS 4 (Slurm 1377426) | 2 | 0.252 s (0.028 s) | 0.193 s | 0.77 |
| one machine, an RTX 4070 a rank, WSL | 1 | 0.044 s (0.021 s) | 0.029 s | 0.66 |
| one machine, an RTX 4070 a rank, WSL | 2 | 0.073 s (0.029 s) | 0.052 s | 0.71 |

Medians of 21 writes of 256 MB a rank; every file read back right.

From the GPU the write takes 23 to 37 % less: more than the copy to the host alone. HDFor does not take arrays on the GPU
for now ([D20](./decisions#d20-5-6-device-buffers-handed-to-mpi-io)): it would need to know the memory of the GPU, and to gather the interiors of the blocks there, for a gain
that the overlap above already gives a checkpoint, the copy to the host included. A program that writes, without
overlap, an array on the GPU that is contiguous, with MPI-IO of its own, gains it today.

## The file system: hints and alignment

`mpi_store` takes what the HDF5 library's file access list gives for the file system:

```fortran
type(MPI_Info) :: info
call MPI_Info_create(info)
call MPI_Info_set(info, 'cb_buffer_size', '16777216')   ! hints, for the MPI-IO of the machine
call f%create('run.h5', error, store=mpi_store(comm, info=info%MPI_VAL, align=1048576, threshold=65536))
```

`info=` (MPI-IO hints), `align=` and `threshold=` (where pieces start), `gather=` (a rank's writes that follow one another
held and written as one) and `size_at_close=` (the size set before closing). Every rank gives the same values; without
them the file is the same, byte for byte. What each does, what the file system needs, and which settings of Open MPI are
safe on several nodes: [MPI-IO and file systems](./mpi-io).

### One file from several nodes

The ranks of a file of HDFor write bytes of their own, but a file system may cache pages, not bytes. Then two nodes that
write parts of one page can each send the other's part back as it was
([szaghi/HDFor#6](https://github.com/szaghi/HDFor/issues/6)). One node is always safe, and so is Lustre. On NFS, from
several nodes, write a file for each node or rank, keep Open MPI's lock (slow), or align every piece to the pages:
`mpi_store(comm, align=4096, threshold=1)` with `OMPI_MCA_fs_ufs_lock_algorithm=1`, if no dataset is shared. Never that
setting without the alignment. HDFor chooses nothing here: it does not know the file system or the nodes of its ranks.
The measurements, the locks and the best practice: [MPI-IO and file systems](./mpi-io#best-practice).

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

## Building

```bash
fobis build --mode tests-gnu-mpi          # gfortran and its MPI (mpif90)
fobis build --mode tests-nvf-mpi          # nvfortran and the MPI of the HPC SDK, OpenACC (-acc=gpu,host)
fobis build --mode tests-intel-mpi        # ifx and Intel MPI
bash scripts/run_tests.sh --exe-dir exe-mpi --np 7
```

`scripts/bench_mpi.sh` writes the same datasets with HDFor and with parallel HDF5, in the same program
(`HDF5_ROOT=/path/to/parallel/hdf5 bash scripts/bench_mpi.sh`); the numbers are in [Performance](./performance#parallel-files).

`scripts/bench_gpu.sh` times the checkpoint of [Data on the GPU](#data-on-the-gpu) with nvfortran
(`NP=2 bash scripts/bench_gpu.sh`; on a Slurm cluster `sbatch scripts/bench_gpu.slurm`).

The nvfortran mode builds the library and the programs with `-acc=gpu,host`: the library has no directive, but codes on
the GPU, ADAM among them, compile HDFor so, and the tests check it so; with no GPU the programs run on the host.

LFortran is left out of the MPI modes. With ifx the MPI mode compiles with `-assume nostd_mod_proc_name`: the
`-standard-semantics` of the other modes names module procedures as Intel MPI's `mpi_f08` was not compiled.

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
more at a multiple of 4096, the smaller ones where they fall, and so the chunk index and the start of the metadata; the file with hints alone that without, byte by byte; an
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

`src/tests_mpi/hdfor_test_mpi_holes.F90`, on the same ranks and compilers: after a first collective write, two shared
datasets in chunks, uncompressed, as the last data of the file, one whose last chunks reach past its end, one with rows no
rank writes; rank 0 reads every chunk raw: the bytes of no element written are zeros, and every rank reads the rows never
written as zeros. Before [#7](https://github.com/szaghi/HDFor/issues/7) was fixed it failed in 5 runs of 5 at 7 ranks
with `OMPI_MCA_fcoll=vulcan`: the elements no rank wrote read back as uninitialised memory, written by Open MPI's data
sieving ([open-mpi/ompi#15039](https://github.com/open-mpi/ompi/issues/15039)).

`src/tests_mpi/hdfor_test_mpi_overlap.F90`, on the same ranks and compilers: every rank writes its two datasets of 32 MB at
once, then with `nonblocking=.true.` while it computes as long, then `wait`, the array read in place and left as it is
until then; then with `copy=.true.` too, the array overwritten right after the writes start; then from a strided section
of a larger array, copied whatever is asked and overwritten at once; then in place, completed by `close` alone. Each file
must be the first, byte for byte. It prints the times (the writes at once, the computation, starting the writes, the wait,
the writes copied); with `HDFOR_TEST_OVERLAP_TIMING` the writes in place with the computation must take less than 1.3
times the computation alone, a check left out of the suite: on a loaded machine a time is not a result. The strided
section of 32 MB is the regression test of a crash with ifx, which packed it on its stack of 8 MB.

`src/tests_mpi/hdfor_test_mpi_rewrite.F90`, on the same ranks and compilers: every rank starts the writes of its three
datasets of 32 MB, then, before `wait`, writes each again from another array: at once over a write in place, started over
a write copied, and by a box through the handle; each is refused with `HDF5_ERROR_EXISTS`. Then it reads its first dataset
before `wait` (the values first written), waits and closes; rank 0 reads every dataset of every rank back, the values
first written. It is the regression test of a crash of 5.5: a read of the file being written copied the writer with the
requests of the writes started, and completed them through the copy; the `wait` that followed waited for requests freed
already, and the program died in `MPI_Wait` (gfortran, 1, 2 and 7 ranks, every run). Its read of 32 MB from the file being
written is also the regression test of a crash with ifx, which converted the bytes read on its stack of 8 MB.

`docs/examples/mpi/hdfor_example_mpi_overlap.F90`, the example of [Writing while computing](#writing-while-computing),
built and run with the MPI tests: rank 0 reads back every block of every rank as it was when its write started.

`src/tests_mpi/hdfor_test_mpi_gpu.F90`, on the same ranks and compilers, on the GPUs with nvfortran (`-acc=gpu,host`) and
on the host otherwise and with no GPU: the checkpoint of a field with ghost cells, the writes of the interiors started
while the steps go on (queued after them, and, on a GPU, before them), is byte for byte the file written at once from the
same values, and every rank reads its blocks back as they were copied; with `HDFOR_TEST_GPU_TIMING=1` the better ratio
must be below 1.3 (szaghi/HDFor#4 5.6). Its first runs with nvfortran and `-acc` found two bugs of nvfortran 26.9 (B17 and
B18 of [szaghi/HDFor#3](https://github.com/szaghi/HDFor/issues/3)): one made every rank of a restart read the metadata
again, built with `-acc`, which `hdfor_test_mpi_restart` now checks in that mode.

`docs/examples/mpi/hdfor_example_mpi_gpu.F90`, the example of [Data on the GPU](#data-on-the-gpu), built and run with
the MPI tests: each rank reads its blocks back as they were copied from the GPU.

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

## Not supported

A shared dataset that grows is not compressed, and the writes of a shared dataset are not non-blocking (they are
collective). No step of the [plan](https://github.com/szaghi/HDFor/issues/4) brings them; the HDF5 library does both
([Comparison](./comparison)).
