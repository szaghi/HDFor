---
title: A file while it is written
---

# A file while it is written

A run killed before its end, and a program that reads a file while another one writes it: what the writer does
for them, and what the reader sees.

## A program that may not reach the end

`flush` writes the metadata of what was written so far, and the superblock. From then on the file is a good one, even if the program is
killed: it holds exactly what was there at the last `flush`. The program goes on writing after it, and each `flush` leaves behind the
metadata of the one before, about 150 bytes for each dataset: one after every time step is fine, one after every dataset is not.

A file that cannot be finished, a write failed while writing (the disk full) or the program's own failure told with
`abandon`, does not get its superblock: `flush` or `close` returns the error, and no reader takes the file for a good one. A
write refused before any byte is written (another kind or shape) only returns its error: the file stays sound.

## Reading a file being written

A file open to be written, created or changed, is read as it is so far, before `close` and with no `flush`: `has` (and its
attributes), `dims`, `kind_of`, `names`, `attribute_names`, `link_target`, `read` and `read_allocatable` find what was
written, the datasets declared and growing too, their last chunks held in memory included. Nothing reaches the file: the
read builds, in memory, the image of the file that a flush would leave, from a copy of what the writer holds, and reads it.
A file read while it is written is byte for byte the file written without the reads.

```fortran
call f%create('run.h5', error)
call f%declare('/counts', 0_I8P, [0_I8P], error, max_dims=[HDF5_UNLIMITED])
d = f%dataset('/counts', error)
do step = 1, 100
   call f%append(d, cells(step), error)
   call f%read_allocatable('/counts', counts, error)   ! the counts of the steps so far
enddo
```

A read costs the image: the metadata of the file and a copy of the chunks held in memory (those of the datasets declared
compressed, and the last chunk of each one that grows), freed by the next call that writes. Read in a loop, it costs that
each time: what the program knows already is cheaper kept than read again. What the writer knows itself costs nothing:
`has`, `kind_of`, `dims` and `has(..., attribute=)` of the objects written or declared in this file (not through a soft
link, nor objects there before that did not change) are answered without the image.

In a file of several ranks a rank reads what it wrote itself, and the metadata, which every rank has: the chunks another
rank holds in memory are not in its image (they read as zeros), and what the others wrote reaches it when the file is
read again after `close`. A box through a handle (`read(d, x, start=)`) is read in a file open to be read.

## While another program writes it

::: info Not in version 1.0.0
`swmr=` and `refresh` are on the branch `main`, for the next release ([changelog](./changelog)).
:::

One program writes a file, others read it as it grows, as HDF5's single-writer, many-readers mode (SWMR), for monitoring a
run in place. The writer creates the file with `swmr=.true.` and flushes when its readers should see what it wrote; a reader
`refresh`es before it reads:

```fortran
call w%create('run.h5', error, swmr=.true.)                   ! the writer
call w%declare('/series', 0._R8P, [10_I8P, 0_I8P], error, max_dims=[10_I8P, HDF5_UNLIMITED])
d = w%dataset('/series', error)
do step = 1, steps
   call w%append(d, row, error)
   call w%flush(error)                                        ! readers see it now
enddo

call r%open('run.h5', error)                                  ! a reader, in another program
do
   call r%refresh(error)                                      ! what was flushed since
   call r%read_allocatable('/series', series, error)
enddo
```

- With `swmr=.true.` every object keeps its address from its first flush on: a later flush writes its new messages after the
  end, then its first block again in place to lead to them, as the HDF5 library keeps an object in SWMR mode; the superblock
  is of version 3, flagged as written with SWMR until `close`. h5py reads it as HDF5's SWMR reader
  (`h5py.File(name, 'r', libver='latest', swmr=True)`, then `dataset.refresh()`).
- `refresh` reads the superblock again and forgets what was read: paths read again lead to the state of the last flush. A
  read that meets a state being written fails (a checksum that does not match, a block past the end it knew, about once in
  a few thousand polls of a series flushed at every step): `refresh` and read again, as HDF5's SWMR reader retries its own
  reads; a file damaged fails every time.
- Nothing a flush left is written over but those first blocks, so a reader never reads a state that is not that of a flush.
  A flush writes the index of the chunks and the headers again after the end: a series flushed at every step takes room
  (68 kB a step for one series of rows of 10 integers); `compact` writes it again without what nothing uses.

`scripts/check_swmr.sh` runs a writer that grows a series 400 steps, flushing at each, and three readers polling it 1,000
times each, HDFor and h5py in SWMR mode with HDF5 1.14 and 2.0: every poll reads every row written so far, none a state it
cannot read; each sees the series grow at nearly every step. In a file of one rank. The reader can also be another
`hdf5_file` of the writing program, with gfortran, ifx and LFortran; a program built by nvfortran does not open a file it
has open already, so its reader is another program.
