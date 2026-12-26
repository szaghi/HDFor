---
title: Writing a file
---

# Writing a file

<<< @/examples/snippets/write_file-write.F90{fortran}

`create` makes a file, replacing an old one of the same name; `write` takes the path of a dataset and a variable of any of the six
kinds and rank 0 to 7, logical, complex (rank 0 to 6), or text; tables, sequences and references have calls of their own,
below. The dataset has the kind and the shape of the variable; a section of an array is written as it is
seen. A dataset is written once: to write it again is an error; to replace it, `delete` it and write it again
([Deleting, moving, compacting](./changing#deleting-moving-compacting)).

Read back, the field is the one written:

<<< @/examples/output/write_file.txt{text}

| Method | What it does |
|---|---|
| `create(filename)` | creates a file, to write it |
| `write(path, x)` | writes a dataset, and makes the groups of its path |
| `write(path, x, attribute=name)` | writes an attribute of the object at the path |
| `write(path, x, compression=level)` | writes a dataset [compressed](./compression) |
| `create_group(path)` | makes a group, for one that stays empty; with `track_order=.true.`, one that keeps the order of its links |
| `flush()` | makes readable what was written so far |
| `close()` | writes the metadata and closes the file |

Kinds beyond the six numbers, links and other files, changing a file and a file while it is written have pages
of their own: [Writing kinds](./writing-kinds), [Links and other files](./elsewhere), [Changing a file](./changing),
[A file while it is written](./live).

## Groups and attributes

<<< @/examples/snippets/write_groups-write.F90{fortran}

A group is made by the first path that names it. An attribute belongs to an object that is already there, a group or a dataset, and
takes any kind and rank; with its name and shape it must fit in 64 kB, and a larger one is an error: make it a dataset.

<<< @/examples/output/write_groups.txt{text}

## Declaring a dataset before its data

`declare` adds a dataset whose data come later: its kind is that of a number given as a model, its dimensions those given, the
fastest first. `write` then puts the data in the place kept for them.

```fortran
call f%declare('/pressure', 0._R8P, [nx, ny, nz], error)
! ... the data are computed ...
call f%write('/pressure', p, error)
```

The data must have the kind and the shape declared, and are written once, whole or [by parts](#parts-of-a-dataset). Text is
declared with a text as model: its length is that of the texts of the dataset, and shorter ones are padded with blanks. A
length known only at run time goes through a variable, `mold = repeat(' ', length)`: nvfortran 26.9 gives `repeat(' ',
length)` written in the call the length 1 (szaghi/HDFor#3). A dataset declared with `compression=` keeps its
chunks, compressed, until `flush` or `close`; it must be written by then. A dataset declared and never written reads as zeros.

HDFor chooses the chunks of a dataset (about 1 MB; 64 kB for one of one rank that grows); `chunk_dims=` asks for others, the fastest
first, as HDFor lays them out: the dimensions before one whole, that one divided, those after it of one element. Rows of
points, as VTKHDF's `chunk_bytes` asks, are such chunks; another layout is refused (`HDF5_ERROR_UNSUPPORTED`). A dataset
asked chunks goes in chunks, compressed or not; `chunk_dims(path, list)` reads them back, none for a dataset in one piece.

```fortran
call f%declare('/Points', 0._R8P, [3_I8P, 0_I8P], error, max_dims=[3_I8P, HDF5_UNLIMITED], chunk_dims=[3_I8P, 4096_I8P])
call f%chunk_dims('/Points', chunks, error)   ! [3, 4096]
```

It is how the ranks of an MPI program write [one file together](./parallel): every rank declares every dataset, in the same
order and with the same arguments, and the rank named by `owner=` writes its data.

## Parts of a dataset

A declared dataset can be written by parts: its handle, from `dataset`, takes boxes. A box starts at `start`, from 1, and has
the shape of the array unless `count` says otherwise; `stride` takes every second, third... element of a dimension.

<<< @/examples/snippets/c_slabs-write.F90{fortran}

The boxes may come in any order and leave holes, which read as zeros. In one piece, each box goes to its place in the file at
once. Compressed, its elements wait in their chunk until the chunk is complete, then the chunk is compressed and is final: a
box that reaches it again is an error. At `flush` or `close`, the chunks still incomplete are completed with zeros. A
dataset written by parts is not written whole as well.

## Datasets that grow

A dataset declared with `max_dims` grows along its last dimension, up to `max_dims`, or without limit with
`HDF5_UNLIMITED`: a time series, a step at a time. `append` adds to it a slice (an array of one dimension less) or as many
slices as the last dimension of the array; `extend` makes it larger, and boxes fill the part grown.

```fortran
call f%declare('/temperature', 0._R8P, [nx, ny, 0_I8P], error, max_dims=[nx, ny, HDF5_UNLIMITED])
d = f%dataset('/temperature')
do step = 1, steps
   ! ... the field t(nx,ny) of the step is computed ...
   call f%append(d, t, error)
   if (mod(step, 100) == 0) call f%flush(error)   ! readable up to here, even if the program is killed
enddo
```

A dataset that grows is in chunks, compressed with `compression=` or not, of about 64 kB (1 MB if the ranks share it: it
holds no chunk filled in part): a chunk goes to the file as soon as its last element is written. `flush` writes also a copy of each chunk filled in part, with zeros where nothing is written yet,
and the index of the chunks again: after it the file is whole, as it was then, and the series goes on growing; the next copy
of the chunk goes elsewhere, the file is never written over. Only the last dimension grows, and a text does not. In a file
written by several ranks `extend` and `append` are called by every rank, with the same dimensions: they change the metadata;
the owner's array is written.

`extend` makes it smaller too, as `H5Dset_extent` does: the slices past the new end are dropped, and the dataset grows there
again with what is appended next (a step written again after a restart, an entry replaced). A chunk it now ends in is opened
again, from memory or from the file; it goes to the file again elsewhere, as a chunk filled in part does. A dataset there
before, in a file changed, is made smaller the same way.

```fortran
call f%extend(d, [nx, ny, steps_kept], error)   ! the steps after steps_kept dropped
call f%append(d, t, error)                      ! the next one written in their place
```

The datasets that grow are written as the HDF5 library of every version reads them (layout 3, chunks listed by a version 1
B-tree); HDFor reads also those of the newer format, listed by an extensible array or a version 2 B-tree.

## The order of creation

A file created with `track_order=.true.` has groups that keep the order their links are made in, as h5py's
`track_order=True` does; `names(path, list, error, order='creation')` lists them in it, and so do h5py and `h5dump -q
creation_order`. The groups of a file changed keep it if they had it, those of the library too.

One group keeps it, in a file that does not, when it is made with `create_group(path, error, track_order=.true.)` (as
VTKHDF's assemblies): the groups made in it later keep it too, unless they are made with `track_order=.false.`. A group
that exists must already be as `track_order` says, or `create_group` returns `HDF5_ERROR_EXISTS`.

```fortran
call f%create('run.h5', error, track_order=.true.)
...
call f%names('/steps', list, error, order='creation')   ! the steps in the order they were written

call f%create_group('/VTKHDF/Assembly', error, track_order=.true.) ! this group only, in any file
```

## Files in memory

A file can be built in memory, without touching the disk, and its bytes taken when it is closed: to send it over MPI or a
socket, to keep it in a database, or to write it where the program decides. HDF5 calls them file images:

```fortran
integer(int8), allocatable :: bytes(:)

call f%create('', error, store=memory_store())   ! the name is not used
call f%write('/field', field, error)
call f%close(error, image=bytes)                 ! the file, byte for byte as it would be on disk
```

The same bytes are read as a file with `memory_store(bytes)`:

```fortran
call f%open('', error, store=memory_store(bytes))
call f%read_allocatable('/field', back, error)
call f%close(error)
```

`image=` gives the bytes of any file as it is closed, read or written, on disk or not. A file built in memory is the same, byte
for byte, as the file written to disk from the same calls (`hdfor_test_memory`).

## For older readers

HDFor writes the structures of the format that HDF5 1.8 brought (2008): superblock 2 (3 for a file written with `swmr=.true.`), object
headers of version 2, links and their fractal heaps, attributes of version 3. Every version of the library from 1.8 on reads
them, and so the tools built on it (but virtual datasets and files written with `swmr=.true.`, from 1.10 on): `scripts/check_old_readers.sh` dumps, data and all, every file of the tests that write
with the h5dump of HDF5 1.8.20 (from conda-forge), as the plan's gate for older readers asks:

```bash
mamba create -p ~/hdf5-1.8 -c conda-forge "hdf5=1.8"
OLD_HDF5=~/hdf5-1.8/bin bash scripts/check_old_readers.sh   # check_old_readers: h5dump 1.8.20 read 16 files whole, 0 not
```

The readers before 1.8 need superblock 0 and groups in symbol tables: HDFor reads such files, it does not write them.

## What is in the file

<div class="hdfor-figure">

![The bytes of plate.h5, the first file of the tutorial, by address: the superblock at byte 0, then the data of x, y and the temperature, then four object headers; the data are written first, the metadata at close, the superblock last](/figures/anatomy.svg){.light-only}
![The bytes of plate.h5, the first file of the tutorial, by address: the superblock at byte 0, then the data of x, y and the temperature, then four object headers; the data are written first, the metadata at close, the superblock last](/figures/anatomy-dark.svg){.dark-only}

</div>

The data go to the file as they come, a dataset neither chunked nor kept elsewhere one piece, aligned to 8 bytes, little-endian. The metadata (names, kinds,
shapes) stay in memory, some 150 bytes for each dataset, and are written by `close`, or `flush`, after the data, with a checksum in every block but the
index of a [compressed](./compression) dataset. The
superblock, without which a file is not HDF5, comes last.

Hence a rule that is easy to remember: **a file that was neither closed nor flushed is not an HDF5 file**. A program that dies while it writes leaves
a file that every tool refuses, never one that opens with half of its content missing.

The layout is that of the HDF5 library from version 1.8 on. Who reads it is in [Testing](./testing).
