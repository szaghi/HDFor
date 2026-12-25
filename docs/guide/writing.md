---
title: Writing a file
---

# Writing a file

<<< @/examples/snippets/write_file-write.F90{fortran}

`create` makes a file, replacing an old one of the same name; `write` takes the path of a dataset and a variable of any of the six
kinds and rank 0 to 7, logical, complex (rank 0 to 6), or text; tables, sequences and references have calls of their own,
below. The dataset has the kind and the shape of the variable; a section of an array is written as it is
seen. A dataset is written once: to write it again is an error; to replace it, `delete` it and write it again
([Deleting, moving, compacting](#deleting-moving-compacting)).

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

## Groups and attributes

<<< @/examples/snippets/write_groups-write.F90{fortran}

A group is made by the first path that names it. An attribute belongs to an object that is already there, a group or a dataset, and
takes any kind and rank; with its name and shape it must fit in 64 kB, and a larger one is an error: make it a dataset.

<<< @/examples/output/write_groups.txt{text}

## Text

Text is written with a fixed length, that of the Fortran variable, padded with blanks: h5py reads it as `bytes`. With
`variable=.true.` it is written of variable length, each text without its trailing blanks, in the global heap: h5py reads it
as `str`, and so does every tool that reads Python's strings. `encoding='utf-8'` marks either kind as UTF-8 (the default is
ASCII): the bytes are written as they are. Text of variable length is written whole, datasets and attributes of rank 0 and 1,
without compression and not by several ranks; or declared to grow (rank 1, `variable=.true.` and `max_dims`, any text as the
model) and appended to, a few texts at a time, as VTKHDF's field data of a time series.

```fortran
call f%write('/names', names, error, variable=.true., encoding='utf-8')   ! h5py: f['names'].asstr()[()] or str values
call f%write('/', 'a run of the solver', error, attribute='title', variable=.true.)

call f%declare('/FieldData/labels', ' ', [0_I8P], error, max_dims=[HDF5_UNLIMITED], variable=.true.)
d = f%dataset('/FieldData/labels', error)
call f%append(d, ['step one', 'step two'], error)
```

## Unsigned integers

Fortran has no unsigned integers, formats such as VTKHDF want them. With `unsigned=.true.` an integer of 1, 2, 4 or 8 bytes is
written unsigned, its bits as they are: `-1_I1P` is 255 for every reader, `-huge(1_I4P) - 1` is 2147483648. It applies to
`write` (datasets and attributes) and `declare`; a real is refused. They are read back as their values, into a wider kind
([Reading a file](./reading#kinds)).

```fortran
call f%write('/cells/types', types, error, unsigned=.true.)   ! integer(I1P) :: types(:), uint8 in the file
```

## Reals of 16 bytes

Built with `-DPENF_R16P` ([Installation](./installation)), HDFor writes `real(R16P)` as IEEE binary128, little-endian:
datasets of any rank, compressed if asked, and attributes. The HDF5 library and its tools read them (`h5dump`); h5py
cannot, as NumPy has no such real.

## Tables

A table is made from one array per column, `type(hdf5_table)`, and written as one compound dataset (or attribute) of a
row an element, which h5py reads as a structured array ([D7](./decisions#d7-compound-types-in-fortran)):

```fortran
type(hdf5_table) :: t
call t%add('id', ids)                  ! integer(I4P) :: ids(n): a number a row
call t%add('place', places)            ! character(8) :: places(n): a text a row
call t%add('xy', xy)                   ! real(R8P) :: xy(2,n): an array of 2 a row
call t%add('types', types, unsigned=.true.)
call f%write('/sensors', t, error)     ! compression= as for any dataset
```

Members are integers and reals of the six kinds (`unsigned=.true.` for integers), arrays of them (a rank-2 array, the
member along the first dimension) and text of fixed length. Every member must have the rows of the first; a name twice, or
other rows, is an error that `write` returns. In a file of one rank. They are read back by member
([Reading a file](./reading#tables)).

## Sequences of variable length

`write_sequences` writes sequences of variable length of numbers from the same two arrays, values and starts: a dataset or
an attribute of rank 1, which h5py reads as `vlen_dtype`. The values go in the global heap; an empty sequence takes no room
there. In a file of one rank.

```fortran
call f%write_sequences('/cells/nodes', nodes, starts, error)    ! starts(1) = 1, starts(n+1) = size(nodes) + 1
```

## References

`write_references` writes references to objects, from their paths, and `write_regions` references to regions, each a path
and its boxes (`type(hdf5_region)`, as [Reading a file](./reading#references) reads them; `is_all` for all of the dataset):
datasets of rank 1, in the encoding before HDF5 1.12, which every version of the library and h5py read. The objects must be
written or declared before, in this file; an empty path is a null reference. The address of each object is written when it
has its place, at every `flush` and at `close`. Not as attributes, and not in a file written by several ranks.

```fortran
type(hdf5_region) :: probe(1)
probe(1)%path = '/fields/pressure'
probe(1)%start = reshape([10_I8P, 20_I8P], [2, 1])
probe(1)%count = reshape([5_I8P, 5_I8P], [2, 1])
call f%write_references('/selected', ['/fields/pressure', '/fields/density '], error)
call f%write_regions('/probes', probe, error)
```

## Complex numbers

`complex(R4P)`, `complex(R8P)` and, with `-DPENF_R16P`, `complex(R16P)` are written as h5py writes NumPy's complex numbers:
a compound of two reals, `r` and `i`, which h5py reads back as `complex64` or `complex128` and every HDF5 reader as a
compound. Ranks 0 to 6, compressed if asked, and attributes.

```fortran
call f%write('/spectrum/modes', modes, error)                 ! complex(R8P) :: modes(:), complex128 for h5py
```

## Logicals

A `logical` is written as h5py writes NumPy's `bool`: an enumeration of 1-byte integers, `FALSE` 0 and `TRUE` 1, which
h5py reads back as `bool` and any reader as integers. Datasets of any rank, compressed if asked, and attributes.

```fortran
call f%write('/cells/is_wet', is_wet, error)                 ! logical :: is_wet(:), bool for h5py
```

## A program that may not reach the end

`flush` writes the metadata of what was written so far, and the superblock. From then on the file is a good one, even if the program is
killed: it holds exactly what was there at the last `flush`. The program goes on writing after it, and each `flush` leaves behind the
metadata of the one before, about 150 bytes for each dataset: one after every time step is fine, one after every dataset is not.

A file that cannot be finished, a write failed while writing (the disk full) or the program's own failure told with
`abandon`, does not get its superblock: `flush` or `close` returns the error, and no reader takes the file for a good one. A
write refused before any byte is written (another kind or shape) only returns its error: the file stays sound.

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

## Links

`link` makes a soft link: a name that stands for a path, absolute or relative to the group of the link, which need not lead
anywhere yet; the groups above the name are made. Every reader follows it, HDFor too.

```fortran
call f%link('/latest/pressure', '/steps/step_200/pressure', error)
```

With `file`, the link is external: it leads to a path of another file, which every reader follows, HDFor too:

```fortran
call f%link('/mesh', '/grid', error, file='mesh.h5')
```

## Data kept elsewhere

::: info Not in version 1.0.0
Writing data in other files (`external=`) and virtual datasets (`virtual`) is on the branch `main`, for the next release; external links are in 1.0.0 ([changelog](./changelog)).
:::

The data of a dataset may go raw into another file, as `H5Pset_external` keeps them, and a virtual dataset may be made of
parts of other datasets, of this file or of others, as `H5Pset_virtual` maps them ([Reading](./reading#data-kept-elsewhere)
reads both):

```fortran
type(hdf5_region) :: sources(2), places(2)
call f%write('/raw', samples, error, external='samples.bin')  ! the array, raw, little-endian, in samples.bin
sources(1)%path = '/day1/t'                                   ! a box of each source, and where it is seen
sources(1)%start = reshape([1_I8P, 1_I8P], [2, 1])
sources(1)%count = reshape([100_I8P, 24_I8P], [2, 1])
places(1)%start = reshape([1_I8P, 1_I8P], [2, 1])
places(1)%count = reshape([100_I8P, 24_I8P], [2, 1])
sources(2) = sources(1)
sources(2)%path = '/t'                                        ! of another file
places(2)%start = reshape([1_I8P, 25_I8P], [2, 1])
places(2)%count = reshape([100_I8P, 24_I8P], [2, 1])
call f%virtual('/week', 0._R8P, [100_I8P, 48_I8P], sources, places, error, files=[character(8) :: '', 'day2.h5'])
```

- `external=` writes the array, whole, into its own file (created, or replaced), next to this one when its name is relative;
  the dataset keeps the name as given. The HDF5 library looks for it from the directory the program runs in, unless
  `HDF5_EXTFILE_PREFIX='${ORIGIN}'` (h5py too): HDFor looks in the directory of the file as well.
- `virtual` maps the box of each source onto the box of its place, with as many elements; a blank file, or `.`, is this
  file. What no source covers reads as the fill value (0). The sources need not be there when the dataset is written: they
  are read when it is. HDF5 reads virtual datasets from 1.10 on (not 1.8).

Each, read by h5py (HDF5 1.14 and 2.0), is read as its sources (`hdfor_test_virtual`, `scripts/compare_h5py.py`). Of numbers;
in a file of one rank.

## Copies

`copy` copies a dataset in the same file: a dataset of its own, its data copied (compressed chunks as they are), its
attributes too, the groups above the copy made. It works while a file is written and in a file changed, on datasets of HDFor
and of the library, whatever their layout; what was added before is written first, as by `flush`. A group is not copied yet,
nor a dataset whose elements lead elsewhere (variable length, references) or may (compound, array), nor in a file written by
several ranks: each is refused by name.

From another file open to be read, `copy(path, to, error, source=g)` copies a dataset or a group with all it holds: its groups
(those that keep the order of creation keep it), datasets (their data as they are, compressed chunks too), attributes and
soft links (their paths as they are: a link to an absolute path leads, in the copy, to that path of this file). VTKFortran
copies so the `/VTKHDF` group of a file into a block of a multiblock file. Text of variable length is not copied yet, nor a
dataset with filters HDFor does not read.

```fortran
call f%copy('/steps/step_200/pressure', '/initial/pressure', error)

call g%open('part_1.vtkhdf', error)
call f%copy('/VTKHDF', '/VTKHDF/Block_1', error, source=g)
call g%close(error)
```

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

## Changing a file

A file that exists, written by HDFor or by the HDF5 library, is opened with `action='readwrite'` to add to it: groups, datasets,
attributes, anywhere in its tree; an attribute is deleted with `delete`, and replaced by deleting it and writing it again;
objects are deleted and moved ([Deleting, moving, compacting](#deleting-moving-compacting)).

```fortran
call f%open('run.h5', error, action='readwrite')
call f%write('/results/step_200/pressure', p, error)
call f%delete('/results', error, attribute='last_step')      ! replaced: deleted, written again
call f%write('/results', 200_I4P, error, attribute='last_step')
call f%close(error)
```

What was there and what is added are read before the file is closed ([Reading a file being
written](/guide/reading#reading-a-file-being-written)).

Nothing there before is written over: what is added goes after the end of the file, and so do the new headers of the groups
that get a link or whose attributes change, their other messages and links copied (their attributes then in the header,
dense ones too), and of the groups above them; the superblock, last, leads to them. A
program killed while it changes a file leaves it as it was at the last `flush` or `close`, or after. The space of the headers
replaced is not used again. `scripts/check_killed_change.sh` kills, at 100 moments drawn at random, a program that changes a
file step after step: every file reads, with h5py, as it was after the last step done, or one step later, never half a step.

One kind of object is the exception: a dimension scale, or a dataset with scales, that changes keeps its address, because
the other datasets point to it by that address (their `DIMENSION_LIST`, the `REFERENCE_LIST` of the scales; netCDF-4 finds
its dimensions so). The first block of its header is written again in place, at the end of the `flush` or the `close`, after
the messages it now leads to, as the HDF5 library does: the references of the other datasets stay right. A program killed
during those last few writes can leave some of these objects of a step changed and others not yet. An object that a
reference of another kind points to (written by `write_references`, or by the library) is not known as such until every
dataset is read: it gets a new header when it changes, and those references keep leading to the old one.

A group with an external link, a shared attribute, an attribute larger than 64 kB and a file with a
user block are not changed.

A dataset there before grows through its handle, as one written by HDFor: `d = f%dataset(path)`, then `f%append(d, x)` or
`f%extend(d, dims)`, if it is in chunks with room along its last dimension in its `max_dims`, of a kind HDFor writes, and its
chunks laid out as HDFor lays them out (the dimensions before one whole, those after it of one element: a time series
written by HDFor is) and filtered as HDFor filters them, or not at all. Its last chunk, if filled in part, is read and filled
on; the index of its chunks is written again, as HDFor writes it (layout 3, a version 1 B-tree). Unsigned integers (as
VTKHDF's `Types`) grow too: what is appended is written as they are written (`unsigned=.true.`).

### Deleting, moving, compacting

::: info Not in version 1.0.0
Deleting objects, `move` and `compact` are on the branch `main`, for the next release; deleting an attribute is in 1.0.0 ([changelog](./changelog)).
:::

```fortran
call f%delete('/results/step_100', error)                    ! a group, with all it holds
call f%move('/results/step_200', '/archive/step_200', error)  ! the groups above it made
call f%move('/results', 'final', error, attribute='last')     ! an attribute renamed
call compact('run.h5', 'run_compact.h5', error)              ! the file written again without the space nothing uses
```

- `delete(path)` deletes the link to an object: a group with all it holds. The root is not deleted.
- `move(path, to)` moves an object, with all it holds, to another path, in the same group or another (the groups above it
  made; not into itself). It keeps its header, and its address: the references to it stay right. With `attribute`, it
  renames the attribute to `to`.
- What an object deleted took, and the old headers of what changed, are not used again: HDFor never writes over what the
  last `flush` or `close` left, so that a program killed while it changes a file leaves it whole. `compact(filename,
  compacted)` writes the file again into another, every object copied (as `copy` copies them), the links of the root and
  its attributes, as h5repack does; `filename` is not changed: rename `compacted` over it.

In a file of one rank. `hdfor_test_changes_random` changes a file 1,000 times at random (datasets added, deleted, moved;
groups deleted; attributes written, renamed), in 100 sessions: the file holds what its model holds, and compacted it is no
larger than 1.2 times the same content written once:

| | Bytes |
|---|---|
| after the 1,000 changes | 902,982 |
| compacted | 12,434 |
| the same content written once | 12,434 |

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
