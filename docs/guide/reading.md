---
title: Reading a file
---

# Reading a file

## Open, look around, close

A file is one variable, of type `hdf5_file`. Its methods take the path of an object, from the root of the file:

```fortran
use hdfor, only : hdf5_file
type(hdf5_file) :: file

call file%open('flow.h5')
if (file%has('/fields/pressure')) print *, file%kind_of('/fields/pressure')
call file%close
```

| Method | What it does |
|---|---|
| `open(filename)` | opens a file that exists, to read it |
| `close()` | closes it |
| `has(path)` | true if there is an object at the path |
| `names(path, list)` | the names of what a group holds, sorted; with `order='creation'`, in the order they were made |
| `kind_of(path)` | what is there: `group`, a kind such as `R8P`, `text`, `U1P` to `U8P` for unsigned integers, the name of what HDFor does not read, or blank for nothing |
| `enumeration(path, names, values)` | the names and values of the members of an enumeration |
| `dims(path, list)` | the dimensions of a dataset |
| `read(path, x)` | reads a dataset into a variable of its kind and shape |
| `read_allocatable(path, x)` | reads a dataset into an allocatable variable, which takes its shape |
| `attribute_names(path, list)` | the names of the attributes of an object, sorted |

Slashes to spare do no harm, the first one may be left out, and soft links are followed. There are no identifiers of
groups or datasets to open and close.

This lists a whole file:

<<< @/examples/snippets/list_file-list.F90{fortran}

<<< @/examples/output/list_file.txt{text}

`names` gives an array of text as long as the longest name: the others are padded with blanks, which paths ignore at their end.

## Datasets

<<< @/examples/snippets/read_file-read.F90{fortran}

The variable has one of the kinds of [PENF](https://github.com/szaghi/PENF), `R8P`, `R4P`, `I8P`, `I4P`, `I2P` and `I1P`, or is
logical, complex (rank 0 to 6) or of type character; its rank is 0 to 7. Tables, sequences and references have calls of their
own, below. The order of the bytes is converted when the file has the other one.

## Kinds

A number is read into a variable of its own kind, or of a kind that holds every value of it unchanged: an integer into a
wider integer, a real into a wider real, an integer into a real whose mantissa holds it (`I1P` and `I2P` into `R4P` or
`R8P`, `I4P` into `R8P`). Any other pair, where a value could change, is refused with `HDF5_ERROR_KIND` unless the read asks
for it with `convert=.true.`: a narrower kind, `I4P` into `R4P`, `I8P` into `R8P` (rounded), a real into an integer (toward
zero). A value that does not fit is an error either way, and so is a NaN read into an integer; the variable may then be
left in part written. Whole datasets, attributes, arrays that take the shape and parts through a handle convert alike.

Fortran has no unsigned integers. `kind_of` names those of a file by their width, `U1P`, `U2P`, `U4P` and `U8P`, and they are
read as if they were signed and one size wider: `uint8` into `I2P`, `I4P`, `I8P`, `R4P` or `R8P` with nothing asked,
`uint32` into `I8P` or `R8P`. Into their own width they need `convert=.true.`, and a value above the signed range is then an
error (255 does not fit in `I1P`). `uint64` has no wider kind: it is read into `I8P` as long as every value is at most
`huge(1_I8P)`, and a larger one is an error, with its value in the message ([D6](./decisions#d6-kinds-that-fortran-has-not)).

```fortran
integer(I2P) :: types(1000)
call f%read('/cells/types', types, error)                  ! uint8 in the file (VTKHDF): widened, nothing asked
```

Reals of 2 bytes (NumPy's `float16`, `R2P` for `kind_of`) have no Fortran kind: they are read exactly into `R4P` or `R8P`,
with nothing asked. Reals of 16 bytes (IEEE binary128, `R16P`) are read as they are into `real(R16P)` where HDFor is built
with `-DPENF_R16P` ([Installation](./installation)), and any other number widens into them; without it they are read into
`R8P` with `convert=.true.`, rounded, and one beyond its range is an error. They are read whole, not by parts through a handle.

Complex numbers are read into `complex(R4P)`, `complex(R8P)` or, with `-DPENF_R16P`, `complex(R16P)`, as reals are:
widened with nothing asked, narrowed with `convert=.true.`. HDFor knows them in both forms a file holds: the compound of two
reals `r` and `i` (or `real` and `imag`) that h5py and NumPy write, and the complex class of HDF5 2.0. `kind_of` names them
`C4P`, `C8P` or `C16P`, the bytes of a part; ranks 0 to 6, read whole, not by parts through a handle.

```fortran
complex(R8P) :: modes(64)
call f%read('/spectrum/modes', modes, error)                ! NumPy's complex128, or complex64 widened
```

The time class (seconds, as h5py writes `H5T_UNIX_D32LE` and `D64LE`; HDF5's own tools do not read it) is read as the
signed integers of its width, `I4P` or `I8P`.

An element of the array class is read as numbers of its base, its dimensions the first ones of the variable, the fastest
first: a dataset of four arrays of 2 by 3 reals (h5py and h5dump say `(4)` of `[2][3]`) is read into `real(R8P) ::
x(3,2,4)`, and `dims` says so. Arrays of arrays and arrays in attributes read alike. Opaque data (NumPy's `void`; `kind_of`
says `opaque`) are read as bytes, `integer(I1P)`, the size of an element the first dimension. They are read whole, not by
parts through a handle.

An enumeration is read as the integers of its base, and `kind_of` names that base. Its members, their names and values in
the order of the file, come from `enumeration`. h5py's booleans are an enumeration of 1-byte integers, `FALSE` 0 and `TRUE`
1: they read into integers, or into `logical`, as any integers do (0 is false, any other value true). A bitfield of 1, 2, 4
or 8 bytes reads as an unsigned integer of its width, its bits as they are.

```fortran
character(:), allocatable :: names(:)
integer(I8P), allocatable :: values(:)
logical :: is_wet(500)
call f%enumeration('/cells/material', names, values, error)  ! ['WATER', 'ROCK', 'AIR'], [0, 1, 2]
call f%read('/cells/is_wet', is_wet, error)                  ! numpy bool in the file
```

```fortran
real(R8P) :: p(100)
call f%read('/pressure_single', p, error)                   ! R4P in the file: widened, nothing asked
integer(I2P) :: n(3)
call f%read('/counts', n, error, convert=.true.)           ! I8P in the file: each value must fit in I2P
```

The dimensions are those of Fortran, the fastest first. Tools that follow C, such as h5dump and h5py, list them the other way round: a
variable of shape `(5,3)` is a dataset `(3, 5)` for them. The elements are the same.

Text loses its padding. Into a variable longer than the text it is padded with blanks; a shorter one is an error. Text of
variable length, as h5py writes Python `str`, reads the same way, from datasets and attributes of rank 0 and 1: into a
variable of fixed length, or into `character(:), allocatable` with `read_allocatable`, which takes the length of the longest
text. Its bytes come as they are: UTF-8 text keeps its bytes (`café` is five characters of Fortran).

## Tables

A compound, a table of NumPy's structured arrays, of PyTables or of the HDF5 library, is read one member at a time: `member=`
names it, as `kind_of` and `dims` take it too; a member of a compound inside, by its path, `pos/x`. `members` lists them in
the order of the file, those inside as paths; a complex number is one member. Every member reads as a dataset of its kind
would: numbers widened or converted, arrays as more dimensions, the first ones, text of fixed or variable length. A
compound is not read whole. In an array of compounds (h5dump's `tarray4.h5`: four elements, each an array of 4 compounds),
a member is read in every compound of the array, whose dimensions come after the member's own: `i` of four arrays of 4
reads as `i(4, 4)`, `members` lists those of its compounds.

```fortran
character(:), allocatable :: names(:)
real(R8P), allocatable :: energy(:), v(:,:)
call f%members('/particles', names, error)                          ! ['id', 'energy', 'name', 'pos/x', 'pos/y', 'v']
call f%read_allocatable('/particles', energy, error, member='energy')
call f%read_allocatable('/particles', v, error, member='v')         ! an array of 3 a row: v(3, rows)
```

## Sequences of variable length

A dataset (or an attribute) of sequences of variable length of numbers, as h5py writes `vlen_dtype`, is read whole into two
arrays: the values of all the sequences, one after the other, and where each starts, `n + 1` of them for `n` sequences, the
last one after the end. Sequence `i` is `values(starts(i):starts(i+1)-1)`, as a ragged array is kept in compressed rows;
the sequences go in the order of Fortran. Their numbers widen, or convert with `convert=.true.`, as any.

```fortran
integer(I4P), allocatable :: nodes(:)
integer(I8P), allocatable :: starts(:)
call f%read_sequences('/cells/nodes', nodes, starts, error)     ! cell i: nodes(starts(i):starts(i+1)-1)
```

## References

A dataset (or an attribute) of references is read as the paths of the objects they point to, blank for a null reference:
`read_references`, with `attributes=` the names of the attributes that references to attributes point to. References to regions
are read by `read_regions` into `type(hdf5_region)`: the path of the dataset and its boxes, `start(:,k)` and `count(:,k)`,
the fastest dimension first and from 1, as Fortran indexes it; a hyperslab is its blocks, points boxes of one element, all of
the dataset one box of its shape (`is_all`). Both encodings are read, that of h5py and of HDF5 before 1.12, and that of
HDF5 1.12 on; a reference to another file is refused.

```fortran
character(:), allocatable :: targets(:)
type(hdf5_region), allocatable :: regions(:)
call f%read_references('/selected', targets, error)              ! ['/fields/pressure', '/fields/density']
call f%read_regions('/probes', regions, error)                   ! regions(1)%path, regions(1)%start(:,1), ...
```

## Parts of a dataset

A box of a dataset is read through its handle, from `dataset`, found once:

<<< @/examples/snippets/c_slabs-read.F90{fortran}

<<< @/examples/output/c_slabs.txt{text}

`start` counts from 1, as Fortran does; `count` is the shape of the variable unless given, and a variable of lower rank reads a
plane, a line or one element of the dataset; `stride` steps over elements. Of a dataset in chunks, only the chunks that the box
reaches are read: a box of 1 % of a 1.5 GB dataset reads about 1 % of the file (`hdfor_test_slabs`).

## Links

A path goes through soft links as through groups. `link_target` returns the path a soft link stands for, as it is written;
`has` is false for a link that leads nowhere.

```fortran
call f%link_target('/latest/pressure', target, error)   ! '/steps/step_200/pressure'
```

## Data kept elsewhere

What other files hold is read as if this file held it:

- an **external link** leads to an object of another file: a path through it is followed, and the dataset or attribute read
  whole from that file; `has`, `kind_of`, `names` and `attribute_names` answer for the object of that file;
  `link_target(path, target, error, file)` tells where it leads;
- the data of a dataset may be in **other files**, raw, one after the other (`external=` of h5py, `H5Pset_external`): they
  are read from there;
- a **virtual dataset** is made of parts of other datasets, of this file or of others: its mappings are done in memory, and
  what no mapping covers is its fill value.

Another file is looked for as the library looks for it: as it is named, from the current directory; else in the directory of
this file. One not found is an error (`HDF5_ERROR_OPEN`) for what needs it, and the rest of the file is read. A virtual
dataset, or one in other files, is made whole in memory, up to 2 GB, also to read a box of it; a mapping without limit (a
dataset that grows) is refused. `hdfor_test_virtual` reads them all as h5py reads them (`src/tests/files/virtual.h5`).

## Attributes

An attribute is read like a dataset, with its name in `attribute` and the path of the object that holds it. `has`, `kind_of` and
`dims` take it too.

<<< @/examples/snippets/read_file-attributes.F90{fortran}

## Asking first

<<< @/examples/snippets/read_file-ask.F90{fortran}

## Walking a file

::: info Not in version 1.0.0
`visit` and `info` are on the branch `main`, for the next release ([changelog](./changelog)).
:::

`visit` lists every object below a group, once each, depth first, the links of each group in the order of their names, as
h5py's `visititems` (`H5Ovisit`) does: along hard links only, an object reached again by another link left out. `info`
tells what is known of an object, `type(hdf5_info)`:

```fortran
type(hdf5_info)           :: about
character(:), allocatable :: list(:)
call f%visit('/', list, error)                   ! ['/a', '/a/empty', '/a/packed', '/b', '/b/plain', '/top']
call f%info('/a/packed', about, error)
! about%kind 'R8P', about%layout 'chunked', about%filters ['shuffle', 'deflate', 'fletcher32'], about%storage
call f%info('/b/plain', about, error, attribute='units')  ! of an attribute: its kind, its bytes
call f%info('/', about, error)                   ! of the file too: about%file_size, about%superblock
```

| Component | What it tells |
|---|---|
| `kind` | what it is, as `kind_of` tells it |
| `address` | where its header is: the same object has the same address, whatever path leads to it |
| `links` | its hard links |
| `attributes` | its attributes |
| `layout` | of a dataset, `contiguous`, `chunked`, `compact`, `virtual` or `external`; of an attribute, `compact` |
| `storage` | the bytes of its data in this file, compressed if they are (the chunks written) |
| `offset` | where its data start, if they are one piece: a byte of the file, a user block counted (as `H5Dget_offset`) |
| `is_allocated` | its data have room in the file |
| `filters` | the filters of its chunks, in the order they are applied |
| `mtime` | when it was changed last, seconds from 1970, if the file keeps it; -1 if not |
| `file_size`, `superblock` | of the root: the bytes of the file, the version of its superblock |

`scripts/check_visit.py` compares both with h5py on every reference file and on the corpus: the same objects in the same
order, the same addresses, links, attributes, bytes and offsets.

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

## Errors

Every method takes an optional argument, `error`, right after the arguments it needs:

```fortran
use hdfor, only : hdf5_error, hdf5_file
type(hdf5_error) :: error

call file%open('flow.h5', error)
if (error%failed()) print '(A)', trim(error%message)
```

Without it a failure stops the program with the message. A path that leads nowhere is not an error for `has` and `kind_of`.
A variable of the wrong kind or shape is left as it was:

<<< @/examples/snippets/read_file-error.F90{fortran}

The program made of the pieces above prints:

<<< @/examples/output/read_file.txt{text}

Every code is in [Errors](./errors).
