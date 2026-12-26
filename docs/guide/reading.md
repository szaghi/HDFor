---
title: Reading a file
---

# Reading a file

Kinds, links and other files, and a file while it is written have pages of their own: [Reading kinds](./reading-kinds),
[Links and other files](./elsewhere), [A file while it is written](./live).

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

## Parts of a dataset

A box of a dataset is read through its handle, from `dataset`, found once:

<<< @/examples/snippets/c_slabs-read.F90{fortran}

<<< @/examples/output/c_slabs.txt{text}

`start` counts from 1, as Fortran does; `count` is the shape of the variable unless given, and a variable of lower rank reads a
plane, a line or one element of the dataset; `stride` steps over elements. Of a dataset in chunks, only the chunks that the box
reaches are read: a box of 1 % of a 1.5 GB dataset reads about 1 % of the file (`hdfor_test_slabs`).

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
