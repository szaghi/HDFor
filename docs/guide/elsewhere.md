---
title: Links and other files
---

# Links and other files

A file can lead elsewhere: soft links to other objects of the file, external links to objects of other files,
raw data kept in another file, virtual datasets made of parts of others. How each is written, then how it is followed.

## Writing links

`link` makes a soft link: a name that stands for a path, absolute or relative to the group of the link, which need not lead
anywhere yet; the groups above the name are made. Every reader follows it, HDFor too.

```fortran
call f%link('/latest/pressure', '/steps/step_200/pressure', error)
```

With `file`, the link is external: it leads to a path of another file, which every reader follows, HDFor too:

```fortran
call f%link('/mesh', '/grid', error, file='mesh.h5')
```

## Writing data kept elsewhere

::: info Not in version 1.0.0
Writing data in other files (`external=`) and virtual datasets (`virtual`) is on the branch `main`, for the next release; external links are in 1.0.0 ([changelog](./changelog)).
:::

The data of a dataset may go raw into another file, as `H5Pset_external` keeps them, and a virtual dataset may be made of
parts of other datasets, of this file or of others, as `H5Pset_virtual` maps them ([Reading](#reading-data-kept-elsewhere)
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

## Following links

A path goes through soft links as through groups. `link_target` returns the path a soft link stands for, as it is written;
`has` is false for a link that leads nowhere.

```fortran
call f%link_target('/latest/pressure', target, error)   ! '/steps/step_200/pressure'
```

## Reading data kept elsewhere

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
