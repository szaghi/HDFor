---
title: Replace the calls of hdf5.mod
---

# Replace the calls of hdf5.mod

A dataset written through the Fortran interface of the HDF5 library:

```fortran
use hdf5
integer(HID_T)   :: file_id, space_id, dset_id
integer(HSIZE_T) :: n(2)
integer          :: ierr

n = shape(temperature)
call h5open_f(ierr)
call h5fcreate_f('plate.h5', H5F_ACC_TRUNC_F, file_id, ierr)
call h5screate_simple_f(2, n, space_id, ierr)
call h5dcreate_f(file_id, 'temperature', H5T_NATIVE_DOUBLE, space_id, dset_id, ierr)
call h5dwrite_f(dset_id, H5T_NATIVE_DOUBLE, temperature, n, ierr)
call h5dclose_f(dset_id, ierr)
call h5sclose_f(space_id, ierr)
call h5fclose_f(file_id, ierr)
call h5close_f(ierr)
```

and the same with HDFor:

```fortran
use hdfor, only : hdf5_file
type(hdf5_file) :: file

call file%create('plate.h5')
call file%write('temperature', temperature)
call file%close
```

| `hdf5.mod` | HDFor |
|---|---|
| `h5open_f`, `h5close_f` | nothing |
| `h5fcreate_f` | `create(filename)` |
| `h5fopen_f` with `H5F_ACC_RDONLY_F` | `open(filename)` |
| `h5fopen_f` with `H5F_ACC_RDWR_F` | none: a file is written once |
| `h5fclose_f`, `h5fflush_f` | `close()`, `flush()` |
| `h5gcreate_f` | the path makes the groups; `create_group(path)` for an empty one |
| `h5screate_simple_f`, `h5dcreate_f`, `h5dwrite_f` | `write(path, x)` |
| `h5pset_chunk_f`, `h5pset_shuffle_f`, `h5pset_deflate_f` | `write(path, x, compression=level)` |
| `h5acreate_f`, `h5awrite_f` | `write(path, x, attribute=name)` |
| `h5dopen_f`, `h5dread_f` | `read(path, x)`, or `read_allocatable(path, x)` |
| `h5dget_space_f`, `h5sget_simple_extent_dims_f` | `dims(path, n)` |
| `h5lexists_f` | `has(path)`, which takes a path of any depth |
| `ierr` after every call | `error`, when you want it |

What has no counterpart: a part of a dataset (hyperslabs), conversion of kinds on the fly, compound types, files written by several MPI
ranks. The [comparison](/guide/comparison) tells what each library has that the other lacks.

::: tip Both at once
HDFor has no name in common with `hdf5.mod`: a program can use both, and move one file at a time.
:::
