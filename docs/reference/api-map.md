# The map of the official API

Every routine of the official HDF5 Fortran interface (`fortran/src`), its high-level part (`hl/fortran/src`) and the
routines of the C library that VTKFortran binds, each with what HDFor gives for it: a call that exists **today**, or **none** and the reason (a row waited for the
**step** of [szaghi/HDFor#4](https://github.com/szaghi/HDFor/issues/4) that brings it, until none was left).
The routines are listed from the sources of HDF5 2.0.0 and of VTKFortran by `scripts/check_api_map.py`, which
checks that each has exactly one row here:

```bash
python3 scripts/check_api_map.py --hdf5 /path/to/hdf5 --vtkfortran /path/to/VTKFortran --strict
```

642 routines: 514 of the Fortran interface, 53 of its high-level part, 75 bound by VTKFortran. **259** have a call today and **383** none, each with its reason: no row waits for a step (G6 of #4; `--strict` checks it).

## How HDFor's calls are shaped

The official API is a model of identifiers: a file, a group, a dataset, a dataspace, a datatype and a property list
are each opened, used and closed. HDFor keeps what they do and drops the model (D1 of #4):

- **Paths, not identifiers.** `f%write(path, x)` creates the groups, the dataset, its type and its shape from `x`,
  and writes it; `f%read(path, x)` reads it back. An attribute is the same call with `attribute=name`.
- **A handle where there is a state.** `d = f%dataset(path)` finds a dataset once; the file then reads and writes its
  parts through it, `f%read(d, x, start=, count=, stride=)`, grows it (`f%extend(d, dims)`,
  `f%append(d, x)`), and writes a shared dataset collectively (2.7). It is a value, with nothing to close, and serves the file it
  came from while that file stays open.
- **Keywords, not property lists.** `compression=`, `chunk_dims=`, `action=`, `store=`: what a list would set is an
  optional argument of the call that uses it, with the default most callers want.
- **The kind is the type.** A Fortran kind (`R8P`, `R4P`, `I8P`, `I4P`, `I2P`, `I1P`, `character`) is the HDF5
  type it is written as; `f%kind_of(path)` says what an object holds.
- **Errors are values.** Every call has an optional `error` of `type(hdf5_error)`; nothing is printed, nothing
  is kept between calls.

In the tables, `f` is a `type(hdf5_file)` and `d` a `type(hdf5_dataset)`. A call of a later step is a design, not a
promise of its spelling: the step that brings it fixes it, and this map follows.

## The Fortran interface

### H5: The library

No library state: HDFor starts nothing and stops nothing.

| Routine | HDFor | Status | Note |
|---|---|---|---|
| `h5close_f` | — | none | no library state: nothing to start, stop, collect or tune |
| `h5check_version_f` | — | none | the version of HDFor is its release tag, fixed at build; a file's format versions are chosen per file (4.5) |
| `h5kind_to_type` | — | none | the kind of the Fortran argument is the type; `f%kind_of(path)` says what an object holds |

### H5A: Attributes

An attribute is named by the `attribute=` keyword of the call on its object.

| Routine | HDFor | Status | Note |
|---|---|---|---|
| `h5awrite_f` | `f%write(path, x, attribute=name)` | today | created and written in one call |
| `h5aread_f` | `f%read(path, x, attribute=name)` | today |  |
| `h5acreate_f` | `f%write(path, x, attribute=name)` | today | created and written in one call |
| `h5acreate_async_f` | `f%write(path, x, attribute=name)` | none | the call without `_async`; HDFor's own overlap is a non-blocking write and its `wait` (5.5) |
| `h5aopen_name_f` | — | none | an identifier: HDFor has none to open or close (paths; a handle is a value, with nothing to free); an attribute is named in the call that reads it |
| `h5aopen_idx_f` | — | none | an identifier: HDFor has none to open or close (paths; a handle is a value, with nothing to free); an attribute is named in the call that reads it |
| `h5aget_space_f` | `f%dims(path, attribute=name)` | today |  |
| `h5aget_type_f` | `f%kind_of(path, attribute=name)` | today |  |
| `h5aget_name_f` | `f%attribute_names(path)` | today | the names, so their number; in creation order in 2.5 |
| `h5aget_name_by_idx_f` | `f%attribute_names(path)` | today | the names, so their number; in creation order in 2.5 |
| `h5aget_num_attrs_f` | `f%attribute_names(path)` | today | the names, so their number; in creation order in 2.5 |
| `h5adelete_f` | `f%delete(path, attribute=name)` | today |  |
| `h5aclose_f` | — | none | an identifier: HDFor has none to open or close (paths; a handle is a value, with nothing to free); an attribute is named in the call that reads it |
| `h5aclose_async_f` | — | none | the call without `_async`; HDFor's own overlap is a non-blocking write and its `wait` (5.5) |
| `h5aget_storage_size_f` | `f%info(path, about, attribute=name)` | today | `about%storage`: the bytes of its data |
| `h5aget_create_plist_f` | — | none | a property list: HDFor has none; what one sets is a keyword of the call that uses it |
| `h5arename_by_name_f` | `f%move(path, to, attribute=name)` | today |  |
| `h5arename_by_name_async_f` | — | none | the call without `_async`; HDFor's own overlap is a non-blocking write and its `wait` (5.5) |
| `h5aopen_f` | — | none | an identifier: HDFor has none to open or close (paths; a handle is a value, with nothing to free); an attribute is named in the call that reads it |
| `h5aopen_async_f` | — | none | the call without `_async`; HDFor's own overlap is a non-blocking write and its `wait` (5.5) |
| `h5adelete_by_idx_f` | `f%delete(path, attribute=name)` | today |  |
| `h5adelete_by_name_f` | `f%delete(path, attribute=name)` | today |  |
| `h5aopen_by_idx_f` | — | none | an identifier: HDFor has none to open or close (paths; a handle is a value, with nothing to free); an attribute is named in the call that reads it |
| `h5aopen_by_idx_async_f` | — | none | the call without `_async`; HDFor's own overlap is a non-blocking write and its `wait` (5.5) |
| `h5aget_info_f` | `f%info(path, about, attribute=name)` | today | kind, bytes, layout; dimensions with `f%dims` |
| `h5aget_info_by_idx_f` | `f%info(path, about, attribute=name)` | today | by name: `f%attribute_names` lists them |
| `h5aget_info_by_name_f` | `f%info(path, about, attribute=name)` | today | kind, bytes, layout; dimensions with `f%dims` |
| `h5acreate_by_name_f` | `f%write(path, x, attribute=name)` | today | created and written in one call |
| `h5acreate_by_name_async_f` | `f%write(path, x, attribute=name)` | none | the call without `_async`; HDFor's own overlap is a non-blocking write and its `wait` (5.5) |
| `h5aexists_f` | `f%has(path, attribute=name)` | today |  |
| `h5aexists_async_f` | `f%has(path, attribute=name)` | none | the call without `_async`; HDFor's own overlap is a non-blocking write and its `wait` (5.5) |
| `h5aexists_by_name_f` | `f%has(path, attribute=name)` | today |  |
| `h5aexists_by_name_async_f` | `f%has(path, attribute=name)` | none | the call without `_async`; HDFor's own overlap is a non-blocking write and its `wait` (5.5) |
| `h5aopen_by_name_f` | — | none | an identifier: HDFor has none to open or close (paths; a handle is a value, with nothing to free); an attribute is named in the call that reads it |
| `h5aopen_by_name_async_f` | — | none | the call without `_async`; HDFor's own overlap is a non-blocking write and its `wait` (5.5) |
| `h5arename_f` | `f%move(path, to, attribute=name)` | today |  |
| `h5arename_async_f` | — | none | the call without `_async`; HDFor's own overlap is a non-blocking write and its `wait` (5.5) |
| `h5aread_async_f` | `f%read(path, x, attribute=name)` | none | the call without `_async`; HDFor's own overlap is a non-blocking write and its `wait` (5.5) |
| `h5awrite_async_f` | `f%write(path, x, attribute=name)` | none | the call without `_async`; HDFor's own overlap is a non-blocking write and its `wait` (5.5) |

### H5D: Datasets

Paths for whole datasets; a handle, `d = f%dataset(path)`, for parts, growth and collective writes (D1).

| Routine | HDFor | Status | Note |
|---|---|---|---|
| `h5dextend_f` | `f%extend(d, dims)` | today | the last dimension, up to `max_dims`, or smaller |
| `h5dwrite_f` | `f%write(path, x)`; parts: `f%write(d, x, start=, count=, stride=)` | today |  |
| `h5dread_f` | `f%read(path, x)`, `f%read_allocatable(path, x)`; parts: `f%read(d, x, start=, ...)` | today |  |
| `h5dread_vl_f` | `f%read_sequences(path, values, starts)` | today | texts by `read`; numbers as values and starts |
| `h5dwrite_vl_f` | `f%write_sequences(path, values, starts)` | today | texts by `write`; numbers as values and starts |
| `h5dfill_f` | — | none | Fortran fills its arrays (`x = value`); fill values in the file are 4.5's |
| `h5dcreate_f` | `f%write(path, x)`; `f%declare(path, mold, dims)` | today | created with its data, or declared and written later (by one rank in parallel) |
| `h5dcreate_async_f` | `f%write(path, x)`; `f%declare(path, mold, dims)` | none | the call without `_async`; HDFor's own overlap is a non-blocking write and its `wait` (5.5) |
| `h5dclose_f` | — | none | an identifier: HDFor has none to open or close (paths; a handle is a value, with nothing to free) |
| `h5dclose_async_f` | — | none | the call without `_async`; HDFor's own overlap is a non-blocking write and its `wait` (5.5) |
| `h5dget_type_f` | `f%kind_of(path)` | today |  |
| `h5dget_create_plist_f` | `f%info(path, about)`, `f%chunk_dims(path)` | today | `about%layout`, `about%filters`, and the shape of the chunks |
| `h5dget_storage_size_f` | `f%info(path, about)` | today | `about%storage`: the bytes of the chunks written, or of the one piece |
| `h5dvlen_get_max_len_f` | — | none | a variable-length text is read into an allocatable of the right length (2.6) |
| `h5dget_space_status_f` | `f%info(path, about)` | today | `about%is_allocated` |
| `h5dcreate_anon_f` | — | none | an object with no link cannot be reached by a path: create it at a path, remove it (6.1) |
| `h5dget_offset_f` | `f%info(path, about)` | today | `about%offset`: a byte of the file, a user block counted |
| `h5dget_space_f` | `f%dims(path)` | today |  |
| `h5dget_space_async_f` | `f%dims(path)` | none | the call without `_async`; HDFor's own overlap is a non-blocking write and its `wait` (5.5) |
| `h5dget_access_plist_f` | — | none | a property list: HDFor has none; what one sets is a keyword of the call that uses it |
| `h5dvlen_reclaim_f` | — | none | results are Fortran allocatables, freed by Fortran |
| `h5dread_async_f` | `f%read(path, x)`, `f%read_allocatable(path, x)`; parts: `f%read(d, x, start=, ...)` | none | the call without `_async`; HDFor's own overlap is a non-blocking write and its `wait` (5.5) |
| `h5dwrite_async_f` | `f%write(path, x)`; parts: `f%write(d, x, start=, count=, stride=)` | none | the call without `_async`; HDFor's own overlap is a non-blocking write and its `wait` (5.5) |
| `h5dread_multi_f` | — | none | each dataset is read by its own call; in parallel, every rank reads its part (`mpi_store`) |
| `h5dwrite_multi_f` | `f%write` of many datasets, gathered by `mpi_store(gather=)` | today | the writes of a rank that follow one another go out as one (5.3) |
| `h5dread_chunk_f` | — | none | raw chunks: HDFor decodes them; a chunk read as stored bytes has no use outside HDF5 |
| `h5dwrite_chunk_f` | — | none | a chunk the caller compressed cannot be checked; HDFor compresses (`compression=`) |

### H5DO: Datasets, optimized (high level)

| Routine | HDFor | Status | Note |
|---|---|---|---|
| `h5dopen_f` | `d = f%dataset(path)` | today | a handle where there is a state: parts, growth, collective |
| `h5dopen_async_f` | — | none | the call without `_async`; HDFor's own overlap is a non-blocking write and its `wait` (5.5) |
| `h5dont_atexit_f` | — | none | no library state: nothing to start, stop, collect or tune |
| `h5doappend_f` | `f%append(d, x)` | today | along the last dimension |

### H5DS: Dimension scales (high level)

| Routine | HDFor | Status | Note |
|---|---|---|---|
| `h5dset_extent_f` | `f%extend(d, dims)` | today | the last dimension, up to `max_dims`, or smaller |
| `h5dset_extent_async_f` | — | none | the call without `_async`; HDFor's own overlap is a non-blocking write and its `wait` (5.5) |
| `h5dsset_scale_f` | `f%set_scale(path, error, name)` | today | CLASS and NAME, as the library writes them ([The ecosystem](/guide/ecosystem#dimension-scales)) |
| `h5dsattach_scale_f` | `f%attach_scales(path, list)` | today | the scales of all the dimensions in one call: DIMENSION_LIST, and REFERENCE_LIST in a file of one rank |
| `h5dsdetach_scale_f` | — | none | the scales are given once, when the dataset is written: HDFor adds to a file, it does not take back |
| `h5dsis_attached_f` | `f%scales(path, list)` | today | the scale of each dimension, to compare |
| `h5dsis_scale_f` | `f%read(path, text, attribute='CLASS')` | today | a scale has CLASS DIMENSION_SCALE |
| `h5dsset_label_f` | — | none | labels are an attribute, DIMENSION_LABELS, of variable-length text: no reader of the corpus needs them |
| `h5dsget_label_f` | — | none | labels are an attribute, DIMENSION_LABELS, of variable-length text: no reader of the corpus needs them |
| `h5dsget_scale_name_f` | `f%read(path, name, attribute='NAME')` | today | the NAME of the scale |
| `h5dsget_num_scales_f` | `f%scales(path, list)` | today | the first scale of each dimension; blank for none |

### H5E: Errors

Every call returns its error in an optional `type(hdf5_error)` argument: a code, the byte, a message. No stack, nothing printed.

| Routine | HDFor | Status | Note |
|---|---|---|---|
| `h5eprint_f` | `print *, trim(error%message)` | today | the message is a component of the error |
| `h5eclear_f` | — | none | one error per call, returned as a value (`type(hdf5_error)`: code, byte, message); no stack, no classes |
| `h5eprint1_f` | `print *, trim(error%message)` | today | the message is a component of the error |
| `h5eprint2_f` | `print *, trim(error%message)` | today | the message is a component of the error |
| `h5eget_major_f` | `error%code`, `error%message` | today | one of the `HDF5_ERROR_*` codes, the byte, a message |
| `h5eget_minor_f` | `error%code`, `error%message` | today | one of the `HDF5_ERROR_*` codes, the byte, a message |
| `h5epush_f` | — | none | one error per call, returned as a value (`type(hdf5_error)`: code, byte, message); no stack, no classes |
| `h5eregister_class_f` | — | none | one error per call, returned as a value (`type(hdf5_error)`: code, byte, message); no stack, no classes |
| `h5eunregister_class_f` | — | none | one error per call, returned as a value (`type(hdf5_error)`: code, byte, message); no stack, no classes |
| `h5ecreate_msg_f` | — | none | one error per call, returned as a value (`type(hdf5_error)`: code, byte, message); no stack, no classes |
| `h5eclose_msg_f` | — | none | one error per call, returned as a value (`type(hdf5_error)`: code, byte, message); no stack, no classes |
| `h5eget_msg_f` | `error%code`, `error%message` | today | one of the `HDF5_ERROR_*` codes, the byte, a message |
| `h5eget_num_f` | — | none | one error per call, returned as a value (`type(hdf5_error)`: code, byte, message); no stack, no classes |
| `h5ewalk_f` | — | none | one error per call, returned as a value (`type(hdf5_error)`: code, byte, message); no stack, no classes |
| `h5eget_class_name_f` | `error%code`, `error%message` | today | one of the `HDF5_ERROR_*` codes, the byte, a message |
| `h5eappend_stack_f` | — | none | one error per call, returned as a value (`type(hdf5_error)`: code, byte, message); no stack, no classes |
| `h5eget_current_stack_f` | — | none | one error per call, returned as a value (`type(hdf5_error)`: code, byte, message); no stack, no classes |
| `h5eclose_stack_f` | — | none | one error per call, returned as a value (`type(hdf5_error)`: code, byte, message); no stack, no classes |
| `h5ecreate_stack_f` | — | none | one error per call, returned as a value (`type(hdf5_error)`: code, byte, message); no stack, no classes |
| `h5epop_f` | — | none | one error per call, returned as a value (`type(hdf5_error)`: code, byte, message); no stack, no classes |

### H5ES: Event sets

| Routine | HDFor | Status | Note |
|---|---|---|---|
| `h5escreate_f` | — | none | an identifier: HDFor has none to open or close (paths; a handle is a value, with nothing to free); the non-blocking writes of a file are completed by `f%wait` (5.5) |
| `h5esget_count_f` | — | none | event sets are the asynchronous VOL's (out of scope, #4 §7): `f%wait` returns one error (5.5) |
| `h5esget_op_counter_f` | — | none | event sets are the asynchronous VOL's (out of scope, #4 §7): `f%wait` returns one error (5.5) |
| `h5eswait_f` | `f%wait(error)` | today | completes the non-blocking writes of this rank, returns their error (5.5) |
| `h5escancel_f` | — | none | event sets are the asynchronous VOL's (out of scope, #4 §7): `f%wait` returns one error (5.5) |
| `h5esget_err_status_f` | — | none | event sets are the asynchronous VOL's (out of scope, #4 §7): `f%wait` returns one error (5.5) |
| `h5esget_err_count_f` | — | none | event sets are the asynchronous VOL's (out of scope, #4 §7): `f%wait` returns one error (5.5) |
| `h5esclose_f` | — | none | an identifier: HDFor has none to open or close (paths; a handle is a value, with nothing to free); the non-blocking writes of a file are completed by `f%wait` (5.5) |
| `h5eset_auto_f` | — | none | HDFor never prints: every call returns its error in `error=` |
| `h5eset_current_stack_f` | — | none | one error per call, returned as a value (`type(hdf5_error)`: code, byte, message); no stack, no classes |

### H5F: Files

| Routine | HDFor | Status | Note |
|---|---|---|---|
| `h5fcreate_f` | `f%create(name, error[, store])` | today | parallel: `store=mpi_store(comm)` |
| `h5fcreate_async_f` | `f%create(name, error[, store])` | none | the call without `_async`; HDFor's own overlap is a non-blocking write and its `wait` (5.5) |
| `h5fflush_f` | `f%flush(error)` | today |  |
| `h5fdelete_f` | — | none | a file is deleted by the system (Fortran's `close(unit, status='delete')`) |
| `h5fflush_async_f` | `f%flush(error)` | none | the call without `_async`; HDFor's own overlap is a non-blocking write and its `wait` (5.5) |
| `h5fmount_f` | — | none | a union of files at run time; external links (4.4) put it in the file, where every reader sees it |
| `h5funmount_f` | — | none | a union of files at run time; external links (4.4) put it in the file, where every reader sees it |
| `h5fopen_f` | `f%open(name, error[, action=, store=])` | today | `action='readwrite'` to add to it; `store=mpi_store(comm)` by the ranks |
| `h5fopen_async_f` | `f%open(name, error)` | none | the call without `_async`; HDFor's own overlap is a non-blocking write and its `wait` (5.5) |
| `h5freopen_f` | — | none | an identifier: HDFor has none to open or close (paths; a handle is a value, with nothing to free) |
| `h5freopen_async_f` | — | none | the call without `_async`; HDFor's own overlap is a non-blocking write and its `wait` (5.5) |
| `h5fget_create_plist_f` | — | none | a property list: HDFor has none; what one sets is a keyword of the call that uses it |
| `h5fget_access_plist_f` | — | none | a property list: HDFor has none; what one sets is a keyword of the call that uses it |
| `h5fis_accessible_f` | `f%open(name, error)` | today | its error says why not: `HDF5_ERROR_OPEN`, `HDF5_ERROR_SIGNATURE` |
| `h5fis_hdf5_f` | `f%open(name, error)` | today | its error says why not: `HDF5_ERROR_OPEN`, `HDF5_ERROR_SIGNATURE` |
| `h5fclose_f` | `f%close(error)` | today |  |
| `h5fclose_async_f` | `f%close(error)` | none | the call without `_async`; HDFor's own overlap is a non-blocking write and its `wait` (5.5) |
| `h5fget_obj_count_f` | — | none | an identifier: HDFor has none to open or close (paths; a handle is a value, with nothing to free) |
| `h5fget_obj_ids_f` | — | none | an identifier: HDFor has none to open or close (paths; a handle is a value, with nothing to free) |
| `h5fget_freespace_f` | — | none | HDFor keeps no record of the space nothing uses: `compact` writes the file again without it |
| `h5fget_name_f` | — | none | the caller named the file |
| `h5fget_filesize_f` | — | none | Fortran's `inquire(file=name, size=n)` |
| `h5fget_fileno_f` | — | none | an identifier: HDFor has none to open or close (paths; a handle is a value, with nothing to free) |
| `h5fget_file_image_f` | `f%close(error, image=bytes)` | today | the bytes of the file, of a file in memory (`memory_store()`) or of any other ([Files in memory](/guide/writing#files-in-memory)) |
| `h5fget_dset_no_attrs_hint_f` | — | none | a layout hint: HDFor sizes each header to what its object holds |
| `h5fset_dset_no_attrs_hint_f` | — | none | a layout hint: HDFor sizes each header to what its object holds |
| `h5fget_info_f` | `f%info('/', about)` | today | `about%file_size`, `about%superblock` |
| `h5fget_intent_f` | — | none | the caller chose `create` or `open`, and its `action=` (2.4) |

### H5G: Groups

Groups are named in the paths; writing at a path creates them.

| Routine | HDFor | Status | Note |
|---|---|---|---|
| `h5gget_info_f` | `f%names(path)`, `f%kind_of(path)` | today | what a group holds; in creation order in 2.5 |
| `h5gget_info_by_idx_f` | `f%names(path)`, `f%kind_of(path)` | today | what a group holds; in creation order in 2.5 |
| `h5gget_info_by_name_f` | `f%names(path)`, `f%kind_of(path)` | today | what a group holds; in creation order in 2.5 |
| `h5gcreate_f` | `f%create_group(path)` | today | and those above it; writing a dataset creates its groups too |
| `h5gcreate_async_f` | `f%create_group(path)` | none | the call without `_async`; HDFor's own overlap is a non-blocking write and its `wait` (5.5) |
| `h5gopen_f` | — | none | an identifier: HDFor has none to open or close (paths; a handle is a value, with nothing to free); groups are named in the paths |
| `h5gopen_async_f` | — | none | the call without `_async`; HDFor's own overlap is a non-blocking write and its `wait` (5.5) |
| `h5gclose_f` | — | none | an identifier: HDFor has none to open or close (paths; a handle is a value, with nothing to free); groups are named in the paths |
| `h5gclose_async_f` | — | none | the call without `_async`; HDFor's own overlap is a non-blocking write and its `wait` (5.5) |
| `h5gget_obj_info_idx_f` | `f%names(path)`, `f%kind_of(path)` | today | what a group holds; in creation order in 2.5 |
| `h5gn_members_f` | `f%names(path)`, `f%kind_of(path)` | today | what a group holds; in creation order in 2.5 |
| `h5glink_f` | `f%link(path, target)` | today | deprecated in the library for `h5lcreate_*`: the soft link |
| `h5glink2_f` | `f%link(path, target)` | today | deprecated in the library for `h5lcreate_*`: the soft link |
| `h5gunlink_f` | `f%delete(path)` | today | the link deleted; the space is not used again (`compact`) |
| `h5gmove_f` | `f%move(path, to)` | today | the object keeps its address |
| `h5gmove2_f` | `f%move(path, to)` | today | the object keeps its address |
| `h5gget_linkval_f` | `f%link_target(path, target)` | today |  |
| `h5gset_comment_f` | — | none | object comments: an attribute holds the same, and every reader shows attributes |
| `h5gget_comment_f` | — | none | object comments: an attribute holds the same, and every reader shows attributes |
| `h5gcreate_anon_f` | — | none | an object with no link cannot be reached by a path: create it at a path, remove it (6.1) |
| `h5gget_create_plist_f` | — | none | a property list: HDFor has none; what one sets is a keyword of the call that uses it |
| `h5gget_info_async_f` | `f%names(path)`, `f%kind_of(path)` | none | the call without `_async`; HDFor's own overlap is a non-blocking write and its `wait` (5.5) |
| `h5gget_info_by_idx_async_f` | `f%names(path)`, `f%kind_of(path)` | none | the call without `_async`; HDFor's own overlap is a non-blocking write and its `wait` (5.5) |
| `h5gget_info_by_name_async_f` | `f%names(path)`, `f%kind_of(path)` | none | the call without `_async`; HDFor's own overlap is a non-blocking write and its `wait` (5.5) |
| `h5get_libversion_f` | — | none | the version of HDFor is its release tag, fixed at build; a file's format versions are chosen per file (4.5) |
| `h5garbage_collect_f` | — | none | no library state: nothing to start, stop, collect or tune |
| `h5get_free_list_sizes_f` | — | none | no library state: nothing to start, stop, collect or tune |
| `h5gmtime` | `f%info(path, about)` | today | `about%mtime`, seconds from 1970, if the file keeps it |

### H5I: Identifiers

HDFor has none.

| Routine | HDFor | Status | Note |
|---|---|---|---|
| `h5iget_type_f` | — | none | an identifier: HDFor has none to open or close (paths; a handle is a value, with nothing to free) |
| `h5iget_name_f` | — | none | the path is what the caller gave |
| `h5iinc_ref_f` | — | none | an identifier: HDFor has none to open or close (paths; a handle is a value, with nothing to free) |
| `h5idec_ref_f` | — | none | an identifier: HDFor has none to open or close (paths; a handle is a value, with nothing to free) |
| `h5iget_ref_f` | — | none | an identifier: HDFor has none to open or close (paths; a handle is a value, with nothing to free) |
| `h5iget_file_id_f` | — | none | an identifier: HDFor has none to open or close (paths; a handle is a value, with nothing to free) |
| `h5iis_valid_f` | — | none | an identifier: HDFor has none to open or close (paths; a handle is a value, with nothing to free) |

### H5IM: Images (high level)

| Routine | HDFor | Status | Note |
|---|---|---|---|
| `h5immake_image_8bit_f` | — | none | images: integers and attributes by a convention (HDF5 Image); `f%write` and attributes write it, no reader of HDFor's users looks for it |
| `h5imread_image_f` | — | none | images: integers and attributes by a convention (HDF5 Image); `f%write` and attributes write it, no reader of HDFor's users looks for it |
| `h5immake_image_24bit_f` | — | none | images: integers and attributes by a convention (HDF5 Image); `f%write` and attributes write it, no reader of HDFor's users looks for it |
| `h5imget_image_info_f` | — | none | images: integers and attributes by a convention (HDF5 Image); `f%write` and attributes write it, no reader of HDFor's users looks for it |
| `h5imis_image_f` | — | none | images: integers and attributes by a convention (HDF5 Image); `f%write` and attributes write it, no reader of HDFor's users looks for it |
| `h5immake_palette_f` | — | none | images: integers and attributes by a convention (HDF5 Image); `f%write` and attributes write it, no reader of HDFor's users looks for it |
| `h5imlink_palette_f` | — | none | images: integers and attributes by a convention (HDF5 Image); `f%write` and attributes write it, no reader of HDFor's users looks for it |
| `h5imunlink_palette_f` | — | none | images: integers and attributes by a convention (HDF5 Image); `f%write` and attributes write it, no reader of HDFor's users looks for it |
| `h5imget_npalettes_f` | — | none | images: integers and attributes by a convention (HDF5 Image); `f%write` and attributes write it, no reader of HDFor's users looks for it |
| `h5imget_palette_info_f` | — | none | images: integers and attributes by a convention (HDF5 Image); `f%write` and attributes write it, no reader of HDFor's users looks for it |
| `h5imget_palette_f` | — | none | images: integers and attributes by a convention (HDF5 Image); `f%write` and attributes write it, no reader of HDFor's users looks for it |
| `h5imis_palette_f` | — | none | images: integers and attributes by a convention (HDF5 Image); `f%write` and attributes write it, no reader of HDFor's users looks for it |

### H5L: Links

| Routine | HDFor | Status | Note |
|---|---|---|---|
| `h5lcopy_f` | — | none | one link to each object (hard links: none) |
| `h5ldelete_f` | `f%delete(path)` | today | the link deleted; the space is not used again (`compact`) |
| `h5ldelete_async_f` | — | none | the call without `_async`; HDFor's own overlap is a non-blocking write and its `wait` (5.5) |
| `h5lcreate_soft_f` | `f%link(path, target)` | today |  |
| `h5lcreate_soft_async_f` | — | none | the call without `_async`; HDFor's own overlap is a non-blocking write and its `wait` (5.5) |
| `h5lcreate_hard_f` | — | none | one link to each object: HDFor's tree gives each object one group; a hard link would need the count of links in its header and an order of the headers by dependency |
| `h5lcreate_hard_async_f` | — | none | the call without `_async`; HDFor's own overlap is a non-blocking write and its `wait` (5.5) |
| `h5lcreate_external_f` | `f%link(path, target, error, file)` | today | an external link; HDFor follows them when it reads ([Data kept elsewhere](/guide/elsewhere#reading-data-kept-elsewhere)) |
| `h5ldelete_by_idx_f` | `f%delete(path)` | today | by name: `f%names` lists them |
| `h5ldelete_by_idx_async_f` | — | none | the call without `_async`; HDFor's own overlap is a non-blocking write and its `wait` (5.5) |
| `h5lexists_f` | `f%has(path)` | today |  |
| `h5lexists_async_f` | `f%has(path)` | none | the call without `_async`; HDFor's own overlap is a non-blocking write and its `wait` (5.5) |
| `h5lget_info_f` | `f%link_target(path, target)` | today | tells a soft link (its path) from a hard one (an error) |
| `h5lget_info_by_idx_f` | `f%link_target(path, target)` | today | tells a soft link (its path) from a hard one (an error) |
| `h5lis_registered_f` | — | none | user-defined link classes need the library's plug-in loader (out of scope, #4 §7) |
| `h5lmove_f` | `f%move(path, to)` | today | the object keeps its address |
| `h5lget_name_by_idx_f` | `f%names(path)` | today | in creation order in 2.5 |
| `h5literate_f` | `do` over `f%names(path)` | today | a loop of the caller, no callback |
| `h5literate_async_f` | `do` over `f%names(path)` | none | the call without `_async`; HDFor's own overlap is a non-blocking write and its `wait` (5.5) |
| `h5literate_by_name_f` | `do` over `f%names(path)` | today | a loop of the caller, no callback |
| `h5lvisit_f` | `f%visit(path, list)` | today | every object below, once each, as a list (hard links: an object reached again is listed once) |
| `h5lvisit_by_name_f` | `f%visit(path, list)` | today | every object below, once each, as a list |

### H5LT: Lite (high level)

HDFor's own calls are the lite interface.

| Routine | HDFor | Status | Note |
|---|---|---|---|
| `h5ltmake_dataset_f` | `f%write(path, x)` | today |  |
| `h5ltread_dataset_f` | `f%read(path, x)` | today |  |
| `h5ltmake_dataset_string_f` | `f%write(path, text)` | today |  |
| `h5ltread_dataset_string_f` | `f%read(path, text)` | today |  |
| `h5ltset_attribute_f` | `f%write(path, x, attribute=name)` | today |  |
| `h5ltset_attribute_int_f` | `f%write(path, x, attribute=name)` | today |  |
| `h5ltset_attribute_float_f` | `f%write(path, x, attribute=name)` | today |  |
| `h5ltset_attribute_double_f` | `f%write(path, x, attribute=name)` | today |  |
| `h5ltset_attribute_string_f` | `f%write(path, x, attribute=name)` | today |  |
| `h5ltget_attribute_f` | `f%read(path, x, attribute=name)` | today |  |
| `h5ltget_attribute_int_f` | `f%read(path, x, attribute=name)` | today |  |
| `h5ltget_attribute_float_f` | `f%read(path, x, attribute=name)` | today |  |
| `h5ltget_attribute_double_f` | `f%read(path, x, attribute=name)` | today |  |
| `h5ltget_attribute_string_f` | `f%read(path, x, attribute=name)` | today |  |
| `h5ltget_dataset_ndims_f` | `f%dims(path[, attribute=])`, `f%kind_of(...)` | today |  |
| `h5ltfind_dataset_f` | `f%has(path)` | today |  |
| `h5ltget_dataset_info_f` | `f%dims(path[, attribute=])`, `f%kind_of(...)` | today |  |
| `h5ltget_attribute_ndims_f` | `f%dims(path[, attribute=])`, `f%kind_of(...)` | today |  |
| `h5ltget_attribute_info_f` | `f%dims(path[, attribute=])`, `f%kind_of(...)` | today |  |
| `h5ltpath_valid_f` | `f%has(path)` | today |  |

### H5O: Objects

| Routine | HDFor | Status | Note |
|---|---|---|---|
| `h5olink_f` | — | none | one link to each object (hard links: none) |
| `h5oopen_f` | — | none | an identifier: HDFor has none to open or close (paths; a handle is a value, with nothing to free); a dataset with a state has a handle |
| `h5oopen_async_f` | — | none | the call without `_async`; HDFor's own overlap is a non-blocking write and its `wait` (5.5) |
| `h5oclose_f` | — | none | an identifier: HDFor has none to open or close (paths; a handle is a value, with nothing to free); a dataset with a state has a handle |
| `h5oclose_async_f` | — | none | the call without `_async`; HDFor's own overlap is a non-blocking write and its `wait` (5.5) |
| `h5oopen_by_token_f` | — | none | an identifier: HDFor has none to open or close (paths; a handle is a value, with nothing to free); a dataset with a state has a handle |
| `h5ocopy_f` | `f%copy(path, to)`; from another file `f%copy(path, to, source=g)` | today | a dataset in the same file; a dataset or a group from another file; a group in the same file is not copied |
| `h5ocopy_async_f` | — | none | the call without `_async`; HDFor's own overlap is a non-blocking write and its `wait` (5.5) |
| `h5odecr_refcount_f` | — | none | link counts are kept by HDFor as it links and deletes (2.5, 6.1) |
| `h5oexists_by_name_f` | `f%has(path)` | today |  |
| `h5oget_comment_f` | — | none | object comments: an attribute holds the same, and every reader shows attributes |
| `h5oget_comment_by_name_f` | — | none | object comments: an attribute holds the same, and every reader shows attributes |
| `h5oincr_refcount_f` | — | none | link counts are kept by HDFor as it links and deletes (2.5, 6.1) |
| `h5oopen_by_idx_f` | — | none | an identifier: HDFor has none to open or close (paths; a handle is a value, with nothing to free); a dataset with a state has a handle |
| `h5oopen_by_idx_async_f` | — | none | the call without `_async`; HDFor's own overlap is a non-blocking write and its `wait` (5.5) |
| `h5oset_comment_f` | — | none | object comments: an attribute holds the same, and every reader shows attributes |
| `h5oset_comment_by_name_f` | — | none | object comments: an attribute holds the same, and every reader shows attributes |
| `h5ovisit_f` | `f%visit(path, list)` | today | depth first, by name, as h5py's `visititems` |
| `h5oget_info_by_name_f` | `f%info(path, about)` | today | kind, address, hard links, attributes, time |
| `h5oget_info_by_name_async_f` | — | none | the call without `_async`; HDFor's own overlap is a non-blocking write and its `wait` (5.5) |
| `h5oget_info_f` | `f%info(path, about)` | today | kind, address, hard links, attributes, time |
| `h5oget_info_by_idx_f` | `f%info(path, about)` | today | by name: `f%names` lists them |
| `h5ovisit_by_name_f` | `f%visit(path, list)` | today | depth first, by name, as h5py's `visititems` |
| `h5otoken_cmp_f` | — | none | tokens are addresses of objects; HDFor names objects by paths |
| `h5open_f` | — | none | no library state: nothing to start, stop, collect or tune |
| `h5offsetof` | — | none | members of compound types by name (3.4), never by memory offset |

### H5P: Property lists

HDFor has none: what a list sets is a keyword of the call that uses it, or the one choice HDFor makes for every file.

| Routine | HDFor | Status | Note |
|---|---|---|---|
| `h5pset_fapl_multi_f` | — | none | a file driver of the library: HDFor has one store per kind of I/O (`stream_store`, `mpi_store`) |
| `h5pset_fill_value_f` | — | none | fill values asked are not written (#4: left for later); a dataset never written reads as zeros, one of the library as its fill value |
| `h5pget_fill_value_f` | — | none | fill values asked are not written (#4: left for later); a dataset never written reads as zeros, one of the library as its fill value |
| `h5pset_f` | — | none | a property list: HDFor has none; what one sets is a keyword of the call that uses it |
| `h5pget_f` | — | none | a property list: HDFor has none; what one sets is a keyword of the call that uses it |
| `h5pregister_f` | — | none | a property list: HDFor has none; what one sets is a keyword of the call that uses it |
| `h5pinsert_f` | — | none | a property list: HDFor has none; what one sets is a keyword of the call that uses it |
| `h5pset_fapl_mpio_f` | `f%create(name, error, store=mpi_store(comm, info=))` | today | the info object: its hints to `MPI_File_open` |
| `h5pget_fapl_mpio_f` | — | none | the caller gave the communicator |
| `h5pset_mpi_params_f` | `mpi_store(comm)` | today |  |
| `h5pget_mpi_params_f` | `mpi_store(comm)` | today |  |
| `h5pcreate_f` | — | none | a property list: HDFor has none; what one sets is a keyword of the call that uses it |
| `h5pset_preserve_f` | — | none | deprecated in the library, no effect |
| `h5pget_preserve_f` | — | none | deprecated in the library, no effect |
| `h5pget_class_f` | — | none | a property list: HDFor has none; what one sets is a keyword of the call that uses it |
| `h5pcopy_f` | — | none | a property list: HDFor has none; what one sets is a keyword of the call that uses it |
| `h5pclose_f` | — | none | a property list: HDFor has none; what one sets is a keyword of the call that uses it |
| `h5pset_chunk_f` | `f%declare(path, mold, dims, chunk_dims=)` | today | the dimensions before one whole, that one divided, those after it of one element (HDFor's layout); by default HDFor chooses: about 1 MB, 64 kB for a dataset that grows |
| `h5pget_chunk_f` | `f%chunk_dims(path, list)` | today | none for a dataset in one piece |
| `h5pset_deflate_f` | `f%write(path, x, compression=level)` | today | shuffle, deflate and Fletcher-32 together |
| `h5pget_version_f` | `f%info('/', about)` | today | `about%superblock`: the version of the superblock |
| `h5pset_userblock_f` | — | none | a user block before the superblock: no reader of HDFor's users writes one |
| `h5pget_userblock_f` | — | none | a user block before the superblock: no reader of HDFor's users writes one |
| `h5pset_selection_io_f` | — | none | diagnostics and switches of the library's I/O paths: HDFor has one path per call |
| `h5pget_selection_io_f` | — | none | diagnostics and switches of the library's I/O paths: HDFor has one path per call |
| `h5pset_modify_write_buf_f` | — | none | diagnostics and switches of the library's I/O paths: HDFor has one path per call |
| `h5pget_modify_write_buf_f` | — | none | diagnostics and switches of the library's I/O paths: HDFor has one path per call |
| `h5pset_sizes_f` | — | none | a layout parameter: HDFor chooses one layout per family of readers (4.5) and sizes its structures |
| `h5pget_sizes_f` | — | none | a layout parameter: HDFor chooses one layout per family of readers (4.5) and sizes its structures |
| `h5pset_sym_k_f` | — | none | a layout parameter: HDFor chooses one layout per family of readers (4.5) and sizes its structures |
| `h5pget_sym_k_f` | — | none | a layout parameter: HDFor chooses one layout per family of readers (4.5) and sizes its structures |
| `h5pset_istore_k_f` | — | none | a layout parameter: HDFor chooses one layout per family of readers (4.5) and sizes its structures |
| `h5pget_istore_k_f` | — | none | a layout parameter: HDFor chooses one layout per family of readers (4.5) and sizes its structures |
| `h5pget_driver_f` | — | none | a file driver of the library: HDFor has one store per kind of I/O (`stream_store`, `mpi_store`) |
| `h5pset_fapl_stdio_f` | — | none | a file driver of the library: HDFor has one store per kind of I/O (`stream_store`, `mpi_store`) |
| `h5pset_fapl_sec2_f` | — | none | a file driver of the library: HDFor has one store per kind of I/O (`stream_store`, `mpi_store`) |
| `h5pset_alignment_f` | `mpi_store(comm, align=, threshold=)` | today | data and chunks aligned, from a threshold; metadata not |
| `h5pget_alignment_f` | `mpi_store(comm, align=, threshold=)` | today | given by the caller, as it is |
| `h5pset_fapl_core_f` | `store=memory_store()` | today | a file built in memory; `close(error, image=bytes)` gives it ([Files in memory](/guide/writing#files-in-memory)) |
| `h5pget_fapl_core_f` | — | none | the store is the caller's choice: nothing to ask back |
| `h5pset_fapl_family_f` | — | none | a file driver of the library: HDFor has one store per kind of I/O (`stream_store`, `mpi_store`) |
| `h5pget_fapl_family_f` | — | none | a file driver of the library: HDFor has one store per kind of I/O (`stream_store`, `mpi_store`) |
| `h5pset_cache_f` | — | none | a tuning knob of the library's caches and buffers: HDFor has no cache to size |
| `h5pget_cache_f` | — | none | a tuning knob of the library's caches and buffers: HDFor has no cache to size |
| `h5pset_fapl_split_f` | — | none | a file driver of the library: HDFor has one store per kind of I/O (`stream_store`, `mpi_store`) |
| `h5pset_gc_references_f` | — | none | no library state: nothing to start, stop, collect or tune |
| `h5pget_gc_references_f` | — | none | no library state: nothing to start, stop, collect or tune |
| `h5pset_layout_f` | — | none | HDFor chooses the chunks: about 1 MB, 64 kB for a dataset that grows; the reader takes any |
| `h5pget_layout_f` | `f%chunk_dims(path, list)` | today | in chunks if it has some, in one piece (or compact) if not |
| `h5pset_filter_f` | `compression=`, `nbit=`, `scale_offset=` | today | the filters HDFor writes, chosen by keyword; others are not written (Outside its scope) |
| `h5pget_nfilters_f` | `f%info(path, about)` | today | `size(about%filters)` |
| `h5pget_filter_f` | `f%info(path, about)` | today | `about%filters`, by name, in the order applied |
| `h5pset_external_f` | `external=` of `write` | today | the array raw in one other file, from its first byte |
| `h5pget_external_count_f` | — | none | the files of a dataset kept elsewhere are not told (`f%info(path)%layout` says `external`): it is read as one array |
| `h5pget_external_f` | — | none | the files of a dataset kept elsewhere are not told (`f%info(path)%layout` says `external`): it is read as one array |
| `h5pset_btree_ratios_f` | — | none | a layout parameter: HDFor chooses one layout per family of readers (4.5) and sizes its structures |
| `h5pget_btree_ratios_f` | — | none | a layout parameter: HDFor chooses one layout per family of readers (4.5) and sizes its structures |
| `h5pget_fclose_degree_f` | — | none | `close` closes the file: there are no objects left open to wait for |
| `h5pset_fclose_degree_f` | — | none | `close` closes the file: there are no objects left open to wait for |
| `h5pequal_f` | — | none | a property list: HDFor has none; what one sets is a keyword of the call that uses it |
| `h5pset_buffer_f` | — | none | a tuning knob of the library's caches and buffers: HDFor has no cache to size |
| `h5pget_buffer_f` | — | none | a tuning knob of the library's caches and buffers: HDFor has no cache to size |
| `h5pfill_value_defined_f` | — | none | fill values asked are not written (#4: left for later); a dataset never written reads as zeros, one of the library as its fill value |
| `h5pset_alloc_time_f` | — | none | fill values asked are not written (#4: left for later); a dataset never written reads as zeros, one of the library as its fill value |
| `h5pget_alloc_time_f` | — | none | fill values asked are not written (#4: left for later); a dataset never written reads as zeros, one of the library as its fill value |
| `h5pset_fill_time_f` | — | none | fill values asked are not written (#4: left for later); a dataset never written reads as zeros, one of the library as its fill value |
| `h5pget_fill_time_f` | — | none | fill values asked are not written (#4: left for later); a dataset never written reads as zeros, one of the library as its fill value |
| `h5pset_meta_block_size_f` | — | none | a tuning knob of the library's caches and buffers: HDFor has no cache to size |
| `h5pget_meta_block_size_f` | — | none | a tuning knob of the library's caches and buffers: HDFor has no cache to size |
| `h5pset_sieve_buf_size_f` | — | none | a tuning knob of the library's caches and buffers: HDFor has no cache to size |
| `h5pget_sieve_buf_size_f` | — | none | a tuning knob of the library's caches and buffers: HDFor has no cache to size |
| `h5pset_small_data_block_size_f` | — | none | a tuning knob of the library's caches and buffers: HDFor has no cache to size |
| `h5pget_small_data_block_size_f` | — | none | a tuning knob of the library's caches and buffers: HDFor has no cache to size |
| `h5pset_hyper_vector_size_f` | — | none | a tuning knob of the library's caches and buffers: HDFor has no cache to size |
| `h5pget_hyper_vector_size_f` | — | none | a tuning knob of the library's caches and buffers: HDFor has no cache to size |
| `h5pexist_f` | — | none | a property list: HDFor has none; what one sets is a keyword of the call that uses it |
| `h5pget_size_f` | — | none | a property list: HDFor has none; what one sets is a keyword of the call that uses it |
| `h5pget_nprops_f` | — | none | a property list: HDFor has none; what one sets is a keyword of the call that uses it |
| `h5pget_class_name_f` | — | none | a property list: HDFor has none; what one sets is a keyword of the call that uses it |
| `h5pget_class_parent_f` | — | none | a property list: HDFor has none; what one sets is a keyword of the call that uses it |
| `h5pisa_class_f` | — | none | a property list: HDFor has none; what one sets is a keyword of the call that uses it |
| `h5pcopy_prop_f` | — | none | a property list: HDFor has none; what one sets is a keyword of the call that uses it |
| `h5premove_f` | — | none | a property list: HDFor has none; what one sets is a keyword of the call that uses it |
| `h5punregister_f` | — | none | a property list: HDFor has none; what one sets is a keyword of the call that uses it |
| `h5pclose_class_f` | — | none | a property list: HDFor has none; what one sets is a keyword of the call that uses it |
| `h5pset_shuffle_f` | `f%write(path, x, compression=level)` | today | shuffle, deflate and Fletcher-32 together |
| `h5pset_edc_check_f` | — | none | a Fletcher-32 checksum is always verified when present |
| `h5pget_edc_check_f` | — | none | a Fletcher-32 checksum is always verified when present |
| `h5pset_fletcher32_f` | `f%write(path, x, compression=level)` | today | shuffle, deflate and Fletcher-32 together |
| `h5pset_family_offset_f` | — | none | a file driver of the library: HDFor has one store per kind of I/O (`stream_store`, `mpi_store`) |
| `h5pget_fapl_multi_f` | — | none | a file driver of the library: HDFor has one store per kind of I/O (`stream_store`, `mpi_store`) |
| `h5pset_szip_f` | — | none | writing szip: readers would need a plug-in (out of scope, #4 §7); read in 4.3 |
| `h5pall_filters_avail_f` | — | none | the filters HDFor reads are in the code, every one of them, always: [Compression](../guide/compression#reading) |
| `h5pget_filter_by_id_f` | `f%info(path, about)` | today | `about%filters`, by name |
| `h5pmodify_filter_f` | — | none | a dataset's filters are chosen when it is made; a dataset there before keeps its own |
| `h5premove_filter_f` | — | none | a dataset's filters are chosen when it is made; a dataset there before keeps its own |
| `h5pget_attr_phase_change_f` | — | none | a layout parameter: HDFor chooses one layout per family of readers (4.5) and sizes its structures |
| `h5pset_attr_creation_order_f` | — | none | attributes are listed by name; HDFor's writer keeps no order of creation of attributes (that of links is kept, `track_order`) |
| `h5pset_shared_mesg_nindexes_f` | — | none | a layout parameter: HDFor chooses one layout per family of readers (4.5) and sizes its structures |
| `h5pset_shared_mesg_index_f` | — | none | a layout parameter: HDFor chooses one layout per family of readers (4.5) and sizes its structures |
| `h5pget_attr_creation_order_f` | — | none | attributes are listed by name; HDFor's writer keeps no order of creation of attributes (that of links is kept, `track_order`) |
| `h5pget_libver_bounds_f` | — | none | HDFor writes the format of HDF5 1.8 (superblock 2; 3 with `swmr=.true.`): the versions are not chosen; every library from 1.8 reads it (virtual datasets and files written with `swmr=.true.` from 1.10) |
| `h5pset_libver_bounds_f` | — | none | HDFor writes the format of HDF5 1.8 (superblock 2; 3 with `swmr=.true.`): the versions are not chosen; every library from 1.8 reads it (virtual datasets and files written with `swmr=.true.` from 1.10) |
| `h5pset_link_creation_order_f` | `f%create(name, track_order=.true.)`; one group: `f%create_group(path, track_order=.true.)` | today | for every group of the file, or for one; the groups of a file changed keep theirs |
| `h5pget_link_phase_change_f` | — | none | a layout parameter: HDFor chooses one layout per family of readers (4.5) and sizes its structures |
| `h5pget_obj_track_times_f` | — | none | HDFor writes no times: the same data give the same bytes |
| `h5pset_obj_track_times_f` | — | none | HDFor writes no times: the same data give the same bytes |
| `h5pset_create_inter_group_f` | always on | today | writing at a path creates its groups |
| `h5pget_link_creation_order_f` | `f%create(name, track_order=.true.)` | today | for every group of the file; the groups of a file changed keep theirs |
| `h5pset_char_encoding_f` | — | none | the encoding of names of links and attributes is chosen by HDFor: ASCII, or UTF-8 when they are not |
| `h5pget_char_encoding_f` | — | none | the encoding of names of links and attributes is chosen by HDFor: ASCII, or UTF-8 when they are not |
| `h5pset_copy_object_f` | — | none | `f%copy` copies a dataset, or a group with all it holds, its soft and external links as links: no options |
| `h5pget_copy_object_f` | — | none | `f%copy` copies a dataset, or a group with all it holds, its soft and external links as links: no options |
| `h5pget_data_transform_f` | — | none | an expression applied on reading or writing: Fortran does it on the array |
| `h5pset_data_transform_f` | — | none | an expression applied on reading or writing: Fortran does it on the array |
| `h5pget_local_heap_size_hint_f` | — | none | a layout parameter: HDFor chooses one layout per family of readers (4.5) and sizes its structures |
| `h5pget_est_link_info_f` | — | none | a layout parameter: HDFor chooses one layout per family of readers (4.5) and sizes its structures |
| `h5pset_local_heap_size_hint_f` | — | none | a layout parameter: HDFor chooses one layout per family of readers (4.5) and sizes its structures |
| `h5pset_est_link_info_f` | — | none | a layout parameter: HDFor chooses one layout per family of readers (4.5) and sizes its structures |
| `h5pset_link_phase_change_f` | — | none | a layout parameter: HDFor chooses one layout per family of readers (4.5) and sizes its structures |
| `h5pset_fapl_direct_f` | — | none | a file driver of the library: HDFor has one store per kind of I/O (`stream_store`, `mpi_store`) |
| `h5pget_fapl_direct_f` | — | none | a file driver of the library: HDFor has one store per kind of I/O (`stream_store`, `mpi_store`) |
| `h5pset_attr_phase_change_f` | — | none | a layout parameter: HDFor chooses one layout per family of readers (4.5) and sizes its structures |
| `h5pset_nbit_f` | `nbit=` of `write` and `declare` | today | integers kept in fewer bits |
| `h5pset_scaleoffset_f` | `scale_offset=` of `write` and `declare` | today | reals by decimal digits, integers by bits |
| `h5pset_nlinks_f` | — | none | soft links are followed to a fixed depth, a loop is an error |
| `h5pget_nlinks_f` | — | none | soft links are followed to a fixed depth, a loop is an error |
| `h5pget_create_inter_group_f` | always on | today |  |
| `h5pset_chunk_cache_f` | — | none | a tuning knob of the library's caches and buffers: HDFor has no cache to size |
| `h5pget_chunk_cache_f` | — | none | a tuning knob of the library's caches and buffers: HDFor has no cache to size |
| `h5pcreate_class_f` | — | none | a property list: HDFor has none; what one sets is a keyword of the call that uses it |
| `h5pset_file_image_f` | `store=memory_store(bytes)` | today | a file given as its bytes, read from memory |
| `h5pget_file_image_f` | `f%close(error, image=bytes)` | today | the bytes of the file |
| `h5pset_fapl_subfiling_f` | — | none | subfiling: a library mechanism around the format (out of scope, #4 §7); 5.3 aggregates with MPI-IO |
| `h5pget_fapl_subfiling_f` | — | none | subfiling: a library mechanism around the format (out of scope, #4 §7); 5.3 aggregates with MPI-IO |
| `h5pset_fapl_ioc_f` | — | none | subfiling: a library mechanism around the format (out of scope, #4 §7); 5.3 aggregates with MPI-IO |
| `h5pget_fapl_ioc_f` | — | none | subfiling: a library mechanism around the format (out of scope, #4 §7); 5.3 aggregates with MPI-IO |
| `h5pget_mpio_no_collective_cause_f` | — | none | diagnostics and switches of the library's I/O paths: HDFor has one path per call |
| `h5pset_dxpl_mpio_f` | `f%write(d, x, start=, count=)` on a shared dataset | today | collective by design, not by a switch |
| `h5pget_dxpl_mpio_f` | `f%write(d, x, start=, count=)` on a shared dataset | today | collective by design, not by a switch |
| `h5pget_mpio_actual_io_mode_f` | — | none | diagnostics and switches of the library's I/O paths: HDFor has one path per call |
| `h5pset_all_coll_metadata_ops_f` | `f%open(name, error, store=mpi_store(comm))` | today | rank 0 reads the metadata once, at `open`, and sends it to every rank; no switch |
| `h5pget_all_coll_metadata_ops_f` | `f%open(name, error, store=mpi_store(comm))` | today | rank 0 reads the metadata once, at `open`, and sends it to every rank; no switch |
| `h5pset_coll_metadata_write_f` | — | none | metadata calls are collective by contract (D3); written by rank 0, or in parts (5.4) |
| `h5pget_coll_metadata_write_f` | — | none | metadata calls are collective by contract (D3); written by rank 0, or in parts (5.4) |
| `h5pset_virtual_view_f` | — | none | the view of a virtual dataset whose sources are missing: HDFor reads what is there, the rest as the fill value |
| `h5pget_virtual_view_f` | — | none | the view of a virtual dataset whose sources are missing: HDFor reads what is there, the rest as the fill value |
| `h5pset_virtual_printf_gap_f` | — | none | sources named by printf patterns are not written nor read (Outside its scope) |
| `h5pget_virtual_printf_gap_f` | — | none | sources named by printf patterns are not written nor read (Outside its scope) |
| `h5pset_virtual_f` | `f%virtual(path, mold, dims, sources, places)` | today | one box of each source onto one box of its place |
| `h5pget_virtual_count_f` | — | none | the mappings of a virtual dataset are not told (`f%info(path)%layout` says `virtual`): it is read as its sources |
| `h5pget_virtual_vspace_f` | — | none | the mappings of a virtual dataset are not told (`f%info(path)%layout` says `virtual`): it is read as its sources |
| `h5pget_virtual_srcspace_f` | — | none | the mappings of a virtual dataset are not told (`f%info(path)%layout` says `virtual`): it is read as its sources |
| `h5pget_virtual_filename_f` | — | none | the mappings of a virtual dataset are not told (`f%info(path)%layout` says `virtual`): it is read as its sources |
| `h5pget_virtual_dsetname_f` | — | none | the mappings of a virtual dataset are not told (`f%info(path)%layout` says `virtual`): it is read as its sources |
| `h5pget_dset_no_attrs_hint_f` | — | none | a layout parameter: HDFor chooses one layout per family of readers (4.5) and sizes its structures |
| `h5pset_dset_no_attrs_hint_f` | — | none | a layout parameter: HDFor chooses one layout per family of readers (4.5) and sizes its structures |
| `h5pset_vol_f` | — | none | VOL connectors: HDFor is one implementation of the format, no plug-in layer (out of scope, #4 §7) |
| `h5pget_vol_id_f` | — | none | VOL connectors: HDFor is one implementation of the format, no plug-in layer (out of scope, #4 §7) |
| `h5pget_vol_cap_flags_f` | — | none | VOL connectors: HDFor is one implementation of the format, no plug-in layer (out of scope, #4 §7) |
| `h5pget_file_locking_f` | — | none | HDFor takes no lock on a file (WSL and network file systems refuse them); one writer is the caller's rule; for readers while it is written, `create(..., swmr=.true.)` |
| `h5pset_file_locking_f` | — | none | HDFor takes no lock on a file (WSL and network file systems refuse them); one writer is the caller's rule; for readers while it is written, `create(..., swmr=.true.)` |
| `h5pget_no_selection_io_cause_f` | — | none | diagnostics and switches of the library's I/O paths: HDFor has one path per call |
| `h5pset_file_space_strategy_f` | — | none | no space is used again in a file changed (a program killed leaves it whole): `compact` |
| `h5pget_file_space_strategy_f` | — | none | no space is used again in a file changed (a program killed leaves it whole): `compact` |
| `h5pset_file_space_page_size_f` | — | none | no space is used again in a file changed (a program killed leaves it whole): `compact` |
| `h5pget_file_space_page_size_f` | — | none | no space is used again in a file changed (a program killed leaves it whole): `compact` |
| `h5pget_actual_selection_io_mode_f` | — | none | diagnostics and switches of the library's I/O paths: HDFor has one path per call |

### H5R: References

| Routine | HDFor | Status | Note |
|---|---|---|---|
| `h5rget_object_type_f` | `f%kind_of(target)` after `f%read_references(path, targets)` | today | a reference is read as the path of its object |
| `h5rget_region_f` | `f%read_regions(path, regions)` | today | each region a path and its boxes |
| `h5rcreate_f` | `f%write_references(path, targets)`, `f%write_regions(path, regions)` | today | written in the encoding before HDF5 1.12; to attributes, none |
| `h5rdereference_f` | `f%read_references(path, targets)` | today | a reference is read as the path of its object |
| `h5rget_name_f` | `f%read_references(path, targets)` | today | a reference is read as the path of its object |
| `h5rget_obj_type_f` | `f%kind_of(target)` after `f%read_references(path, targets)` | today | a reference is read as the path of its object |
| `h5ropen_object_f` | `f%read_references(path, targets)` | today | a reference is read as the path of its object |
| `h5ropen_attr_f` | `f%read_references(path, targets, attributes=names)` | today | the path of the object and the name of the attribute |
| `h5ropen_region_f` | `f%read_regions(path, regions)` | today | each region a path and its boxes |
| `h5rcopy_f` | — | none | a reference is a value: assignment copies it, Fortran frees it |
| `h5requal_f` | — | none | references are read as paths (and boxes): compare those |
| `h5rget_type_f` | `f%kind_of(path)`, `f%read_regions(path, regions)` | today | `reference`; reading regions from references to objects is an error |
| `h5rdestroy_f` | — | none | a reference is a value: assignment copies it, Fortran frees it |
| `h5rcreate_object_f` | `f%write_references(path, targets)` | today | written in the encoding before HDF5 1.12, which every reader knows |
| `h5rcreate_region_f` | `f%write_regions(path, regions)` | today | boxes, a hyperslab; written in the encoding before HDF5 1.12 |
| `h5rcreate_attr_f` | `f%read_references(path, targets, attributes=names)` | none | references to attributes are read, not written: the encoding before 1.12 has none |
| `h5rget_obj_name_f` | `f%read_references(path, targets)` | today | a reference is read as the path of its object |
| `h5rget_attr_name_f` | `f%read_references(path, targets, attributes=names)` | today | the name of the attribute |
| `h5rget_file_name_f` | — | none | a reference to another file is refused with an error |

### H5S: Dataspaces and selections

The shape is the Fortran array's; a selection is `start=`, `count=`, `stride=`.

| Routine | HDFor | Status | Note |
|---|---|---|---|
| `h5screate_simple_f` | — | none | a dataspace is the shape of the Fortran array, or `dims=`; HDFor has no dataspace object |
| `h5sclose_f` | — | none | a dataspace is the shape of the Fortran array, or `dims=`; HDFor has no dataspace object |
| `h5screate_f` | — | none | a dataspace is the shape of the Fortran array, or `dims=`; HDFor has no dataspace object |
| `h5scopy_f` | — | none | a dataspace is the shape of the Fortran array, or `dims=`; HDFor has no dataspace object |
| `h5sget_select_hyper_nblocks_f` | — | none | selections are arguments of the call (`start=`, `count=`, `stride=`), not objects to query |
| `h5sget_select_hyper_blocklist_f` | — | none | selections are arguments of the call (`start=`, `count=`, `stride=`), not objects to query |
| `h5sget_select_bounds_f` | — | none | selections are arguments of the call (`start=`, `count=`, `stride=`), not objects to query |
| `h5sget_select_elem_npoints_f` | — | none | points: a box of one element each (2.2), or the box that holds them |
| `h5sget_select_elem_pointlist_f` | — | none | points: a box of one element each (2.2), or the box that holds them |
| `h5sselect_elements_f` | — | none | points: a box of one element each (2.2), or the box that holds them |
| `h5sselect_all_f` | `f%read(path, x)` | today | the whole dataset is the default |
| `h5sselect_shape_same_f` | — | none | selections are arguments of the call (`start=`, `count=`, `stride=`), not objects to query |
| `h5sselect_intersect_block_f` | — | none | selections are arguments of the call (`start=`, `count=`, `stride=`), not objects to query |
| `h5sselect_none_f` | `f%write(d, x, count=0)` | today | a rank with nothing to write in a collective call |
| `h5sselect_valid_f` | — | none | selections are arguments of the call (`start=`, `count=`, `stride=`), not objects to query |
| `h5sget_simple_extent_npoints_f` | `f%dims(path)` | today | and Fortran's `size` |
| `h5sget_select_npoints_f` | — | none | selections are arguments of the call (`start=`, `count=`, `stride=`), not objects to query |
| `h5sget_simple_extent_ndims_f` | `f%dims(path)` | today | and Fortran's `size` |
| `h5sget_simple_extent_dims_f` | `f%dims(path)` | today | and Fortran's `size` |
| `h5sget_simple_extent_type_f` | `f%dims(path)` | today | and Fortran's `size` |
| `h5sset_extent_simple_f` | — | none | a dataspace is the shape of the Fortran array, or `dims=`; HDFor has no dataspace object |
| `h5sis_simple_f` | `f%dims(path)` | today | and Fortran's `size` |
| `h5soffset_simple_f` | — | none | a dataspace is the shape of the Fortran array, or `dims=`; HDFor has no dataspace object |
| `h5sextent_copy_f` | — | none | a dataspace is the shape of the Fortran array, or `dims=`; HDFor has no dataspace object |
| `h5sset_extent_none_f` | — | none | a dataspace is the shape of the Fortran array, or `dims=`; HDFor has no dataspace object |
| `h5sselect_hyperslab_f` | `f%read(d, x, start=, count=, stride=)`, `f%write(d, ...)` | today | a box, with a stride |
| `h5sget_select_type_f` | — | none | selections are arguments of the call (`start=`, `count=`, `stride=`), not objects to query |
| `h5sdecode_f` | — | none | a dataspace is the shape of the Fortran array, or `dims=`; HDFor has no dataspace object |
| `h5sencode_f` | — | none | a dataspace is the shape of the Fortran array, or `dims=`; HDFor has no dataspace object |
| `h5sextent_equal_f` | `all(f%dims(a) == f%dims(b))` | today |  |
| `h5sget_regular_hyperslab_f` | `f%read(d, x, start=, count=, stride=)`, `f%write(d, ...)` | today | a box, with a stride |
| `h5sis_regular_hyperslab_f` | `f%read(d, x, start=, count=, stride=)`, `f%write(d, ...)` | today | a box, with a stride |
| `h5ssel_iter_close_f` | — | none | selections are arguments of the call (`start=`, `count=`, `stride=`), not objects to query |
| `h5ssel_iter_create_f` | — | none | selections are arguments of the call (`start=`, `count=`, `stride=`), not objects to query |
| `h5ssel_iter_get_seq_list_f` | — | none | selections are arguments of the call (`start=`, `count=`, `stride=`), not objects to query |
| `h5ssel_iter_reset_f` | — | none | selections are arguments of the call (`start=`, `count=`, `stride=`), not objects to query |

### H5T: Datatypes

The kind of the Fortran argument is the type.

| Routine | HDFor | Status | Note |
|---|---|---|---|
| `h5tenum_insert_f` | `f%read(path, i)`, `f%enumeration(path, names, values)` | today | enumerations read as their integers, names and values apart; written: logicals as h5py's booleans |
| `h5topen_f` | — | none | named datatypes: read where a dataset uses one; HDFor writes the type in each dataset |
| `h5tcommit_f` | — | none | named datatypes: read where a dataset uses one; HDFor writes the type in each dataset |
| `h5tcopy_f` | — | none | the kind of the Fortran argument is the type; `f%kind_of(path)` says what an object holds |
| `h5tequal_f` | — | none | the kind of the Fortran argument is the type; `f%kind_of(path)` says what an object holds |
| `h5tclose_f` | — | none | the kind of the Fortran argument is the type; `f%kind_of(path)` says what an object holds |
| `h5tget_class_f` | `f%kind_of(path)` | today | the kind it reads into; the byte order is converted on reading |
| `h5tget_size_f` | `f%kind_of(path)` | today | the kind it reads into; the byte order is converted on reading |
| `h5tset_size_f` | — | none | the kind of the Fortran argument is the type; `f%kind_of(path)` says what an object holds; reals and integers are written as Fortran holds them, n-bit packing is a filter (4.3) |
| `h5tget_order_f` | `f%kind_of(path)` | today | the kind it reads into; the byte order is converted on reading |
| `h5tset_order_f` | — | none | the kind of the Fortran argument is the type; `f%kind_of(path)` says what an object holds; reals and integers are written as Fortran holds them, n-bit packing is a filter (4.3) |
| `h5tget_precision_f` | `f%kind_of(path)` | today | the kind it reads into; the byte order is converted on reading |
| `h5tset_precision_f` | — | none | the kind of the Fortran argument is the type; `f%kind_of(path)` says what an object holds; reals and integers are written as Fortran holds them, n-bit packing is a filter (4.3) |
| `h5tget_offset_f` | — | none | the kind of the Fortran argument is the type; `f%kind_of(path)` says what an object holds; reals and integers are written as Fortran holds them, n-bit packing is a filter (4.3) |
| `h5tset_offset_f` | — | none | the kind of the Fortran argument is the type; `f%kind_of(path)` says what an object holds; reals and integers are written as Fortran holds them, n-bit packing is a filter (4.3) |
| `h5tget_pad_f` | — | none | the kind of the Fortran argument is the type; `f%kind_of(path)` says what an object holds; reals and integers are written as Fortran holds them, n-bit packing is a filter (4.3) |
| `h5tset_pad_f` | — | none | the kind of the Fortran argument is the type; `f%kind_of(path)` says what an object holds; reals and integers are written as Fortran holds them, n-bit packing is a filter (4.3) |
| `h5tget_sign_f` | `f%kind_of(path)` | today | the kind it reads into; the byte order is converted on reading |
| `h5tset_sign_f` | — | none | the kind of the Fortran argument is the type; `f%kind_of(path)` says what an object holds; reals and integers are written as Fortran holds them, n-bit packing is a filter (4.3) |
| `h5tget_fields_f` | — | none | the kind of the Fortran argument is the type; `f%kind_of(path)` says what an object holds; reals and integers are written as Fortran holds them, n-bit packing is a filter (4.3) |
| `h5tset_fields_f` | — | none | the kind of the Fortran argument is the type; `f%kind_of(path)` says what an object holds; reals and integers are written as Fortran holds them, n-bit packing is a filter (4.3) |
| `h5tget_ebias_f` | — | none | the kind of the Fortran argument is the type; `f%kind_of(path)` says what an object holds; reals and integers are written as Fortran holds them, n-bit packing is a filter (4.3) |
| `h5tset_ebias_f` | — | none | the kind of the Fortran argument is the type; `f%kind_of(path)` says what an object holds; reals and integers are written as Fortran holds them, n-bit packing is a filter (4.3) |
| `h5tget_norm_f` | — | none | the kind of the Fortran argument is the type; `f%kind_of(path)` says what an object holds; reals and integers are written as Fortran holds them, n-bit packing is a filter (4.3) |
| `h5tset_norm_f` | — | none | the kind of the Fortran argument is the type; `f%kind_of(path)` says what an object holds; reals and integers are written as Fortran holds them, n-bit packing is a filter (4.3) |
| `h5tget_inpad_f` | — | none | the kind of the Fortran argument is the type; `f%kind_of(path)` says what an object holds; reals and integers are written as Fortran holds them, n-bit packing is a filter (4.3) |
| `h5tset_inpad_f` | — | none | the kind of the Fortran argument is the type; `f%kind_of(path)` says what an object holds; reals and integers are written as Fortran holds them, n-bit packing is a filter (4.3) |
| `h5tget_cset_f` | `f%write(path, text, encoding='utf-8')` | today | fixed and variable-length text, its encoding |
| `h5tset_cset_f` | `f%write(path, text, encoding='utf-8')` | today | fixed and variable-length text, its encoding |
| `h5tget_strpad_f` | `f%write(path, text)` | today | fixed text padded with blanks, variable text ending at its length; read: any padding |
| `h5tset_strpad_f` | `f%write(path, text)` | today | fixed text padded with blanks, variable text ending at its length; read: any padding |
| `h5tget_nmembers_f` | `f%read(path, x, member=name)`, `f%members(path)` | today | compound types by member (D7) |
| `h5tget_member_name_f` | `f%read(path, x, member=name)`, `f%members(path)` | today | compound types by member (D7) |
| `h5tget_member_offset_f` | `f%read(path, x, member=name)`, `f%members(path)` | today | compound types by member (D7) |
| `h5tget_member_index_f` | `f%read(path, x, member=name)`, `f%members(path)` | today | compound types by member (D7) |
| `h5tget_array_dims_f` | `f%read(path, x)`, `f%dims(path)` | today | an array element is more dimensions of `x`, the first ones |
| `h5tget_array_ndims_f` | `f%read(path, x)`, `f%dims(path)` | today | an array element is more dimensions of `x`, the first ones |
| `h5tget_super_f` | `f%read(path, x)`, `f%dims(path)` | today | an array element is more dimensions of `x`, the first ones |
| `h5tget_member_type_f` | `f%read(path, x, member=name)`, `f%members(path)` | today | compound types by member (D7) |
| `h5tcreate_f` | — | none | the kind of the Fortran argument is the type; `f%kind_of(path)` says what an object holds |
| `h5tinsert_f` | `f%read(path, x, member=name)`, `f%members(path)` | today | compound types by member (D7) |
| `h5tpack_f` | `f%read(path, x, member=name)`, `f%members(path)` | today | compound types by member (D7) |
| `h5tarray_create_f` | `f%read(path, x)`, `f%dims(path)` | today | an array element is more dimensions of `x`, the first ones |
| `h5tenum_create_f` | `f%read(path, i)`, `f%enumeration(path, names, values)` | today | enumerations read as their integers, names and values apart; written: logicals as h5py's booleans |
| `h5tenum_nameof_f` | `f%read(path, i)`, `f%enumeration(path, names, values)` | today | enumerations read as their integers, names and values apart; written: logicals as h5py's booleans |
| `h5tenum_valueof_f` | `f%read(path, i)`, `f%enumeration(path, names, values)` | today | enumerations read as their integers, names and values apart; written: logicals as h5py's booleans |
| `h5tget_member_value_f` | `f%read(path, i)`, `f%enumeration(path, names, values)` | today | enumerations read as their integers, names and values apart; written: logicals as h5py's booleans |
| `h5tset_tag_f` | — | none | HDFor writes no opaque data: bytes are integers of 1 byte |
| `h5tget_tag_f` | `f%read(path, bytes)` | none | opaque data are read as bytes, a first dimension of their size; their tag is not read |
| `h5tvlen_create_f` | `f%write_sequences(path, values, starts)` | today | the sequences' type is made from the kind of `values` |
| `h5tis_variable_str_f` | `f%write(path, text, variable=.true.)` | today | variable-length text written and read |
| `h5tget_member_class_f` | `f%read(path, x, member=name)`, `f%members(path)` | today | compound types by member (D7) |
| `h5tcommit_anon_f` | — | none | named datatypes: read where a dataset uses one; HDFor writes the type in each dataset |
| `h5tcommitted_f` | — | none | named datatypes: read where a dataset uses one; HDFor writes the type in each dataset |
| `h5tdecode_f` | — | none | the kind of the Fortran argument is the type; `f%kind_of(path)` says what an object holds |
| `h5tencode_f` | — | none | the kind of the Fortran argument is the type; `f%kind_of(path)` says what an object holds |
| `h5tget_create_plist_f` | — | none | the kind of the Fortran argument is the type; `f%kind_of(path)` says what an object holds |
| `h5tcompiler_conv_f` | — | none | conversions are HDFor's own (D5), none by a compiler |
| `h5tget_native_type_f` | — | none | the kind of the Fortran argument is the type; `f%kind_of(path)` says what an object holds |
| `h5tconvert_f` | `f%read(path, x[, convert=.true.])` | today | widening silently, narrowing with `convert`, overflow an error (D5) |

### H5TB: Tables (high level)

| Routine | HDFor | Status | Note |
|---|---|---|---|
| `h5tbwrite_field_name_f` | `t%add(name, x)`, `f%write(path, t)`, `f%read(path, x, member=name)` | today | a table by column (D7) |
| `h5tbread_field_name_f` | `t%add(name, x)`, `f%write(path, t)`, `f%read(path, x, member=name)` | today | a table by column (D7) |
| `h5tbwrite_field_index_f` | `t%add(name, x)`, `f%write(path, t)`, `f%read(path, x, member=name)` | today | a table by column (D7) |
| `h5tbread_field_index_f` | `t%add(name, x)`, `f%write(path, t)`, `f%read(path, x, member=name)` | today | a table by column (D7) |
| `h5tbinsert_field_f` | — | none | a table's columns are fixed when it is written: write a new table (6.1 removes the old one) |
| `h5tbmake_table_f` | `t%add(name, x)`, `f%write(path, t)`, `f%read(path, x, member=name)` | today | a table by column (D7) |
| `h5tbmake_table_ptr_f` | `t%add(name, x)`, `f%write(path, t)`, `f%read(path, x, member=name)` | today | a table by column (D7) |
| `h5tbread_table_f` | `t%add(name, x)`, `f%write(path, t)`, `f%read(path, x, member=name)` | today | a table by column (D7) |
| `h5tbdelete_field_f` | — | none | a table's columns are fixed when it is written: write a new table (6.1 removes the old one) |
| `h5tbget_table_info_f` | `t%add(name, x)`, `f%write(path, t)`, `f%read(path, x, member=name)` | today | a table by column (D7) |
| `h5tbget_field_info_f` | `t%add(name, x)`, `f%write(path, t)`, `f%read(path, x, member=name)` | today | a table by column (D7) |

### H5VL: Virtual object layer

| Routine | HDFor | Status | Note |
|---|---|---|---|
| `h5vlregister_connector_by_name_f` | — | none | VOL connectors: HDFor is one implementation of the format, no plug-in layer (out of scope, #4 §7) |
| `h5vlregister_connector_by_value_f` | — | none | VOL connectors: HDFor is one implementation of the format, no plug-in layer (out of scope, #4 §7) |
| `h5vlis_connector_registered_by_name_f` | — | none | VOL connectors: HDFor is one implementation of the format, no plug-in layer (out of scope, #4 §7) |
| `h5vlis_connector_registered_by_value_f` | — | none | VOL connectors: HDFor is one implementation of the format, no plug-in layer (out of scope, #4 §7) |
| `h5vlget_connector_id_f` | — | none | VOL connectors: HDFor is one implementation of the format, no plug-in layer (out of scope, #4 §7) |
| `h5vlget_connector_id_by_name_f` | — | none | VOL connectors: HDFor is one implementation of the format, no plug-in layer (out of scope, #4 §7) |
| `h5vlget_connector_id_by_value_f` | — | none | VOL connectors: HDFor is one implementation of the format, no plug-in layer (out of scope, #4 §7) |
| `h5vlget_connector_name_f` | — | none | VOL connectors: HDFor is one implementation of the format, no plug-in layer (out of scope, #4 §7) |
| `h5vlclose_f` | — | none | VOL connectors: HDFor is one implementation of the format, no plug-in layer (out of scope, #4 §7) |
| `h5vlunregister_connector_f` | — | none | VOL connectors: HDFor is one implementation of the format, no plug-in layer (out of scope, #4 §7) |
| `h5vlcmp_connector_cls_f` | — | none | VOL connectors: HDFor is one implementation of the format, no plug-in layer (out of scope, #4 §7) |
| `h5vlnative_addr_to_token_f` | — | none | VOL connectors: HDFor is one implementation of the format, no plug-in layer (out of scope, #4 §7) |
| `h5vlnative_token_to_addr_f` | — | none | VOL connectors: HDFor is one implementation of the format, no plug-in layer (out of scope, #4 §7) |

### H5Z: Filters

| Routine | HDFor | Status | Note |
|---|---|---|---|
| `h5zunregister_f` | — | none | filters are HDFor's code: none registered, none removed (plug-ins are out of scope, #4 §7) |
| `h5zfilter_avail_f` | all of them, always | today | shuffle, deflate and Fletcher-32 are HDFor's code, not plug-ins |
| `h5zget_filter_info_f` | — | none | filters are HDFor's code: none registered, none removed (plug-ins are out of scope, #4 §7) |

## The C routines VTKFortran binds

VTKFortran's VTKHDF writer and reader call 75 routines and globals of the C library (`src/lib/vtk_fortran_hdf5.F90`);
step 2.8 ports them to HDFor. Each row has a call today or a step of phases 1 and 2.

| Routine | HDFor | Status | Note |
|---|---|---|---|
| `H5Aclose` | — | none | an identifier: HDFor has none to open or close (paths; a handle is a value, with nothing to free) |
| `H5Acreate2` | `f%write(path, x, attribute=name)` | today |  |
| `H5Adelete` | `f%delete(path, attribute=name)` | today |  |
| `H5Aexists` | `f%has(path, attribute=name)` | today |  |
| `H5Aget_space` | `f%dims(path, attribute=name)` | today |  |
| `H5Aget_type` | `f%kind_of(path, attribute=name)` | today |  |
| `H5Aopen` | — | none | an identifier: HDFor has none to open or close (paths; a handle is a value, with nothing to free) |
| `H5Aread` | `f%read(path, x, attribute=name)` | today |  |
| `H5Awrite` | `f%write(path, x, attribute=name)` | today |  |
| `H5Dclose` | — | none | an identifier: HDFor has none to open or close (paths; a handle is a value, with nothing to free) |
| `H5Dcreate2` | `f%write(path, x)`; `f%declare(path, mold, dims)` | today |  |
| `H5Dget_create_plist` | `f%chunk_dims(path, list)` | today | VTKFortran reads it for the chunk shape |
| `H5Dget_space` | `f%dims(path)` | today |  |
| `H5Dget_type` | `f%kind_of(path)` | today |  |
| `H5Dopen2` | `d = f%dataset(path)` | today |  |
| `H5Dread` | `f%read(d, x, start=, count=)` | today |  |
| `H5Dset_extent` | `f%extend(d, dims)`, `f%append(d, x)` | today | larger or smaller: VTKFortran trims a series it continues |
| `H5Dwrite` | `f%write(d, x, start=, count=)` | today | of a declared dataset |
| `H5Eset_auto2` | — | none | HDFor never prints: every call returns its error in `error=` |
| `H5Fclose` | `f%close(error)` | today |  |
| `H5Fcreate` | `f%create(name, error[, store])` | today |  |
| `H5Fflush` | `f%flush(error)` | today |  |
| `H5Fopen` | `f%open(name, error, action='readwrite'[, store=mpi_store(comm)])` | today | VTKFortran continues a series, serial or by its ranks |
| `H5Gclose` | — | none | an identifier: HDFor has none to open or close (paths; a handle is a value, with nothing to free) |
| `H5Gcreate2` | `f%create_group(path)` | today |  |
| `H5Gopen2` | — | none | an identifier: HDFor has none to open or close (paths; a handle is a value, with nothing to free) |
| `H5Lcreate_soft` | `f%link(path, target)` | today |  |
| `H5Lexists` | `f%has(path)` | today |  |
| `H5Lget_name_by_idx` | `f%names(path, list, order='creation')` | today | every name, in the order of creation or by name |
| `H5Lget_val` | `f%link_target(path, target)` | today |  |
| `H5Ocopy` | `f%copy(path, to, source=g)` | today | the /VTKHDF group of a file into a block of a multiblock file; a dataset in the same file without `source` |
| `H5P_CLS_DATASET_CREATE_ID_g` | — | none | a property list: HDFor has none; what one sets is a keyword of the call that uses it |
| `H5P_CLS_GROUP_CREATE_ID_g` | — | none | a property list: HDFor has none; what one sets is a keyword of the call that uses it |
| `H5Pclose` | — | none | a property list: HDFor has none; what one sets is a keyword of the call that uses it |
| `H5Pcreate` | — | none | a property list: HDFor has none; what one sets is a keyword of the call that uses it |
| `H5Pget_chunk` | `f%chunk_dims(path, list)` | today |  |
| `H5Pget_layout` | `f%chunk_dims(path, list)` | today | none: not in chunks |
| `H5Pset_chunk` | `f%declare(path, mold, dims, chunk_dims=)` | today | rows of whole other dimensions, as `chunk_bytes` asks |
| `H5Pset_deflate` | `f%write(path, x, compression=level)` | today |  |
| `H5Pset_link_creation_order` | `f%create_group(path, track_order=.true.)` | today | for one group (VTKHDF's assemblies); every group of the file: `f%create(name, track_order=.true.)` |
| `H5Sclose` | — | none | a dataspace is the shape of the Fortran array, or `dims=`; HDFor has no dataspace object |
| `H5Screate` | — | none | a dataspace is the shape of the Fortran array, or `dims=`; HDFor has no dataspace object |
| `H5Screate_simple` | — | none | a dataspace is the shape of the Fortran array, or `dims=`; HDFor has no dataspace object |
| `H5Sget_simple_extent_dims` | `f%dims(path)` | today |  |
| `H5Sget_simple_extent_ndims` | `size(f%dims(path))` | today |  |
| `H5Sselect_hyperslab` | `start=`, `count=`, `stride=` | today |  |
| `H5Sselect_none` | `f%write(d, x, count=0)` | today | a rank with nothing to write in a collective call |
| `H5T_C_S1_g` | — | none | text is a `character` argument |
| `H5T_NATIVE_DOUBLE_g` | the kind of `x` | today | R8P, R4P, I2P, I4P, I8P, I1P |
| `H5T_NATIVE_FLOAT_g` | the kind of `x` | today | R8P, R4P, I2P, I4P, I8P, I1P |
| `H5T_NATIVE_INT16_g` | the kind of `x` | today | R8P, R4P, I2P, I4P, I8P, I1P |
| `H5T_NATIVE_INT32_g` | the kind of `x` | today | R8P, R4P, I2P, I4P, I8P, I1P |
| `H5T_NATIVE_INT64_g` | the kind of `x` | today | R8P, R4P, I2P, I4P, I8P, I1P |
| `H5T_NATIVE_INT8_g` | the kind of `x` | today | R8P, R4P, I2P, I4P, I8P, I1P |
| `H5T_NATIVE_UINT16_g` | `f%write(path, i, unsigned=.true.)` | today | the bits of a signed kind written as unsigned (VTKHDF's types); reading unsigned by D6 is 3.1 |
| `H5T_NATIVE_UINT32_g` | `f%write(path, i, unsigned=.true.)` | today | the bits of a signed kind written as unsigned (VTKHDF's types); reading unsigned by D6 is 3.1 |
| `H5T_NATIVE_UINT64_g` | `f%write(path, i, unsigned=.true.)` | today | the bits of a signed kind written as unsigned (VTKHDF's types); reading unsigned by D6 is 3.1 |
| `H5T_NATIVE_UINT8_g` | `f%write(path, i, unsigned=.true.)` | today | the bits of a signed kind written as unsigned (VTKHDF's types); reading unsigned by D6 is 3.1 |
| `H5Tclose` | — | none | the kind of the Fortran argument is the type; `f%kind_of(path)` says what an object holds |
| `H5Tconvert` | `f%read(path, x[, convert=.true.])` | today | widening silently, narrowing with `convert`, overflow an error (D5) |
| `H5Tcopy` | — | none | the kind of the Fortran argument is the type; `f%kind_of(path)` says what an object holds |
| `H5Tequal` | — | none | the kind of the Fortran argument is the type; `f%kind_of(path)` says what an object holds |
| `H5Tget_class` | `f%kind_of(path)` | today |  |
| `H5Tget_native_type` | — | none | the kind of the Fortran argument is the type; `f%kind_of(path)` says what an object holds |
| `H5Tget_sign` | `f%kind_of(path)` | today | unsigned in 2.6 |
| `H5Tget_size` | `f%kind_of(path)` | today |  |
| `H5Tis_variable_str` | `f%read(path, text)` | today | variable-length text read into a fixed or an allocatable variable |
| `H5Tset_size` | — | none | the length of the `character` argument |
| `H5Tset_strpad` | `f%write(path, text)` | today | padding of fixed-length text: blanks |
| `H5Zfilter_avail` | always | today | deflate is HDFor's code |
| `H5free_memory` | — | none | results are Fortran allocatables |
| `H5get_libversion` | — | none | the version of HDFor is its release tag |
| `H5open` | — | none | no library state: nothing to start, stop, collect or tune |
| `vtkfortran_h5_dxpl_mpio_collective` | `f%write(d, x, start=, count=)` on a shared dataset | today | collective by design |
| `vtkfortran_h5_fapl_mpio` | `f%create(name, error, store=mpi_store(comm))` | today |  |
