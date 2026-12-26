---
title: Errors
---

# Errors

Every public procedure that can fail has an optional argument `error`, of type `hdf5_error`, right after the arguments it
needs (the options after it are passed by keyword):

| Component | What it holds |
|---|---|
| `code` | one of the codes below, `HDF5_OK` if nothing went wrong |
| `message` | what happened, in words |
| `position` | the address in the file where the fault was found, -1 when it is not about a place |
| `failed()` | true if there is an error |
| `set(code, message, position)` | sets the error, unless there is one already: the first error stays (a program's own errors too) |

`message` holds 1,024 characters (a path of the longest tested fits; a longer message is cut), always defined: it is blank
when there is no error. Without `error` a failure prints the message on the standard error and
stops the program with status 1; `is_hdf5` is the one call that never stops it, `error` or not.

| Code | When |
|---|---|
| `HDF5_ERROR_OPEN` | the file does not exist, cannot be opened, or cannot be created |
| `HDF5_ERROR_IO` | the system refused a read or a write |
| `HDF5_ERROR_SIGNATURE` | the file is not HDF5 |
| `HDF5_ERROR_FORMAT` | the file contradicts the format: it is damaged |
| `HDF5_ERROR_CHECKSUM` | a checksum does not match: the file is damaged |
| `HDF5_ERROR_UNSUPPORTED` | the file uses a feature outside [the contract](./contract); the message names it |
| `HDF5_ERROR_NOT_FOUND` | there is no object, or no attribute, of that name |
| `HDF5_ERROR_KIND` | the variable is not of the kind of the dataset; the message names both |
| `HDF5_ERROR_RANK` | the variable has another rank |
| `HDF5_ERROR_SHAPE` | the variable has another shape, or is too short for the text |
| `HDF5_ERROR_STATE` | the file is not open, or not for what is asked |
| `HDF5_ERROR_ARGUMENT` | an argument that cannot be accepted |
| `HDF5_ERROR_EXISTS` | there is already an object, or an attribute, of that name |
| `HDF5_ERROR_MEMORY` | memory cannot be allocated |

A procedure that fails leaves the variable to read as it was when the fault is in the request: name, kind, rank, shape. When the
file itself is damaged or a read fails half-way, part of the variable may have been written.

## Damaged files

A damaged file gives an error, not a crash, and not memory or time out of proportion with the file. `scripts/fuzz.py` checks it: it
changes bytes of sound files, zeroes pieces, copies pieces over others, cuts the end, and reads what comes out with a program built with
every check of the compiler (2026-12-26, the branch `main`, gfortran 16.2; the 1,176 files of the HDF5 library 2026-12-25):

| Files | Outcome |
|---|---|
| 20,000 damaged ones | 4,625 read, 15,374 refused; no crash, none above 10 s; one above 256 MB (below) |
| half of them, with one byte changed inside a block that has a checksum | an error in every one |
| 1,176 files of the HDF5 library's own tests, many of them malformed on purpose | 540 read, 636 refused whole or in part; no crash, none above the limits |

The one above 256 MB is a file of PyTables whose damaged dataspace makes a dataset of 431 MB: HDFor allocates it, as it must
for a dataset whose chunks are not all written (they read as the fill value), and then refuses it, a chunk not decompressed.
Nothing in the file tells a dataspace damaged from a sparse dataset of that size. The run of 2026-12-16 (before 1.0) gave
4,192 read and 15,808 refused, none above the limits.

What a checksum does not cover cannot be told from sound data: the values of a dataset written without Fletcher-32, and
the metadata of the older format (superblocks 0 and 1, and the B-tree of the chunks), where HDFor checks the order and the limits of what it reads. Datasets that
HDFor compresses have a checksum for each chunk: see [Compression](./compression). In a file of several ranks, an error goes
to the rank that made it; one that leaves the file unfinished (a write failed halfway, a declaration that differs between
ranks) reaches every rank at the next `flush` or `close`: [Parallel files](./parallel#errors).
