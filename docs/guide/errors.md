---
title: Errors
---

# Errors

Every public procedure that can fail has an optional last argument `error`, of type `hdf5_error`:

| Component | What it holds |
|---|---|
| `code` | one of the codes below, `HDF5_OK` if nothing went wrong |
| `message` | what happened, in words |
| `position` | the address in the file where the fault was found, -1 when it is not about a place |
| `failed()` | true if there is an error |

Without `error` a failure prints the message on the standard error and stops the program with status 1.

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
