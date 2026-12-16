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
| `kind_of(path)` | what the object is, blank if there is none |
| `names(path, list)` | the names of what a group holds, sorted |

Slashes to spare do no harm, the first one may be left out, and soft links are followed. There are no identifiers of
groups or datasets to open and close.

This lists a whole file:

<<< @/examples/snippets/list_file-list.F90{fortran}

<<< @/examples/output/list_file.txt{text}

`names` gives an array of text as long as the longest name: the others are padded with blanks, which paths ignore at their end.

## Errors

Every method takes an optional last argument, `error`:

```fortran
use hdfor, only : hdf5_error, hdf5_file
type(hdf5_error) :: error

call file%open('flow.h5', error)
if (error%failed()) print '(A)', trim(error%message)
```

Without it a failure stops the program with the message. A path that leads nowhere is not an error for `has` and `kind_of`.
