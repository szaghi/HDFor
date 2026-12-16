---
title: Writing a file
---

# Writing a file

<<< @/examples/snippets/write_file-write.F90{fortran}

`create` makes a file, replacing an old one of the same name; `write` takes the path of a dataset and a variable of any of the six
kinds and rank 0 to 7, or text. The dataset has the kind and the shape of the variable; a section of an array is written as it is
seen. A dataset is written once: to write it again is an error.

Read back, the field is the one written:

<<< @/examples/output/write_file.txt{text}

| Method | What it does |
|---|---|
| `create(filename)` | creates a file, to write it |
| `write(path, x)` | writes a dataset |
| `close()` | writes the metadata and closes the file |

## What is in the file

The data go to the file as they come, each dataset one piece, aligned to 8 bytes, little-endian. The metadata (names, kinds,
shapes) stay in memory, some 150 bytes for each dataset, and are written by `close` after the data, with a checksum in every block. The
superblock, without which a file is not HDF5, comes last.

Hence a rule that is easy to remember: **a file that was not closed is not an HDF5 file**. A program that dies while it writes leaves
a file that every tool refuses, never one that opens with half of its content missing.

The layout is that of the HDF5 library from version 1.8 on. Who reads it is in [Testing](./testing).
