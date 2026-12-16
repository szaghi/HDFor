---
title: Feature map
---

# Feature map

What HDFor covers, and where each part stands. A planned part names its step in the
[plan of the first version](https://github.com/szaghi/HDFor/issues/1). [The contract](./contract) goes into the structures of
the format, one by one.

| Part | State |
|---|---|
| Recognize an HDF5 file, user blocks included | done: [`is_hdf5`](./quickstart) |
| Open files of both families, the older layout (symbol tables) and the newer one (checksummed headers), and list their groups | done: [Reading a file](./reading) |
| Datasets of rank 0 to 7, integers of 1, 2, 4 and 8 bytes, reals of 4 and 8 bytes | planned, 2.3 and 3.1 |
| Groups, attributes, fixed-length text | planned, 2.3 and 3.2 |
| Write files, the metadata checksummed | planned, 3.1 and 3.2 |
| Chunked datasets, shuffle, deflate, Fletcher-32 | planned, 4.1 and 4.2 |
| Damaged files refused with an error | planned, 5.1 |
| One file written by the ranks of an MPI program | after the first version |

## Outside its scope

- The API of the C library (`h5dopen_f` and its family).
- Variable-length data, compound types, references, virtual and external datasets, szip. HDFor reports them by name.
- Changing a file that exists: HDFor writes a file once.
