---
title: Read what Python wrote
---

# Read what Python wrote

```python
import h5py
import numpy as np

with h5py.File('from_python.h5', 'w') as f:
    f['temperature'] = np.arange(6.0).reshape(2, 3)
    f['temperature'].attrs['unit'] = np.bytes_('K')
    f['temperature'].attrs['note'] = 'a Python string'
    f['cells'] = np.arange(4, dtype='i4')
    f['mask'] = np.array([True, False])
    f['count'] = np.arange(3, dtype='u4')
```

<<< @/examples/snippets/c_from_python-read.F90{fortran}

<<< @/examples/output/c_from_python.txt{text}

A Python `str` is text of variable length: HDFor reads it like any text, into a variable of fixed length or, with
`read_allocatable`, of the length of the text. Two kinds of NumPy that Fortran has not:

| In Python | In the file | For HDFor |
|---|---|---|
| `np.array([True, False])` | an enumeration of 1-byte integers, `FALSE` 0 and `TRUE` 1 | read into `logical`, or into integers; `kind_of` says `I1P` |
| `dtype='u4'` and the other unsigned ones | unsigned integers | read into a wider kind (`u4` into `I8P`); `uint64` into `I8P` while every value fits ([Reading a file](/guide/reading-kinds#kinds)) |

The shape `(2, 3)` of Python is `(3, 2)` in Fortran, with the same element next to the same element. `compression='gzip'`, `compression='lzf'`, `shuffle=True`, `fletcher32=True`, `scaleoffset=` and the n-bit filter are read. A dataset with `maxshape=(None, ...)` is read, whatever the `libver` of
the file.

The program: `docs/examples/src/c_from_python.F90`.
