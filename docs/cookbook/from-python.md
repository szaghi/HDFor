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

Three things to tell whoever writes the file:

| In Python | In the file | For HDFor |
|---|---|---|
| `'text'` | variable-length text | refused: write `np.bytes_('text')` |
| `np.array([True, False])` | an enumeration | refused: write `mask.astype('i1')` |
| `dtype='u4'` and the other unsigned ones | unsigned integers, which Fortran does not have | refused: write `count.astype('i8')` |

The shape `(2, 3)` of Python is `(3, 2)` in Fortran, with the same element next to the same element. `compression='gzip'`, `shuffle=True` and
`fletcher32=True` are read; `compression='lzf'` is not. A dataset with `maxshape=(None, ...)` is read unless the file was opened with
`libver='latest'`.

The program: `docs/examples/src/c_from_python.F90`.
