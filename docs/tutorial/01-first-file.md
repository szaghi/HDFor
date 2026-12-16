---
title: A first file
---

# 1. A first file

A plate of 40 by 20 points, its coordinates `x` and `y`, its temperature. Four calls put them in a file:

<<< @/examples/snippets/t01_first_file-write.F90{fortran}

`create` makes the file. `write` takes a path and a variable, and the dataset gets the kind and the shape of the variable: there is
nothing to declare before. `close` writes the names and the shapes; without it there is no HDF5 file, as [chapter 4](./04-long-run) shows.

<<< @/examples/output/t01.txt{text}

Is it a file that others read? This is h5py:

```python
>>> t = h5py.File('plate.h5')['temperature']
>>> t.shape, t.dtype, t[0, 0]
((20, 40), dtype('float64'), 400.0)
```

The shape is the other way round: Fortran stores the first index together, C and Python the last one. The numbers are in the same places, and
`temperature(i,j)` is `t[j-1, i-1]`.

The whole program: `docs/examples/src/t01_first_file.F90`.
