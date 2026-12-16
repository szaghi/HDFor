---
title: Quick start
---

# Quick start

Build the library ([Installation](./installation)). Then write an array, and read it back:

<<< @/examples/snippets/quickstart-body.F90{fortran}

<<< @/examples/output/quickstart.txt{text}

`write` gives the dataset the kind and the shape of the variable, and makes the groups of the path. `close` is what makes the file an HDF5 one. Any
HDF5 tool opens it: `h5dump results.h5` shows the numbers.

## Is it an HDF5 file?

<<< @/examples/snippets/c_is_hdf5-body.F90{fortran}

<<< @/examples/output/c_is_hdf5.txt{text}

`is_hdf5` looks for the 8 bytes of the HDF5 signature where the format allows them: at the start of the file, or after a
user block of 512, 1024, 2048... bytes. It says nothing about the rest of the file. With `error` the caller tells a file
that is not HDF5 (no error) from one that cannot be read.

## Next

The [tutorial](/tutorial/) builds a program step by step; the [cookbook](/cookbook/) solves single problems; the
[reference](/reference/) lists every call.

The samples are complete programs of `docs/examples/src`, built and run by `scripts/docs_examples.sh`; CI checks that the output shown is
the real one.
