---
title: Quick start
---

# Quick start

Build the library ([Installation](./installation)), then ask whether a file is HDF5:

<<< @/examples/snippets/quickstart-body.F90{fortran}

<<< @/examples/output/quickstart.txt{text}

`is_hdf5` looks for the 8 bytes of the HDF5 signature where the format allows them: at the start of the file, or after a
user block of 512, 1024, 2048... bytes. It says nothing about the rest of the file. With `error` the caller tells a file
that is not HDF5 (`error` is 0) from one that cannot be read.

Reading and writing datasets come with the steps of the [plan](https://github.com/szaghi/HDFor/issues/1); this page will
follow them.

This sample is a complete program, `docs/examples/src/quickstart.F90`, built and run by `scripts/docs_examples.sh`; CI
checks that the output shown is the real one.
