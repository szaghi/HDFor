---
title: A series that grows
---

# 8. A series that grows

Chapter 4 wrote a group for each step. A simulation of many steps is easier to read as one dataset per field that grows by
a step at a time: `[40, 20, steps]` for the temperature of the plate, `[steps]` for the times. Such a dataset is declared
with the dimensions it can grow to, `max_dims`, the last one `HDF5_UNLIMITED`, and its handle appends to it:

<<< @/examples/snippets/t08_series-declare.F90{fortran}

The run appends a step at a time and flushes every ten; the queue kills it at step 25:

<<< @/examples/snippets/t08_series-run.F90{fortran}

<<< @/examples/output/t08_run.txt{text}

The file holds the steps up to the last `flush`, 20 of them. The next job opens it with `action='readwrite'`, asks how many
steps there are, and goes on from there; the handle of a dataset that was already in the file appends to it as to a new one:

<<< @/examples/snippets/t08_series-restart.F90{fortran}

<<< @/examples/output/t08_restart.txt{text}

The series reads as one array, and h5py, ParaView or xarray read it the same way:

<<< @/examples/snippets/t08_series-read.F90{fortran}

<<< @/examples/output/t08_read.txt{text}

A dataset that grows is stored in chunks of about 64 kB; a chunk goes to the file as soon as it is full, so memory does not
grow with the run. `extend(series, dims)` makes the dataset smaller too, to drop steps that will be computed again (a
restart from an older checkpoint): [Datasets that grow](/guide/writing#datasets-that-grow). Several MPI ranks append to one
dataset the same way, each its part: [Shared datasets](/guide/parallel#shared-datasets).

The whole program: `docs/examples/src/t08_series.F90`.
