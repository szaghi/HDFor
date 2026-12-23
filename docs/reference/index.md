---
title: Reference
---

# Reference

Everything public comes from one module, `hdfor`. The [API pages](/api/) are generated from the sources, with every argument.

| Name | What it is |
|---|---|
| `hdf5_file` | a file, being read or being written |
| `hdf5_error` | the outcome of a call |
| `is_hdf5(filename, error)` | true if a file has the signature of HDF5 |
| `HDF5_OK`, `HDF5_ERROR_*` | the [codes](/guide/errors) |
| `mpi_store(comm, info, align, threshold, gather, size_at_close)` | the store of the ranks of `comm`, from `hdfor_mpi` (MPI modes only): give it to `create` or `open`; its options, all optional, set MPI-IO's hints, the alignment of the pieces, the gathering of writes and the size set at `close` ([MPI-IO and file systems](/guide/mpi-io#the-store-s-options)) |
| `memory_store(bytes)` | a store in memory, from `hdfor`: empty, to build a file in memory; with `bytes`, the file they are, to read it ([Files in memory](/guide/writing#files-in-memory)) |

## hdf5_file

`error` is always optional and last, of type `hdf5_error`. A path starts from the root; the first slash may be left out.

| Method | While | What it does |
|---|---|---|
| `open(filename, error, action, store)` | closed | opens a file that exists, to read it; with `action='readwrite'`, to add to it ([Changing a file](/guide/writing#changing-a-file)); with `store=mpi_store(comm)`, by every rank of `comm` ([Changing a file together](/guide/parallel#changing-a-file-together)) |
| `create(filename, error, store, track_order)` | closed | creates a file, or replaces it, to write it; with `store=mpi_store(comm)`, by every rank of `comm` ([Parallel files](/guide/parallel)); with `track_order=.true.`, its groups keep the order of creation ([The order of creation](/guide/writing#the-order-of-creation)) |
| `close(error, image)` | any | closes the file; not an error if it is closed; with `image`, the bytes of the file ([Files in memory](/guide/writing#files-in-memory)) |
| `flush(error)` | writing | makes readable what was written so far |
| `wait(error)` | writing | completes the writes this rank started with `nonblocking=.true.`; `flush`, `close` and a read of the file being written do it too ([Writing while computing](/guide/parallel#writing-while-computing)) |
| `write(path, x, attribute, compression, error, unsigned, nonblocking, copy)` | writing | writes a dataset, or an attribute; integers unsigned with `unsigned=.true.` ([Unsigned integers](/guide/writing#unsigned-integers)); text of variable length with `variable=.true.`, in UTF-8 with `encoding='utf-8'` ([Text](/guide/writing#text)); with `nonblocking=.true.` the write of a declared dataset of one rank is started, and the call returns: the array is read in place, left as it is until `wait` (a variable, not an expression; declare it `asynchronous, target`), unless `copy=.true.` (always copied with nvfortran 26.9); without `mpi_store` the write is done at once ([Writing while computing](/guide/parallel#writing-while-computing); a field on the GPU: [Data on the GPU](/guide/parallel#data-on-the-gpu)) |
| `create_group(path, error, track_order)` | writing | creates a group and those above it; with `track_order=.true.`, the group keeps the order its links are made in ([The order of creation](/guide/writing#the-order-of-creation)) |
| `abandon(error)` | writing | gives the file up: the next `flush` or `close` fails, on every rank, and the file has no superblock ([Parallel files](/guide/parallel#errors)) |
| `declare(path, mold, dims, error, owner, compression, max_dims, unsigned, shared, chunk_dims, variable)` | writing | adds a dataset of the kind of `mold` (a number, or a text whose length is that of the texts; with `variable=.true.` and `max_dims`, text of variable length that grows) whose data `write` puts later; with `max_dims` (the last dimension up to it, or `HDF5_UNLIMITED`) it grows; `chunk_dims` divides it in the chunks asked; see [Declaring a dataset](/guide/writing#declaring-a-dataset-before-its-data) |
| `dataset(path, error)` | reading, writing | the handle of a dataset, `type(hdf5_dataset)`: its parts are read or written through it; in a file being written, a dataset declared ([Parts of a dataset](/guide/writing#parts-of-a-dataset)) |
| `write(d, x, error, start, count, stride)` | writing | writes a box of a declared dataset through its handle `d`; of a shared dataset, every rank together ([Shared datasets](/guide/parallel#shared-datasets)) |
| `append(d, x, error, start)` | writing | appends to a dataset that grows: a slice, or as many as the last dimension of `x` ([Datasets that grow](/guide/writing#datasets-that-grow)); of a shared dataset, every rank its part, at `start` ([Shared datasets](/guide/parallel#shared-datasets)); texts to a dataset of text of variable length declared to grow ([Text](/guide/writing#text)) |
| `extend(d, dims, error)` | writing | makes a dataset that grows larger, or smaller (the slices past the end dropped), along its last dimension ([Datasets that grow](/guide/writing#datasets-that-grow)) |
| `delete(path, error, attribute)` | writing | deletes an attribute of an object, of a file written or changed |
| `copy(path, to, error, from)` | writing | copies a dataset, its data and attributes, in the same file; with `from`, another file open to be read, a dataset or a group with all it holds ([Copies](/guide/writing#copies)) |
| `link(path, target, error, file)` | writing | makes a soft link: `path` stands for `target`; with `file`, an external link, to `target` of that file ([Links](/guide/writing#links)) |
| `link_target(path, target, error, file)` | reading, writing | the path a soft link stands for; of an external link, the path and its `file` |
| `read(d, x, error, start, count, stride, convert)` | reading | reads a box of a dataset through its handle `d` ([Parts of a dataset](/guide/reading#parts-of-a-dataset)) |
| `read(path, x, attribute, error, convert)` | reading, writing | reads into a variable of the same shape, of the same kind or one that holds it; another with `convert=.true.` ([Kinds](/guide/reading#kinds)) |
| `read_allocatable(path, x, attribute, error, convert)` | reading, writing | reads into an allocatable variable |
| `names(path, list, error, order)` | reading, writing | the names of what a group holds, sorted; `order='creation'`: in the order they were made, if the group keeps it |
| `attribute_names(path, list, error)` | reading, writing | the names of the attributes of an object, sorted |
| `dims(path, list, attribute, error)` | reading, writing | the dimensions, the fastest first |
| `chunk_dims(path, list, error)` | reading, writing | the dimensions of a chunk, the fastest first; none for a dataset in one piece |
| `scales(path, list, error)` | reading, writing | the path of the dimension scale of each dimension of a dataset, the fastest first; blank for none ([Dimension scales](/guide/ecosystem#dimension-scales)) |
| `set_scale(path, error, name)` | writing | makes a dataset of rank 1 a dimension scale: its attributes CLASS and NAME (the last part of its path, else `name`) |
| `attach_scales(path, list, error)` | writing | gives every dimension of a dataset its scale, the fastest first, blank for none: netCDF-4 reads them as its dimensions ([netCDF-4](/guide/ecosystem#netcdf-4)) |
| `has(path, attribute)` | reading, writing | true if it is there |
| `kind_of(path, attribute)` | reading, writing | `group`, `R8P`, `R4P`, `I8P`, `I4P`, `I2P`, `I1P`, `text`, the name of what is not read, or blank |

A file being written, created or changed, is read by the calls marked *writing*: they read what was written so far
([Reading a file being written](/guide/reading#reading-a-file-being-written)); a box through a handle is read in a file
being read.
`x` is of kind `R8P`, `R4P`, `I8P`, `I4P`, `I2P` or `I1P` of [PENF](https://github.com/szaghi/PENF) and rank 0 to 7, or text.
`compression` is a level from 0, none, to 9.
A box is `start` (from 1, 1 by default), `count` (the shape of `x` by default, with 1 in the dimensions `x` has not) and
`stride` (1 by default), one entry for each dimension of the dataset, of kind `I8P`. A handle is a value with nothing to close;
it serves the file it came from while that file stays open.

## Limits

| What | Limit |
|---|---|
| rank | 7 |
| name of an object | 1,024 characters tested |
| an attribute, with its name and shape | 64 kB |
| size of a file | that of the disk; datasets above 4 GB tested |

## More

| Page | What it tells |
|---|---|
| [Feature map](/guide/features) | what is covered and what is not |
| [The contract](/guide/contract) | the structures of the format, one by one |
| [Errors](/guide/errors) | the codes, and damaged files |
| [Design](/guide/design) | how the library is made |
| [Performance](/guide/performance) | the measurements |
| [MPI-IO and file systems](/guide/mpi-io) | what a file of all the ranks needs of MPI-IO and the file system, and what to choose |
