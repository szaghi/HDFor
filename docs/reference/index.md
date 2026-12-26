---
title: Reference
---

# Reference

The API is two modules: `hdfor`, and `hdfor_mpi` in the MPI modes. The other modules built with the library (their `.mod`
files are installed beside these two) are its insides, and so are the bindings of the stores, but for their constructors and
for passing a store as `store=`: none of them is covered by the [versions](/guide/changelog), and stores written by a user
are not supported. The [API pages](/api/) are generated from the sources, with every argument.

| Name | What it is |
|---|---|
| `hdf5_file` | a file, being read or being written |
| `hdf5_dataset` | the handle of a dataset of an open file ([Parts of a dataset](/guide/writing#parts-of-a-dataset)): a value, with nothing to close |
| `hdf5_error` | the outcome of a call: `code`, `position`, `message` (1,024 characters, a longer one cut; blank without an error), `failed()`, `set(code, message, position)` (the first error set stays) |
| `hdf5_table` | the columns of a table, `add(name, x, unsigned)`, written by `write(path, t)` as a compound dataset ([Tables](/guide/writing-kinds#tables)) |
| `hdf5_info` | what is known of an object, an attribute or the file, from `info` ([Walking a file](/guide/reading#walking-a-file)) |
| `hdf5_region` | a region of a dataset: `path`, `start(rank, boxes)`, `count(rank, boxes)`, `is_all` ([References](/guide/writing-kinds#references)) |
| `is_hdf5(filename, error)` | true if a file has the signature of HDF5; it never stops the program, `error` or not |
| `HDF5_UNLIMITED` | in `max_dims`, a last dimension without limit |
| `HDF5_OK`, `HDF5_ERROR_*` | the [codes](/guide/errors) |
| `mpi_store(comm, info, align, threshold, gather, size_at_close)` | the store of the ranks of `comm`, from `hdfor_mpi` (MPI modes only): give it to `create` or `open`; its options, all optional, set MPI-IO's hints, the alignment of the pieces, the gathering of writes and the size set at `close` ([MPI-IO and file systems](/guide/mpi-io#the-store-s-options)) |
| `compact(filename, compacted, error)` | writes a file again into another without the space no object uses, as h5repack ([Deleting, moving, compacting](/guide/changing#deleting-moving-compacting)) |
| `memory_store(bytes)` | a store in memory, from `hdfor`: empty, to build a file in memory; with `bytes`, the file they are, to read it ([Files in memory](/guide/writing#files-in-memory)) |

## hdf5_file

`error`, of type `hdf5_error`, is optional and comes right after the required arguments; without it, a failure stops the
program (`error stop`). The arguments after `error` are options: pass them by keyword (`compression=6`). Their order is not
part of the API, and options are added among them. A path starts from the root; the first slash may be left out; a path
through an external link is followed, into the other file.

| Method | While | What it does |
|---|---|---|
| `open(filename, error, action, store)` | closed | opens a file that exists, to read it; with `action='readwrite'`, to add to it ([Changing a file](/guide/changing#changing-a-file)); with `store=mpi_store(comm)`, by every rank of `comm` ([Changing a file together](/guide/parallel#changing-a-file-together)) |
| `create(filename, error, store, track_order, swmr)` | closed | creates a file, or replaces it, to write it; with `swmr=.true.`, to be read by other programs while it is written ([While another program writes it](/guide/live#while-another-program-writes-it)); with `store=mpi_store(comm)`, by every rank of `comm` ([Parallel files](/guide/parallel)); with `track_order=.true.`, its groups keep the order of creation ([The order of creation](/guide/writing#the-order-of-creation)) |
| `close(error, image)` | any | closes the file; not an error if it is closed; with `image`, the bytes of the file ([Files in memory](/guide/writing#files-in-memory)) |
| `flush(error)` | writing | makes readable what was written so far |
| `refresh(error)` | reading | reads what another program wrote and flushed since ([While another program writes it](/guide/live#while-another-program-writes-it)) |
| `wait(error)` | writing | completes the writes this rank started with `nonblocking=.true.`; `flush`, `close` and a read of the file being written do it too ([Writing while computing](/guide/parallel#writing-while-computing)) |
| `write(path, x, error, attribute, compression, unsigned, nonblocking, copy, nbit, scale_offset, external)` | writing | writes a dataset, or an attribute; integers unsigned with `unsigned=.true.`; an array through n-bit (`nbit=`) or scale-offset (`scale_offset=`) ([Keeping only the bits that matter](/guide/compression#keeping-only-the-bits-that-matter)); an array raw in another file (`external=`, [Data kept elsewhere](/guide/elsewhere#writing-data-kept-elsewhere)) ([Unsigned integers](/guide/writing-kinds#unsigned-integers)); with `nonblocking=.true.` the write of a declared dataset of one rank is started, and the call returns: the array is read in place, left as it is until `wait` (a variable, not an expression; declare it `asynchronous, target`), unless `copy=.true.` (always copied with nvfortran 26.9); without `mpi_store` the write is done at once ([Writing while computing](/guide/parallel#writing-while-computing); a field on the GPU: [Data on the GPU](/guide/parallel#data-on-the-gpu)) |
| `write(path, x, error, attribute, compression, variable, encoding)` | writing | text: of variable length with `variable=.true.`, in UTF-8 with `encoding='utf-8'` ([Text](/guide/writing-kinds#text)); logicals take `attribute` and `compression` ([Logicals](/guide/writing-kinds#logicals)) |
| `write(path, t, error, attribute, compression)` | writing | a table, `type(hdf5_table)`, as a compound dataset of one dimension ([Tables](/guide/writing-kinds#tables)) |
| `create_group(path, error, track_order)` | writing | creates a group and those above it; with `track_order=.true.`, the group keeps the order its links are made in ([The order of creation](/guide/writing#the-order-of-creation)) |
| `abandon(error)` | writing | gives the file up: the next `flush` or `close` fails, on every rank, and the file has no superblock ([Parallel files](/guide/parallel#errors)) |
| `declare(path, mold, dims, error, owner, compression, max_dims, unsigned, shared, chunk_dims, variable, nbit, scale_offset)` | writing | adds a dataset of the kind of `mold` (a number of the six kinds below, or a text whose length is that of the texts; with `variable=.true.` and `max_dims`, text of variable length that grows) whose data `write` puts later; with `max_dims` (the last dimension up to it, or `HDF5_UNLIMITED`) it grows; `chunk_dims` divides it in the chunks asked; see [Declaring a dataset](/guide/writing#declaring-a-dataset-before-its-data) |
| `dataset(path, error)` | reading, writing | the handle of a dataset, `type(hdf5_dataset)`: its parts are read or written through it; in a file being written, a dataset declared ([Parts of a dataset](/guide/writing#parts-of-a-dataset)) |
| `write(d, x, error, start, count, stride)` | writing | writes a box of a declared dataset through its handle `d`; of a shared dataset, every rank together ([Shared datasets](/guide/parallel#shared-datasets)) |
| `append(d, x, error, start)` | writing | appends to a dataset that grows: a slice, or as many as the last dimension of `x` ([Datasets that grow](/guide/writing#datasets-that-grow)); of a shared dataset, every rank its part, at `start`, one entry for each dimension that does not grow (`start` given to a dataset that is not shared is an error) ([Shared datasets](/guide/parallel#shared-datasets)); texts to a dataset of text of variable length declared to grow ([Text](/guide/writing-kinds#text)) |
| `extend(d, dims, error)` | writing | makes a dataset that grows larger, or smaller (the slices past the end dropped), along its last dimension ([Datasets that grow](/guide/writing#datasets-that-grow)) |
| `delete(path, error, attribute)` | writing | deletes an object (a group with all it holds), or with `attribute` an attribute of it, of a file written or changed; the space it took is not used again (`compact`) ([Deleting, moving, compacting](/guide/changing#deleting-moving-compacting)) |
| `move(path, to, error, attribute)` | writing | moves an object to another path, with all it holds; it keeps its address; with `attribute`, renames the attribute to `to` ([Deleting, moving, compacting](/guide/changing#deleting-moving-compacting)) |
| `copy(path, to, error, source)` | writing | copies a dataset, its data and attributes, in the same file; with `source`, another file (`type(hdf5_file)`) open to be read, a dataset or a group with all it holds ([Copies](/guide/changing#copies)) |
| `link(path, target, error, file)` | writing | makes a soft link: `path` stands for `target`; with `file`, an external link, to `target` of that file ([Links](/guide/elsewhere#writing-links)) |
| `link_target(path, target, error, file)` | reading, writing | the path a soft link stands for; of an external link, the path and its `file` |
| `virtual(path, mold, dims, sources, places, error, files)` | writing | a virtual dataset: the box of each source (`type(hdf5_region)`, of this file or of `files(k)`) seen at the box of its place ([Data kept elsewhere](/guide/elsewhere#writing-data-kept-elsewhere)) |
| `write_references(path, targets, error)` | writing | references to the objects at `targets`, a dataset of rank 1; blank, a null reference ([References](/guide/writing-kinds#references)) |
| `write_regions(path, regions, error)` | writing | references to regions, `type(hdf5_region)` |
| `write_sequences(path, values, starts, error, attribute)` | writing | sequences of variable length: `values` one after the other, `starts` where each starts ([Sequences](/guide/writing-kinds#sequences-of-variable-length)) |
| `read(d, x, error, start, count, stride, convert)` | reading | reads a box of a dataset through its handle `d` ([Parts of a dataset](/guide/reading#parts-of-a-dataset)) |
| `read(path, x, error, attribute, convert, member)` | reading, writing | reads into a variable of the same shape, of the same kind or one that holds it; another with `convert=.true.` ([Kinds](/guide/reading-kinds#kinds)); with `member`, a member of a compound ([Tables](/guide/reading-kinds#tables)) |
| `read_allocatable(path, x, error, attribute, convert, member)` | reading, writing | reads into an allocatable variable |
| `read_references(path, targets, error, attribute, attributes)` | reading, writing | the path of the object each reference points to, blank for a null one; with `attributes`, the name of the attribute a reference to an attribute points to ([References](/guide/reading-kinds#references)) |
| `read_regions(path, regions, error, attribute)` | reading, writing | references to regions: their paths and boxes |
| `read_sequences(path, values, starts, error, attribute, convert)` | reading, writing | sequences of variable length, as `write_sequences` writes them |
| `names(path, list, error, order)` | reading, writing | the names of what a group holds, sorted; `order='creation'`: in the order they were made, if the group keeps it |
| `attribute_names(path, list, error)` | reading, writing | the names of the attributes of an object, sorted |
| `dims(path, list, error, attribute, member)` | reading, writing | the dimensions, the fastest first |
| `chunk_dims(path, list, error)` | reading, writing | the dimensions of a chunk, the fastest first; none for a dataset in one piece |
| `members(path, list, error, attribute)` | reading, writing | the paths of the members of a compound, `a/b` for one in a compound in it; each read with `member=` |
| `enumeration(path, names, values, error, attribute)` | reading, writing | the names and values of the members of an enumeration |
| `scales(path, list, error)` | reading, writing | the path of the dimension scale of each dimension of a dataset, the fastest first; blank for none ([Dimension scales](/guide/ecosystem#dimension-scales)) |
| `set_scale(path, error, name)` | writing | makes a dataset of rank 1 a dimension scale: its attributes CLASS and NAME (the last part of its path, else `name`) |
| `attach_scales(path, list, error)` | writing | gives every dimension of a dataset its scale, the fastest first, blank for none; each scale lists the dataset in its REFERENCE_LIST: netCDF-4 reads them as its dimensions ([netCDF-4](/guide/ecosystem#netcdf-4)) |
| `visit(path, list, error)` | reading, writing | the path of every object below a group, once each, depth first, by name: as h5py's `visititems` ([Walking a file](/guide/reading#walking-a-file)) |
| `info(path, information, error, attribute)` | reading, writing | what is known of an object, `type(hdf5_info)`: kind, address, hard links, attributes, layout, bytes stored, offset, filters, time; of an attribute; of the root, the file |
| `has(path, error, attribute)` | reading, writing | true if it is there; a path that leads nowhere is not an error |
| `kind_of(path, error, attribute, member)` | reading, writing | what it is: one of the names below, blank if there is nothing |

A file being written, created or changed, is read by the calls marked *writing*: they read what was written so far
([Reading a file being written](/guide/live#reading-a-file-being-written)); a box through a handle is read in a file
being read.
`x` is of kind `R8P`, `R4P`, `I8P`, `I4P`, `I2P` or `I1P` of [PENF](https://github.com/szaghi/PENF) and rank 0 to 7, logical,
complex of kind `R4P`, `R8P` (and `R16P`) and rank 0 to 6, `real(R16P)` when PENF has it, or text. Through a handle (the box
read, the box write, `append`) the six kinds only; `append` takes text of variable length too.
`compression` is a level from 0, none, to 9.
A box is `start` (from 1, 1 by default), `count` (the shape of `x` by default, with 1 in the dimensions `x` has not) and
`stride` (1 by default), one entry for each dimension of the dataset, of kind `I8P`. A handle is a value with nothing to close;
it serves the file it came from while that file stays open.

### What each kind takes

One generic name serves every kind, and the options differ by kind:

| Option | Taken by |
|---|---|
| `attribute` | every read and write by path, `dims`, `has`, `kind_of`, `delete`, `move`, `info`, `members`, `enumeration`, the references and sequences read, `write_sequences` |
| `compression` | `write` of numbers, text, logicals and tables; `declare` |
| `unsigned` | `write` of integers; `declare`; `hdf5_table%add` |
| `nonblocking`, `copy` | `write` of numbers |
| `nbit`, `scale_offset` | `write` of arrays of numbers (`nbit` of integers); `declare` |
| `external` | `write` of arrays of numbers |
| `variable`, `encoding` | `write` of text (`variable` also `declare`) |
| `convert` | `read` and `read_allocatable` of numbers and complex numbers, the box read, `read_sequences` |
| `member` | `read` and `read_allocatable` of numbers and text, `dims`, `kind_of` |

### In a file of several ranks

A file written through `mpi_store` ([Parallel files](/guide/parallel)) refuses, with `HDF5_ERROR_UNSUPPORTED` or
`HDF5_ERROR_STATE`, what changes or links what is there: `delete`, `move`, `copy`, `virtual`, `external=` and
`write_references`. Each rank writes datasets it owns, or its part of a shared one.

### What is returned on a failure

The lists returned (`names`, `attribute_names`, `dims`, `chunk_dims`, `members`, `enumeration`, `scales`,
`read_references`, `read_regions`, `visit`) are allocated with no element when the call fails. `read_allocatable` and
`read_sequences` leave their variables as they were.

### The names of kind_of

`group`; the kinds HDFor reads, `I1P`, `I2P`, `I4P`, `I8P`, `U1P`, `U2P`, `U4P`, `U8P` (unsigned integers, bitfields and
enumerations of them, read into a wider kind: [Kinds](/guide/reading-kinds#kinds)), `R2P`, `R4P`, `R8P`,
`R16P`, `C4P`, `C8P`, `C16P` (complex numbers by the kind of their parts), `text`; an enumeration gives the name of its
integers; `compound`, `sequence`, `reference`, read by their own calls; `opaque`, `array`, `time`, `enumeration`, `bitfield`,
`integer`, `unsigned`, `real`, `complex`, `variable-length` when HDFor does not read them as they are (a width or a layout
of its own); `other`, an object that is neither a group nor a dataset (a datatype kept by name); `unknown`; blank, nothing at
the path. `hdfor_test_types` checks each name read from the reference files.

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
