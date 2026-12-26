---
title: Feature map
---

# Feature map

What HDFor covers, and where each part stands. [The contract](./contract) goes into the structures of
the format, one by one.

| Part | State |
|---|---|
| Recognize an HDF5 file, user blocks included | done: [`is_hdf5`](./quickstart) |
| Open files of both families, the older layout (symbol tables) and the newer one (checksummed headers), and list their groups | done: [Reading a file](./reading) |
| Read datasets and attributes of rank 0 to 7: integers of 1, 2, 4 and 8 bytes, reals of 4 and 8 bytes, in either byte order; fixed-length text | done: [Reading a file](./reading) |
| Write files, the metadata checksummed but for the index of compressed datasets: datasets of the same kinds and ranks | done: [Writing a file](./writing) |
| Write groups, attributes, fixed-length text; make a file readable while it is written | done: [Writing a file](./writing) |
| Declare a dataset, write its data later | done: [Writing a file](./writing#declaring-a-dataset-before-its-data) |
| Read datasets in chunks, with shuffle, deflate and Fletcher-32 | done: [Compression](./compression) |
| Read datasets that grow without limit, in every format: their chunks listed by a version 1 B-tree, an extensible array or a version 2 B-tree | done: [The contract](./contract) |
| Write datasets that grow along their last dimension, a step at a time, flushed as they grow | done: [Writing a file](./writing#datasets-that-grow) |
| Open a file that exists to add groups, datasets and attributes, delete and replace attributes, in files of the library or of HDFor, of both families | done: [Writing a file](./changing#changing-a-file) |
| Grow the datasets a file has, in chunks laid out as HDFor writes them | done: [Writing a file](./changing#changing-a-file) |
| Make a dataset that grows smaller (`extend`), then grow it again; in a file changed too | done: [Writing a file](./writing#datasets-that-grow) |
| Chunks asked (`chunk_dims`), of HDFor's layout, and read back | done: [Writing a file](./writing#declaring-a-dataset-before-its-data) |
| Grow those of any chunk shape | not supported: a dataset there before grows if its chunks are laid out as HDFor lays them out ([Changing a file](./changing#changing-a-file)) |
| Soft links: written, read through, their paths read | done: [Writing a file](./elsewhere#writing-links) |
| Groups that keep the order of creation, written, listed in it, changed; those of the library too | done: [Writing a file](./writing#the-order-of-creation) |
| Copy a dataset in the same file, of HDFor or of the library, of any layout, its attributes too | done: [Writing a file](./changing#copies) |
| Copy a dataset or a group with all it holds from another file (H5Ocopy across files) | done: [Writing a file](./changing#copies) |
| Read a file while it is written, created or changed: what was written so far, from an image in memory | done: [Reading a file](./live#reading-a-file-being-written) |
| Hard links (a second name) | not supported: one link to each object ([the map](/reference/api-map), `h5lcreate_hard_f`) |
| Copy a group in the same file | not supported (from another file: done, [Copies](./changing#copies)) |
| Numbers read in another kind: widening silently, narrowing with `convert=.true.`, overflow an error | done: [Reading a file](./reading-kinds#kinds) |
| Integers written unsigned (`unsigned=.true.`), for VTKHDF | done: [Writing a file](./writing-kinds#unsigned-integers) |
| Unsigned integers read, into the next wider kind; `uint64` into `I8P`, a value above its range an error | done: [Reading a file](./reading-kinds#kinds) |
| Enumerations read as their integers, their names and values; bitfields as unsigned integers | done: [Reading a file](./reading-kinds#kinds) |
| Logicals written and read as h5py's booleans | done: [Writing](./writing-kinds#logicals), [Reading](./reading-kinds#kinds) |
| Reals of 2 bytes read; of 16 bytes read and written (`-DPENF_R16P`) | done: [Reading](./reading-kinds#kinds), [Writing](./writing-kinds#reals-of-16-bytes) |
| Complex numbers read (h5py's compound, HDF5 2.0's class) and written | done: [Reading](./reading-kinds#kinds), [Writing](./writing-kinds#complex-numbers) |
| Array types read as more dimensions; opaque data as bytes | done: [Reading a file](./reading-kinds#kinds) |
| Compound types read by member, nested by path; tables written from one array per member | done: [Reading](./reading-kinds#tables), [Writing](./writing-kinds#tables) |
| Sequences of variable length of numbers, read and written as values and starts | done: [Reading](./reading-kinds#sequences-of-variable-length), [Writing](./writing-kinds#sequences-of-variable-length) |
| References to objects, attributes and regions read, both encodings; to objects and regions written | done: [Reading](./reading-kinds#references), [Writing](./writing-kinds#references) |
| Walking a file: every object below a group (`visit`), and what is known of each (`info`: address, links, attributes, layout, bytes, offset, filters, time; of the file, its size and superblock) | done: [Walking a file](./reading#walking-a-file) |
| Text of variable length read and written, as h5py writes `str`: datasets and attributes; UTF-8 | done: [Reading](./reading#datasets), [Writing](./writing-kinds#text) |
| Text of variable length that grows, appended to a few texts at a time | done: [Writing a file](./writing-kinds#text) |
| Compressed datasets written: shuffle, deflate, Fletcher-32, n-bit, scale-offset | done: [Compression](./compression#writing) |
| Damaged files refused with an error | done: [Errors](./errors#damaged-files) |
| One file written by the ranks of an MPI program, each dataset by one rank, compressed or not | done: [Parallel files](./parallel) |
| Parts of datasets, boxes with steps, read and written through a handle; only the chunks a box reaches are read | done: [Reading](./reading#parts-of-a-dataset), [Writing](./writing#parts-of-a-dataset) |
| Datasets shared by the ranks, each writing its part, by collective MPI-IO | done: [Parallel files](./parallel#shared-datasets) |
| A file changed by the ranks together, its datasets there before shared as they grow | done: [Parallel files](./parallel#changing-a-file-together) |
| Reading in parallel: every rank its own blocks, or its box of a shared dataset, the metadata read once by rank 0 | done: [Parallel files](./parallel#restarts-reading-together) |
| Writing while computing: the write of a dataset of one rank started (`nonblocking=.true.`), its array read in place (or copied, `copy=.true.`), completed by `wait` | done: [Parallel files](./parallel#writing-while-computing) |
| Dimension scales, as netCDF-4 and h5py's `dims` read them: written (`set_scale`, `attach_scales`) and read (`scales`); a file netCDF-C opens with its dimensions | done: [The ecosystem](./ecosystem) |
| The filters of the ecosystem read: szip, n-bit, scale-offset, LZF, zstd | done: [Compression](./compression#reading) |
| n-bit and scale-offset written (`nbit=`, `scale_offset=`), read by h5py as the library's own | done: [Compression](./compression#keeping-only-the-bits-that-matter) |
| Data kept elsewhere written: raw in another file (`external=`), virtual datasets (`virtual`) | done: [Writing](./elsewhere#writing-data-kept-elsewhere) |
| Objects deleted and moved, attributes renamed; a file written again without the space nothing uses (`compact`) | done: [Deleting, moving, compacting](./changing#deleting-moving-compacting) |
| One writer, many readers: a file read by other programs while it is written (`swmr=.true.`, `refresh`), by HDFor and by h5py in SWMR mode | done: [While another program writes it](./live#while-another-program-writes-it) |
| Files in memory (HDF5's file images): built in memory (`memory_store()`), their bytes at `close(error, image=...)`, read from bytes (`memory_store(bytes)`) | done: [Writing](./writing#files-in-memory) |
| Data kept elsewhere read: external links followed (and written), data in other files, virtual datasets | done: [Reading](./elsewhere#reading-data-kept-elsewhere) |
| Files read by HDF5 1.8 and later, and their tools: checked by the h5dump of 1.8.20 (`scripts/check_old_readers.sh`) | done: [Writing](./writing#for-older-readers) |

## Outside its scope

- The API of the C library (`h5dopen_f` and its family).
- Writing for readers older than HDF5 1.8 (superblock 0); the filters of plugins other than LZF and zstd (Blosc,
  bitshuffle...): HDFor reports them by name.
