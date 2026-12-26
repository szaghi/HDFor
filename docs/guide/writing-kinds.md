---
title: Writing kinds
---

# Writing kinds

What `write` and `declare` do with the kinds beyond the six numbers of [Writing a file](./writing): text,
unsigned integers, reals of 16 bytes, tables, sequences of variable length, references, complex numbers and logicals. How
each comes back: [Reading kinds](./reading-kinds).

## Text

Text is written with a fixed length, that of the Fortran variable, padded with blanks: h5py reads it as `bytes`. With
`variable=.true.` it is written of variable length, each text without its trailing blanks, in the global heap: h5py reads it
as `str`, and so does every tool that reads Python's strings. `encoding='utf-8'` marks either kind as UTF-8 (the default is
ASCII): the bytes are written as they are. Text of variable length is written whole, datasets and attributes of rank 0 and 1,
without compression and not by several ranks; or declared to grow (rank 1, `variable=.true.` and `max_dims`, any text as the
model) and appended to, a few texts at a time, as VTKHDF's field data of a time series.

```fortran
call f%write('/names', names, error, variable=.true., encoding='utf-8')   ! h5py: f['names'].asstr()[()] or str values
call f%write('/', 'a run of the solver', error, attribute='title', variable=.true.)

call f%declare('/FieldData/labels', ' ', [0_I8P], error, max_dims=[HDF5_UNLIMITED], variable=.true.)
d = f%dataset('/FieldData/labels', error)
call f%append(d, ['step one', 'step two'], error)
```

## Unsigned integers

Fortran has no unsigned integers, formats such as VTKHDF want them. With `unsigned=.true.` an integer of 1, 2, 4 or 8 bytes is
written unsigned, its bits as they are: `-1_I1P` is 255 for every reader, `-huge(1_I4P) - 1` is 2147483648. It applies to
`write` (datasets and attributes) and `declare`; a real is refused. They are read back as their values, into a wider kind
([Reading a file](./reading-kinds#kinds)).

```fortran
call f%write('/cells/types', types, error, unsigned=.true.)   ! integer(I1P) :: types(:), uint8 in the file
```

## Reals of 16 bytes

Built with `-DPENF_R16P` ([Installation](./installation)), HDFor writes `real(R16P)` as IEEE binary128, little-endian:
datasets of any rank, compressed if asked, and attributes. The HDF5 library and its tools read them (`h5dump`); h5py
cannot, as NumPy has no such real.

## Tables

A table is made from one array per column, `type(hdf5_table)`, and written as one compound dataset (or attribute) of a
row an element, which h5py reads as a structured array ([D7](./decisions#d7-compound-types-in-fortran)):

```fortran
type(hdf5_table) :: t
call t%add('id', ids)                  ! integer(I4P) :: ids(n): a number a row
call t%add('place', places)            ! character(8) :: places(n): a text a row
call t%add('xy', xy)                   ! real(R8P) :: xy(2,n): an array of 2 a row
call t%add('types', types, unsigned=.true.)
call f%write('/sensors', t, error)     ! compression= as for any dataset
```

Members are integers and reals of the six kinds (`unsigned=.true.` for integers), arrays of them (a rank-2 array, the
member along the first dimension) and text of fixed length. Every member must have the rows of the first; a name twice, or
other rows, is an error that `write` returns. In a file of one rank. They are read back by member
([Reading a file](./reading-kinds#tables)).

## Sequences of variable length

`write_sequences` writes sequences of variable length of numbers from the same two arrays, values and starts: a dataset or
an attribute of rank 1, which h5py reads as `vlen_dtype`. The values go in the global heap; an empty sequence takes no room
there. In a file of one rank.

```fortran
call f%write_sequences('/cells/nodes', nodes, starts, error)    ! starts(1) = 1, starts(n+1) = size(nodes) + 1
```

## References

`write_references` writes references to objects, from their paths, and `write_regions` references to regions, each a path
and its boxes (`type(hdf5_region)`, as [Reading a file](./reading-kinds#references) reads them; `is_all` for all of the dataset):
datasets of rank 1, in the encoding before HDF5 1.12, which every version of the library and h5py read. The objects must be
written or declared before, in this file; an empty path is a null reference. The address of each object is written when it
has its place, at every `flush` and at `close`. Not as attributes, and not in a file written by several ranks.

```fortran
type(hdf5_region) :: probe(1)
probe(1)%path = '/fields/pressure'
probe(1)%start = reshape([10_I8P, 20_I8P], [2, 1])
probe(1)%count = reshape([5_I8P, 5_I8P], [2, 1])
call f%write_references('/selected', ['/fields/pressure', '/fields/density '], error)
call f%write_regions('/probes', probe, error)
```

## Complex numbers

`complex(R4P)`, `complex(R8P)` and, with `-DPENF_R16P`, `complex(R16P)` are written as h5py writes NumPy's complex numbers:
a compound of two reals, `r` and `i`, which h5py reads back as `complex64` or `complex128` and every HDF5 reader as a
compound. Ranks 0 to 6, compressed if asked, and attributes.

```fortran
call f%write('/spectrum/modes', modes, error)                 ! complex(R8P) :: modes(:), complex128 for h5py
```

## Logicals

A `logical` is written as h5py writes NumPy's `bool`: an enumeration of 1-byte integers, `FALSE` 0 and `TRUE` 1, which
h5py reads back as `bool` and any reader as integers. Datasets of any rank, compressed if asked, and attributes.

```fortran
call f%write('/cells/is_wet', is_wet, error)                 ! logical :: is_wet(:), bool for h5py
```
