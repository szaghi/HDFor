---
title: Reading kinds
---

# Reading kinds

How a dataset of each kind of the file comes into a Fortran variable: the conversions between the six
kinds, tables by member, sequences of variable length and references. How they are written: [Writing kinds](./writing-kinds).

## Kinds

A number is read into a variable of its own kind, or of a kind that holds every value of it unchanged: an integer into a
wider integer, a real into a wider real, an integer into a real whose mantissa holds it (`I1P` and `I2P` into `R4P` or
`R8P`, `I4P` into `R8P`). Any other pair, where a value could change, is refused with `HDF5_ERROR_KIND` unless the read asks
for it with `convert=.true.`: a narrower kind, `I4P` into `R4P`, `I8P` into `R8P` (rounded), a real into an integer (toward
zero). A value that does not fit is an error either way, and so is a NaN read into an integer; the variable may then be
left in part written. Whole datasets, attributes, arrays that take the shape and parts through a handle convert alike.

Fortran has no unsigned integers. `kind_of` names those of a file by their width, `U1P`, `U2P`, `U4P` and `U8P`, and they are
read as if they were signed and one size wider: `uint8` into `I2P`, `I4P`, `I8P`, `R4P` or `R8P` with nothing asked,
`uint32` into `I8P` or `R8P`. Into their own width they need `convert=.true.`, and a value above the signed range is then an
error (255 does not fit in `I1P`). `uint64` has no wider kind: it is read into `I8P` as long as every value is at most
`huge(1_I8P)`, and a larger one is an error, with its value in the message ([D6](./decisions#d6-kinds-that-fortran-has-not)).

```fortran
integer(I2P) :: types(1000)
call f%read('/cells/types', types, error)                  ! uint8 in the file (VTKHDF): widened, nothing asked
```

Reals of 2 bytes (NumPy's `float16`, `R2P` for `kind_of`) have no Fortran kind: they are read exactly into `R4P` or `R8P`,
with nothing asked. Reals of 16 bytes (IEEE binary128, `R16P`) are read as they are into `real(R16P)` where HDFor is built
with `-DPENF_R16P` ([Installation](./installation)), and any other number widens into them; without it they are read into
`R8P` with `convert=.true.`, rounded, and one beyond its range is an error. They are read whole, not by parts through a handle.

Complex numbers are read into `complex(R4P)`, `complex(R8P)` or, with `-DPENF_R16P`, `complex(R16P)`, as reals are:
widened with nothing asked, narrowed with `convert=.true.`. HDFor knows them in both forms a file holds: the compound of two
reals `r` and `i` (or `real` and `imag`) that h5py and NumPy write, and the complex class of HDF5 2.0. `kind_of` names them
`C4P`, `C8P` or `C16P`, the bytes of a part; ranks 0 to 6, read whole, not by parts through a handle.

```fortran
complex(R8P) :: modes(64)
call f%read('/spectrum/modes', modes, error)                ! NumPy's complex128, or complex64 widened
```

The time class (seconds, as h5py writes `H5T_UNIX_D32LE` and `D64LE`; HDF5's own tools do not read it) is read as the
signed integers of its width, `I4P` or `I8P`.

An element of the array class is read as numbers of its base, its dimensions the first ones of the variable, the fastest
first: a dataset of four arrays of 2 by 3 reals (h5py and h5dump say `(4)` of `[2][3]`) is read into `real(R8P) ::
x(3,2,4)`, and `dims` says so. Arrays of arrays and arrays in attributes read alike. Opaque data (NumPy's `void`; `kind_of`
says `opaque`) are read as bytes, `integer(I1P)`, the size of an element the first dimension. They are read whole, not by
parts through a handle.

An enumeration is read as the integers of its base, and `kind_of` names that base. Its members, their names and values in
the order of the file, come from `enumeration`. h5py's booleans are an enumeration of 1-byte integers, `FALSE` 0 and `TRUE`
1: they read into integers, or into `logical`, as any integers do (0 is false, any other value true). A bitfield of 1, 2, 4
or 8 bytes reads as an unsigned integer of its width, its bits as they are.

```fortran
character(:), allocatable :: names(:)
integer(I8P), allocatable :: values(:)
logical :: is_wet(500)
call f%enumeration('/cells/material', names, values, error)  ! ['WATER', 'ROCK', 'AIR'], [0, 1, 2]
call f%read('/cells/is_wet', is_wet, error)                  ! numpy bool in the file
```

```fortran
real(R8P) :: p(100)
call f%read('/pressure_single', p, error)                   ! R4P in the file: widened, nothing asked
integer(I2P) :: n(3)
call f%read('/counts', n, error, convert=.true.)           ! I8P in the file: each value must fit in I2P
```

The dimensions are those of Fortran, the fastest first. Tools that follow C, such as h5dump and h5py, list them the other way round: a
variable of shape `(5,3)` is a dataset `(3, 5)` for them. The elements are the same.

Text loses its padding. Into a variable longer than the text it is padded with blanks; a shorter one is an error. Text of
variable length, as h5py writes Python `str`, reads the same way, from datasets and attributes of rank 0 and 1: into a
variable of fixed length, or into `character(:), allocatable` with `read_allocatable`, which takes the length of the longest
text. Its bytes come as they are: UTF-8 text keeps its bytes (`café` is five characters of Fortran).

## Tables

A compound, a table of NumPy's structured arrays, of PyTables or of the HDF5 library, is read one member at a time: `member=`
names it, as `kind_of` and `dims` take it too; a member of a compound inside, by its path, `pos/x`. `members` lists them in
the order of the file, those inside as paths; a complex number is one member. Every member reads as a dataset of its kind
would: numbers widened or converted, arrays as more dimensions, the first ones, text of fixed or variable length. A
compound is not read whole. In an array of compounds (h5dump's `tarray4.h5`: four elements, each an array of 4 compounds),
a member is read in every compound of the array, whose dimensions come after the member's own: `i` of four arrays of 4
reads as `i(4, 4)`, `members` lists those of its compounds.

```fortran
character(:), allocatable :: names(:)
real(R8P), allocatable :: energy(:), v(:,:)
call f%members('/particles', names, error)                          ! ['id', 'energy', 'name', 'pos/x', 'pos/y', 'v']
call f%read_allocatable('/particles', energy, error, member='energy')
call f%read_allocatable('/particles', v, error, member='v')         ! an array of 3 a row: v(3, rows)
```

## Sequences of variable length

A dataset (or an attribute) of sequences of variable length of numbers, as h5py writes `vlen_dtype`, is read whole into two
arrays: the values of all the sequences, one after the other, and where each starts, `n + 1` of them for `n` sequences, the
last one after the end. Sequence `i` is `values(starts(i):starts(i+1)-1)`, as a ragged array is kept in compressed rows;
the sequences go in the order of Fortran. Their numbers widen, or convert with `convert=.true.`, as any.

```fortran
integer(I4P), allocatable :: nodes(:)
integer(I8P), allocatable :: starts(:)
call f%read_sequences('/cells/nodes', nodes, starts, error)     ! cell i: nodes(starts(i):starts(i+1)-1)
```

## References

A dataset (or an attribute) of references is read as the paths of the objects they point to, blank for a null reference:
`read_references`, with `attributes=` the names of the attributes that references to attributes point to. References to regions
are read by `read_regions` into `type(hdf5_region)`: the path of the dataset and its boxes, `start(:,k)` and `count(:,k)`,
the fastest dimension first and from 1, as Fortran indexes it; a hyperslab is its blocks, points boxes of one element, all of
the dataset one box of its shape (`is_all`). Both encodings are read, that of h5py and of HDF5 before 1.12, and that of
HDF5 1.12 on; a reference to another file is refused.

```fortran
character(:), allocatable :: targets(:)
type(hdf5_region), allocatable :: regions(:)
call f%read_references('/selected', targets, error)              ! ['/fields/pressure', '/fields/density']
call f%read_regions('/probes', regions, error)                   ! regions(1)%path, regions(1)%start(:,1), ...
```
