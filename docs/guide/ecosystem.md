# The ecosystem

HDFor reads what the tools around HDF5 write, and writes what they read. Its [corpus](./testing#the-corpus) holds the files
of h5py, netCDF-4, PyTables, VTK and Julia's JLD2, made again at every push and read as h5py reads them; the filters of the
plugins it reads are in [Compression](./compression#reading).

## Dimension scales

A dimension scale is a dataset of rank 1 that gives the coordinates of a dimension of other datasets: netCDF-4 builds its
dimensions on them, h5py shows them as `dims`, and xarray, ParaView and the netCDF tools follow them. HDFor writes and reads
them as the library's H5DS does:

```fortran
call f%create('climate.h5', error, track_order=.true.)
call f%write('/time', time, error)                ! the coordinates
call f%write('/lat', lat, error)
call f%write('/lon', lon, error)
call f%set_scale('/time', error)                  ! each a scale: its attributes CLASS and NAME
call f%set_scale('/lat', error)
call f%set_scale('/lon', error, name='longitude')
call f%write('/temperature', temperature, error)  ! temperature(lon, lat, time): the fastest first
call f%attach_scales('/temperature', ['/lon ', '/lat ', '/time'], error)
```

`attach_scales` gives every dimension of a dataset its scale in one call, in the order of `dims`, the fastest first; a blank
leaves a dimension without one. The dataset and its scales are written or declared before, in this file. Reading:

```fortran
character(:), allocatable :: list(:)

call f%scales('/temperature', list, error)        ! ['/lon ', '/lat ', '/time']
call f%read_allocatable('/lon', name, error, attribute='NAME')   ! 'longitude'
```

A dimension with more than one scale gives the first. The library also lists, in an attribute `REFERENCE_LIST` of each scale,
the datasets it is attached to, each with its dimension: HDFor reads the scales by the datasets' `DIMENSION_LIST`, as h5py's
`dims` and netCDF do, and writes `REFERENCE_LIST` too, as `H5DSattach_scale` does, so that the library's `H5DSis_attached`
finds every pair (`scripts/check_attached.py` checks it). A scale there before keeps the datasets its `REFERENCE_LIST` had,
the new ones added; a scale lists 4,000 datasets at most (one message of the header). Not in a file written by several ranks:
there `DIMENSION_LIST` only. The scales are given once: HDFor adds to a file, it does not take them back. A scale, or a dataset
with scales, of a file changed keeps its address ([Changing a file](./changing#changing-a-file)): the references stay right.

## netCDF-4

A file of HDFor whose dimensions have their scales is a netCDF-4 file: netCDF-C, and so `ncdump`, netCDF4-python, xarray and
the netCDF Fortran library, open it with its dimensions and variables. As netCDF writes them:

- a dimension is a scale; a coordinate variable is the scale of the same name, its values the coordinates;
- a dimension without coordinates is a scale too, with the NAME netCDF gives it:
  `call f%set_scale('/station', error, name='This is a netCDF dimension but not a netCDF variable.')`;
- the dimensions of a variable are its scales, the fastest first in HDFor, the slowest first in netCDF's own listing;
- the attributes of netCDF (`units`, `long_name`, `_FillValue` of the kind of the variable) are attributes as any other;
- `track_order=.true.` keeps the order in which variables and attributes were made, which netCDF shows.

A group of the file is a group of netCDF, with its own dimensions. `hdfor_test_write_scales` writes a file so, with a group,
and `scripts/check_scales.py` reads it with netCDF4-python (the netCDF-C library) and with h5py: the dimensions, the
dimensions of each variable, their scales and names, the values. The netCDF-4 files of the corpus, written by netCDF-C, are
read with their dimensions.
