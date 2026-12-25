---
title: A file netCDF and xarray read
---

# A file netCDF and xarray read

Your results go to people who use xarray, `ncdump` or ParaView's netCDF reader: they want each variable with its
dimensions and coordinates. In HDF5 a coordinate is a *dimension scale*, and a file whose datasets have their scales is a
netCDF-4 file. Write the coordinates, make each a scale, write the field, and give each of its dimensions its scale, the
fastest first:

<<< @/examples/snippets/c_netcdf-write.F90{fortran}

HDFor reads them back as h5py's `dims` and netCDF do:

<<< @/examples/snippets/c_netcdf-read.F90{fortran}

<<< @/examples/output/netcdf.txt{text}

netCDF4-python sees the dimensions and variables, the slowest first as netCDF lists them:

```text
>>> netCDF4.Dataset('climate.nc')
root group (NETCDF4 data model, file format HDF5):
    dimensions(sizes): time(4), lat(3), lon(5)
    variables(dimensions): float64 time(time), float64 lat(lat), float64 lon(lon), float64 temperature(time, lat, lon)
```

and xarray selects by coordinate:

```python
import xarray as xr
ds = xr.open_dataset('climate.nc')
ds.temperature.sel(lat=45).isel(time=-1)     # the last day, along the 45th parallel
```

- `track_order=.true.` keeps the order in which the variables and attributes were made, which netCDF shows.
- A dimension without coordinates (stations, cells) is a scale too, with the name netCDF gives such a dimension:
  `call f%set_scale('/station', error, name='This is a netCDF dimension but not a netCDF variable.')`.
- `units`, `long_name` and the other attributes of the netCDF conventions are attributes as any other.

More: [Dimension scales](/guide/ecosystem#dimension-scales) and [netCDF-4](/guide/ecosystem#netcdf-4). The program:
`docs/examples/src/c_netcdf.F90`; the output above of netCDF4-python 1.7.6 on netCDF-C 4.10.1 and xarray read its file.
