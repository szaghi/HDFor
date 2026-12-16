---
title: Open a field in ParaView
---

# Open a field in ParaView

ParaView needs to be told what the numbers of an HDF5 file are. An XDMF file, a few lines of XML, tells it:

<<< @/examples/snippets/c_paraview-write.F90{fortran}

Open `field.xmf`, not `field.h5`. ParaView 6.1.1 shows 12,288 points and the range that the program prints:

<<< @/examples/output/c_paraview.txt{text}

- The dimensions go from the slowest to the fastest: `NK NJ NI`, the contrary of the Fortran declaration.
- `Center="Node"` is for values on the points. For values in the cells write `Center="Cell"`, and in `Topology` the points, one more than
  the cells each way.
- Every `DataItem` has its `Format`: without it one of the two XDMF readers of ParaView (*Xdmf3 Reader S*) aborts.
- Compressed datasets need nothing more.
- On Windows, with the file inside WSL, the field can come out empty without a warning: the HDF5 library of ParaView cannot lock a
  file there. Set the environment variable `HDF5_USE_FILE_LOCKING=FALSE` for your user and start ParaView again.

For writing XDMF from Fortran without composing XML see [MOTIOn](https://github.com/szaghi/MOTIOn).

The program: `docs/examples/src/c_paraview.F90`.
