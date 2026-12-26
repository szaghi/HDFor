call f%declare('/Points', 0._R8P, [3_I8P, 0_I8P], error, max_dims=[3_I8P, HDF5_UNLIMITED], chunk_dims=[3_I8P, 4096_I8P])
call f%chunk_dims('/Points', chunks, error)
