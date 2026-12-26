call f%write('/names', names, error, variable=.true., encoding='utf-8')   ! h5py: f['names'].asstr()[()] or str values
call f%write('/', 'a run of the solver', error, attribute='title', variable=.true.)

call f%declare('/FieldData/labels', ' ', [0_I8P], error, max_dims=[HDF5_UNLIMITED], variable=.true.)
d = f%dataset('/FieldData/labels', error)
call f%append(d, ['step one', 'step two'], error)
