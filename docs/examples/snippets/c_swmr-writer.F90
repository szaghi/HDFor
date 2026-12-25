call writer%create('run.h5', error, swmr=.true.)    ! readers may follow this file while it grows
call writer%declare('/residual', 0._R8P, [0_I8P], error, max_dims=[HDF5_UNLIMITED])
d = writer%dataset('/residual')
call writer%flush(error)                            ! the first state readers can open
