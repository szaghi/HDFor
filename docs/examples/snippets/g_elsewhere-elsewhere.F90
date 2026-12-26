type(hdf5_region) :: sources(2), places(2)
call f%write('/raw', samples, error, external='samples.bin')  ! the array, raw, little-endian, in samples.bin
sources(1)%path = '/day1/t'                                   ! a box of each source, and where it is seen
sources(1)%start = reshape([1_I8P, 1_I8P], [2, 1])
sources(1)%count = reshape([100_I8P, 24_I8P], [2, 1])
places(1)%start = reshape([1_I8P, 1_I8P], [2, 1])
places(1)%count = reshape([100_I8P, 24_I8P], [2, 1])
sources(2) = sources(1)
sources(2)%path = '/t'                                        ! of another file
places(2)%start = reshape([1_I8P, 25_I8P], [2, 1])
places(2)%count = reshape([100_I8P, 24_I8P], [2, 1])
call f%virtual('/week', 0._R8P, [100_I8P, 48_I8P], sources, places, error, files=[character(8) :: '', 'day2.h5'])
