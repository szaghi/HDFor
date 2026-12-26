call f%declare('/steps/pressure', 0._R8P, [nx_all, ny_all, nz_all, 0_I8P], error, shared=.true., &
               max_dims=[nx_all, ny_all, nz_all, HDF5_UNLIMITED])
d = f%dataset('/steps/pressure', error)
do step = 1, steps
   call f%append(d, piece, error, start=[i0, j0, k0])   ! every rank, its piece of the step
   call f%flush(error)                                    ! every rank: the steps so far, readable
enddo
