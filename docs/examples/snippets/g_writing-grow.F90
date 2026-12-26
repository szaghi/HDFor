call f%declare('/temperature', 0._R8P, [NX, NY, 0_I8P], error, max_dims=[NX, NY, HDF5_UNLIMITED])
d = f%dataset('/temperature')
do step = 1, STEPS
   t = 300._R8P + step                                 ! the field t(nx,ny) of the step
   call f%append(d, t, error)
   if (mod(step, 100) == 0) call f%flush(error)        ! readable up to here, even if the program is killed
enddo
