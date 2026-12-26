call f%create('counts.h5', error)
call f%declare('/counts', 0_I8P, [0_I8P], error, max_dims=[HDF5_UNLIMITED])
d = f%dataset('/counts', error)
do step = 1, 100
   call f%append(d, cells(step), error)
   call f%read_allocatable('/counts', counts, error)   ! the counts of the steps so far
enddo
