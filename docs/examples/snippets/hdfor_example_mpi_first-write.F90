call f%create('plate_mpi.h5', error, store=mpi_store(MPI_COMM_WORLD%MPI_VAL))      ! every rank
call f%declare('/temperature', 0._R8P, [NX, COLUMNS * ranks], error, shared=.true.) ! every rank, the same
do r = 0, ranks - 1                                                               ! every rank declares every residual
   write(name, '(A,I0)') '/residual_', r
   call f%declare(trim(name), 0._R8P, [1_I8P], error, owner=r)
enddo
d = f%dataset('/temperature', error)
call f%write(d, strip, error, start=[1_I8P, me * COLUMNS + 1_I8P])                 ! every rank its strip, together
write(name, '(A,I0)') '/residual_', me
call f%write(trim(name), residual, error)                                         ! each rank its own
call f%close(error)                                                               ! every rank
