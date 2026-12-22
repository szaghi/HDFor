call f%create('checkpoint.h5', error, store=mpi_store(MPI_COMM_WORLD%MPI_VAL))
do r = 0, ranks - 1 ! every rank declares every block, in the same order
   do b = 1, BLOCKS
      call f%declare(path_of(r, b), 0._R8P, [NX, NX], error, owner=int(r, I4P))
   enddo
enddo
