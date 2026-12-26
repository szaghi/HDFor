call f%create('owned.h5', error, store=mpi_store(comm))   ! every rank
do r = 0, ranks - 1                                        ! every rank declares every block
   call f%declare(name_of(r), 0._R8P, dims_of(r), error, owner=r)
enddo
call f%write(name_of(me), piece, error)                   ! each rank its own, when it likes
call f%close(error)                                        ! every rank
