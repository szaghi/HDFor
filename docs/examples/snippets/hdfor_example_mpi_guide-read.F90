call f%open('run.h5', error, store=mpi_store(comm))   ! every rank
call f%read(name_of(me), back, error)                  ! a dataset of its own
d = f%dataset('/field', error)                         ! a shared dataset: each rank its box
call f%read(d, back, error, start=[i0, j0, k0])
call f%close(error)                                    ! every rank
