call f%open('series.h5', error, action='readwrite', store=mpi_store(comm))
d = f%dataset('/columns', error)                      ! there before: shared by the ranks
call f%extend(d, [4_I8P, columns + ranks], error)
call f%write(d, my_column, error, start=[1_I8P, columns + me + 1])
call f%close(error)
