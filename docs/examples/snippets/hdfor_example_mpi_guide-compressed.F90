call f%declare('/pressure', 0._R8P, [nx_all, ny_all, nz_all], error, shared=.true., compression=6)   ! every rank
d = f%dataset('/pressure', error)
call f%write(d, piece, error, start=[i0, j0, k0])   ! each rank, its pieces, when it likes
call f%close(error)                                 ! every rank: the chunks gathered, compressed, written
