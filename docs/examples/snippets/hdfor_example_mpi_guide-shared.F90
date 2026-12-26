call f%declare('/pressure', 0._R8P, [nx_all, ny_all, nz_all], error, shared=.true.)   ! every rank
d = f%dataset('/pressure', error)
call f%write(d, piece, error, start=[i0, j0, k0])                                      ! every rank, its piece, together
