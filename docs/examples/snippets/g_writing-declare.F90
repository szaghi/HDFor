call f%declare('/pressure', 0._R8P, [NX, NY, NZ], error)
p = 101325._R8P                                        ! the data are computed
call f%write('/pressure', p, error)
