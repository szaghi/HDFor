call w%create('run.h5', error, swmr=.true.)                   ! the writer
call w%declare('/series', 0._R8P, [10_I8P, 0_I8P], error, max_dims=[10_I8P, HDF5_UNLIMITED])
d = w%dataset('/series', error)
call w%flush(error)                                           ! the first state a reader can open
call r%open('run.h5', error)                                  ! a reader, in another program as a rule
do step = 1, STEPS
   row = row + 1._R8P
   call w%append(d, row, error)
   call w%flush(error)                                        ! readers see it now
   call r%refresh(error)                                      ! what was flushed since
   call r%read_allocatable('/series', series, error)
   print '(A,I0,A)', 'the reader sees ', size(series, 2), ' rows'
enddo
