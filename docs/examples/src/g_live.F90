!< HDFor guide, A file while it is written: a file read by its writer as it grows, a reader that follows a writer (SWMR).
program g_live
use hdfor, only : hdf5_dataset, hdf5_error, hdf5_file, HDF5_UNLIMITED
use penf, only : I4P, I8P, R8P
implicit none
type(hdf5_file)           :: f, w, r       !< The files: written and read, a writer, a reader.
type(hdf5_dataset)        :: d             !< A dataset that grows.
type(hdf5_error)          :: error         !< The error.
integer(I8P)              :: cells(100)    !< Cells of each step.
integer(I8P), allocatable :: counts(:)     !< The counts so far.
real(R8P)                 :: row(10)       !< A row of the series.
real(R8P), allocatable    :: series(:,:)   !< The series, as the reader sees it.
integer(I4P), parameter   :: STEPS = 3     !< Steps of the series.
integer(I4P)              :: step          !< Counter.

cells = [(1000_I8P + 10_I8P * step, step=1, 100)]
!region read-while
call f%create('counts.h5', error)
call f%declare('/counts', 0_I8P, [0_I8P], error, max_dims=[HDF5_UNLIMITED])
d = f%dataset('/counts', error)
do step = 1, 100
   call f%append(d, cells(step), error)
   call f%read_allocatable('/counts', counts, error)   ! the counts of the steps so far
enddo
!endregion read-while
print '(A,I0,A,I0)', 'read while written: ', size(counts), ' steps, the last ', counts(size(counts))
call f%close(error)

row = 0._R8P
!region swmr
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
!endregion swmr
call w%close(error)
call r%close(error)
if (error%failed()) error stop error%message
endprogram g_live
!run g_live g_live
