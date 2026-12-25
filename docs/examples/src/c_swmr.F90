!< HDFor cookbook: watch a run while it writes its file (single writer, many readers).
program c_swmr
use hdfor, only : hdf5_dataset, hdf5_error, hdf5_file, HDF5_UNLIMITED
use penf, only : I4P, I8P, R8P
implicit none
type(hdf5_file)           :: writer, reader       !< The file, as the run writes it and as a monitor reads it.
type(hdf5_dataset)        :: d                    !< The series.
type(hdf5_error)          :: error                !< The error.
real(R8P), allocatable    :: residual(:)          !< The series, as the monitor reads it.
integer(I4P)              :: step                 !< Counter.

!region writer
call writer%create('run.h5', error, swmr=.true.)    ! readers may follow this file while it grows
call writer%declare('/residual', 0._R8P, [0_I8P], error, max_dims=[HDF5_UNLIMITED])
d = writer%dataset('/residual')
call writer%flush(error)                            ! the first state readers can open
!endregion writer
!region reader-open
call reader%open('run.h5', error)                   ! the monitor: another program, as a rule
!endregion reader-open
do step = 1, 6
   call writer%append(d, [10._R8P ** (-step)], error)
   if (mod(step, 2) == 0) then
      call writer%flush(error)                       ! the monitor sees the steps up to here
      !region reader-poll
      call reader%refresh(error)                     ! what was flushed since the last look
      call reader%read_allocatable('/residual', residual, error)
      if (.not.error%failed()) print '(A,I0,A,ES8.1)', 'the monitor sees ', size(residual), &
                                                      ' steps, the last residual ', residual(size(residual))
      !endregion reader-poll
   endif
enddo
call writer%close(error)
call reader%close
endprogram c_swmr
!run swmr c_swmr
