!< HDFor tool: a file written while others read it (szaghi/HDFor#4 6.2), for scripts/check_swmr.sh.
!<
!< Usage: hdfor_tool_swmr_write FILE STEPS [PAUSE]
!<
!< Creates FILE with `swmr=.true.` and a series of rows of 10 integers that grows: at each step one row (step * 1000 + j) is
!< appended, an attribute `steps` written again, and the file flushed; it prints `step N` after each flush, `done` at the end.
!< PAUSE milliseconds (0 by default) pass between the steps, so that readers see the series grow.
program hdfor_tool_swmr_write
use hdfor
use penf, only : I4P, I8P
implicit none
type(hdf5_file)    :: f        !< The file.
type(hdf5_error)   :: error    !< The error.
type(hdf5_dataset) :: d        !< The series.
character(4096)    :: filename !< The file.
character(32)      :: argument !< The steps.
integer(I4P)       :: steps, step, j !< Steps, counters.
integer(I8P)       :: pause, t0, t, rate !< Milliseconds between steps; clock.

call get_command_argument(1, filename)
call get_command_argument(2, argument)
read(argument, *) steps
pause = 0_I8P
call get_command_argument(3, argument)
if (len_trim(argument) > 0) read(argument, *) pause
call f%create(trim(filename), error, swmr=.true.)
call f%declare('/series', 0_I4P, [10_I8P, 0_I8P], error, max_dims=[10_I8P, HDF5_UNLIMITED])
call f%write('/series', 0_I4P, error, attribute='steps')
call f%flush(error)
if (error%failed()) then
   print '(A)', 'error '//trim(error%message)
   stop 1
endif
d = f%dataset('/series', error)
do step = 1_I4P, steps
   call f%append(d, [(step * 1000_I4P + j, j=1_I4P, 10_I4P)], error)
   call f%delete('/series', error, attribute='steps')
   call f%write('/series', step, error, attribute='steps')
   call f%flush(error)
   if (error%failed()) then
      print '(A)', 'error '//trim(error%message)
      stop 1
   endif
   print '(A,I0)', 'step ', step
   flush(6)
   call system_clock(t0, rate)
   do
      call system_clock(t)
      if ((t - t0) * 1000_I8P >= pause * rate) exit
   enddo
enddo
call f%close(error)
print '(A)', 'done'
endprogram hdfor_tool_swmr_write
