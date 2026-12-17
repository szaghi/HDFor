!< HDFor tool: a program that changes a file and is killed while it does (scripts/check_killed_change.sh).
program hdfor_tool_change_killed
!< HDFor tool: a program that changes a file and is killed while it does (scripts/check_killed_change.sh).
!<
!< Usage: hdfor_tool_change_killed FILE
!<
!< It opens FILE to change it and, step after step, adds the dataset /steps/sNNNNN (the number of the step), replaces the
!< attribute last_step of the root with it, appends it to /steps/series (a dataset that grows, made at the first step) and
!< flushes; then it prints the step. Killed at any moment, the file must read as it was after the last step printed, or one
!< step later: never less, never a half step.
use hdfor
use, intrinsic :: iso_fortran_env, only : output_unit
use penf, only : I4P, I8P
implicit none
character(512)     :: filename !< The file.
type(hdf5_file)    :: f        !< The file.
type(hdf5_dataset) :: d        !< The series.
type(hdf5_error)   :: error    !< The error.
character(16)      :: name     !< Name of a dataset.
integer(I4P)       :: step     !< The step.

call get_command_argument(1, filename)
call f%open(trim(filename), error, action='readwrite')
if (error%failed()) error stop 'hdfor_tool_change_killed: '//trim(error%message)
do step = 1_I4P, 100000_I4P
   write(name, '(A,I5.5)') '/steps/s', step
   call f%write(trim(name), step, error)
   if (step == 1_I4P) then
      call f%declare('/steps/series', 0_I4P, [0_I8P], error, max_dims=[HDF5_UNLIMITED])
   else
      call f%delete('/', error, attribute='last_step')
   endif
   call f%write('/', step, error, attribute='last_step')
   d = f%dataset('/steps/series', error)
   call f%append(d, step, error)
   call f%flush(error)
   if (error%failed()) error stop 'hdfor_tool_change_killed: '//trim(error%message)
   print '(I0)', step
   flush(output_unit)
enddo
endprogram hdfor_tool_change_killed
