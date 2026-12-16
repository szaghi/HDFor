!< HDFor tutorial, chapter 4: a run that is stopped before its end.
program t04_long_run
use hdfor, only : hdf5_error, hdf5_file
use penf, only : I4P, R8P
implicit none
type(hdf5_file)           :: file                   !< The file.
type(hdf5_error)          :: error                  !< The error.
real(R8P)                 :: temperature(40,20)     !< Temperature, K.
character(16)             :: group                  !< Path of a group.
character(5)              :: what                   !< What to do.
character(:), allocatable :: names(:)               !< What the file holds.
integer(I4P)              :: n                      !< Counter.

call get_command_argument(1, what)
if (what == 'look') then
   !region look
   call file%open('long.h5', error)
   if (error%failed()) error stop 'nothing to recover'
   call file%names('/', names)
   print '(I0,A)', size(names), ' steps, the last is '//trim(names(size(names)))
   call file%close
   !endregion look
   stop
endif
!region write
call file%create('long.h5')
do n = 1, 1000
   temperature = 300._R8P + n
   write(group, '(A,I4.4)') '/step_', n
   call file%write(trim(group)//'/temperature', temperature)
   if (mod(n, 10) == 0) call file%flush   ! from here on these steps are safe
   if (n == 47) error stop 'the time of the job is over'
enddo
call file%close
!endregion write
endprogram t04_long_run
!run -s t04 t04_long_run
!run t04_look t04_long_run look
