!< HDFor tool: a program that writes a file and waits to be killed, for scripts/check_killed.sh.
program hdfor_tool_killed
!< HDFor tool: a program that writes a file and waits to be killed, for scripts/check_killed.sh.
!<
!< Usage: hdfor_tool_killed FILE [flush]
!<
!< It writes /before/d01 to d20; with `flush` it calls it; then /after/d01 to d20. It says `ready` and waits for a line that never
!< comes.
use, intrinsic :: iso_fortran_env, only : output_unit
use hdfor, only : hdf5_file
use penf, only : I4P, R8P
implicit none
type(hdf5_file) :: f        !< The file.
character(512)  :: argument !< An argument.
real(R8P)       :: x(10000) !< Data.
character(11)   :: path     !< Path of a dataset.
integer(I4P)    :: i        !< Counter.
integer(I4P)    :: iostat   !< Status of the wait.

call get_command_argument(1, argument)
call f%create(trim(argument))
do i = 1, 20
   x = real(i, R8P)
   write(path, '(A,I2.2)') 'before/d', i
   call f%write(path, x)
enddo
call get_command_argument(2, argument)
if (argument == 'flush') call f%flush
do i = 1, 20
   x = real(i, R8P)
   write(path, '(A,I2.2)') 'after/d', i
   call f%write(path, x)
enddo
print '(A)', 'ready'
flush(output_unit)
read(*, '(A)', iostat=iostat) argument
endprogram hdfor_tool_killed
