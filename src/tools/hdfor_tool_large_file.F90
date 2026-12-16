!< HDFor tool: a file with a dataset above 4 GB, for scripts/check_large.sh.
program hdfor_tool_large_file
!< HDFor tool: a file with a dataset above 4 GB, for scripts/check_large.sh.
use hdfor, only : hdf5_file
use penf, only : I4P, I8P, R8P
implicit none
integer(I8P), parameter :: N = 550000000_I8P !< Numbers, 4.4 GB.
type(hdf5_file)         :: f        !< The file.
real(R8P), allocatable  :: x(:)     !< The numbers.
real(R8P)               :: after    !< A number.
character(512)          :: filename !< Name of the file.
integer(I8P)            :: i        !< Counter.
integer(I4P)            :: stat     !< Status of the allocation.

call get_command_argument(1, filename)
allocate(x(N), stat=stat)
if (stat /= 0_I4P) error stop 'hdfor_tool_large_file: no memory'
do i = 1_I8P, N
   x(i) = real(i, R8P)
enddo
call f%create(trim(filename))
call f%write('/large', x)
call f%write('/after', 0.5_R8P)
call f%close
x = 0._R8P
call f%open(trim(filename))
call f%read('/large', x)
call f%read('/after', after)
call f%close
do i = 1_I8P, N
   if (x(i) /= real(i, R8P)) error stop 'hdfor_tool_large_file: a number differs'
enddo
if (after /= 0.5_R8P) error stop 'hdfor_tool_large_file: the number after differs'
print '(A)', 'hdfor_tool_large_file: ok (a dataset of 4.4 GB)'
endprogram hdfor_tool_large_file
