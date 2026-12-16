!< HDFor tool: one transfer above 2 GB, far into a file above 4 GB, for scripts/check_large.sh.
program hdfor_tool_large
!< HDFor tool: one transfer above 2 GB, far into a file above 4 GB, for scripts/check_large.sh.
use hdfor_error, only : hdf5_error
use hdfor_store, only : stream_store
use penf, only : I4P, I8P, R8P
implicit none
integer(I8P), parameter :: N = 312500000_I8P         !< Numbers, 2.5 GB.
integer(I8P), parameter :: POSITION = 5000000000_I8P !< Byte of the first one.
type(stream_store)      :: store    !< The file.
type(hdf5_error)        :: error    !< The error.
real(R8P), allocatable  :: x(:)     !< The numbers.
character(512)          :: filename !< Name of the file.
integer(I8P)            :: i        !< Counter.
integer(I4P)            :: stat     !< Status of the allocation.

call get_command_argument(1, filename)
allocate(x(N), stat=stat)
if (stat /= 0_I4P) error stop 'hdfor_tool_large: no memory'
do i = 1_I8P, N
   x(i) = real(i, R8P)
enddo
call store%create(trim(filename), error)
call store%write_R8P(POSITION, x, N, error)
call store%close(error)
x = 0._R8P
call store%open(trim(filename), error)
if (store%bytes() /= POSITION + 8_I8P * N) error stop 'hdfor_tool_large: wrong size'
call store%read_R8P(POSITION, x, N, error)
call store%close(error)
if (error%failed()) then
   print '(A)', trim(error%message)
   error stop 'hdfor_tool_large: failed'
endif
do i = 1_I8P, N
   if (x(i) /= real(i, R8P)) error stop 'hdfor_tool_large: a number differs'
enddo
print '(A)', 'hdfor_tool_large: ok (2.5 GB at byte 5000000000)'
endprogram hdfor_tool_large
