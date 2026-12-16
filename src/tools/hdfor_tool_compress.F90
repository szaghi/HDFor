!< HDFor tool: a smooth field compressed, for scripts/check_compression.py.
program hdfor_tool_compress
!< HDFor tool: a smooth field compressed, for scripts/check_compression.py.
!<
!< Usage: hdfor_tool_compress FILE
!<
!< It writes 16 MB of reals as /none, /level1, /level6 and /level9, reads them back, and prints for each the speeds, MB of data a
!< second.
use hdfor, only : hdf5_file
use penf, only : I4P, I8P, R8P
implicit none
integer(I4P), parameter :: LEVELS(4) = [0, 1, 6, 9] !< Levels of compression.
type(hdf5_file)         :: f            !< The file.
real(R8P), allocatable  :: x(:,:,:)     !< The field.
real(R8P), allocatable  :: y(:,:,:)     !< The same, read back.
character(512)          :: filename     !< Name of the file.
real(R8P)               :: t(4,2)       !< Times, seconds.
integer(I4P)            :: i, j, k, l   !< Counters.

call get_command_argument(1, filename)
allocate(x(128,128,128), y(128,128,128))
do k = 1, 128
   do j = 1, 128
      do i = 1, 128
         x(i,j,k) = sin(i * 0.02_R8P) * cos(j * 0.03_R8P) + exp(-k * 0.01_R8P)
      enddo
   enddo
enddo
call f%create(trim(filename))
do l = 1, size(LEVELS)
   t(l,1) = clock()
   call f%write(name_of(l), x, compression=LEVELS(l))
   t(l,1) = clock() - t(l,1)
enddo
call f%close
call f%open(trim(filename))
do l = 1, size(LEVELS)
   t(l,2) = clock()
   call f%read(name_of(l), y)
   t(l,2) = clock() - t(l,2)
   if (any(x /= y)) error stop 'hdfor_tool_compress: a number differs'
enddo
call f%close
do l = 1, size(LEVELS)
   print '(A,2F9.1)', name_of(l), size(x) * 8.e-6_R8P / t(l,:)
enddo
contains
   function name_of(l) result(name)
   !< Return the name of a dataset.
   integer(I4P), intent(in) :: l    !< Its level, by number.
   character(6)             :: name !< Its name.

   name = 'none'
   if (LEVELS(l) > 0) write(name, '(A,I1)') 'level', LEVELS(l)
   endfunction name_of

   function clock() result(t)
   !< Return the time, seconds.
   real(R8P)    :: t           !< The time.
   integer(I8P) :: count, rate !< Clock.

   call system_clock(count, rate)
   t = real(count, R8P) / real(rate, R8P)
   endfunction clock
endprogram hdfor_tool_compress
