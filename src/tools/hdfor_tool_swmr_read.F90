!< HDFor tool: a file read while another program writes it (szaghi/HDFor#4 6.2), for scripts/check_swmr.sh.
!<
!< Usage: hdfor_tool_swmr_read FILE POLLS [PAUSE]
!<
!< Opens FILE (as soon as it is there) and polls it POLLS times: `refresh`, then the series read whole, each row checked
!< (step * 1000 + j). A read that meets a state being written (a checksum that does not match, a block past the end it knows)
!< is refreshed and read again, up to 100 times, as HDF5's SWMR reader retries its reads; a poll whose reads all fail, or a
!< row not as written, is a bad poll. Prints the polls, the bad ones, the reads again, the
!< rows seen and the distinct sizes. PAUSE milliseconds (0 by default) pass between the polls.
program hdfor_tool_swmr_read
use hdfor
use penf, only : I4P, I8P
implicit none
type(hdf5_file)           :: f        !< The file.
type(hdf5_error)          :: error    !< The error.
integer(I4P), allocatable :: x(:,:)   !< The series read.
character(4096)           :: filename !< The file.
character(32)             :: argument !< The polls.
integer(I4P)              :: polls, poll, bad, again, k, try, seen, sizes, last !< Counters.
logical                   :: is_right !< A poll read right.
integer(I8P)              :: pause, t0, t, rate !< Milliseconds between polls; clock.

call get_command_argument(1, filename)
call get_command_argument(2, argument)
read(argument, *) polls
pause = 0_I8P
call get_command_argument(3, argument)
if (len_trim(argument) > 0) read(argument, *) pause
do
   call f%open(trim(filename), error)
   if (.not.error%failed()) then
      if (f%has('/series')) exit
      call f%close
   endif
enddo
bad = 0
again = 0
seen = 0
sizes = 0
last = -1
do poll = 1_I4P, polls
   is_right = .false.
   do try = 1_I4P, 100_I4P
      call f%refresh(error)
      if (.not.error%failed()) call f%read_allocatable('/series', x, error)
      if (.not.error%failed()) exit
      again = again + 1_I4P ! a state being written: refreshed, read again
   enddo
   if (.not.error%failed() .and. allocated(x)) then
      is_right = .true.
      do k = 1_I4P, size(x, 2)
         if (any(x(:,k) /= [(k * 1000_I4P + try, try=1_I4P, 10_I4P)])) is_right = .false.
      enddo
      seen = max(seen, size(x, 2))
      if (size(x, 2) /= last) sizes = sizes + 1_I4P
      last = size(x, 2)
   endif
   if (.not.is_right) then
      bad = bad + 1_I4P
      print '(A,I0,A)', 'poll ', poll, ': '//trim(error%message)
   endif
   call system_clock(t0, rate)
   do
      call system_clock(t)
      if ((t - t0) * 1000_I8P >= pause * rate) exit
   enddo
enddo
call f%close
print '(5(A,I0))', 'hdfor swmr reader: ', polls, ' polls, ', bad, ' bad, ', again, ' read again, rows seen up to ', seen, &
      ', distinct sizes ', sizes
if (bad > 0_I4P) stop 1
endprogram hdfor_tool_swmr_read
