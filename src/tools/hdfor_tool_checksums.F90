!< HDFor tool: compute again the checksums that scripts/walk.py --blocks lists.
program hdfor_tool_checksums
!< HDFor tool: compute again the checksums that scripts/walk.py --blocks lists.
!<
!< Usage: python3 scripts/walk.py --blocks FILE | hdfor_tool_checksums FILE
use hdfor_checksum, only : lookup3
use hdfor_error, only : hdf5_error
use hdfor_store, only : stream_store
use penf, only : I1P, I4P, I8P
implicit none
type(stream_store)        :: store    !< The file.
type(hdf5_error)          :: error    !< The error.
integer(I1P), allocatable :: bytes(:) !< A block.
character(512)            :: filename !< Name of the file.
integer(I8P)              :: address  !< Address of a block.
integer(I8P)              :: n        !< Its bytes.
integer(I8P)              :: hole     !< Where its checksum counts as zero, or -1.
integer(I8P)              :: stored   !< Its checksum.
integer(I4P)              :: blocks   !< Blocks read.
integer(I4P)              :: wrong    !< Checksums that differ.
integer(I4P)              :: iostat   !< Status of the read.

call get_command_argument(1, filename)
call store%open(trim(filename), error)
blocks = 0_I4P
wrong = 0_I4P
do
   read(*, *, iostat=iostat) address, n, hole, stored
   if (iostat /= 0_I4P) exit
   allocate(bytes(n))
   call store%read_I1P(address, bytes, n, error)
   if (hole >= 0_I8P) bytes(hole+1:hole+4) = 0_I1P
   blocks = blocks + 1_I4P
   if (lookup3(bytes, n) /= stored) wrong = wrong + 1_I4P
   deallocate(bytes)
enddo
call store%close(error)
print '(2(I0,A))', blocks, ' checksums, ', wrong, ' differ'
if (error%failed() .or. wrong > 0_I4P .or. blocks == 0_I4P) error stop 1
endprogram hdfor_tool_checksums
