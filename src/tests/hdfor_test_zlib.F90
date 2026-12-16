!< HDFor test: zlib streams written and read back, damaged, too large.
program hdfor_test_zlib
!< HDFor test: zlib streams written and read back, damaged, too large.
use hdfor_zlib, only : zlib_compress, zlib_decompress
use penf, only : I1P, I4P, I8P
implicit none
integer(I4P), parameter           :: N = 100000     !< Bytes of the test.
integer(I1P), allocatable, target :: bytes(:)       !< Bytes to compress.
integer(I1P), allocatable, target :: packed(:)      !< A stream.
integer(I1P), allocatable, target :: back(:)        !< The bytes, decompressed.
integer(I4P)                      :: checks = 0     !< Checks done.
integer(I4P)                      :: failures = 0   !< Checks failed.
integer(I8P)                      :: seed           !< State of the sequence of bytes.
integer(I8P)                      :: m              !< Bytes of a stream.
integer(I8P)                      :: l              !< Bytes decompressed.
integer(I4P)                      :: i, k           !< Counters.
integer(I4P)                      :: caught         !< Damaged streams refused.
logical                           :: is_right       !< A stream is sound.
! with these lengths the stream fills zip-fortran's output buffer to the last byte before its end: the end went past it
integer(I4P), parameter           :: FULL(5) = [87028, 87029, 87030, 87031, 87032] !< Lengths.

allocate(bytes(N), packed(2*N), back(N))
seed = 20261215_I8P
do i = 1, N
   seed = mod(seed * 48271_I8P, 2147483647_I8P)
   bytes(i) = int(mod(seed / 65536_I8P, 64_I8P), I1P)
enddo
do i = 1, size(FULL)
   call round_trip(FULL(i), 1, 'a stream that fills the buffer')
enddo
do k = 1, 9
   call round_trip(N, k, 'every level')
   do i = 0, 40
      call round_trip(i, k, 'a few bytes')
   enddo
enddo
bytes = 0_I1P
do k = 1, 9
   call round_trip(N, k, 'zeros')
enddo
call zlib_compress(bytes(1:100), 6, packed(1:8), m)
call check(m == 0_I8P, 'no room for the stream')
call zlib_compress(bytes(1:100), 6, packed(1:3), m)
call check(m == 0_I8P, 'no room even for its head')
do i = 1, 1000
   bytes(i) = int(mod(i, 100), I1P)
enddo
call zlib_compress(bytes(1:1000), 6, packed, m)
call zlib_decompress(packed(1:m), back(1:999), l, is_right)
call check(.not.is_right, 'more bytes than expected')
call zlib_decompress(packed(1:5), back, l, is_right)
call check(.not.is_right, 'a stream of 5 bytes')
caught = 0
do i = 1, int(m, I4P)
   packed(i) = ieor(packed(i), 4_I1P)
   call zlib_decompress(packed(1:m), back, l, is_right)
   if (.not.is_right) caught = caught + 1
   packed(i) = ieor(packed(i), 4_I1P)
enddo
call check(caught == int(m, I4P), 'a bit changed in each byte of a stream')
if (failures > 0) error stop 'hdfor_test_zlib: failed'
print '(A,I0,A)', 'hdfor_test_zlib: ok (', checks, ' checks)'
contains
   subroutine check(passed, what)
   !< Count a check, and tell which one failed.
   logical,      intent(in) :: passed !< The check holds.
   character(*), intent(in) :: what   !< What is checked.

   checks = checks + 1
   if (passed) return
   failures = failures + 1
   print '(A)', 'failed: '//what
   endsubroutine check

   subroutine round_trip(length, level, what)
   !< Compress the first bytes and decompress them.
   integer(I4P), intent(in) :: length !< How many.
   integer(I4P), intent(in) :: level  !< Level of compression.
   character(*), intent(in) :: what   !< What is checked.
   logical                  :: is_same !< They came back.

   call zlib_compress(bytes(1:length), level, packed, m)
   back = -1_I1P
   l = -1_I8P
   if (m > 0_I8P) call zlib_decompress(packed(1:m), back, l, is_right)
   is_same = m > 0_I8P .and. is_right .and. l == length
   if (is_same) is_same = all(back(1:length) == bytes(1:length))
   call check(is_same, what)
   endsubroutine round_trip
endprogram hdfor_test_zlib
