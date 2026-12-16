!< HDFor, the checksums of HDF5 files.
module hdfor_checksum
!< HDFor, the checksums of HDF5 files.
!<
!< Unsigned 32-bit arithmetic is done in 64-bit integers, masked: Fortran has no unsigned integers, and the overflow of
!< signed ones is not defined.
use penf, only : I1P, I4P, I8P
implicit none
private
public :: adler32
public :: fletcher32
public :: lookup3

integer(I8P), parameter :: MASK32 = 4294967295_I8P !< 2^32 - 1.
integer(I8P), parameter :: MASK8  = 255_I8P        !< 2^8 - 1.
contains
   pure function lookup3(bytes, n) result(hash)
   !< Return Bob Jenkins' lookup3 hash (`hashlittle`, initial value 0): the checksum of the metadata, the hash of the names.
   integer(I8P), intent(in) :: n        !< Number of bytes.
   integer(I1P), intent(in) :: bytes(n) !< The bytes.
   integer(I8P)             :: hash     !< The hash, 0 to 2^32 - 1.
   integer(I8P)             :: a, b, c  !< The state.
   integer(I8P)             :: i        !< Bytes done.
   integer(I8P)             :: left     !< Bytes left.
   integer(I1P)             :: tail(12) !< Last bytes, padded with zeros.

   a = iand(3735928559_I8P + n, MASK32)
   b = a
   c = a
   i = 0_I8P
   left = n
   do while (left > 12_I8P)
      a = iand(a + word(bytes(i+1:i+4)), MASK32)
      b = iand(b + word(bytes(i+5:i+8)), MASK32)
      c = iand(c + word(bytes(i+9:i+12)), MASK32)
      a = ieor(iand(a - c, MASK32), rot(c,  4_I4P)) ; c = iand(c + b, MASK32)
      b = ieor(iand(b - a, MASK32), rot(a,  6_I4P)) ; a = iand(a + c, MASK32)
      c = ieor(iand(c - b, MASK32), rot(b,  8_I4P)) ; b = iand(b + a, MASK32)
      a = ieor(iand(a - c, MASK32), rot(c, 16_I4P)) ; c = iand(c + b, MASK32)
      b = ieor(iand(b - a, MASK32), rot(a, 19_I4P)) ; a = iand(a + c, MASK32)
      c = ieor(iand(c - b, MASK32), rot(b,  4_I4P)) ; b = iand(b + a, MASK32)
      i = i + 12_I8P
      left = left - 12_I8P
   enddo
   if (left > 0_I8P) then
      tail = 0_I1P
      tail(1:left) = bytes(i+1:i+left)
      a = iand(a + word(tail(1:4)), MASK32)
      b = iand(b + word(tail(5:8)), MASK32)
      c = iand(c + word(tail(9:12)), MASK32)
      c = iand(ieor(c, b) - rot(b, 14_I4P), MASK32)
      a = iand(ieor(a, c) - rot(c, 11_I4P), MASK32)
      b = iand(ieor(b, a) - rot(a, 25_I4P), MASK32)
      c = iand(ieor(c, b) - rot(b, 16_I4P), MASK32)
      a = iand(ieor(a, c) - rot(c,  4_I4P), MASK32)
      b = iand(ieor(b, a) - rot(a, 14_I4P), MASK32)
      c = iand(ieor(c, b) - rot(b, 24_I4P), MASK32)
   endif
   hash = c
   endfunction lookup3

   pure function fletcher32(bytes, n) result(checksum)
   !< Return the Fletcher-32 checksum as HDF5's filter computes it: over pairs of bytes, the first one the higher.
   integer(I8P), intent(in) :: n          !< Number of bytes.
   integer(I1P), intent(in) :: bytes(n)   !< The bytes.
   integer(I8P)             :: checksum   !< The checksum, 0 to 2^32 - 1.
   integer(I8P)             :: sum1, sum2 !< The two sums.
   integer(I8P)             :: i          !< Counter.

   sum1 = 0_I8P
   sum2 = 0_I8P
   do i = 1_I8P, n - 1_I8P, 2_I8P
      sum1 = sum1 + iand(int(bytes(i), I8P), MASK8) * 256_I8P + iand(int(bytes(i+1), I8P), MASK8)
      sum2 = sum2 + sum1
      ! the sums are folded as the library folds them: after 360 pairs, counted from the start
      if (mod(i + 1_I8P, 720_I8P) == 0_I8P) then
         call fold(sum1)
         call fold(sum2)
      endif
   enddo
   if (mod(n - mod(n, 2_I8P), 720_I8P) /= 0_I8P) then
      call fold(sum1)
      call fold(sum2)
   endif
   if (mod(n, 2_I8P) == 1_I8P) then
      sum1 = sum1 + iand(int(bytes(n), I8P), MASK8) * 256_I8P
      sum2 = sum2 + sum1
      call fold(sum1)
      call fold(sum2)
   endif
   call fold(sum1)
   call fold(sum2)
   checksum = ior(ishft(sum2, 16), sum1)
   contains
      pure subroutine fold(s)
      !< Bring a sum back towards 16 bits.
      integer(I8P), intent(inout) :: s !< The sum.

      s = iand(s, 65535_I8P) + ishft(s, -16)
      endsubroutine fold
   endfunction fletcher32

   pure function adler32(bytes, n) result(checksum)
   !< Return the Adler-32 checksum, that of zlib streams (RFC 1950).
   integer(I8P), intent(in) :: n              !< Number of bytes.
   integer(I1P), intent(in) :: bytes(n)       !< The bytes.
   integer(I8P)             :: checksum       !< The checksum, 0 to 2^32 - 1.
   integer(I8P), parameter  :: BASE = 65521_I8P !< Largest prime below 2^16.
   integer(I8P), parameter  :: BLOCK = 65536_I8P !< Bytes between two reductions: 64-bit sums cannot overflow.
   integer(I8P)             :: a, b           !< The two sums.
   integer(I8P)             :: i, j           !< Counters.

   a = 1_I8P
   b = 0_I8P
   do i = 1_I8P, n, BLOCK
      do j = i, min(n, i + BLOCK - 1_I8P)
         a = a + iand(int(bytes(j), I8P), MASK8)
         b = b + a
      enddo
      a = mod(a, BASE)
      b = mod(b, BASE)
   enddo
   checksum = ior(ishft(b, 16), a)
   endfunction adler32

   pure function word(b)
   !< Return the little-endian unsigned value of 4 bytes.
   integer(I1P), intent(in) :: b(4) !< The bytes.
   integer(I8P)             :: word !< The value.

   word = iand(int(b(1), I8P), MASK8) + 256_I8P * (iand(int(b(2), I8P), MASK8) + 256_I8P * (iand(int(b(3), I8P), MASK8) &
        + 256_I8P * iand(int(b(4), I8P), MASK8)))
   endfunction word

   pure function rot(x, k)
   !< Return 32 bits rotated to the left.
   integer(I8P), intent(in) :: x   !< The bits.
   integer(I4P), intent(in) :: k   !< Places.
   integer(I8P)             :: rot !< The rotated bits.

   rot = iand(ior(ishft(x, k), ishft(x, k - 32_I4P)), MASK32)
   endfunction rot
endmodule hdfor_checksum
