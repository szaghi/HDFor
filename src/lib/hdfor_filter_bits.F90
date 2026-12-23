!< HDFor, the filters that keep the bits that matter: n-bit (5) and scale-offset (6).
module hdfor_filter_bits
!< HDFor, the filters that keep the bits that matter: n-bit (5) and scale-offset (6), as the HDF5 library writes them.
!<
!< Both pack bits most significant first, element after element, with no padding between them. n-bit keeps the bits of the
!< precision of an atomic datatype (from its bit offset); its parameters: their count, a flag for nothing done, the elements of
!< a chunk, the class (1, atomic), the size, the byte order (0 little), the precision and the offset. Scale-offset keeps, of each
!< element less the least of its chunk, as many bits as the greatest needs (`minbits`); a chunk opens with 21 bytes: `minbits`
!< (4, little-endian), the bytes of the least (1, 8 by the library), the least (little-endian). Its parameters: the scale type
!< (0 reals by decimal digits, 2 integers), the scale factor, the elements of a chunk, the class (0 integer, 1 real), the size,
!< the sign, the byte order, whether a fill value is defined, and the fill value (from the ninth, 4 bytes each, little-endian).
!< With a fill value defined, the element whose kept bits are all 1 is the fill value. Reals: the integer kept divided by 10 to
!< the scale factor, plus the least.
use penf, only : I1P, I4P, I8P, R4P, R8P
implicit none
private
public :: nbit_decode
public :: nbit_encode
public :: scaleoffset_decode
public :: scaleoffset_encode
contains
   pure subroutine take_bits(stream, at, bits, v, is_right)
   !< Take `bits` bits from a stream, most significant first, from bit `at` (counted from 0); return them as an integer.
   integer(I1P), intent(in)    :: stream(:) !< The stream.
   integer(I8P), intent(inout) :: at        !< Next bit.
   integer(I8P), intent(in)    :: bits      !< Bits to take, 0 to 64.
   integer(I8P), intent(out)   :: v         !< Them.
   logical,      intent(inout) :: is_right  !< The stream holds them.
   integer(I8P)                :: byte      !< Byte of the stream.
   integer(I8P)                :: left      !< Bits of it not taken yet.
   integer(I8P)                :: n         !< Bits taken from it.
   integer(I8P)                :: still     !< Bits still to take.

   v = 0_I8P
   if (at + bits > 8_I8P * size(stream, kind=I8P)) then
      is_right = .false.
      return
   endif
   still = bits
   do while (still > 0_I8P)
      byte = iand(int(stream(at / 8_I8P + 1_I8P), I8P), 255_I8P)
      left = 8_I8P - mod(at, 8_I8P)
      n = min(left, still)
      v = ior(ishft(v, n), iand(ishft(byte, -(left - n)), ishft(1_I8P, n) - 1_I8P))
      at = at + n
      still = still - n
   enddo
   endsubroutine take_bits

   pure subroutine put_bits(stream, at, bits, v)
   !< Put the low `bits` bits of an integer into a stream, most significant first, from bit `at`; the stream starts as zeros.
   integer(I1P), intent(inout) :: stream(:) !< The stream.
   integer(I8P), intent(inout) :: at        !< Next bit.
   integer(I8P), intent(in)    :: bits      !< Bits to put, 0 to 64.
   integer(I8P), intent(in)    :: v         !< Their value.
   integer(I8P)                :: left      !< Bits of the byte still free.
   integer(I8P)                :: n         !< Bits put into it.
   integer(I8P)                :: still     !< Bits still to put.
   integer(I8P)                :: piece     !< Bits put, as an integer.
   integer(I8P)                :: k         !< Byte of the stream.

   still = bits
   do while (still > 0_I8P)
      k = at / 8_I8P + 1_I8P
      left = 8_I8P - mod(at, 8_I8P)
      n = min(left, still)
      piece = iand(ishft(v, -(still - n)), ishft(1_I8P, n) - 1_I8P)
      stream(k) = int(ior(iand(int(stream(k), I8P), 255_I8P), ishft(piece, left - n)) - &
                      merge(256_I8P, 0_I8P, ior(iand(int(stream(k), I8P), 255_I8P), ishft(piece, left - n)) > 127_I8P), I1P)
      at = at + n
      still = still - n
   enddo
   endsubroutine put_bits

   pure function get_element(bytes, i, width, is_big) result(v)
   !< Return element i (from 1) of an array of bytes, `width` bytes each, as an integer of its bits.
   integer(I1P), intent(in) :: bytes(:) !< The bytes.
   integer(I8P), intent(in) :: i        !< The element.
   integer(I8P), intent(in) :: width    !< Bytes of an element.
   logical,      intent(in) :: is_big   !< The higher byte first.
   integer(I8P)             :: v        !< Its bits.
   integer(I8P)             :: k        !< Counter.

   v = 0_I8P
   do k = 0_I8P, width - 1_I8P
      if (is_big) then
         v = ior(v, ishft(iand(int(bytes((i-1_I8P)*width+width-k), I8P), 255_I8P), 8_I4P * int(k, I4P)))
      else
         v = ior(v, ishft(iand(int(bytes((i-1_I8P)*width+1_I8P+k), I8P), 255_I8P), 8_I4P * int(k, I4P)))
      endif
   enddo
   endfunction get_element

   pure subroutine set_element(bytes, i, width, is_big, v)
   !< Set element i (from 1) of an array of bytes, `width` bytes each, to the bits of an integer.
   integer(I1P), intent(inout) :: bytes(:) !< The bytes.
   integer(I8P), intent(in)    :: i        !< The element.
   integer(I8P), intent(in)    :: width    !< Bytes of an element.
   logical,      intent(in)    :: is_big   !< The higher byte first.
   integer(I8P), intent(in)    :: v        !< Its bits.
   integer(I8P)                :: k        !< Counter.
   integer(I8P)                :: b        !< A byte.

   do k = 0_I8P, width - 1_I8P
      b = ibits(v, 8_I4P * int(k, I4P), 8_I4P)
      if (b > 127_I8P) b = b - 256_I8P
      if (is_big) then
         bytes((i-1_I8P)*width+width-k) = int(b, I1P)
      else
         bytes((i-1_I8P)*width+1_I8P+k) = int(b, I1P)
      endif
   enddo
   endsubroutine set_element

   pure function low_bits(n) result(mask)
   !< Return an integer whose n low bits are 1 (all 64 for n = 64).
   integer(I8P), intent(in) :: n    !< Bits.
   integer(I8P)             :: mask !< The mask.

   if (n >= 64_I8P) then
      mask = -1_I8P
   else
      mask = ishft(1_I8P, n) - 1_I8P
   endif
   endfunction low_bits

   pure subroutine nbit_decode(params, n_params, input, most, output, m, is_right)
   !< Undo n-bit for a chunk: is_right false if the parameters are not those of an atomic datatype, or the stream is short.
   integer(I8P),              intent(in)  :: params(:) !< The parameters of the filter.
   integer(I4P),              intent(in)  :: n_params  !< How many.
   integer(I1P),              intent(in)  :: input(:)  !< The chunk, packed.
   integer(I8P),              intent(in)  :: most      !< Most bytes of the chunk: no more is made of what the file says.
   integer(I1P), allocatable, intent(out) :: output(:) !< The chunk.
   integer(I8P),              intent(out) :: m         !< Its bytes.
   logical,                   intent(out) :: is_right  !< The chunk was right.
   integer(I8P)                           :: elements  !< Elements of the chunk.
   integer(I8P)                           :: width     !< Bytes of an element.
   integer(I8P)                           :: precision !< Bits kept.
   integer(I8P)                           :: offset    !< Where they start.
   integer(I8P)                           :: at        !< Next bit of the stream.
   integer(I8P)                           :: v         !< Bits of an element.
   integer(I8P)                           :: i         !< Counter.

   is_right = n_params >= 8_I4P
   if (.not.is_right) return
   if (params(2) /= 0_I8P) then ! nothing was done to the chunk (the datatype has no bit to spare)
      m = size(input, kind=I8P)
      output = input
      return
   endif
   elements = params(3)
   width = params(5)
   precision = params(7)
   offset = params(8)
   is_right = params(4) == 1_I8P .and. any(width == [1_I8P, 2_I8P, 4_I8P, 8_I8P]) .and. params(6) <= 1_I8P .and. &
              precision >= 1_I8P .and. offset >= 0_I8P .and. precision + offset <= 8_I8P * width .and. elements >= 0_I8P .and. &
              elements <= most / width
   if (.not.is_right) return
   m = elements * width
   allocate(output(m))
   output = 0_I1P
   at = 0_I8P
   do i = 1_I8P, elements
      call take_bits(input, at, precision, v, is_right)
      if (.not.is_right) return
      call set_element(output, i, width, params(6) == 1_I8P, ishft(v, offset))
   enddo
   endsubroutine nbit_decode

   pure subroutine nbit_encode(width, is_big, precision, offset, input, output, m)
   !< Do n-bit for a chunk of an atomic datatype: keep the `precision` bits from `offset` of each element.
   integer(I8P),              intent(in)  :: width     !< Bytes of an element.
   logical,                   intent(in)  :: is_big    !< The higher byte first.
   integer(I8P),              intent(in)  :: precision !< Bits kept.
   integer(I8P),              intent(in)  :: offset    !< Where they start.
   integer(I1P),              intent(in)  :: input(:)  !< The chunk.
   integer(I1P), allocatable, intent(out) :: output(:) !< The chunk, packed.
   integer(I8P),              intent(out) :: m         !< Its bytes.
   integer(I8P)                           :: at        !< Next bit of the stream.
   integer(I8P)                           :: i         !< Counter.

   allocate(output((size(input, kind=I8P) / width * precision + 7_I8P) / 8_I8P + 1_I8P))
   output = 0_I1P
   at = 0_I8P
   do i = 1_I8P, size(input, kind=I8P) / width
      call put_bits(output, at, precision, iand(ishft(get_element(input, i, width, is_big), -offset), low_bits(precision)))
   enddo
   m = (at + 7_I8P) / 8_I8P
   endsubroutine nbit_encode

   pure subroutine scaleoffset_decode(params, n_params, input, most, output, m, is_right)
   !< Undo scale-offset for a chunk: is_right false if the parameters are not those the library writes, or the chunk is short.
   integer(I8P),              intent(in)  :: params(:) !< The parameters of the filter.
   integer(I4P),              intent(in)  :: n_params  !< How many.
   integer(I1P),              intent(in)  :: input(:)  !< The chunk, packed.
   integer(I8P),              intent(in)  :: most      !< Most bytes of the chunk: no more is made of what the file says.
   integer(I1P), allocatable, intent(out) :: output(:) !< The chunk.
   integer(I8P),              intent(out) :: m         !< Its bytes.
   logical,                   intent(out) :: is_right  !< The chunk was right.
   integer(I8P)                           :: elements  !< Elements of the chunk.
   integer(I8P)                           :: width     !< Bytes of an element.
   integer(I8P)                           :: minbits   !< Bits kept of each element.
   integer(I8P)                           :: minval    !< The least, its bits.
   integer(I8P)                           :: fill      !< The fill value, its bits.
   integer(I8P)                           :: at        !< Next bit of the stream.
   integer(I8P)                           :: v         !< Bits of an element.
   integer(I8P)                           :: i         !< Counter.
   integer(I4P)                           :: k         !< Counter.
   logical                                :: is_real   !< Reals, scaled by decimal digits.
   logical                                :: is_big    !< The higher byte first.
   logical                                :: has_fill  !< A fill value is defined.
   real(R4P)                              :: r4(1)     !< A real of 4 bytes.
   real(R8P)                              :: r8(1)     !< A real of 8 bytes.
   integer(I4P)                           :: b4(1)     !< Its bits.
   integer(I8P)                           :: b8(1)     !< Its bits.
   integer(I8P)                           :: digits    !< The scale factor, signed.

   is_right = n_params == 20_I4P .and. size(input, kind=I8P) >= 21_I8P
   if (.not.is_right) return
   elements = params(3)
   width = params(5)
   is_real = params(4) == 1_I8P
   is_big = params(7) == 1_I8P
   has_fill = params(8) == 1_I8P
   is_right = elements >= 0_I8P .and. params(4) <= 1_I8P .and. &
              ((is_real .and. params(1) == 0_I8P .and. any(width == [4_I8P, 8_I8P])) .or. &
               (.not.is_real .and. params(1) == 2_I8P .and. any(width == [1_I8P, 2_I8P, 4_I8P, 8_I8P])))
   if (.not.is_right) return
   minbits = 0_I8P
   do k = 0_I4P, 3_I4P
      minbits = ior(minbits, ishft(iand(int(input(1+k), I8P), 255_I8P), 8_I4P * k))
   enddo
   minval = 0_I8P
   do k = 0_I4P, int(min(8_I8P, iand(int(input(5), I8P), 255_I8P)), I4P) - 1_I4P
      minval = ior(minval, ishft(iand(int(input(6+k), I8P), 255_I8P), 8_I4P * k))
   enddo
   fill = 0_I8P
   do k = 0_I4P, int((width + 3_I8P) / 4_I8P, I4P) - 1_I4P
      fill = ior(fill, ishft(iand(params(9+k), 4294967295_I8P), 32_I4P * k))
   enddo
   is_right = minbits <= 8_I8P * width .and. elements <= most / width
   if (.not.is_right) return
   digits = params(2) ! an int of 32 bits in the file
   if (digits >= 2147483648_I8P) digits = digits - 4294967296_I8P
   if (is_real .and. minbits < 8_I8P * width) then ! a scale and a least that keep the sum finite (else a damaged chunk)
      if (width == 4_I8P) then
         is_right = digits >= -28_I8P .and. digits <= 38_I8P .and. ibits(minval, 23_I4P, 8_I4P) /= 255_I8P ! finite: by its
                                                                                                         ! bits, no trap
         if (is_right) then
            b4 = int(ibits(minval, 0_I4P, 32_I4P) - merge(4294967296_I8P, 0_I8P, btest(minval, 31_I4P)), I4P)
            r4 = transfer(b4, r4)
            is_right = abs(r4(1)) <= 1.e38_R4P
         endif
      else
         is_right = digits >= -290_I8P .and. digits <= 300_I8P .and. ibits(minval, 52_I4P, 11_I4P) /= 2047_I8P
         if (is_right) then
            b8 = minval
            r8 = transfer(b8, r8)
            is_right = abs(r8(1)) <= 1.e307_R8P
         endif
      endif
      if (.not.is_right) return
   endif
   m = elements * width
   allocate(output(m))
   if (minbits == 8_I8P * width) then ! as they were
      is_right = size(input, kind=I8P) >= 21_I8P + m
      if (is_right) output = input(22:21+m)
      return
   endif
   at = 8_I8P * 21_I8P
   do i = 1_I8P, elements
      v = 0_I8P
      if (minbits > 0_I8P) call take_bits(input, at, minbits, v, is_right)
      if (.not.is_right) return
      if (has_fill .and. minbits > 0_I8P .and. v == low_bits(minbits)) then
         call set_element(output, i, width, is_big, fill)
      elseif (.not.is_real) then
         call set_element(output, i, width, is_big, v + minval) ! the bits beyond the width are left out
      elseif (width == 4_I8P) then
         b4 = int(ibits(minval, 0_I4P, 32_I4P) - merge(4294967296_I8P, 0_I8P, btest(minval, 31_I4P)), I4P)
         r4 = real(v, R4P) / 10._R4P ** int(digits, I4P) + transfer(b4, r4)
         b4 = transfer(r4, b4)
         call set_element(output, i, width, is_big, int(b4(1), I8P))
      else
         b8 = minval
         r8 = real(v, R8P) / 10._R8P ** int(digits, I4P) + transfer(b8, r8)
         b8 = transfer(r8, b8)
         call set_element(output, i, width, is_big, b8(1))
      endif
   enddo
   endsubroutine scaleoffset_decode

   pure subroutine scaleoffset_encode(width, is_big, is_real, is_unsigned, digits, input, output, m)
   !< Do scale-offset for a chunk with no fill value defined: integers keep the bits that their spread needs (`digits` 0) or
   !< `digits` bits; reals are rounded to `digits` decimal digits.
   integer(I8P),              intent(in)  :: width       !< Bytes of an element.
   logical,                   intent(in)  :: is_big      !< The higher byte first.
   logical,                   intent(in)  :: is_real     !< Reals (of 4 or 8 bytes), else integers.
   logical,                   intent(in)  :: is_unsigned !< Unsigned integers.
   integer(I4P),              intent(in)  :: digits      !< Decimal digits of reals; bits of integers, 0 as they need.
   integer(I1P),              intent(in)  :: input(:)    !< The chunk.
   integer(I1P), allocatable, intent(out) :: output(:)   !< The chunk, packed.
   integer(I8P),              intent(out) :: m           !< Its bytes.
   integer(I8P), allocatable              :: q(:)        !< The elements as integers, less the least.
   integer(I8P)                           :: elements    !< Elements of the chunk.
   integer(I8P)                           :: least       !< The least, its bits as stored.
   integer(I8P)                           :: spread      !< The greatest less the least.
   integer(I8P)                           :: minbits     !< Bits kept of each element.
   integer(I8P)                           :: at          !< Next bit of the stream.
   integer(I8P)                           :: i           !< Counter.
   integer(I8P)                           :: v           !< Bits of an element.
   integer(I4P)                           :: k           !< Counter.
   real(R8P), allocatable                 :: x(:)        !< The reals.
   real(R4P)                              :: r4(1)       !< A real of 4 bytes.
   real(R8P)                              :: r8(1)       !< A real of 8 bytes.
   integer(I4P)                           :: b4(1)       !< Its bits.
   integer(I8P)                           :: b8(1)       !< Its bits.

   elements = size(input, kind=I8P) / width
   allocate(q(elements))
   if (is_real) then
      allocate(x(elements))
      do i = 1_I8P, elements
         if (width == 4_I8P) then
            v = get_element(input, i, width, is_big)
            b4 = int(v - merge(4294967296_I8P, 0_I8P, btest(v, 31_I4P)), I4P)
            r4 = transfer(b4, r4)
            x(i) = real(r4(1), R8P)
         else
            b8 = get_element(input, i, width, is_big)
            r8 = transfer(b8, r8)
            x(i) = r8(1)
         endif
      enddo
      if (width == 4_I8P) then ! the least as the library keeps it: a real of the kind of the data
         r4 = real(minval(x), R4P)
         b4 = transfer(r4, b4)
         least = iand(int(b4(1), I8P), 4294967295_I8P)
         do i = 1_I8P, elements ! as the library computes it, in the kind of the data: rounded to the nearest integer
            q(i) = nint((real(x(i), R4P) - r4(1)) * 10._R4P ** digits, I8P)
         enddo
      else
         r8 = minval(x)
         least = transfer(r8, least)
         do i = 1_I8P, elements
            q(i) = nint((x(i) - r8(1)) * 10._R8P ** digits, I8P)
         enddo
      endif
   else
      do i = 1_I8P, elements
         q(i) = get_element(input, i, width, is_big)
         if (.not.is_unsigned .and. width < 8_I8P .and. btest(q(i), 8_I4P * int(width, I4P) - 1_I4P)) &
            q(i) = q(i) - ishft(1_I8P, 8_I4P * int(width, I4P)) ! the sign of a narrower integer
      enddo
      least = minval(q)
      q = q - least
      least = iand(least, low_bits(8_I8P * width))
   endif
   spread = 0_I8P
   if (elements > 0_I8P) spread = maxval(q)
   if (.not.is_real .and. digits > 0_I4P) then
      minbits = digits
   else
      minbits = 0_I8P
      do while (minbits < 63_I8P .and. ishft(spread, -int(minbits, I4P)) > 0_I8P)
         minbits = minbits + 1_I8P
      enddo
   endif
   if (minbits >= 8_I8P * width) minbits = 8_I8P * width ! no bit to spare: the elements as they are, after the head
   allocate(output(21_I8P + (elements * minbits + 7_I8P) / 8_I8P + 1_I8P))
   output = 0_I1P
   do k = 0_I4P, 3_I4P
      output(1+k) = int(ibits(minbits, 8_I4P * k, 8_I4P) - merge(256_I8P, 0_I8P, ibits(minbits, 8_I4P * k, 8_I4P) > 127_I8P), I1P)
   enddo
   output(5) = 8_I1P
   do k = 0_I4P, 7_I4P
      output(6+k) = int(ibits(least, 8_I4P * k, 8_I4P) - merge(256_I8P, 0_I8P, ibits(least, 8_I4P * k, 8_I4P) > 127_I8P), I1P)
   enddo
   if (minbits == 8_I8P * width) then
      output(22:21_I8P+size(input, kind=I8P)) = input
      m = 21_I8P + size(input, kind=I8P)
      return
   endif
   at = 8_I8P * 21_I8P
   do i = 1_I8P, elements
      call put_bits(output, at, minbits, q(i))
   enddo
   m = (at + 7_I8P) / 8_I8P
   endsubroutine scaleoffset_encode
endmodule hdfor_filter_bits
