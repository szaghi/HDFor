!< HDFor, Zstandard decompression: the filter 32015 (hdf5plugin, the HDF Group's registered plugin).
module hdfor_zstd
!< HDFor, Zstandard decompression: the filter 32015 (hdf5plugin, the HDF Group's registered plugin).
!<
!< A chunk is one or more frames of Zstandard (RFC 8878), as `ZSTD_compress` writes them. This decoder follows the format
!< as the reference's educational decoder reads it: frames and their blocks (raw, a byte repeated, compressed); the literals of
!< a block (raw, repeated, by Huffman codes in 1 or 4 streams, the table given or that of the block before); its sequences, whose
!< three codes are decoded by FSE tables (predefined, of one symbol, given, or those of the block before), read backwards; the
!< three repeated offsets. No dictionary; the checksum of a frame is skipped. Bits forward are read the least significant first.
use penf, only : I1P, I4P, I8P
implicit none
private
public :: zstd_decompress

type :: fse_table
   !< A table of FSE decoding.
   integer(I8P)              :: accuracy = 0_I8P !< Log2 of its states.
   integer(I8P), allocatable :: symbol(:)        !< Symbol of each state.
   integer(I8P), allocatable :: bits(:)          !< Bits to read for the next state.
   integer(I8P), allocatable :: base(:)          !< Base of the next state.
endtype fse_table

type :: huf_table
   !< A table of Huffman decoding.
   integer(I8P)              :: max_bits = 0_I8P !< Bits of the longest code.
   integer(I8P), allocatable :: symbol(:)        !< Symbol of each state.
   integer(I8P), allocatable :: bits(:)          !< Bits of its code.
endtype huf_table

type :: forward
   !< A stream read forwards.
   integer(I8P) :: pos = 1_I8P  !< Next byte.
   integer(I8P) :: bit = 0_I8P  !< Bits of it read.
   integer(I8P) :: last = 0_I8P !< Last byte.
endtype forward

integer(I8P), parameter :: LL_DEFAULT(0:35) = [4_I8P, 3_I8P, 2_I8P, 2_I8P, 2_I8P, 2_I8P, 2_I8P, 2_I8P, 2_I8P, 2_I8P, 2_I8P, &
   2_I8P, 2_I8P, 1_I8P, 1_I8P, 1_I8P, 2_I8P, 2_I8P, 2_I8P, 2_I8P, 2_I8P, 2_I8P, 2_I8P, 2_I8P, 2_I8P, 3_I8P, 2_I8P, 1_I8P, &
   1_I8P, 1_I8P, 1_I8P, 1_I8P, -1_I8P, -1_I8P, -1_I8P, -1_I8P] !< Predefined distribution of the literal lengths.
integer(I8P), parameter :: OF_DEFAULT(0:28) = [1_I8P, 1_I8P, 1_I8P, 1_I8P, 1_I8P, 1_I8P, 2_I8P, 2_I8P, 2_I8P, 1_I8P, 1_I8P, &
   1_I8P, 1_I8P, 1_I8P, 1_I8P, 1_I8P, 1_I8P, 1_I8P, 1_I8P, 1_I8P, 1_I8P, 1_I8P, 1_I8P, 1_I8P, -1_I8P, -1_I8P, -1_I8P, -1_I8P, &
   -1_I8P] !< Of the offsets.
integer(I8P), parameter :: ML_DEFAULT(0:52) = [1_I8P, 4_I8P, 3_I8P, 2_I8P, 2_I8P, 2_I8P, 2_I8P, 2_I8P, 2_I8P, 1_I8P, 1_I8P, &
   1_I8P, 1_I8P, 1_I8P, 1_I8P, 1_I8P, 1_I8P, 1_I8P, 1_I8P, 1_I8P, 1_I8P, 1_I8P, 1_I8P, 1_I8P, 1_I8P, 1_I8P, 1_I8P, 1_I8P, &
   1_I8P, 1_I8P, 1_I8P, 1_I8P, 1_I8P, 1_I8P, 1_I8P, 1_I8P, 1_I8P, 1_I8P, 1_I8P, 1_I8P, 1_I8P, 1_I8P, 1_I8P, 1_I8P, 1_I8P, &
   1_I8P, -1_I8P, -1_I8P, -1_I8P, -1_I8P, -1_I8P, -1_I8P, -1_I8P] !< Of the match lengths.
integer(I8P), parameter :: LL_BASE(0:35) = [0_I8P, 1_I8P, 2_I8P, 3_I8P, 4_I8P, 5_I8P, 6_I8P, 7_I8P, 8_I8P, 9_I8P, 10_I8P, &
   11_I8P, 12_I8P, 13_I8P, 14_I8P, 15_I8P, 16_I8P, 18_I8P, 20_I8P, 22_I8P, 24_I8P, 28_I8P, 32_I8P, 40_I8P, 48_I8P, 64_I8P, &
   128_I8P, 256_I8P, 512_I8P, 1024_I8P, 2048_I8P, 4096_I8P, 8192_I8P, 16384_I8P, 32768_I8P, 65536_I8P] !< Literal lengths.
integer(I8P), parameter :: LL_EXTRA(0:35) = [0_I8P, 0_I8P, 0_I8P, 0_I8P, 0_I8P, 0_I8P, 0_I8P, 0_I8P, 0_I8P, 0_I8P, 0_I8P, &
   0_I8P, 0_I8P, 0_I8P, 0_I8P, 0_I8P, 1_I8P, 1_I8P, 1_I8P, 1_I8P, 2_I8P, 2_I8P, 3_I8P, 3_I8P, 4_I8P, 6_I8P, 7_I8P, 8_I8P, &
   9_I8P, 10_I8P, 11_I8P, 12_I8P, 13_I8P, 14_I8P, 15_I8P, 16_I8P] !< Their extra bits.
integer(I8P), parameter :: ML_BASE(0:52) = [3_I8P, 4_I8P, 5_I8P, 6_I8P, 7_I8P, 8_I8P, 9_I8P, 10_I8P, 11_I8P, 12_I8P, 13_I8P, &
   14_I8P, 15_I8P, 16_I8P, 17_I8P, 18_I8P, 19_I8P, 20_I8P, 21_I8P, 22_I8P, 23_I8P, 24_I8P, 25_I8P, 26_I8P, 27_I8P, 28_I8P, &
   29_I8P, 30_I8P, 31_I8P, 32_I8P, 33_I8P, 34_I8P, 35_I8P, 37_I8P, 39_I8P, 41_I8P, 43_I8P, 47_I8P, 51_I8P, 59_I8P, 67_I8P, &
   83_I8P, 99_I8P, 131_I8P, 259_I8P, 515_I8P, 1027_I8P, 2051_I8P, 4099_I8P, 8195_I8P, 16387_I8P, 32771_I8P, 65539_I8P] !< Match.
integer(I8P), parameter :: ML_EXTRA(0:52) = [0_I8P, 0_I8P, 0_I8P, 0_I8P, 0_I8P, 0_I8P, 0_I8P, 0_I8P, 0_I8P, 0_I8P, 0_I8P, &
   0_I8P, 0_I8P, 0_I8P, 0_I8P, 0_I8P, 0_I8P, 0_I8P, 0_I8P, 0_I8P, 0_I8P, 0_I8P, 0_I8P, 0_I8P, 0_I8P, 0_I8P, 0_I8P, 0_I8P, &
   0_I8P, 0_I8P, 0_I8P, 0_I8P, 1_I8P, 1_I8P, 1_I8P, 1_I8P, 2_I8P, 2_I8P, 3_I8P, 3_I8P, 4_I8P, 4_I8P, 5_I8P, 7_I8P, 8_I8P, &
   9_I8P, 10_I8P, 11_I8P, 12_I8P, 13_I8P, 14_I8P, 15_I8P, 16_I8P] !< Their extra bits.
integer(I8P), parameter :: BLOCK_MAX = 131072_I8P !< Most bytes of a block, and of its literals.
contains
   subroutine zstd_decompress(input, output, m, is_right)
   !< Decompress the frames of Zstandard of a chunk into an array: is_right is false if a frame is damaged or the data do not
   !< fit.
   integer(I1P), intent(in)    :: input(:)  !< The frames.
   integer(I1P), intent(inout) :: output(:) !< The data.
   integer(I8P), intent(out)   :: m         !< Bytes of the data.
   logical,      intent(out)   :: is_right  !< The frames were right.
   integer(I8P)                :: at        !< Next byte of the input.
   integer(I8P)                :: magic     !< First 4 bytes of a frame.

   m = 0_I8P
   at = 1_I8P
   is_right = .true.
   do while (at <= size(input, kind=I8P) .and. is_right)
      if (at + 3_I8P > size(input, kind=I8P)) then
         is_right = .false.
         exit
      endif
      magic = le(input, at, 4_I8P)
      if (magic == int(z'FD2FB528', I8P)) then
         call decode_frame(input, at + 4_I8P, output, m, at, is_right)
      elseif (iand(magic, int(z'FFFFFFF0', I8P)) == int(z'184D2A50', I8P) .and. at + 7_I8P <= size(input, kind=I8P)) then
         at = at + 8_I8P + le(input, at + 4_I8P, 4_I8P) ! a skippable frame
      else
         is_right = .false.
      endif
   enddo
   endsubroutine zstd_decompress

   pure function byte_of(input, i) result(v)
   !< Return byte i of the input, 0 to 255.
   integer(I1P), intent(in) :: input(:) !< The input.
   integer(I8P), intent(in) :: i        !< The byte.
   integer(I8P)             :: v        !< Its value.

   v = iand(int(input(i), I8P), 255_I8P)
   endfunction byte_of

   pure function le(input, i, n) result(v)
   !< Return the little-endian integer of n bytes from byte i.
   integer(I1P), intent(in) :: input(:) !< The input.
   integer(I8P), intent(in) :: i        !< The first byte.
   integer(I8P), intent(in) :: n        !< Bytes.
   integer(I8P)             :: v        !< The integer.
   integer(I8P)             :: k        !< Counter.

   v = 0_I8P
   do k = n - 1_I8P, 0_I8P, -1_I8P
      v = ior(ishft(v, 8), byte_of(input, i + k))
   enddo
   endfunction le

   pure function read_le(input, first, n, offset) result(v)
   !< Return n bits (up to 63) from bit `offset` of the bytes from `first`, the least significant first.
   integer(I1P), intent(in) :: input(:) !< The input.
   integer(I8P), intent(in) :: first    !< First byte of the stream.
   integer(I8P), intent(in) :: n        !< Bits.
   integer(I8P), intent(in) :: offset   !< Bit to start from.
   integer(I8P)             :: v        !< The bits.
   integer(I8P)             :: p, b, left, shift, take !< Byte, bit, bits left, place, bits taken.

   v = 0_I8P
   p = first + offset / 8_I8P
   b = mod(offset, 8_I8P)
   left = n
   shift = 0_I8P
   do while (left > 0_I8P)
      take = min(8_I8P - b, left)
      v = ior(v, ishft(iand(ishft(byte_of(input, p), -b), ishft(1_I8P, take) - 1_I8P), shift))
      shift = shift + take
      left = left - take
      b = 0_I8P
      p = p + 1_I8P
   enddo
   endfunction read_le

   function back_bits(input, first, n, offset) result(v)
   !< Read n bits backwards from a stream that starts at byte `first`: the offset goes down by n first; bits before the start
   !< read as zeros.
   integer(I1P), intent(in)    :: input(:) !< The input.
   integer(I8P), intent(in)    :: first    !< First byte of the stream.
   integer(I8P), intent(in)    :: n        !< Bits.
   integer(I8P), intent(inout) :: offset   !< The bit offset in the stream.
   integer(I8P)                :: v        !< The bits.

   offset = offset - n
   if (n == 0_I8P) then
      v = 0_I8P
   elseif (offset >= 0_I8P) then
      v = read_le(input, first, n, offset)
   elseif (-offset >= n) then
      v = 0_I8P
   else
      v = ishft(read_le(input, first, n + offset, 0_I8P), -offset)
   endif
   endfunction back_bits

   pure function highest_bit(v) result(i)
   !< Return the place of the highest bit set, -1 for 0.
   integer(I8P), intent(in) :: v !< The value.
   integer(I8P)             :: i !< The place.

   i = -1_I8P
   if (v > 0_I8P) i = int(bit_size(v), I8P) - 1_I8P - int(leadz(v), I8P)
   endfunction highest_bit

   subroutine fwd_read(input, r, n, v, is_right)
   !< Read n bits forwards.
   integer(I1P),  intent(in)    :: input(:) !< The input.
   type(forward), intent(inout) :: r        !< The stream.
   integer(I8P),  intent(in)    :: n        !< Bits.
   integer(I8P),  intent(out)   :: v        !< Them.
   logical,       intent(inout) :: is_right !< The stream holds them.

   v = 0_I8P
   if (.not.is_right) return
   if (r%pos + (n + r%bit + 7_I8P) / 8_I8P - 1_I8P > r%last) then
      is_right = .false.
      return
   endif
   v = read_le(input, r%pos, n, r%bit)
   r%pos = r%pos + (n + r%bit) / 8_I8P
   r%bit = mod(n + r%bit, 8_I8P)
   endsubroutine fwd_read

   pure subroutine fwd_rewind(r, n)
   !< Move a stream back by n bits.
   type(forward), intent(inout) :: r !< The stream.
   integer(I8P),  intent(in)    :: n !< Bits.
   integer(I8P)                 :: back !< Bit offset after.

   back = r%bit - n
   r%pos = r%pos - (-(back - 7_I8P)) / 8_I8P
   r%bit = mod(mod(back, 8_I8P) + 8_I8P, 8_I8P)
   endsubroutine fwd_rewind

   pure subroutine fwd_align(r)
   !< Skip what is left of the current byte.
   type(forward), intent(inout) :: r !< The stream.

   if (r%bit /= 0_I8P) then
      r%bit = 0_I8P
      r%pos = r%pos + 1_I8P
   endif
   endsubroutine fwd_align

   subroutine decode_frame(input, start, output, m, after, is_right)
   !< Decode the frame whose header starts at byte `start` (after its magic number); return where the next one starts.
   integer(I1P), intent(in)    :: input(:)  !< The input.
   integer(I8P), intent(in)    :: start     !< Its header.
   integer(I1P), intent(inout) :: output(:) !< The data.
   integer(I8P), intent(inout) :: m         !< Bytes of the data written.
   integer(I8P), intent(out)   :: after     !< First byte after the frame.
   logical,      intent(inout) :: is_right  !< The frame was right.
   type(fse_table)             :: ll, of, ml !< The tables of the sequences.
   type(huf_table)             :: huf        !< The table of the literals.
   integer(I8P)                :: history(3) !< The repeated offsets.
   integer(I8P)                :: descriptor !< Descriptor of the frame.
   integer(I8P)                :: at         !< Next byte.
   integer(I8P)                :: header     !< Header of a block.
   integer(I8P)                :: kind       !< Its kind.
   integer(I8P)                :: n          !< Its bytes.
   integer(I8P)                :: frame_start !< Bytes of the data before the frame.
   logical                     :: is_last    !< The last block.
   integer(I8P), parameter     :: CONTENT(0:3) = [1_I8P, 2_I8P, 4_I8P, 8_I8P] !< Bytes of the content size.
   integer(I8P), parameter     :: DICTIONARY(0:3) = [0_I8P, 1_I8P, 2_I8P, 4_I8P] !< Bytes of the dictionary's identifier.

   after = size(input, kind=I8P) + 1_I8P
   history = [1_I8P, 4_I8P, 8_I8P]
   frame_start = m
   at = start
   if (at > size(input, kind=I8P)) then
      is_right = .false.
      return
   endif
   descriptor = byte_of(input, at)
   at = at + 1_I8P
   if (btest(descriptor, 3) .or. iand(descriptor, 3_I8P) /= 0_I8P) then ! reserved bit; a dictionary: not here
      is_right = .false.
      return
   endif
   if (.not.btest(descriptor, 5)) at = at + 1_I8P ! the window
   at = at + DICTIONARY(iand(descriptor, 3_I8P))
   if (btest(descriptor, 5) .or. ishft(descriptor, -6) > 0_I8P) at = at + CONTENT(ishft(descriptor, -6))
   do
      if (at + 2_I8P > size(input, kind=I8P)) then
         is_right = .false.
         return
      endif
      header = le(input, at, 3_I8P)
      at = at + 3_I8P
      is_last = btest(header, 0)
      kind = iand(ishft(header, -1), 3_I8P)
      n = ishft(header, -3)
      select case(kind)
      case(0_I8P) ! raw
         if (at + n - 1_I8P > size(input, kind=I8P) .or. m + n > size(output, kind=I8P)) then
            is_right = .false.
            return
         endif
         output(m+1:m+n) = input(at:at+n-1_I8P)
         m = m + n
         at = at + n
      case(1_I8P) ! a byte repeated
         if (at > size(input, kind=I8P) .or. m + n > size(output, kind=I8P)) then
            is_right = .false.
            return
         endif
         output(m+1:m+n) = input(at)
         m = m + n
         at = at + 1_I8P
      case(2_I8P)
         if (at + n - 1_I8P > size(input, kind=I8P) .or. n > BLOCK_MAX) then
            is_right = .false.
            return
         endif
         call decode_block(input, at, at + n - 1_I8P, output, m, frame_start, ll, of, ml, huf, history, is_right)
         if (.not.is_right) return
         at = at + n
      case default
         is_right = .false.
         return
      endselect
      if (is_last) exit
   enddo
   if (btest(descriptor, 2)) at = at + 4_I8P ! the checksum, not checked
   after = at
   endsubroutine decode_frame

   subroutine decode_block(input, first, last, output, m, frame_start, ll, of, ml, huf, history, is_right)
   !< Decode a compressed block: its literals, its sequences, then execute them.
   integer(I1P),    intent(in)    :: input(:)    !< The input.
   integer(I8P),    intent(in)    :: first       !< First byte of the block.
   integer(I8P),    intent(in)    :: last        !< Last byte.
   integer(I1P),    intent(inout) :: output(:)   !< The data.
   integer(I8P),    intent(inout) :: m           !< Bytes of the data written.
   integer(I8P),    intent(in)    :: frame_start !< Bytes of the data before the frame.
   type(fse_table), intent(inout) :: ll, of, ml  !< The tables of the sequences.
   type(huf_table), intent(inout) :: huf         !< The table of the literals.
   integer(I8P),    intent(inout) :: history(3)  !< The repeated offsets.
   logical,         intent(inout) :: is_right    !< The block was right.
   type(forward)                  :: r           !< Reader of the block.
   integer(I1P), allocatable      :: literals(:) !< The literals.
   integer(I8P)                   :: n_literals  !< How many.
   integer(I8P)                   :: used        !< Literals used.
   integer(I8P)                   :: count       !< Sequences.
   integer(I8P)                   :: header      !< A byte of the header of the sequences.
   integer(I8P)                   :: modes       !< Modes of their tables.
   integer(I8P)                   :: offset      !< Bit offset in the stream of the sequences.
   integer(I8P)                   :: s_ll, s_of, s_ml !< The states.
   integer(I8P)                   :: c_ll, c_of, c_ml !< The codes of a sequence.
   integer(I8P)                   :: lit, match, off  !< Its literal length, match length, offset.
   integer(I8P)                   :: idx         !< A repeated offset.
   integer(I8P)                   :: i, j        !< Counters.
   integer(I8P)                   :: v           !< Bits read.

   r = forward(first, 0_I8P, last)
   call decode_literals(input, r, huf, literals, n_literals, is_right)
   if (.not.is_right) return
   call fwd_read(input, r, 8_I8P, header, is_right)
   if (header < 128_I8P) then
      count = header
   elseif (header < 255_I8P) then
      call fwd_read(input, r, 8_I8P, v, is_right)
      count = ishft(header - 128_I8P, 8) + v
   else
      call fwd_read(input, r, 16_I8P, v, is_right)
      count = v + 32512_I8P
   endif
   if (.not.is_right) return
   used = 0_I8P
   if (count > 0_I8P) then
      call fwd_read(input, r, 8_I8P, modes, is_right)
      if (.not.is_right .or. iand(modes, 3_I8P) /= 0_I8P) then
         is_right = .false.
         return
      endif
      call sequence_table(input, r, ll, ishft(modes, -6), LL_DEFAULT, 6_I8P, 9_I8P, is_right)
      call sequence_table(input, r, of, iand(ishft(modes, -4), 3_I8P), OF_DEFAULT, 5_I8P, 8_I8P, is_right)
      call sequence_table(input, r, ml, iand(ishft(modes, -2), 3_I8P), ML_DEFAULT, 6_I8P, 9_I8P, is_right)
      if (.not.is_right .or. r%pos > r%last .or. r%bit /= 0_I8P) then
         is_right = .false.
         return
      endif
      if (byte_of(input, r%last) == 0_I8P) then
         is_right = .false.
         return
      endif
      offset = 8_I8P * (r%last - r%pos + 1_I8P) - (8_I8P - highest_bit(byte_of(input, r%last)))
      s_ll = back_bits(input, r%pos, ll%accuracy, offset)
      s_of = back_bits(input, r%pos, of%accuracy, offset)
      s_ml = back_bits(input, r%pos, ml%accuracy, offset)
      do i = 1_I8P, count
         c_of = of%symbol(s_of)
         c_ll = ll%symbol(s_ll)
         c_ml = ml%symbol(s_ml)
         if (c_ll > 35_I8P .or. c_ml > 52_I8P .or. c_of > 31_I8P) then
            is_right = .false.
            return
         endif
         off = ishft(1_I8P, c_of) + back_bits(input, r%pos, c_of, offset)
         match = ML_BASE(c_ml) + back_bits(input, r%pos, ML_EXTRA(c_ml), offset)
         lit = LL_BASE(c_ll) + back_bits(input, r%pos, LL_EXTRA(c_ll), offset)
         if (i < count) then
            s_ll = ll%base(s_ll) + back_bits(input, r%pos, ll%bits(s_ll), offset)
            s_ml = ml%base(s_ml) + back_bits(input, r%pos, ml%bits(s_ml), offset)
            s_of = of%base(s_of) + back_bits(input, r%pos, of%bits(s_of), offset)
         endif
         ! the literals, then the match
         if (used + lit > n_literals .or. m + lit + match > size(output, kind=I8P)) then
            is_right = .false.
            return
         endif
         output(m+1:m+lit) = literals(used+1:used+lit)
         used = used + lit
         m = m + lit
         if (off <= 3_I8P) then
            idx = off - 1_I8P
            if (lit == 0_I8P) idx = idx + 1_I8P
            if (idx == 0_I8P) then
               off = history(1)
            else
               if (idx < 3_I8P) then
                  off = history(idx+1_I8P)
               else
                  off = history(1) - 1_I8P
               endif
               if (idx > 1_I8P) history(3) = history(2)
               history(2) = history(1)
               history(1) = off
            endif
         else
            off = off - 3_I8P
            history(3) = history(2)
            history(2) = history(1)
            history(1) = off
         endif
         if (off < 1_I8P .or. off > m - frame_start) then
            is_right = .false.
            return
         endif
         do j = 1_I8P, match ! byte by byte: the match may overlap what it writes
            output(m+j) = output(m+j-off)
         enddo
         m = m + match
      enddo
      if (offset /= 0_I8P) then
         is_right = .false.
         return
      endif
   endif
   if (m + n_literals - used > size(output, kind=I8P)) then
      is_right = .false.
      return
   endif
   output(m+1:m+n_literals-used) = literals(used+1:n_literals)
   m = m + n_literals - used
   endsubroutine decode_block

   subroutine decode_literals(input, r, huf, literals, n, is_right)
   !< Decode the literals of a block.
   integer(I1P),              intent(in)    :: input(:)    !< The input.
   type(forward),             intent(inout) :: r           !< Reader of the block.
   type(huf_table),           intent(inout) :: huf         !< The table of the literals.
   integer(I1P), allocatable, intent(out)   :: literals(:) !< The literals.
   integer(I8P),              intent(out)   :: n           !< How many.
   logical,                   intent(inout) :: is_right    !< They were right.
   integer(I8P)                             :: kind        !< Kind of the literals.
   integer(I8P)                             :: format_     !< Format of their sizes.
   integer(I8P)                             :: packed      !< Bytes of the compressed literals.
   integer(I8P)                             :: sizes(3)    !< Bytes of the first 3 of 4 streams.
   integer(I8P)                             :: at, stop_   !< First and last bytes of the Huffman data.
   integer(I8P)                             :: got         !< Literals decoded.
   integer(I8P)                             :: k           !< Counter.

   n = 0_I8P
   call fwd_read(input, r, 2_I8P, kind, is_right)
   call fwd_read(input, r, 2_I8P, format_, is_right)
   if (.not.is_right) return
   if (kind <= 1_I8P) then
      select case(format_)
      case(0_I8P, 2_I8P)
         call fwd_rewind(r, 1_I8P)
         call fwd_read(input, r, 5_I8P, n, is_right)
      case(1_I8P)
         call fwd_read(input, r, 12_I8P, n, is_right)
      case default
         call fwd_read(input, r, 20_I8P, n, is_right)
      endselect
      if (.not.is_right .or. n > BLOCK_MAX) then
         is_right = .false.
         return
      endif
      allocate(literals(n))
      if (kind == 0_I8P) then
         if (r%pos + n - 1_I8P > r%last) then
            is_right = .false.
            return
         endif
         literals = input(r%pos:r%pos+n-1_I8P)
         r%pos = r%pos + n
      else
         if (r%pos > r%last) then
            is_right = .false.
            return
         endif
         literals = input(r%pos)
         r%pos = r%pos + 1_I8P
      endif
      return
   endif
   select case(format_)
   case(0_I8P, 1_I8P)
      call fwd_read(input, r, 10_I8P, n, is_right)
      call fwd_read(input, r, 10_I8P, packed, is_right)
   case(2_I8P)
      call fwd_read(input, r, 14_I8P, n, is_right)
      call fwd_read(input, r, 14_I8P, packed, is_right)
   case default
      call fwd_read(input, r, 18_I8P, n, is_right)
      call fwd_read(input, r, 18_I8P, packed, is_right)
   endselect
   if (.not.is_right .or. n > BLOCK_MAX .or. r%pos + packed - 1_I8P > r%last) then
      is_right = .false.
      return
   endif
   allocate(literals(n))
   at = r%pos
   stop_ = r%pos + packed - 1_I8P
   r%pos = r%pos + packed
   if (kind == 2_I8P) then
      call decode_huf_table(input, at, stop_, huf, is_right)
      if (.not.is_right) return
   elseif (.not.allocated(huf%symbol)) then
      is_right = .false.
      return
   endif
   got = 0_I8P
   if (format_ == 0_I8P) then
      call huf_stream(input, at, stop_, huf, literals, got, is_right)
   else
      if (at + 5_I8P > stop_) then
         is_right = .false.
         return
      endif
      do k = 1_I8P, 3_I8P
         sizes(k) = le(input, at + 2_I8P * (k - 1_I8P), 2_I8P)
      enddo
      at = at + 6_I8P
      do k = 1_I8P, 3_I8P
         if (at + sizes(k) - 1_I8P > stop_) then
            is_right = .false.
            return
         endif
         call huf_stream(input, at, at + sizes(k) - 1_I8P, huf, literals, got, is_right)
         if (.not.is_right) return
         at = at + sizes(k)
      enddo
      call huf_stream(input, at, stop_, huf, literals, got, is_right)
   endif
   if (is_right) is_right = got == n
   endsubroutine decode_literals

   subroutine huf_stream(input, first, last, huf, literals, got, is_right)
   !< Decode a stream of Huffman codes, read backwards, appending its symbols to the literals.
   integer(I1P),    intent(in)    :: input(:)    !< The input.
   integer(I8P),    intent(in)    :: first       !< First byte of the stream.
   integer(I8P),    intent(in)    :: last        !< Last byte.
   type(huf_table), intent(in)    :: huf         !< The table.
   integer(I1P),    intent(inout) :: literals(:) !< The literals.
   integer(I8P),    intent(inout) :: got         !< Literals decoded.
   logical,         intent(inout) :: is_right    !< The stream was right.
   integer(I8P)                   :: offset      !< Bit offset in the stream.
   integer(I8P)                   :: state       !< The state.
   integer(I8P)                   :: bits        !< Bits of a code.
   integer(I8P)                   :: s           !< A symbol.

   if (last < first .or. byte_of(input, max(last, 1_I8P)) == 0_I8P) then
      is_right = .false.
      return
   endif
   offset = 8_I8P * (last - first + 1_I8P) - (8_I8P - highest_bit(byte_of(input, last)))
   state = back_bits(input, first, huf%max_bits, offset)
   do while (offset > -huf%max_bits)
      if (got >= size(literals, kind=I8P)) then
         is_right = .false.
         return
      endif
      s = huf%symbol(state)
      got = got + 1_I8P
      literals(got) = int(s - merge(256_I8P, 0_I8P, s > 127_I8P), I1P)
      bits = huf%bits(state)
      state = iand(ishft(state, bits) + back_bits(input, first, bits, offset), ishft(1_I8P, huf%max_bits) - 1_I8P)
   enddo
   if (offset /= -huf%max_bits) is_right = .false.
   endsubroutine huf_stream

   subroutine decode_huf_table(input, at, stop_, huf, is_right)
   !< Decode the description of a Huffman table, which opens the compressed literals; `at` moves past it.
   integer(I1P),    intent(in)    :: input(:) !< The input.
   integer(I8P),    intent(inout) :: at       !< Its first byte.
   integer(I8P),    intent(in)    :: stop_    !< Last byte of the literals.
   type(huf_table), intent(inout) :: huf      !< The table.
   logical,         intent(inout) :: is_right !< The description was right.
   integer(I8P)                   :: weights(0:255) !< Weight of each symbol.
   integer(I8P)                   :: header   !< First byte.
   integer(I8P)                   :: n        !< Symbols described.
   integer(I8P)                   :: i        !< Counter.
   type(fse_table)                :: table    !< FSE table of the weights.
   type(forward)                  :: r        !< Reader of the description.
   integer(I8P)                   :: offset   !< Bit offset of the weights.
   integer(I8P)                   :: s1, s2   !< The two states.
   integer(I8P)                   :: first    !< First byte of the weights' stream.

   weights = 0_I8P
   header = byte_of(input, at)
   at = at + 1_I8P
   if (header >= 128_I8P) then ! 4 bits a weight
      n = header - 127_I8P
      if (at + (n + 1_I8P) / 2_I8P - 1_I8P > stop_) then
         is_right = .false.
         return
      endif
      do i = 0_I8P, n - 1_I8P
         if (mod(i, 2_I8P) == 0_I8P) then
            weights(i) = ishft(byte_of(input, at + i / 2_I8P), -4)
         else
            weights(i) = iand(byte_of(input, at + i / 2_I8P), 15_I8P)
         endif
      enddo
      at = at + (n + 1_I8P) / 2_I8P
   else ! compressed by FSE, two interleaved states
      if (at + header - 1_I8P > stop_ .or. header < 1_I8P) then
         is_right = .false.
         return
      endif
      r = forward(at, 0_I8P, at + header - 1_I8P)
      call fse_header(input, r, table, 6_I8P, is_right)
      if (.not.is_right) return
      first = r%pos
      at = at + header
      if (first > at - 1_I8P .or. byte_of(input, at - 1_I8P) == 0_I8P) then
         is_right = .false.
         return
      endif
      offset = 8_I8P * (at - first) - (8_I8P - highest_bit(byte_of(input, at - 1_I8P)))
      s1 = back_bits(input, first, table%accuracy, offset)
      s2 = back_bits(input, first, table%accuracy, offset)
      n = 0_I8P
      do
         if (n > 253_I8P) then
            is_right = .false.
            return
         endif
         weights(n) = table%symbol(s1)
         n = n + 1_I8P
         s1 = table%base(s1) + back_bits(input, first, table%bits(s1), offset)
         if (offset < 0_I8P) then
            weights(n) = table%symbol(s2)
            n = n + 1_I8P
            exit
         endif
         weights(n) = table%symbol(s2)
         n = n + 1_I8P
         s2 = table%base(s2) + back_bits(input, first, table%bits(s2), offset)
         if (offset < 0_I8P) then
            weights(n) = table%symbol(s1)
            n = n + 1_I8P
            exit
         endif
      enddo
   endif
   call huf_from_weights(weights, n, huf, is_right)
   endsubroutine decode_huf_table

   pure subroutine huf_from_weights(weights, n, huf, is_right)
   !< Make a Huffman table from the weights of all symbols but the last, which the others imply.
   integer(I8P),    intent(in)    :: weights(0:255) !< The weights.
   integer(I8P),    intent(in)    :: n        !< Symbols given.
   type(huf_table), intent(inout) :: huf      !< The table.
   logical,         intent(inout) :: is_right !< The weights were right.
   integer(I8P)                   :: bits(0:255) !< Bits of the code of each symbol.
   integer(I8P)                   :: total    !< Sum of 2 to the weight less 1.
   integer(I8P)                   :: left     !< What the last weight completes.
   integer(I8P)                   :: max_bits !< Bits of the longest code.
   integer(I8P)                   :: rank_count(0:16) !< Symbols of each length.
   integer(I8P)                   :: rank_idx(0:16)   !< First state of each length.
   integer(I8P)                   :: i, length !< Counter, states of a code.

   if (n + 1_I8P > 256_I8P .or. any(weights(0:n-1) > 16_I8P)) then
      is_right = .false.
      return
   endif
   total = 0_I8P
   do i = 0_I8P, n - 1_I8P
      if (weights(i) > 0_I8P) total = total + ishft(1_I8P, weights(i) - 1_I8P)
   enddo
   if (total == 0_I8P) then
      is_right = .false.
      return
   endif
   max_bits = highest_bit(total) + 1_I8P
   left = ishft(1_I8P, max_bits) - total
   if (iand(left, left - 1_I8P) /= 0_I8P .or. max_bits > 16_I8P) then
      is_right = .false.
      return
   endif
   bits = 0_I8P
   do i = 0_I8P, n - 1_I8P
      if (weights(i) > 0_I8P) bits(i) = max_bits + 1_I8P - weights(i)
   enddo
   bits(n) = max_bits + 1_I8P - (highest_bit(left) + 1_I8P)
   rank_count = 0_I8P
   do i = 0_I8P, n
      rank_count(bits(i)) = rank_count(bits(i)) + 1_I8P
   enddo
   huf%max_bits = max_bits
   if (allocated(huf%symbol)) deallocate(huf%symbol, huf%bits)
   allocate(huf%symbol(0:ishft(1_I8P, max_bits)-1_I8P), huf%bits(0:ishft(1_I8P, max_bits)-1_I8P))
   rank_idx(max_bits) = 0_I8P
   do i = max_bits, 1_I8P, -1_I8P
      rank_idx(i-1) = rank_idx(i) + rank_count(i) * ishft(1_I8P, max_bits - i)
      huf%bits(rank_idx(i):rank_idx(i-1)-1_I8P) = i
   enddo
   if (rank_idx(0) /= ishft(1_I8P, max_bits)) then
      is_right = .false.
      return
   endif
   do i = 0_I8P, n
      if (bits(i) /= 0_I8P) then
         length = ishft(1_I8P, max_bits - bits(i))
         huf%symbol(rank_idx(bits(i)):rank_idx(bits(i))+length-1_I8P) = i
         rank_idx(bits(i)) = rank_idx(bits(i)) + length
      endif
   enddo
   endsubroutine huf_from_weights

   subroutine sequence_table(input, r, table, mode, default, default_accuracy, max_accuracy, is_right)
   !< Make the FSE table of a code of the sequences, by its mode: predefined, one symbol, given, or that of the block before.
   integer(I1P),    intent(in)    :: input(:)         !< The input.
   type(forward),   intent(inout) :: r                !< Reader of the block.
   type(fse_table), intent(inout) :: table            !< The table.
   integer(I8P),    intent(in)    :: mode             !< Its mode.
   integer(I8P),    intent(in)    :: default(0:)      !< The predefined distribution.
   integer(I8P),    intent(in)    :: default_accuracy !< Its accuracy.
   integer(I8P),    intent(in)    :: max_accuracy     !< The greatest accuracy given.
   logical,         intent(inout) :: is_right         !< The table was right.
   integer(I8P)                   :: s                !< A symbol.

   if (.not.is_right) return
   select case(mode)
   case(0_I8P)
      call fse_build(table, default, size(default, kind=I8P), default_accuracy, is_right)
   case(1_I8P)
      call fwd_read(input, r, 8_I8P, s, is_right)
      if (allocated(table%symbol)) deallocate(table%symbol, table%bits, table%base)
      allocate(table%symbol(0:0), table%bits(0:0), table%base(0:0))
      table%symbol = s
      table%bits = 0_I8P
      table%base = 0_I8P
      table%accuracy = 0_I8P
   case(2_I8P)
      call fse_header(input, r, table, max_accuracy, is_right)
   case default
      if (.not.allocated(table%symbol)) is_right = .false.
   endselect
   endsubroutine sequence_table

   subroutine fse_header(input, r, table, max_accuracy, is_right)
   !< Read the distribution of an FSE table, and make it.
   integer(I1P),    intent(in)    :: input(:)     !< The input.
   type(forward),   intent(inout) :: r            !< The stream.
   type(fse_table), intent(inout) :: table        !< The table.
   integer(I8P),    intent(in)    :: max_accuracy !< The greatest accuracy.
   logical,         intent(inout) :: is_right     !< The distribution was right.
   integer(I8P)                   :: accuracy     !< Its accuracy.
   integer(I8P)                   :: remaining    !< Probability left.
   integer(I8P)                   :: freq(0:255)  !< Normalised frequencies.
   integer(I8P)                   :: symbols      !< Symbols read.
   integer(I8P)                   :: bits, v, lower, threshold, proba, repeat, i !< Of each.

   call fwd_read(input, r, 4_I8P, accuracy, is_right)
   accuracy = accuracy + 5_I8P
   if (.not.is_right .or. accuracy > max_accuracy) then
      is_right = .false.
      return
   endif
   remaining = ishft(1_I8P, accuracy)
   symbols = 0_I8P
   freq = 0_I8P
   do while (remaining > 0_I8P .and. symbols < 256_I8P)
      bits = highest_bit(remaining + 1_I8P) + 1_I8P
      call fwd_read(input, r, bits, v, is_right)
      if (.not.is_right) return
      lower = ishft(1_I8P, bits - 1_I8P) - 1_I8P
      threshold = ishft(1_I8P, bits) - 1_I8P - (remaining + 1_I8P)
      if (iand(v, lower) < threshold) then
         call fwd_rewind(r, 1_I8P)
         v = iand(v, lower)
      elseif (v > lower) then
         v = v - threshold
      endif
      proba = v - 1_I8P
      remaining = remaining - abs(proba)
      freq(symbols) = proba
      symbols = symbols + 1_I8P
      if (proba == 0_I8P) then
         call fwd_read(input, r, 2_I8P, repeat, is_right)
         do
            do i = 1_I8P, repeat
               if (symbols >= 256_I8P) exit
               freq(symbols) = 0_I8P
               symbols = symbols + 1_I8P
            enddo
            if (repeat /= 3_I8P .or. .not.is_right) exit
            call fwd_read(input, r, 2_I8P, repeat, is_right)
         enddo
      endif
   enddo
   call fwd_align(r)
   if (remaining /= 0_I8P .or. symbols >= 256_I8P .or. .not.is_right) then
      is_right = .false.
      return
   endif
   call fse_build(table, freq(0:symbols-1), symbols, accuracy, is_right)
   endsubroutine fse_header

   pure subroutine fse_build(table, freq, symbols, accuracy, is_right)
   !< Make an FSE table from a normalised distribution (-1: less than 1).
   type(fse_table), intent(inout) :: table       !< The table.
   integer(I8P),    intent(in)    :: freq(0:)    !< The distribution.
   integer(I8P),    intent(in)    :: symbols     !< Symbols.
   integer(I8P),    intent(in)    :: accuracy    !< Log2 of the states.
   logical,         intent(inout) :: is_right    !< The distribution was right.
   integer(I8P)                   :: n           !< States.
   integer(I8P)                   :: high        !< First state of the symbols below 1.
   integer(I8P)                   :: step, mask, pos, next !< The spreading.
   integer(I8P)                   :: desc(0:255) !< Next state of each symbol.
   integer(I8P)                   :: s, i        !< Counters.

   n = ishft(1_I8P, accuracy)
   if (allocated(table%symbol)) deallocate(table%symbol, table%bits, table%base)
   allocate(table%symbol(0:n-1_I8P), table%bits(0:n-1_I8P), table%base(0:n-1_I8P))
   table%accuracy = accuracy
   table%symbol = 0_I8P
   desc = 0_I8P
   high = n
   do s = 0_I8P, symbols - 1_I8P
      if (freq(s) == -1_I8P) then
         high = high - 1_I8P
         if (high < 0_I8P) then
            is_right = .false.
            return
         endif
         table%symbol(high) = s
         desc(s) = 1_I8P
      endif
   enddo
   step = ishft(n, -1) + ishft(n, -3) + 3_I8P
   mask = n - 1_I8P
   pos = 0_I8P
   do s = 0_I8P, symbols - 1_I8P
      if (freq(s) <= 0_I8P) cycle
      desc(s) = freq(s)
      do i = 1_I8P, freq(s)
         table%symbol(pos) = s
         do
            pos = iand(pos + step, mask)
            if (pos < high) exit
         enddo
      enddo
   enddo
   if (pos /= 0_I8P) then
      is_right = .false.
      return
   endif
   do i = 0_I8P, n - 1_I8P
      s = table%symbol(i)
      next = desc(s)
      desc(s) = desc(s) + 1_I8P
      table%bits(i) = accuracy - highest_bit(next)
      table%base(i) = ishft(next, table%bits(i)) - n
   enddo
   endsubroutine fse_build
endmodule hdfor_zstd
