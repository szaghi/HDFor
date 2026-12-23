!< HDFor, szip decompression: the filter 4, Adaptive Entropy Coding (CCSDS 121.0-B) as libaec decodes it.
module hdfor_szip
!< HDFor, szip decompression: the filter 4, Adaptive Entropy Coding (CCSDS 121.0-B) as libaec decodes it.
!<
!< The HDF5 library opens a chunk with the bytes of its data (4, little-endian), then the stream. The filter's parameters: the
!< options (16 most significant byte first, 32 preprocessed by the nearest-neighbour predictor), the pixels of a block (8, 16
!< or 32), the bits of a pixel and the pixels of a scanline. Pixels of 32 and 64 bits are coded as bytes, those of each weight together; a
!< scanline that is not a whole number of blocks is padded to one. The samples come in blocks; a group of blocks (a reference
!< sample interval, as many as a scanline needs) opens, when preprocessed, with a sample as it is. Each block opens with an
!< identifier: a block of the lowest entropy (zero blocks, or the second extension), a split of k bits after a fundamental
!< sequence, or the samples as they are.
use penf, only : I1P, I4P, I8P
implicit none
private
public :: szip_decompress

integer(I8P), parameter :: OPTION_MSB = 16_I8P !< Samples of more than a byte, the most significant first.
integer(I8P), parameter :: OPTION_NN  = 32_I8P !< Preprocessed: the differences from the previous sample, mapped.
integer(I8P), parameter :: ROS = 5_I8P         !< Zero blocks up to the end of the segment, or of the interval.

type :: bit_reader
   !< The bits of a stream, the most significant first.
   integer(I8P) :: at = 0_I8P   !< Next bit, from 0.
   integer(I8P) :: n = 0_I8P    !< Bits of the stream.
   logical      :: short = .false. !< A read went past the end.
endtype bit_reader
contains
   subroutine szip_decompress(params, n_params, input, most, output, m, is_right)
   !< Decompress a chunk of the szip filter of the HDF5 library: is_right is false if the parameters are not those of szip or
   !< the stream is damaged.
   integer(I8P),              intent(in)  :: params(:) !< The parameters of the filter.
   integer(I4P),              intent(in)  :: n_params  !< How many.
   integer(I1P),              intent(in)  :: input(:)  !< The chunk.
   integer(I8P),              intent(in)  :: most      !< Most bytes of the data: no more is made of what the file says.
   integer(I1P), allocatable, intent(out) :: output(:) !< Its data.
   integer(I8P),              intent(out) :: m         !< Bytes of the data.
   logical,                   intent(out) :: is_right  !< The chunk was right.
   integer(I1P), allocatable              :: samples(:) !< The bytes of the samples, scanlines padded.
   integer(I1P), allocatable              :: packed(:)  !< Without the padding.
   integer(I8P)                           :: options   !< Options of the coding.
   integer(I8P)                           :: bpp       !< Bits of a pixel.
   integer(I8P)                           :: block     !< Samples of a block.
   integer(I8P)                           :: scanline  !< Pixels of a scanline.
   integer(I8P)                           :: bps       !< Bits of a sample.
   integer(I8P)                           :: width     !< Bytes of a sample.
   integer(I8P)                           :: rsi       !< Blocks of a reference sample interval.
   integer(I8P)                           :: wanted    !< Bytes of the data.
   integer(I8P)                           :: lines     !< Scanlines.
   integer(I8P)                           :: room      !< Bytes of the samples, padded.
   integer(I8P)                           :: got       !< Bytes of samples decoded.
   integer(I8P)                           :: line_bytes !< Bytes of a scanline.
   integer(I8P)                           :: padded    !< Bytes of a padded scanline.
   integer(I8P)                           :: i, j, w   !< Counters.
   integer(I4P)                           :: k         !< Counter.

   is_right = .false.
   m = 0_I8P
   if (n_params /= 4_I4P .or. size(input, kind=I8P) < 4_I8P) return
   options = params(1)
   block = params(2)
   bpp = params(3)
   scanline = params(4)
   if (all(block /= [8_I8P, 16_I8P, 32_I8P]) .or. bpp < 1_I8P .or. bpp > 64_I8P .or. scanline < 1_I8P) return
   if (bpp > 32_I8P .and. bpp /= 64_I8P) return
   wanted = 0_I8P
   do k = 0_I4P, 3_I4P
      wanted = ior(wanted, ishft(iand(int(input(1+k), I8P), 255_I8P), 8_I4P * k))
   enddo
   if (wanted > most) return
   bps = merge(8_I8P, bpp, bpp == 32_I8P .or. bpp == 64_I8P)
   width = merge(4_I8P, merge(2_I8P, 1_I8P, bps > 8_I8P), bps > 16_I8P)
   rsi = (scanline + block - 1_I8P) / block
   lines = (wanted / width + scanline - 1_I8P) / scanline
   room = wanted
   if (mod(scanline, block) /= 0_I8P) room = rsi * block * width * lines
   allocate(samples(room))
   call aec_decode(input(5:), bps, block, rsi, iand(options, OPTION_MSB) /= 0_I8P, iand(options, OPTION_NN) /= 0_I8P, &
                   samples, got, is_right)
   if (.not.is_right) return
   if (mod(scanline, block) /= 0_I8P) then ! the padding of each scanline left out
      line_bytes = scanline * width
      padded = rsi * block * width
      allocate(packed(lines * line_bytes))
      do i = 0_I8P, lines - 1_I8P
         packed(i*line_bytes+1:(i+1)*line_bytes) = samples(i*padded+1:i*padded+line_bytes)
      enddo
      call move_alloc(from=packed, to=samples)
      got = min(got, lines * line_bytes)
   endif
   is_right = got >= wanted
   if (.not.is_right) return
   m = wanted
   allocate(output(m))
   if (bpp == 32_I8P .or. bpp == 64_I8P) then ! the bytes of each weight together: back to their pixels
      w = bpp / 8_I8P
      do i = 0_I8P, m / w - 1_I8P
         do j = 0_I8P, w - 1_I8P
            output(i*w+j+1) = samples(j*(m/w)+i+1)
         enddo
      enddo
      output(m/w*w+1:m) = samples(m/w*w+1:m)
   else
      output = samples(1:m)
   endif
   endsubroutine szip_decompress

   function get(r, stream, n) result(v)
   !< Return the next n bits of the stream (n up to 32).
   type(bit_reader), intent(inout) :: r         !< The reader.
   integer(I1P),     intent(in)    :: stream(:) !< The stream.
   integer(I8P),     intent(in)    :: n         !< Bits.
   integer(I8P)                    :: v         !< Them.
   integer(I8P)                    :: i         !< Counter.
   integer(I8P)                    :: byte      !< A byte of the stream.

   v = 0_I8P
   if (r%at + n > r%n) then
      r%short = .true.
      return
   endif
   do i = 1_I8P, n
      byte = iand(int(stream(r%at / 8_I8P + 1_I8P), I8P), 255_I8P)
      v = ior(ishft(v, 1), iand(ishft(byte, -(7_I8P - mod(r%at, 8_I8P))), 1_I8P))
      r%at = r%at + 1_I8P
   enddo
   endfunction get

   function get_fs(r, stream) result(v)
   !< Return the next fundamental sequence: the zeros before a one.
   type(bit_reader), intent(inout) :: r         !< The reader.
   integer(I1P),     intent(in)    :: stream(:) !< The stream.
   integer(I8P)                    :: v         !< The zeros.
   integer(I8P)                    :: byte      !< A byte of the stream.

   v = 0_I8P
   do
      if (r%at >= r%n) then
         r%short = .true.
         return
      endif
      byte = iand(int(stream(r%at / 8_I8P + 1_I8P), I8P), 255_I8P)
      if (mod(r%at, 8_I8P) == 0_I8P .and. byte == 0_I8P .and. r%at + 8_I8P <= r%n) then ! a byte of zeros at once
         v = v + 8_I8P
         r%at = r%at + 8_I8P
         cycle
      endif
      r%at = r%at + 1_I8P
      if (btest(byte, int(7_I8P - mod(r%at - 1_I8P, 8_I8P), I4P))) exit
      v = v + 1_I8P
   enddo
   endfunction get_fs

   subroutine aec_decode(stream, bps, block, rsi, is_msb, is_preprocessed, out, got, is_right)
   !< Decode a stream of Adaptive Entropy Coding into the bytes of its samples, unsigned.
   integer(I1P), intent(in)    :: stream(:)       !< The stream.
   integer(I8P), intent(in)    :: bps             !< Bits of a sample.
   integer(I8P), intent(in)    :: block           !< Samples of a block.
   integer(I8P), intent(in)    :: rsi             !< Blocks of a reference sample interval.
   logical,      intent(in)    :: is_msb          !< Samples of more than a byte, the most significant first.
   logical,      intent(in)    :: is_preprocessed !< The differences from the previous sample, mapped.
   integer(I1P), intent(inout) :: out(:)          !< The bytes of the samples.
   integer(I8P), intent(out)   :: got             !< Bytes written.
   logical,      intent(out)   :: is_right        !< The stream was right.
   type(bit_reader)            :: r               !< Reader of the stream.
   integer(I8P), allocatable   :: interval(:)     !< The samples of an interval, as coded.
   integer(I8P)                :: id_len          !< Bits of an identifier.
   integer(I8P)                :: id              !< An identifier.
   integer(I8P)                :: width           !< Bytes of a sample.
   integer(I8P)                :: used            !< Samples of the interval decoded.
   integer(I8P)                :: ref             !< The block opens with a reference sample.
   integer(I8P)                :: k               !< Bits of a split.
   integer(I8P)                :: fs              !< A fundamental sequence.
   integer(I8P)                :: zeros           !< Zero blocks.
   integer(I8P)                :: d1              !< A value of the second extension.
   integer(I8P)                :: i, s, mm, b     !< Counters.
   integer(I8P)                :: table(0:181)    !< The second extension: for each value, its sum and where its row starts.
   integer(I8P)                :: samples_max     !< Samples the output holds.

   is_right = .false.
   got = 0_I8P
   r%n = 8_I8P * size(stream, kind=I8P)
   id_len = merge(5_I8P, merge(4_I8P, 3_I8P, bps > 8_I8P), bps > 16_I8P)
   width = merge(4_I8P, merge(2_I8P, 1_I8P, bps > 8_I8P), bps > 16_I8P)
   samples_max = size(out, kind=I8P) / width
   allocate(interval(rsi * block))
   k = 0_I8P
   do i = 0_I8P, 12_I8P ! the table of the second extension, as libaec makes it
      mm = k
      do s = 0_I8P, i
         table(2_I8P*k) = i
         table(2_I8P*k+1_I8P) = mm
         k = k + 1_I8P
      enddo
   enddo
   used = 0_I8P
   do while (got / width + used < samples_max) ! as libaec: until the output is full (the stream may hold padding after)
      ref = 0_I8P
      if (is_preprocessed .and. used == 0_I8P) ref = 1_I8P
      id = get(r, stream, id_len)
      if (r%short) exit ! the stream ends here
      if (id == 0_I8P) then ! the lowest entropy
         b = get(r, stream, 1_I8P)
         if (ref == 1_I8P) call push(get(r, stream, bps))
         if (b == 1_I8P) then ! the second extension
            i = ref
            do while (i < block)
               mm = get_fs(r, stream)
               if (r%short .or. mm > 90_I8P) return
               d1 = mm - table(2_I8P*mm+1_I8P)
               if (mod(i, 2_I8P) == 0_I8P) then
                  call push(table(2_I8P*mm) - d1)
                  i = i + 1_I8P
               endif
               call push(d1)
               i = i + 1_I8P
            enddo
         else ! zero blocks
            fs = get_fs(r, stream)
            zeros = fs + 1_I8P
            if (zeros == ROS) then
               b = used / block
               zeros = min(rsi - b, 64_I8P - mod(b, 64_I8P))
            elseif (zeros > ROS) then
               zeros = zeros - 1_I8P
            endif
            if (zeros * block - ref > rsi * block - used) return
            do i = 1_I8P, zeros * block - ref
               call push(0_I8P)
            enddo
         endif
      elseif (id == ishft(1_I8P, id_len) - 1_I8P) then ! the samples as they are
         do i = 1_I8P, block
            call push(get(r, stream, bps))
         enddo
      else ! a split: a fundamental sequence, then k bits
         k = id - 1_I8P
         if (ref == 1_I8P) call push(get(r, stream, bps))
         s = used
         do i = 1_I8P, block - ref
            call push(ishft(get_fs(r, stream), k))
         enddo
         if (k > 0_I8P) then
            do i = 1_I8P, block - ref
               interval(s+i) = interval(s+i) + get(r, stream, k)
            enddo
         endif
      endif
      if (r%short) return
      if (used == rsi * block) call flush_interval
   enddo
   if (used > 0_I8P) call flush_interval
   is_right = .true.
   contains
      subroutine push(v)
      !< Append a sample, as coded, to the interval.
      integer(I8P), intent(in) :: v !< The sample.

      if (used < rsi * block) then
         used = used + 1_I8P
         interval(used) = v
      else
         r%short = .true.
      endif
      endsubroutine push

      subroutine flush_interval()
      !< Write the samples of the interval, the preprocessing undone.
      integer(I8P) :: data  !< The last sample.
      integer(I8P) :: xmax  !< The greatest sample.
      integer(I8P) :: med   !< Half of it.
      integer(I8P) :: d     !< A difference, mapped.
      integer(I8P) :: half  !< Its half, rounded up.
      integer(I8P) :: mask  !< The greatest sample, or 0.
      integer(I8P) :: j     !< Counter.

      xmax = ishft(1_I8P, bps) - 1_I8P
      if (is_preprocessed) then
         data = interval(1)
         call put(data)
         med = xmax / 2_I8P + 1_I8P
         do j = 2_I8P, used
            d = interval(j)
            half = ishft(d, -1) + iand(d, 1_I8P)
            mask = merge(xmax, 0_I8P, iand(data, med) /= 0_I8P)
            if (half <= ieor(mask, data)) then
               if (iand(d, 1_I8P) == 0_I8P) then
                  data = data + ishft(d, -1)
               else
                  data = data - ishft(d, -1) - 1_I8P
               endif
            else
               data = ieor(mask, d)
            endif
            data = iand(data, xmax)
            call put(data)
         enddo
      else
         do j = 1_I8P, used
            call put(iand(interval(j), xmax))
         enddo
      endif
      used = 0_I8P
      endsubroutine flush_interval

      subroutine put(v)
      !< Write a sample into the output, in its byte order.
      integer(I8P), intent(in) :: v !< The sample.
      integer(I8P)             :: q !< Counter.
      integer(I8P)             :: byte !< A byte of it.

      if (got + width > size(out, kind=I8P)) return
      do q = 0_I8P, width - 1_I8P
         if (is_msb) then
            byte = ibits(v, 8_I4P * int(width - 1_I8P - q, I4P), 8_I4P)
         else
            byte = ibits(v, 8_I4P * int(q, I4P), 8_I4P)
         endif
         if (byte > 127_I8P) byte = byte - 256_I8P
         out(got+q+1_I8P) = int(byte, I1P)
      enddo
      got = got + width
      endsubroutine put
   endsubroutine aec_decode
endmodule hdfor_szip
