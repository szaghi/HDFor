!< HDFor, LZF decompression: the filter 32000 of h5py and PyTables.
module hdfor_lzf
!< HDFor, LZF decompression: the filter 32000 of h5py and PyTables.
!<
!< A stream of LZF (Marc Lehmann's liblzf) is a series of runs, each opened by a control byte: below 32, it is followed by that
!< many bytes plus one, copied as they are; else its top 3 bits are the length of a back reference less 2 (7: a byte follows that
!< adds to it), its low 5 bits the high bits of the distance less 1, and a byte follows with the low 8. The filter stores the
!< stream with no header: the size of the chunk is the third parameter of the filter, and the data size HDFor expects.
use penf, only : I1P, I8P
implicit none
private
public :: lzf_decompress
contains
   pure subroutine lzf_decompress(input, output, m, is_right)
   !< Decompress a stream of LZF into an array: is_right is false if the stream is damaged or does not fit.
   integer(I1P), intent(in)  :: input(:)  !< The stream.
   integer(I1P), intent(out) :: output(:) !< The data.
   integer(I8P), intent(out) :: m         !< Bytes of the data.
   logical,      intent(out) :: is_right  !< The stream was right.
   integer(I8P)              :: ip        !< Next byte of the stream.
   integer(I8P)              :: control   !< A control byte.
   integer(I8P)              :: length    !< Bytes of a run.
   integer(I8P)              :: back      !< Where a back reference starts.
   integer(I8P)              :: i         !< Counter.

   is_right = .false.
   m = 0_I8P
   ip = 1_I8P
   do while (ip <= size(input, kind=I8P))
      control = iand(int(input(ip), I8P), 255_I8P)
      ip = ip + 1_I8P
      if (control < 32_I8P) then ! a literal run
         length = control + 1_I8P
         if (ip + length - 1_I8P > size(input, kind=I8P) .or. m + length > size(output, kind=I8P)) return
         output(m+1:m+length) = input(ip:ip+length-1_I8P)
         ip = ip + length
         m = m + length
      else ! a back reference
         length = ishft(control, -5)
         back = m - ishft(iand(control, 31_I8P), 8) - 1_I8P
         if (length == 7_I8P) then
            if (ip > size(input, kind=I8P)) return
            length = length + iand(int(input(ip), I8P), 255_I8P)
            ip = ip + 1_I8P
         endif
         if (ip > size(input, kind=I8P)) return
         back = back - iand(int(input(ip), I8P), 255_I8P)
         ip = ip + 1_I8P
         length = length + 2_I8P
         if (back < 0_I8P .or. m + length > size(output, kind=I8P)) return
         do i = 1_I8P, length ! byte by byte: the reference may overlap what it writes
            output(m+i) = output(back+i)
         enddo
         m = m + length
      endif
   enddo
   is_right = .true.
   endsubroutine lzf_decompress
endmodule hdfor_lzf
