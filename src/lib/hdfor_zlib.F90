!< HDFor, the zlib streams of compressed chunks.
module hdfor_zlib
!< HDFor, the zlib streams of compressed chunks (RFC 1950): two bytes, a deflate stream, its Adler-32.
!<
!< The deflate stream is the work of zip-fortran (a dependency, fetched by fobis): this is the only module that calls it.
use hdfor_checksum, only : adler32
use zip_deflate, only : deflate
use zip_errors, only : zip_error
use zip_inflate, only : inflate
use zip_stream, only : array_source, byte_sink
use penf, only : I1P, I4P, I8P
implicit none
private
public :: zlib_compress
public :: zlib_decompress

type, extends(byte_sink) :: bounded_sink
   !< The caller's array, filled from the start: what does not fit is an error, not more memory.
   integer(I1P), pointer, contiguous :: bytes(:) => null() !< The array.
   integer(I8P)                      :: n = 0_I8P          !< Bytes written.
   contains
      procedure :: put => bounded_put !< Append bytes.
endtype bounded_sink
contains
   subroutine bounded_put(self, data, err)
   !< Append bytes to the array, if there is room.
   class(bounded_sink), intent(inout) :: self    !< The array.
   integer(I1P),        intent(in)    :: data(:) !< The bytes.
   type(zip_error),     intent(inout) :: err     !< The error.

   if (self%n + size(data, kind=I8P) > size(self%bytes, kind=I8P)) then
      call err%set(8, 'more bytes than expected')
      return
   endif
   self%bytes(self%n+1:self%n+size(data, kind=I8P)) = data
   self%n = self%n + size(data, kind=I8P)
   endsubroutine bounded_put

   subroutine zlib_compress(bytes, level, packed, n)
   !< Compress bytes into an array of the caller. If they do not fit, they are not worth compressing: `n` is 0.
   integer(I1P), target, contiguous, intent(in)    :: bytes(:)  !< The bytes.
   integer(I4P),                     intent(in)    :: level     !< 1, the fastest, to 9, the smallest.
   integer(I1P), target, contiguous, intent(inout) :: packed(:) !< The stream.
   integer(I8P),                     intent(out)   :: n         !< Its bytes, 0 if it does not fit.
   type(array_source)                              :: source    !< The bytes, for zip-fortran.
   type(bounded_sink)                              :: sink      !< The stream, for zip-fortran.
   type(zip_error)                                 :: failure   !< Its error.
   integer(I8P)                                    :: checksum  !< Adler-32 of the bytes.
   integer(I4P)                                    :: i         !< Counter.

   n = 0_I8P
   if (size(packed, kind=I8P) < 7_I8P) return
   packed(1) = 120_I1P ! deflate, a window of 32 kB
   packed(2) = -100_I1P ! no dictionary; makes the two bytes a multiple of 31
   source%data => bytes
   sink%bytes => packed(3:size(packed, kind=I8P)-4_I8P)
   call deflate(source, sink, level, failure)
   if (.not.failure%ok()) return
   checksum = adler32(bytes, size(bytes, kind=I8P))
   do i = 1_I4P, 4_I4P ! the higher byte first
      packed(2_I8P + sink%n + i) = byte_of(ibits(checksum, 32_I4P - 8_I4P * i, 8_I4P))
   enddo
   n = sink%n + 6_I8P
   endsubroutine zlib_compress

   subroutine zlib_decompress(packed, bytes, n, is_right)
   !< Decompress a stream into an array of the caller, and verify its checksum.
   integer(I1P), target, contiguous, intent(in)    :: packed(:) !< The stream.
   integer(I1P), target, contiguous, intent(inout) :: bytes(:)  !< The bytes.
   integer(I8P),                     intent(out)   :: n         !< How many.
   logical,                          intent(out)   :: is_right  !< The stream is sound and fits.
   type(array_source)                              :: source    !< The stream, for zip-fortran.
   type(bounded_sink)                              :: sink      !< The bytes, for zip-fortran.
   type(zip_error)                                 :: failure   !< Its error.
   integer(I8P)                                    :: last      !< Bytes of the stream.
   integer(I8P)                                    :: checksum  !< Adler-32 stored.
   integer(I4P)                                    :: head(2)   !< The first bytes.
   integer(I4P)                                    :: i         !< Counter.

   n = 0_I8P
   is_right = .false.
   last = size(packed, kind=I8P)
   if (last < 7_I8P) return
   head = iand(int(packed(1:2), I4P), 255_I4P)
   if (iand(head(1), 15_I4P) /= 8_I4P .or. btest(head(2), 5) .or. mod(256_I4P * head(1) + head(2), 31_I4P) /= 0_I4P) return
   source%data => packed(3:last-4_I8P)
   sink%bytes => bytes
   call inflate(source, sink, failure)
   if (.not.failure%ok()) return
   n = sink%n
   checksum = 0_I8P
   do i = 1_I4P, 4_I4P
      checksum = 256_I8P * checksum + iand(int(packed(last - 4_I8P + i), I8P), 255_I8P)
   enddo
   is_right = adler32(bytes, n) == checksum
   endsubroutine zlib_decompress

   pure function byte_of(value) result(byte)
   !< Return a value of 0 to 255 as the signed byte of the same bits.
   integer(I8P), intent(in) :: value !< The value.
   integer(I1P)             :: byte  !< The byte.

   byte = int(value - merge(256_I8P, 0_I8P, value > 127_I8P), I1P)
   endfunction byte_of
endmodule hdfor_zlib
