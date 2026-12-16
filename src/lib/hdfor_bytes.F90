!< HDFor, values to and from bytes.
module hdfor_bytes
!< HDFor, values to and from bytes.
!<
!< `byte_cursor` decodes a block of metadata, `byte_writer` encodes one. The numbers of HDF5's metadata are little-endian and
!< unsigned; they are kept in 64-bit signed integers. A cursor never reads past its block: it returns zeros and raises
!< `short`, which the caller checks once, at the end.
use penf, only : I1P, I2P, I4P, I8P, R4P, R8P
implicit none
private
public :: byte_cursor
public :: byte_writer
public :: is_host_little
public :: swap_bytes
public :: to_i1p
public :: UNDEFINED_ADDRESS

integer(I8P), parameter :: UNDEFINED_ADDRESS = -1_I8P !< The address of what is not in the file: all the bits set.

type :: byte_cursor
   !< A block of bytes, read from the start on.
   integer(I1P), pointer, contiguous :: b(:) => null() !< The block.
   integer(I8P)                      :: n = 0_I8P      !< Bytes of the block.
   integer(I8P)                      :: at = 0_I8P     !< Bytes read.
   integer(I8P)                      :: address = 0_I8P !< Address of the block in the file.
   logical                           :: short = .false. !< More bytes were asked than the block has.
   integer(I4P)                      :: slot = 0_I4P    !< Where the context keeps the block.
   contains
      procedure, pass(self) :: get       !< Return the next unsigned integer.
      procedure, pass(self) :: get_address !< Return the next address, or `UNDEFINED_ADDRESS`.
      procedure, pass(self) :: get_text  !< Return the next bytes as text.
      procedure, pass(self) :: is_text   !< Return true if the next bytes are a text, and skip them.
      procedure, pass(self) :: left      !< Return the number of bytes not read yet.
      procedure, pass(self) :: skip      !< Skip bytes.
endtype byte_cursor

type :: byte_writer
   !< A growing block of bytes.
   integer(I1P), allocatable :: b(:)      !< The bytes, the first `n` in use.
   integer(I8P)              :: n = 0_I8P !< Bytes in use.
   contains
      procedure, pass(self) :: align     !< Append zeros up to a multiple of a number of bytes.
      procedure, pass(self) :: pad       !< Append zeros up to a number of bytes.
      procedure, pass(self) :: patch     !< Overwrite an unsigned integer.
      procedure, pass(self) :: put       !< Append an unsigned integer.
      procedure, pass(self) :: put_bytes !< Append bytes.
      procedure, pass(self) :: put_text  !< Append text.
      procedure, pass(self) :: reserve   !< Make room for more bytes.
endtype byte_writer

interface swap_bytes
   !< Reverse the bytes of each element of an array.
   module procedure swap_I1P, swap_I2P, swap_I4P, swap_I8P, swap_R4P, swap_R8P
endinterface swap_bytes
contains
   ! reading
   function get(self, n) result(value)
   !< Return the next unsigned integer of `n` bytes, 1 to 8. One of 8 bytes above 2^63 - 1 comes out negative.
   class(byte_cursor), intent(inout) :: self  !< The cursor.
   integer(I4P),       intent(in)    :: n     !< Bytes of the integer.
   integer(I8P)                      :: value !< The integer.
   integer(I4P)                      :: i     !< Counter.

   value = 0_I8P
   if (self%at + n > self%n .or. n < 0_I4P) then
      self%short = .true.
      self%at = self%n
      return
   endif
   do i = n, 1_I4P, -1_I4P
      value = ior(ishft(value, 8), iand(int(self%b(self%at + i), I8P), 255_I8P))
   enddo
   self%at = self%at + n
   endfunction get

   function get_address(self, n) result(value)
   !< Return the next address of `n` bytes; all the bits set is `UNDEFINED_ADDRESS`, whatever `n`.
   class(byte_cursor), intent(inout) :: self  !< The cursor.
   integer(I4P),       intent(in)    :: n     !< Bytes of the address.
   integer(I8P)                      :: value !< The address.

   value = self%get(n)
   if (n < 8_I4P .and. n > 0_I4P) then
      if (value == ishft(1_I8P, 8_I4P * n) - 1_I8P) value = UNDEFINED_ADDRESS
   endif
   endfunction get_address

   function get_text(self, n) result(text)
   !< Return the next `n` bytes as text.
   class(byte_cursor), intent(inout) :: self !< The cursor.
   integer(I8P),       intent(in)    :: n    !< Number of bytes.
   character(:), allocatable         :: text !< The text.
   integer(I8P)                      :: i    !< Counter.

   if (n < 0_I8P .or. n > self%n - self%at) then
      self%short = .true.
      self%at = self%n
      text = ''
      return
   endif
   allocate(character(n) :: text)
   do i = 1_I8P, n
      text(i:i) = achar(iand(int(self%b(self%at + i), I4P), 255_I4P))
   enddo
   self%at = self%at + n
   endfunction get_text

   function is_text(self, text)
   !< Return true if the next bytes are a text, and skip as many.
   class(byte_cursor), intent(inout) :: self    !< The cursor.
   character(*),       intent(in)    :: text    !< The text.
   logical                           :: is_text !< The next bytes are the text.
   integer(I4P)                      :: i       !< Counter.

   is_text = .false.
   if (self%at + len(text) > self%n) then
      self%short = .true.
      self%at = self%n
      return
   endif
   is_text = .true.
   do i = 1_I4P, len(text, kind=I4P)
      if (iand(int(self%b(self%at + i), I4P), 255_I4P) /= iachar(text(i:i))) is_text = .false.
   enddo
   self%at = self%at + len(text)
   endfunction is_text

   pure function left(self)
   !< Return the number of bytes not read yet.
   class(byte_cursor), intent(in) :: self !< The cursor.
   integer(I8P)                   :: left !< Bytes left.

   left = self%n - self%at
   endfunction left

   pure subroutine skip(self, n)
   !< Skip bytes.
   class(byte_cursor), intent(inout) :: self !< The cursor.
   integer(I8P),       intent(in)    :: n    !< Number of bytes.

   if (n < 0_I8P .or. n > self%n - self%at) then
      self%short = .true.
      self%at = self%n
   else
      self%at = self%at + n
   endif
   endsubroutine skip

   ! writing
   pure subroutine reserve(self, n)
   !< Make room for `n` more bytes; the room doubles, so that appending one by one costs little.
   class(byte_writer), intent(inout) :: self     !< The writer.
   integer(I8P),       intent(in)    :: n        !< Bytes to append.
   integer(I1P), allocatable         :: grown(:) !< The larger block.

   if (.not.allocated(self%b)) allocate(self%b(max(256_I8P, n)))
   if (self%n + n > size(self%b, kind=I8P)) then
      allocate(grown(max(2_I8P * size(self%b, kind=I8P), self%n + n)))
      grown(1:self%n) = self%b(1:self%n)
      call move_alloc(from=grown, to=self%b)
   endif
   endsubroutine reserve

   pure subroutine put(self, value, n)
   !< Append an unsigned integer of `n` bytes, 1 to 8.
   class(byte_writer), intent(inout) :: self  !< The writer.
   integer(I8P),       intent(in)    :: value !< The integer.
   integer(I4P),       intent(in)    :: n     !< Bytes of the integer.

   call self%reserve(int(n, I8P))
   self%n = self%n + n
   call self%patch(self%n - n, value, n)
   endsubroutine put

   pure subroutine patch(self, at, value, n)
   !< Overwrite an unsigned integer of `n` bytes after the first `at` bytes.
   class(byte_writer), intent(inout) :: self  !< The writer.
   integer(I8P),       intent(in)    :: at    !< Bytes before the integer.
   integer(I8P),       intent(in)    :: value !< The integer.
   integer(I4P),       intent(in)    :: n     !< Bytes of the integer.
   integer(I4P)                      :: i     !< Counter.

   do i = 0_I4P, n - 1_I4P
      self%b(at + 1_I8P + i) = to_i1p(ibits(value, 8_I4P * i, 8_I4P))
   enddo
   endsubroutine patch

   pure subroutine put_bytes(self, bytes, n)
   !< Append bytes.
   class(byte_writer), intent(inout) :: self     !< The writer.
   integer(I8P),       intent(in)    :: n        !< Number of bytes.
   integer(I1P),       intent(in)    :: bytes(n) !< The bytes.

   call self%reserve(n)
   self%b(self%n+1:self%n+n) = bytes(1:n)
   self%n = self%n + n
   endsubroutine put_bytes

   pure subroutine put_text(self, text)
   !< Append the bytes of a text.
   class(byte_writer), intent(inout) :: self !< The writer.
   character(*),       intent(in)    :: text !< The text.
   integer(I8P)                      :: i    !< Counter.

   call self%reserve(len(text, kind=I8P))
   do i = 1_I8P, len(text, kind=I8P)
      self%b(self%n + i) = to_i1p(int(ichar(text(i:i)), I8P))
   enddo
   self%n = self%n + len(text, kind=I8P)
   endsubroutine put_text

   pure subroutine pad(self, n)
   !< Append zeros until the block has `n` bytes.
   class(byte_writer), intent(inout) :: self !< The writer.
   integer(I8P),       intent(in)    :: n    !< Bytes wanted.

   if (n <= self%n) return
   call self%reserve(n - self%n)
   self%b(self%n+1:n) = 0_I1P
   self%n = n
   endsubroutine pad

   pure subroutine align(self, n)
   !< Append zeros until the block has a multiple of `n` bytes.
   class(byte_writer), intent(inout) :: self !< The writer.
   integer(I8P),       intent(in)    :: n    !< The multiple.

   call self%pad((self%n + n - 1_I8P) / n * n)
   endsubroutine align

   ! bytes
   elemental function to_i1p(value) result(byte)
   !< Return a value of 0 to 255 as the signed byte of the same bits.
   integer(I8P), intent(in) :: value !< The value.
   integer(I1P)             :: byte  !< The byte.

   if (value > 127_I8P) then
      byte = int(value - 256_I8P, I1P)
   else
      byte = int(value, I1P)
   endif
   endfunction to_i1p

   pure function is_host_little()
   !< Return true on a little-endian machine.
   logical      :: is_host_little !< The lower byte comes first.
   integer(I1P) :: bytes(4)       !< Bytes of an integer.

   bytes = transfer(1_I4P, bytes)
   is_host_little = bytes(1) == 1_I1P
   endfunction is_host_little

   pure subroutine swap_I1P(x, n)
   !< One byte has no order: nothing to do.
   integer(I8P), intent(in)    :: n    !< Number of elements.
   integer(I1P), intent(inout) :: x(n) !< The array.

   if (n < 0_I8P) x = x
   endsubroutine swap_I1P

   pure subroutine swap_I2P(x, n)
   !< Reverse the bytes of each element, kind I2P.
   integer(I8P), intent(in)    :: n    !< Number of elements.
   integer(I2P), intent(inout) :: x(n) !< The array.
   integer(I8P)                :: i    !< Counter.

   do i = 1_I8P, n
      x(i) = ior(ishft(x(i), 8), ibits(x(i), 8, 8))
   enddo
   endsubroutine swap_I2P

   pure subroutine swap_I4P(x, n)
   !< Reverse the bytes of each element, kind I4P.
   integer(I8P), intent(in)    :: n    !< Number of elements.
   integer(I4P), intent(inout) :: x(n) !< The array.
   integer(I8P)                :: i    !< Counter.

   do i = 1_I8P, n
      x(i) = reversed_I4P(x(i))
   enddo
   endsubroutine swap_I4P

   pure subroutine swap_I8P(x, n)
   !< Reverse the bytes of each element, kind I8P.
   integer(I8P), intent(in)    :: n    !< Number of elements.
   integer(I8P), intent(inout) :: x(n) !< The array.
   integer(I8P)                :: i    !< Counter.

   do i = 1_I8P, n
      x(i) = reversed_I8P(x(i))
   enddo
   endsubroutine swap_I8P

   pure subroutine swap_R4P(x, n)
   !< Reverse the bytes of each element, kind R4P.
   integer(I8P), intent(in)    :: n    !< Number of elements.
   real(R4P),    intent(inout) :: x(n) !< The array.
   integer(I8P)                :: i    !< Counter.

   do i = 1_I8P, n
      x(i) = transfer(reversed_I4P(transfer(x(i), 1_I4P)), x(i))
   enddo
   endsubroutine swap_R4P

   pure subroutine swap_R8P(x, n)
   !< Reverse the bytes of each element, kind R8P.
   integer(I8P), intent(in)    :: n    !< Number of elements.
   real(R8P),    intent(inout) :: x(n) !< The array.
   integer(I8P)                :: i    !< Counter.

   do i = 1_I8P, n
      x(i) = transfer(reversed_I8P(transfer(x(i), 1_I8P)), x(i))
   enddo
   endsubroutine swap_R8P

   elemental function reversed_I4P(x) result(y)
   !< Return the bytes of an integer in reverse order, kind I4P.
   integer(I4P), intent(in) :: x !< The integer.
   integer(I4P)             :: y !< The reversed one.

   y = ior(ior(ishft(x, 24), ishft(ibits(x, 8, 8), 16)), ior(ishft(ibits(x, 16, 8), 8), ibits(x, 24, 8)))
   endfunction reversed_I4P

   elemental function reversed_I8P(x) result(y)
   !< Return the bytes of an integer in reverse order, kind I8P.
   integer(I8P), intent(in) :: x !< The integer.
   integer(I8P)             :: y !< The reversed one.
   integer(I4P)             :: i !< Counter.

   y = 0_I8P
   do i = 0_I4P, 7_I4P
      y = ior(ishft(y, 8), ibits(x, 8_I4P * i, 8))
   enddo
   endfunction reversed_I8P
endmodule hdfor_bytes
