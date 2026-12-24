!< HDFor, the kinds and the shapes of the data.
module hdfor_datatype
!< HDFor, the kinds and the shapes of the data (HDF5 File Format Specification 3.0, sections IV.A.2.b and IV.A.2.d).
!<
!< The shape of an array is kept as Fortran sees it: the first dimension is the one that varies fastest, the last of the file.
use hdfor_bytes, only : byte_cursor, byte_writer, UNDEFINED_ADDRESS
use hdfor_error, only : hdf5_error, text_of, HDF5_ERROR_FORMAT, HDF5_ERROR_UNSUPPORTED
use penf, only : I1P, I4P, I8P
implicit none
private
public :: data_shape
public :: element_type
public :: decode_shape
public :: decode_type
public :: encode_shape
public :: encode_type
public :: RANK_MAX

integer(I4P), parameter :: RANK_MAX = 7_I4P !< Largest rank read and written.

type :: element_type
   !< What an element is.
   character(16) :: name = ''         !< `R8P`, `R4P`, `I8P`, `I4P`, `I2P`, `I1P`, `text`; unsigned `U1P` to `U8P`; reals of
                                      !< 2 and 16 bytes `R2P`, `R16P`; or what HDFor does not read.
   integer(I8P)  :: n = 0_I8P         !< Its bytes.
   logical       :: is_known = .false. !< HDFor reads it.
   logical       :: is_big = .false.  !< The higher byte comes first.
   logical       :: is_unsigned = .false. !< An unsigned integer: written, the bits of a signed kind as they are; read, `U1P`...
   integer(I8P)  :: first = 0_I8P         !< Of an integer: its first bit in use (bit offset).
   integer(I8P)  :: used = 0_I8P          !< Of an integer: its bits in use (precision); 0, all of them. Read, the others are
                                          !< left out, and the sign extended (n-bit, and types such as H5T_STD_I16LE of 12 bits).
   logical       :: is_variable = .false. !< Text of variable length: each element tells where its bytes are, in the global heap.
   integer(I4P)  :: encoding = 0_I4P      !< Of text: 0, ASCII; 1, UTF-8.
   logical       :: is_enum = .false.     !< An enumeration: read as the integers of its base, its names in the message.
   logical       :: is_derived = .false.  !< Made of numbers that are read flattened: an array, opaque, a complex number.
   integer(I1P), allocatable :: message(:) !< The datatype message, of a class beyond the numbers and text: decoded by
                                           !< hdfor_types; written as it is.
endtype element_type

type :: data_shape
   !< The shape of an array.
   integer(I4P) :: rank = 0_I4P            !< Its rank.
   integer(I8P) :: dims(RANK_MAX) = 1_I8P  !< Its dimensions, the fastest first.
   integer(I8P) :: most(RANK_MAX) = 1_I8P  !< What they can grow to, `UNDEFINED_ADDRESS` if without limit.
   integer(I8P) :: n = 1_I8P               !< Its elements.
   logical      :: is_null = .false.       !< It has no elements and no shape.
   logical      :: has_most = .false.      !< What its dimensions can grow to is told (`most`): a dataset that grows.
endtype data_shape
contains
   subroutine decode_type(c, element, error)
   !< Decode a datatype message.
   type(byte_cursor),  intent(inout) :: c       !< Reader of the message.
   type(element_type), intent(out)   :: element !< What an element is.
   type(hdf5_error),   intent(inout) :: error   !< The error.
   integer(I8P)                      :: head    !< Version and class.
   integer(I8P)                      :: bits    !< Flags of the class.
   integer(I8P)                      :: first   !< First bit in use.
   integer(I8P)                      :: used    !< Bits in use.
   integer(I8P)                      :: layout(5) !< Exponent's place and size, mantissa's, bias.
   integer(I4P)                      :: class   !< Class of the type.

   head = c%get(1)
   bits = c%get(3)
   element%n = c%get(4)
   class = int(iand(head, 15_I8P), I4P)
   if (c%short .or. ishft(head, -4) < 1_I8P .or. ishft(head, -4) > 5_I8P) then
      call error%set(HDF5_ERROR_FORMAT, 'damaged file: a datatype', c%address)
      return
   endif
   element%is_big = btest(bits, 0)
   select case(class)
   case(0_I4P)
      first = c%get(2)
      used = c%get(2)
      element%name = 'integer'
      element%is_unsigned = .not.btest(bits, 3)
      if (element%is_unsigned) element%name = 'unsigned'
      if (used >= 1_I8P .and. first + used <= 8_I8P * element%n) then
         select case(element%n)
         case(1_I8P, 2_I8P, 4_I8P, 8_I8P) ! I1P to I8P; unsigned, U1P to U8P: read into the next wider kind (#4 D6)
            element%name = merge('U', 'I', element%is_unsigned)//achar(48 + int(element%n, I4P))//'P'
            element%is_known = .true.
            if (first > 0_I8P .or. used < 8_I8P * element%n) then ! fewer bits in use than the width
               element%first = first
               element%used = used
            endif
         endselect
      endif
   case(1_I4P)
      first = c%get(2)
      used = c%get(2)
      layout(1) = c%get(1)
      layout(2) = c%get(1)
      layout(3) = c%get(1)
      layout(4) = c%get(1)
      layout(5) = c%get(4)
      element%name = 'real'
      if (first == 0_I8P .and. used == 8_I8P * element%n .and. .not.btest(bits, 6) .and. ibits(bits, 4, 2) == 2_I8P .and. &
          ibits(bits, 8, 8) == used - 1_I8P) then
         if (element%n == 8_I8P .and. all(layout == [52_I8P, 11_I8P, 0_I8P, 52_I8P, 1023_I8P])) element%name = 'R8P'
         if (element%n == 4_I8P .and. all(layout == [23_I8P,  8_I8P, 0_I8P, 23_I8P,  127_I8P])) element%name = 'R4P'
         if (element%n == 2_I8P .and. all(layout == [10_I8P,  5_I8P, 0_I8P, 10_I8P,   15_I8P])) element%name = 'R2P'
         if (element%n == 16_I8P .and. all(layout == [112_I8P, 15_I8P, 0_I8P, 112_I8P, 16383_I8P])) element%name = 'R16P'
         element%is_known = element%name /= 'real'
      endif
   case(2_I4P) ! a time (seconds, as H5T_UNIX_D32 and D64): read as the signed integer of its width
      used = c%get(2)
      element%name = 'time'
      if ((element%n == 4_I8P .or. element%n == 8_I8P) .and. used == 8_I8P * element%n) then
         element%name = 'I'//achar(48 + int(element%n, I4P))//'P'
         element%is_known = .true.
      endif
   case(3_I4P)
      element%name = 'text'
      element%is_known = .true.
      element%is_big = .false.
      element%encoding = int(ibits(bits, 8, 4), I4P)
   case(4_I4P) ! a bitfield of whole bytes: its bits read as an unsigned integer
      first = c%get(2)
      used = c%get(2)
      element%name = 'bitfield'
      element%is_unsigned = .true.
      if (first == 0_I8P .and. used == 8_I8P * element%n) then
         select case(element%n)
         case(1_I8P, 2_I8P, 4_I8P, 8_I8P)
            element%name = 'U'//achar(48 + int(element%n, I4P))//'P'
            element%is_known = .true.
         endselect
      endif
   case(5_I4P)
      element%name = 'opaque'
   case(6_I4P)
      element%name = 'compound'
   case(7_I4P)
      element%name = 'reference'
   case(8_I4P)
      element%name = 'enumeration'
   case(9_I4P)
      element%name = 'variable-length'
      element%is_big = .false.
      if (iand(bits, 15_I8P) == 1_I8P) then ! text; its base, a byte, is not needed
         element%name = 'text'
         element%is_known = .true.
         element%is_variable = .true.
         element%encoding = int(ibits(bits, 8, 4), I4P)
      endif
   case(10_I4P)
      element%name = 'array'
   case(11_I4P)
      element%name = 'complex'
   case default
      element%name = 'unknown'
   endselect
   if (c%short .or. element%n < 1_I8P) call error%set(HDF5_ERROR_FORMAT, 'damaged file: a datatype', c%address)
   endsubroutine decode_type

   pure subroutine encode_type(w, element)
   !< Append the datatype message of a kind that HDFor writes: version 1, little-endian.
   type(byte_writer),  intent(inout) :: w       !< The message.
   type(element_type), intent(in)    :: element !< What an element is.

   if (allocated(element%message)) then ! a datatype of a class beyond the numbers and text, encoded by its maker
      call w%put_bytes(element%message, size(element%message, kind=I8P))
      return
   endif
   select case(element%name(1:1))
   case('I')
      call w%put(16_I8P, 1)                       ! version 1, class 0
      call w%put(merge(0_I8P, 8_I8P, element%is_unsigned), 3) ! unsigned, or signed
      call w%put(element%n, 4)
      call w%put(element%first, 2)                ! first bit
      call w%put(merge(element%used, 8_I8P * element%n, element%used > 0_I8P), 2) ! bits: fewer for n-bit (`nbit=`)
   case('R')
      call w%put(17_I8P, 1)                       ! version 1, class 1
      call w%put(32_I8P, 1)                       ! the first bit of the mantissa is not stored
      call w%put(8_I8P * element%n - 1_I8P, 1)    ! bit of the sign
      call w%put(0_I8P, 1)
      call w%put(element%n, 4)
      call w%put(0_I8P, 2)                        ! first bit
      call w%put(8_I8P * element%n, 2)            ! bits
      if (element%n == 16_I8P) then ! IEEE binary128
         call w%put(112_I8P, 1)
         call w%put(15_I8P, 1)
         call w%put(0_I8P, 1)
         call w%put(112_I8P, 1)
         call w%put(16383_I8P, 4)
      elseif (element%n == 8_I8P) then
         call w%put(52_I8P, 1)
         call w%put(11_I8P, 1)
         call w%put(0_I8P, 1)
         call w%put(52_I8P, 1)
         call w%put(1023_I8P, 4)
      else
         call w%put(23_I8P, 1)
         call w%put(8_I8P, 1)
         call w%put(0_I8P, 1)
         call w%put(23_I8P, 1)
         call w%put(127_I8P, 4)
      endif
   case default
      if (element%is_variable) then ! text of variable length: a sequence of bytes, as the library writes it
         call w%put(25_I8P, 1)                    ! version 1, class 9
         call w%put(1_I8P + 256_I8P * element%encoding, 3) ! text, ending at its length, ASCII or UTF-8
         call w%put(element%n, 4)
         call w%put(16_I8P, 1)                    ! its base: version 1, class 0
         call w%put(0_I8P, 3)                     ! unsigned, little-endian
         call w%put(1_I8P, 4)                     ! of 1 byte
         call w%put(0_I8P, 2)
         call w%put(8_I8P, 2)
      else
         call w%put(19_I8P, 1)                    ! version 1, class 3
         call w%put(2_I8P + 16_I8P * element%encoding, 3) ! padded with blanks, ASCII or UTF-8
         call w%put(element%n, 4)
      endif
   endselect
   endsubroutine encode_type

   subroutine decode_shape(c, lsize, shape_, error)
   !< Decode a dataspace message.
   type(byte_cursor), intent(inout) :: c       !< Reader of the message.
   integer(I4P),      intent(in)    :: lsize   !< Bytes of a length.
   type(data_shape),  intent(out)   :: shape_  !< The shape.
   type(hdf5_error),  intent(inout) :: error   !< The error.
   integer(I8P)                     :: version !< Version of the message.
   integer(I8P)                     :: rank    !< The rank.
   integer(I8P)                     :: kind    !< Scalar, simple or null.
   integer(I8P)                     :: flags   !< Flags of the message.
   integer(I4P)                     :: i       !< Counter.

   version = c%get(1)
   rank = c%get(1)
   flags = c%get(1)
   kind = min(1_I8P, rank)
   if (version == 2_I8P) then
      kind = c%get(1)
   else
      call c%skip(5_I8P)
   endif
   if (c%short .or. version < 1_I8P .or. version > 2_I8P .or. kind > 2_I8P .or. (kind /= 1_I8P .and. rank > 0_I8P)) then
      call error%set(HDF5_ERROR_FORMAT, 'damaged file: a dataspace', c%address)
      return
   endif
   if (rank > RANK_MAX) then
      call error%set(HDF5_ERROR_UNSUPPORTED, 'an array of rank '//text_of(rank), c%address)
      return
   endif
   shape_%rank = int(rank, I4P)
   do i = shape_%rank, 1_I4P, -1_I4P
      shape_%dims(i) = c%get(lsize)
      if (shape_%dims(i) < 0_I8P) c%short = .true.
   enddo
   shape_%most = shape_%dims
   if (btest(flags, 0)) then
      do i = shape_%rank, 1_I4P, -1_I4P
         shape_%most(i) = c%get_address(lsize) ! all the bits set, as in an address, means without limit
         if (shape_%most(i) /= UNDEFINED_ADDRESS .and. shape_%most(i) < shape_%dims(i)) c%short = .true.
      enddo
   endif
   shape_%is_null = kind == 2_I8P
   if (shape_%is_null) shape_%n = 0_I8P
   do i = 1_I4P, shape_%rank
      if (shape_%dims(i) > 0_I8P) then
         if (shape_%n > ishft(huge(1_I8P), -4) / shape_%dims(i)) c%short = .true. ! more elements than any file holds
      endif
      if (.not.c%short) shape_%n = shape_%n * shape_%dims(i)
   enddo
   if (c%short) call error%set(HDF5_ERROR_FORMAT, 'damaged file: a dataspace', c%address)
   endsubroutine decode_shape

   pure subroutine encode_shape(w, shape_)
   !< Append the dataspace message of a shape: version 2.
   type(byte_writer), intent(inout) :: w      !< The message.
   type(data_shape),  intent(in)    :: shape_ !< The shape.
   integer(I4P)                     :: i      !< Counter.

   call w%put(2_I8P, 1)
   call w%put(int(shape_%rank, I8P), 1)
   call w%put(merge(1_I8P, 0_I8P, shape_%has_most), 1) ! the dimensions it can grow to follow
   call w%put(int(min(1_I4P, shape_%rank), I8P), 1) ! scalar or simple
   do i = shape_%rank, 1_I4P, -1_I4P
      call w%put(shape_%dims(i), 8)
   enddo
   if (shape_%has_most) then
      do i = shape_%rank, 1_I4P, -1_I4P
         call w%put(shape_%most(i), 8) ! all the bits set: without limit
      enddo
   endif
   endsubroutine encode_shape
endmodule hdfor_datatype
