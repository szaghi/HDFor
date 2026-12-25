!< HDFor, the headers of the objects and their messages.
module hdfor_header
!< HDFor, the headers of the objects and their messages (HDF5 File Format Specification 3.0, section IV.A).
!<
!< A header is a list of messages, in one block or more. `read_header` gathers the messages of all its blocks, in either
!< version of the format; what a message says is for who asks for it.
use hdfor_bytes, only : byte_cursor, byte_writer
use hdfor_context, only : hdf5_context
use hdfor_error, only : hdf5_error, text_of, HDF5_ERROR_FORMAT, HDF5_ERROR_UNSUPPORTED
use penf, only : I1P, I4P, I8P
implicit none
private
public :: object_header
public :: read_header
public :: MESSAGE_ATTRIBUTE, MESSAGE_ATTRIBUTE_INFO, MESSAGE_CONTINUATION, MESSAGE_DATASPACE, MESSAGE_DATATYPE
public :: MESSAGE_EXTERNAL, MESSAGE_FILL, MESSAGE_FILL_OLD, MESSAGE_FILTERS, MESSAGE_GROUP_INFO, MESSAGE_LAYOUT
public :: MESSAGE_LINK, MESSAGE_LINK_INFO, MESSAGE_SYMBOL_TABLE

integer(I4P), parameter :: MESSAGE_DATASPACE      = 1_I4P  !< The shape of a dataset.
integer(I4P), parameter :: MESSAGE_LINK_INFO      = 2_I4P  !< Where the links of a group are.
integer(I4P), parameter :: MESSAGE_DATATYPE       = 3_I4P  !< The kind of a dataset.
integer(I4P), parameter :: MESSAGE_FILL_OLD       = 4_I4P  !< The fill value, old form.
integer(I4P), parameter :: MESSAGE_FILL           = 5_I4P  !< The fill value.
integer(I4P), parameter :: MESSAGE_LINK           = 6_I4P  !< A link of a group.
integer(I4P), parameter :: MESSAGE_EXTERNAL       = 7_I4P  !< Data in other files.
integer(I4P), parameter :: MESSAGE_LAYOUT         = 8_I4P  !< Where the data are.
integer(I4P), parameter :: MESSAGE_BOGUS          = 9_I4P  !< Kept by the format for its tests: no reader understands it.
integer(I4P), parameter :: MESSAGE_GROUP_INFO     = 10_I4P !< Constants of a group.
integer(I4P), parameter :: MESSAGE_FILTERS        = 11_I4P !< The filters of the chunks.
integer(I4P), parameter :: MESSAGE_ATTRIBUTE      = 12_I4P !< An attribute.
integer(I4P), parameter :: MESSAGE_CONTINUATION   = 16_I4P !< Another block of the header.
integer(I4P), parameter :: MESSAGE_SYMBOL_TABLE   = 17_I4P !< The B-tree and the heap of an old group.
integer(I4P), parameter :: MESSAGE_ATTRIBUTE_INFO = 21_I4P !< Where the attributes of an object are.
integer(I4P), parameter :: MESSAGE_LAST           = 24_I4P !< The last type of the specification (metadata cache image).
integer(I4P), parameter :: BLOCKS_MAX = 65536_I4P          !< Most blocks of a header: a loop of blocks ends.

type :: header_message
   !< A message.
   integer(I4P) :: kind = 0_I4P            !< What it is.
   logical      :: is_shared = .false.     !< It is kept elsewhere: the bytes tell where.
   integer(I4P) :: flags = 0_I4P           !< Its flags, as the file has them.
   integer(I8P) :: at = 0_I8P              !< Bytes before it in the header's.
   integer(I8P) :: n = 0_I8P               !< Its bytes.
   integer(I8P) :: address = 0_I8P         !< Its address in the file.
endtype header_message

type :: object_header
   !< The messages of an object.
   integer(I8P)                      :: address = 0_I8P  !< Address of the header.
   integer(I4P)                      :: version = 0_I4P  !< Its version: 1 or 2.
   integer(I8P)                      :: first = 0_I8P    !< Bytes of its first block, from its address (checksum included).
   integer(I8P)                      :: links = 1_I8P    !< Hard links to the object, as a header of version 1 tells them.
   integer(I8P)                      :: mtime = -1_I8P   !< When it was changed, if a header of version 2 keeps its times.
   integer(I4P)                      :: messages_number = 0_I4P !< Messages.
   type(header_message), allocatable :: messages(:)      !< The messages.
   type(byte_writer)                 :: bytes            !< Their bytes, one after the other.
   contains
      procedure, pass(self) :: cursor => header_cursor !< Return the reader of a message.
      procedure, pass(self) :: find   => header_find   !< Return the first message of a kind.
endtype object_header
contains
   function header_find(self, kind) result(i)
   !< Return the index of the first message of a kind, 0 if there is none.
   class(object_header), intent(in) :: self !< The header.
   integer(I4P),         intent(in) :: kind !< What to look for.
   integer(I4P)                     :: i    !< Index of the message.

   do i = 1_I4P, self%messages_number
      if (self%messages(i)%kind == kind) return
   enddo
   i = 0_I4P
   endfunction header_find

   subroutine header_cursor(self, i, cursor)
   !< Return the reader of a message. The header must outlive it, and be a target.
   class(object_header), intent(in), target :: self   !< The header.
   integer(I4P),         intent(in)         :: i      !< Index of the message.
   type(byte_cursor),    intent(out)        :: cursor !< Its reader.

   cursor%b => self%bytes%b(self%messages(i)%at+1:self%messages(i)%at+self%messages(i)%n)
   cursor%n = self%messages(i)%n
   cursor%address = self%messages(i)%address
   endsubroutine header_cursor

   subroutine append(header, kind, flags, c, n, error)
   !< Append to a header the message that a cursor is at, and move the cursor after it.
   type(object_header), intent(inout) :: header   !< The header.
   integer(I4P),        intent(in)    :: kind     !< What the message is.
   integer(I8P),        intent(in)    :: flags    !< Its flags.
   type(byte_cursor),   intent(inout) :: c        !< Reader of the block, at the message's data.
   integer(I8P),        intent(in)    :: n        !< Bytes of the data.
   type(hdf5_error),    intent(inout) :: error    !< The error.
   type(header_message), allocatable  :: grown(:) !< The longer list.

   if (n < 0_I8P .or. n > c%left() .or. c%short) then
      call error%set(HDF5_ERROR_FORMAT, 'damaged file: a message of an object header is cut', c%address + c%at)
      return
   endif
   if (.not.allocated(header%messages)) allocate(header%messages(16))
   if (header%messages_number == size(header%messages)) then
      allocate(grown(2*size(header%messages)))
      grown(1:header%messages_number) = header%messages(1:header%messages_number)
      call move_alloc(from=grown, to=header%messages)
   endif
   header%messages_number = header%messages_number + 1_I4P
   associate(message => header%messages(header%messages_number))
      message%kind = kind
      message%is_shared = btest(flags, 1)
      message%flags = int(flags, I4P)
      message%at = header%bytes%n
      message%n = n
      message%address = c%address + c%at
   endassociate
   if (n > 0_I8P) call header%bytes%put_bytes(c%b(c%at+1:c%at+n), n)
   call c%skip(n)
   endsubroutine append

   subroutine read_header(context, address, header, error)
   !< Read the header of an object.
   type(hdf5_context),  intent(inout) :: context !< The file.
   integer(I8P),        intent(in)    :: address !< Address of the header.
   type(object_header), intent(out)   :: header  !< The header.
   type(hdf5_error),    intent(inout) :: error   !< The error.
   type(byte_cursor)                  :: c       !< Reader of the block.

   header%address = address
   call header%bytes%reserve(1_I8P)
   call context%peek(address, 512_I8P, c, error)
   if (error%failed()) return
   if (c%is_text('OHDR')) then
      call read_header_2(context, address, header, error)
   else
      call read_header_1(context, address, header, error)
   endif
   if (.not.error%failed()) call refuse_unknown(context, header, error)
   endsubroutine read_header

   subroutine refuse_unknown(context, header, error)
   !< Refuse an object whose header holds a message of a type no reader understands (type 9, which the format keeps for its
   !< tests, or a type past those of the specification), when the message's flags say so: bit 7, no reader opens the object;
   !< bit 3, no reader that may change the file. Without those bits the message is skipped (Object Header Messages, Header
   !< Message Flags).
   type(hdf5_context),  intent(in)    :: context !< The file.
   type(object_header), intent(in)    :: header  !< The header.
   type(hdf5_error),    intent(inout) :: error   !< The error.
   integer(I4P)                       :: i       !< Counter.

   do i = 1_I4P, header%messages_number
      associate(message => header%messages(i))
         if (message%kind /= MESSAGE_BOGUS .and. message%kind <= MESSAGE_LAST) cycle
         if (btest(message%flags, 7) .or. (btest(message%flags, 3) .and. context%is_for_change)) then
            call error%set(HDF5_ERROR_UNSUPPORTED, 'an object with a message of type '//text_of(int(message%kind, I8P))// &
                           ' that a reader must understand to open it', message%address)
            return
         endif
      endassociate
   enddo
   endsubroutine refuse_unknown

   subroutine next_block(context, header, last, blocks, where, n, error)
   !< Find the continuation message after the message `last`: the next block of a header.
   type(hdf5_context),  intent(in)         :: context !< The file.
   type(object_header), intent(in), target :: header  !< The header.
   integer(I4P),        intent(inout)      :: last    !< The message where the last continuation was.
   integer(I4P),        intent(inout)      :: blocks  !< Blocks found.
   integer(I8P),        intent(out)        :: where   !< Address of the block, -1 if there is none.
   integer(I8P),        intent(out)        :: n       !< Its bytes.
   type(hdf5_error),    intent(inout)      :: error   !< The error.
   type(byte_cursor)                       :: c       !< Reader of the message.

   where = -1_I8P
   n = 0_I8P
   do while (last < header%messages_number)
      last = last + 1_I4P
      if (header%messages(last)%kind /= MESSAGE_CONTINUATION) cycle
      call header%cursor(last, c)
      where = c%get_address(context%osize)
      n = c%get(context%lsize)
      blocks = blocks + 1_I4P
      if (c%short .or. where < 0_I8P .or. blocks > BLOCKS_MAX) then
         call error%set(HDF5_ERROR_FORMAT, 'damaged file: the blocks of an object header', header%address)
      endif
      return
   enddo
   endsubroutine next_block

   subroutine read_header_1(context, address, header, error)
   !< Read a header of version 1: no signature, no checksum, messages aligned to 8 bytes.
   type(hdf5_context),  intent(inout) :: context !< The file.
   integer(I8P),        intent(in)    :: address !< Address of the header.
   type(object_header), intent(inout) :: header  !< The header.
   type(hdf5_error),    intent(inout) :: error   !< The error.
   type(byte_cursor)                  :: c       !< Reader of a block.
   integer(I8P)                       :: count   !< Messages declared.
   integer(I8P)                       :: n       !< Bytes of a block.
   integer(I8P)                       :: where   !< Address of a block.
   integer(I8P)                       :: kind    !< What a message is.
   integer(I8P)                       :: bytes   !< Bytes of a message.
   integer(I8P)                       :: flags   !< Flags of a message.
   integer(I8P)                       :: version !< Version of the header.
   integer(I4P)                       :: last    !< Message of the last continuation.
   integer(I4P)                       :: blocks  !< Blocks read.

   call context%peek(address, 512_I8P, c, error)
   if (error%failed()) return
   version = c%get(1)
   call c%skip(1_I8P)
   count = c%get(2)
   call c%skip(4_I8P)
   n = c%get(4)
   if (version /= 1_I8P .or. c%short) then
      call error%set(HDF5_ERROR_FORMAT, 'damaged file: no object header at address '//text_of(address), address)
      return
   endif
   header%version = 1_I4P
   header%first = 16_I8P + n
   c%at = 4_I8P
   header%links = c%get(4)
   where = address + 16_I8P
   last = 0_I4P
   blocks = 0_I4P
   do while (where >= 0_I8P .and. header%messages_number < count)
      call context%load(where, n, c, error, is_passing=.true.)
      if (error%failed()) return
      do while (c%left() >= 8_I8P .and. header%messages_number < count)
         kind = c%get(2)
         bytes = c%get(2)
         flags = c%get(1)
         call c%skip(3_I8P)
         call append(header, int(kind, I4P), flags, c, bytes, error)
         if (error%failed()) return
      enddo
      call next_block(context, header, last, blocks, where, n, error)
      if (error%failed()) return
   enddo
   endsubroutine read_header_1

   subroutine read_header_2(context, address, header, error)
   !< Read a header of version 2: signatures and checksums.
   type(hdf5_context),  intent(inout) :: context !< The file.
   integer(I8P),        intent(in)    :: address !< Address of the header.
   type(object_header), intent(inout) :: header  !< The header.
   type(hdf5_error),    intent(inout) :: error   !< The error.
   type(byte_cursor)                  :: c       !< Reader of a block.
   integer(I8P)                       :: flags   !< Flags of the header.
   integer(I8P)                       :: version !< Version of the header.
   integer(I8P)                       :: n       !< Bytes of a block.
   integer(I8P)                       :: where   !< Address of a block.
   integer(I8P)                       :: start   !< Bytes before the messages.
   integer(I8P)                       :: mflags  !< Flags of a message.
   integer(I8P)                       :: kind    !< What a message is.
   integer(I8P)                       :: bytes   !< Bytes of a message.
   integer(I8P)                       :: before  !< Bytes before a message's data.
   integer(I4P)                       :: last    !< Message of the last continuation.
   integer(I4P)                       :: blocks  !< Blocks read.

   call context%peek(address, 512_I8P, c, error)
   if (error%failed()) return
   call c%skip(4_I8P)
   version = c%get(1)
   flags = c%get(1)
   if (btest(flags, 5)) then ! times: of access, of modification, of change, of birth
      call c%skip(4_I8P)
      header%mtime = c%get(4)
      call c%skip(8_I8P)
   endif
   if (btest(flags, 4)) call c%skip(4_I8P)  ! when the attributes move to a heap
   n = c%get(int(ishft(1_I8P, iand(flags, 3_I8P)), I4P))
   start = c%at
   if (version /= 2_I8P .or. c%short .or. n < 0_I8P) then
      call error%set(HDF5_ERROR_FORMAT, 'damaged file: the object header at address '//text_of(address), address)
      return
   endif
   before = merge(6_I8P, 4_I8P, btest(flags, 2))
   where = address
   n = start + n + 4_I8P
   header%version = 2_I4P
   header%first = n
   last = 0_I4P
   blocks = 0_I4P
   do while (where >= 0_I8P)
      call context%load(where, n, c, error, is_passing=.true.)
      call context%verify(c, n - 4_I8P, 'object header', error)
      if (error%failed()) return
      if (blocks > 0_I4P) then
         start = 4_I8P
         if (.not.c%is_text('OCHK')) then
            call error%set(HDF5_ERROR_FORMAT, 'damaged file: a block of an object header', where)
            return
         endif
      endif
      c%at = start
      c%n = n - 4_I8P
      do while (c%left() >= before)
         kind = c%get(1)
         bytes = c%get(2)
         mflags = c%get(1)
         if (btest(flags, 2)) call c%skip(2_I8P) ! creation order
         call append(header, int(kind, I4P), mflags, c, bytes, error)
         if (error%failed()) return
      enddo
      call next_block(context, header, last, blocks, where, n, error)
      if (error%failed()) return
   enddo
   endsubroutine read_header_2
endmodule hdfor_header
