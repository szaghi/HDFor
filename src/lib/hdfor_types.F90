!< HDFor, datatypes of every class: decoded, their members found, their elements flattened into numbers.
module hdfor_types
!< HDFor, datatypes of every class: decoded, their members found, their elements flattened into numbers (HDF5 File Format
!< Specification 3.0, section IV.A.2.d).
!<
!< A datatype message is decoded into a table of nodes, one per datatype met: the root, the members of a compound, the base
!< of an array, of an enumeration, of a variable-length sequence or of a complex number. `decode_element` tells what an
!< element is, as `element_type`, and keeps the bytes of the message with it, so that `flatten` can later find a member and
!< tell how its numbers lie in the element: an array is more dimensions, the fastest first; a complex number is two reals,
!< a dimension of 2, when its parts are asked; opaque data are bytes. The data are then read as numbers, as ever.
use hdfor_bytes, only : byte_cursor
use hdfor_datatype, only : element_type, decode_type, RANK_MAX
use hdfor_error, only : hdf5_error, text_of, HDF5_ERROR_FORMAT, HDF5_ERROR_KIND, HDF5_ERROR_NOT_FOUND, HDF5_ERROR_UNSUPPORTED
use penf, only : I1P, I4P, I8P
implicit none
private
public :: decode_element
public :: element_members
public :: enumeration_of
public :: flatten
public :: reference_kind
public :: sequence_base
public :: type_node
public :: type_table

integer(I4P), parameter :: NODES_MAX = 4096_I4P !< Most datatypes in one message: more is a damaged file.
integer(I4P), parameter :: DEPTH_MAX = 32_I4P   !< Deepest nesting of datatypes.

type :: type_node
   !< A datatype of the message.
   integer(I4P)              :: class = -1_I4P   !< Its class, 0 to 11.
   integer(I4P)              :: version = 0_I4P  !< Version of its encoding.
   integer(I8P)              :: bits = 0_I8P     !< Flags of the class.
   integer(I8P)              :: n = 0_I8P        !< Bytes of an element.
   type(element_type)        :: element          !< What it is, as an element of its own.
   character(:), allocatable :: name             !< Its name, if it is a member of a compound.
   integer(I8P)              :: offset = 0_I8P   !< Its place in the compound, bytes, if it is a member.
   integer(I4P), allocatable :: kids(:)          !< Its members, or its base.
   integer(I8P), allocatable :: dims(:)          !< Dimensions of an array, the slowest first (as the file has them).
   character(:), allocatable :: names            !< Names of the members of an enumeration, each ended by a null.
   integer(I8P), allocatable :: values(:)        !< Their values.
endtype type_node

type :: type_table
   !< The datatypes of a message, the root first.
   type(type_node), allocatable :: nodes(:) !< The datatypes.
   integer(I4P)                 :: n = 0_I4P !< Datatypes in use.
endtype type_table
contains
   subroutine decode_element(c, element, error)
   !< Decode a datatype message, of any class, and tell what an element is; the bytes of the message stay with it.
   type(byte_cursor),  intent(inout) :: c       !< Reader of the message.
   type(element_type), intent(out)   :: element !< What an element is.
   type(hdf5_error),   intent(inout) :: error   !< The error.
   type(type_table)                  :: table   !< The datatypes of the message.
   integer(I8P)                      :: start   !< Bytes read before the message.
   integer(I4P)                      :: root    !< The root.

   start = c%at
   allocate(table%nodes(8))
   call parse(table, c, 0_I4P, root, error)
   if (error%failed()) return
   element = derived(table, root)
   select case(table%nodes(root)%class) ! the message of a class beyond the numbers and text is kept, to be decoded again
   case(5_I4P:8_I4P, 10_I4P, 11_I4P)
      if (c%at > start .and. c%at <= c%n) element%message = c%b(start+1:c%at)
   case(9_I4P)
      if (.not.element%is_variable .and. c%at > start .and. c%at <= c%n) element%message = c%b(start+1:c%at)
   endselect
   endsubroutine decode_element

   recursive subroutine parse(table, c, depth, i, error)
   !< Decode a datatype, and those it is made of, into the table.
   type(type_table),  intent(inout) :: table  !< The datatypes.
   type(byte_cursor), intent(inout) :: c      !< Reader of the message, at the datatype.
   integer(I4P),      intent(in)    :: depth  !< Datatypes it is nested in.
   integer(I4P),      intent(out)   :: i      !< Its node.
   type(hdf5_error),  intent(inout) :: error  !< The error.
   type(type_node), allocatable     :: grown(:) !< More nodes.
   integer(I8P)                     :: start  !< Where it starts.
   integer(I8P)                     :: head   !< Version and class.
   integer(I8P)                     :: m      !< Members, or dimensions.
   integer(I8P)                     :: offset !< Place of a member.
   integer(I8P)                     :: k      !< Counter.
   integer(I4P)                     :: kid    !< A member, or the base.
   integer(I4P)                     :: width  !< Bytes of the place of a member.
   character(:), allocatable        :: name   !< Name of a member.
   integer(I8P), allocatable        :: dims(:) !< Dimensions of a member, in a compound of version 1.
   integer(I8P)                     :: node_bits !< Flags of the class.
   character(:), allocatable        :: joined  !< Names of the members of an enumeration, each ended by a null.
   integer(I4P)                     :: version !< Version of the encoding.

   i = 0_I4P
   if (depth > DEPTH_MAX .or. table%n >= NODES_MAX) then
      call error%set(HDF5_ERROR_FORMAT, 'damaged file: a datatype nested too deep', c%address)
      return
   endif
   if (table%n == size(table%nodes)) then
      allocate(grown(2*size(table%nodes)))
      grown(1:table%n) = table%nodes(1:table%n)
      call move_alloc(from=grown, to=table%nodes)
   endif
   table%n = table%n + 1_I4P
   i = table%n
   start = c%at
   call decode_type(c, table%nodes(i)%element, error)
   if (error%failed()) return
   c%at = start
   head = c%get(1)
   table%nodes(i)%bits = c%get(3)
   table%nodes(i)%n = c%get(4)
   table%nodes(i)%class = int(iand(head, 15_I8P), I4P)
   table%nodes(i)%version = int(ishft(head, -4), I4P)
   node_bits = table%nodes(i)%bits ! copies: the table may grow, and move, while the datatypes inside are decoded
   version = table%nodes(i)%version
   select case(table%nodes(i)%class)
   case(0_I4P, 4_I4P) ! integer, bitfield: first bit, bits
      call c%skip(4_I8P)
   case(1_I4P) ! real: first bit, bits, the places and sizes of exponent and mantissa, bias
      call c%skip(12_I8P)
   case(2_I4P) ! time: bits
      call c%skip(2_I8P)
   case(5_I4P) ! opaque: a tag, padded to 8 bytes
      call c%skip(iand(node_bits, 255_I8P))
   case(6_I4P) ! compound: its members
      m = iand(node_bits, 65535_I8P)
      allocate(table%nodes(i)%kids(m))
      table%nodes(i)%kids = 0_I4P
      width = bytes_of(table%nodes(i)%n)
      do k = 1_I8P, m
         name = null_text(c, version < 3_I4P)
         if (version < 3_I4P) then
            offset = c%get(4)
         else
            offset = c%get(width)
         endif
         if (version == 1_I4P) then ! the dimensions of an array member, then its type
            allocate(dims(c%get(1)))
            call c%skip(3_I8P + 4_I8P + 4_I8P)
            do kid = 1_I4P, 4_I4P
               if (kid <= size(dims)) then
                  dims(kid) = c%get(4)
               else
                  call c%skip(4_I8P)
               endif
            enddo
         endif
         if (c%short) exit
         call parse(table, c, depth + 1_I4P, kid, error)
         if (error%failed()) return
         if (version == 1_I4P) then
            if (size(dims) > 0) call wrap_array(table, kid, dims) ! the member becomes an array of its type
            deallocate(dims)
         endif
         table%nodes(i)%kids(k) = kid
         table%nodes(kid)%name = name
         table%nodes(kid)%offset = offset
         if (offset + table%nodes(kid)%n > table%nodes(i)%n) c%short = .true.
      enddo
   case(7_I4P) ! reference: no properties
   case(8_I4P) ! enumeration: its base, the names of its members, their values
      call parse(table, c, depth + 1_I4P, kid, error)
      if (error%failed()) return
      allocate(table%nodes(i)%kids(1))
      table%nodes(i)%kids(1) = kid
      m = iand(node_bits, 65535_I8P)
      joined = ''
      do k = 1_I8P, m
         name = null_text(c, version < 3_I4P) ! alone: LFortran 0.69 evaluates it twice in a concatenation
         joined = joined//name//achar(0)      ! a local: nvfortran 26.9 leaves a component so grown undefined
      enddo
      table%nodes(i)%names = joined
      allocate(table%nodes(i)%values(m))
      do k = 1_I8P, m
         table%nodes(i)%values(k) = integer_of(c, table%nodes(kid))
      enddo
   case(9_I4P, 11_I4P) ! a sequence, or text, of variable length; a complex number: their base
      call parse(table, c, depth + 1_I4P, kid, error)
      if (error%failed()) return
      allocate(table%nodes(i)%kids(1))
      table%nodes(i)%kids(1) = kid
   case(10_I4P) ! array: its dimensions, then its base
      m = c%get(1)
      if (version == 2_I4P) call c%skip(3_I8P)
      allocate(table%nodes(i)%dims(m))
      do k = 1_I8P, m
         table%nodes(i)%dims(k) = c%get(4)
      enddo
      if (version == 2_I4P) call c%skip(4_I8P * m) ! a permutation, never used
      call parse(table, c, depth + 1_I4P, kid, error)
      if (error%failed()) return
      allocate(table%nodes(i)%kids(1))
      table%nodes(i)%kids(1) = kid
   endselect
   if (c%short) call error%set(HDF5_ERROR_FORMAT, 'damaged file: a datatype', c%address)
   endsubroutine parse

   subroutine wrap_array(table, kid, dims)
   !< Make a member of a compound of version 1 an array of its type: a node of class array takes its place.
   type(type_table), intent(inout) :: table   !< The datatypes.
   integer(I4P),     intent(inout) :: kid     !< The member; then the array.
   integer(I8P),     intent(in)    :: dims(:) !< The dimensions of the array, the slowest first.
   type(type_node), allocatable    :: grown(:) !< More nodes.

   if (table%n == size(table%nodes)) then
      allocate(grown(2*size(table%nodes)))
      grown(1:table%n) = table%nodes(1:table%n)
      call move_alloc(from=grown, to=table%nodes)
   endif
   table%n = table%n + 1_I4P
   table%nodes(table%n)%class = 10_I4P
   table%nodes(table%n)%version = 2_I4P
   table%nodes(table%n)%dims = dims
   table%nodes(table%n)%n = table%nodes(kid)%n * product(dims)
   table%nodes(table%n)%kids = [kid]
   table%nodes(table%n)%element%name = 'array'
   table%nodes(table%n)%element%n = table%nodes(table%n)%n
   kid = table%n
   endsubroutine wrap_array

   function null_text(c, is_padded) result(text)
   !< Return the next text ended by a null; padded with nulls to a multiple of 8 bytes if told.
   type(byte_cursor), intent(inout) :: c         !< Reader of the message.
   logical,           intent(in)    :: is_padded !< The text and its null take a multiple of 8 bytes.
   character(:), allocatable        :: text      !< The text.
   integer(I8P)                     :: start     !< Where it starts.
   integer(I8P)                     :: n         !< Its characters.

   start = c%at
   n = 0_I8P
   do while (start + n < c%n)
      if (c%b(start + n + 1_I8P) == 0_I1P) exit
      n = n + 1_I8P
   enddo
   text = c%get_text(n)
   call c%skip(1_I8P) ! the null
   if (is_padded) c%at = min(c%n, start + (n + 8_I8P) / 8_I8P * 8_I8P)
   endfunction null_text

   function integer_of(c, base) result(value)
   !< Return the next integer of a base type, its sign and byte order as the type tells.
   type(byte_cursor), intent(inout) :: c     !< Reader of the message.
   type(type_node),   intent(in)    :: base  !< The type of the integer.
   integer(I8P)                     :: value !< The integer.
   integer(I4P)                     :: n     !< Its bytes.
   integer(I4P)                     :: k     !< Counter.

   n = int(max(1_I8P, min(8_I8P, base%n)), I4P)
   if (base%element%is_big) then
      value = 0_I8P
      do k = 1_I4P, n
         value = ior(ishft(value, 8), c%get(1))
      enddo
   else
      value = c%get(n)
   endif
   if (.not.base%element%is_unsigned .and. n < 8_I4P) then ! the sign of a signed integer
      if (btest(value, 8 * n - 1)) value = ior(value, not(ishft(1_I8P, 8 * n) - 1_I8P))
   endif
   endfunction integer_of

   pure function bytes_of(n) result(width)
   !< Return the bytes that hold a number up to n: the width of the place of a member in a compound of version 3.
   integer(I8P), intent(in) :: n     !< The number.
   integer(I4P)             :: width !< Its bytes.

   width = 1_I4P
   do while (width < 8_I4P)
      if (n < ishft(1_I8P, 8 * width)) exit
      width = width + 1_I4P
   enddo
   endfunction bytes_of

   recursive function derived(table, i) result(element)
   !< Return what an element of a node of the table is, as HDFor reads it.
   type(type_table), intent(in) :: table   !< The datatypes.
   integer(I4P),     intent(in) :: i       !< The node.
   type(element_type)           :: element !< What an element is.
   type(element_type)           :: base    !< What an element of its base is.

   element = table%nodes(i)%element
   select case(table%nodes(i)%class)
   case(8_I4P) ! an enumeration: read as the integers of its base
      base = derived(table, table%nodes(i)%kids(1))
      element%name = base%name
      element%is_known = base%is_known
      element%is_big = base%is_big
      element%is_unsigned = base%is_unsigned
      element%is_enum = .true.
   case(11_I4P) ! a complex number (HDF5 2.0): two reals
      base = derived(table, table%nodes(i)%kids(1))
      call complex_of(base, element)
   case(6_I4P) ! a compound: a complex number as h5py writes it, {r, i}, or read by member
      element%name = 'compound'
      if (is_complex_pair(table, i)) then
         base = derived(table, table%nodes(i)%kids(1))
         call complex_of(base, element)
      endif
   case(10_I4P) ! an array: read as numbers of its base, more dimensions
      base = derived(table, table%nodes(i)%kids(1))
      element%name = base%name
      element%is_known = base%is_known .and. base%name /= 'compound'
      element%is_big = base%is_big
      element%is_unsigned = base%is_unsigned
      element%is_derived = .true.
   case(5_I4P) ! opaque: read as bytes
      element%name = 'opaque'
      element%is_known = .true.
      element%is_derived = .true.
   case(9_I4P)
      if (.not.element%is_variable) element%name = 'sequence'
   endselect
   endfunction derived

   subroutine complex_of(base, element)
   !< Make an element a complex number of a base, if HDFor reads its reals.
   type(element_type), intent(in)    :: base    !< The real part.
   type(element_type), intent(inout) :: element !< The complex number.

   element%name = 'complex'
   element%is_known = .false.
   if (base%name == 'R4P' .or. base%name == 'R8P' .or. base%name == 'R16P') then
      element%name = 'C'//base%name(2:)
      element%is_known = .true.
      element%is_big = base%is_big
      element%is_derived = .true.
   endif
   endsubroutine complex_of

   pure function is_complex_pair(table, i) result(is_)
   !< Return true if a compound is a complex number as h5py and NumPy write it: two reals of a kind, `r` then `i`.
   type(type_table), intent(in) :: table !< The datatypes.
   integer(I4P),     intent(in) :: i     !< The compound.
   logical                      :: is_   !< It is.

   is_ = .false.
   if (.not.allocated(table%nodes(i)%kids)) return
   if (size(table%nodes(i)%kids) /= 2) return
   associate(r => table%nodes(table%nodes(i)%kids(1)), m => table%nodes(table%nodes(i)%kids(2)))
      if (r%class /= 1_I4P .or. m%class /= 1_I4P) return
      if (.not.(allocated(r%name) .and. allocated(m%name))) return
      is_ = (r%name == 'r' .or. r%name == 'real') .and. (m%name == 'i' .or. m%name == 'imag') .and. &
            r%offset == 0_I8P .and. m%offset == r%n .and. m%n == r%n .and. table%nodes(i)%n == 2_I8P * r%n .and. &
            r%element%name == m%element%name .and. (r%element%is_big .eqv. m%element%is_big)
   endassociate
   endfunction is_complex_pair

   subroutine flatten(element, member, parts, leaf, offset, extra, error, repeats, stride)
   !< Find a member of an element (`a/b` in a compound in a compound) and tell how its numbers lie in the element: the kind
   !< of one, where the first is, and the dimensions they make, the fastest first. An array is its dimensions; opaque data
   !< are bytes; a complex number is a dimension of 2 of its reals if `parts`, else one number of its own. In an array of
   !< compounds a member is in each compound of the array: it repeats `repeats` times, `stride` bytes apart, and the array's
   !< dimensions come after the member's own (one array of compounds on the path; a second one is refused).
   type(element_type),        intent(in)           :: element  !< What an element is, its message kept.
   character(*),              intent(in), optional :: member   !< Path of the member, in compounds.
   logical,                   intent(in)           :: parts    !< A complex number is two reals.
   type(element_type),        intent(out)          :: leaf     !< What one number is.
   integer(I8P),              intent(out)          :: offset   !< Bytes before the first, in an element.
   integer(I8P), allocatable, intent(out)          :: extra(:) !< The dimensions they make, the fastest first.
   type(hdf5_error),          intent(inout)        :: error    !< The error.
   integer(I8P),              intent(out), optional :: repeats !< Times the member is in an element (an array of compounds).
   integer(I8P),              intent(out), optional :: stride  !< Bytes from one to the next.
   type(type_table)                                :: table    !< The datatypes of the element.
   integer(I8P), allocatable                       :: outer(:) !< Dimensions of the array of compounds, the fastest first.
   integer(I8P)                                    :: step_bytes !< Bytes of a compound of that array.
   type(byte_cursor)                               :: c        !< Reader of the message.
   integer(I1P), allocatable, target               :: bytes(:) !< The message.
   character(:), allocatable                       :: left     !< The part of the path still to follow.
   character(:), allocatable                       :: step     !< The next name in it.
   integer(I4P)                                    :: i        !< The node reached.
   integer(I4P)                                    :: k        !< Counter.
   integer(I4P)                                    :: slash    !< Place of a slash.
   logical                                         :: is_found !< The member is found.

   offset = 0_I8P
   allocate(extra(0), outer(0))
   step_bytes = 0_I8P
   if (present(repeats)) repeats = 1_I8P
   if (present(stride)) stride = 0_I8P
   leaf = element
   if (.not.allocated(element%message)) then
      if (present(member)) call error%set(HDF5_ERROR_NOT_FOUND, 'no member '//trim(member)//': not a compound')
      return
   endif
   bytes = element%message
   c%b => bytes
   c%n = size(bytes, kind=I8P)
   allocate(table%nodes(8))
   call parse(table, c, 0_I4P, i, error)
   if (error%failed()) return
   if (present(member)) then
      left = trim(member)
      if (len(left) > 0) then
         if (left(1:1) == '/') left = left(2:)
      endif
      do while (len(left) > 0)
         slash = index(left, '/')
         if (slash == 0) slash = len(left) + 1
         step = left(1:slash-1)
         left = left(min(slash+1, len(left)+1):)
         if (table%nodes(i)%class == 10_I4P) then ! an array: the member is in each of its compounds
            if (size(outer) > 0) then
               call error%set(HDF5_ERROR_UNSUPPORTED, 'no member '//trim(member)//': two arrays of compounds on its path')
               return
            endif
            do while (table%nodes(i)%class == 10_I4P) ! arrays of arrays: the inner ones the faster
               outer = [(table%nodes(i)%dims(k), k=size(table%nodes(i)%dims), 1, -1), outer]
               i = table%nodes(i)%kids(1)
            enddo
            step_bytes = table%nodes(i)%n
         endif
         if (table%nodes(i)%class /= 6_I4P) then
            call error%set(HDF5_ERROR_NOT_FOUND, 'no member '//trim(member)//': '//step//' is not in a compound')
            return
         endif
         is_found = .false.
         do k = 1_I4P, size(table%nodes(i)%kids)
            if (table%nodes(table%nodes(i)%kids(k))%name == step) then
               i = table%nodes(i)%kids(k)
               offset = offset + table%nodes(i)%offset
               is_found = .true.
               exit
            endif
         enddo
         if (.not.is_found) then
            call error%set(HDF5_ERROR_NOT_FOUND, 'no member '//trim(member))
            return
         endif
      enddo
   endif
   do ! peel what the numbers are made of
      select case(table%nodes(i)%class)
      case(10_I4P) ! an array: its dimensions, the fastest first, before those of what holds it
         extra = [(table%nodes(i)%dims(k), k=size(table%nodes(i)%dims), 1, -1), extra]
         i = table%nodes(i)%kids(1)
      case(8_I4P)
         leaf = derived(table, i)
         exit
      case(11_I4P, 6_I4P)
         if (table%nodes(i)%class == 6_I4P .and. .not.is_complex_pair(table, i)) then
            leaf = derived(table, i)
            if (size(extra) > 0 .or. present(member)) then
               call error%set(HDF5_ERROR_KIND, 'a compound: read its members, with member=')
               return
            endif
            exit
         endif
         if (parts) then
            extra = [2_I8P, extra]
            i = table%nodes(i)%kids(1)
         else
            leaf = derived(table, i)
            exit
         endif
      case(5_I4P) ! opaque: bytes
         extra = [table%nodes(i)%n, extra]
         leaf = element_type(name='I1P', n=1_I8P, is_known=.true.)
         exit
      case default
         leaf = derived(table, i)
         exit
      endselect
   enddo
   if (allocated(leaf%message)) deallocate(leaf%message)
   leaf%is_derived = .false.
   if (size(outer) > 0) then
      if (.not.(present(repeats) .and. present(stride))) then
         call error%set(HDF5_ERROR_UNSUPPORTED, 'a member of an array of compounds')
         return
      endif
      extra = [extra, outer]
      repeats = product(outer)
      stride = step_bytes
   endif
   if (size(extra) > RANK_MAX) call error%set(HDF5_ERROR_UNSUPPORTED, 'more than '//text_of(int(RANK_MAX, I8P))// &
                                              ' dimensions, those of its elements counted')
   endsubroutine flatten

   function reference_kind(element) result(kind_)
   !< Return the kind of the references of an element: 0, objects; 1, regions (both before HDF5 1.12); 2, objects; 3,
   !< regions; 4, attributes (from HDF5 1.12 on); -1 if it holds no references.
   type(element_type), intent(in) :: element  !< What an element is.
   integer(I4P)                   :: kind_    !< The kind of its references.

   kind_ = -1_I4P
   if (element%name /= 'reference' .or. .not.allocated(element%message)) return
   if (size(element%message) < 2) return
   kind_ = int(iand(int(element%message(2), I4P), 15_I4P), I4P)
   endfunction reference_kind

   subroutine sequence_base(element, base, error)
   !< Return what a number of a variable-length sequence is: its base.
   type(element_type), intent(in)    :: element  !< What an element is, a sequence.
   type(element_type), intent(out)   :: base     !< What its base is.
   type(hdf5_error),   intent(inout) :: error    !< The error.
   type(type_table)                  :: table    !< The datatypes of the element.
   type(byte_cursor)                 :: c        !< Reader of the message.
   integer(I1P), allocatable, target :: bytes(:) !< The message.
   integer(I4P)                      :: root     !< The root.

   if (element%name /= 'sequence' .or. .not.allocated(element%message)) then
      call error%set(HDF5_ERROR_KIND, 'not a sequence of variable length: '//trim(element%name))
      return
   endif
   bytes = element%message
   c%b => bytes
   c%n = size(bytes, kind=I8P)
   allocate(table%nodes(8))
   call parse(table, c, 0_I4P, root, error)
   if (error%failed()) return
   base = derived(table, table%nodes(root)%kids(1))
   if (allocated(base%message)) deallocate(base%message)
   if (base%is_derived .or. .not.base%is_known) call error%set(HDF5_ERROR_UNSUPPORTED, 'a sequence of '// &
                                                               trim(base%name)//': only sequences of numbers are read')
   endsubroutine sequence_base

   subroutine element_members(element, names, error)
   !< Return the paths of the members of a compound, those of compounds in it too (`a/b`), in the order of the file; of an
   !< array of compounds, those of its compounds.
   type(element_type),        intent(in)    :: element  !< What an element is.
   character(:), allocatable, intent(out)   :: names(:) !< Paths of the members.
   type(hdf5_error),          intent(inout) :: error    !< The error.
   type(type_table)                         :: table    !< The datatypes of the element.
   type(byte_cursor)                        :: c        !< Reader of the message.
   integer(I1P), allocatable, target        :: bytes(:) !< The message.
   character(:), allocatable                :: list     !< The paths, each ended by a null.
   integer(I4P)                             :: root     !< The root.
   integer(I4P)                             :: n        !< Paths.
   integer(I4P)                             :: longest  !< Longest path.
   integer(I4P)                             :: k, first, last !< Counters.
   character(:), allocatable                :: local(:) !< The paths, built here.

   allocate(character(0) :: names(0))
   if (.not.allocated(element%message)) then
      call error%set(HDF5_ERROR_KIND, 'not a compound: '//trim(element%name))
      return
   endif
   bytes = element%message
   c%b => bytes
   c%n = size(bytes, kind=I8P)
   allocate(table%nodes(8))
   call parse(table, c, 0_I4P, root, error)
   if (error%failed()) return
   do while (table%nodes(root)%class == 10_I4P) ! an array of compounds: the members of its compounds
      root = table%nodes(root)%kids(1)
   enddo
   if (table%nodes(root)%class /= 6_I4P) then
      call error%set(HDF5_ERROR_KIND, 'not a compound: '//trim(element%name))
      return
   endif
   list = ''
   call collect(root, '')
   n = 0_I4P
   longest = 0_I4P
   first = 1_I4P
   do k = 1_I4P, len(list)
      if (list(k:k) == achar(0)) then
         n = n + 1_I4P
         longest = max(longest, k - first)
         first = k + 1_I4P
      endif
   enddo
   allocate(character(longest) :: local(n))
   first = 1_I4P
   n = 0_I4P
   do k = 1_I4P, len(list)
      if (list(k:k) == achar(0)) then
         n = n + 1_I4P
         last = k - 1_I4P
         local(n) = list(first:last)
         first = k + 1_I4P
      endif
   enddo
   deallocate(names)
   call move_alloc(from=local, to=names) ! a local first: nvfortran 26.9 writes past a deferred-length dummy (HDFor#3)
   contains
      recursive subroutine collect(i, above)
      !< Add the paths of the members of a compound.
      integer(I4P), intent(in) :: i     !< The compound.
      character(*), intent(in) :: above !< Its path, with a slash, blank for the root.
      integer(I4P)             :: j     !< Counter.

      do j = 1_I4P, size(table%nodes(i)%kids)
         associate(kid => table%nodes(i)%kids(j))
            if (table%nodes(kid)%class == 6_I4P .and. .not.is_complex_pair(table, kid)) then
               call collect(kid, above//table%nodes(kid)%name//'/')
            else
               list = list//above//table%nodes(kid)%name//achar(0)
            endif
         endassociate
      enddo
      endsubroutine collect
   endsubroutine element_members

   subroutine enumeration_of(element, names, values, error)
   !< Return the names and the values of the members of an enumeration.
   type(element_type),        intent(in)    :: element   !< What an element is.
   character(:), allocatable, intent(out)   :: names(:)  !< Names of the members.
   integer(I8P), allocatable, intent(out)   :: values(:) !< Their values.
   type(hdf5_error),          intent(inout) :: error     !< The error.
   type(type_table)                         :: table     !< The datatypes of the element.
   type(byte_cursor)                        :: c         !< Reader of the message.
   integer(I1P), allocatable, target        :: bytes(:)  !< The message.
   integer(I4P)                             :: root      !< The root.
   integer(I4P)                             :: k, first, longest, n !< Counters.
   character(:), allocatable                :: local(:)  !< The names, built here.

   allocate(character(0) :: names(0))
   allocate(values(0))
   if (.not.element%is_enum .or. .not.allocated(element%message)) then
      call error%set(HDF5_ERROR_KIND, 'not an enumeration: '//trim(element%name))
      return
   endif
   bytes = element%message
   c%b => bytes
   c%n = size(bytes, kind=I8P)
   allocate(table%nodes(8))
   call parse(table, c, 0_I4P, root, error)
   if (error%failed()) return
   associate(node => table%nodes(root))
      longest = 0_I4P
      first = 1_I4P
      do k = 1_I4P, len(node%names)
         if (node%names(k:k) == achar(0)) then
            longest = max(longest, k - first)
            first = k + 1_I4P
         endif
      enddo
      allocate(character(longest) :: local(size(node%values)))
      first = 1_I4P
      n = 0_I4P
      do k = 1_I4P, len(node%names)
         if (node%names(k:k) == achar(0)) then
            n = n + 1_I4P
            local(n) = node%names(first:k-1)
            first = k + 1_I4P
         endif
      enddo
      deallocate(names)
      call move_alloc(from=local, to=names) ! a local first: nvfortran 26.9 writes past a deferred-length dummy (HDFor#3)
      values = node%values
   endassociate
   endsubroutine enumeration_of
endmodule hdfor_types
