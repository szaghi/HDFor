!< HDFor, the heaps: where names, links and attributes are kept.
module hdfor_heap
!< HDFor, the heaps: where names, links and attributes are kept (HDF5 File Format Specification 3.0, sections III.D, III.G).
!<
!< A local heap is one block of names, of a group of the old style. A fractal heap keeps objects of any size in blocks that
!< double, listed by indirect blocks; an identifier tells where an object is.
use hdfor_btree, only : btree2_all, btree2_open, btree2_tree
use hdfor_bytes, only : byte_cursor, UNDEFINED_ADDRESS
use hdfor_context, only : hdf5_context
use hdfor_error, only : hdf5_error, text_of, HDF5_ERROR_FORMAT, HDF5_ERROR_UNSUPPORTED
use penf, only : I1P, I4P, I8P
implicit none
private
public :: fractal_heap
public :: heap_object
public :: open_heap
public :: open_names

integer(I4P), parameter :: DEPTH_MAX = 64_I4P !< Most nested blocks: a loop of blocks ends.

type :: fractal_heap
   !< A fractal heap.
   integer(I8P) :: address = UNDEFINED_ADDRESS !< Address of its header.
   integer(I4P) :: id_size = 0_I4P             !< Bytes of an identifier.
   integer(I4P) :: offset_size = 0_I4P         !< Bytes of an offset in the heap.
   integer(I4P) :: length_size = 0_I4P         !< Bytes of a length.
   integer(I8P) :: width = 0_I8P               !< Blocks of a row.
   integer(I8P) :: start = 0_I8P               !< Bytes of the first block.
   integer(I8P) :: direct_max = 0_I8P          !< Bytes of the largest block of objects.
   integer(I8P) :: root = UNDEFINED_ADDRESS    !< Address of the first block.
   integer(I8P) :: rows = 0_I8P                !< Rows of the first block, 0 if it holds objects.
   integer(I8P) :: huge_tree = UNDEFINED_ADDRESS !< B-tree of the objects outside the blocks.
   logical      :: has_checksums = .false.     !< The blocks of objects have checksums.
endtype fractal_heap
contains
   ! local heaps
   subroutine open_names(context, address, names, error)
   !< Pin in memory the names of a local heap, and return their reader.
   type(hdf5_context), intent(inout) :: context !< The file.
   integer(I8P),       intent(in)    :: address !< Address of the heap.
   type(byte_cursor),  intent(out)   :: names   !< Reader of the names.
   type(hdf5_error),   intent(inout) :: error   !< The error.
   type(byte_cursor)                 :: c       !< Reader of the header.
   integer(I8P)                      :: n       !< Bytes of the names.
   integer(I8P)                      :: where   !< Their address.

   call context%load(address, 8_I8P + 2_I8P * context%lsize + context%osize, c, error)
   if (error%failed()) return
   if (.not.c%is_text('HEAP')) then
      call error%set(HDF5_ERROR_FORMAT, 'damaged file: no local heap at address '//text_of(address), address)
      return
   endif
   call c%skip(4_I8P)
   n = c%get(context%lsize)
   call c%skip(int(context%lsize, I8P))
   where = c%get_address(context%osize)
   call context%load(where, n, names, error, is_pinned=.true.)
   endsubroutine open_names

   ! fractal heaps
   subroutine open_heap(context, address, heap, error)
   !< Read the header of a fractal heap.
   type(hdf5_context), intent(inout) :: context !< The file.
   integer(I8P),       intent(in)    :: address !< Address of the heap.
   type(fractal_heap), intent(out)   :: heap    !< The heap.
   type(hdf5_error),   intent(inout) :: error   !< The error.
   type(byte_cursor)                 :: c       !< Reader of the header.
   integer(I8P)                      :: n       !< Bytes of the header.
   integer(I8P)                      :: filters !< Bytes of its filters.
   integer(I8P)                      :: flags   !< Its flags.
   integer(I8P)                      :: largest !< Bytes of the largest object in the blocks.
   integer(I8P)                      :: bits    !< Bits of an offset.
   integer(I8P)                      :: version !< Its version.
   logical                           :: is_wrong !< The numbers contradict each other.

   heap%address = address
   n = 22_I8P + 12_I8P * context%lsize + 3_I8P * context%osize
   call context%load(address, n + 4_I8P, c, error)
   if (error%failed()) return
   if (.not.c%is_text('FRHP')) then
      call error%set(HDF5_ERROR_FORMAT, 'damaged file: no fractal heap at address '//text_of(address), address)
      return
   endif
   version = c%get(1)
   heap%id_size = int(c%get(2), I4P)
   filters = c%get(2)
   flags = c%get(1)
   largest = c%get(4)
   if (version /= 0_I8P .or. filters /= 0_I8P) then
      call error%set(HDF5_ERROR_UNSUPPORTED, 'fractal heap with filters, or of another version', address)
      return
   endif
   call context%verify(c, n, 'fractal heap', error)
   if (error%failed()) return
   call c%skip(int(context%lsize, I8P))
   heap%huge_tree = c%get_address(context%osize)
   call c%skip(9_I8P * context%lsize + context%osize)
   heap%width = c%get(2)
   heap%start = c%get(context%lsize)
   heap%direct_max = c%get(context%lsize)
   bits = c%get(2)
   call c%skip(2_I8P)
   heap%root = c%get_address(context%osize)
   heap%rows = c%get(2)
   heap%has_checksums = btest(flags, 1)
   heap%offset_size = int((bits + 7_I8P) / 8_I8P, I4P)
   heap%length_size = min(bytes_for(heap%direct_max), bytes_for(largest))
   is_wrong = heap%width < 1_I8P .or. heap%start < 1_I8P .or. popcnt(heap%start) /= 1 .or. &
              heap%direct_max < heap%start .or. popcnt(heap%direct_max) /= 1 .or. bits < 1_I8P .or. bits > 64_I8P
   if (.not.is_wrong) is_wrong = 1_I4P + heap%offset_size + heap%length_size > heap%id_size .or. &
                                 heap%start > ishft(huge(1_I8P), -17)
   if (is_wrong) call error%set(HDF5_ERROR_FORMAT, 'damaged file: the fractal heap at address '//text_of(address), address)
   endsubroutine open_heap

   recursive subroutine heap_object(context, heap, id, bytes, n, error)
   !< Return the bytes of an object of a fractal heap.
   type(hdf5_context),                intent(inout) :: context  !< The file.
   type(fractal_heap),                intent(in)    :: heap     !< The heap.
   integer(I1P),                      intent(in)    :: id(:)    !< The identifier.
   integer(I1P), pointer, contiguous, intent(out)   :: bytes(:) !< The object: the caller frees it.
   integer(I8P),                      intent(out)   :: n        !< Its bytes.
   type(hdf5_error),                  intent(inout) :: error    !< The error.
   integer(I8P)                                     :: offset   !< Offset of the object in the heap.
   integer(I4P)                                     :: kind     !< How the object is kept.

   nullify(bytes)
   n = 0_I8P
   if (error%failed()) return
   kind = iand(ishft(iand(int(id(1), I4P), 255_I4P), -4), 3_I4P)
   if (iand(ishft(iand(int(id(1), I4P), 255_I4P), -6), 3_I4P) /= 0_I4P) kind = 3_I4P
   select case(kind)
   case(0_I4P)
      offset = number(id(2:1+heap%offset_size))
      n = number(id(2+heap%offset_size:1+heap%offset_size+heap%length_size))
      call managed_object(context, heap, offset, n, bytes, error)
   case(1_I4P)
      call huge_object(context, heap, id, bytes, n, error)
   case(2_I4P)
      n = iand(int(id(1), I8P), 15_I8P) + 1_I8P
      if (n > size(id, kind=I8P) - 1_I8P) then
         call error%set(HDF5_ERROR_FORMAT, 'damaged file: an object of the fractal heap', heap%address)
         return
      endif
      allocate(bytes(n))
      bytes = id(2:1+n)
   case default
      call error%set(HDF5_ERROR_FORMAT, 'damaged file: an identifier of the fractal heap', heap%address)
   endselect
   endsubroutine heap_object

   subroutine managed_object(context, heap, offset, n, bytes, error)
   !< Return the bytes of an object kept in the blocks of a fractal heap.
   type(hdf5_context),                intent(inout) :: context  !< The file.
   type(fractal_heap),                intent(in)    :: heap     !< The heap.
   integer(I8P),                      intent(in)    :: offset   !< Offset of the object in the heap.
   integer(I8P),                      intent(in)    :: n        !< Its bytes.
   integer(I1P), pointer, contiguous, intent(out)   :: bytes(:) !< The object.
   type(hdf5_error),                  intent(inout) :: error    !< The error.
   type(byte_cursor)                                :: c        !< Reader of a block.
   integer(I8P)                                     :: where    !< Address of a block.
   integer(I8P)                                     :: rows     !< Its rows, 0 if it holds objects.
   integer(I8P)                                     :: size_    !< Its bytes, if it holds objects.
   integer(I8P)                                     :: first    !< Offset of its first byte in the heap.
   integer(I8P)                                     :: at       !< Offset of the object in the block.
   integer(I8P)                                     :: row, column !< Place of the next block.
   integer(I8P)                                     :: row_first !< Offset of the row in the block.
   integer(I8P)                                     :: head     !< Bytes before the objects, or the addresses.
   integer(I8P)                                     :: total    !< Bytes of a block of addresses.
   integer(I4P)                                     :: depth    !< Blocks passed.

   nullify(bytes)
   where = heap%root
   rows = heap%rows
   size_ = heap%start
   first = 0_I8P
   head = 5_I8P + context%osize + heap%offset_size
   do depth = 1_I4P, DEPTH_MAX
      if (rows == 0_I8P) exit
      at = offset - first
      if (at < 0_I8P .or. rows > 64_I8P) exit
      if (at < heap%start * heap%width) then
         row = 0_I8P
         row_first = 0_I8P
         size_ = heap%start
      else
         row = log2(at / (heap%start * heap%width)) + 1_I8P
         size_ = ishft(heap%start, row - 1_I8P)
         row_first = heap%width * size_
      endif
      column = (at - row_first) / size_
      if (row >= rows .or. column >= heap%width) exit
      total = head + rows * heap%width * context%osize
      call context%load(where, total + 4_I8P, c, error)
      call context%verify(c, total, 'block of a fractal heap', error)
      if (error%failed()) return
      if (.not.c%is_text('FHIB')) exit
      c%at = head + (row * heap%width + column) * context%osize
      where = c%get_address(context%osize)
      first = first + row_first + column * size_
      rows = 0_I8P
      if (size_ > heap%direct_max) rows = log2(size_) - log2(heap%start * heap%width) + 1_I8P
   enddo
   at = offset - first
   if (rows == 0_I8P .and. where /= UNDEFINED_ADDRESS .and. at >= head .and. n >= 0_I8P .and. n <= size_ - at) then
      call context%load(where, size_, c, error)
      if (heap%has_checksums) call context%verify_hole(c, head, 'block of a fractal heap', error)
      if (error%failed()) return
      if (c%is_text('FHDB')) then
         allocate(bytes(max(1_I8P, n)))
         bytes(1:n) = c%b(at+1:at+n)
         return
      endif
   endif
   call error%set(HDF5_ERROR_FORMAT, 'damaged file: an object of the fractal heap at address '//text_of(heap%address)// &
                  ' is in none of its blocks', heap%address)
   endsubroutine managed_object

   recursive subroutine huge_object(context, heap, id, bytes, n, error)
   !< Return the bytes of an object kept outside the blocks of a fractal heap.
   type(hdf5_context),                intent(inout) :: context      !< The file.
   type(fractal_heap),                intent(in)    :: heap         !< The heap.
   integer(I1P),                      intent(in)    :: id(:)        !< The identifier.
   integer(I1P), pointer, contiguous, intent(out)   :: bytes(:)     !< The object.
   integer(I8P),                      intent(out)   :: n            !< Its bytes.
   type(hdf5_error),                  intent(inout) :: error        !< The error.
   type(btree2_tree)                                :: tree         !< The B-tree of these objects.
   integer(I1P), allocatable                        :: records(:,:) !< Its records.
   type(byte_cursor)                                :: c            !< Reader of the object.
   integer(I8P)                                     :: where        !< Address of the object.
   integer(I8P)                                     :: key          !< Its number.
   integer(I4P)                                     :: o, l         !< Bytes of addresses and lengths.
   integer(I8P)                                     :: i            !< Counter.

   nullify(bytes)
   n = 0_I8P
   o = context%osize
   l = context%lsize
   where = UNDEFINED_ADDRESS
   if (size(id) - 1 >= o + l) then ! the identifier holds the address and the length
      where = number(id(2:1+o))
      n = number(id(2+o:1+o+l))
   else
      key = number(id(2:min(size(id), 1+l)))
      call btree2_open(context, heap%huge_tree, 1_I4P, int(o + 2_I4P*l, I8P), tree, error)
      call btree2_all(context, tree, records, error)
      if (error%failed()) return
      do i = 1_I8P, size(records, dim=2, kind=I8P)
         if (number(records(o+l+1:o+2*l,i)) /= key) cycle
         where = number(records(1:o,i))
         n = number(records(o+1:o+l,i))
         exit
      enddo
   endif
   if (where == UNDEFINED_ADDRESS) then
      call error%set(HDF5_ERROR_FORMAT, 'damaged file: a large object of the fractal heap is not listed', heap%address)
      return
   endif
   call context%load(where, n, c, error)
   if (error%failed()) return
   allocate(bytes(max(1_I8P, n)))
   bytes(1:n) = c%b(1:n)
   endsubroutine huge_object

   ! numbers
   pure function number(b)
   !< Return the little-endian unsigned value of 1 to 8 bytes.
   integer(I1P), intent(in) :: b(:)   !< The bytes.
   integer(I8P)             :: number !< The value.
   integer(I4P)             :: i      !< Counter.

   number = 0_I8P
   do i = min(8, size(b)), 1_I4P, -1_I4P
      number = ior(ishft(number, 8), iand(int(b(i), I8P), 255_I8P))
   enddo
   endfunction number

   pure function log2(n)
   !< Return the integer part of the base-2 logarithm of a positive number.
   integer(I8P), intent(in) :: n    !< The number.
   integer(I8P)             :: log2 !< Its logarithm.

   log2 = 63_I8P - leadz(n)
   endfunction log2

   pure function bytes_for(n)
   !< Return the bytes that hold the numbers up to `n`.
   integer(I8P), intent(in) :: n         !< The largest number.
   integer(I4P)             :: bytes_for !< Bytes.

   bytes_for = int(log2(max(1_I8P, n)) / 8_I8P, I4P) + 1_I4P
   endfunction bytes_for
endmodule hdfor_heap
