!< HDFor, the chunks of a dataset, read.
module hdfor_chunk
!< HDFor, the chunks of a dataset, read (HDF5 File Format Specification 3.0, sections III.A.1, IV.A.2.i, VII).
!<
!< The chunks are listed first, from whichever index the dataset has; then each one is read, taken back through its filters
!< and copied where it belongs. The elements of a chunk that is not in the file have the fill value.
use hdfor_btree, only : btree1_node, btree2_all, btree2_open, btree2_tree
use hdfor_bytes, only : byte_cursor, UNDEFINED_ADDRESS
use hdfor_context, only : hdf5_context
use hdfor_error, only : hdf5_error, text_of, HDF5_ERROR_FORMAT, HDF5_ERROR_MEMORY
use hdfor_filter, only : filter_pipeline, undo_filters
use hdfor_selection, only : data_box
use penf, only : I1P, I2P, I4P, I8P, R4P, R8P
implicit none
private
public :: chunk_layout
public :: chunk_list
public :: list_chunks
public :: read_chunk
public :: chunk_values_I1P, chunk_values_I2P, chunk_values_I4P, chunk_values_I8P, chunk_values_R4P, chunk_values_R8P
public :: chunk_box_I1P, chunk_box_I2P, chunk_box_I4P, chunk_box_I8P, chunk_box_R4P, chunk_box_R8P
public :: CHUNK_RANK_MAX
public :: INDEX_BTREE, INDEX_BTREE2, INDEX_EARRAY, INDEX_FIXED, INDEX_IMPLICIT, INDEX_SINGLE

integer(I4P), parameter :: CHUNK_RANK_MAX = 8_I4P !< Largest rank: that of a text has one more dimension, its characters.
integer(I4P), parameter :: INDEX_BTREE    = 0_I4P !< The chunks are listed by a version 1 B-tree.
integer(I4P), parameter :: INDEX_SINGLE   = 1_I4P !< There is one chunk.
integer(I4P), parameter :: INDEX_IMPLICIT = 2_I4P !< The chunks follow each other.
integer(I4P), parameter :: INDEX_FIXED    = 3_I4P !< The chunks are listed by an array.
integer(I4P), parameter :: INDEX_EARRAY   = 4_I4P !< The chunks are listed by an extensible array: the dataset grows one way.
integer(I4P), parameter :: INDEX_BTREE2   = 5_I4P !< The chunks are listed by a version 2 B-tree: it grows more ways.

type :: chunk_layout
   !< How a dataset is divided.
   integer(I4P)          :: rank = 0_I4P                 !< Rank of the dataset.
   logical               :: is_text = .false.            !< The first dimension is that of the characters of a text.
   integer(I8P)          :: dims(CHUNK_RANK_MAX) = 1_I8P !< Dimensions of a chunk, the fastest first.
   integer(I8P)          :: most(CHUNK_RANK_MAX) = 1_I8P !< Dimensions that the dataset can grow to.
   integer(I4P)          :: kind = INDEX_BTREE           !< How the chunks are listed.
   integer(I8P)          :: address = UNDEFINED_ADDRESS  !< Address of the list, or of the only chunk, or of the first.
   integer(I8P)          :: bytes = 0_I8P                !< Bytes of the only chunk, if it has filters.
   integer(I8P)          :: mask = 0_I8P                 !< Filters left out for it.
   integer(I8P)          :: size_bytes = 0_I8P           !< Bytes of the size of a filtered chunk in its index: 0, as few as
                                                         !< it needs (layout 4); 8 (layout 5, HDF5 2.0).
   type(filter_pipeline) :: filters                      !< The filters.
endtype chunk_layout

type :: chunk_list
   !< The chunks in the file.
   integer(I8P)              :: n = 0_I8P    !< How many.
   integer(I8P), allocatable :: address(:)   !< Their addresses.
   integer(I8P), allocatable :: bytes(:)     !< Their bytes in the file.
   integer(I8P), allocatable :: mask(:)      !< Filters left out for each.
   integer(I8P), allocatable :: first(:,:)   !< Elements before each, along each dimension.
   integer(I8P), allocatable :: slot(:)      !< Chunks before each in an index with room for all the dataset can have.
   integer(I8P)              :: slots = 0_I8P !< Chunks that the dataset can have.
endtype chunk_list
contains
   subroutine list_chunks(context, layout, dims, width, list, error)
   !< List the chunks of a dataset.
   type(hdf5_context), intent(inout) :: context !< The file.
   type(chunk_layout), intent(in)    :: layout  !< How the dataset is divided.
   integer(I8P),       intent(in)    :: dims(:) !< Its dimensions.
   integer(I8P),       intent(in)    :: width   !< Bytes of an element.
   type(chunk_list),   intent(out)   :: list    !< The chunks.
   type(hdf5_error),   intent(inout) :: error   !< The error.
   integer(I8P)                      :: grid(CHUNK_RANK_MAX) !< Chunks along each dimension.
   integer(I8P)                      :: total   !< Chunks of the whole dataset.
   integer(I8P)                      :: bytes   !< Bytes of a chunk without filters.
   integer(I8P)                      :: i       !< Counter.
   integer(I4P)                      :: r       !< Rank.

   r = layout%rank
   if (layout%address == UNDEFINED_ADDRESS) return ! nothing was ever written
   total = 1_I8P
   bytes = width
   do i = 1_I8P, r
      grid(i) = (dims(i) + layout%dims(i) - 1_I8P) / layout%dims(i)
      total = total * grid(i)
      bytes = bytes * layout%dims(i)
   enddo
   if (layout%kind == INDEX_BTREE) then
      call list_btree(context, layout, layout%address, -1_I4P, list, error)
      return
   endif
   if (layout%kind == INDEX_BTREE2) then
      call list_btree2(context, layout, dims, bytes, list, error)
      return
   endif
   if (total > context%n) then ! each chunk takes some bytes, in its place or in the list
      call error%set(HDF5_ERROR_FORMAT, 'damaged file: more chunks than bytes', layout%address)
      return
   endif
   allocate(list%address(total), list%bytes(total), list%mask(total), list%first(r,total))
   list%n = total
   do i = 1_I8P, total
      call place(i - 1_I8P, list%first(:,i))
   enddo
   list%mask = 0_I8P
   list%bytes = bytes
   if (layout%kind == INDEX_EARRAY) then
      call number_slots_earray
   elseif (layout%kind /= INDEX_SINGLE) then
      call number_slots
   endif
   if (error%failed()) return
   select case(layout%kind)
   case(INDEX_SINGLE)
      list%address = layout%address
      if (total /= 1_I8P) call error%set(HDF5_ERROR_FORMAT, 'damaged file: more chunks than one', layout%address)
      if (layout%filters%n > 0_I4P) then
         list%bytes = layout%bytes
         list%mask = layout%mask
      endif
   case(INDEX_IMPLICIT)
      do i = 1_I8P, total
         list%address(i) = layout%address + list%slot(i) * bytes
      enddo
   case(INDEX_EARRAY)
      call list_earray(context, layout, bytes, list, error)
   case default
      call list_fixed(context, layout, list, error)
   endselect
   contains
      subroutine place(number, first)
      !< Return the elements before a chunk of the grid, along each dimension.
      integer(I8P), intent(in)  :: number   !< Chunks before it, the fastest dimension first.
      integer(I8P), intent(out) :: first(:) !< Elements before it.
      integer(I8P)              :: left     !< Chunks left.
      integer(I4P)              :: k        !< Counter.

      left = number
      do k = 1_I4P, r
         first(k) = mod(left, grid(k)) * layout%dims(k)
         left = left / grid(k)
      enddo
      endsubroutine place

      subroutine number_slots()
      !< Number the chunks as in the dataset grown to its limits: so they are in the indexes that have room for all of them.
      integer(I8P) :: step !< Chunks between two of a dimension.
      integer(I8P) :: most !< Chunks along a dimension.
      integer(I4P) :: k    !< Counter.
      integer(I8P) :: j    !< Counter.

      allocate(list%slot(total))
      list%slot = 0_I8P
      step = 1_I8P
      do k = 1_I4P, r
         if (layout%most(k) < dims(k)) then ! without limit: such a dataset has another index
            call error%set(HDF5_ERROR_FORMAT, 'damaged file: the index of the chunks is not for a dataset that can grow', &
                           layout%address)
            return
         endif
         do j = 1_I8P, total
            list%slot(j) = list%slot(j) + list%first(k,j) / layout%dims(k) * step
         enddo
         most = layout%most(k) / layout%dims(k) + min(1_I8P, mod(layout%most(k), layout%dims(k)))
         if (most > ishft(huge(1_I8P), -8) / (step * bytes)) then
            call error%set(HDF5_ERROR_FORMAT, 'damaged file: more chunks than a file can hold', layout%address)
            return
         endif
         step = step * max(1_I8P, most)
      enddo
      list%slots = step
      endsubroutine number_slots

      subroutine number_slots_earray()
      !< Number the chunks as an extensible array does: the dimension without limit moved to be the slowest, the others in their
      !< order, each with the chunks it has at its limit.
      integer(I8P) :: step      !< Chunks between two of a dimension.
      integer(I8P) :: most      !< Chunks along a dimension.
      integer(I4P) :: unlimited !< The dimension without limit.
      integer(I4P) :: k         !< Counter.
      integer(I8P) :: j         !< Counter.

      unlimited = 0_I4P
      do k = 1_I4P, r
         if (layout%most(k) == UNDEFINED_ADDRESS) then
            if (unlimited > 0_I4P) unlimited = -1_I4P
            if (unlimited == 0_I4P) unlimited = k
         elseif (layout%most(k) < dims(k)) then
            unlimited = -1_I4P
         endif
      enddo
      if (unlimited < 1_I4P) then
         call error%set(HDF5_ERROR_FORMAT, 'damaged file: an extensible array of chunks for a dataset that does not grow '// &
                        'one way', layout%address)
         return
      endif
      allocate(list%slot(total))
      list%slot = 0_I8P
      step = 1_I8P
      do k = 1_I4P, r
         if (k == unlimited) cycle
         do j = 1_I8P, total
            list%slot(j) = list%slot(j) + list%first(k,j) / layout%dims(k) * step
         enddo
         most = layout%most(k) / layout%dims(k) + min(1_I8P, mod(layout%most(k), layout%dims(k)))
         if (most > ishft(huge(1_I8P), -8) / (step * bytes)) then
            call error%set(HDF5_ERROR_FORMAT, 'damaged file: more chunks than a file can hold', layout%address)
            return
         endif
         step = step * max(1_I8P, most)
      enddo
      do j = 1_I8P, total
         list%slot(j) = list%slot(j) + list%first(unlimited,j) / layout%dims(unlimited) * step
      enddo
      endsubroutine number_slots_earray
   endsubroutine list_chunks

   recursive subroutine list_btree(context, layout, address, level, list, error)
   !< Append to a list the chunks of a node of a version 1 B-tree, and of those below it.
   type(hdf5_context), intent(inout) :: context  !< The file.
   type(chunk_layout), intent(in)    :: layout   !< How the dataset is divided.
   integer(I8P),       intent(in)    :: address  !< Address of the node.
   integer(I4P),       intent(in)    :: level    !< Its level, -1 if not known.
   type(chunk_list),   intent(inout) :: list     !< The chunks.
   type(hdf5_error),   intent(inout) :: error    !< The error.
   type(byte_cursor)                 :: c        !< Reader of the node.
   integer(I8P), allocatable         :: below(:) !< Children of the node.
   integer(I8P)                      :: used     !< Their number.
   integer(I8P)                      :: key      !< Bytes of a key.
   integer(I8P)                      :: i        !< Counter.
   integer(I4P)                      :: at       !< Level of the node.
   integer(I4P)                      :: k        !< Counter.

   at = level
   ! the offsets of a key are one more than the rank: the last counts the bytes of an element, the characters of a text
   key = 8_I8P + 8_I8P * (layout%rank + merge(0_I4P, 1_I4P, layout%is_text))
   call btree1_node(context, address, 1_I4P, key, at, c, used, error)
   if (error%failed()) return
   if (at > 0_I4P) then
      allocate(below(used))
      do i = 1_I8P, used
         call c%skip(key)
         below(i) = c%get_address(context%osize)
      enddo
      do i = 1_I8P, used
         call list_btree(context, layout, below(i), at - 1_I4P, list, error)
         if (error%failed()) return
      enddo
      return
   endif
   call reserve(list, layout%rank, used)
   if (list%n > context%n) then ! more chunks than bytes: the nodes form a loop
      call error%set(HDF5_ERROR_FORMAT, 'damaged file: the B-tree of the chunks', address)
      return
   endif
   do i = list%n + 1_I8P, list%n + used
      list%bytes(i) = c%get(4)
      list%mask(i) = c%get(4)
      do k = layout%rank, 1_I4P, -1_I4P
         list%first(k,i) = c%get(8)
      enddo
      if (.not.layout%is_text) call c%skip(8_I8P)
      list%address(i) = c%get_address(context%osize)
      if (i > 1_I8P) then
         if (.not.is_after(list%first(:,i), list%first(:,i-1))) then ! this B-tree has no checksum: its order is a check
            call error%set(HDF5_ERROR_FORMAT, 'damaged file: the B-tree of the chunks', address)
            return
         endif
      endif
   enddo
   list%n = list%n + used
   endsubroutine list_btree

   pure function is_after(a, b)
   !< Return true if a chunk comes after another: the slowest dimension counts first.
   integer(I8P), intent(in) :: a(:)     !< Elements before a chunk.
   integer(I8P), intent(in) :: b(:)     !< Elements before the other.
   logical                  :: is_after !< `a` comes after.
   integer(I4P)             :: k        !< Counter.

   is_after = .false.
   do k = size(a, kind=I4P), 1_I4P, -1_I4P
      if (a(k) == b(k)) cycle
      is_after = a(k) > b(k)
      return
   enddo
   endfunction is_after

   subroutine reserve(list, rank, n)
   !< Make room in a list for more chunks.
   type(chunk_list), intent(inout) :: list       !< The list.
   integer(I4P),     intent(in)    :: rank       !< Rank of the dataset.
   integer(I8P),     intent(in)    :: n          !< Chunks to append.
   integer(I8P), allocatable       :: one(:)     !< More room.
   integer(I8P), allocatable       :: two(:,:)   !< More room.
   integer(I8P)                    :: room       !< Chunks of the longer list.
   integer(I8P)                    :: m          !< Chunks in the list.

   if (.not.allocated(list%address)) then
      room = max(64_I8P, n)
      allocate(list%address(room), list%bytes(room), list%mask(room), list%first(rank,room))
      return
   endif
   m = list%n
   if (m + n <= size(list%address, kind=I8P)) return
   room = 2_I8P * (m + n)
   allocate(one(room))
   one(1:m) = list%address(1:m)
   call move_alloc(from=one, to=list%address)
   allocate(one(room))
   one(1:m) = list%bytes(1:m)
   call move_alloc(from=one, to=list%bytes)
   allocate(one(room))
   one(1:m) = list%mask(1:m)
   call move_alloc(from=one, to=list%mask)
   allocate(two(rank,room))
   two(:,1:m) = list%first(:,1:m)
   call move_alloc(from=two, to=list%first)
   endsubroutine reserve

   subroutine list_fixed(context, layout, list, error)
   !< Fill in a list the addresses that a fixed array holds.
   type(hdf5_context), intent(inout) :: context  !< The file.
   type(chunk_layout), intent(in)    :: layout   !< How the dataset is divided.
   type(chunk_list),   intent(inout) :: list     !< The chunks.
   type(hdf5_error),   intent(inout) :: error    !< The error.
   type(byte_cursor)                 :: c        !< Reader of a block.
   logical, allocatable              :: is_there(:) !< Pages in the file.
   integer(I8P)                      :: n        !< Bytes of a block.
   integer(I8P)                      :: client   !< 1 if the chunks have filters.
   integer(I8P)                      :: entry_   !< Bytes of an entry.
   integer(I8P)                      :: page     !< Entries of a page.
   integer(I8P)                      :: pages    !< Number of pages, 0 if there are none.
   integer(I8P)                      :: count    !< Entries.
   integer(I8P)                      :: where    !< Address of a block.
   integer(I8P)                      :: head     !< Bytes before the entries.
   integer(I8P)                      :: mapped   !< Bytes that tell which pages are there.
   integer(I8P)                      :: first    !< Entries before a page.
   integer(I8P)                      :: i        !< Counter.
   integer(I8P)                      :: next     !< Next chunk of the list: their slots grow.
   logical                           :: is_wrong !< The numbers contradict each other.

   n = 8_I8P + context%lsize + context%osize
   call context%load(layout%address, n + 4_I8P, c, error)
   call context%verify(c, n, 'array of the chunks', error)
   if (error%failed()) return
   is_wrong = .not.c%is_text('FAHD')
   is_wrong = is_wrong .or. c%get(1) /= 0_I8P
   client = c%get(1)
   entry_ = c%get(1)
   page = c%get(1)
   count = c%get(context%lsize)
   where = c%get_address(context%osize)
   n = merge(entry_ - context%osize - 4_I8P, 8_I8P, client == 1_I8P) ! bytes of the size of a chunk
   is_wrong = is_wrong .or. page > 31_I8P .or. count /= list%slots .or. n < 1_I8P .or. n > 8_I8P .or. client > 1_I8P .or. &
              (client == 1_I8P .neqv. layout%filters%n > 0_I4P)
   if (is_wrong) then
      call error%set(HDF5_ERROR_FORMAT, 'damaged file: the array of the chunks', layout%address)
      return
   endif
   list%address = UNDEFINED_ADDRESS
   if (where == UNDEFINED_ADDRESS) return
   page = ishft(1_I8P, page)
   head = 6_I8P + context%osize
   if (count <= page) then
      call context%load(where, head + count * entry_ + 4_I8P, c, error)
      call context%verify(c, head + count * entry_, 'array of the chunks', error)
      if (error%failed()) return
      do i = 1_I8P, list%n
         c%at = head + list%slot(i) * entry_
         call get_entry(i)
      enddo
      return
   endif
   pages = (count + page - 1_I8P) / page
   mapped = (pages + 7_I8P) / 8_I8P
   call context%load(where, head + mapped + 4_I8P, c, error)
   call context%verify(c, head + mapped, 'array of the chunks', error)
   if (error%failed()) return
   allocate(is_there(pages))
   do i = 0_I8P, pages - 1_I8P
      is_there(i+1) = btest(c%b(head+i/8+1), int(7_I8P - mod(i, 8_I8P), I4P))
   enddo
   where = where + head + mapped + 4_I8P
   next = 1_I8P
   do first = 0_I8P, count - 1_I8P, page
      n = min(page, count - first) * entry_
      i = next
      do while (next <= list%n)
         if (list%slot(next) >= first + page) exit
         next = next + 1_I8P
      enddo
      if (is_there(first/page+1) .and. next > i) then
         call context%load(where, n + 4_I8P, c, error)
         call context%verify(c, n, 'page of the array of the chunks', error)
         if (error%failed()) return
         do i = i, next - 1_I8P
            c%at = (list%slot(i) - first) * entry_
            call get_entry(i)
         enddo
      endif
      where = where + n + 4_I8P
   enddo
   contains
      subroutine get_entry(k)
      !< Read an entry.
      integer(I8P), intent(in) :: k !< The chunk.

      list%address(k) = c%get_address(context%osize)
      if (client == 1_I8P) then
         list%bytes(k) = c%get(int(entry_ - context%osize - 4_I8P, I4P))
         list%mask(k) = c%get(4)
      endif
      endsubroutine get_entry
   endsubroutine list_fixed

   subroutine list_earray(context, layout, bytes, list, error)
   !< Fill in a list the addresses that an extensible array holds (HDF5 File Format Specification 3.0, VII.B). The array has an
   !< index block with its first elements, then super blocks, each of data blocks that double as they go; the large data blocks
   !< are divided in pages, written only if one of their elements is.
   type(hdf5_context), intent(inout) :: context  !< The file.
   type(chunk_layout), intent(in)    :: layout   !< How the dataset is divided.
   integer(I8P),       intent(in)    :: bytes    !< Bytes of a chunk without filters.
   type(chunk_list),   intent(inout) :: list     !< The chunks, with their slots: their elements in the array.
   type(hdf5_error),   intent(inout) :: error    !< The error.
   type(byte_cursor)                 :: c        !< Reader of a block.
   type(byte_cursor)                 :: index_   !< Reader of the index block.
   integer(I1P), allocatable, target :: index_bytes(:) !< The index block.
   integer(I1P), allocatable, target :: super_bytes(:) !< The last super block read.
   type(byte_cursor)                 :: super    !< Reader of the last super block read.
   type(byte_cursor)                 :: block    !< Reader of the last data block, or page, read.
   integer(I8P)                      :: client   !< 1 if the chunks have filters.
   integer(I8P)                      :: entry_   !< Bytes of an element.
   integer(I8P)                      :: bits     !< Bits of the number of elements the array can have.
   integer(I8P)                      :: first_n  !< Elements of the index block.
   integer(I8P)                      :: least    !< Elements of the smallest data blocks.
   integer(I8P)                      :: pointers !< Data blocks of the smallest super blocks.
   integer(I8P)                      :: page     !< Elements of a page.
   integer(I8P)                      :: where    !< Address of the index block.
   integer(I8P)                      :: supers   !< Super blocks the array can have.
   integer(I8P)                      :: inside   !< Super blocks whose data blocks the index block lists.
   integer(I8P)                      :: blocks_in !< Data blocks the index block lists.
   integer(I8P)                      :: offset   !< Bytes of the offset of a block in the array.
   integer(I8P)                      :: head     !< Bytes before the elements of a data block.
   integer(I8P)                      :: size_n   !< Bytes of the size of a chunk.
   integer(I8P), allocatable         :: start(:) !< Element of the array where each super block starts, after the index block.
   integer(I8P), allocatable         :: start_block(:) !< Data block where each super block starts.
   integer(I8P)                      :: s        !< Slot of a chunk: its element.
   integer(I8P)                      :: u        !< Its super block.
   integer(I8P)                      :: e        !< Its element in the super block.
   integer(I8P)                      :: n_block  !< Elements of a data block of that super block.
   integer(I8P)                      :: d        !< Its data block in the super block.
   integer(I8P)                      :: at       !< Address of a block.
   integer(I8P)                      :: pages    !< Pages of a data block.
   integer(I8P)                      :: p        !< Page of the element.
   integer(I8P)                      :: super_at !< Address of the super block read.
   integer(I8P)                      :: block_at !< Address of the data block, or page, read.
   integer(I8P)                      :: i, k     !< Counters.
   logical                           :: is_wrong !< The numbers contradict each other.

   list%address = UNDEFINED_ADDRESS
   ! the header
   call context%load(layout%address, 16_I8P + 6_I8P * context%lsize + context%osize, c, error)
   call context%verify(c, 12_I8P + 6_I8P * context%lsize + context%osize, 'extensible array of the chunks', error)
   if (error%failed()) return
   is_wrong = .not.c%is_text('EAHD')
   is_wrong = is_wrong .or. c%get(1) /= 0_I8P
   client = c%get(1)
   entry_ = c%get(1)
   bits = c%get(1)
   first_n = c%get(1)
   least = c%get(1)
   pointers = c%get(1)
   page = c%get(1)
   call c%skip(6_I8P * context%lsize) ! counts of what was made: not needed to find the elements
   where = c%get_address(context%osize)
   size_n = entry_ - context%osize - 4_I8P
   is_wrong = is_wrong .or. client > 1_I8P .or. (client == 1_I8P .neqv. layout%filters%n > 0_I4P) .or. &
              bits < 1_I8P .or. bits > 64_I8P .or. least < 1_I8P .or. pointers < 2_I8P .or. page > 31_I8P .or. &
              popcnt(least) /= 1 .or. popcnt(pointers) /= 1 .or. 2_I8P**(bits - 1_I8P) < least .or. &
              (client == 0_I8P .and. entry_ /= context%osize) .or. (client == 1_I8P .and. (size_n < 1_I8P .or. size_n > 8_I8P))
   if (is_wrong) then
      call error%set(HDF5_ERROR_FORMAT, 'damaged file: the extensible array of the chunks', layout%address)
      return
   endif
   if (where == UNDEFINED_ADDRESS) return ! nothing was ever written
   page = ishft(1_I8P, page)
   offset = (bits + 7_I8P) / 8_I8P
   supers = 1_I8P + bits - (bit_size(least) - 1_I8P - leadz(least))
   inside = 2_I8P * (bit_size(pointers) - 1_I8P - leadz(pointers))
   blocks_in = 2_I8P * (pointers - 1_I8P)
   allocate(start(0:supers), start_block(0:supers))
   start(0) = 0_I8P
   start_block(0) = 0_I8P
   do u = 0_I8P, supers - 1_I8P
      start(u+1) = start(u) + ishft(1_I8P, int(u / 2_I8P, I4P)) * elements_of(u)
      start_block(u+1) = start_block(u) + ishft(1_I8P, int(u / 2_I8P, I4P))
   enddo
   ! the index block
   k = 10_I8P + context%osize + first_n * entry_ + blocks_in * context%osize + max(0_I8P, supers - inside) * context%osize
   call context%load(where, k, index_, error)
   call context%verify(index_, k - 4_I8P, 'index block of the extensible array of the chunks', error)
   if (error%failed()) return
   index_bytes = index_%b(1:k) ! a copy: the blocks loaded later may take the place of this one in the context
   index_%b => index_bytes
   if (.not.index_%is_text('EAIB') .or. index_%get(1) /= 0_I8P .or. index_%get(1) /= client .or. &
       index_%get_address(context%osize) /= layout%address) then
      call error%set(HDF5_ERROR_FORMAT, 'damaged file: the index block of the extensible array of the chunks', where)
      return
   endif
   super_at = UNDEFINED_ADDRESS
   block_at = UNDEFINED_ADDRESS
   do i = 1_I8P, list%n
      s = list%slot(i)
      if (s < first_n) then
         index_%at = 6_I8P + context%osize + s * entry_
         call get_entry(index_, i)
         cycle
      endif
      s = s - first_n
      u = bit_size(s) - 1_I8P - leadz(s / least + 1_I8P) ! the super block: log2 of the elements before it, in units of the least
      if (u >= supers) cycle                             ! beyond what the array can hold: never written
      e = s - start(u)
      n_block = elements_of(u)
      d = e / n_block
      e = mod(e, n_block)
      if (u < inside) then ! a data block listed by the index block
         index_%at = 6_I8P + context%osize + first_n * entry_ + (start_block(u) + d) * context%osize
         at = index_%get_address(context%osize)
         pages = 0_I8P
      else                 ! a data block listed by a super block
         index_%at = 6_I8P + context%osize + first_n * entry_ + blocks_in * context%osize + (u - inside) * context%osize
         at = index_%get_address(context%osize)
         if (at == UNDEFINED_ADDRESS) cycle
         pages = 0_I8P
         if (n_block > page) pages = n_block / page
         if (at /= super_at) then
            k = 10_I8P + context%osize + offset + ishft(1_I8P, int(u / 2_I8P, I4P)) * ((pages + 7_I8P) / 8_I8P + &
                context%osize)
            call context%load(at, k, super, error)
            call context%verify(super, k - 4_I8P, 'super block of the extensible array of the chunks', error)
            if (error%failed()) return
            super_bytes = super%b(1:k) ! a copy, as that of the index block
            super%b => super_bytes
            if (.not.super%is_text('EASB') .or. super%get(1) /= 0_I8P .or. super%get(1) /= client .or. &
                super%get_address(context%osize) /= layout%address) then
               call error%set(HDF5_ERROR_FORMAT, 'damaged file: a super block of the extensible array of the chunks', at)
               return
            endif
            super_at = at
         endif
         if (pages > 0_I8P) then ! the page of the element must be there
            p = d * pages + e / page
            k = 6_I8P + context%osize + offset + p / 8_I8P
            if (.not.btest(super%b(k+1), int(7_I8P - mod(p, 8_I8P), I4P))) cycle
         endif
         super%at = 6_I8P + context%osize + offset + ishft(1_I8P, int(u / 2_I8P, I4P)) * ((pages + 7_I8P) / 8_I8P) + &
                    d * context%osize
         at = super%get_address(context%osize)
      endif
      if (at == UNDEFINED_ADDRESS) cycle
      head = 6_I8P + context%osize + offset
      if (pages > 0_I8P) then ! a page: its elements and its checksum, after the head of the data block and its checksum
         at = at + head + 4_I8P + (e / page) * (page * entry_ + 4_I8P)
         if (at /= block_at) then
            call context%load(at, page * entry_ + 4_I8P, block, error, is_passing=.true.)
            call context%verify(block, page * entry_, 'page of the extensible array of the chunks', error)
            if (error%failed()) return
            block_at = at
         endif
         block%at = mod(e, page) * entry_
      else
         if (at /= block_at) then
            call context%load(at, head + n_block * entry_ + 4_I8P, block, error, is_passing=.true.)
            call context%verify(block, head + n_block * entry_, 'data block of the extensible array of the chunks', error)
            if (error%failed()) return
            if (.not.block%is_text('EADB') .or. block%get(1) /= 0_I8P .or. block%get(1) /= client .or. &
                block%get_address(context%osize) /= layout%address) then
               call error%set(HDF5_ERROR_FORMAT, 'damaged file: a data block of the extensible array of the chunks', at)
               return
            endif
            block_at = at
         endif
         block%at = head + e * entry_
      endif
      call get_entry(block, i)
   enddo
   contains
      pure function elements_of(v) result(n)
      !< Return the elements of a data block of a super block.
      integer(I8P), intent(in) :: v !< The super block.
      integer(I8P)             :: n !< Its elements.

      n = ishft(1_I8P, int((v + 1_I8P) / 2_I8P, I4P)) * least
      endfunction elements_of

      subroutine get_entry(cursor, j)
      !< Read the element of a chunk.
      type(byte_cursor), intent(inout) :: cursor !< Reader at the element.
      integer(I8P),      intent(in)    :: j      !< The chunk.

      list%address(j) = cursor%get_address(context%osize)
      if (client == 1_I8P) then
         list%bytes(j) = cursor%get(int(size_n, I4P))
         list%mask(j) = cursor%get(4)
      else
         list%bytes(j) = bytes
      endif
      endsubroutine get_entry
   endsubroutine list_earray

   subroutine list_btree2(context, layout, dims, bytes, list, error)
   !< List the chunks that a version 2 B-tree holds (HDF5 File Format Specification 3.0, III.A.2, records of type 10 and 11):
   !< each record has the address of a chunk, its size and filters if it has filters, and its place, in chunks, the slowest
   !< dimension first. The chunks beyond the dimensions of the dataset are left out.
   type(hdf5_context), intent(inout) :: context  !< The file.
   type(chunk_layout), intent(in)    :: layout   !< How the dataset is divided.
   integer(I8P),       intent(in)    :: dims(:)  !< Its dimensions.
   integer(I8P),       intent(in)    :: bytes    !< Bytes of a chunk without filters.
   type(chunk_list),   intent(out)   :: list     !< The chunks.
   type(hdf5_error),   intent(inout) :: error    !< The error.
   type(btree2_tree)                 :: tree     !< The B-tree.
   integer(I1P), allocatable         :: records(:,:) !< Its records.
   integer(I8P)                      :: size_n   !< Bytes of the size of a chunk, if it has filters.
   integer(I8P)                      :: record   !< Bytes of a record.
   integer(I8P)                      :: at       !< Bytes of a record before a field.
   integer(I8P)                      :: place    !< Elements before the chunk, one way.
   integer(I8P)                      :: i        !< Counter.
   integer(I4P)                      :: r        !< Rank.
   integer(I4P)                      :: k        !< Counter.
   logical                           :: is_inside !< The chunk is in the dataset.

   r = layout%rank
   size_n = 0_I8P
   if (layout%filters%n > 0_I4P) size_n = min(8_I8P, 1_I8P + (bit_size(bytes) - 1_I8P - leadz(bytes) + 8_I8P) / 8_I8P)
   if (layout%filters%n > 0_I4P .and. layout%size_bytes > 0_I8P) size_n = layout%size_bytes
   record = context%osize + 8_I8P * r
   if (size_n > 0_I8P) record = record + size_n + 4_I8P
   call btree2_open(context, layout%address, merge(11_I4P, 10_I4P, size_n > 0_I8P), record, tree, error)
   if (error%failed()) return
   call btree2_all(context, tree, records, error)
   if (error%failed()) return
   call reserve(list, r, size(records, 2, kind=I8P))
   list%n = 0_I8P
   do i = 1_I8P, size(records, 2, kind=I8P)
      list%n = list%n + 1_I8P
      list%address(list%n) = little(1_I8P, int(context%osize, I8P))
      at = context%osize
      list%bytes(list%n) = bytes
      list%mask(list%n) = 0_I8P
      if (size_n > 0_I8P) then
         list%bytes(list%n) = little(at + 1_I8P, size_n)
         list%mask(list%n) = little(at + size_n + 1_I8P, 4_I8P)
         at = at + size_n + 4_I8P
      endif
      is_inside = .true.
      do k = r, 1_I4P, -1_I4P
         place = little(at + 1_I8P, 8_I8P)
         at = at + 8_I8P
         if (place < 0_I8P .or. place > (huge(1_I8P) - 1_I8P) / layout%dims(k)) then
            call error%set(HDF5_ERROR_FORMAT, 'damaged file: the B-tree of the chunks', layout%address)
            return
         endif
         list%first(k,list%n) = place * layout%dims(k)
         is_inside = is_inside .and. list%first(k,list%n) < dims(k)
      enddo
      if (.not.is_inside) list%n = list%n - 1_I8P
   enddo
   contains
      function little(first, n) result(v)
      !< Return the number of n bytes, little-endian, at a byte of the current record.
      integer(I8P), intent(in) :: first !< Its first byte, from 1.
      integer(I8P), intent(in) :: n     !< Its bytes.
      integer(I8P)             :: v     !< The number; all bits set if all its bytes are.
      integer(I8P)             :: j     !< Counter.

      v = 0_I8P
      do j = n, 1_I8P, -1_I8P
         v = ior(ishft(v, 8), iand(int(records(first+j-1,i), I8P), 255_I8P))
      enddo
      if (n == 8_I8P .or. v /= ishft(1_I8P, int(8_I8P * n, I4P)) - 1_I8P) return
      if (n == context%osize) v = UNDEFINED_ADDRESS ! an address with all its bits set: nowhere
      endfunction little
   endsubroutine list_btree2

   subroutine read_chunk(context, layout, list, i, wanted, bytes, error)
   !< Read a chunk and take it back through its filters.
   type(hdf5_context),        intent(inout) :: context  !< The file.
   type(chunk_layout),        intent(in)    :: layout   !< How the dataset is divided.
   type(chunk_list),          intent(in)    :: list     !< The chunks.
   integer(I8P),              intent(in)    :: i        !< The chunk.
   integer(I8P),              intent(in)    :: wanted   !< Bytes of its data.
   integer(I1P), allocatable, intent(inout) :: bytes(:) !< Its data.
   type(hdf5_error),          intent(inout) :: error    !< The error.
   integer(I8P)                             :: n        !< Its bytes.
   integer(I4P)                             :: stat     !< Status of the allocation.

   n = list%bytes(i)
   if (list%address(i) < 0_I8P .or. n < 1_I8P .or. n > context%n) then
      call error%set(HDF5_ERROR_FORMAT, 'damaged file: a chunk is not in the file', layout%address)
      return
   endif
   if (allocated(bytes)) then
      if (size(bytes, kind=I8P) < n) deallocate(bytes)
   endif
   if (.not.allocated(bytes)) allocate(bytes(n), stat=stat)
   if (.not.allocated(bytes)) then
      call error%set(HDF5_ERROR_MEMORY, 'no memory for a chunk of '//text_of(n)//' bytes')
      return
   endif
   call context%store%read_I1P(context%base + list%address(i), bytes, n, error)
   if (error%failed()) return
   call undo_filters(layout%filters, list%mask(i), bytes, n, wanted, list%address(i), error)
   endsubroutine read_chunk
#define VARTYPE integer(I1P)
#define CHUNK_VALUES chunk_values_I1P
#include "hdfor_chunk_values.INC"
#define VARTYPE integer(I2P)
#define CHUNK_VALUES chunk_values_I2P
#include "hdfor_chunk_values.INC"
#define VARTYPE integer(I4P)
#define CHUNK_VALUES chunk_values_I4P
#include "hdfor_chunk_values.INC"
#define VARTYPE integer(I8P)
#define CHUNK_VALUES chunk_values_I8P
#include "hdfor_chunk_values.INC"
#define VARTYPE real(R4P)
#define CHUNK_VALUES chunk_values_R4P
#include "hdfor_chunk_values.INC"
#define VARTYPE real(R8P)
#define CHUNK_VALUES chunk_values_R8P
#include "hdfor_chunk_values.INC"
#define VARTYPE integer(I1P)
#define CHUNK_BOX chunk_box_I1P
#include "hdfor_chunk_box.INC"
#define VARTYPE integer(I2P)
#define CHUNK_BOX chunk_box_I2P
#include "hdfor_chunk_box.INC"
#define VARTYPE integer(I4P)
#define CHUNK_BOX chunk_box_I4P
#include "hdfor_chunk_box.INC"
#define VARTYPE integer(I8P)
#define CHUNK_BOX chunk_box_I8P
#include "hdfor_chunk_box.INC"
#define VARTYPE real(R4P)
#define CHUNK_BOX chunk_box_R4P
#include "hdfor_chunk_box.INC"
#define VARTYPE real(R8P)
#define CHUNK_BOX chunk_box_R8P
#include "hdfor_chunk_box.INC"
endmodule hdfor_chunk
