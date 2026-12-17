!< HDFor, the chunks of a dataset, read.
module hdfor_chunk
!< HDFor, the chunks of a dataset, read (HDF5 File Format Specification 3.0, sections III.A.1, IV.A.2.i, VII).
!<
!< The chunks are listed first, from whichever index the dataset has; then each one is read, taken back through its filters
!< and copied where it belongs. The elements of a chunk that is not in the file have the fill value.
use hdfor_btree, only : btree1_node
use hdfor_bytes, only : byte_cursor, UNDEFINED_ADDRESS
use hdfor_context, only : hdf5_context
use hdfor_error, only : hdf5_error, text_of, HDF5_ERROR_FORMAT, HDF5_ERROR_MEMORY
use hdfor_filter, only : filter_pipeline, undo_filters
use hdfor_selection, only : data_box
use penf, only : I1P, I2P, I4P, I8P, R4P, R8P
implicit none
private
public :: chunk_layout
public :: chunk_values_I1P, chunk_values_I2P, chunk_values_I4P, chunk_values_I8P, chunk_values_R4P, chunk_values_R8P
public :: chunk_box_I1P, chunk_box_I2P, chunk_box_I4P, chunk_box_I8P, chunk_box_R4P, chunk_box_R8P
public :: CHUNK_RANK_MAX
public :: INDEX_BTREE, INDEX_FIXED, INDEX_IMPLICIT, INDEX_SINGLE

integer(I4P), parameter :: CHUNK_RANK_MAX = 8_I4P !< Largest rank: that of a text has one more dimension, its characters.
integer(I4P), parameter :: INDEX_BTREE    = 0_I4P !< The chunks are listed by a version 1 B-tree.
integer(I4P), parameter :: INDEX_SINGLE   = 1_I4P !< There is one chunk.
integer(I4P), parameter :: INDEX_IMPLICIT = 2_I4P !< The chunks follow each other.
integer(I4P), parameter :: INDEX_FIXED    = 3_I4P !< The chunks are listed by an array.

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
   if (layout%kind /= INDEX_SINGLE) call number_slots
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
