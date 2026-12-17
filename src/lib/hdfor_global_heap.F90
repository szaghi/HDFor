!< HDFor, the global heap: where the bytes of variable-length data are kept.
module hdfor_global_heap
!< HDFor, the global heap: where the bytes of variable-length data are kept (HDF5 File Format Specification 3.0, III.E).
!<
!< A collection (`GCOL`) holds objects, each with its index, its bytes and padding to 8; the object 0 is the free space at
!< its end. An element of variable length is its length, the address of a collection and the index of an object in it.
!< The last collection read is kept: the elements of a dataset are mostly in one, one after the other.
use hdfor_bytes, only : byte_cursor, UNDEFINED_ADDRESS
use hdfor_context, only : hdf5_context
use hdfor_error, only : hdf5_error, text_of, HDF5_ERROR_FORMAT
use penf, only : I1P, I4P, I8P
implicit none
private
public :: global_heap
public :: heap_bytes

integer(I8P), parameter :: COLLECTION_MIN = 4096_I8P !< Fewest bytes of a collection.

type :: global_heap
   !< The last collection of the global heap read.
   integer(I8P)              :: address = UNDEFINED_ADDRESS !< Its address.
   integer(I1P), allocatable :: b(:)                        !< Its bytes.
endtype global_heap
contains
   subroutine heap_bytes(context, heap, address, index, bytes, error)
   !< Return the bytes of an object of the global heap: of a collection, by its index.
   type(hdf5_context),        intent(inout) :: context  !< The file.
   type(global_heap),         intent(inout) :: heap     !< The last collection read.
   integer(I8P),              intent(in)    :: address  !< Address of the collection.
   integer(I8P),              intent(in)    :: index    !< Index of the object.
   integer(I1P), allocatable, intent(out)   :: bytes(:) !< Its bytes.
   type(hdf5_error),          intent(inout) :: error    !< The error.
   integer(I8P)                             :: at       !< Bytes of the collection before an object.
   integer(I8P)                             :: number   !< Index of an object.
   integer(I8P)                             :: n        !< Its bytes.

   if (heap%address /= address) call read_collection(context, heap, address, error)
   if (error%failed()) return
   at = 8_I8P + context%lsize
   do while (at + 8_I8P + context%lsize <= size(heap%b, kind=I8P))
      number = field(at, 2_I8P)
      n = field(at + 8_I8P, int(context%lsize, I8P))
      if (number == 0_I8P) exit ! the free space: the objects are before it
      if (n < 0_I8P .or. at + 8_I8P + context%lsize + n > size(heap%b, kind=I8P)) exit
      if (number == index) then
         bytes = heap%b(at+8+context%lsize+1:at+8+context%lsize+n)
         return
      endif
      at = at + 8_I8P + context%lsize + (n + 7_I8P) / 8_I8P * 8_I8P
   enddo
   call error%set(HDF5_ERROR_FORMAT, 'damaged file: no object '//text_of(index)//' in the global heap at '// &
                  text_of(address), address)
   contains
      function field(first, width) result(value_)
      !< Return a number of the collection, little-endian.
      integer(I8P), intent(in) :: first  !< Bytes before it.
      integer(I8P), intent(in) :: width  !< Its bytes.
      integer(I8P)             :: value_ !< The number.
      integer(I8P)             :: k      !< Counter.

      value_ = 0_I8P
      do k = width, 1_I8P, -1_I8P
         value_ = ishft(value_, 8) + iand(int(heap%b(first+k), I8P), 255_I8P)
      enddo
      endfunction field
   endsubroutine heap_bytes

   subroutine read_collection(context, heap, address, error)
   !< Read a collection of the global heap, whole.
   type(hdf5_context), intent(inout) :: context !< The file.
   type(global_heap),  intent(inout) :: heap    !< The collection.
   integer(I8P),       intent(in)    :: address !< Its address.
   type(hdf5_error),   intent(inout) :: error   !< The error.
   type(byte_cursor)                 :: c       !< Reader of its head, then of it.
   integer(I8P)                      :: n       !< Its bytes.
   integer(I8P)                      :: version !< Its version.
   logical                           :: is_gcol !< Its signature is there.

   heap%address = UNDEFINED_ADDRESS
   if (allocated(heap%b)) deallocate(heap%b)
   if (address == UNDEFINED_ADDRESS .or. address < 0_I8P .or. address + 16_I8P > context%n) then
      call error%set(HDF5_ERROR_FORMAT, 'damaged file: a collection of the global heap at '//text_of(address), address)
      return
   endif
   call context%load(address, 8_I8P + int(context%lsize, I8P), c, error, is_passing=.true.)
   if (error%failed()) return
   is_gcol = c%is_text('GCOL')
   version = c%get(1)
   call c%skip(3_I8P)
   n = c%get(context%lsize)
   if (.not.is_gcol .or. version /= 1_I8P .or. c%short .or. n < COLLECTION_MIN .or. address + n > context%n) then
      call error%set(HDF5_ERROR_FORMAT, 'damaged file: a collection of the global heap at '//text_of(address), address)
      return
   endif
   call context%load(address, n, c, error, is_passing=.true.)
   if (error%failed()) return
   heap%b = c%b(1:n)
   heap%address = address
   endsubroutine read_collection
endmodule hdfor_global_heap
