!< HDFor, a file being read: its store, its superblock and the blocks of metadata in memory.
module hdfor_context
!< HDFor, a file being read: its store, its superblock and the blocks of metadata in memory.
!<
!< Every structure of the file is read through `load`, which checks that it lies in the file before any memory is
!< allocated, and keeps it: finding a thousand names in a group reads the top of its B-tree once. A cursor is valid until
!< the next `load`, which may give its memory to another block; a pinned block stays until another one is pinned.
use hdfor_bytes, only : byte_cursor, UNDEFINED_ADDRESS
use hdfor_checksum, only : lookup3
use hdfor_error, only : hdf5_error, text_of, HDF5_ERROR_CHECKSUM, HDF5_ERROR_FORMAT, HDF5_ERROR_MEMORY
use hdfor_store, only : byte_store
use penf, only : I1P, I4P, I8P
implicit none
private
public :: hdf5_context

integer(I4P), parameter :: SLOTS  = 512_I4P !< Blocks kept.
integer(I4P), parameter :: PINNED = 0_I4P   !< The slot of the pinned block.

type :: metadata_block
   !< A block of metadata in memory.
   integer(I8P)                      :: address = UNDEFINED_ADDRESS !< Its address.
   integer(I8P)                      :: n = 0_I8P                   !< Its bytes.
   logical                           :: is_verified = .false.       !< Its checksum was verified.
   integer(I1P), pointer, contiguous :: b(:) => null()              !< The bytes.
endtype metadata_block

type :: hdf5_context
   !< A file being read.
   class(byte_store), allocatable     :: store         !< The bytes of the file.
   integer(I8P)                       :: base = 0_I8P  !< Byte of the file where the addresses start.
   integer(I8P)                       :: n = 0_I8P     !< Bytes of the file after the base.
   integer(I8P)                       :: root = UNDEFINED_ADDRESS !< Address of the root group's header.
   integer(I4P)                       :: osize = 8_I4P !< Bytes of an address.
   integer(I4P)                       :: lsize = 8_I4P !< Bytes of a length.
   type(metadata_block), allocatable  :: blocks(:)     !< The blocks in memory.
   contains
      procedure, pass(self) :: forget !< Free the blocks in memory.
      procedure, pass(self) :: load   !< Bring a block in memory.
      procedure, pass(self) :: peek   !< Bring in memory what there is of a block of unknown size.
      procedure, pass(self) :: verify !< Verify the checksum that follows the bytes of a block.
      procedure, pass(self) :: verify_hole !< Verify the checksum inside a block.
endtype hdf5_context
contains
   subroutine load(self, address, n, cursor, error, is_pinned)
   !< Bring `n` bytes of metadata in memory, and return a cursor at their start.
   class(hdf5_context), intent(inout)        :: self      !< The file.
   integer(I8P),        intent(in)           :: address   !< Address of the block.
   integer(I8P),        intent(in)           :: n         !< Its bytes.
   type(byte_cursor),   intent(out)          :: cursor    !< Its reader.
   type(hdf5_error),    intent(inout)        :: error     !< The error.
   logical,             intent(in), optional :: is_pinned !< Keep the block until another one is pinned.
   integer(I4P)                              :: slot      !< Slot of the block.
   integer(I4P)                              :: stat      !< Status of the allocation.

   if (error%failed()) return
   if (address < 0_I8P .or. n < 0_I8P .or. address > self%n .or. n > self%n - address) then
      call error%set(HDF5_ERROR_FORMAT, 'damaged file: '//text_of(n)//' bytes at address '//text_of(address)// &
                     ' are not in the file', address)
      return
   endif
   if (.not.allocated(self%blocks)) allocate(self%blocks(0:SLOTS-1))
   slot = 1_I4P + int(mod(ieor(ishft(address, -3), ishft(address, -14)), int(SLOTS - 1_I4P, I8P)), I4P)
   if (present(is_pinned)) then
      if (is_pinned) slot = PINNED
   endif
   if (self%blocks(slot)%address /= address .or. self%blocks(slot)%n < n) then
      if (associated(self%blocks(slot)%b)) deallocate(self%blocks(slot)%b)
      self%blocks(slot)%address = UNDEFINED_ADDRESS
      self%blocks(slot)%is_verified = .false.
      allocate(self%blocks(slot)%b(max(1_I8P, n)), stat=stat)
      if (stat /= 0_I4P) then
         nullify(self%blocks(slot)%b)
         call error%set(HDF5_ERROR_MEMORY, 'no memory for a block of '//text_of(n)//' bytes', address)
         return
      endif
      call self%store%read_I1P(self%base + address, self%blocks(slot)%b, n, error)
      if (error%failed()) return
      self%blocks(slot)%address = address
      self%blocks(slot)%n = n
   endif
   cursor%b => self%blocks(slot)%b
   cursor%n = n
   cursor%address = address
   cursor%slot = slot
   endsubroutine load

   subroutine peek(self, address, n, cursor, error)
   !< Bring in memory `n` bytes, or as many as the file has: for a block that tells its own size.
   class(hdf5_context), intent(inout) :: self    !< The file.
   integer(I8P),        intent(in)    :: address !< Address of the block.
   integer(I8P),        intent(in)    :: n       !< Bytes wanted.
   type(byte_cursor),   intent(out)   :: cursor  !< Its reader.
   type(hdf5_error),    intent(inout) :: error   !< The error.

   if (address >= 0_I8P .and. address <= self%n) then
      call self%load(address, min(n, self%n - address), cursor, error)
   else
      call self%load(address, n, cursor, error) ! outside the file: the error is there
   endif
   endsubroutine peek

   subroutine verify(self, cursor, n, what, error)
   !< Verify the checksum that follows the first `n` bytes of a block.
   class(hdf5_context), intent(inout) :: self   !< The file.
   type(byte_cursor),   intent(in)    :: cursor !< The block.
   integer(I8P),        intent(in)    :: n      !< Bytes covered by the checksum.
   character(*),        intent(in)    :: what   !< Name of the structure.
   type(hdf5_error),    intent(inout) :: error  !< The error.
   type(byte_cursor)                  :: stored !< Reader of the checksum.

   if (error%failed()) return
   if (n + 4_I8P > cursor%n) then
      call error%set(HDF5_ERROR_FORMAT, 'damaged file: the '//what//' is cut', cursor%address)
      return
   endif
   if (self%blocks(cursor%slot)%is_verified) return
   stored = cursor
   stored%at = n
   if (stored%get(4) /= lookup3(cursor%b, n)) then
      call error%set(HDF5_ERROR_CHECKSUM, 'damaged file: the checksum of the '//what//' does not match', cursor%address)
      return
   endif
   self%blocks(cursor%slot)%is_verified = .true.
   endsubroutine verify

   subroutine verify_hole(self, cursor, hole, what, error)
   !< Verify the checksum of a whole block that holds it inside, where it counts as zero.
   class(hdf5_context), intent(inout) :: self     !< The file.
   type(byte_cursor),   intent(in)    :: cursor   !< The block.
   integer(I8P),        intent(in)    :: hole     !< Bytes before the checksum.
   character(*),        intent(in)    :: what     !< Name of the structure.
   type(hdf5_error),    intent(inout) :: error    !< The error.
   type(byte_cursor)                  :: stored   !< Reader of the checksum.
   integer(I1P), allocatable          :: copy(:)  !< The block.
   logical                            :: is_right !< The checksum matches.

   if (error%failed()) return
   if (hole + 4_I8P > cursor%n) then
      call error%set(HDF5_ERROR_FORMAT, 'damaged file: the '//what//' is cut', cursor%address)
      return
   endif
   if (self%blocks(cursor%slot)%is_verified) return
   stored = cursor
   stored%at = hole
   ! on a copy: nvfortran 26.9 -fast does not see in lookup3 the zeros written in the block itself
   allocate(copy(cursor%n))
   copy = cursor%b(1:cursor%n)
   copy(hole+1:hole+4) = 0_I1P
   is_right = lookup3(copy, cursor%n) == stored%get(4)
   if (.not.is_right) then
      call error%set(HDF5_ERROR_CHECKSUM, 'damaged file: the checksum of the '//what//' does not match', cursor%address)
      return
   endif
   self%blocks(cursor%slot)%is_verified = .true.
   endsubroutine verify_hole

   subroutine forget(self)
   !< Free the blocks in memory.
   class(hdf5_context), intent(inout) :: self !< The file.
   integer(I4P)                       :: i    !< Counter.

   if (.not.allocated(self%blocks)) return
   do i = 0_I4P, SLOTS - 1_I4P
      if (associated(self%blocks(i)%b)) deallocate(self%blocks(i)%b)
   enddo
   deallocate(self%blocks)
   endsubroutine forget
endmodule hdfor_context
