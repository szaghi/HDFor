!< HDFor, a file being read: its store, its superblock and the blocks of metadata in memory.
module hdfor_context
!< HDFor, a file being read: its store, its superblock and the blocks of metadata in memory.
!<
!< Every structure of the file is read through `load`, which checks that it lies in the file before any memory is
!< allocated, and keeps it: finding a thousand names in a group reads the top of its B-tree once. A cursor is valid until
!< the next `load`, which may give its memory to another block; a pinned block stays until another one is pinned, and some
!< remain in memory after that: the names of the groups of a path are asked for in turn. The headers of
!< the objects, read once each when a file is read through, have slots of their own: they must not take the place of the
!< nodes of a B-tree or of the blocks of a heap, which every name of a group needs.
!<
!< Small blocks are taken from pages of the file, kept too: the structures of a group are close to each other, and Fortran's
!< runtimes read many kilobytes for a small request anyway.
use hdfor_bytes, only : byte_cursor, UNDEFINED_ADDRESS
use hdfor_checksum, only : lookup3
use hdfor_error, only : hdf5_error, text_of, HDF5_ERROR_CHECKSUM, HDF5_ERROR_FORMAT, HDF5_ERROR_MEMORY
use hdfor_store, only : byte_store
use penf, only : I1P, I4P, I8P
implicit none
private
public :: hdf5_context

integer(I4P), parameter :: PINNED    = 4_I4P           !< The first slots, of the pinned blocks.
integer(I4P), parameter :: PASSING   = 256_I4P         !< Slots, after them, of the blocks likely read once.
integer(I4P), parameter :: SHARED    = 4096_I4P        !< Slots, after them, of the blocks that many searches read.
integer(I4P), parameter :: OWN       = PINNED + PASSING !< Slots before the shared ones.
integer(I8P), parameter :: HELD_MAX  = 67108864_I8P    !< Bytes of the shared blocks above which they are forgotten.
integer(I8P), parameter :: PAGE      = 65536_I8P       !< Bytes of a page.
integer(I4P), parameter :: PAGES     = 1024_I4P        !< Pages kept.

type :: metadata_block
   !< A block of metadata in memory.
   integer(I8P)                      :: address = UNDEFINED_ADDRESS !< Its address.
   integer(I8P)                      :: n = 0_I8P                   !< Its bytes.
   logical                           :: is_verified = .false.       !< Its checksum was verified.
   integer(I1P), pointer, contiguous :: b(:) => null()              !< The bytes.
endtype metadata_block

type :: file_page
   !< A page of the file in memory.
   integer(I8P)              :: number = -1_I8P !< Its number, from 0.
   integer(I1P), allocatable :: b(:)            !< Its bytes.
endtype file_page

type :: hdf5_context
   !< A file being read.
   class(byte_store), allocatable     :: store         !< The bytes of the file.
   integer(I8P)                       :: base = 0_I8P  !< Byte of the file where the addresses start.
   integer(I8P)                       :: n = 0_I8P     !< Bytes of the file after the base.
   integer(I8P)                       :: root = UNDEFINED_ADDRESS !< Address of the root group's header.
   integer(I8P)                       :: extension = UNDEFINED_ADDRESS !< Address of the superblock's extension, if any.
   integer(I4P)                       :: osize = 8_I4P !< Bytes of an address.
   logical                            :: is_live = .false. !< Another program writes it (`refresh` was called): past the end
                                                           !< known, its size is asked again.
   integer(I4P)                       :: lsize = 8_I4P !< Bytes of a length.
   logical                            :: is_for_change = .false. !< Opened to be changed: a message no reader understands,
                                                               !< flagged so (bit 3), refuses its object.
   type(metadata_block), allocatable  :: blocks(:)     !< The blocks in memory.
   integer(I8P)                       :: held = 0_I8P  !< Bytes of the shared ones.
   integer(I4P)                       :: first_pinned = 0_I4P !< Where the last block was pinned.
   type(file_page), allocatable       :: pages(:)      !< The pages in memory.
   contains
      procedure, pass(self) :: forget !< Free the blocks in memory.
      procedure, pass(self) :: load   !< Bring a block in memory.
      procedure, pass(self) :: peek   !< Bring in memory what there is of a block of unknown size.
      procedure, pass(self) :: verify !< Verify the checksum that follows the bytes of a block.
      procedure, pass(self) :: verify_hole !< Verify the checksum inside a block.
endtype hdf5_context
contains
   subroutine load(self, address, n, cursor, error, is_pinned, is_passing)
   !< Bring `n` bytes of metadata in memory, and return a cursor at their start.
   class(hdf5_context), intent(inout)        :: self      !< The file.
   integer(I8P),        intent(in)           :: address   !< Address of the block.
   integer(I8P),        intent(in)           :: n         !< Its bytes.
   type(byte_cursor),   intent(out)          :: cursor    !< Its reader.
   type(hdf5_error),    intent(inout)        :: error     !< The error.
   logical,             intent(in), optional :: is_pinned !< Keep the block until another one is pinned.
   logical,             intent(in), optional :: is_passing !< The block is likely read once.
   integer(I8P)                              :: key       !< Address, mixed.
   integer(I4P)                              :: slot      !< Slot of the block.
   integer(I4P)                              :: stat      !< Status of the allocation.

   if (error%failed()) return
   if (self%is_live .and. address >= 0_I8P .and. n >= 0_I8P) then ! another program writes it: past the end known, it may
      if (address > self%n .or. n > self%n - address) then       ! have grown since (szaghi/HDFor#4 6.2)
         call self%store%regrow
         self%n = self%store%bytes() - self%base
      endif
   endif
   if (address < 0_I8P .or. n < 0_I8P .or. address > self%n .or. n > self%n - address) then
      call error%set(HDF5_ERROR_FORMAT, 'damaged file: '//text_of(n)//' bytes at address '//text_of(address)// &
                     ' are not in the file', address)
      return
   endif
   if (.not.allocated(self%blocks)) allocate(self%blocks(OWN+SHARED))
   key = ieor(ishft(address, -3), ishft(address, -14))
   slot = 1_I4P + OWN + int(mod(key, int(SHARED, I8P)), I4P)
   if (present(is_passing)) then
      if (is_passing) slot = 1_I4P + PINNED + int(mod(key, int(PASSING, I8P)), I4P)
   endif
   if (present(is_pinned)) then
      if (is_pinned) then
         do slot = 1_I4P, PINNED - 1_I4P
            if (self%blocks(slot)%address == address) exit
         enddo
         if (self%blocks(slot)%address /= address) then ! the one pinned first leaves its place
            self%first_pinned = mod(self%first_pinned, PINNED) + 1_I4P
            slot = self%first_pinned
         endif
      endif
   endif
   if (self%blocks(slot)%address /= address .or. self%blocks(slot)%n < n) then
      if (slot > OWN .and. self%held + n > HELD_MAX) call forget_shared(self)
      call free(self, slot)
      allocate(self%blocks(slot)%b(max(1_I8P, n)), stat=stat)
      if (stat /= 0_I4P) then
         nullify(self%blocks(slot)%b)
         call error%set(HDF5_ERROR_MEMORY, 'no memory for a block of '//text_of(n)//' bytes', address)
         return
      endif
      call fetch(self, self%base + address, n, self%blocks(slot)%b, error)
      if (error%failed()) return
      self%blocks(slot)%address = address
      self%blocks(slot)%n = n
      if (slot > OWN) self%held = self%held + n
   endif
   cursor%b => self%blocks(slot)%b
   cursor%n = n
   cursor%address = address
   cursor%slot = slot
   endsubroutine load

   subroutine fetch(self, position, n, bytes, error)
   !< Read bytes of the file, a few from the pages in memory, many directly.
   class(hdf5_context), intent(inout) :: self     !< The file.
   integer(I8P),        intent(in)    :: position !< Byte of the file.
   integer(I8P),        intent(in)    :: n        !< How many.
   integer(I1P),        intent(inout) :: bytes(n) !< The bytes.
   type(hdf5_error),    intent(inout) :: error    !< The error.
   integer(I8P)                       :: number   !< Number of a page.
   integer(I8P)                       :: done     !< Bytes copied.
   integer(I8P)                       :: at       !< Bytes before them in the page.
   integer(I8P)                       :: part     !< Bytes to copy from it.
   integer(I8P)                       :: size_    !< Bytes of the page: the last one is shorter.
   integer(I4P)                       :: slot     !< Its place.

   if (n > PAGE / 4_I8P) then
      call self%store%read_I1P(position, bytes, n, error)
      return
   endif
   if (.not.allocated(self%pages)) allocate(self%pages(0:PAGES-1))
   done = 0_I8P
   do while (done < n)
      number = (position + done) / PAGE
      slot = int(mod(number, int(PAGES, I8P)), I4P)
      if (self%pages(slot)%number /= number) then
         size_ = min(PAGE, self%store%bytes() - number * PAGE)
         self%pages(slot)%number = -1_I8P
         if (allocated(self%pages(slot)%b)) then
            if (size(self%pages(slot)%b, kind=I8P) /= size_) deallocate(self%pages(slot)%b)
         endif
         if (.not.allocated(self%pages(slot)%b)) allocate(self%pages(slot)%b(size_))
         call self%store%read_I1P(number * PAGE, self%pages(slot)%b, size_, error)
         if (error%failed()) return
         self%pages(slot)%number = number
      endif
      at = position + done - number * PAGE
      part = min(n - done, size(self%pages(slot)%b, kind=I8P) - at)
      if (part <= 0_I8P) then ! past the end of the store: not written yet (a read ahead, as of a header); zeros
         bytes(done+1:n) = 0_I1P
         exit
      endif
      bytes(done+1:done+part) = self%pages(slot)%b(at+1:at+part)
      done = done + part
   enddo
   endsubroutine fetch

   subroutine free(self, slot)
   !< Free a slot.
   class(hdf5_context), intent(inout) :: self !< The file.
   integer(I4P),        intent(in)    :: slot !< The slot.

   if (associated(self%blocks(slot)%b)) deallocate(self%blocks(slot)%b)
   nullify(self%blocks(slot)%b)
   if (slot > OWN .and. self%blocks(slot)%address /= UNDEFINED_ADDRESS) self%held = self%held - self%blocks(slot)%n
   self%blocks(slot)%address = UNDEFINED_ADDRESS
   self%blocks(slot)%is_verified = .false.
   endsubroutine free

   subroutine forget_shared(self)
   !< Free the shared blocks: a file with more metadata than memory should hold is read again piece by piece.
   class(hdf5_context), intent(inout) :: self !< The file.
   integer(I4P)                       :: i    !< Counter.

   do i = OWN + 1_I4P, OWN + SHARED
      call free(self, i)
   enddo
   endsubroutine forget_shared

   subroutine peek(self, address, n, cursor, error)
   !< Bring in memory `n` bytes, or as many as the file has: for a header, which tells its own size.
   class(hdf5_context), intent(inout) :: self    !< The file.
   integer(I8P),        intent(in)    :: address !< Address of the block.
   integer(I8P),        intent(in)    :: n       !< Bytes wanted.
   type(byte_cursor),   intent(out)   :: cursor  !< Its reader.
   type(hdf5_error),    intent(inout) :: error   !< The error.

   if (address >= 0_I8P .and. address <= self%n) then
      call self%load(address, min(n, self%n - address), cursor, error, is_passing=.true.)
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

   if (allocated(self%pages)) deallocate(self%pages)
   if (.not.allocated(self%blocks)) return
   do i = 1_I4P, OWN + SHARED
      call free(self, i)
   enddo
   deallocate(self%blocks)
   endsubroutine forget
endmodule hdfor_context
