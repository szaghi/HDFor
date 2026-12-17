!< HDFor, the superblock: where a file starts.
module hdfor_superblock
!< HDFor, the superblock: where a file starts (HDF5 File Format Specification 3.0, section II.A).
use hdfor_bytes, only : byte_cursor, UNDEFINED_ADDRESS
use hdfor_context, only : hdf5_context
use hdfor_error, only : hdf5_error, text_of, HDF5_ERROR_FORMAT, HDF5_ERROR_SIGNATURE, HDF5_ERROR_UNSUPPORTED
use hdfor_header, only : object_header, read_header
use hdfor_signature, only : find_signature
use penf, only : I4P, I8P
implicit none
private
public :: read_superblock

integer(I4P), parameter :: MESSAGE_CACHE_IMAGE = 24_I4P !< Message of the image of the metadata cache.
contains
   subroutine read_superblock(context, error)
   !< Find the superblock and take from it the sizes, the base address and the root group.
   type(hdf5_context), intent(inout) :: context !< The file.
   type(hdf5_error),   intent(inout) :: error   !< The error.
   type(byte_cursor)                 :: c       !< Reader of the superblock.
   integer(I8P)                      :: offset  !< Byte where it is.
   integer(I8P)                      :: base    !< Base address it declares.
   integer(I8P)                      :: extension !< Address of the header of its extension.
   type(object_header)               :: more    !< The extension.
   integer(I8P)                      :: skipped !< A value not used.
   integer(I4P)                      :: version !< Its version.

   offset = find_signature(context%store, error)
   if (error%failed()) return
   if (offset < 0_I8P) then
      call error%set(HDF5_ERROR_SIGNATURE, 'not an HDF5 file')
      return
   endif
   extension = UNDEFINED_ADDRESS
   context%base = offset
   context%n = context%store%bytes() - offset
   call context%peek(0_I8P, 128_I8P, c, error)
   call c%skip(8_I8P)
   version = int(c%get(1), I4P)
   if (error%failed()) return
   select case(version)
   case(0_I4P, 1_I4P)
      call c%skip(4_I8P)
      context%osize = int(c%get(1), I4P)
      context%lsize = int(c%get(1), I4P)
      call c%skip(merge(13_I8P, 9_I8P, version == 1_I4P)) ! reserved byte, the K of the B-trees, flags
      call check_sizes
      if (error%failed()) return
      base = c%get_address(context%osize)
      call c%skip(4_I8P * context%osize) ! free space, end of the file, driver information, name of the root
      context%root = c%get_address(context%osize)
   case(2_I4P, 3_I4P)
      context%osize = int(c%get(1), I4P)
      context%lsize = int(c%get(1), I4P)
      skipped = c%get(1) ! flags of concurrent access
      call check_sizes
      if (error%failed()) return
      base = c%get_address(context%osize)
      extension = c%get_address(context%osize)
      context%extension = extension
      call c%skip(1_I8P * context%osize) ! end of the file
      context%root = c%get_address(context%osize)
      if (.not.c%short) call context%verify(c, c%at, 'superblock', error)
   case default
      call error%set(HDF5_ERROR_UNSUPPORTED, 'superblock of version '//text_of(int(version, I8P)), offset)
      return
   endselect
   if (c%short) call error%set(HDF5_ERROR_FORMAT, 'damaged file: the superblock is cut', offset)
   if (error%failed()) return
   if (base /= offset) then
      ! the library takes the superblock's place for the base when the file was moved behind a user block
      if (base < 0_I8P .or. base > context%store%bytes()) then
         call error%set(HDF5_ERROR_FORMAT, 'damaged file: the base address is not in the file', offset)
         return
      endif
   endif
   if (extension == UNDEFINED_ADDRESS) return
   call read_header(context, extension, more, error)
   if (error%failed()) return
   if (more%find(MESSAGE_CACHE_IMAGE) > 0_I4P) then
      call error%set(HDF5_ERROR_UNSUPPORTED, 'a file with an image of the metadata cache', extension)
   endif
   contains
      subroutine check_sizes()
      !< Check the sizes of addresses and lengths.
      logical :: is_right !< Both sizes are allowed.

      is_right = any(context%osize == [2_I4P, 4_I4P, 8_I4P]) .and. any(context%lsize == [2_I4P, 4_I4P, 8_I4P])
      if (.not.is_right) call error%set(HDF5_ERROR_UNSUPPORTED, 'addresses of '//text_of(int(context%osize, I8P))// &
                                        ' bytes and lengths of '//text_of(int(context%lsize, I8P)), offset)
      endsubroutine check_sizes
   endsubroutine read_superblock
endmodule hdfor_superblock
