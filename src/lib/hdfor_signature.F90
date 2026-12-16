!< HDFor, the signature of HDF5 files.
module hdfor_signature
!< HDFor, the signature of HDF5 files.
!<
!< HDF5 File Format Specification 3.0, section II.A: a file opens with 8 bytes, `\211HDF\r\n\032\n`. They are at byte 0,
!< or after a user block at byte 512, 1024, 2048 and so on, doubling, where the superblock starts.
use hdfor_error, only : conclude, hdf5_error
use hdfor_store, only : byte_store, stream_store
use penf, only : I1P, I8P
implicit none
private
public :: find_signature
public :: is_hdf5
public :: SIGNATURE

integer(I1P), parameter :: SIGNATURE(8) = [-119_I1P, 72_I1P, 68_I1P, 70_I1P, & !< `\211`, `H`, `D`, `F`,
                                             13_I1P, 10_I1P, 26_I1P, 10_I1P]   !< `\r`, `\n`, `\032`, `\n`.
integer(I8P), parameter :: USER_BLOCK_MIN = 512_I8P                             !< Smallest user block, bytes.
contains
   function is_hdf5(filename, error)
   !< Return true if the file has the HDF5 signature where the format allows it.
   !<
   !< It reads the signature only: a true result does not say that the rest of the file is sound. A file that cannot be
   !< opened or read gives false, and an error; without `error` it gives false and nothing stops.
   character(*),     intent(in)            :: filename !< File name.
   type(hdf5_error), intent(out), optional :: error    !< The error.
   logical                                 :: is_hdf5  !< The file has the signature.
   type(stream_store)                      :: store    !< The file.
   type(hdf5_error)                        :: failure  !< The error, local var.

   is_hdf5 = .false.
   call store%open(filename, failure)
   if (.not.failure%failed()) is_hdf5 = find_signature(store, failure) >= 0_I8P
   call store%close(failure)
   if (present(error)) call conclude(failure, error)
   endfunction is_hdf5

   function find_signature(store, error) result(offset)
   !< Return the byte where the signature is, or -1.
   class(byte_store), intent(inout) :: store    !< The file.
   type(hdf5_error),  intent(inout) :: error    !< The error.
   integer(I8P)                     :: offset   !< Byte of the signature.
   integer(I1P)                     :: bytes(8) !< Bytes read.

   offset = 0_I8P
   do while (offset + size(SIGNATURE, kind=I8P) <= store%bytes())
      call store%read_I1P(offset, bytes, 8_I8P, error)
      if (error%failed()) exit
      if (all(bytes == SIGNATURE)) return
      offset = max(USER_BLOCK_MIN, 2_I8P * offset)
   enddo
   offset = -1_I8P
   endfunction find_signature
endmodule hdfor_signature
