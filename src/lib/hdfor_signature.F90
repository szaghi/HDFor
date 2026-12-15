!< HDFor, the signature of HDF5 files.
module hdfor_signature
!< HDFor, the signature of HDF5 files.
!<
!< HDF5 File Format Specification 3.0, section II.A: a file opens with 8 bytes, `\211HDF\r\n\032\n`. They are at byte 0,
!< or after a user block at byte 512, 1024, 2048 and so on, doubling, where the superblock starts.
use penf, only : I1P, I4P, I8P
implicit none
private
public :: is_hdf5

integer(I1P), parameter :: SIGNATURE(8) = [-119_I1P, 72_I1P, 68_I1P, 70_I1P, & !< `\211`, `H`, `D`, `F`,
                                             13_I1P, 10_I1P, 26_I1P, 10_I1P]   !< `\r`, `\n`, `\032`, `\n`.
integer(I8P), parameter :: USER_BLOCK_MIN = 512_I8P                             !< Smallest user block, bytes.
contains
   function is_hdf5(filename, error)
   !< Return true if the file has the HDF5 signature where the format allows it.
   !<
   !< It reads the signature only: a true result does not say that the rest of the file is sound. A file that cannot be
   !< opened or read gives false, and a non-zero `error`.
   character(*), intent(in)            :: filename !< File name.
   integer(I4P), intent(out), optional :: error    !< Error status: 0, or the compiler's `iostat` of the failure.
   logical                             :: is_hdf5  !< The file has the signature.
   integer(I1P)                        :: bytes(8) !< Bytes read.
   integer(I8P)                        :: offset   !< Byte where the signature is searched.
   integer(I8P)                        :: filesize !< Size of the file, bytes.
   integer(I4P)                        :: unit     !< Logical unit.
   integer(I4P)                        :: iostat   !< Status of the last I/O statement.

   is_hdf5 = .false.
   open(newunit=unit, file=filename, access='stream', form='unformatted', status='old', action='read', iostat=iostat)
   if (iostat == 0_I4P) then
      inquire(unit=unit, size=filesize)
      offset = 0_I8P
      do while (offset + size(SIGNATURE, kind=I8P) <= filesize)
         read(unit, pos=offset+1_I8P, iostat=iostat) bytes
         if (iostat /= 0_I4P) exit
         is_hdf5 = all(bytes == SIGNATURE)
         if (is_hdf5) exit
         offset = max(USER_BLOCK_MIN, 2_I8P*offset)
      enddo
      close(unit)
   endif
   if (present(error)) error = iostat
   endfunction is_hdf5
endmodule hdfor_signature
