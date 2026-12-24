!< HDFor, the errors of the library.
module hdfor_error
!< HDFor, the errors of the library.
!<
!< Every public procedure that can fail takes an optional `error`. A caller that passes it decides what to do; without it a
!< failure stops the program with the message. The first error wins: what follows from it is not reported in its place.
use, intrinsic :: iso_fortran_env, only : stderr=>error_unit
use penf, only : I4P, I8P
implicit none
private
public :: hdf5_error
public :: conclude
public :: text_of
public :: HDF5_OK
public :: HDF5_ERROR_OPEN, HDF5_ERROR_IO, HDF5_ERROR_SIGNATURE, HDF5_ERROR_FORMAT, HDF5_ERROR_CHECKSUM
public :: HDF5_ERROR_UNSUPPORTED, HDF5_ERROR_NOT_FOUND, HDF5_ERROR_KIND, HDF5_ERROR_RANK, HDF5_ERROR_SHAPE
public :: HDF5_ERROR_STATE, HDF5_ERROR_ARGUMENT, HDF5_ERROR_EXISTS, HDF5_ERROR_MEMORY

integer(I4P), parameter :: HDF5_OK                = 0_I4P  !< No error.
integer(I4P), parameter :: HDF5_ERROR_OPEN        = 1_I4P  !< The file cannot be opened or created.
integer(I4P), parameter :: HDF5_ERROR_IO          = 2_I4P  !< A read or a write failed.
integer(I4P), parameter :: HDF5_ERROR_SIGNATURE   = 3_I4P  !< Not an HDF5 file.
integer(I4P), parameter :: HDF5_ERROR_FORMAT      = 4_I4P  !< The file contradicts the format: it is damaged.
integer(I4P), parameter :: HDF5_ERROR_CHECKSUM    = 5_I4P  !< A checksum does not match: the file is damaged.
integer(I4P), parameter :: HDF5_ERROR_UNSUPPORTED = 6_I4P  !< A feature of HDF5 outside HDFor's contract.
integer(I4P), parameter :: HDF5_ERROR_NOT_FOUND   = 7_I4P  !< No object, or attribute, of this name.
integer(I4P), parameter :: HDF5_ERROR_KIND        = 8_I4P  !< The variable has another kind than the dataset.
integer(I4P), parameter :: HDF5_ERROR_RANK        = 9_I4P  !< The variable has another rank than the dataset.
integer(I4P), parameter :: HDF5_ERROR_SHAPE       = 10_I4P !< The variable has another shape than the dataset.
integer(I4P), parameter :: HDF5_ERROR_STATE       = 11_I4P !< The file is not open, or not open for this.
integer(I4P), parameter :: HDF5_ERROR_ARGUMENT    = 12_I4P !< An argument that cannot be accepted.
integer(I4P), parameter :: HDF5_ERROR_EXISTS      = 13_I4P !< An object, or attribute, of this name exists.
integer(I4P), parameter :: HDF5_ERROR_MEMORY      = 14_I4P !< Memory cannot be allocated.

type :: hdf5_error
   !< What went wrong, and where.
   integer(I4P)   :: code = HDF5_OK      !< One of the `HDF5_ERROR_*`, or `HDF5_OK`.
   integer(I8P)   :: position = -1_I8P   !< Byte of the file where it was found, -1 if it is not about a byte.
   character(1024) :: message = ''       !< What happened, for a person (the longest name tested, 1,024 characters, fits).
   contains
      procedure, pass(self) :: failed !< Return true if there is an error.
      procedure, pass(self) :: set    !< Set the error, unless there is one already.
endtype hdf5_error
contains
   pure function failed(self)
   !< Return true if there is an error.
   class(hdf5_error), intent(in) :: self   !< The error.
   logical                       :: failed !< There is an error.

   failed = self%code /= HDF5_OK
   endfunction failed

   pure subroutine set(self, code, message, position)
   !< Set the error, unless there is one already.
   class(hdf5_error), intent(inout)        :: self     !< The error.
   integer(I4P),      intent(in)           :: code     !< One of the `HDF5_ERROR_*`.
   character(*),      intent(in)           :: message  !< What happened.
   integer(I8P),      intent(in), optional :: position !< Byte of the file.

   if (self%code /= HDF5_OK) return
   self%code = code
   self%message = message
   self%position = -1_I8P
   if (present(position)) self%position = position
   endsubroutine set

   subroutine conclude(failure, error)
   !< End a public procedure: hand the error to the caller, or stop the program if the caller did not ask for it.
   type(hdf5_error), intent(in)            :: failure !< The error of the procedure.
   type(hdf5_error), intent(out), optional :: error   !< The caller's.

   if (present(error)) then
      error = failure
   elseif (failure%failed()) then
      write(stderr, '(A)') 'HDFor: '//trim(failure%message)
      error stop 1
   endif
   endsubroutine conclude

   pure function text_of(n)
   !< Return an integer as text, without blanks.
   integer(I8P), intent(in)  :: n       !< The integer.
   character(:), allocatable :: text_of !< Its digits.
   character(24)             :: buffer  !< Digits, padded.

   write(buffer, '(I0)') n
   text_of = trim(buffer)
   endfunction text_of
endmodule hdfor_error
