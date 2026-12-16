!< HDFor, the file: what a program uses.
module hdfor_file
!< HDFor, the file: what a program uses.
!<
!< One type, `hdf5_file`. Its methods take the path of an object, such as `/block_1/pressure`; there is nothing else to open or to
!< close. Every method that can fail takes an optional `error`; without it a failure stops the program.
use hdfor_context, only : hdf5_context
use hdfor_error, only : conclude, hdf5_error, HDF5_ERROR_NOT_FOUND, HDF5_ERROR_STATE, HDF5_OK
use hdfor_group, only : is_group, link_names, resolve
use hdfor_header, only : object_header, read_header, MESSAGE_LAYOUT
use hdfor_store, only : stream_store
use hdfor_superblock, only : read_superblock
use penf, only : I4P, I8P
implicit none
private
public :: hdf5_file

integer(I4P), parameter :: CLOSED  = 0_I4P !< The file is not open.
integer(I4P), parameter :: READING = 1_I4P !< The file is open to be read.

type :: hdf5_file
   !< An HDF5 file.
   private
   integer(I4P)       :: state = CLOSED !< What the file is open for.
   type(hdf5_context) :: context        !< The file being read.
   contains
      procedure, pass(self) :: close   !< Close the file.
      procedure, pass(self) :: has     !< Return true if there is an object at a path.
      procedure, pass(self) :: kind_of !< Return what an object is.
      procedure, pass(self) :: names   !< Return the names of what a group holds.
      procedure, pass(self) :: open    !< Open a file that exists, to read it.
      procedure, pass(self), private :: locate !< Find an object and read its header.
endtype hdf5_file
contains
   subroutine open(self, filename, error)
   !< Open a file that exists, to read it.
   class(hdf5_file), intent(inout)         :: self     !< The file.
   character(*),     intent(in)            :: filename !< Its name.
   type(hdf5_error), intent(out), optional :: error    !< The error.
   type(hdf5_error)                        :: failure  !< The error, local var.

   call self%close(failure)
   allocate(stream_store :: self%context%store)
   call self%context%store%open(filename, failure)
   if (.not.failure%failed()) call read_superblock(self%context, failure)
   self%state = READING
   if (failure%failed()) call discard(self)
   call conclude(failure, error)
   endsubroutine open

   subroutine close(self, error)
   !< Close the file. It is not an error if it is closed.
   class(hdf5_file), intent(inout)         :: self    !< The file.
   type(hdf5_error), intent(out), optional :: error   !< The error.
   type(hdf5_error)                        :: failure !< The error, local var.

   if (self%state == READING) call self%context%store%close(failure)
   call discard(self)
   call conclude(failure, error)
   endsubroutine close

   subroutine discard(self)
   !< Free what the file holds in memory.
   class(hdf5_file), intent(inout) :: self    !< The file.
   type(hdf5_error)                :: ignored !< An error that nobody needs: the file is given up.

   call self%context%forget
   if (allocated(self%context%store)) then
      call self%context%store%close(ignored)
      deallocate(self%context%store)
   endif
   self%state = CLOSED
   endsubroutine discard

   subroutine locate(self, path, header, error)
   !< Find an object and read its header.
   class(hdf5_file),    intent(inout) :: self    !< The file.
   character(*),        intent(in)    :: path    !< Path of the object.
   type(object_header), intent(out)   :: header  !< Its header.
   type(hdf5_error),    intent(inout) :: error   !< The error.
   integer(I8P)                       :: address !< Address of the header.

   if (self%state /= READING) then
      call error%set(HDF5_ERROR_STATE, 'the file is not open to be read')
      return
   endif
   call resolve(self%context, path, address, error)
   if (error%failed()) return
   call read_header(self%context, address, header, error)
   endsubroutine locate

   function has(self, path, error)
   !< Return true if there is an object at a path. A path that leads nowhere is not an error.
   class(hdf5_file), intent(inout)         :: self    !< The file.
   character(*),     intent(in)            :: path    !< The path.
   type(hdf5_error), intent(out), optional :: error   !< The error.
   logical                                 :: has     !< There is an object.
   type(object_header)                     :: header  !< Its header.
   type(hdf5_error)                        :: failure !< The error, local var.

   call self%locate(path, header, failure)
   has = .not.failure%failed()
   if (failure%code == HDF5_ERROR_NOT_FOUND) failure = hdf5_error()
   call conclude(failure, error)
   endfunction has

   function kind_of(self, path, error) result(kind_)
   !< Return what an object is: `group`, `dataset`, or blank if there is none.
   class(hdf5_file), intent(inout)         :: self    !< The file.
   character(*),     intent(in)            :: path    !< Path of the object.
   type(hdf5_error), intent(out), optional :: error   !< The error.
   character(8)                            :: kind_   !< What it is.
   type(object_header)                     :: header  !< Its header.
   type(hdf5_error)                        :: failure !< The error, local var.

   kind_ = ''
   call self%locate(path, header, failure)
   if (failure%code == HDF5_OK) then
      if (is_group(header)) then
         kind_ = 'group'
      elseif (header%find(MESSAGE_LAYOUT) > 0_I4P) then
         kind_ = 'dataset'
      else
         kind_ = 'other'
      endif
   elseif (failure%code == HDF5_ERROR_NOT_FOUND) then
      failure = hdf5_error()
   endif
   call conclude(failure, error)
   endfunction kind_of

   subroutine names(self, path, list, error)
   !< Return the names of what a group holds, sorted.
   class(hdf5_file),          intent(inout)         :: self    !< The file.
   character(*),              intent(in)            :: path    !< Path of the group.
   character(:), allocatable, intent(out)           :: list(:) !< The names.
   type(hdf5_error),          intent(out), optional :: error   !< The error.
   type(object_header), target                      :: header  !< Header of the group.
   type(hdf5_error)                                 :: failure !< The error, local var.

   call self%locate(path, header, failure)
   if (.not.failure%failed()) then
      if (is_group(header)) then
         call link_names(self%context, header, list, failure)
      else
         call failure%set(HDF5_ERROR_NOT_FOUND, 'not a group: '//trim(path))
      endif
   endif
   if (.not.allocated(list)) allocate(character(1) :: list(0))
   call conclude(failure, error)
   endsubroutine names
endmodule hdfor_file
