!< HDFor, the image store: a file being written, as it would be if it were flushed now.
module hdfor_store_image
!< HDFor, the image store: a file being written, as it would be if it were flushed now.
!<
!< `image_store` reads the bytes of another store, the file being written, and keeps in memory what is written to it: the
!< metadata, the chunks held in memory and the superblock that a flush would write. Nothing reaches the file under it. A file
!< being written is read through it: the reader finds there the image of the file that the writer would leave.
use hdfor_error, only : hdf5_error, HDF5_ERROR_IO
use hdfor_store, only : byte_store
use penf, only : I1P, I2P, I4P, I8P, R4P, R8P
implicit none
private
public :: image_store

integer(I8P), parameter :: PIECE = 65536_I8P !< Most numbers converted at once: 512 KB of 8-byte numbers, on the stack if there.

type :: image_piece
   !< Bytes written to the image.
   integer(I8P)              :: position = 0_I8P !< Byte of the first one, from 0.
   integer(I1P), allocatable :: b(:)             !< The bytes.
endtype image_piece

type, extends(byte_store) :: image_store
   !< A file being written, and what a flush would write to it, in memory.
   class(byte_store), allocatable :: under      !< The file being written: read, never written.
   integer(I8P)                   :: n = 0_I8P  !< Bytes of the image.
   integer(I4P)                   :: pieces = 0_I4P !< Pieces written.
   type(image_piece), allocatable :: piece(:)   !< The pieces, in the order they are written: a later one over an earlier.
   contains
      procedure, pass(self) :: close     => image_close     !< Free the image.
      procedure, pass(self) :: flush     => image_flush     !< Nothing: the image is in memory.
      procedure, pass(self) :: create    => image_create    !< Nothing: an image is made over a store.
      procedure, pass(self) :: open      => image_create    !< Nothing: an image is made over a store.
      procedure, pass(self) :: bytes     => image_bytes     !< Return the size of the image, bytes.
      procedure, pass(self) :: rank      => image_rank      !< Return the rank of this process: the file's.
      procedure, pass(self) :: select_writer => image_select_writer !< Nothing: every write goes to the image.
      procedure, pass(self) :: read_I1P  => image_read_I1P  !< Read numbers, kind I1P.
      procedure, pass(self) :: read_I2P  => image_read_I2P  !< Read numbers, kind I2P.
      procedure, pass(self) :: read_I4P  => image_read_I4P  !< Read numbers, kind I4P.
      procedure, pass(self) :: read_I8P  => image_read_I8P  !< Read numbers, kind I8P.
      procedure, pass(self) :: read_R4P  => image_read_R4P  !< Read numbers, kind R4P.
      procedure, pass(self) :: read_R8P  => image_read_R8P  !< Read numbers, kind R8P.
      procedure, pass(self) :: write_I1P => image_write_I1P !< Write numbers, kind I1P.
      procedure, pass(self) :: write_I2P => image_write_I2P !< Write numbers, kind I2P.
      procedure, pass(self) :: write_I4P => image_write_I4P !< Write numbers, kind I4P.
      procedure, pass(self) :: write_I8P => image_write_I8P !< Write numbers, kind I8P.
      procedure, pass(self) :: write_R4P => image_write_R4P !< Write numbers, kind R4P.
      procedure, pass(self) :: write_R8P => image_write_R8P !< Write numbers, kind R8P.
      procedure, pass(self) :: start     => image_start     !< Make the image over a store.
endtype image_store

contains
   subroutine image_start(self, under)
   !< Make the image over a store: the store is moved in, and read only.
   class(image_store),             intent(inout) :: self  !< The image.
   class(byte_store), allocatable, intent(inout) :: under !< The file being written; unallocated on return.

   call move_alloc(from=under, to=self%under)
   self%n = self%under%bytes()
   self%pieces = 0_I4P
   if (allocated(self%piece)) deallocate(self%piece)
   allocate(self%piece(16))
   endsubroutine image_start

   subroutine image_close(self, error)
   !< Free the image; the store under it is left as it is (it is the writer's, which closes it).
   class(image_store), intent(inout) :: self  !< The image.
   type(hdf5_error),   intent(inout) :: error !< The error.

   if (allocated(self%piece)) deallocate(self%piece)
   if (allocated(self%under)) deallocate(self%under)
   self%pieces = 0_I4P
   self%n = 0_I8P
   if (error%failed()) return
   endsubroutine image_close

   subroutine image_flush(self, error)
   !< Nothing: the image is in memory.
   class(image_store), intent(inout) :: self  !< The image.
   type(hdf5_error),   intent(inout) :: error !< The error.

   if (error%failed()) return
   self%n = self%n + 0_I8P
   endsubroutine image_flush

   subroutine image_create(self, filename, error)
   !< Nothing: an image is made over a store, by `start`.
   class(image_store), intent(inout) :: self     !< The image.
   character(*),       intent(in)    :: filename !< Name of the file.
   type(hdf5_error),   intent(inout) :: error    !< The error.

   call error%set(HDF5_ERROR_IO, 'an image is not a file: '//trim(filename))
   self%n = self%n + 0_I8P
   endsubroutine image_create

   pure function image_bytes(self) result(n)
   !< Return the size of the image, bytes.
   class(image_store), intent(in) :: self !< The image.
   integer(I8P)                   :: n    !< Bytes.

   n = self%n
   endfunction image_bytes

   pure function image_rank(self) result(rank)
   !< Return the rank of this process: that of the file under the image; the image itself is of one rank.
   class(image_store), intent(in) :: self !< The image.
   integer(I4P)                   :: rank !< Its rank.

   rank = 0_I4P
   if (allocated(self%under)) rank = self%under%rank()
   endfunction image_rank

   subroutine image_select_writer(self, rank)
   !< Nothing: every write of this rank goes to its image.
   class(image_store), intent(inout) :: self !< The image.
   integer(I4P),       intent(in)    :: rank !< The rank that writes.

   self%writer = rank - rank
   endsubroutine image_select_writer

   subroutine image_read_I1P(self, position, x, n, error)
   !< Read `n` bytes from a position: those of the file under the image, then those written to the image over them.
   class(image_store), intent(inout) :: self     !< The image.
   integer(I8P),       intent(in)    :: position !< Byte of the first one, from 0.
   integer(I8P),       intent(in)    :: n        !< How many.
   integer(I1P),       intent(inout) :: x(n)     !< The bytes.
   type(hdf5_error),   intent(inout) :: error    !< The error.
   integer(I8P)                      :: below    !< Bytes of the file under the image.
   integer(I8P)                      :: first, last !< Bytes of a piece that are read, from 0.
   integer(I4P)                      :: k        !< Counter.

   if (n <= 0_I8P .or. error%failed()) return
   if (position < 0_I8P .or. position > self%n .or. n > self%n - position) then
      call error%set(HDF5_ERROR_IO, 'a read past the end of the image of a file being written', position)
      return
   endif
   x = 0_I1P
   below = self%under%bytes()
   if (position < below) call self%under%read_I1P(position, x, min(n, below - position), error)
   if (error%failed()) return
   do k = 1_I4P, self%pieces
      associate(p => self%piece(k))
         first = max(position, p%position)
         last = min(position + n, p%position + size(p%b, kind=I8P)) - 1_I8P
         if (last >= first) x(first-position+1_I8P:last-position+1_I8P) = p%b(first-p%position+1_I8P:last-p%position+1_I8P)
      endassociate
   enddo
   endsubroutine image_read_I1P

   subroutine image_write_I1P(self, position, x, n, error)
   !< Write `n` bytes at a position, to the image.
   class(image_store), intent(inout) :: self     !< The image.
   integer(I8P),       intent(in)    :: position !< Byte of the first one, from 0.
   integer(I8P),       intent(in)    :: n        !< How many.
   integer(I1P),       intent(in)    :: x(n)     !< The bytes.
   type(hdf5_error),   intent(inout) :: error    !< The error.
   type(image_piece), allocatable    :: grown(:) !< More room for the pieces.
   integer(I4P)                      :: k        !< Counter.

   if (n <= 0_I8P .or. error%failed()) return
   if (self%pieces == size(self%piece)) then
      allocate(grown(2 * size(self%piece)))
      do k = 1_I4P, self%pieces
         grown(k)%position = self%piece(k)%position
         call move_alloc(from=self%piece(k)%b, to=grown(k)%b)
      enddo
      call move_alloc(from=grown, to=self%piece)
   endif
   self%pieces = self%pieces + 1_I4P
   self%piece(self%pieces)%position = position
   self%piece(self%pieces)%b = x
   self%n = max(self%n, position + n)
   endsubroutine image_write_I1P

#define VARTYPE integer(I2P)
#define IMAGE_READ image_read_I2P
#define IMAGE_WRITE image_write_I2P
#include "hdfor_store_image.INC"
#define VARTYPE integer(I4P)
#define IMAGE_READ image_read_I4P
#define IMAGE_WRITE image_write_I4P
#include "hdfor_store_image.INC"
#define VARTYPE integer(I8P)
#define IMAGE_READ image_read_I8P
#define IMAGE_WRITE image_write_I8P
#include "hdfor_store_image.INC"
#define VARTYPE real(R4P)
#define IMAGE_READ image_read_R4P
#define IMAGE_WRITE image_write_R4P
#include "hdfor_store_image.INC"
#define VARTYPE real(R8P)
#define IMAGE_READ image_read_R8P
#define IMAGE_WRITE image_write_R8P
#include "hdfor_store_image.INC"
endmodule hdfor_store_image
