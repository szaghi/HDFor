!< HDFor, the memory store: a file in an array of bytes, as HDF5's file images.
module hdfor_store_memory
!< HDFor, the memory store: a file in an array of bytes, as HDF5's file images (szaghi/HDFor#4 4.6).
!<
!< `memory_store()` is an empty store: a file created on it is built in memory, and `close(error, image=bytes)` gives its bytes,
!< to send over MPI or a socket, or to write anywhere. `memory_store(bytes)` holds a file given as its bytes: opened on it, it
!< is read from memory. Nothing touches the disk; the name given to `create` and `open` is not used.
use hdfor_error, only : hdf5_error, HDF5_ERROR_IO, HDF5_ERROR_OPEN
use hdfor_store, only : byte_store
use penf, only : I1P, I2P, I4P, I8P, R4P, R8P
implicit none
private
public :: memory_store

integer(I8P), parameter :: PIECE = 65536_I8P !< Most numbers converted at once: 512 KB of 8-byte numbers, on the stack if there.

type, extends(byte_store) :: memory_store
   !< A file in memory.
   private
   integer(I1P), allocatable :: b(:)          !< Its bytes, and room after them.
   integer(I8P)              :: n = 0_I8P     !< Bytes of the file.
   logical                   :: is_open = .false. !< Created or opened.
   contains
      procedure, pass(self) :: close     => memory_close     !< Close the file: its bytes stay.
      procedure, pass(self) :: flush     => memory_flush     !< Nothing: the bytes are in memory.
      procedure, pass(self) :: create    => memory_create    !< Start an empty file.
      procedure, pass(self) :: open      => memory_open      !< Open the file of the bytes given.
      procedure, pass(self) :: change    => memory_open      !< Open the file of the bytes given, to change it too.
      procedure, pass(self) :: bytes     => memory_bytes     !< Return the size of the file, bytes.
      procedure, pass(self) :: read_I1P  => memory_read_I1P  !< Read numbers, kind I1P.
      procedure, pass(self) :: read_I2P  => memory_read_I2P  !< Read numbers, kind I2P.
      procedure, pass(self) :: read_I4P  => memory_read_I4P  !< Read numbers, kind I4P.
      procedure, pass(self) :: read_I8P  => memory_read_I8P  !< Read numbers, kind I8P.
      procedure, pass(self) :: read_R4P  => memory_read_R4P  !< Read numbers, kind R4P.
      procedure, pass(self) :: read_R8P  => memory_read_R8P  !< Read numbers, kind R8P.
      procedure, pass(self) :: write_I1P => memory_write_I1P !< Write numbers, kind I1P.
      procedure, pass(self) :: write_I2P => memory_write_I2P !< Write numbers, kind I2P.
      procedure, pass(self) :: write_I4P => memory_write_I4P !< Write numbers, kind I4P.
      procedure, pass(self) :: write_I8P => memory_write_I8P !< Write numbers, kind I8P.
      procedure, pass(self) :: write_R4P => memory_write_R4P !< Write numbers, kind R4P.
      procedure, pass(self) :: write_R8P => memory_write_R8P !< Write numbers, kind R8P.
endtype memory_store

interface memory_store
   module procedure new_memory_store
endinterface memory_store
contains
   function new_memory_store(bytes) result(store)
   !< Return a store in memory: empty, to create a file on it; or holding the bytes of a file, to open it.
   integer(I1P), intent(in), optional :: bytes(:) !< The bytes of a file.
   type(memory_store)                 :: store    !< The store.

   if (present(bytes)) then
      store%b = bytes
      store%n = size(bytes, kind=I8P)
   else
      allocate(store%b(0))
   endif
   endfunction new_memory_store

   subroutine memory_close(self, error)
   !< Close the file: its bytes stay, for `close(error, image=...)` to take.
   class(memory_store), intent(inout) :: self  !< The store.
   type(hdf5_error),    intent(inout) :: error !< The error.

   if (error%failed()) continue
   self%is_open = .false.
   endsubroutine memory_close

   subroutine memory_flush(self, error)
   !< Nothing to hand to the system: the bytes are in memory.
   class(memory_store), intent(inout) :: self  !< The store.
   type(hdf5_error),    intent(inout) :: error !< The error.

   if (error%failed() .or. .not.self%is_open) return
   endsubroutine memory_flush

   subroutine memory_create(self, filename, error)
   !< Start an empty file; the name is not used.
   class(memory_store), intent(inout) :: self     !< The store.
   character(*),        intent(in)    :: filename !< Name of the file: not used.
   type(hdf5_error),    intent(inout) :: error    !< The error.

   if (error%failed() .or. len(filename) < 0) return
   if (allocated(self%b)) deallocate(self%b)
   allocate(self%b(65536))
   self%n = 0_I8P
   self%is_open = .true.
   endsubroutine memory_create

   subroutine memory_open(self, filename, error)
   !< Open the file whose bytes the store holds; the name is not used.
   class(memory_store), intent(inout) :: self     !< The store.
   character(*),        intent(in)    :: filename !< Name of the file: not used.
   type(hdf5_error),    intent(inout) :: error    !< The error.

   if (error%failed() .or. len(filename) < 0) return
   if (.not.allocated(self%b) .or. self%n == 0_I8P) then
      call error%set(HDF5_ERROR_OPEN, 'a store in memory without the bytes of a file: memory_store(bytes) gives them')
      return
   endif
   self%is_open = .true.
   endsubroutine memory_open

   pure function memory_bytes(self) result(n)
   !< Return the size of the file, bytes.
   class(memory_store), intent(in) :: self !< The store.
   integer(I8P)                    :: n    !< Its bytes.

   n = self%n
   endfunction memory_bytes

   subroutine memory_read_I1P(self, position, x, n, error)
   !< Read `n` bytes from a position.
   class(memory_store), intent(inout) :: self     !< The store.
   integer(I8P),        intent(in)    :: position !< Byte of the first one, from 0.
   integer(I8P),        intent(in)    :: n        !< How many.
   integer(I1P),        intent(inout) :: x(n)     !< The bytes.
   type(hdf5_error),    intent(inout) :: error    !< The error.

   if (n <= 0_I8P .or. error%failed()) return
   if (position < 0_I8P .or. position > self%n .or. n > self%n - position) then
      call error%set(HDF5_ERROR_IO, 'a read past the end of a file in memory', position)
      return
   endif
   x = self%b(position+1_I8P:position+n)
   endsubroutine memory_read_I1P

   subroutine memory_write_I1P(self, position, x, n, error)
   !< Write `n` bytes at a position; the array grows, by doubling, if they go past its end.
   class(memory_store), intent(inout) :: self     !< The store.
   integer(I8P),        intent(in)    :: position !< Byte of the first one, from 0.
   integer(I8P),        intent(in)    :: n        !< How many.
   integer(I1P),        intent(in)    :: x(n)     !< The bytes.
   type(hdf5_error),    intent(inout) :: error    !< The error.
   integer(I1P), allocatable          :: grown(:) !< More room.
   integer(I8P)                       :: room     !< Bytes of the room.

   if (n <= 0_I8P .or. error%failed()) return
   if (position < 0_I8P) then
      call error%set(HDF5_ERROR_IO, 'a write before the start of a file in memory', position)
      return
   endif
   if (position + n > size(self%b, kind=I8P)) then
      room = max(2_I8P * size(self%b, kind=I8P), position + n, 65536_I8P)
      allocate(grown(room))
      grown(1:self%n) = self%b(1:self%n)
      grown(self%n+1:) = 0_I1P
      call move_alloc(from=grown, to=self%b)
   endif
   if (position > self%n) self%b(self%n+1_I8P:position) = 0_I1P
   self%b(position+1_I8P:position+n) = x
   self%n = max(self%n, position + n)
   endsubroutine memory_write_I1P

#define VARTYPE integer(I2P)
#define MEMORY_READ memory_read_I2P
#define MEMORY_WRITE memory_write_I2P
#include "hdfor_store_memory.INC"
#define VARTYPE integer(I4P)
#define MEMORY_READ memory_read_I4P
#define MEMORY_WRITE memory_write_I4P
#include "hdfor_store_memory.INC"
#define VARTYPE integer(I8P)
#define MEMORY_READ memory_read_I8P
#define MEMORY_WRITE memory_write_I8P
#include "hdfor_store_memory.INC"
#define VARTYPE real(R4P)
#define MEMORY_READ memory_read_R4P
#define MEMORY_WRITE memory_write_R4P
#include "hdfor_store_memory.INC"
#define VARTYPE real(R8P)
#define MEMORY_READ memory_read_R8P
#define MEMORY_WRITE memory_write_R8P
#include "hdfor_store_memory.INC"
endmodule hdfor_store_memory
