!< HDFor, the byte store: where the bytes of a file are.
module hdfor_store
!< HDFor, the byte store: where the bytes of a file are.
!<
!< `byte_store` is what the rest of the library knows of a file: bytes at positions counted from 0, whatever they are behind.
!< `stream_store` is a file of the operating system, by Fortran's stream access. Another store, MPI-IO's for one, extends the
!< same type and nothing above it changes.
!<
!< The numbers are read and written as they are in memory: the order of the bytes is the caller's business.
use hdfor_error, only : hdf5_error, HDF5_ERROR_IO, HDF5_ERROR_OPEN, HDF5_ERROR_UNSUPPORTED
use penf, only : I1P, I2P, I4P, I8P, R4P, R8P
use, intrinsic :: iso_c_binding, only : c_f_pointer, c_ptr
implicit none
private
public :: byte_store
public :: stream_store

type, abstract :: byte_store
   !< The bytes of a file.
   integer(I4P) :: writer = 0_I4P !< The rank whose writes reach the store; those of the others are dropped.
   contains
      procedure(close_interface),  pass(self), deferred :: close      !< Close the store.
      procedure(close_interface),  pass(self), deferred :: flush      !< Hand every byte written to the system.
      procedure(create_interface), pass(self), deferred :: create     !< Create an empty store, replacing an old one.
      procedure(create_interface), pass(self), deferred :: open       !< Open a store that exists, to read it.
      procedure(bytes_interface),  pass(self), deferred :: bytes      !< Return the size of the store, bytes.
      procedure(read_I1P_interface), pass(self), deferred :: read_I1P !< Read numbers, kind I1P.
      procedure(read_I2P_interface), pass(self), deferred :: read_I2P !< Read numbers, kind I2P.
      procedure(read_I4P_interface), pass(self), deferred :: read_I4P !< Read numbers, kind I4P.
      procedure(read_I8P_interface), pass(self), deferred :: read_I8P !< Read numbers, kind I8P.
      procedure(read_R4P_interface), pass(self), deferred :: read_R4P !< Read numbers, kind R4P.
      procedure(read_R8P_interface), pass(self), deferred :: read_R8P !< Read numbers, kind R8P.
      procedure(write_I1P_interface), pass(self), deferred :: write_I1P !< Write numbers, kind I1P.
      procedure(write_I2P_interface), pass(self), deferred :: write_I2P !< Write numbers, kind I2P.
      procedure(write_I4P_interface), pass(self), deferred :: write_I4P !< Write numbers, kind I4P.
      procedure(write_I8P_interface), pass(self), deferred :: write_I8P !< Write numbers, kind I8P.
      procedure(write_R4P_interface), pass(self), deferred :: write_R4P !< Write numbers, kind R4P.
      procedure(write_R8P_interface), pass(self), deferred :: write_R8P !< Write numbers, kind R8P.
      ! the ranks that write one file together; one rank, with these defaults
      procedure, pass(self) :: rank          => store_rank          !< Return the rank of this process, from 0.
      procedure, pass(self) :: ranks         => store_ranks         !< Return the ranks that write the store.
      procedure, pass(self) :: select_writer => store_select_writer !< Choose the rank whose writes reach the store.
      procedure, pass(self) :: agree         => store_agree         !< Fail on every rank if one has failed.
      procedure, pass(self) :: total_I8P     => store_total_I8P     !< Return the sums of numbers over the ranks.
      procedure, pass(self) :: flush_at_close => store_flush_at_close !< Flush, when the store is closed right after.
      procedure, pass(self) :: publish       => store_publish       !< Hand the bytes to the system, readable, not made durable.
      procedure, pass(self) :: regrow        => store_regrow        !< Learn the size again: another program may have grown it.
      procedure, pass(self) :: change        => store_change        !< Open a store that exists, to read and change it.
      procedure, pass(self) :: write_runs    => store_write_runs    !< Write runs of bytes, every rank its own, together.
      procedure, pass(self) :: start_write   => store_start_write   !< Start a write of bytes it takes, completed by `wait`.
      procedure, pass(self) :: start_write_from => store_start_write_from !< Start a write of the caller's bytes, in place.
      procedure, pass(self) :: wait          => store_wait          !< Complete the writes started.
      procedure, pass(self) :: place         => store_place         !< Return where data go, the first free byte given.
      procedure, pass(self) :: note_reads    => store_note_reads    !< Start, or stop, noting the bytes this rank reads.
      procedure, pass(self) :: share_reads   => store_share_reads   !< Give every rank the bytes rank 0 noted, to read them so.
      procedure, pass(self) :: least_I8P     => store_least_I8P     !< Return the least of numbers over the ranks.
      procedure, pass(self) :: broadcast_I8P => store_broadcast_I8P !< Give every rank the numbers of rank 0.
      procedure, pass(self) :: exchange      => store_exchange      !< Send bytes to each rank, receive those sent to this one.
endtype byte_store

type, extends(byte_store) :: stream_store
   !< A file, by stream access.
   private
   integer(I4P)   :: unit = 0_I4P        !< Logical unit.
   logical        :: is_open = .false.   !< The file is open.
   integer(I8P)   :: n = 0_I8P           !< Size of the file, bytes.
   character(512) :: filename = ''       !< Name of the file.
   contains
      procedure, pass(self) :: close     => stream_close     !< Close the file.
      procedure, pass(self) :: flush     => stream_flush     !< Hand every byte written to the system.
      procedure, pass(self) :: create    => stream_create    !< Create an empty file, replacing an old one.
      procedure, pass(self) :: change    => stream_change    !< Open a file that exists, to read and change it.
      procedure, pass(self) :: open      => stream_open      !< Open a file that exists, to read it.
      procedure, pass(self) :: bytes     => stream_bytes     !< Return the size of the file, bytes.
      procedure, pass(self) :: regrow    => stream_regrow    !< Learn the size of the file again, as the system has it.
      procedure, pass(self) :: read_I1P  => stream_read_I1P  !< Read numbers, kind I1P.
      procedure, pass(self) :: read_I2P  => stream_read_I2P  !< Read numbers, kind I2P.
      procedure, pass(self) :: read_I4P  => stream_read_I4P  !< Read numbers, kind I4P.
      procedure, pass(self) :: read_I8P  => stream_read_I8P  !< Read numbers, kind I8P.
      procedure, pass(self) :: read_R4P  => stream_read_R4P  !< Read numbers, kind R4P.
      procedure, pass(self) :: read_R8P  => stream_read_R8P  !< Read numbers, kind R8P.
      procedure, pass(self) :: write_I1P => stream_write_I1P !< Write numbers, kind I1P.
      procedure, pass(self) :: write_I2P => stream_write_I2P !< Write numbers, kind I2P.
      procedure, pass(self) :: write_I4P => stream_write_I4P !< Write numbers, kind I4P.
      procedure, pass(self) :: write_I8P => stream_write_I8P !< Write numbers, kind I8P.
      procedure, pass(self) :: write_R4P => stream_write_R4P !< Write numbers, kind R4P.
      procedure, pass(self) :: write_R8P => stream_write_R8P !< Write numbers, kind R8P.
endtype stream_store

abstract interface
   subroutine close_interface(self, error)
   !< Close or flush a store.
   import :: byte_store, hdf5_error
   class(byte_store), intent(inout) :: self  !< The store.
   type(hdf5_error),  intent(inout) :: error !< The error.
   endsubroutine close_interface

   subroutine create_interface(self, filename, error)
   !< Open or create a store.
   import :: byte_store, hdf5_error
   class(byte_store), intent(inout) :: self     !< The store.
   character(*),      intent(in)    :: filename !< Name of the file.
   type(hdf5_error),  intent(inout) :: error    !< The error.
   endsubroutine create_interface

   pure function bytes_interface(self) result(n)
   !< Return the size of a store.
   import :: byte_store, I8P
   class(byte_store), intent(in) :: self !< The store.
   integer(I8P)                  :: n    !< Bytes.
   endfunction bytes_interface
#define VARTYPE integer(I1P)
#define READ_INTERFACE read_I1P_interface
#define WRITE_INTERFACE write_I1P_interface
#include "hdfor_store_interface.INC"
#define VARTYPE integer(I2P)
#define READ_INTERFACE read_I2P_interface
#define WRITE_INTERFACE write_I2P_interface
#include "hdfor_store_interface.INC"
#define VARTYPE integer(I4P)
#define READ_INTERFACE read_I4P_interface
#define WRITE_INTERFACE write_I4P_interface
#include "hdfor_store_interface.INC"
#define VARTYPE integer(I8P)
#define READ_INTERFACE read_I8P_interface
#define WRITE_INTERFACE write_I8P_interface
#include "hdfor_store_interface.INC"
#define VARTYPE real(R4P)
#define READ_INTERFACE read_R4P_interface
#define WRITE_INTERFACE write_R4P_interface
#include "hdfor_store_interface.INC"
#define VARTYPE real(R8P)
#define READ_INTERFACE read_R8P_interface
#define WRITE_INTERFACE write_R8P_interface
#include "hdfor_store_interface.INC"
endinterface

integer(I8P), parameter :: PIECE = 1073741824_I8P !< Most bytes of one Fortran read or write: no compiler is asked for more.
contains
   ! the ranks: a store of one process
   pure function store_rank(self) result(rank)
   !< Return the rank of this process, from 0.
   class(byte_store), intent(in) :: self !< The store.
   integer(I4P)                  :: rank !< Its rank.

   rank = 0_I4P
   endfunction store_rank

   pure function store_place(self, first, n) result(address)
   !< Return where data of some bytes go, the first free byte of the file given: there, by default; a store may align them.
   class(byte_store), intent(in) :: self    !< The store.
   integer(I8P),      intent(in) :: first   !< The first free byte, from 0.
   integer(I8P),      intent(in) :: n       !< Bytes of the data.
   integer(I8P)                  :: address !< Where they go.

   address = first
   endfunction store_place

   pure function store_ranks(self) result(ranks)
   !< Return the ranks that write the store.
   class(byte_store), intent(in) :: self  !< The store.
   integer(I4P)                  :: ranks !< The ranks.

   ranks = 1_I4P
   endfunction store_ranks

   subroutine store_select_writer(self, rank)
   !< Choose the rank whose writes reach the store; the writes of the others are dropped. One process writes them all.
   class(byte_store), intent(inout) :: self !< The store.
   integer(I4P),      intent(in)    :: rank !< The rank that writes.

   self%writer = rank
   endsubroutine store_select_writer

   subroutine store_write_runs(self, position, length, bytes, error)
   !< Write runs of bytes, each at its position, one after the other in `bytes`: every rank its own, all the ranks together
   !< (every rank calls it, one with nothing to write with no run). One process: the runs one by one.
   class(byte_store), intent(inout) :: self        !< The store.
   integer(I8P),      intent(in)    :: position(:) !< Byte of the file where each run goes, from 0, in increasing order.
   integer(I8P),      intent(in)    :: length(:)   !< Bytes of each run.
   integer(I1P),      intent(in)    :: bytes(:)    !< The runs, one after the other.
   type(hdf5_error),  intent(inout) :: error       !< The error.
   integer(I8P)                     :: at          !< Bytes of the runs before one.
   integer(I4P)                     :: writer      !< The rank chosen to write, before.
   integer(I8P)                     :: k           !< Counter.

   writer = self%writer
   self%writer = self%rank() ! these bytes are this rank's own
   at = 0_I8P
   do k = 1_I8P, size(position, kind=I8P)
      if (length(k) > 0_I8P) call self%write_I1P(position(k), bytes(at+1:at+length(k)), length(k), error)
      if (error%failed()) exit
      at = at + length(k)
   enddo
   self%writer = writer
   endsubroutine store_write_runs

   subroutine store_start_write(self, position, bytes, error)
   !< Start a write of bytes, by this rank alone, completed by `wait`: the store takes the bytes (`bytes` is left unallocated),
   !< so the caller may change its own copy at once. One process, or a store that cannot write while the program goes on:
   !< written here, before it returns.
   class(byte_store),         intent(inout) :: self     !< The store.
   integer(I8P),              intent(in)    :: position !< Byte of the file where they go, from 0.
   integer(I1P), allocatable, intent(inout) :: bytes(:) !< The bytes; left unallocated.
   type(hdf5_error),          intent(inout) :: error    !< The error.

   if (size(bytes, kind=I8P) > 0_I8P) call self%write_I1P(position, bytes, size(bytes, kind=I8P), error)
   deallocate(bytes)
   endsubroutine store_start_write

   subroutine store_start_write_from(self, position, origin, n, error)
   !< Start a write of n bytes, by this rank alone, completed by `wait`, read in place from `origin`: the caller leaves them as
   !< they are, and where they are, until then. One process, or a store that cannot write while the program goes on: written
   !< here, before it returns.
   class(byte_store), intent(inout) :: self     !< The store.
   integer(I8P),      intent(in)    :: position !< Byte of the file where they go, from 0.
   type(c_ptr),       intent(in)    :: origin   !< Where the bytes are, in memory.
   integer(I8P),      intent(in)    :: n        !< Bytes.
   type(hdf5_error),  intent(inout) :: error    !< The error.
   integer(I1P), pointer            :: bytes(:) !< The bytes.

   if (n <= 0_I8P) return
   call c_f_pointer(origin, bytes, [n])
   call self%write_I1P(position, bytes, n, error)
   endsubroutine store_start_write_from

   subroutine store_wait(self, error)
   !< Complete the writes started (`start_write`). Here they are complete already.
   class(byte_store), intent(inout) :: self  !< The store.
   type(hdf5_error),  intent(inout) :: error !< The error.

   self%writer = self%writer ! nothing pending: it stays as it is
   if (error%failed()) return
   endsubroutine store_wait

   function store_least_I8P(self, x) result(least)
   !< Return the least of numbers over the ranks, each its own. Every rank calls it. One process: its own.
   class(byte_store), intent(inout) :: self           !< The store.
   integer(I8P),      intent(in)    :: x(:)           !< The numbers of this rank.
   integer(I8P)                     :: least(size(x)) !< The least of each.

   least = x
   self%writer = self%writer ! nothing to do with the store: it stays as it is
   endfunction store_least_I8P

   subroutine store_broadcast_I8P(self, x)
   !< Give every rank the numbers of rank 0, in place. Every rank calls it. One process: they are its own.
   class(byte_store), intent(inout) :: self !< The store.
   integer(I8P),      intent(inout) :: x(:) !< The numbers: rank 0's, given; the others', received.

   if (size(x) < 0) x = 0_I8P ! nothing to do with the numbers: they stay as they are
   self%writer = self%writer ! nothing to do with the store: it stays as it is
   endsubroutine store_broadcast_I8P

   subroutine store_exchange(self, counts, bytes, received, error)
   !< Send to each rank its bytes, and receive those every rank sends to this one: `bytes` holds those of rank 0, then of rank 1,
   !< and so on, `counts(r)` of rank r; `received` those of rank 0, of rank 1, ... Every rank calls it. One process: its own.
   class(byte_store),         intent(inout) :: self        !< The store.
   integer(I8P),              intent(in)    :: counts(0:)  !< Bytes for each rank, from 0.
   integer(I1P),              intent(in)    :: bytes(:)    !< The bytes, for rank 0 first.
   integer(I1P), allocatable, intent(out)   :: received(:) !< The bytes received, from rank 0 first.
   type(hdf5_error),          intent(inout) :: error       !< The error.

   if (size(counts) /= 1 .and. .not.error%failed()) call error%set(HDF5_ERROR_IO, 'one process sends to itself only')
   received = bytes
   self%writer = self%writer ! nothing to do with the store: it stays as it is
   endsubroutine store_exchange

   subroutine store_note_reads(self, is_noting)
   !< Start, or stop, noting the runs of bytes this rank reads, for `share_reads`. One process: nothing to note.
   class(byte_store), intent(inout) :: self      !< The store.
   logical,           intent(in)    :: is_noting !< Start noting; stop, if false.

   if (is_noting) self%writer = self%writer ! nothing to do with the store: it stays as it is
   endsubroutine store_note_reads

   subroutine store_share_reads(self)
   !< Give every rank the runs of bytes rank 0 noted (`note_reads`): read once there, they are read from memory after, until the
   !< store is closed. Every rank calls it. One process: nothing to share.
   class(byte_store), intent(inout) :: self !< The store.

   self%writer = self%writer ! nothing to do with the store: it stays as it is
   endsubroutine store_share_reads

   subroutine store_agree(self, failed, error)
   !< Fail on every rank if one has failed; `error` keeps the error of a rank that has its own. Every rank calls it.
   class(byte_store), intent(inout) :: self   !< The store.
   logical,           intent(in)    :: failed !< This rank has failed.
   type(hdf5_error),  intent(inout) :: error  !< The error.

   if (failed .and. .not.error%failed()) call error%set(HDF5_ERROR_IO, 'a write has failed: the file is not finished')
   endsubroutine store_agree

   subroutine store_change(self, filename, error)
   !< Open a store that exists, to read it and to write in it: a store that cannot says so.
   class(byte_store), intent(inout) :: self     !< The store.
   character(*),      intent(in)    :: filename !< Name of the file.
   type(hdf5_error),  intent(inout) :: error    !< The error.

   call error%set(HDF5_ERROR_UNSUPPORTED, 'this store does not open a file to change it: '//trim(filename))
   self%writer = self%writer ! nothing to do with the store: it stays as it is
   endsubroutine store_change

   subroutine store_regrow(self)
   !< Learn the size of the store again: nothing to learn of one that only this program writes.
   class(byte_store), intent(inout) :: self !< The store.
   endsubroutine store_regrow

   subroutine stream_regrow(self)
   !< Learn the size of the file again, as the system has it now: another program writes it (szaghi/HDFor#4 6.2).
   class(stream_store), intent(inout) :: self !< The store.
   integer(I8P)                       :: n    !< Its size.

   if (.not.self%is_open) return
   inquire(unit=self%unit, size=n)
   if (n >= 0_I8P) self%n = n
   endsubroutine stream_regrow

   subroutine store_publish(self, error)
   !< Hand the bytes written so far to the system, so that other programs read them: `flush`, unless a store's writes are in the
   !< system's hands already and its `flush` would only make them durable (MPI-IO: `MPI_File_sync`).
   class(byte_store), intent(inout) :: self  !< The store.
   type(hdf5_error),  intent(inout) :: error !< The error.

   call self%flush(error)
   endsubroutine store_publish

   subroutine store_flush_at_close(self, error)
   !< Hand the bytes written so far to the system, when the store is closed right after: `flush`, unless a store skips what its
   !< `close` does anyway (MPI-IO: no `MPI_File_sync` before `MPI_File_close`, as the MPI-IO driver of the HDF5 library).
   class(byte_store), intent(inout) :: self  !< The store.
   type(hdf5_error),  intent(inout) :: error !< The error.

   call self%flush(error)
   endsubroutine store_flush_at_close

   function store_total_I8P(self, x) result(total)
   !< Return the sums of numbers over the ranks: each rank gives its own, zeros where it has none. Every rank calls it.
   class(byte_store), intent(inout) :: self     !< The store.
   integer(I8P),      intent(in)    :: x(:)     !< The numbers of this rank.
   integer(I8P)                     :: total(size(x)) !< Their sums.

   total = x
   endfunction store_total_I8P

   subroutine stream_change(self, filename, error)
   !< Open a file that exists, to read it and to write in it: what is written goes after what is there, but for the superblock.
   class(stream_store), intent(inout) :: self     !< The store.
   character(*),        intent(in)    :: filename !< Name of the file.
   type(hdf5_error),    intent(inout) :: error    !< The error.
   integer(I4P)                       :: iostat   !< Status of the statement.

   if (self%is_open) call self%close(error)
   open(newunit=self%unit, file=filename, access='stream', form='unformatted', status='old', action='readwrite', &
        iostat=iostat)
   if (iostat /= 0_I4P) then
      call error%set(HDF5_ERROR_OPEN, 'cannot open '//trim(filename)//' to change it')
      return
   endif
   self%is_open = .true.
   self%filename = filename
   inquire(unit=self%unit, size=self%n)
   if (self%n < 0_I8P) self%n = 0_I8P
   endsubroutine stream_change

   subroutine stream_open(self, filename, error)
   !< Open a file that exists, to read it.
   class(stream_store), intent(inout) :: self     !< The store.
   character(*),        intent(in)    :: filename !< Name of the file.
   type(hdf5_error),    intent(inout) :: error    !< The error.
   integer(I4P)                       :: iostat   !< Status of the statement.

   if (self%is_open) call self%close(error)
   open(newunit=self%unit, file=filename, access='stream', form='unformatted', status='old', action='read', iostat=iostat)
   if (iostat /= 0_I4P) then
      call error%set(HDF5_ERROR_OPEN, 'cannot open '//trim(filename))
      return
   endif
   self%is_open = .true.
   self%filename = filename
   inquire(unit=self%unit, size=self%n)
   if (self%n < 0_I8P) then ! the compiler cannot tell the size of what is not a regular file
      close(self%unit)
      self%is_open = .false.
      self%n = 0_I8P
      call error%set(HDF5_ERROR_OPEN, 'not a regular file: '//trim(filename))
   endif
   endsubroutine stream_open

   subroutine stream_create(self, filename, error)
   !< Create an empty file, replacing an old one of the same name.
   class(stream_store), intent(inout) :: self     !< The store.
   character(*),        intent(in)    :: filename !< Name of the file.
   type(hdf5_error),    intent(inout) :: error    !< The error.
   integer(I4P)                       :: iostat   !< Status of the statement.

   if (self%is_open) call self%close(error)
   open(newunit=self%unit, file=filename, access='stream', form='unformatted', status='replace', action='readwrite', & ! what is
        iostat=iostat)                                                                          ! written is read again: f%copy
   if (iostat /= 0_I4P) then
      call error%set(HDF5_ERROR_OPEN, 'cannot create '//trim(filename))
      return
   endif
   self%is_open = .true.
   self%filename = filename
   self%n = 0_I8P
   endsubroutine stream_create

   subroutine stream_close(self, error)
   !< Close the file.
   class(stream_store), intent(inout) :: self   !< The store.
   type(hdf5_error),    intent(inout) :: error  !< The error.
   integer(I4P)                       :: iostat !< Status of the statement.

   if (.not.self%is_open) return
   ! the bytes the runtime still holds go first, or are dropped if they cannot: nvfortran 26.9 frees twice a unit whose CLOSE
   ! meets bytes it cannot write (a full disk), and the program aborts at its end (szaghi/HDFor#3, B3)
   flush(self%unit, iostat=iostat)
   if (iostat /= 0_I4P) call error%set(HDF5_ERROR_IO, 'cannot write '//trim(self%filename))
   close(self%unit, iostat=iostat)
   self%is_open = .false.
   if (iostat /= 0_I4P) call error%set(HDF5_ERROR_IO, 'cannot close '//trim(self%filename))
   endsubroutine stream_close

   subroutine stream_flush(self, error)
   !< Hand every byte written to the system.
   class(stream_store), intent(inout) :: self   !< The store.
   type(hdf5_error),    intent(inout) :: error  !< The error.
   integer(I4P)                       :: iostat !< Status of the statement.

   if (.not.self%is_open) return
   flush(self%unit, iostat=iostat)
   if (iostat /= 0_I4P) call error%set(HDF5_ERROR_IO, 'cannot write '//trim(self%filename))
   endsubroutine stream_flush

   pure function stream_bytes(self) result(n)
   !< Return the size of the file, bytes.
   class(stream_store), intent(in) :: self !< The store.
   integer(I8P)                    :: n    !< Bytes.

   n = self%n
   endfunction stream_bytes
#define VARTYPE integer(I1P)
#define STREAM_READ stream_read_I1P
#define STREAM_WRITE stream_write_I1P
#include "hdfor_store_stream.INC"
#define VARTYPE integer(I2P)
#define STREAM_READ stream_read_I2P
#define STREAM_WRITE stream_write_I2P
#include "hdfor_store_stream.INC"
#define VARTYPE integer(I4P)
#define STREAM_READ stream_read_I4P
#define STREAM_WRITE stream_write_I4P
#include "hdfor_store_stream.INC"
#define VARTYPE integer(I8P)
#define STREAM_READ stream_read_I8P
#define STREAM_WRITE stream_write_I8P
#include "hdfor_store_stream.INC"
#define VARTYPE real(R4P)
#define STREAM_READ stream_read_R4P
#define STREAM_WRITE stream_write_R4P
#include "hdfor_store_stream.INC"
#define VARTYPE real(R8P)
#define STREAM_READ stream_read_R8P
#define STREAM_WRITE stream_write_R8P
#include "hdfor_store_stream.INC"
endmodule hdfor_store
