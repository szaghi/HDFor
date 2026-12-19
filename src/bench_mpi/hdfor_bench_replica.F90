!< HDFor investigation (szaghi/HDFor#5): the file of hdfor_bench_mpi written by MPI-IO alone, in the ways each writer does it.
program hdfor_bench_replica
!< HDFor investigation (szaghi/HDFor#5): the file of hdfor_bench_mpi written by MPI-IO alone, in the ways each writer does it.
!<
!< Usage: mpirun -np RANKS hdfor_bench_replica DIRECTORY BLOCKS REPETITIONS CREATE META SIZE ORDER [CELLS]
!<
!< BLOCKS blocks of 5 datasets of CELLS^3 reals of 8 bytes (38 unless told), block b owned by rank mod(b-1, RANKS), one after
!< the other from byte 4096, each dataset by its owner with one MPI_File_write_at; no HDF5, no HDFor. The switches are the
!< differences between HDFor and the HDF5 library:
!<
!<   CREATE  delete: rank 0 deletes the file, then all open it (HDFor's `create`); truncate: all open it and set its size
!<           to 0 (MPI_File_set_size, as the library's H5F_ACC_TRUNC_F does)
!<   META    end: after the data, rank 0 writes 64 kB of metadata at the end and 96 bytes at 0 (HDFor); spread: before each
!<           dataset, a 512-byte header written by rank (b-1) mod RANKS's neighbour, as the library's metadata, written
!<           by every rank; none
!<   SIZE    first: the size of the file set before the data (MPI_File_set_size, collective); close: set to its end just
!<           before MPI_File_close, as the library does (H5FD__mpio_truncate); grow: as written
!<   ORDER   all: every owner writes its datasets at once; in-turn: block after block, a barrier after each
!<
!< A repetition is timed from a barrier to the barrier after MPI_File_close; rank 0 prints the median and the smallest, and
!< the phases of the last repetition, the slowest rank: open, data, metadata, close.
use, intrinsic :: ieee_exceptions, only : ieee_get_halting_mode, ieee_set_halting_mode, ieee_usual
use mpi_f08
use penf, only : I4P, I8P, R8P
implicit none
integer(I4P), parameter   :: FIELDS = 5_I4P      !< Datasets of a block.
integer(I8P), parameter   :: FIRST = 4096_I8P    !< Byte of the first dataset.
integer(I8P), parameter   :: HEADER = 512_I8P    !< Bytes of a header, META spread.
real(R8P), allocatable    :: x(:)                !< Values of a dataset.
real(R8P), allocatable    :: seconds(:)          !< Times.
real(R8P)                 :: phase(4) = 0._R8P   !< Open, data, metadata, close: the last repetition.
character(512)            :: argument            !< An argument.
character(:), allocatable :: directory           !< Where the file is.
character(16)             :: create, meta, size_, order !< The switches.
integer(I4P)              :: N = 38_I4P          !< Cells of a dataset, each way.
integer(I4P)              :: blocks              !< Blocks.
integer(I4P)              :: repetitions         !< Repetitions.
integer(I4P)              :: r                   !< Counter.
integer                   :: me, ranks           !< This rank, the ranks.
logical                   :: halting(3)          !< The floating-point exceptions that stop the program.

call ieee_get_halting_mode(ieee_usual, halting)
call ieee_set_halting_mode(ieee_usual, .false.)
call MPI_Init
call ieee_set_halting_mode(ieee_usual, halting)
call MPI_Comm_rank(MPI_COMM_WORLD, me)
call MPI_Comm_size(MPI_COMM_WORLD, ranks)
call get_command_argument(1, argument)
directory = trim(argument)
call get_command_argument(2, argument)
read(argument, *) blocks
call get_command_argument(3, argument)
read(argument, *) repetitions
call get_command_argument(4, create)
call get_command_argument(5, meta)
call get_command_argument(6, size_)
call get_command_argument(7, order)
call get_command_argument(8, argument)
if (argument /= '') read(argument, *) N
allocate(x(int(N, I8P)**3), seconds(repetitions))
call random_number(x)
seconds(1) = timed() ! once, not counted
do r = 1, repetitions
   seconds(r) = timed()
enddo
call MPI_Allreduce(MPI_IN_PLACE, phase, 4, MPI_DOUBLE_PRECISION, MPI_MAX, MPI_COMM_WORLD)
if (me == 0) print '(A,I0,A,F8.1,A,4(1X,A),A,2F10.4,A,4F9.4)', 'replica, ', ranks, ' ranks, ', &
   real(N, R8P)**3 * 8._R8P * real(FIELDS * blocks, R8P) * 1.e-6_R8P, ' MB,', trim(create), trim(meta), trim(size_), &
   trim(order), '; median, min', median(seconds), minval(seconds), '; phases (open, data, metadata, close)', phase
call MPI_Finalize
contains
   function timed() result(t)
   !< Write the file once and return the time, from a barrier to the barrier after the close.
   real(R8P)        :: t          !< The time.
   type(MPI_File)   :: f          !< The file.
   type(MPI_Status) :: status     !< Status of a write.
   character(:), allocatable :: filename !< Its name.
   integer(I8P)     :: piece      !< Bytes of a dataset.
   integer(I8P)     :: stride     !< Bytes of a dataset and its header.
   integer(I8P)     :: last       !< End of the data.
   integer(I8P)     :: at         !< A position.
   integer(I4P)     :: b, v       !< Counters.
   real(R8P)        :: t0         !< A time.
   character(1)     :: blob(65536) !< Metadata.

   filename = directory//'/bench_replica.h5'
   piece = int(N, I8P)**3 * 8_I8P
   stride = piece
   if (meta == 'spread') stride = piece + HEADER
   last = FIRST + int(blocks * FIELDS, I8P) * stride
   blob = 'm'
   if (me == 0) call execute_command_line('sync '//directory)
   call MPI_Barrier(MPI_COMM_WORLD)
   t = MPI_Wtime()
   t0 = t
   if (create == 'delete') then
      if (me == 0) call MPI_File_delete(filename, MPI_INFO_NULL)
      call MPI_Barrier(MPI_COMM_WORLD)
   endif
   call MPI_File_open(MPI_COMM_WORLD, filename, ior(MPI_MODE_CREATE, MPI_MODE_RDWR), MPI_INFO_NULL, f)
   if (create == 'truncate') call MPI_File_set_size(f, 0_MPI_OFFSET_KIND)
   if (size_ == 'first') call MPI_File_set_size(f, int(last + 65536_I8P, MPI_OFFSET_KIND))
   phase(1) = MPI_Wtime() - t0
   t0 = MPI_Wtime()
   do b = 1, blocks
      do v = 1, FIELDS
         at = FIRST + int((b - 1) * FIELDS + v - 1, I8P) * stride
         if (meta == 'spread' .and. mod(b - 1 + 1, ranks) == me) &
            call MPI_File_write_at(f, int(at, MPI_OFFSET_KIND), blob, int(HEADER), MPI_CHARACTER, status)
         if (meta == 'spread') at = at + HEADER
         if (mod(b - 1, ranks) == me) call MPI_File_write_at(f, int(at, MPI_OFFSET_KIND), x, size(x), MPI_REAL8, status)
      enddo
      if (order == 'in-turn') call MPI_Barrier(MPI_COMM_WORLD)
   enddo
   phase(2) = MPI_Wtime() - t0
   t0 = MPI_Wtime()
   if (meta == 'end' .and. me == 0) then
      call MPI_File_write_at(f, int(last, MPI_OFFSET_KIND), blob, size(blob), MPI_CHARACTER, status)
      call MPI_File_write_at(f, 0_MPI_OFFSET_KIND, blob, 96, MPI_CHARACTER, status)
   endif
   if (size_ == 'close') then
      if (meta == 'end') then
         call MPI_File_set_size(f, int(last + 65536_I8P, MPI_OFFSET_KIND))
      else
         call MPI_File_set_size(f, int(last, MPI_OFFSET_KIND))
      endif
   endif
   phase(3) = MPI_Wtime() - t0
   t0 = MPI_Wtime()
   call MPI_File_close(f)
   phase(4) = MPI_Wtime() - t0
   call MPI_Barrier(MPI_COMM_WORLD)
   t = MPI_Wtime() - t
   endfunction timed

   function median(t) result(m)
   !< Return the median of some times.
   real(R8P), intent(in) :: t(:) !< The times.
   real(R8P)             :: m    !< Their median.
   integer(I4P)          :: i    !< Counter.

   m = t(1)
   do i = 1, size(t)
      if (count(t < t(i)) <= size(t) / 2 .and. count(t <= t(i)) > size(t) / 2) m = t(i)
   enddo
   endfunction median
endprogram hdfor_bench_replica
