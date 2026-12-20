!< HDFor benchmark: one file written by all the ranks as MOTIOn writes a checkpoint, kept, then read back by each rank.
program hdfor_bench_nodes
!< HDFor benchmark: one file written by all the ranks as MOTIOn writes a checkpoint, kept, then read back by each rank.
!<
!< Usage: mpirun -np RANKS hdfor_bench_nodes FILE BLOCKS [ALIGN [LEVEL]]
!<
!< Every rank declares the blocks of every rank, in MOTIOn's names and order (szaghi/HDFor#6): for each rank and block the
!< datasets `block_<b>-proc<r>-origin` and `-dxdydz` (3 reals each, in one piece), then for each of 6 fields `-q<v>` of each
!< block (24^3 reals, one chunk, compressed at LEVEL, 1 unless told); the rank of the block writes them. ALIGN bytes (0 unless
!< told) go to `mpi_store(comm, align=, threshold=1)`; ALIGN -1 writes a file for each rank instead, FILE-proc<rank>, its
!< datasets only, in the same names and order, by HDFor alone (no MPI-IO), as MOTIOn's G4 compares (szaghi/HDFor#6). The values depend only on the rank, the block and the field: the file is
!< the same, byte for byte, wherever the ranks run. It is kept (FILE): scripts/map_damage.py compares it with one written on
!< one node. Then every rank opens the file alone and reads its datasets back, bit by bit, as MOTIOn does: each one that
!< differs, or fails to read, is printed with its rank. Rank 0 prints the times of the write and of the read, and the count.
use hdfor
use hdfor_mpi, only : mpi_store
use, intrinsic :: ieee_exceptions, only : ieee_get_halting_mode, ieee_set_halting_mode, ieee_usual
use mpi_f08
use penf, only : I4P, I8P, R8P
implicit none
integer(I4P), parameter   :: N = 24_I4P      !< Cells of a block, each way.
integer(I4P), parameter   :: FIELDS = 6_I4P  !< Fields of a block.
character(512)            :: argument        !< An argument.
character(:), allocatable :: filename        !< The file.
integer(I4P)              :: blocks          !< Blocks of each rank.
integer                   :: align = 0       !< Alignment, bytes.
integer(I4P)              :: level = 1_I4P   !< Level of compression of the fields.
integer                   :: me              !< This rank.
integer                   :: ranks           !< The ranks.
integer                   :: wrong           !< Datasets read back wrong on this rank; then on all.
real(R8P)                 :: t(3)            !< Times.
logical                   :: halting(3)      !< The floating-point exceptions that stop the program.

call ieee_get_halting_mode(ieee_usual, halting)
call ieee_set_halting_mode(ieee_usual, .false.)
call MPI_Init
call ieee_set_halting_mode(ieee_usual, halting)
call MPI_Comm_rank(MPI_COMM_WORLD, me)
call MPI_Comm_size(MPI_COMM_WORLD, ranks)
call get_command_argument(1, argument)
filename = trim(argument)
call get_command_argument(2, argument)
read(argument, *) blocks
call get_command_argument(3, argument)
if (argument /= '') read(argument, *) align
call get_command_argument(4, argument)
if (argument /= '') read(argument, *) level
call MPI_Barrier(MPI_COMM_WORLD)
t(1) = MPI_Wtime()
call write_file
call MPI_Barrier(MPI_COMM_WORLD)
t(2) = MPI_Wtime()
wrong = read_back()
call MPI_Allreduce(MPI_IN_PLACE, wrong, 1, MPI_INTEGER, MPI_SUM, MPI_COMM_WORLD)
t(3) = MPI_Wtime()
if (me == 0) print '(A,I0,A,I0,A,I0,A,I0,A,F9.3,A,F9.3,A,I0)', 'nodes: ', ranks, ' ranks, ', blocks, ' blocks a rank, align ', &
                   align, ', level ', level, '; write ', t(2) - t(1), ' s, read ', t(3) - t(2), ' s; datasets wrong ', wrong
call MPI_Finalize
contains
   function name_of(r, b, what) result(name)
   !< Return the name of a dataset of a block, as MOTIOn names it.
   integer,      intent(in)  :: r    !< The rank.
   integer(I4P), intent(in)  :: b    !< The block.
   character(*), intent(in)  :: what !< `origin`, `dxdydz` or `q<v>`.
   character(:), allocatable :: name !< Its name.
   character(64)             :: buffer !< Room for it.

   write(buffer, '(A,I9.9,A,I6.6,A)') 'block_', b, '-proc', r, '-'//what
   name = trim(buffer)
   endfunction name_of

   pure function field_name(v) result(name)
   !< Return the name of a field.
   integer(I4P), intent(in) :: v    !< The field.
   character(2)             :: name !< Its name.

   name = 'q'//achar(iachar('0') + v)
   endfunction field_name

   subroutine field(r, b, v, q)
   !< Return the values of a field of a block: smooth, as a solution, and different for each rank, block and field.
   integer,      intent(in)  :: r              !< The rank.
   integer(I4P), intent(in)  :: b, v           !< The block, the field.
   real(R8P),    intent(out) :: q(N,N,N)       !< The values.
   integer(I4P)              :: i, j, k        !< Counters.

   do k = 1_I4P, N
      do j = 1_I4P, N
         do i = 1_I4P, N
            q(i,j,k) = sin(0.1_R8P * real(i + 2 * j + 3 * k, R8P) + real(b, R8P) + 0.37_R8P * real(r, R8P) + real(v, R8P))
         enddo
      enddo
   enddo
   endsubroutine field

   subroutine write_file
   !< Every rank declares every block, in MOTIOn's order, and writes its own.
   type(hdf5_file)  :: f         !< The file.
   type(hdf5_error) :: error     !< The error.
   real(R8P)        :: q(N,N,N)  !< A field.
   integer          :: r         !< Counter.
   integer(I4P)     :: b, v      !< Counters.

   if (align < 0) then ! a file for each rank: its own datasets, written as they come
      call f%create(own_file(), error)
      do b = 1_I4P, blocks
         call f%write(name_of(me, b, 'origin'), [real(me, R8P), real(b, R8P), 0.5_R8P], error)
         call f%write(name_of(me, b, 'dxdydz'), [0.1_R8P, 0.2_R8P, real(b, R8P)], error)
      enddo
      do v = 1_I4P, FIELDS
         do b = 1_I4P, blocks
            call field(me, b, v, q)
            call f%write(name_of(me, b, field_name(v)), q, error=error, compression=level)
         enddo
      enddo
      call f%close(error)
      if (error%failed()) error stop 'hdfor_bench_nodes: the file of a rank was not written: '//trim(error%message)
      return
   endif
   call f%create(filename, error, store=mpi_store(MPI_COMM_WORLD%MPI_VAL, align=align, threshold=1))
   do r = 0, ranks - 1
      do b = 1_I4P, blocks
         call f%declare(name_of(r, b, 'origin'), 0._R8P, [3_I8P], error, owner=int(r, I4P))
         call f%declare(name_of(r, b, 'dxdydz'), 0._R8P, [3_I8P], error, owner=int(r, I4P))
      enddo
   enddo
   do v = 1_I4P, FIELDS
      do r = 0, ranks - 1
         do b = 1_I4P, blocks
            call f%declare(name_of(r, b, field_name(v)), 0._R8P, [int(N, I8P), int(N, I8P), int(N, I8P)], error, &
                           owner=int(r, I4P), compression=level)
         enddo
      enddo
   enddo
   if (error%failed()) error stop 'hdfor_bench_nodes: a declaration failed: '//trim(error%message)
   do b = 1_I4P, blocks
      call f%write(name_of(me, b, 'origin'), [real(me, R8P), real(b, R8P), 0.5_R8P], error)
      call f%write(name_of(me, b, 'dxdydz'), [0.1_R8P, 0.2_R8P, real(b, R8P)], error)
      do v = 1_I4P, FIELDS
         call field(me, b, v, q)
         call f%write(name_of(me, b, field_name(v)), q, error)
      enddo
   enddo
   call f%close(error)
   if (error%failed()) error stop 'hdfor_bench_nodes: the file was not written: '//trim(error%message)
   endsubroutine write_file

   function read_back() result(wrong)
   !< Read the datasets of this rank back, alone, bit by bit; print each that differs. Return their count.
   integer                :: wrong      !< Datasets wrong.
   type(hdf5_file)        :: f          !< The file.
   type(hdf5_error)       :: error      !< The error.
   real(R8P)              :: q(N,N,N)   !< A field, as written.
   real(R8P), allocatable :: x(:)       !< A small dataset, read.
   real(R8P), allocatable :: y(:,:,:)   !< A field, read.
   integer(I4P)           :: b, v       !< Counters.

   wrong = 0
   if (align < 0) then
      call f%open(own_file(), error)
   else
      call f%open(filename, error)
   endif
   if (error%failed()) then
      print '(A,I0,A)', 'rank ', me, ' cannot open the file: '//trim(error%message)
      wrong = 1
      return
   endif
   do b = 1_I4P, blocks
      call f%read_allocatable(name_of(me, b, 'origin'), x, error)
      call verdict(name_of(me, b, 'origin'), same(x, [real(me, R8P), real(b, R8P), 0.5_R8P], error), error, wrong)
      call f%read_allocatable(name_of(me, b, 'dxdydz'), x, error)
      call verdict(name_of(me, b, 'dxdydz'), same(x, [0.1_R8P, 0.2_R8P, real(b, R8P)], error), error, wrong)
      do v = 1_I4P, FIELDS
         call field(me, b, v, q)
         call f%read_allocatable(name_of(me, b, field_name(v)), y, error)
         call verdict(name_of(me, b, field_name(v)), same_field(y, q, error), error, wrong)
      enddo
   enddo
   call f%close(error)
   endfunction read_back

   function own_file() result(name)
   !< Return the file of this rank, when each rank writes its own.
   character(:), allocatable :: name   !< Its name.
   character(16)             :: buffer !< Room for the rank.

   write(buffer, '(I6.6)') me
   name = filename//'-proc'//trim(buffer)
   endfunction own_file

   subroutine verdict(name, is_right, error, wrong)
   !< Count and print a dataset read back wrong; forget its error, if any, for the next read.
   character(*),     intent(in)    :: name     !< Its name.
   logical,          intent(in)    :: is_right !< It is right.
   type(hdf5_error), intent(inout) :: error    !< The error of its read.
   integer,          intent(inout) :: wrong    !< Datasets wrong so far.
   type(hdf5_error)                :: none     !< No error.

   if (is_right) return
   wrong = wrong + 1
   print '(A,I0,A)', 'rank ', me, ': '//name//' is not what was written '//trim(error%message)
   error = none
   endsubroutine verdict

   logical function same(a, b, error)
   !< Return true if an array read is there, with no error, and equal to another, bit by bit.
   real(R8P), allocatable, intent(in) :: a(:)  !< The array read.
   real(R8P),              intent(in) :: b(:)  !< The array written.
   type(hdf5_error),       intent(in) :: error !< The error of the read.

   same = .false.
   if (error%failed() .or. .not.allocated(a)) return
   if (size(a) /= size(b)) return
   same = all(transfer(a, 0_I8P, size(a)) == transfer(b, 0_I8P, size(b)))
   endfunction same

   logical function same_field(a, b, error)
   !< Return true if a field read is there, with no error, of the shape written and equal to it, bit by bit.
   real(R8P), allocatable, intent(in) :: a(:,:,:) !< The field read.
   real(R8P),              intent(in) :: b(:,:,:) !< The field written.
   type(hdf5_error),       intent(in) :: error    !< The error of the read.

   same_field = .false.
   if (error%failed() .or. .not.allocated(a)) return
   if (any(shape(a) /= shape(b))) return
   same_field = all(transfer(a, 0_I8P, size(a)) == transfer(b, 0_I8P, size(b)))
   endfunction same_field
endprogram hdfor_bench_nodes
